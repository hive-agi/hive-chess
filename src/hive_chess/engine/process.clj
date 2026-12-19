(ns hive-chess.engine.process
  "A UCI engine in a subprocess, behind ports/IEngine. JVM boundary.

  Every command goes through hive-chess.session first: a command the
  :chess/engine machine refuses in the current phase is answered as an error
  value and nothing is written to the process."
  (:require [clojure.java.io :as io]
            [hive-chess.ports :as ports]
            [hive-chess.session :as session]
            [hive-chess.uci :as uci])
  (:import (java.io BufferedReader BufferedWriter)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(def defaults
  {:handshake-timeout-ms 20000
   :ready-timeout-ms     120000
   :search-timeout-ms    120000
   :stop-timeout-ms      15000
   :limit                {:nodes 800}
   :record-traces?       false})

(defn- fire!
  "Step the session held in the state atom. The refusal, or {:ok state}.
  When the engine records traces (opt :record-traces?), every step taken is
  appended to the session's trace, in the shape a trace of the :chess/engine
  machine has: the transition, its input and the state after it. A refusal
  changes nothing and is not recorded."
  [state id]
  (let [result (session/fire (:session @state) id)]
    (when-let [next-state (:ok result)]
      (swap! state #(cond-> (assoc % :session next-state)
                      (:record-traces? %)
                      (update :trace (fnil conj [])
                              {:command id :input {} :state-after next-state}))))
    result))

(defn- send! [state command]
  (let [^BufferedWriter out (:out @state)]
    (.write out (str (uci/render command) "\n"))
    (.flush out)))

(defn- read-loop
  "Parse the engine's output into the queue until the stream ends, then
  mark the end so that a waiting reader never blocks for a dead engine. A
  broken pipe is the normal way a dying engine ends its output, so the
  exception is not an error to report: the :eof marker is."
  [^BufferedReader in ^LinkedBlockingQueue queue]
  (try
    (loop []
      (when-let [line (.readLine in)]
        (.put queue (uci/parse-line line))
        (recur)))
    (catch Exception _why-the-output-ended nil)
    (finally (.put queue {:uci/kind :eof}))))

(defn- error-line?
  "True for a line that is not UCI and begins with `error `: the form in which
  Lc0 reports an exception of its backend on its UCI output."
  [line]
  (and (= :unknown (:uci/kind line))
       (string? (:line line))
       (.startsWith ^String (:line line) "error ")))

(defn- await-kind
  "Take parsed lines until one of `kind` arrives. {:ok {:seen [...] :hit
  line}}, {:error :chess/engine-died :seen [...]} at end of output,
  {:error :chess/engine-error :seen [...]} when the engine reports an error
  of its own, or {:error :chess/engine-timeout :seen [...]} after timeout-ms.
  Every refusal carries what was seen: an engine's last words explain it.

  The engine-error case exists because an engine can refuse a search and stay
  alive: Lc0 answers a GPU out-of-memory with a line `error CUDA error: ...`
  and then never sends bestmove. Waiting out the search budget for it would
  turn a clear reason into a two-minute timeout."
  [state kind timeout-ms]
  (let [^LinkedBlockingQueue queue (:queue @state)
        deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop [seen []]
      (let [left (- deadline (System/currentTimeMillis))
            line (when (pos? left) (.poll queue left TimeUnit/MILLISECONDS))]
        (cond
          (nil? line)                  {:error :chess/engine-timeout :waiting-for kind :seen seen}
          (= :eof (:uci/kind line))    {:error :chess/engine-died :waiting-for kind :seen seen}
          (= kind (:uci/kind line))    {:ok {:seen seen :hit line}}
          (error-line? line)           {:error :chess/engine-error :waiting-for kind
                                        :seen (conj seen line)}
          :else                        (recur (conj seen line)))))))

(defn- release!
  "Destroy the process and forget it. The session goes back to :down through
  the machine's crash transition when it was running."
  [state]
  (when-let [^Process process (:process @state)]
    (.destroyForcibly process))
  (fire! state :chess/crash)
  (swap! state dissoc :process :out :queue :declared))

(defn- alive?
  "True while the engine process still runs. An engine may exit on its own at
  rest, so the session has to ask the process, not its own phase, before it
  writes: a dead stream rejects the write and the error would be a bare io
  failure where the truth is that the engine died."
  [state]
  (when-let [^Process process (:process @state)]
    (.isAlive process)))

(defn- failed!
  "An engine that died or stopped answering is released, and the error says so.
  The lines it was seen to say are replaced by the last few that were not UCI
  (:engine-said): those are its own words about what went wrong, and the rest
  is search output nobody can act on."
  [state error]
  (release! state)
  (let [said (->> (:seen error)
                  (filter #(= :unknown (:uci/kind %)))
                  (keep :line)
                  (take-last 3)
                  vec)]
    (cond-> (assoc (dissoc error :seen) :engine (:id @state))
      (seq said) (assoc :engine-said said))))

(defn- declared
  "What the engine said about itself during the handshake."
  [lines]
  {:name    (:value (first (filter #(and (= :id (:uci/kind %)) (= :name (:field %))) lines)))
   :author  (:value (first (filter #(and (= :id (:uci/kind %)) (= :author (:field %))) lines)))
   :options (into {} (map (juxt :name #(dissoc % :uci/kind :name)))
                  (filter #(= :option (:uci/kind %)) lines))})

(defn- launch!
  "Start the process and its reader. The engine's error stream is merged into
  its output on purpose: what an engine says there (a CUDA out-of-memory, a
  missing weights file) is the only explanation of a search that never
  answers. Such a line is not UCI, so the codec keeps it as :unknown and
  `failed!` quotes it."
  [state {:keys [path args]}]
  (let [process (-> (ProcessBuilder. ^java.util.List (into [(str path)] (map str args)))
                    (.redirectErrorStream true)
                    (.start))
        queue   (LinkedBlockingQueue.)
        in      (io/reader (.getInputStream process))
        out     (io/writer (.getOutputStream process))]
    (swap! state assoc :process process :out out :queue queue)
    (doto (Thread. ^Runnable #(read-loop in queue) "hive-chess-uci-reader")
      (.setDaemon true)
      (.start))))

(defn- handshake! [state spec opts]
  (send! state [:uci])
  (let [hello (await-kind state :uciok (:handshake-timeout-ms opts))]
    (if (:error hello)
      hello
      (let [told (declared (get-in hello [:ok :seen]))
            wdl? (contains? (:options told) "UCI_ShowWDL")]
        (doseq [[option value] (cond-> (:options spec) wdl? (assoc "UCI_ShowWDL" true))]
          (send! state [:setoption (name option) value]))
        (send! state [:isready])
        (let [ready (await-kind state :readyok (:ready-timeout-ms opts))]
          (if (:error ready)
            ready
            (do (swap! state assoc :declared told)
                {:ok told})))))))

(defn- start
  "Bring the engine up and handshake it, or answer what it declared when it is
  already up. The process is asked whether it is alive: an engine that exited
  on its own while the session rested is released here, so the search that
  follows never writes into a dead stream."
  [state spec opts]
  (when-not (alive? state)
    (when-not (= :down (session/phase (:session @state)))
      (release! state)))
  (if (= :idle (session/phase (:session @state)))
    {:ok (:declared @state)}
    (let [launched (fire! state :chess/launch)]
      (if (:error launched)
        launched
        (try
          (launch! state spec)
          (let [shaken (handshake! state spec opts)]
            (if (:error shaken)
              (failed! state shaken)
              (do (fire! state :chess/ready) shaken)))
          (catch Exception why-the-launch-failed
            (failed! state {:error :chess/engine-launch-failed
                            :path (:path spec) :problem (ex-message why-the-launch-failed)})))))))

(defn- search-result
  "Wait for bestmove. When the search outlives its budget, send stop (through
  the machine) and wait once more: the engine still owes its bestmove."
  [state opts]
  (let [first-wait (await-kind state :bestmove (:search-timeout-ms opts))]
    (if (= :chess/engine-timeout (:error first-wait))
      (do (when (:ok (fire! state :chess/stop))
            (send! state [:stop]))
          (let [second-wait (await-kind state :bestmove (:stop-timeout-ms opts))]
            (if (:ok second-wait)
              (update-in second-wait [:ok :seen] #(into (:seen first-wait) %))
              second-wait)))
      first-wait)))

(defn- analyse [state spec opts {:keys [fen moves multipv limit]}]
  (let [positioned (fire! state :chess/set-position)]
    (if (:error positioned)
      positioned
      (try
        (send! state [:setoption "MultiPV" (or multipv 1)])
        (send! state [:position {:fen fen :moves moves}])
        (fire! state :chess/go)
        (send! state [:go (or limit (:limit opts))])
        (let [result (search-result state opts)]
          (if (:error result)
            (failed! state result)
            (let [{:keys [seen hit]} (:ok result)]
              (fire! state :chess/best-move)
              {:ok {:position {:fen fen :moves (vec moves)}
                    :engine   (:id spec)
                    :lines    (uci/lines seen)
                    :bestmove (:move hit)}})))
        (catch Exception why-the-write-failed
          ;; a broken pipe to the engine: report it as the io failure it is
          (failed! state {:error :chess/engine-io
                          :problem (ex-message why-the-write-failed)}))))))

(defn- stop-and-settle!
  "Stop a search in flight and wait for the session to come back to rest, so
  that `quit` is legal from the machine afterwards. Runs outside the lock on
  purpose: the point is to reach a search that holds it, and the analyse that
  holds it takes the bestmove and fires best-move itself. A phase is also
  given a moment to become :searching, because an analyse may hold the lock
  before its go has moved it. True when the session settled."
  [state stop-timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) stop-timeout-ms)]
    (loop [stopped? false]
      (let [phase (session/phase (:session @state))]
        (cond
          (and (= :searching phase) (not stopped?))
          (let [stopped (fire! state :chess/stop)]
            (when (:ok stopped) (send! state [:stop]))
            (recur (boolean (:ok stopped))))

          (#{:idle :down} phase)
          true

          (> (System/currentTimeMillis) deadline)
          false

          :else
          (do (Thread/sleep 5) (recur stopped?)))))))

(defn- quit
  "End the session and release the transport. A search in flight is stopped
  and allowed to answer first, so quit does not wait out the search budget;
  the analyse that held it still returns its bestmove. Whatever is already
  gone is cleaned up anyway. A session that had fallen back forgets it: the
  next one tries the preferred options again. The session starts over from
  the machine's initial state; when the engine records traces, the trace
  recorded so far is closed and the next session records a new one."
  [state lock opts]
  (when (pos? (:busy @state 0))
    (stop-and-settle! state (:stop-timeout-ms opts)))
  (locking lock
    (try
      (when (= :stopping (session/phase (:session @state)))
        (fire! state :chess/best-move))
      (when (:ok (fire! state :chess/quit))
        (send! state [:quit]))
      (when-let [^Process process (:process @state)]
        (when-not (.waitFor process 3 TimeUnit/SECONDS)
          (.destroyForcibly process)))
      (catch Exception why-the-quit-was-cut-short
        ;; the pipe may be broken already: nothing more can be said, but the
        ;; process still has to go
        (when why-the-quit-was-cut-short
          (some-> ^Process (:process @state) .destroyForcibly)))))
  (when-let [^Process process (:process @state)]
    (.destroyForcibly process))
  (swap! state #(-> %
                    (cond-> (:record-traces? %)
                      (-> (update :traces (fnil conj [])
                                  {:init session/initial :steps (vec (:trace %))})
                          (dissoc :trace)))
                    (dissoc :process :out :queue :declared :busy
                            :fallback? :fallback-because)
                    (assoc :session session/initial)))
  {:ok {:engine (:id @state) :phase :down}})

(defn- attempt
  "One analyse on the engine as it is configured now: the spec as given, or
  with its :fallback options laid over it once the session has fallen back.
  In fallback the node count is capped at the fallback's :max-nodes, because
  the fallback is the slow way (a CPU backend) and an uncapped search would
  outlive the search budget. The answer then says so under :degraded."
  [state spec opts request]
  (let [fallback  (when (:fallback? @state) (:fallback spec))
        effective (cond-> spec fallback (update :options merge (:options fallback)))
        cap       (:max-nodes fallback)
        limit     (or (:limit request) (:limit opts))
        request   (cond-> request
                    (and cap (not (:movetime-ms limit)) (not (:depth limit)))
                    (assoc :limit {:nodes (min cap (or (:nodes limit) cap))}))
        started   (start state effective opts)]
    (if (:error started)
      started
      (let [answer (analyse state effective opts request)]
        (cond-> answer
          (and fallback (:ok answer))
          (assoc-in [:ok :degraded]
                    {:options (:options fallback)
                     :limit   (:limit request)
                     :because (:fallback-because @state)}))))))

(defn- analyse-with-recovery
  "An analyse that survives an engine which failed under it. `failed!` has
  already released the process, so a relaunch is legal.

  With a :fallback in the spec, the first failure switches the session to it
  for as long as the session lives (quit resets it, so the next session tries
  the preferred options again). Without one, an engine that died is relaunched
  once as it was. Whatever still fails is reported with what the engine said
  both times."
  [state spec opts request]
  (let [answer (attempt state spec opts request)
        broke? (contains? #{:chess/engine-died :chess/engine-error} (:error answer))
        can-fall-back? (and (:fallback spec) (not (:fallback? @state)))]
    (cond
      (and broke? can-fall-back?)
      (do (swap! state assoc :fallback? true
                 :fallback-because (or (last (:engine-said answer)) (name (:error answer))))
          (let [again (attempt state spec opts request)]
            (cond-> again
              (:error again) (assoc :retried true :first-failure (:engine-said answer)))))

      (= :chess/engine-died (:error answer))
      (let [again (attempt state spec opts request)]
        (cond-> again
          (:error again) (assoc :retried true :first-failure (:engine-said answer))))

      :else answer)))

(defrecord UciProcess [spec opts state lock]
  ports/IEngine
  (engine-id [_] (:id spec))
  (start! [_] (locking lock (start state spec opts)))
  (analyse! [_ request]
    (locking lock
      (swap! state update :busy (fnil inc 0))
      (try
        (analyse-with-recovery state spec opts request)
        (finally (swap! state update :busy (fnil dec 1))))))
  (stop! [_]
    ;; Not under the lock: the point is to reach a search that holds it, and
    ;; the machine refuses the stop unless a search is running.
    (let [stopped (fire! state :chess/stop)]
      (when (:ok stopped) (send! state [:stop]))
      stopped))
  (quit! [_] (quit state lock opts)))

(defn engine
  "An IEngine over the UCI program at (:path spec). spec is one entry of
  ports/engine-specs: {:id :path :args :options}. opts overrides `defaults`.
  Nothing is launched until start! or the first analyse!.

  opts :record-traces? true makes the engine keep every step it takes, for
  `traces`. Off by default: the record grows with every step and is never
  trimmed, so it is for tests and evidence runs, not a long-lived engine."
  ([spec] (engine spec {}))
  ([spec opts]
   (let [opts (merge defaults opts)]
     (->UciProcess spec opts
                   (atom (cond-> {:id (:id spec) :session session/initial}
                           (:record-traces? opts) (assoc :record-traces? true)))
                   (Object.)))))

(defn phase
  "The session phase of an engine made by `engine`."
  [^UciProcess engine]
  (session/phase (:session @(:state engine))))

(defn traces
  "Every session the engine has run, as traces of the :chess/engine machine:
  {:init initial-state :steps [{:command transition :input {} :state-after
  state} ...]}, one per session ended by quit!, then the session still open.
  These are the steps the adapter actually took, in order, so a replay of them
  on the machine says whether the adapter only ever did what it allows.

  Answers [] for an engine made without opts :record-traces? true: nothing is
  recorded then."
  [^UciProcess engine]
  (let [{:keys [traces trace]} @(:state engine)]
    (cond-> (vec traces)
      (seq trace) (conj {:init session/initial :steps (vec trace)}))))
