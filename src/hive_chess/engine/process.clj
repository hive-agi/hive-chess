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
   :limit                {:nodes 800}})

(defn- fire!
  "Step the session held in the state atom. The refusal, or {:ok state}."
  [state id]
  (let [result (session/fire (:session @state) id)]
    (when (:ok result)
      (swap! state assoc :session (:ok result)))
    result))

(defn- send! [state command]
  (let [^BufferedWriter out (:out @state)]
    (.write out (str (uci/render command) "\n"))
    (.flush out)))

(defn- read-loop
  "Parse the engine's output into the queue until the stream ends, then
  mark the end so that a waiting reader never blocks for a dead engine."
  [^BufferedReader in ^LinkedBlockingQueue queue]
  (try
    (loop []
      (when-let [line (.readLine in)]
        (.put queue (uci/parse-line line))
        (recur)))
    (catch Exception _ nil)
    (finally (.put queue {:uci/kind :eof}))))

(defn- await-kind
  "Take parsed lines until one of `kind` arrives. {:ok {:seen [...] :hit
  line}}, {:error :chess/engine-died} at end of output, or
  {:error :chess/engine-timeout :seen [...]} after timeout-ms."
  [state kind timeout-ms]
  (let [^LinkedBlockingQueue queue (:queue @state)
        deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop [seen []]
      (let [left (- deadline (System/currentTimeMillis))
            line (when (pos? left) (.poll queue left TimeUnit/MILLISECONDS))]
        (cond
          (nil? line)                  {:error :chess/engine-timeout :waiting-for kind :seen seen}
          (= :eof (:uci/kind line))    {:error :chess/engine-died :waiting-for kind}
          (= kind (:uci/kind line))    {:ok {:seen seen :hit line}}
          :else                        (recur (conj seen line)))))))

(defn- release!
  "Destroy the process and forget it. The session goes back to :down through
  the machine's crash transition when it was running."
  [state]
  (when-let [^Process process (:process @state)]
    (.destroyForcibly process))
  (fire! state :chess/crash)
  (swap! state dissoc :process :out :queue :declared))

(defn- failed!
  "An engine that died or stopped answering is released, and the error says so."
  [state error]
  (release! state)
  (assoc error :engine (:id @state)))

(defn- declared
  "What the engine said about itself during the handshake."
  [lines]
  {:name    (:value (first (filter #(and (= :id (:uci/kind %)) (= :name (:field %))) lines)))
   :author  (:value (first (filter #(and (= :id (:uci/kind %)) (= :author (:field %))) lines)))
   :options (into {} (map (juxt :name #(dissoc % :uci/kind :name)))
                  (filter #(= :option (:uci/kind %)) lines))})

(defn- launch! [state {:keys [path args]}]
  (let [process (-> (ProcessBuilder. ^java.util.List (into [(str path)] (map str args)))
                    (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD)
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

(defn- start [state spec opts]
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
          (catch Exception e
            (failed! state {:error :chess/engine-launch-failed
                            :path (:path spec) :problem (ex-message e)})))))))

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
        (catch Exception e
          (failed! state {:error :chess/engine-io :problem (ex-message e)}))))))

(defn- quit [state]
  (when (:process @state)
    (try
      (when (= :searching (session/phase (:session @state)))
        (when (:ok (fire! state :chess/stop))
          (send! state [:stop])
          (when (:ok (await-kind state :bestmove 5000))
            (fire! state :chess/best-move))))
      (when (:ok (fire! state :chess/quit))
        (send! state [:quit]))
      (let [^Process process (:process @state)]
        (when-not (.waitFor process 3 TimeUnit/SECONDS)
          (.destroyForcibly process)))
      (catch Exception _
        (some-> ^Process (:process @state) .destroyForcibly))))
  (swap! state #(-> %
                    (dissoc :process :out :queue :declared)
                    (assoc :session session/initial)))
  {:ok {:engine (:id @state) :phase :down}})

(defrecord UciProcess [spec opts state lock]
  ports/IEngine
  (engine-id [_] (:id spec))
  (start! [_] (locking lock (start state spec opts)))
  (analyse! [_ request]
    (locking lock
      (let [started (start state spec opts)]
        (if (:error started)
          started
          (analyse state spec opts request)))))
  (stop! [_]
    ;; Not under the lock: the point is to reach a search that holds it.
    (let [stopped (fire! state :chess/stop)]
      (when (:ok stopped) (send! state [:stop]))
      stopped))
  (quit! [_] (locking lock (quit state))))

(defn engine
  "An IEngine over the UCI program at (:path spec). spec is one entry of
  ports/engine-specs: {:id :path :args :options}. opts overrides `defaults`.
  Nothing is launched until start! or the first analyse!."
  ([spec] (engine spec {}))
  ([spec opts]
   (->UciProcess spec (merge defaults opts)
                 (atom {:id (:id spec) :session session/initial})
                 (Object.))))

(defn phase
  "The session phase of an engine made by `engine`."
  [^UciProcess engine]
  (session/phase (:session @(:state engine))))
