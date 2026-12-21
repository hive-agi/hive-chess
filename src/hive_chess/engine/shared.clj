(ns hive-chess.engine.shared
  "One GPU, one search at a time: the engine of the board window and the
  engine of this addon take turns, as under a mutex. JVM boundary.

  The window (the Nibbler fork) usually holds the GPU: it analyses what the
  reader looks at, and it keeps what its engine said about every position of
  its tree. So an analyse asks the window first (control call `lines`):

    1. The window has searched the position enough (:min-nodes): its lines
       are the answer. No second engine runs.
    2. The window SHOWS the position but has searched it too little: it is
       asked to search (`go`) until it has, or :wait-ms passes, and is halted
       again if it was halted before.
    3. Otherwise (another position, or no window): the window is asked to
       step aside (`pause`), the addon's own engine searches with its time
       capped at :cap-ms, and the window is given the GPU back (`resume`).

  A JVM-wide lock is held across each analyse, so two callers never search at
  once either. The answer has the shape of `ports/analyse!` and says under
  :source which engine answered.

  The window is reached through `ask!`, a function of a control call's name
  and arguments answering {:ok reply} or an error (view.control/call! closed
  over the socket), so a test hands its own window."
  (:require [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.game :as game]
            [hive-chess.ports :as ports]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def defaults
  {:min-nodes 20000      ; a window search this deep answers without a search of our own
   :wait-ms   20000      ; how long the window is given to reach :min-nodes on the shown position
   :poll-ms   500
   :cap-ms    20000      ; no search of our own runs longer, whatever depth was asked
   :multipv   1})

(defonce ^{:doc "The GPU. Held across one analyse, by every shared engine of this JVM."}
  gpu
  (Object.))

;; ---------------------------------------------------------------------------
;; The window's lines, in the shape of ports/analyse!

(defn- whole [x] (if (number? x) (long (Math/round (double x))) 0))

(defn- window-line
  "One line of the window's table as a line of the engine port: the score of
  the side to move, WDL per mille, the line's own node count."
  [{:keys [rank pv cp mate wdl n depth]}]
  (cond-> {:multipv (whole rank)
           :depth   (whole depth)
           :nodes   (whole n)
           :pv      (vec pv)
           :score   (if (and (number? mate) (not (zero? mate)))
                      {:kind :mate :value (whole mate)}
                      {:kind :cp :value (whole cp)})}
    (and (sequential? wdl) (= 3 (count wdl))) (assoc :wdl (mapv whole wdl))))

(defn- place-of
  "The place key of the position a request names: :fen with :moves played."
  [{:keys [fen moves]}]
  (let [parsed (fen/parse (if (= :startpos fen) fen/startpos fen))]
    (if (:error parsed)
      parsed
      (let [played (board/play (:ok parsed) (or moves []))]
        (if (:error played)
          played
          {:ok (game/place-key (:ok played))})))))

(defn- window-lines
  "What the window's engine said about `place`, or nil when the window is not
  there or does not hold the position."
  [ask! place multipv]
  (let [answer (ask! "lines" [place (max 1 (or multipv 1))])]
    (when-let [value (get-in answer [:ok :value])]
      (when (map? value) value))))

(defn- enough? [seen min-nodes]
  (and seen (seq (:lines seen)) (>= (whole (:nodes seen)) min-nodes)))

(defn- from-window
  "The window's lines as the answer of an analyse."
  [request seen min-nodes]
  (cond-> {:position {:fen (:fen request) :moves (vec (:moves request))}
           :engine   (str "nibbler:" (or (:engine seen) "engine"))
           :source   :window
           :nodes    (whole (:nodes seen))
           :lines    (mapv window-line (:lines seen))
           :bestmove (first (:pv (first (:lines seen))))}
    (< (whole (:nodes seen)) min-nodes)
    (assoc :degraded {:reason  :window-search-short
                      :nodes   (whole (:nodes seen))
                      :problem "the window's engine had searched this position less than asked"})))

(defn- awaited
  "Ask the window to search the position it shows until :min-nodes, at most
  :wait-ms, starting from what it said already (`seen`). What it said by
  then. A window that was halted is halted again."
  [ask! place multipv seen {:keys [min-nodes wait-ms poll-ms sleep!]}]
  (let [started? (not (:searching seen))]
    (when started? (ask! "go" []))
    (let [deadline (+ (System/currentTimeMillis) wait-ms)
          final    (loop [last-seen seen]
                     (if (or (enough? last-seen min-nodes)
                             (> (System/currentTimeMillis) deadline))
                       last-seen
                       (do (sleep! poll-ms)
                           (recur (or (window-lines ask! place multipv) last-seen)))))]
      (when started? (ask! "halt" []))
      final)))

;; ---------------------------------------------------------------------------
;; Our own engine, capped, while the window stands aside

(defn- capped
  "The request's limit with a time cap laid over it: UCI stops a search at the
  first limit it reaches."
  [limit cap-ms]
  (update (or limit {}) :movetime-ms #(if % (min % cap-ms) cap-ms)))

(defn- own-search
  [local ask! request {:keys [cap-ms]}]
  (let [paused (ask! "pause" [])]
    (try
      (let [answer (ports/analyse! local (update request :limit capped cap-ms))]
        (if (:error answer)
          answer
          (update answer :ok assoc :source :own)))
      (finally
        (when (:ok paused) (ask! "resume" []))))))

;; ---------------------------------------------------------------------------
;; The engine

(defn- analyse [local ask! opts request]
  (locking gpu
    (let [{:keys [min-nodes]} opts
          multipv (or (:multipv request) (:multipv opts))
          place   (place-of request)]
      (if (:error place)
        (ports/analyse! local request)
        (let [place (:ok place)
              seen  (window-lines ask! place multipv)]
          (cond
            (enough? seen min-nodes)
            {:ok (from-window request seen min-nodes)}

            (and seen (:shown seen))
            (let [waited (awaited ask! place multipv seen opts)]
              (if (seq (:lines waited))
                {:ok (from-window request waited min-nodes)}
                (own-search local ask! request opts)))

            :else
            (own-search local ask! request opts)))))))

(defrecord SharedEngine [local ask! opts]
  ports/IEngine
  (engine-id [_] (ports/engine-id local))
  (start! [_] (ports/start! local))
  (analyse! [_ request] (analyse local ask! opts request))
  (stop! [_] (ports/stop! local))
  (quit! [_] (ports/quit! local)))

(defn underlying
  "The addon's own engine of `engine`: the one a shared engine wraps, else
  `engine` itself. Health reads the process's phase there."
  [engine]
  (if (instance? SharedEngine engine) (:local engine) engine))

(defn shared
  "`local` (an IEngine) behind the window reached by `ask!`. opts, all
  optional: :min-nodes :wait-ms :poll-ms :cap-ms :multipv, and :sleep! (how
  to wait between polls; a test hands its own)."
  [local ask! opts]
  (->SharedEngine local ask! (merge defaults
                                    {:sleep! (fn [ms] (Thread/sleep (long ms)))}
                                    opts)))
