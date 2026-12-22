(ns hive-chess.engine-process-test
  "The UCI subprocess adapter, driven by the scripted engine in
  test/resources/fake-uci.sh: mode ok answers at once, slow answers only when
  told to stop, die exits in the middle of a search. One ^:live test runs a
  real Lc0."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.engine.process :as process]
            [hive-chess.ports :as ports])
  (:import (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(def ^:private script
  (.getAbsolutePath (io/file "test/resources" "fake-uci.sh")))

(defn- fake
  "An engine over the scripted UCI engine in `mode`, with `opts` over defaults."
  [mode & [opts]]
  (process/engine {:id "fake" :path "bash" :args [script mode]} (or opts {})))

(defn- state [engine] @(:state engine))

(defn- queue
  "The parsed-output queue of a launched engine."
  ^LinkedBlockingQueue [engine]
  (:queue (state engine)))

(defn- drain!
  "Discard everything already parsed from the engine."
  [engine]
  (loop [] (when (.poll (queue engine)) (recur))))

(defn- await-phase
  "Poll until the engine reports `phase`, at most `timeout-ms`: a condition
  wait, so a fast machine costs one poll and a slow one does not race."
  [engine phase timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond
        (= phase (process/phase engine)) true
        (> (System/currentTimeMillis) deadline) false
        :else (do (Thread/sleep 5) (recur))))))

(defn- no-answer-within?
  "True when the engine writes nothing for `timeout-ms`."
  [engine timeout-ms]
  (nil? (.poll (queue engine) timeout-ms TimeUnit/MILLISECONDS)))

(deftest a-search-answers-its-bestmove-and-lines
  (let [engine (fake "ok")]
    (try
      (let [answer (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})
            analysis (:ok answer)]
        (is (nil? (:error answer)))
        (is (= "fake" (:engine analysis)))
        (is (= {:fen :startpos :moves []} (:position analysis)))
        (is (= "e2e4" (:bestmove analysis)))
        (testing "the deepest pv of each multipv, one here"
          (is (= 1 (count (:lines analysis))))
          (is (= {:multipv 1 :depth 2 :nodes 30 :score {:kind :cp :value 25}
                  :pv ["e2e4" "e7e5" "g1f3"]}
                 (first (:lines analysis)))))
        (testing "the machine is back at rest with the position still set"
          (is (= :idle (process/phase engine)))
          (is (zero? (:bestmove-owed (:session (state engine)))))
          (is (true? (:position-set (:session (state engine))))))
        (testing "a second search runs on the same process"
          (let [pid (.pid ^Process (:process (state engine)))
                again (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})]
            (is (= "e2e4" (:bestmove (:ok again))))
            (is (= pid (.pid ^Process (:process (state engine)))))
            (is (= :idle (process/phase engine))))))
      (finally (ports/quit! engine)))))

(deftest start-is-idempotent-while-idle
  (let [engine (fake "ok")]
    (try
      (is (= {:name "Fake 1.0" :author "hive-chess tests"
              :options {"MultiPV" {:type :spin :default "1" :min 1 :max 5}}}
             (:ok (ports/start! engine))))
      (let [pid (.pid ^Process (:process (state engine)))]
        (testing "a second start! hands back what the engine declared, no new process"
          (is (map? (:ok (ports/start! engine))))
          (is (= pid (.pid ^Process (:process (state engine)))))
          (is (= :idle (process/phase engine)))))
      (finally (ports/quit! engine)))))

(deftest a-search-that-outlives-its-budget-is-stopped
  (let [engine (fake "slow" {:search-timeout-ms 300 :stop-timeout-ms 3000})]
    (try
      (ports/start! engine)
      (drain! engine)
      (let [began (System/currentTimeMillis)
            answer (ports/analyse! engine {:fen :startpos :limit {:nodes 1000}})]
        (testing "the wait really was the timeout, not an immediate reply"
          (is (>= (- (System/currentTimeMillis) began) 250)))
        (testing "the stop the timeout sent is answered with the second pv"
          (is (= "d2d4" (:bestmove (:ok answer))))
          (is (= ["d2d4"] (:pv (first (get-in answer [:ok :lines]))))))
        (testing "the machine took the stop and is idle again"
          (is (= :idle (process/phase engine)))
          (is (zero? (:bestmove-owed (:session (state engine)))))
          (is (true? (:position-set (:session (state engine))))))
        (testing "and the session searches again"
          (is (= "d2d4" (:bestmove (:ok (ports/analyse! engine {:fen :startpos})))))))
      (finally (ports/quit! engine)))))

(deftest a-dead-engine-is-reported-and-may-be-relaunched
  (let [engine (fake "die")]
    (try
      (let [answer (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})]
        (is (= :chess/engine-died (:error answer)))
        (is (= "fake" (:engine answer)))
        (is (= :bestmove (:waiting-for answer)))
        (testing "nothing is left behind, the session is back at the initial state"
          (is (= :down (process/phase engine)))
          (is (nil? (:process (state engine))))
          (is (= {:phase :down :position-set false :bestmove-owed 0}
                 (:session (state engine))))))
      (testing "the next search relaunches the process instead of giving up"
        (let [again (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})]
          (is (= :chess/engine-died (:error again)))
          (is (= :down (process/phase engine)))
          (is (nil? (:process (state engine))))))
      (testing "an explicit start! hands back the declared engine"
        (is (= "Fake 1.0" (:name (:ok (ports/start! engine)))))
        (is (= :idle (process/phase engine)))
        (is (some? (:process (state engine)))))
      (finally (ports/quit! engine)))))

(deftest an-engine-that-dies-at-rest-is-noticed-by-the-next-search
  (let [engine (process/engine {:id "dying" :path "bash"
                                :args ["-c" "echo uciok; echo readyok; sleep 0.2"]})]
    (try
      (is (map? (:ok (ports/start! engine))))
      (await-phase engine :idle 5000)
      (testing "the process exits on its own while the session rests at idle"
        (let [^Process gone (:process (state engine))]
          (is (loop [n 0] (cond (not (.isAlive gone)) true
                                (> n 1000) false
                                :else (do (Thread/sleep 2) (recur (inc n)))))
              "the scripted engine exited")
          (is (= :idle (process/phase engine))
              "the adapter does not notice the exit while it rests")))
      (testing "so the next search must answer engine-died, not an io failure"
        (let [answer (ports/analyse! engine {:fen :startpos :limit {:nodes 5}})]
          (is (= :chess/engine-died (:error answer)) (str answer))
          (is (nil? (:problem answer)))
          (is (= "dying" (:engine answer)))
          (is (= :down (process/phase engine)))
          (is (nil? (:process (state engine))))))
      (testing "and the one after that relaunches a fresh process"
        (let [again (ports/analyse! engine {:fen :startpos :limit {:nodes 5}})]
          (is (= :chess/engine-died (:error again)))))
      (finally (ports/quit! engine)))))

(deftest a-path-that-is-not-an-engine-fails-the-launch
  (let [engine (process/engine {:id "ghost" :path "/nonexistent/lc0-nowhere" :args []})
        answer (ports/start! engine)]
    (is (= :chess/engine-launch-failed (:error answer)))
    (is (= "/nonexistent/lc0-nowhere" (:path answer)))
    (is (string? (:problem answer)))
    (is (pos? (count (:problem answer))))
    (testing "the session is back down and holds nothing"
      (is (= :down (process/phase engine)))
      (is (nil? (:process (state engine))))
      (is (= {:phase :down :position-set false :bestmove-owed 0}
             (:session (state engine))))
      (is (= :chess/engine-launch-failed (:error (ports/start! engine)))))))

(deftest an-engine-made-without-recording-records-nothing
  (let [engine (fake "ok")]
    (try
      (is (= "e2e4" (:bestmove (:ok (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})))))
      (testing "an open session keeps no trace"
        (is (not (contains? (state engine) :trace)))
        (is (= [] (process/traces engine))))
      (finally (ports/quit! engine))))
  (testing "a closed session leaves none either"
    (let [engine (fake "ok")]
      (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})
      (ports/quit! engine)
      (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})
      (ports/quit! engine)
      (is (not-any? #(contains? (state engine) %) [:trace :traces :record-traces?]))
      (is (= [] (process/traces engine))))))

(deftest quit-is-idempotent-and-releases-the-process
  (let [engine (fake "ok")]
    (ports/start! engine)
    (let [running ^Process (:process (state engine))]
      (is (.isAlive running))
      (is (= {:ok {:engine "fake" :phase :down}} (ports/quit! engine)))
      (is (false? (.isAlive running)))
      (is (= :down (process/phase engine)))
      (is (nil? (:process (state engine))))
      (is (= {:ok {:engine "fake" :phase :down}} (ports/quit! engine)))
      (is (= :down (process/phase engine))))))

(deftest a-quit-session-relaunches-on-the-next-command
  (let [engine (fake "ok")]
    (try
      (ports/start! engine)
      (ports/quit! engine)
      (is (= :down (process/phase engine)))
      (testing "analyse! brings a quit session back rather than refusing"
        (let [answer (ports/analyse! engine {:fen :startpos :limit {:nodes 5}})]
          (is (= "e2e4" (:bestmove (:ok answer))))
          (is (= :idle (process/phase engine)))))
      (testing "and start! hands back the declared engine again"
        (is (= "Fake 1.0" (:name (:ok (ports/start! engine))))))
      (finally (ports/quit! engine)))))

(deftest quit-after-a-search-in-flight-ends-the-session
  (let [engine (fake "slow" {:search-timeout-ms 60000 :stop-timeout-ms 3000})]
    (try
      (ports/start! engine)
      (drain! engine)
      (let [searching (future (ports/analyse! engine {:fen :startpos}))
            began (System/currentTimeMillis)]
        (is (await-phase engine :searching 5000) "the search started")
        (testing "quit ends the session cleanly and releases the process"
          (is (= :down (:phase (:ok (ports/quit! engine)))))
          (is (= :down (process/phase engine)))
          (is (nil? (:process (state engine)))))
        (testing "quit stops the search itself instead of waiting out the budget"
          (is (< (- (System/currentTimeMillis) began) 10000)))
        (is (= "d2d4" (:bestmove (:ok @searching)))))
      (finally (ports/quit! engine)))))

(deftest stop-while-idle-is-refused-and-writes-nothing
  (let [engine (fake "slow" {:search-timeout-ms 300 :stop-timeout-ms 3000})]
    (try
      (ports/start! engine)
      (drain! engine)
      (let [refusal (ports/stop! engine)]
        (is (= :chess/engine-refused (:error refusal)))
        (is (= :chess/stop (:transition refusal)))
        (is (= :idle (:phase refusal)))
        (is (string? (:problem refusal)))
        (is (= :idle (process/phase engine))))
      (testing "nothing was written, so nothing comes back"
        (is (no-answer-within? engine 300)))
      (testing "the next search is the one a stop would answer"
        (is (= "d2d4" (:bestmove (:ok (ports/analyse! engine {:fen :startpos}))))))
      (finally (ports/quit! engine)))))

;; ---------------------------------------------------------------------------
;; The real engine

(def ^:private lc0 "/usr/games/lc0")

(def ^:private engines-file
  (io/file (System/getProperty "user.home") ".config" "Nibbler" "engines.json"))

(defn- lc0-entry
  "The Nibbler entry for lc0: its args and its options."
  []
  (get (json/read-str (slurp engines-file)) lc0))

(deftest ^:live lc0-answers-two-lines-with-a-wdl-apiece
  (if-not (.exists (io/file lc0))
    ;; the runner fails a test without an assertion, so the skip states its reason
    (is (not (.exists (io/file lc0))) "live engine test skipped: no lc0 here")
    (let [entry (lc0-entry)
          engine (process/engine {:id "lc0" :path lc0
                                  :args (vec (get entry "args"))
                                  :options (get entry "options")})]
      (try
        (is (map? (:ok (ports/start! engine))))
        (let [answer (ports/analyse! engine {:fen :startpos :multipv 2
                                             :limit {:nodes 200}})
              lines (get-in answer [:ok :lines])]
          (is (nil? (:error answer)) (str answer))
          (is (= 2 (count lines)))
          (is (= [1 2] (mapv :multipv lines)))
          (is (every? (comp seq :pv) lines) "every pv has a move")
          (is (every? #(= 1000 (reduce + (vals (:wdl %)))) lines)
              "win plus draw plus loss is a thousand permille")
          (is (every? #(pos? (get-in % [:wdl :win])) lines)))
        (is (= :idle (process/phase engine)))
        (finally (ports/quit! engine))))))
