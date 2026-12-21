(ns hive-chess.engine.shared-test
  "The shared engine against a stand-in window and a recording engine: when the
  window's lines answer, when the window is asked to search, and when our own
  engine searches with the window paused and its time capped."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.engine.shared :as shared]
            [hive-chess.fen :as fen]
            [hive-chess.ports :as ports]))

(def start-place
  "The place key of the initial position."
  "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w 1")

(def after-e4-place "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b 1")

(defn- table
  "What the window says about a position it holds."
  [{:keys [nodes shown searching] :or {shown true searching false}}]
  {:fen       fen/startpos
   :shown     shown
   :running   searching
   :searching searching
   :engine    "leela"
   :nodes     nodes
   :lines     [{:rank 1 :move "e2e4" :pv ["e2e4" "e7e5" "g1f3"] :san ["e4" "e5" "Nf3"]
                :cp 31.4 :mate 0 :wdl [120 800 80] :n 1500000 :depth 0 :leelaish true}
               {:rank 2 :move "d2d4" :pv ["d2d4" "d7d5"] :san ["d4" "d5"]
                :cp 25 :mate 0 :wdl [110 810 80] :n 200000 :depth 0 :leelaish true}]})

(defn- window
  "A stand-in window. `held` maps a place to a function of the number of
  `lines` asks so far answering the table, or nil when the window does not
  hold that place. Every call is kept in `calls`."
  [calls held]
  (let [asks (atom 0)]
    (fn [call args]
      (swap! calls conj [call args])
      (case call
        "lines" (if-let [answer (get held (first args))]
                  {:ok {:id 1 :ok true :value (answer (swap! asks inc))}}
                  {:error :chess/view-refused :problem "no such place in the tree"})
        {:ok {:id 1 :ok true}}))))

(defn- no-window [calls]
  (fn [call args]
    (swap! calls conj [call args])
    {:error :chess/view-unreachable :problem "nothing listens there"}))

(defn- engine
  "A recording engine: every analyse is kept, and answers one line."
  [seen]
  (reify ports/IEngine
    (engine-id [_] "lc0")
    (start! [_] {:ok {:name "Lc0"}})
    (analyse! [_ request]
      (swap! seen conj request)
      {:ok {:position {:fen (:fen request) :moves (:moves request)}
            :engine   "lc0"
            :lines    [{:multipv 1 :depth 12 :nodes 9000 :pv ["e7e5"]
                        :score {:kind :cp :value -20}}]
            :bestmove "e7e5"}})
    (stop! [_] {:ok true})
    (quit! [_] {:ok true})))

(def quick {:sleep! (fn [_] nil) :min-nodes 20000 :wait-ms 1000})

(deftest a-position-the-window-searched-enough-is-answered-from-its-table
  (let [calls (atom [])
        seen  (atom [])
        e     (shared/shared (engine seen)
                             (window calls {start-place (fn [_] (table {:nodes 1700000}))})
                             quick)
        a     (:ok (ports/analyse! e {:fen fen/startpos :moves [] :multipv 2
                                      :limit {:depth 18}}))]
    (is (= :window (:source a)))
    (is (empty? @seen) "no search of our own ran")
    (is (= "e2e4" (:bestmove a)))
    (testing "the window's lines in the shape of the engine port"
      (is (= {:multipv 1 :depth 0 :nodes 1500000 :pv ["e2e4" "e7e5" "g1f3"]
              :score {:kind :cp :value 31} :wdl [120 800 80]}
             (first (:lines a))))
      (is (= 2 (count (:lines a)))))
    (is (not (contains? a :degraded)))
    (is (= [["lines" [start-place 2]]] @calls))))

(deftest another-position-is-searched-by-our-engine-with-the-window-paused
  (let [calls (atom [])
        seen  (atom [])
        e     (shared/shared (engine seen)
                             (window calls {start-place (fn [_] (table {:nodes 1700000}))})
                             quick)
        a     (:ok (ports/analyse! e {:fen fen/startpos :moves ["e2e4"]
                                      :limit {:depth 18}}))]
    (is (= :own (:source a)))
    (testing "the GPU is handed over and back"
      (is (= ["lines" "pause" "resume"] (mapv first @calls)))
      (is (= [after-e4-place 1] (second (first @calls)))))
    (testing "whatever depth was asked, the search is capped in time"
      (is (= {:depth 18 :movetime-ms 20000} (:limit (first @seen)))))
    (testing "a shorter time than the cap is kept"
      (ports/analyse! e {:fen fen/startpos :moves ["e2e4"] :limit {:movetime-ms 1500}})
      (is (= {:movetime-ms 1500} (:limit (second @seen)))))))

(deftest the-shown-position-searched-too-little-is-searched-by-the-window
  (let [calls (atom [])
        seen  (atom [])
        e     (shared/shared (engine seen)
                             (window calls {start-place
                                            (fn [n] (table {:nodes (* n 8000)
                                                            :searching (> n 1)}))})
                             quick)
        a     (:ok (ports/analyse! e {:fen fen/startpos :moves []}))]
    (is (= :window (:source a)))
    (is (empty? @seen))
    (is (>= (:nodes a) 20000))
    (testing "a halted window is started, then halted again"
      (is (= "go" (first (second @calls))))
      (is (= "halt" (first (last @calls)))))))

(deftest a-window-that-stays-short-answers-what-it-has-and-says-so
  (let [calls (atom [])
        e     (shared/shared (engine (atom []))
                             (window calls {start-place (fn [_] (table {:nodes 900 :searching true}))})
                             (assoc quick :wait-ms 0))
        a     (:ok (ports/analyse! e {:fen fen/startpos :moves []}))]
    (is (= :window (:source a)))
    (is (= :window-search-short (get-in a [:degraded :reason])))
    (testing "a window that was already searching is not halted"
      (is (not-any? #{"go" "halt"} (map first @calls))))))

(deftest without-a-window-our-engine-searches-capped
  (let [calls (atom [])
        seen  (atom [])
        e     (shared/shared (engine seen) (no-window calls) quick)
        a     (:ok (ports/analyse! e {:fen fen/startpos :moves []}))]
    (is (= :own (:source a)))
    (is (= {:movetime-ms 20000} (:limit (first @seen))))
    (testing "nothing was paused, so nothing is resumed"
      (is (= ["lines" "pause"] (mapv first @calls))))))
