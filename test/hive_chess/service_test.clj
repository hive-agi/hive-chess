(ns hive-chess.service-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.ports :as ports]
            [hive-chess.service :as service]))

;; ---------------------------------------------------------------------------
;; Doubles. No engine process: the engine answers a canned Analysis and keeps
;; the request it was handed; the view keeps the document it was shown.

(def canned
  {:engine "fake"
   :lines [{:multipv 1 :depth 5 :nodes 100 :score {:kind :cp :value 31}
            :pv ["e2e4" "e7e5"]}]
   :bestmove "e2e4"})

(defn- fake-engine
  "An IEngine that answers `answer` (an ok Analysis map, or an error value)
  and stores every request in `seen`."
  ([seen] (fake-engine seen {:ok canned}))
  ([seen answer]
   (reify ports/IEngine
     (engine-id [_] "fake")
     (start! [_] {:ok {:name "Fake" :author "test" :options {}}})
     (analyse! [_ request] (swap! seen conj request) answer)
     (stop! [_] {:ok nil})
     (quit! [_] {:ok nil}))))

(defn- recording-view
  "An IBoardView that stores the document in `seen`."
  [seen]
  (reify ports/IBoardView
    (view-id [_] :fake)
    (show! [_ document] (swap! seen conj document) {:ok {:view :fake}})))

(defn- requests [] (atom []))

;; ---------------------------------------------------------------------------
;; eval-text

(deftest eval-text-centipawns
  (testing "White to move"
    (is (= "+0.31" (service/eval-text :w {:kind :cp :value 31})))
    (is (= "-1.20" (service/eval-text :w {:kind :cp :value -120})))
    (is (= "0.00" (service/eval-text :w {:kind :cp :value 0}))))
  (testing "Black to move: the engine's own view is flipped"
    (is (= "-0.31" (service/eval-text :b {:kind :cp :value 31})))
    (is (= "+1.20" (service/eval-text :b {:kind :cp :value -120})))
    (is (= "0.00" (service/eval-text :b {:kind :cp :value 0}))))
  (testing "the hundredths are always two digits"
    (is (= "+0.05" (service/eval-text :w {:kind :cp :value 5})))
    (is (= "-0.07" (service/eval-text :w {:kind :cp :value -7})))
    (is (= "+3.40" (service/eval-text :w {:kind :cp :value 340})))))

(deftest eval-text-mate
  (testing "the side to move mates"
    (is (= "+M3" (service/eval-text :w {:kind :mate :value 3})))
    (is (= "-M2" (service/eval-text :b {:kind :mate :value 2}))))
  (testing "the side to move is mated"
    (is (= "-M2" (service/eval-text :w {:kind :mate :value -2})))
    (is (= "+M3" (service/eval-text :b {:kind :mate :value -3})))))

;; ---------------------------------------------------------------------------
;; position

(deftest position-describes
  (let [answer (service/position {:moves ["e4" "e5"]})
        described (:ok answer)]
    (is (= "white" (:turn described)))
    (is (false? (:check described)))
    (is (nil? (:result described)))
    (is (= "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"
           (:fen described)))
    (testing "the diagram puts rank 8 first and an empty square is a dot"
      (is (str/starts-with? (:board described) "8 r n b q k b n r\n"))
      (is (str/ends-with? (:board described) "\n  a b c d e f g h"))
      (is (str/includes? (:board described) "\n4 . . . . P . . .\n")))
    (testing "the legal moves of the side to move are named in SAN"
      (is (= 29 (count (:legal described))))
      (is (some #{"Nf3"} (:legal described))))
    (testing "the line played is written out numbered"
      (is (= "1. e4 e5" (:played described))))))

(deftest position-of-a-mate
  (let [described (:ok (service/position {:moves ["f3" "e5" "g4" "Qh4"]}))]
    (is (= "checkmate" (:result described)))
    (is (true? (:check described)))
    (is (empty? (:legal described)))
    (is (= "1. f3 e5 2. g4 Qh4#" (:played described)))))

(deftest position-of-a-stalemate
  (let [described (:ok (service/position {:fen "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"}))]
    (is (= "stalemate" (:result described)))
    (is (empty? (:legal described)))))

(deftest position-of-the-start
  (let [described (:ok (service/position {}))]
    (is (= 20 (count (:legal described))))
    (is (nil? (:played described)))
    (is (= "white" (:turn described)))))

(deftest position-refusals-are-values
  (is (= :chess/invalid-fen (:error (service/position {:fen "bad fen here"}))))
  (let [refusal (service/position {:moves ["e4" "e5" "Ke3"]})]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= 2 (:ply refusal)))
    (is (= ["e4" "e5"] (:played refusal))))
  (testing "a fixed FEN plus moves plays from that FEN"
    (is (= :chess/illegal-san
           (:error (service/position {:fen "8/8/8/8/8/8/8/K1k5 w - - 0 1"
                                      :moves ["e4"]}))))))

;; ---------------------------------------------------------------------------
;; line

(deftest line-takes-san-and-uci-alike
  (let [answer (service/line {:moves ["e4" "e7e5" "Nf3" "b8c6" "Bb5"]})
        checked (:ok answer)]
    (is (= ["e2e4" "e7e5" "g1f3" "b8c6" "f1b5"] (:uci checked)))
    (is (= ["e4" "e5" "Nf3" "Nc6" "Bb5"] (:san checked)))
    (is (= "1. e4 e5 2. Nf3 Nc6 3. Bb5" (:moves checked)))
    (is (= "r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b KQkq - 3 3"
           (:fen checked)))
    (testing "the reached position is described like any other"
      (is (= "black" (:turn checked)))
      (is (= 30 (count (:legal checked))))
      (is (some #{"Qe7"} (:legal checked))))))

(deftest line-refusal-names-the-ply-and-what-was-played
  (let [refusal (service/line {:moves ["e4" "e5" "Ke3"]})]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= 2 (:ply refusal)) "the 0-based index of the refused move")
    (is (= ["e4" "e5"] (:played refusal)))
    (is (= "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"
           (:fen refusal)))
    (is (= 29 (count (:legal refusal))) "and what was legal there")
    (is (some #{"Nf3"} (:legal refusal)))))

(deftest line-of-an-empty-list-is-the-start
  (let [checked (:ok (service/line {}))]
    (is (= [] (:uci checked)))
    (is (= "" (:moves checked)))))

(deftest line-refuses-a-bad-fen-before-any-move
  (is (= :chess/invalid-fen (:error (service/line {:fen "nonsense" :moves ["e4"]})))))

;; ---------------------------------------------------------------------------
;; analyse

(deftest analyse-hands-the-engine-the-start-and-uci-moves
  (let [seen  (requests)
        answer (service/analyse (fake-engine seen) {:moves ["e4" "e5"] :multipv 2 :nodes 500})
        sent  (first @seen)]
    (is (= 1 (count @seen)))
    (testing "the root FEN is the one the request started from, unmoved"
      (is (= "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" (:fen sent))))
    (testing "the moves arrive in UCI"
      (is (= ["e2e4" "e7e5"] (:moves sent))))
    (is (= 2 (:multipv sent)))
    (is (= {:nodes 500} (:limit sent)))
    (is (:ok answer))))

(deftest analyse-limits
  (let [seen (requests)]
    (service/analyse (fake-engine seen) {:movetime-ms 250})
    (is (= {:movetime-ms 250} (:limit (first @seen))))
    (service/analyse (fake-engine seen) {:depth 8})
    (is (= {:depth 8} (:limit (last @seen))))))

(deftest analyse-dresses-every-line
  (let [seen   (requests)
        engine (fake-engine seen
                            {:ok {:engine "fake"
                                  :lines [{:multipv 1 :score {:kind :cp :value 20} :pv ["e7e5" "g1f3"]}]
                                  :bestmove "e7e5"}})
        answer (:ok (service/analyse engine {:moves ["e4"]}))
        line   (first (:lines answer))]
    (testing "the SAN is from the analysed position, numbered on from it"
      (is (= ["e5" "Nf3"] (:san line)))
      (is (= "1... e5 2. Nf3" (:moves line))))
    (testing "the eval is from White's point of view, so Black's plus is a minus"
      (is (= "-0.20" (:eval line))))
    (testing "the UCI tail is the part of the pv that was legal"
      (is (= ["e7e5" "g1f3"] (:uci line))))
    (testing "the answer describes the analysed position, Black to move after 1. e4"
      (is (= "black" (:turn answer)))
      (is (= "e5" (:best answer)))
      (is (= "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"
             (:fen answer))))))

(deftest analyse-cuts-an-illegal-pv-tail
  (let [engine (fake-engine (requests)
                            {:ok {:engine "fake"
                                  :lines [{:multipv 1 :score {:kind :cp :value 31}
                                           :pv ["e2e4" "e7e5" "g1f3" "zzz9" "d2d4"]}]}})
        line   (first (:lines (:ok (service/analyse engine {}))))]
    (is (= ["e4" "e5" "Nf3"] (:san line)) "the legal prefix only")
    (is (= ["e2e4" "e7e5" "g1f3"] (:uci line)))
    (is (= "1. e4 e5 2. Nf3" (:moves line)))))

(deftest analyse-of-a-pv-that-is-illegal-at-once
  (let [engine (fake-engine (requests)
                            {:ok {:engine "fake"
                                  :lines [{:multipv 1 :score {:kind :mate :value -2} :pv ["aaaa"]}]}})
        line   (first (:lines (:ok (service/analyse engine {}))))]
    (is (= [] (:san line)))
    (is (= "" (:moves line)))
    (is (= "-M2" (:eval line)))))

(deftest analyse-passes-an-engine-refusal-through
  (let [refusal {:error :chess/engine-refused :problem "not now"}
        answer  (service/analyse (fake-engine (requests) refusal) {})]
    (is (= refusal answer))))

(deftest analyse-of-a-finished-position-never-calls-the-engine
  (let [seen (requests)]
    (testing "checkmate"
      (let [refusal (service/analyse (fake-engine seen) {:moves ["f3" "e5" "g4" "Qh4"]})]
        (is (= :chess/game-over (:error refusal)))
        (is (= "checkmate" (:result refusal)))))
    (testing "stalemate"
      (let [refusal (service/analyse (fake-engine seen)
                                     {:fen "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"})]
        (is (= :chess/game-over (:error refusal)))
        (is (= "stalemate" (:result refusal)))))
    (is (= [] @seen) "the engine was asked nothing")))

(deftest analyse-of-a-bad-fen-never-calls-the-engine
  (let [seen (requests)
        refusal (service/analyse (fake-engine seen) {:fen "8/8/8/8/8/8/8/K1k5 x - - 0 1"})]
    (is (= :chess/invalid-fen (:error refusal)))
    (is (= [] @seen))))

(deftest analyse-of-an-illegal-move-never-calls-the-engine
  (let [seen (requests)]
    (is (= :chess/illegal-san (:error (service/analyse (fake-engine seen) {:moves ["Ke2"]}))))
    (is (= [] @seen))))

;; ---------------------------------------------------------------------------
;; annotate

(deftest annotate-writes-a-mark-as-a-nag
  (let [pgn (get-in (service/annotate {:moves ["e4"] :annotations [{:at 1 :mark "!?"}]})
                    [:ok :pgn])]
    (is (str/includes? pgn "1. e4 $5"))))

(deftest annotate-writes-a-comment
  (let [pgn (get-in (service/annotate {:moves ["e4"] :annotations [{:at 1 :comment "a } b"}]})
                    [:ok :pgn])]
    (is (str/includes? pgn "1. e4 {a ) b}"))))

(deftest annotate-checks-a-variation-from-the-position-before-its-move
  (testing "at move 2 it is Black's turn, so a Black move is legal there"
    (let [pgn (get-in (service/annotate {:moves ["e4" "e5"]
                                          :annotations [{:at 2 :variations [{:moves ["d5"]}]}]})
                      [:ok :pgn])]
      (is (str/includes? pgn "1. e4 e5 ( 1... d5 )"))))
  (testing "and a White move is not"
    (is (= :chess/illegal-san
           (:error (service/annotate {:moves ["e4" "e5"]
                                      :annotations [{:at 2 :variations [{:moves ["Nf3"]}]}]}))))))

(deftest annotate-refuses-an-illegal-variation-move
  (let [refusal (service/annotate {:moves ["e4" "e5"]
                                   :annotations [{:at 1 :variations [{:moves ["d4"]}
                                                                     {:moves ["Nf3" "Ke3"]}]}]})]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= 1 (:at refusal)) "the mainline move the variation hangs off")
    (is (= 1 (:variation refusal)) "and which of its variations")
    (is (= 1 (:ply refusal)))
    (is (= ["Nf3"] (:played refusal)))
    (is (= 20 (count (:legal refusal))) "what was legal before the bad move")
    (is (some #{"Nc6"} (:legal refusal)))))

(deftest annotate-refuses-an-empty-variation
  (is (= :chess/empty-variation
         (:error (service/annotate {:moves ["e4"] :annotations [{:at 1 :variations [{}]}]})))))

(deftest annotate-refuses-an-unknown-mark
  (let [refusal (service/annotate {:moves ["e4"] :annotations [{:at 1 :mark "x"}]})]
    (is (= :chess/unknown-mark (:error refusal)))
    (is (= 1 (:at refusal)))))

(deftest annotate-refuses-an-at-outside-the-mainline
  (testing "zero"
    (is (= :chess/annotation-out-of-range
           (:error (service/annotate {:moves ["e4"] :annotations [{:at 0}]})))))
  (testing "past the last move, and the refusal says how many there are"
    (let [refusal (service/annotate {:moves ["e4" "e5"] :annotations [{:at 7}]})]
      (is (= :chess/annotation-out-of-range (:error refusal)))
      (is (= [7] (:at refusal)))
      (is (= 2 (:moves refusal)))))
  (testing "on a game with no moves at all"
    (is (= :chess/annotation-out-of-range
           (:error (service/annotate {:moves [] :annotations [{:at 1}]})))))
  (testing "an annotation without :at"
    (is (= :chess/annotation-out-of-range
           (:error (service/annotate {:moves ["e4"] :annotations [{"comment" "x"}]}))))))

(deftest annotate-headers-and-game-comment
  (let [pgn (get-in (service/annotate {:moves ["e4"]
                                       :headers {"White" "Kasparov" "Result" "1-0"}
                                       :comment "a study"})
                    [:ok :pgn])]
    (is (str/includes? pgn "[White \"Kasparov\"]"))
    (is (str/includes? pgn "[Result \"1-0\"]"))
    (testing "the game comment sits before the first move"
      (is (str/includes? pgn "\n\n{a study} 1. e4 1-0")))
    (testing "and stays ahead of the SetUp and FEN tags of a foreign start"
      (let [pgn (get-in (service/annotate {:fen "8/8/8/8/8/8/8/K1k5 w - - 0 1"
                                           :moves ["Ka2"]})
                        [:ok :pgn])]
        (is (str/includes? pgn "[SetUp \"1\"]\n[FEN \"8/8/8/8/8/8/8/K1k5 w - - 0 1\"]"))))))

(deftest annotate-answers-the-position-and-the-moves-too
  (let [answer (:ok (service/annotate {:moves ["e4"]}))]
    (is (= "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1" (:fen answer)))
    (is (= "1. e4" (:moves answer)))))

(deftest annotate-refuses-a-bad-mainline-first
  (let [refusal (service/annotate {:moves ["e4" "Ke3"] :annotations [{:at 1 :mark "!"}]})]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= 1 (:ply refusal)))))

;; ---------------------------------------------------------------------------
;; show

(deftest show-hands-the-view-the-pgn
  (let [shown  (atom [])
        answer (service/show (recording-view shown)
                             {:moves ["e4" "e5"]
                              :annotations [{:at 1 :mark "!" :comment "best"}]})]
    (is (= 1 (count @shown)) "the view was shown exactly one document")
    (is (= (get-in answer [:ok :pgn]) (:pgn (first @shown)))
        "and it is the rendered PGN, whole")
    (is (= {1 "! best"} (:comments (first @shown)))
        "with the comments beside it by ply, the mark in front")
    (is (= "1. e4 $1 {best} 1... e5 *"
           (str/trim (last (str/split (:pgn (first @shown)) #"\n\n")))))
    (is (= :fake (:view (:ok answer))))
    (testing "the annotate answer comes back with it"
      (is (= "1. e4 e5" (get-in answer [:ok :moves]))))))

(deftest show-hands-the-view-the-ply-and-the-spoken-comments
  (let [shown (atom [])]
    (service/show (recording-view shown)
                  {:moves ["e4" "e5" "Nf3"] :at 2 :comment "hello"
                   :annotations [{:at 2 :mark "?!" :comment "bad"
                                  :variations [{:moves ["c5"] :comment "Sicilian"}]}]})
    (is (= 2 (:at (first @shown))) "the ply the board stands on")
    (is (= {0 "hello" 2 "?! bad\nInstead: c5 (Sicilian)"} (:comments (first @shown)))
        "the game comment is ply 0, a variation is spelled out under its move"))
  (testing "a game without comments carries none"
    (let [shown (atom [])]
      (service/show (recording-view shown) {:moves ["e4"]})
      (is (not (contains? (first @shown) :comments)))
      (is (not (contains? (first @shown) :at))))))

(deftest show-never-calls-the-view-for-a-refused-request
  (let [shown (atom [])]
    (is (= :chess/illegal-san (:error (service/show (recording-view shown) {:moves ["Ke3"]}))))
    (is (= [] @shown))))

(deftest show-passes-a-view-refusal-through
  (let [view   (reify ports/IBoardView
                 (view-id [_] :broken)
                 (show! [_ _] {:error :chess/no-view :problem "no window"}))
        answer (service/show view {:moves ["e4"]})]
    (is (= :chess/no-view (:error answer)))))

;; ---------------------------------------------------------------------------
;; engines

(deftest engines-asks-the-catalog
  (let [catalog (reify ports/IEngineCatalog
                  (engine-specs [_] {:ok [{:id "lc0" :path "/usr/games/lc0" :args []}]}))]
    (is (= {:ok [{:id "lc0" :path "/usr/games/lc0" :args []}]} (service/engines catalog)))))
