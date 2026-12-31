(ns hive-chess.base-test
  "The pure core of the game base: splitting, records, the index, exploring and
  finding. The fixture is three short games, two of them opening alike."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.base :as base]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

(def ^:private fixture
  (slurp (io/resource "base-fixture.pgn")))

(defn- games []
  (base/split-games fixture))

(defn- fields
  "The space-separated fields of a text."
  [text]
  (str/split text #" "))

(defn- records
  "The records of the fixture, keyed by their order in it."
  []
  (mapv (fn [i text] (:ok (base/game-record (str "g" i) "fixture" text i)))
        (range)
        (games)))

;; ---------------------------------------------------------------------------
;; Splitting

(deftest split-counts-the-games
  (is (= 3 (count (games))))
  (is (str/starts-with? (first (games)) "[Event \"Base Fixture One\"]"))
  (testing "and every text is one whole game, ending in its own result"
    (doseq [[i text] (map-indexed vector (games))]
      (is (str/ends-with? (str/trim text)
                          (nth ["1-0" "0-1" "1/2-1/2"] i)))
      (is (not (str/blank? text))))))

(deftest split-ignores-a-bracket-inside-a-comment
  (let [text (str "[Event \"One\"]\n\n1. e4 {the next dump starts at\n"
                  "[Event \"nested one\"]\n"
                  "but this is still one comment} e5 *\n")
        found (base/split-games text)]
    (is (= 1 (count found)))
    (is (str/includes? (first found) "nested one"))))

(deftest split-of-an-empty-text-is-empty
  (is (= [] (base/split-games "")))
  (is (= [] (base/split-games "  \n \n"))))

;; ---------------------------------------------------------------------------
;; Records

(defn- key-of
  "The position key of a FEN."
  [text]
  (base/position-key (:ok (fen/parse text))))

(deftest a-record-keeps-one-key-per-ply-and-the-final-one
  (let [record (first (records))]
    (is (= 14 (:plies record)))
    (is (= 15 (count (:keys record))) "one more key than plies")
    (testing "the first key is the start position"
      (is (= (key-of fen/startpos) (first (:keys record)))))
    (testing "a key is a 64-bit long, of the record's key-version"
      (is (every? #(instance? Long %) (:keys record)))
      (is (= base/key-version (:key-version record))))))

(deftest a-key-ignores-the-move-counters-and-an-unusable-en-passant
  (is (= (key-of "8/8/8/8/8/8/8/K1k5 w - - 0 1") (key-of "8/8/8/8/8/8/8/K1k5 w - - 37 80"))
      "the counters are not part of what a position is")
  (is (= (key-of "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1")
         (key-of "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq - 0 1"))
      "no black pawn can take on e3, so the square says nothing")
  (testing "and each of the four fields tells two positions apart"
    (let [k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR w KQkq f6 0 3")]
      (is (not= k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 3")) "en passant")
      (is (not= k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR w KQkq - 0 3")) "a usable en passant")
      (is (not= k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR w Kkq f6 0 3")) "castling")
      (is (not= k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPP1PPP/RNBQKBNR b KQkq - 0 3")) "side")
      (is (not= k (key-of "rnbqkbnr/ppp1p1pp/8/3pPp2/8/8/PPPPKPPP/RNBQ1BNR w kq f6 0 3")) "placement"))))

(deftest a-record-keeps-the-headers-and-the-result
  (let [record (second (records))]
    (is (= "Grace Hopper" (get-in record [:headers "White"])))
    (is (= "0-1" (:result record)))
    (is (= "fixture" (:source record)))
    (is (= "g1" (:id record)))))

(deftest a-record-follows-only-the-mainline
  (let [text "[Event \"variations\"]\n\n1. e4 {main} ( 1. d4 d5 ) e5 *\n"
        record (:ok (base/game-record "v" "test" text))]
    (is (= ["e4" "e5"] (:sans record)))
    (is (= 3 (count (:keys record))))))

(deftest a-broken-game-is-a-refusal-with-its-index
  (let [refusal (base/game-record "b" "test" "[Event \"bad\"]\n\n1. e4 Ke3 *\n" 7)]
    (is (= :chess/illegal-move-in-pgn (:error refusal)))
    (is (= 7 (:index refusal)))))

(deftest a-game-that-does-not-parse-is-a-refusal
  (let [refusal (base/game-record "b" "test" "[Event \"bad\"\n\n1. e4 *\n")]
    (is (= :chess/invalid-pgn (:error refusal)))))

(deftest a-game-from-a-fen-starts-there
  (let [text (str "[Event \"endgame\"]\n[SetUp \"1\"]\n"
                  "[FEN \"8/8/8/8/8/8/8/K1k5 w - - 0 1\"]\n\n1. Ka2 *\n")
        record (:ok (base/game-record "e" "test" text))]
    (is (= "8/8/8/8/8/8/8/K1k5 w - - 0 1" (:start record)))
    (testing "the second key is after the one move, Black to move"
      (is (= (key-of "8/8/8/8/8/8/K7/2k5 b - - 1 1") (second (:keys record)))))))

;; ---------------------------------------------------------------------------
;; The index

(defn- start-key [] (base/position-key (:ok (fen/parse fen/startpos))))

(deftest the-index-counts-moves-under-the-game-result
  (let [index (base/index (records))
        cell  (get (base/cells index (start-key)) "e4")]
    (is (= 2 (count (:games cell))) "two games opened 1. e4")
    (is (= ["g0" "g1"] (:games cell)))
    (is (= 1 (:white cell)))
    (is (= 1 (:black cell)))
    (is (= 0 (:draw cell)))
    (testing "and d4 was played in the one drawn game"
      (is (= 1 (get-in (base/cells index (start-key)) ["d4" :draw]))))))

(deftest the-index-is-keyed-by-the-position-before-the-move
  (let [index (base/index (records))
        second-key (get-in (first (records)) [:keys 1])
        cell (get (base/cells index second-key) "e5")]
    (is (= 2 (count (:games cell)))
        "the key of the position after 1. e4 hangs on the move then played")))

(deftest a-transposition-is-one-key
  (let [a (str "[Event \"a\"]\n[White \"W\"]\n[Black \"B\"]\n[Result \"1-0\"]\n\n"
               "1. Nf3 d5 2. d4 Nf6 3. c4 1-0\n")
        b (str "[Event \"b\"]\n[White \"X\"]\n[Black \"Y\"]\n[Result \"0-1\"]\n\n"
               "1. d4 Nf6 2. Nf3 d5 3. c4 0-1\n")
        found (mapv (fn [i text] (:ok (base/game-record (str "t" i) "t" text)))
                    (range) [a b])
        index (base/index found)
        shared (get-in found [0 :keys 4])]
    (is (= shared (get-in found [1 :keys 4])) "both move orders reach one position")
    (testing "and the key is one, so its one move is counted for both games"
      (is (= 2 (count (get-in (base/cells index shared) ["c4" :games]))))
      (is (= 1 (get-in (base/cells index shared) ["c4" :white])) "the game White won")
      (is (= 1 (get-in (base/cells index shared) ["c4" :black])) "and the one Black won"))))

(deftest index-into-adds-records-as-if-indexed-together
  (let [[a b c] (records)]
    (is (= (base/index [a b c]) (base/index-into (base/index [a]) [b c])))
    (is (= (base/index [a b c]) (base/index-into (base/index [a b]) [c])))
    (is (= (base/index [a b c]) (base/index-into (base/index []) [a b c])))
    (is (= (base/index [a b c]) (base/index-into base/empty-index [a b c])))
    (testing "and index is index-into of nothing"
      (is (= (base/index [a b]) (base/index-into base/empty-index [a b]))))))

(deftest the-index-holds-ids-not-records
  (let [index (base/index (records))]
    (is (= ["g0" "g1" "g2"] (:ids index)))
    (is (every? string? (:sans index)))
    (is (every? #(instance? Long %) (:keys index)))
    (is (= (count (:keys index)) (count (:postings index))
           (reduce + (map :plies (records)))))))

(deftest a-compact-record-drops-the-pgn-and-answers-the-same
  (let [record (first (records))
        lean   (base/compact record)]
    (is (nil? (:pgn lean)))
    (is (= (:keys record) (:keys lean)))
    (is (= (:sans record) (:sans lean)))
    (is (= (base/index [record]) (base/index [lean])))))

;; ---------------------------------------------------------------------------
;; explore

(defn- explored [key]
  (:ok (base/explore (base/index (records)) (records) key)))

(deftest explore-orders-by-count-and-totals
  (let [answer (explored (start-key))]
    (is (= 3 (:total answer)) "three plies were played from the start")
    (is (= ["e4" "d4"] (map :san (:moves answer))) "most played first")
    (is (= [2 1] (map :count (:moves answer))))
    (testing "a move scores half when its games were a win and a loss"
      (is (= 50 (get-in answer [:moves 0 :score]))))
    (testing "and half for a drawn one"
      (is (= 50 (get-in answer [:moves 1 :score]))))
    (testing "the games behind a move come with it"
      (is (= ["g0" "g1"] (map :id (get-in answer [:moves 0 :games]))))
      (is (= "Ada Lovelace" (get-in answer [:moves 0 :games 0 :white]))))))

(deftest explore-of-an-unreached-position-is-empty
  (is (= {:total 0 :moves []} (explored (key-of "8/8/8/8/8/8/8/K1k5 w - - 0 1")))))

(deftest explore-score-reading
  (let [index (base/index (records))
        cell  (get (base/cells index (start-key)) "e4")]
    (testing "one win, one loss scores fifty"
      (is (= 50 (quot (+ (* 100 (:white cell)) (* 50 (:draw cell)))
                      (+ (:white cell) (:draw cell) (:black cell))))))))

;; ---------------------------------------------------------------------------
;; find-games

(defn- found [query]
  (:ok (base/find-games (records) query)))

(deftest find-games-by-player
  (testing "as White names only the game she had White in"
    (is (= ["g0"] (map :id (:games (found {:white "lovelace"}))))))
  (testing "as either side names both her games"
    (is (= ["g0" "g1"] (map :id (:games (found {:player "LOVELACE"}))))))
  (testing "as Black names the one she had Black in"
    (is (= ["g1"] (map :id (:games (found {:black "ada"})))))))

(deftest find-games-by-event-year-and-result
  (is (= 3 (:total (found {:event "fixture"}))))
  (is (= 1 (:total (found {:event "one"}))))
  (is (= 3 (:total (found {:year 2024}))))
  (is (= 0 (:total (found {:year 1999}))))
  (is (= ["g1"] (map :id (:games (found {:result "0-1"})))))
  (is (= ["g2"] (map :id (:games (found {:result "1/2-1/2"}))))))

(deftest find-games-by-opening
  (is (= ["g0" "g1"] (map :id (:games (found {:opening-sans ["e4" "e5"]})))))
  (is (= ["g0"] (map :id (:games (found {:opening-sans ["e4" "e5" "Nf3" "Nc6"
                                                       "Bb5"]}))))
      "the third White move differs between the two games")
  (is (= [] (:games (found {:opening-sans ["e4" "d4"]})))
      "the moves must be the first ones, in order")
  (is (= ["g2"] (map :id (:games (found {:opening-sans ["d4"]}))))))

(deftest find-games-takes-filters-together
  (is (= ["g1"] (map :id (:games (found {:player "lovelace" :result "0-1"}))))))

(deftest find-games-is-capped-at-fifty
  (let [many (vec (repeat 60 (first (records))))]
    (is (= 60 (:total (:ok (base/find-games many {})))))
    (is (= 50 (count (:games (:ok (base/find-games many {}))))))))

;; ---------------------------------------------------------------------------
;; The summary shape

(deftest a-summary-names-what-the-game-is
  (is (= {:id "g2" :white "Barbara Liskov" :black "Frances Allen"
          :result "1/2-1/2" :date "2024.03.03" :event "Base Fixture Three"
          :round "3"}
         (base/summary (nth (records) 2)))))

(deftest a-legality-check-holds-for-san
  (testing "the fixture is legal from the start"
    (is (:ok (san/line (:ok (fen/parse fen/startpos)) ["e4" "e5"])))))
