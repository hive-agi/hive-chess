(ns hive-chess.survey-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.base :as base]
            [hive-chess.survey :as survey]
            [hive-chess.themes :as themes]))

(def records
  "The three games of the base fixture: two 1. e4 e5 games and one 1. d4."
  (vec (map-indexed (fn [index text]
                      (:ok (base/game-record (str "g" index) "fixture" text)))
                    (base/split-games (slurp (io/resource "base-fixture.pgn"))))))

(def by-id (into {} (map (juxt :id themes/game-themes)) records))

(def queens-gambit (nth records 2))

(defn- row [rows what] (first (filter #(= what (:what %)) rows)))

(deftest game-features-read-the-snapshot-and-the-moves
  (let [features (survey/game-features queens-gambit (get by-id "g2") 24)]
    (testing "a game shorter than the snapshot ply is read at its end"
      (is (contains? features [:piece "white" "bishop" "g5"]))
      (is (contains? features [:piece "black" "king" "g8"]))
      (is (contains? features [:pawn "white" "c4"])))
    (testing "a piece that never left its first square is not a feature"
      (is (not (contains? features [:piece "white" "rook" "a1"])))
      (is (not (contains? features [:pawn "white" "a2"]))))
    (testing "the moves and the castling are features of the side that played them"
      (is (contains? features [:move "white" "d4"]))
      (is (contains? features [:move "black" "O-O"]))
      (is (contains? features [:castle "black" "kingside"])))))

(deftest the-snapshot-ply-bounds-the-moves
  (let [features (survey/game-features queens-gambit [] 2)]
    (is (contains? features [:move "white" "d4"]))
    (is (not (contains? features [:move "white" "c4"])))
    (testing "the pieces are read at that ply too"
      (is (contains? features [:pawn "black" "d5"]))
      (is (not (contains? features [:pawn "white" "c4"]))))
    (testing "castling is read from the whole game"
      (is (contains? features [:castle "black" "kingside"])))))

(deftest a-survey-sets-a-selection-against-the-base
  (let [answer (:ok (survey/survey records by-id [queens-gambit] {}))]
    (is (= 1 (:games answer)))
    (is (= 3 (:base answer)))
    (is (= survey/default-at (:at answer)))
    (is (= {:white 0 :draw 1 :black 0 :white-score 50} (:score answer)))
    (is (= 10 (:plies answer)))
    (testing "what only this game has is distinctive, with its share in the base"
      (is (= {:what "White plays d4" :games 1 :share 100 :base 33 :lift 3.0}
             (row (:distinctive answer) "White plays d4")))
      (is (some? (row (:distinctive answer) "White bishop on g5"))))
    (testing "what the whole base has is typical and not distinctive"
      (is (= 67 (:base (row (:pieces answer) "Black king on g8"))))
      (is (nil? (row (:distinctive answer) "Black king on g8"))))
    (testing "the summary says it in words"
      (is (some #{"White plays d4: 100% of these games, 33% of the base."}
                (:summary answer))))))

(deftest a-survey-of-the-whole-base-has-nothing-distinctive
  (let [answer (:ok (survey/survey records by-id records {}))]
    (is (= 3 (:games answer)))
    (is (empty? (:distinctive answer)))
    (is (= {:white 1 :draw 1 :black 1 :white-score 50} (:score answer)))
    (testing "the most shared features come first"
      (is (= {:what "White plays e4" :games 2 :share 67 :base 67 :lift 1.0}
             (row (:moves answer) "White plays e4")))
      (is (= {:what "Black castles kingside" :games 2 :share 67}
             (select-keys (row (:castling answer) "Black castles kingside")
                          [:what :games :share]))))))

(deftest a-survey-of-no-games-answers-empty
  (let [answer (:ok (survey/survey records by-id [] {}))]
    (is (= 0 (:games answer)))
    (is (= 0 (:plies answer)))
    (is (empty? (:pieces answer)))
    (is (empty? (:distinctive answer)))))

(deftest themes-and-openings-are-features
  (let [tagged (assoc-in queens-gambit [:headers "ECO"] "D35")
        answer (:ok (survey/survey (assoc records 2 tagged)
                                   {"g2" [{:theme :pin :ply 8}]}
                                   [tagged] {:at 4}))]
    (is (= 4 (:at answer)))
    (is (= {:what "Theme: pin" :games 1 :share 100 :base 33 :lift 3.0}
           (row (:themes answer) "Theme: pin")))
    (is (= "Opening: D35" (:what (first (:openings answer)))))))
