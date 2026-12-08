(ns hive-chess.themes-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.fen :as fen]
            [hive-chess.themes :as themes]))

(def opera
  ["e4" "e5" "Nf3" "d6" "d4" "Bg4" "dxe5" "Bxf3" "Qxf3" "dxe5" "Bc4" "Nf6" "Qb3"
   "Qe7" "Nc3" "c6" "Bg5" "b5" "Nxb5" "cxb5" "Bxb5+" "Nbd7" "O-O-O" "Rd8" "Rxd7"
   "Rxd7" "Rd1" "Qe6" "Bxd7+" "Nxd7" "Qb8+" "Nxb8" "Rd8#"])

(defn- found
  "The [theme ply] pairs of a game."
  [game]
  (mapv (juxt :theme :ply) (themes/game-themes game)))

(defn- board-of [fen] (:board (:ok (fen/parse fen))))

;; ---------------------------------------------------------------------------
;; One game

(deftest the-opera-game
  (let [occurrences (themes/game-themes {:sans opera :result "1-0"})]
    (is (= [[:pin 22] [:sacrifice 25] [:pin 26] [:sacrifice 31] [:queen-sacrifice 31]
            [:checkmate 33]]
           (mapv (juxt :theme :ply) occurrences)))
    (testing "an occurrence names the move, the side and what is on the board"
      (is (= {:theme :queen-sacrifice :ply 31 :side "white" :san "Qb8+"
              :detail "gives up the queen on b8"}
             (first (filter #(= :queen-sacrifice (:theme %)) occurrences)))))
    (testing "a pin belongs to the side that holds it, whoever moved"
      (is (= {:theme :pin :ply 22 :side "white" :san "Nbd7"
              :detail "the bishop on b5 pins the knight on d7 to the king"}
             (first occurrences))))))

(deftest a-sacrifice-counts-only-for-the-side-that-won
  (is (empty? (filter #(= :sacrifice (first %))
                      (found {:sans opera :result "0-1"}))))
  (is (empty? (filter #(= :sacrifice (first %))
                      (found {:sans opera :result "1/2-1/2"})))))

(deftest mating-patterns
  (testing "a plain mate"
    (is (= [[:checkmate 4]] (found {:sans ["f3" "e5" "g4" "Qh4#"] :result "0-1"}))))
  (testing "a back-rank mate"
    (is (= #{:checkmate :back-rank-mate :rook-endgame}
           (set (map first (found {:start "6k1/5ppp/8/8/8/8/8/R5K1 w - - 0 1"
                                   :sans ["Ra8#"] :result "1-0"}))))))
  (testing "a smothered mate"
    (is (contains? (set (map first (found {:start "6rk/6pp/8/6N1/8/8/8/6K1 w - - 0 1"
                                           :sans ["Nf7#"] :result "1-0"})))
                   :smothered-mate)))
  (testing "a mate is not also called a fork of the king and what stands by it"
    (is (not-any? #(= :fork (first %)) (found {:sans opera :result "1-0"})))))

(deftest special-moves
  (testing "en passant"
    (is (= [[:en-passant 5]] (found {:sans ["e4" "a6" "e5" "d5" "exd6"] :result "*"}))))
  (testing "a promotion, and an underpromotion beside it"
    (is (= #{:promotion :queen-endgame}
           (set (map first (found {:start "8/P6k/8/8/8/8/8/K7 w - - 0 1"
                                   :sans ["a8=Q"] :result "*"})))))
    (is (= #{:promotion :underpromotion :rook-endgame}
           (set (map first (found {:start "8/P6k/8/8/8/8/8/K7 w - - 0 1"
                                   :sans ["a8=R"] :result "*"}))))))
  (testing "castling on opposite wings, at the second castle"
    (is (= [[:opposite-castling 13]]
           (filter #(= :opposite-castling (first %))
                   (found {:sans ["d4" "Nf6" "Nc3" "g6" "Bf4" "Bg7" "Qd2" "O-O" "f3"
                                  "d6" "e4" "c6" "O-O-O" "b5"]
                           :result "*"}))))))

(deftest checks
  (testing "a discovered check"
    (is (= [[:discovered-check 1]]
           (found {:start "4k3/8/8/8/4N3/8/8/4R1K1 w - - 0 1" :sans ["Nc3+"] :result "*"}))))
  (testing "a double check is a discovered check with a second checker"
    (is (= #{:discovered-check :double-check}
           (set (map first (found {:start "4k3/8/8/8/4N3/8/8/4R1K1 w - - 0 1"
                                   :sans ["Nd6+"] :result "*"})))))))

(deftest a-fork-and-a-skewer
  (is (= [:fork 1]
         (first (found {:start "r3k3/8/8/1N6/8/8/8/4K3 w - - 0 1"
                        :sans ["Nc7+"] :result "*"}))))
  (is (= [:skewer 1]
         (first (found {:start "4k2q/8/8/8/8/8/8/R3K3 w - - 0 1"
                        :sans ["Ra8+"] :result "*"})))))

(deftest a-game-that-does-not-replay-shows-nothing
  (is (= [] (themes/game-themes {:sans ["e4" "Ke3"] :result "*"})))
  (is (= [] (themes/game-themes {:start "not a fen" :sans ["e4"] :result "*"}))))

;; ---------------------------------------------------------------------------
;; Endgames

(deftest endgame-classes
  (is (nil? (themes/endgame-class (board-of fen/startpos))))
  (is (= :pawn-endgame (themes/endgame-class (board-of "8/5k2/8/8/3P4/8/8/6K1 w - - 0 1"))))
  (is (nil? (themes/endgame-class (board-of "8/5k2/8/8/8/8/8/6K1 w - - 0 1"))))
  (is (= :rook-endgame (themes/endgame-class (board-of "8/5k2/8/8/3P4/8/r7/R5K1 w - - 0 1"))))
  (is (= :queen-endgame (themes/endgame-class (board-of "8/5k2/8/8/3Q4/8/q7/6K1 w - - 0 1"))))
  (is (= :knight-endgame (themes/endgame-class (board-of "8/5k2/8/8/3N4/8/n7/6K1 w - - 0 1"))))
  (is (= :opposite-bishops-endgame
         (themes/endgame-class (board-of "8/5k2/8/8/3B4/8/4b3/6K1 w - - 0 1"))))
  (is (= :bishop-endgame
         (themes/endgame-class (board-of "8/5k2/8/8/3B4/8/3b4/6K1 w - - 0 1"))))
  (is (= :bishop-vs-knight-endgame
         (themes/endgame-class (board-of "8/5k2/8/8/3B4/8/3n4/6K1 w - - 0 1"))))
  (is (= :rook-vs-minor-endgame
         (themes/endgame-class (board-of "8/5k2/8/8/3R4/8/3n4/6K1 w - - 0 1"))))
  (is (= :queen-vs-rook-endgame
         (themes/endgame-class (board-of "8/5k2/8/8/3Q4/8/3r4/6K1 w - - 0 1"))))
  (testing "mixed pieces are no endgame of these kinds"
    (is (nil? (themes/endgame-class (board-of "8/5k2/8/8/3QR3/8/3r4/6K1 w - - 0 1"))))))

(deftest an-endgame-counts-once-the-game-stays-in-it
  (testing "four positions in a row"
    (is (= [[:pawn-endgame 1]]
           (found {:start "8/5k2/8/8/3P4/8/8/6K1 w - - 0 1"
                   :sans ["d5" "Ke7" "Kf2" "Kd6"] :result "*"}))))
  (testing "a rook endgame the game passes through in one move does not count"
    (is (= [[:pawn-endgame 2]]
           (found {:start "8/5k2/8/8/3P4/8/r7/RK6 b - - 0 1"
                   :sans ["Rxa1+" "Kxa1" "Ke6" "Kb2" "Kd5"] :result "*"})))))

;; ---------------------------------------------------------------------------
;; A base

(def records
  [{:id "opera" :headers {"White" "Morphy" "Black" "Allies" "Date" "1858.??.??"}
    :result "1-0" :sans opera}
   {:id "fools" :headers {"White" "A" "Black" "B"} :result "0-1"
    :sans ["f3" "e5" "g4" "Qh4#"]}
   {:id "quiet" :headers {"White" "C" "Black" "D"} :result "1/2-1/2" :sans ["e4" "e5"]}])

(def by-id (into {} (map (juxt :id themes/game-themes)) records))

(deftest counts-say-how-many-games-show-a-theme
  (let [counted (themes/counts by-id)]
    (is (= {:theme :checkmate :games 2 :occurrences 2 :about "the game ended in mate"}
           (first counted)))
    (is (= {:theme :pin :games 1 :occurrences 2}
           (select-keys (first (filter #(= :pin (:theme %)) counted))
                        [:theme :games :occurrences])))
    (testing "a theme no game shows is not listed"
      (is (not-any? #(= :smothered-mate (:theme %)) counted)))))

(deftest study-picks-the-occurrences-of-a-theme
  (let [answer (:ok (themes/study records by-id {:theme "checkmate"}))]
    (is (= :checkmate (:theme answer)))
    (is (= 2 (:total answer)))
    (is (= 2 (:games answer)))
    (is (= {:game "opera" :white "Morphy" :black "Allies" :result "1-0"
            :date "1858.??.??" :ply 33 :at 32 :side "white" :san "Rd8#"}
           (first (:occurrences answer))))))

(deftest study-narrows-by-side-winner-and-limit
  (is (= ["fools"]
         (mapv :game (:occurrences (:ok (themes/study records by-id
                                                      {:theme :checkmate :side "Black"}))))))
  (testing "a pin the winner held"
    (is (= 2 (:total (:ok (themes/study records by-id {:theme "pin" :won true}))))))
  (testing "the limit caps what is answered, not what is counted"
    (let [answer (:ok (themes/study records by-id {:theme "pin" :limit 1}))]
      (is (= 2 (:total answer)))
      (is (= 1 (count (:occurrences answer)))))))

(deftest study-refuses-an-unknown-theme
  (let [refusal (themes/study records by-id {:theme "zugzwang"})]
    (is (= :chess/unknown-theme (:error refusal)))
    (is (some #{"fork"} (:known refusal)))))

(deftest a-theme-is-named-in-any-spelling
  (is (= :back-rank-mate (themes/theme-key "back_rank_mate")))
  (is (= :back-rank-mate (themes/theme-key "Back-Rank-Mate")))
  (is (= :fork (themes/theme-key :fork)))
  (is (nil? (themes/theme-key nil)))
  (is (nil? (themes/theme-key "nope"))))

(deftest every-theme-of-the-catalog-has-a-meaning
  (is (apply distinct? (map first themes/catalog)))
  (is (every? (fn [[theme about]] (and (keyword? theme) (seq about))) themes/catalog)))
