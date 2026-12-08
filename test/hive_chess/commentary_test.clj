(ns hive-chess.commentary-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.commentary :as commentary]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

(def opera
  "Morphy against the Duke of Brunswick and Count Isouard, Paris 1858."
  ["e4" "e5" "Nf3" "d6" "d4" "Bg4" "dxe5" "Bxf3" "Qxf3" "dxe5" "Bc4" "Nf6" "Qb3"
   "Qe7" "Nc3" "c6" "Bg5" "b5" "Nxb5" "cxb5" "Bxb5+" "Nbd7" "O-O-O" "Rd8" "Rxd7"
   "Rxd7" "Rd1" "Qe6" "Bxd7+" "Nxd7" "Qb8+" "Nxb8" "Rd8#"])

(def start (:ok (fen/parse fen/startpos)))

(defn- notes-of [moves]
  (commentary/line-notes start (:uci (:ok (san/line start moves)))))

(defn- comment-of
  "The comment of the 1-based ply of the Opera game."
  [ply]
  (:comment (nth (notes-of opera) (dec ply))))

(deftest every-move-gets-a-comment
  (let [notes (notes-of opera)]
    (is (= 33 (count notes)))
    (is (= opera (mapv :san notes)))
    (is (every? #(not (str/blank? (:comment %))) notes))))

(deftest a-quiet-move-says-where-the-piece-went
  (is (= "Pawn to e4, a centre square." (comment-of 1)))
  (is (= "Pawn to d6." (comment-of 4)))
  (is (str/starts-with? (comment-of 3) "Develops the knight to f3.")))

(deftest a-capture-says-how-the-exchange-stands
  (testing "an undefended pawn is won"
    (is (str/starts-with? (comment-of 7) "Wins the pawn on e5.")))
  (testing "a capture that can be answered is a trade"
    (is (str/starts-with? (comment-of 8)
                          "Takes the knight on f3; the bishop can be taken back: an even trade.")))
  (testing "the answer to a capture on the same square is a recapture"
    (is (str/starts-with? (comment-of 9) "Recaptures on f3.")))
  (testing "a capture that loses material is named as what it may be"
    (is (str/starts-with? (comment-of 25)
                          "Takes the knight on d7, but the rook can be taken there for more: a sacrifice or a mistake."))))

(deftest a-new-threat-is-said-with-the-move-that-made-it
  (is (str/includes? (comment-of 3) "Threatens Nxe5 (wins the pawn on e5)."))
  (testing "a mate threat comes first"
    (is (str/includes? (comment-of 11) "Threatens mate: Qxf7#."))
    (is (= ["Qxf7#" "Bxf7+ (wins the pawn on f7)"] (:new (nth (notes-of opera) 10))))))

(deftest a-standing-threat-is-named-shortly
  (testing "the b7 pawn was already attacked a move ago"
    (is (str/includes? (comment-of 15) "Still there: Qxb7."))
    (is (= ["Qxb7"] (:standing (nth (notes-of opera) 14))))))

(deftest a-pin-the-mover-walked-into-is-said
  (is (str/includes? (comment-of 22)
                     "Pin: the bishop on b5 pins the knight on d7 to the king on e8.")))

(deftest what-the-other-side-can-do-at-once-is-said
  (is (str/includes? (comment-of 6) "White can win material: dxe5 (pawn on e5)."))
  (is (str/includes? (comment-of 32) "White can mate: Rd8#.")))

(deftest checks-and-the-end-of-the-game
  (is (str/includes? (comment-of 21) "Check."))
  (is (= "Rook to d8. Checkmate." (comment-of 33)))
  (testing "a queen left to be taken is said, with the check"
    (is (str/includes? (comment-of 31)
                       "The queen can be taken on b8: a sacrifice or a mistake. Check."))))

(deftest castling-and-promotion
  (is (str/starts-with? (comment-of 23) "Castles queenside."))
  (let [position (:ok (fen/parse "8/P6k/8/8/8/8/8/K7 w - - 0 1"))]
    (is (str/includes? (:comment (commentary/ply-notes position "a7a8q"))
                       "Promotes to a queen."))))

(deftest position-notes-speak-for-both-sides
  (let [position (:position (:ok (san/line start ["e4" "e5" "Bc4" "Nc6" "Qh5" "Nf6"])))
        notes    (commentary/position-notes position)]
    (is (= ["Qxf7#"] (:mates (:to-move notes))))
    (is (= "Nxh5" (:san (first (:captures (:waiting notes))))))
    (is (= (str "White to move can play: Qxf7# (mate); Bxf7+ (wins the pawn on f7). "
                "Black threatens: Nxh5 (wins the queen on h5); Nxe4 (wins the pawn on e4).")
           (:comment notes))))
  (testing "a quiet position says so"
    (is (= "White to move can play: nothing forcing. Black threatens: nothing forcing."
           (:comment (commentary/position-notes start))))))
