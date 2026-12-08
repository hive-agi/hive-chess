(ns hive-chess.tactics-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]
            [hive-chess.tactics :as tactics]))

(defn- at
  "The position of a FEN, or the one a list of moves reaches from the start."
  [fen-or-moves]
  (if (string? fen-or-moves)
    (:ok (fen/parse fen-or-moves))
    (:position (:ok (san/line (:ok (fen/parse fen/startpos)) fen-or-moves)))))

(defn- sq [name] (fen/square-index name))

;; ---------------------------------------------------------------------------
;; Attackers

(deftest attackers-names-every-attacking-square
  (let [board (:board (at ["e4" "e5" "Bc4" "Nc6" "Qh5" "Nf6"]))]
    (testing "queen and bishop both bear on f7"
      (is (= #{(sq "c4") (sq "h5")} (set (board/attackers board (sq "f7") :w)))))
    (testing "only the king defends it"
      (is (= [(sq "e8")] (board/attackers board (sq "f7") :b))))
    (testing "a blocked line attacks nothing"
      (is (empty? (board/attackers board (sq "a7") :w))))))

;; ---------------------------------------------------------------------------
;; The exchange on a square

(deftest exchange-counts-the-captures-both-ways
  (testing "an undefended piece is won whole"
    (let [board (:board (at "4k3/8/8/3n4/8/8/8/3RK3 w - - 0 1"))]
      (is (= 3 (tactics/exchange board (sq "d5") :w)))))
  (testing "a rook does not take a defended knight"
    (let [board (:board (at "4k3/8/4p3/3n4/8/8/8/3RK3 w - - 0 1"))]
      (is (= 0 (tactics/exchange board (sq "d5") :w)))
      (is (= -2 (tactics/capture-gain board (sq "d1") (sq "d5"))))))
  (testing "a pawn takes a defended knight and comes out ahead"
    (let [board (:board (at "4k3/8/4p3/3n4/4P3/8/8/4K3 w - - 0 1"))]
      (is (= 2 (tactics/exchange board (sq "d5") :w)))))
  (testing "a pinned piece captures nothing"
    (let [board (:board (at "4r1k1/8/8/3q4/4N3/8/8/4K3 w - - 0 1"))]
      (is (empty? (tactics/capturers board (sq "d5") :w))))))

(deftest material-leaves-the-kings-out
  (is (= {:w 39 :b 39} (tactics/material (:board (at []))))))

;; ---------------------------------------------------------------------------
;; Threats

(deftest threats-of-the-scholars-mate
  (let [found (tactics/threats (at ["e4" "e5" "Bc4" "Nc6" "Qh5" "Nf6"]) :w)]
    (is (= ["Qxf7#"] (:mates found)))
    (testing "the mate is not listed again as a capture"
      (is (= ["Bxf7+"] (mapv :san (:captures found)))))
    (is (= {:piece "pawn" :square "f7" :with "bishop" :gain 1}
           (select-keys (first (:captures found)) [:piece :square :with :gain])))))

(deftest threats-of-the-side-not-to-move
  (testing "Black is not to move, and still threatens the queen"
    (let [found (tactics/threats (at ["e4" "e5" "Qh5" "Nf6"]) :b)]
      (is (= "Nxh5" (:san (first (:captures found)))))
      (is (= 9 (:gain (first (:captures found))))))))

(deftest threats-while-the-other-side-is-in-check
  (testing "no legal moves can be listed, the captures still are"
    (let [found (tactics/threats (at "r3k3/2N5/8/8/8/8/8/4K3 b - - 0 1") :w)]
      (is (empty? (:mates found)))
      (is (= "Nxa8" (:san (first (:captures found))))))))

(deftest a-knight-fork
  (let [found (tactics/threats (at "r3k3/2N5/8/8/8/8/8/4K3 b - - 0 1") :w)]
    (is (= [{:piece "knight" :square "c7"
             :targets [{:piece "king" :square "e8"} {:piece "rook" :square "a8"}]}]
           (:forks found)))))

(deftest a-fork-needs-two-real-targets-and-a-safe-forker
  (testing "a pawn beside a piece is no fork"
    (is (empty? (:forks (tactics/threats (at "4k3/p7/8/1N6/8/8/8/3rK3 w - - 0 1") :w)))))
  (testing "nor is a forking piece that is simply taken"
    (is (empty? (:forks (tactics/threats (at "r2bk3/2N5/8/8/8/8/8/4K3 b - - 0 1") :w))))))

(deftest an-absolute-pin
  (let [found (tactics/threats
               (at "r1bqkbnr/ppp2ppp/2np4/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b KQkq - 1 3")
               :w)]
    (is (= [{:piece "bishop" :square "b5"
             :pinned {:piece "knight" :square "c6"}
             :to {:piece "king" :square "e8"}
             :absolute? true}]
           (:pins found)))))

(deftest a-skewer-through-the-king
  (let [found (tactics/threats (at "R3k2q/8/8/8/8/8/8/4K3 b - - 0 1") :w)]
    (is (= [{:piece "rook" :square "a8"
             :front {:piece "king" :square "e8"}
             :back {:piece "queen" :square "h8"}}]
           (:skewers found)))))

(deftest a-relative-pin
  (let [found (tactics/relative-pins (at "3qk3/8/8/8/8/3n4/8/3RK3 w - - 0 1") :w)]
    (is (= {:piece "rook" :square "d1"} (select-keys (first found) [:piece :square])))
    (is (= {:piece "knight" :square "d3"} (:pinned (first found))))
    (is (= {:piece "queen" :square "d8"} (:to (first found))))))

(deftest a-promotion-is-a-threat
  (is (= ["a8=Q"] (:promotions (tactics/threats (at "8/P6k/8/8/8/8/8/K7 w - - 0 1") :w)))))

;; ---------------------------------------------------------------------------
;; One move

(deftest move-facts-of-a-trade
  (let [facts (tactics/move-facts (at ["e4" "e5" "Nf3" "Nc6" "Bb5" "a6"]) "b5c6")]
    (is (= "Bxc6" (:san facts)))
    (is (= "bishop" (:piece facts)))
    (is (= "knight" (:captured facts)))
    (is (= 3 (:retake facts)))
    (is (= 0 (:net facts)))
    (is (false? (:check? facts)))))

(deftest move-facts-of-a-piece-left-to-be-taken
  (testing "a queen moved where a knight takes it gives up nine"
    (let [facts (tactics/move-facts (at ["e4" "e5" "Qh5" "Nf6"]) "h5g5")]
      (is (nil? (:captured facts)))
      (is (= 0 (:retake facts))))
    (let [facts (tactics/move-facts (at ["e4" "e5" "Qh5" "Nf6"]) "h5h4")]
      (is (= 0 (:retake facts))))
    (let [facts (tactics/move-facts (at ["e4" "e5" "Qh5" "Nf6"]) "h5g4")]
      (is (= 9 (:retake facts)))
      (is (= -9 (:net facts))))))

(deftest move-facts-of-the-special-moves
  (testing "castling"
    (let [facts (tactics/move-facts (at ["e4" "e5" "Nf3" "Nc6" "Bc4" "Bc5"]) "e1g1")]
      (is (= :kingside (:castle facts)))
      (is (= "O-O" (:san facts)))))
  (testing "en passant takes a pawn that is not on the arrival square"
    (let [facts (tactics/move-facts (at ["e4" "a6" "e5" "d5"]) "e5d6")]
      (is (true? (:en-passant? facts)))
      (is (= "pawn" (:captured facts)))))
  (testing "a promotion wins the difference"
    (let [facts (tactics/move-facts (at "8/P6k/8/8/8/8/8/K7 w - - 0 1") "a7a8q")]
      (is (= "queen" (:promotion facts)))
      (is (= 8 (:net facts))))))

(deftest move-facts-of-checks
  (testing "a discovered check names the piece behind"
    (let [facts (tactics/move-facts (at "4k3/8/8/8/4N3/8/8/4R1K1 w - - 0 1") "e4c3")]
      (is (true? (:check? facts)))
      (is (= {:piece "rook" :square "e1"} (:discovered-check facts)))
      (is (false? (:double-check? facts)))))
  (testing "a double check has two checkers"
    (let [facts (tactics/move-facts (at "4k3/8/8/8/4N3/8/8/4R1K1 w - - 0 1") "e4d6")]
      (is (true? (:double-check? facts)))))
  (testing "checkmate and stalemate are told apart from check"
    (is (true? (:checkmate? (tactics/move-facts (at ["f3" "e5" "g4"]) "d8h4"))))
    (is (true? (:stalemate? (tactics/move-facts (at "7k/8/5QK1/8/8/8/8/8 w - - 0 1") "f6f7"))))))

(deftest motifs-agree-with-threats
  (let [position (at "r3k3/2N5/8/8/8/8/8/4K3 b - - 0 1")]
    (is (= (select-keys (tactics/threats position :w) [:forks :pins :skewers])
           (tactics/motifs (:board position) :w)))))
