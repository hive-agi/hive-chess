(ns hive-chess.board-test
  (:require [clojure.test :refer [deftest is testing are]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

(defn- pos [fen] (:ok (fen/parse fen)))

(def kiwipete "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1")
(def position-3 "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1")
(def position-5 "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8")

;; ---------------------------------------------------------------------------
;; FEN

(deftest fen-round-trip
  (are [text] (= text (fen/emit (pos text)))
    fen/startpos
    kiwipete
    position-3
    position-5
    "rnbqkbnr/pppp1ppp/8/4p3/4P3/8/PPPP1PPP/RNBQKBNR w KQkq e6 0 2"
    "8/8/8/8/8/8/8/K1k5 b - - 99 150"))

(deftest fen-leniency
  (is (= fen/startpos (fen/emit (pos :startpos))))
  (testing "the two counters may be left out"
    (is (= "8/8/8/8/8/8/8/K1k5 w - - 0 1" (fen/emit (pos "8/8/8/8/8/8/8/K1k5 w - -"))))))

(deftest fen-refusals-name-the-field
  (are [field text] (= field (:field (fen/parse text)))
    :fields     "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR"
    :fields     ""
    :placement  "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1"
    :placement  "rnbqkbnr/ppppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    :placement  "rnbqkbnr/pppxpppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    :placement  "rnbq1bnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    :turn       "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR x KQkq - 0 1"
    :castling   "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQxq - 0 1"
    :en-passant "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq e4 0 1"
    :halfmove   "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - -1 1"
    :fullmove   "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 0")
  (is (= :chess/invalid-fen (:error (fen/parse nil)))))

(deftest squares
  (is (= "a1" (fen/square-name 0)))
  (is (= "e4" (fen/square-name 28)))
  (is (= "h8" (fen/square-name 63)))
  (is (= (range 64) (map (comp fen/square-index fen/square-name) (range 64))))
  (is (nil? (fen/square-index "i9")))
  (is (nil? (fen/square-index "e"))))

;; ---------------------------------------------------------------------------
;; Move generation: perft against the published counts

(deftest perft-start-position
  (is (= [20 400 8902 197281] (mapv #(board/perft (pos :startpos) %) [1 2 3 4]))))

(deftest perft-kiwipete
  (is (= [48 2039 97862] (mapv #(board/perft (pos kiwipete) %) [1 2 3]))))

(deftest perft-position-3
  (is (= [14 191 2812 43238] (mapv #(board/perft (pos position-3) %) [1 2 3 4]))))

(deftest perft-position-5
  (is (= [44 1486 62379] (mapv #(board/perft (pos position-5) %) [1 2 3]))))

;; ---------------------------------------------------------------------------
;; Making moves

(deftest make-move-updates-the-whole-position
  (testing "a double push sets the en passant square and resets the clock"
    (is (= "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"
           (fen/emit (:ok (board/make-move (pos :startpos) "e2e4"))))))
  (testing "a quiet piece move advances the clock; Black's move advances the move number"
    (is (= "rnbqkb1r/pppppppp/5n2/8/8/5N2/PPPPPPPP/RNBQKB1R w KQkq - 2 2"
           (fen/emit (:ok (board/play (pos :startpos) ["g1f3" "g8f6"])))))))

(deftest en-passant
  (let [p (:ok (board/play (pos :startpos) ["e2e4" "a7a6" "e4e5" "d7d5" "e5d6"]))]
    (is (= "rnbqkbnr/1pp1pppp/p2P4/8/8/8/PPPP1PPP/RNBQKBNR b KQkq - 0 3" (fen/emit p)))))

(deftest castling
  (let [p (pos "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1")]
    (is (= "r3k2r/8/8/8/8/8/8/R4RK1 b kq - 1 1" (fen/emit (:ok (board/make-move p "e1g1")))))
    (is (= "r3k2r/8/8/8/8/8/8/2KR3R b kq - 1 1" (fen/emit (:ok (board/make-move p "e1c1")))))
    (testing "moving a rook ends that side's right; capturing a rook ends the other's"
      (is (= "r3k2R/8/8/8/8/8/8/R3K3 b Qq - 0 1" (fen/emit (:ok (board/make-move p "h1h8"))))))
    (testing "not through an attacked square"
      (is (not (some #{"e1g1"} (board/legal-moves (pos "r3k2r/8/8/8/8/8/5r2/R3K2R w KQkq - 0 1"))))))
    (testing "not out of check"
      (is (not (some #{"e1g1" "e1c1"}
                     (board/legal-moves (pos "r3k2r/8/8/8/8/8/4r3/R3K2R w KQkq - 0 1"))))))))

(deftest promotion
  (let [p (pos "8/P7/8/8/8/8/8/K1k5 w - - 0 1")]
    (is (= #{"a7a8q" "a7a8r" "a7a8b" "a7a8n"}
           (set (filter #(= "a7" (subs % 0 2)) (board/legal-moves p)))))
    (is (= "N7/8/8/8/8/8/8/K1k5 b - - 0 1" (fen/emit (:ok (board/make-move p "a7a8n")))))))

(deftest refusals-are-values
  (let [p (pos :startpos)]
    (is (= :chess/invalid-move (:error (board/make-move p "banana"))))
    (is (= :chess/invalid-move (:error (board/make-move p nil))))
    (let [refusal (board/make-move p "e2e5")]
      (is (= :chess/illegal-move (:error refusal)))
      (is (= 20 (count (:legal refusal))))
      (is (= fen/startpos (:fen refusal))))
    (is (= 2 (:ply (board/play p ["e2e4" "e7e5" "e4e5"]))))))

(deftest status
  (testing "fool's mate"
    (let [p (:ok (board/play (pos :startpos) ["f2f3" "e7e5" "g2g4" "d8h4"]))]
      (is (= {:turn :w :check? true :legal-count 0 :result :checkmate :draw-reasons #{}}
             (board/status p)))))
  (testing "stalemate"
    (is (= :stalemate (:result (board/status (pos "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"))))))
  (testing "an ordinary position"
    (is (= {:turn :w :check? false :legal-count 20 :result nil :draw-reasons #{}}
           (board/status (pos :startpos)))))
  (testing "draws"
    (is (= #{:insufficient-material} (:draw-reasons (board/status (pos "8/8/8/8/8/8/8/K1k5 w - - 0 1")))))
    (is (= #{:insufficient-material} (:draw-reasons (board/status (pos "8/8/8/8/8/8/8/KBk5 w - - 0 1")))))
    (is (= #{} (:draw-reasons (board/status (pos "8/8/8/8/8/8/8/KRk5 w - - 0 1")))))
    (is (= #{:fifty-move} (:draw-reasons (board/status (pos "8/8/8/8/8/8/8/KRk5 w - - 100 80")))))))

(deftest render
  (is (= (str "8 r n b q k b n r\n7 p p p p p p p p\n6 . . . . . . . .\n5 . . . . . . . .\n"
              "4 . . . . . . . .\n3 . . . . . . . .\n2 P P P P P P P P\n1 R N B Q K B N R\n"
              "  a b c d e f g h")
         (board/render (pos :startpos)))))

;; ---------------------------------------------------------------------------
;; SAN

(deftest san-of-ordinary-moves
  (let [p (pos :startpos)]
    (is (= {:ok "e4"} (san/uci->san p "e2e4")))
    (is (= {:ok "Nf3"} (san/uci->san p "g1f3")))
    (is (= :chess/illegal-move (:error (san/uci->san p "e2e5"))))))

(deftest san-disambiguation
  (testing "by file"
    (is (= {:ok "Nbd2"} (san/uci->san (pos "4k3/8/8/8/8/5N2/8/1N2K3 w - - 0 1") "b1d2"))))
  (testing "by rank"
    (is (= {:ok "R1a3"} (san/uci->san (pos "4k3/8/8/R7/8/8/8/R3K3 w - - 0 1") "a1a3"))))
  (testing "by both, three queens"
    (is (= {:ok "Qh4e1"} (san/uci->san (pos "1k6/8/8/8/4Q2Q/8/8/K6Q w - - 0 1") "h4e1"))))
  (testing "a discovered check is marked"
    (is (= {:ok "Qh4e1+"} (san/uci->san (pos "7k/8/8/8/4Q2Q/8/8/K6Q w - - 0 1") "h4e1"))))
  (testing "a pinned rival does not count"
    (is (= {:ok "Nc3"} (san/uci->san (pos "4r2k/8/8/8/8/8/4N3/1N2K3 w - - 0 1") "b1c3")))))

(deftest san-special-moves
  (let [p (pos "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1")]
    (is (= {:ok "O-O"} (san/uci->san p "e1g1")))
    (is (= {:ok "O-O-O"} (san/uci->san p "e1c1")))
    (is (= {:ok "e1g1"} (san/san->uci p "0-0")))
    (is (= {:ok "e1c1"} (san/san->uci p "O-O-O"))))
  (is (= {:ok "a8=Q+"} (san/uci->san (pos "8/P7/8/8/8/8/8/K6k w - - 0 1") "a7a8q")))
  (is (= {:ok "a8=N"} (san/uci->san (pos "8/P7/8/8/8/8/8/K6k w - - 0 1") "a7a8n")))
  (is (= {:ok "exd6"} (san/uci->san (pos "rnbqkbnr/1pp1pppp/p7/3pP3/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 3") "e5d6")))
  (is (= {:ok "Qh4#"} (san/uci->san (:ok (board/play (pos :startpos) ["f2f3" "e7e5" "g2g4"])) "d8h4"))))

(deftest san-reading-is-lenient
  (let [p (pos "8/P7/8/8/8/8/8/K5k1 w - - 0 1")]
    (are [text] (= {:ok "a7a8q"} (san/san->uci p text))
      "a8=Q+" "a8=Q" "a8Q" "a8=Q!!" "a7a8q" " a8=Q+ "))
  (let [refusal (san/san->uci (pos :startpos) "Ke2")]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= 20 (count (:legal refusal))))
    (is (some #{"Nf3"} (:legal refusal)))))

(deftest lines
  (let [p (pos :startpos)]
    (is (= {:uci ["e2e4" "e7e5" "g1f3" "b8c6" "f1b5"]
            :san ["e4" "e5" "Nf3" "Nc6" "Bb5"]
            :fen "r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b KQkq - 3 3"}
           (dissoc (:ok (san/line p ["e4" "e7e5" "Nf3" "Nc6" "Bb5"])) :position)))
    (let [refusal (san/line p ["e4" "e5" "Ke3"])]
      (is (= :chess/illegal-san (:error refusal)))
      (is (= 2 (:ply refusal)))
      (is (= ["e4" "e5"] (:played refusal))))
    (is (= "1. e4 e5 2. Nf3" (san/numbered p ["e4" "e5" "Nf3"])))
    (is (= "1... e5 2. Nf3 Nc6"
           (san/numbered (:ok (board/make-move p "e2e4")) ["e5" "Nf3" "Nc6"])))))

;; ---------------------------------------------------------------------------
;; Properties over positions reached by random legal play

(defn- random-walk
  "The positions met playing the move at each index (mod the number of legal
  moves) from the start, stopping when the game ends."
  [choices]
  (loop [p (pos :startpos) choices choices seen [p]]
    (let [legal (board/moves p)]
      (if (or (empty? choices) (empty? legal))
        seen
        (let [p' (board/apply-move p (nth legal (mod (first choices) (count legal))))]
          (recur p' (rest choices) (conj seen p')))))))

(def ^:private gen-walk (gen/vector gen/nat 0 60))

(defspec fen-emit-of-parse-is-identity 60
  (prop/for-all [choices gen-walk]
    (every? #(= % (:ok (fen/parse (fen/emit %)))) (random-walk choices))))

(defspec san-names-exactly-one-legal-move 40
  (prop/for-all [choices gen-walk]
    (every? (fn [p]
              (let [named (san/sans p)]
                (and (apply distinct? :none (map :san named))
                     (every? #(= {:ok (:uci %)} (san/san->uci p (:san %))) named)
                     (every? #(= {:ok (:san %)} (san/uci->san p (:uci %))) named))))
            (take-nth 6 (random-walk choices)))))

(defspec line-writes-the-san-the-full-move-list-gives 40
  (prop/for-all [choices gen-walk]
    (every? (fn [p]
              (every? #(= [(:san %)] (get-in (san/line p [(:uci %)]) [:ok :san])) (san/sans p)))
            (take-nth 6 (random-walk choices)))))

(deftest san-reads-a-rank-and-a-square-disambiguation
  (testing "R5d4: the rook on the fifth rank, the other rook being on the first"
    (is (= {:ok "d5d4"}
           (san/san->uci (pos "1b2r1k1/3brpp1/p1q2n1p/Pp1R4/1Pp4Q/2P1PN1P/1BB2PP1/3R1K2 w - - 0 26")
                         "R5d4"))))
  (testing "and a pawn promotion is not taken for a rank hint"
    (is (= {:ok "a7a8q"} (san/san->uci (pos "8/P6k/8/8/8/8/8/K7 w - - 0 1") "a8=Q")))))

(deftest san-accepts-a-disambiguation-against-a-pinned-rival
  ;; game 908 of worldchamp-all.pgn (1972 Spassky-Fischer style): Ndxb5 where
  ;; the knight on c3 is pinned by the bishop on b4, so Nxb5 alone would be
  ;; the SAN; over-disambiguation is still unambiguous and must be read
  (let [p (pos "rn2k2r/pp3ppp/4pB2/qb6/1b1NP3/2N5/PP3PPP/R2QK2R w KQkq - 0 11")]
    (is (= {:ok "d4b5"} (san/san->uci p "Ndxb5")))
    (is (= {:ok "Nxb5"} (san/uci->san p "d4b5")) "and the SAN written is the minimal one")))

(defspec the-side-not-to-move-is-never-in-check 60
  (prop/for-all [choices gen-walk]
    (every? (fn [p]
              (not (board/in-check? (assoc p :turn (if (= :w (:turn p)) :b :w)))))
            (random-walk choices))))
