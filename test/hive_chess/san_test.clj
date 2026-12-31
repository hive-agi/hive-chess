(ns hive-chess.san-test
  "Reading SAN: what names one legal move is read, everything else is refused
  with the legal moves. The reader is held to the list of legal moves."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

(defn- pos [text] (:ok (fen/parse text)))

(defn- refusal-of
  "The refusal of `text` in `p`: the text, the position and its legal moves."
  [p text]
  {:error :chess/illegal-san :san text :fen (fen/emit p) :legal (mapv :san (san/sans p))})

(deftest a-text-two-moves-answer-is-refused
  (let [p (pos "4k3/8/8/8/8/5N2/8/1N2K3 w - - 0 1")]
    (is (= (refusal-of p "Nd2") (san/san->uci p "Nd2")))
    (is (nil? (san/read-move p "Nd2")))
    (is (= (assoc (refusal-of p "Nd2") :ply 0 :played []) (san/line p ["Nd2"])))
    (testing "and read once the file says which"
      (is (= {:ok "b1d2"} (san/san->uci p "Nbd2")))
      (is (= {:ok "f3d2"} (san/san->uci p "Nfd2")))))
  (testing "a hint that leaves two candidates is ambiguous too"
    (let [p (pos "1k6/8/8/8/4Q2Q/8/8/K6Q w - - 0 1")]
      (is (= (refusal-of p "Qhe1") (san/san->uci p "Qhe1")))
      (is (= {:ok "h4e1"} (san/san->uci p "Qh4e1"))))))

(deftest a-text-that-is-no-move-is-refused
  (let [p (pos fen/startpos)]
    (doseq [text ["Nlf3" "" "=" "+" "?" " " "N" "x" "Nx" "Nxx" "e" "4" "O" "0-0-0-0" "N9f3" "Nf9"
                  "Nxf3" "2e4" "ee4" "e4Q" "Nf3Q" "Nf\u0663" "g1f\u0663" "\u0000" "Nbbf3" nil]]
      (is (= (refusal-of p text) (san/san->uci p text)) (pr-str text))
      (is (nil? (san/read-move p text)) (pr-str text)))))

(deftest castling-is-a-king-move-only
  (testing "a rook on the king's square that can move two files is no castle"
    (let [p (pos "k7/8/8/8/8/8/8/4R2K w - - 0 1")]
      (doseq [text ["O-O" "O-O-O" "0-0" "0-0-0"]]
        (is (= (refusal-of p text) (san/san->uci p text)) text))
      (is (= {:ok "e1g1"} (san/san->uci p "Rg1")))))
  (testing "nor is a black queen's"
    (let [p (pos "4q2k/8/8/8/8/8/8/K7 b - - 0 1")]
      (is (= (refusal-of p "O-O") (san/san->uci p "O-O")))
      (is (= {:ok "e8g8"} (san/san->uci p "Qg8"))))))

(deftest a-bishop-is-told-from-a-square
  (testing "B1c3 is the bishop's move when that is its SAN"
    (let [p (pos "k7/8/8/4B3/8/8/8/1N2B1K1 w - - 0 1")]
      (is (= {:ok "B1c3"} (san/uci->san p "e1c3")))
      (is (= {:ok "e1c3"} (san/san->uci p "B1c3")))))
  (testing "and the knight's UCI move when the rank tells the bishop nothing"
    (let [p (pos "k7/8/8/8/8/8/8/1N2B1K1 w - - 0 1")]
      (is (= {:ok "b1c3"} (san/san->uci p "B1c3")))
      (is (= {:ok "e1c3"} (san/san->uci p "Bc3"))))))

;; ---------------------------------------------------------------------------
;; The reader held to the list of legal moves

(defn- plain
  "A SAN text without its marks, castling written with O."
  [text]
  (let [bare (apply str (remove #{\+ \# \! \? \=} (str/trim text)))]
    (if (str/starts-with? bare "0-0") (str/replace bare "0" "O") bare)))

(defn- spellings
  "Every text that says the legal move {:uci :san}, without marks: its SAN,
  and its SAN told apart by file, by rank and by square."
  [{:keys [uci san]}]
  (let [from  (subs uci 0 2)
        to    (subs uci 2 4)
        promo (str/upper-case (subs uci 4))
        x     (if (str/includes? san "x") "x" "")
        piece (subs san 0 1)]
    (cond
      (= "O" piece)
      #{(plain san)}

      (contains? #{"N" "B" "R" "Q" "K"} piece)
      (set (for [hint ["" (subs from 0 1) (subs from 1 2) from]] (str piece hint x to)))

      (= "x" x)
      #{(str (subs from 0 1) x to promo) (str from x to promo)}

      :else
      #{(str to promo)})))

(defn- read-from-the-list
  "What san->uci must answer, read off every legal move of `p`: the move whose
  SAN the text is, else whose UCI it is, else the only one it can spell."
  [p text]
  (let [legal   (san/sans p)
        bare    (plain text)
        as-uci  (str/lower-case (str/trim text))
        spelled (filter #(contains? (spellings %) bare) legal)
        found   (or (first (filter #(= bare (plain (:san %))) legal))
                    (first (filter #(= as-uci (:uci %)) legal))
                    (when (= 1 (count spelled)) (first spelled)))]
    (if found
      {:ok (:uci found)}
      (refusal-of p text))))

(defn- reads-as-the-list-says? [p text]
  (let [wanted (read-from-the-list p text)
        move   (san/read-move p text)]
    (and (= wanted (san/san->uci p text))
         (= (:ok wanted) (some-> move board/move->uci)))))

(def ^:private crowded
  "Positions with castles, promotions, en passant and pieces that rival each
  other for a square."
  (mapv pos [fen/startpos
             "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
             "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8"
             "r3k2r/8/8/8/8/8/8/R3K2R b KQkq - 0 1"
             "k7/8/8/8/8/8/8/4R2K w - - 0 1"
             "4k3/8/8/8/8/5N2/8/1N2K3 w - - 0 1"
             "1k6/8/8/8/4Q2Q/8/8/K6Q w - - 0 1"
             "k7/8/8/4B3/8/8/8/1N2B1K1 w - - 0 1"
             "k7/8/8/8/8/8/8/1N2B1K1 w - - 0 1"
             "1n1b3k/P1P5/8/8/8/8/8/K7 w - - 0 1"
             "rnbqkbnr/1pp1pppp/p7/3pP3/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 3"]))

(defn- walked
  "The position after playing the move at each index (mod the number of legal
  moves) from the start, or where the game ends."
  [choices]
  (reduce (fn [p choice]
            (let [legal (board/moves p)]
              (if (empty? legal)
                (reduced p)
                (board/apply-move p (nth legal (mod choice (count legal)))))))
          (pos fen/startpos)
          choices))

(def ^:private gen-position
  (gen/one-of [(gen/elements crowded)
               (gen/fmap walked (gen/vector gen/nat 0 60))]))

(def ^:private gen-san-char
  (gen/elements (seq "NBRQKabcdefgh12345678x=+!?O0-NBRQKPlnqio9 .")))

(def ^:private gen-edit
  "A change to a text: none, or a character dropped, put in or replaced."
  (gen/tuple (gen/elements [:none :drop :insert :replace]) gen/nat gen-san-char))

(defn- edited [text [change at c]]
  (let [i      (mod at (max 1 (count text)))
        before (subs text 0 i)
        after  (subs text (min (count text) (inc i)))]
    (case change
      :none    text
      :drop    (str before after)
      :insert  (str before c (subs text i))
      :replace (str before c after))))

(defspec any-short-text-reads-as-the-legal-moves-say 400
  (prop/for-all [p    gen-position
                 text (gen/fmap str/join (gen/vector gen-san-char 0 7))]
    (reads-as-the-list-says? p text)))

(defspec a-misspelt-legal-move-reads-as-the-legal-moves-say 600
  (prop/for-all [p     gen-position
                 which gen/nat
                 how   gen/nat
                 edits (gen/vector gen-edit 1 2)]
    (let [legal (san/sans p)]
      (or (empty? legal)
          (let [move  (nth legal (mod which (count legal)))
                texts (into [(:san move) (:uci move)] (sort (spellings move)))
                text  (nth texts (mod how (count texts)))]
            (reads-as-the-list-says? p (reduce edited text edits)))))))

(deftest every-spelling-of-every-move-reads-as-the-legal-moves-say
  (doseq [p    crowded
          text (distinct (mapcat #(conj (spellings %) (:san %) (:uci %)) (san/sans p)))]
    (is (reads-as-the-list-says? p text) (str text " in " (fen/emit p)))))
