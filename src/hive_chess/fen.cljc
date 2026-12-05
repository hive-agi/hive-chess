(ns hive-chess.fen
  "Forsyth-Edwards Notation to a position value and back. Pure and portable.

  A position is
    {:board    [64 squares]   ; index 0 is a1, 7 is h1, 63 is h8
     :turn     :w | :b
     :castling #{\"K\" \"Q\" \"k\" \"q\"}
     :ep       square index or nil
     :halfmove n
     :fullmove n}
  and a square holds nil or a one-letter piece string: upper case is White
  (\"P\" \"N\" \"B\" \"R\" \"Q\" \"K\"), lower case is Black."
  (:require [clojure.string :as str]))

(def startpos "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1")

(def files "abcdefgh")

(def pieces #{"P" "N" "B" "R" "Q" "K" "p" "n" "b" "r" "q" "k"})

(defn square-name
  "\"e4\" for square index 28."
  [sq]
  (str (subs files (mod sq 8) (inc (mod sq 8))) (inc (quot sq 8))))

(defn square-index
  "28 for \"e4\"; nil when the text is not a square."
  [text]
  (when (= 2 (count text))
    (let [file (str/index-of files (subs text 0 1))
          rank (parse-long (subs text 1 2))]
      (when (and file rank (<= 1 rank 8))
        (+ file (* 8 (dec rank)))))))

(defn- split-on
  "The parts of s between occurrences of the one-character separator."
  [s sep]
  (loop [s s acc []]
    (if-let [i (str/index-of s sep)]
      (recur (subs s (inc i)) (conj acc (subs s 0 i)))
      (conj acc s))))

(defn- refuse [field problem text]
  {:error :chess/invalid-fen :field field :problem problem :value text})

(defn- rank-squares
  "The eight squares of one FEN rank, or nil when it does not describe eight."
  [text]
  (loop [cs (map str text) acc []]
    (if (empty? cs)
      (when (= 8 (count acc)) acc)
      (let [c (first cs)
            n (parse-long c)]
        (cond
          (contains? pieces c)   (recur (rest cs) (conj acc c))
          (and n (<= 1 n 8))     (recur (rest cs) (into acc (repeat n nil)))
          :else                  nil)))))

(defn- parse-board [text]
  (let [ranks (split-on text "/")
        rows  (map rank-squares ranks)]
    (cond
      (not= 8 (count ranks))
      (refuse :placement "expected 8 ranks separated by /" text)

      (some nil? rows)
      (refuse :placement
              "each rank must describe exactly 8 squares with pieces PNBRQK/pnbrqk and digits 1-8"
              (first (keep (fn [[r row]] (when (nil? row) r)) (map vector ranks rows))))

      :else
      (let [board (vec (apply concat (reverse rows)))
            kings (frequencies (filter #{"K" "k"} board))]
        (if (= {"K" 1 "k" 1} kings)
          {:ok board}
          (refuse :placement "each side needs exactly one king" text))))))

(defn- parse-castling [text]
  (let [rights (map str text)]
    (cond
      (= "-" text) {:ok #{}}
      (and (seq rights) (every? #{"K" "Q" "k" "q"} rights) (apply distinct? rights))
      {:ok (set rights)}
      :else (refuse :castling "expected - or a subset of KQkq" text))))

(defn- parse-ep [text]
  (cond
    (= "-" text) {:ok nil}
    (and (square-index text) (contains? #{"3" "6"} (subs text 1 2)))
    {:ok (square-index text)}
    :else (refuse :en-passant "expected - or a square on rank 3 or 6" text)))

(defn- parse-count [field minimum text]
  (let [n (parse-long text)]
    (if (and n (>= n minimum))
      {:ok n}
      (refuse field (str "expected an integer of at least " minimum) text))))

(defn parse
  "The position a FEN describes, as {:ok position}, or an error value
  {:error :chess/invalid-fen :field :problem :value}. The two move counters
  may be omitted (they default to 0 and 1); :startpos is accepted."
  [fen]
  (let [text  (if (= :startpos fen) startpos (str fen))
        words (vec (remove str/blank? (split-on (str/trim text) " ")))
        [placement turn castling ep halfmove fullmove] words]
    (if-not (contains? #{4 6} (count words))
      (refuse :fields "expected 6 space-separated fields (or the first 4)" text)
      (let [board    (parse-board placement)
            castling (parse-castling castling)
            ep       (parse-ep ep)
            halfmove (parse-count :halfmove 0 (or halfmove "0"))
            fullmove (parse-count :fullmove 1 (or fullmove "1"))]
        (or (first (filter :error [board castling ep halfmove fullmove]))
            (if-not (contains? #{"w" "b"} turn)
              (refuse :turn "expected w or b" turn)
              {:ok {:board    (:ok board)
                    :turn     (keyword turn)
                    :castling (:ok castling)
                    :ep       (:ok ep)
                    :halfmove (:ok halfmove)
                    :fullmove (:ok fullmove)}}))))))

(defn- rank-text [squares]
  (loop [squares squares blanks 0 out ""]
    (if (empty? squares)
      (str out (when (pos? blanks) blanks))
      (if-let [piece (first squares)]
        (recur (rest squares) 0 (str out (when (pos? blanks) blanks) piece))
        (recur (rest squares) (inc blanks) out)))))

(defn emit
  "The FEN of a position."
  [{:keys [board turn castling ep halfmove fullmove]}]
  (str/join
   " "
   [(str/join "/" (map rank-text (reverse (partition 8 board))))
    (name turn)
    (if (seq castling) (apply str (filter castling ["K" "Q" "k" "q"])) "-")
    (if ep (square-name ep) "-")
    halfmove
    fullmove]))
