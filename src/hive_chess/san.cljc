(ns hive-chess.san
  "Standard Algebraic Notation: the notation people (and language models)
  read and write. Converts to and from the UCI moves engines speak, always
  in the context of a position. Pure and portable."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]))

(def ^:private check-mark (str \+))
(def ^:private mate-mark (str \#))

(defn- file-letter [sq]
  (subs fen/files (board/file-of sq) (inc (board/file-of sq))))

(defn- rank-digit [sq]
  (str (inc (board/rank-of sq))))

(defn- disambiguation
  "What tells this move apart from the other legal moves of the same kind of
  piece to the same square: nothing, the file, the rank, or both."
  [{:keys [board]} legal [from to]]
  (let [piece  (nth board from)
        rivals (filter (fn [[f t]]
                         (and (= t to) (not= f from) (= piece (nth board f))))
                       legal)]
    (cond
      (empty? rivals) ""
      (not-any? #(= (board/file-of from) (board/file-of (first %))) rivals)
      (file-letter from)
      (not-any? #(= (board/rank-of from) (board/rank-of (first %))) rivals)
      (rank-digit from)
      :else (fen/square-name from))))

(defn- suffix [pos move]
  (let [after (board/apply-move pos move)]
    (cond
      (not (board/in-check? after)) ""
      (empty? (board/moves after))  mate-mark
      :else                         check-mark)))

(defn- body [{:keys [board] :as pos} legal [from to promo :as move]]
  (let [kind     (board/kind-of (nth board from))
        capture? (or (some? (nth board to))
                     (and (= "p" kind)
                          (not= (board/file-of from) (board/file-of to))))]
    (cond
      (and (= "k" kind) (= 2 (- (board/file-of to) (board/file-of from))))
      "O-O"

      (and (= "k" kind) (= -2 (- (board/file-of to) (board/file-of from))))
      "O-O-O"

      (= "p" kind)
      (str (when capture? (str (file-letter from) "x"))
           (fen/square-name to)
           (when promo (str "=" (str/upper-case promo))))

      :else
      (str (str/upper-case kind)
           (disambiguation pos legal move)
           (when capture? "x")
           (fen/square-name to)))))

(defn- san-of
  "The SAN of a legal internal move."
  [pos legal move]
  (str (body pos legal move) (suffix pos move)))

(def ^:private decoration #{\+ \# \! \? \=})

(defn- normalize
  "A SAN string reduced to what identifies the move: no check, mate or
  annotation marks, no = before a promotion piece, castling written with O."
  [san]
  (let [text (apply str (remove decoration (str/trim (str san))))]
    (if (str/starts-with? text "0-0")
      (str/replace text "0" "O")
      text)))

(defn uci->san
  "The SAN of a UCI move in a position: {:ok \"Nf3\"}, or the refusal
  board/make-move gives."
  [pos uci]
  (let [result (board/make-move pos uci)]
    (if (:error result)
      result
      {:ok (san-of pos (board/moves pos) (board/uci->move uci))})))

(defn sans
  "Every legal move of a position, as a vector of {:uci :san} in generation
  order."
  [pos]
  (let [legal (board/moves pos)]
    (mapv (fn [move] {:uci (board/move->uci move) :san (san-of pos legal move)})
          legal)))

(defn san->uci
  "The UCI move a SAN string names in a position: {:ok \"g1f3\"}. Check and
  annotation marks are optional, 0-0 is read as O-O, and a legal UCI move is
  accepted as it is. Otherwise {:error :chess/illegal-san :san :fen :legal}."
  [pos san]
  (let [candidates (sans pos)
        wanted     (normalize san)
        as-uci     (str/lower-case (str/trim (str san)))]
    (if-let [hit (or (first (filter #(= wanted (normalize (:san %))) candidates))
                     (first (filter #(= as-uci (:uci %)) candidates)))]
      {:ok (:uci hit)}
      {:error :chess/illegal-san :san san :fen (fen/emit pos)
       :legal (mapv :san candidates)})))

(defn line
  "Play a line given in SAN or UCI (each move in either). Answers
    {:ok {:uci [..] :san [..] :position final-position :fen final-fen}}
  or the first refusal with the 0-based :ply it happened at and :played,
  the SAN of the moves before it."
  [pos moves]
  (loop [pos pos moves moves ucis [] played []]
    (if (empty? moves)
      {:ok {:uci ucis :san played :position pos :fen (fen/emit pos)}}
      (let [found (san->uci pos (first moves))]
        (if (:error found)
          (assoc found :ply (count played) :played played)
          (let [uci (:ok found)
                san (:ok (uci->san pos uci))]
            (recur (:ok (board/make-move pos uci))
                   (rest moves)
                   (conj ucis uci)
                   (conj played san))))))))

(defn numbered
  "A SAN line as people write it, from the position it starts in:
  `12. Nf3 Nc6 13. Bb5` or, with Black to move first, `12... Nc6 13. Bb5`."
  [{:keys [turn fullmove]} san-moves]
  (loop [moves san-moves turn turn n fullmove out [] start? true]
    (if (empty? moves)
      (str/join " " out)
      (recur (rest moves)
             (if (= :w turn) :b :w)
             (if (= :b turn) (inc n) n)
             (cond
               (= :w turn) (conj out (str n ".") (first moves))
               start?      (conj out (str n "...") (first moves))
               :else       (conj out (first moves)))
             false))))
