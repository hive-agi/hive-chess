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

(defn- file? [c] (and (>= (int c) (int \a)) (<= (int c) (int \h))))

(defn- castling
  "The internal castling move `text` names on side `turn`, when the text is a
  castling form at all."
  [turn text]
  (if-not (contains? #{"O-O" "O-O-O"} text)
    nil
    (let [base (if (= :w turn) 4 60)]
      [base (+ base (if (= "O-O-O" text) -2 2)) nil])))

(defn- hint-match?
  "True when `sq` answers the disambiguation `hint`: a file letter, a rank
  digit, or a whole square."
  [sq hint]
  (let [n (count hint)]
    (cond
      (= 0 n) true
      (= 1 n) (if (file? (.charAt hint 0))
                (= (board/file-of sq) (str/index-of fen/files (subs hint 0 1)))
                (= (board/rank-of sq) (dec (parse-long hint))))
      :else   (= sq (fen/square-index hint)))))

(defn- shaped
  "The kind, target square, promotion letter and disambiguation hint of a
  normalized SAN text: {:kind :to :promo :hint}, or nil when it names no
  square. A pawn move needs no piece letter, and `=` before a promotion piece
  is optional (normalize already dropped it). The promotion letter comes back
  lower-case, the spelling internal moves use. The hint may be a file, a rank
  (`R5d4`) or a square (`Qh4e1`)."
  [text]
  (let [n      (count text)
        pawn?  (and (pos? n) (file? (.charAt text 0)))
        piece? (and (pos? n) (contains? #{\N \B \R \Q \K} (.charAt text 0)))
        promo? (and pawn? (>= n 3)
                    (contains? #{\1 \8} (.charAt text (- n 2)))
                    (not (Character/isDigit (.charAt text (dec n)))))
        body   (if pawn? text (subs text 1))
        sq-end (if promo? (dec (count body)) (count body))
        cut    (- sq-end 2)]
    (when (and (or pawn? piece?) (>= cut 0) (not (board/uci->move text)))
      (when-let [to (fen/square-index (subs body cut sq-end))]
        {:kind  (if pawn? "p" (str (Character/toLowerCase (.charAt text 0))))
         :to    to
         :promo (when promo? (Character/toLowerCase (.charAt text (dec n))))
         :hint  (str/replace (subs body 0 cut) "x" "")}))))

(defn- candidate-moves
  "The legal moves the text `text` could name in `pos`: a castling form names
  its one castle when the full move list holds it (rights, empty squares and
  no square crossed under attack), anything else the moves of the named kind
  onto the named square that answer the disambiguation hint and promotion.
  A hint that names more than the position needs (a rival that is pinned) is
  still accepted: it picks out the move all the same."
  [pos text]
  (if-let [castle (castling (:turn pos) text)]
    (filterv #(= castle %) (board/moves pos))
    (if-let [{:keys [kind to hint promo]} (shaped text)]
      (filterv (fn [[from _ p]] (and (= (some-> p str) (some-> promo str))
                                     (hint-match? from hint)))
               (board/moves-of-kind-to pos kind to))
      [])))

(defn- suffix-of
  "The check or mate mark of playing `move` from `pos`; `rivals` are the other
  legal moves of the same piece onto the same square, already known."
  [pos move rivals]
  (let [after (board/apply-move pos move)]
    (cond
      (not (board/in-check? after)) ""
      (empty? (board/moves after)) mate-mark
      :else check-mark)))

(defn- text-of
  "The SAN of `move`, one of `candidates` (no other legal move from `pos`
  shares its piece and target). Rival candidates give the disambiguation, so
  the whole move list of `pos` is not generated."
  [pos candidates [from to promo :as move]]
  (let [board (:board pos)
        kind  (board/kind-of (nth board from))
        rivals (remove #(= from (first %)) candidates)
        capture? (or (some? (nth board to))
                     (and (= "p" kind)
                          (not= (board/file-of from) (board/file-of to))))
        text (cond
               (and (= "k" kind)
                    (= 2 (abs (- (board/file-of to) (board/file-of from)))))
               (if (pos? (- (board/file-of to) (board/file-of from))) "O-O" "O-O-O")

               (= "p" kind)
               (str (when capture? (str (file-letter from) "x"))
                    (fen/square-name to)
                    (when promo (str "=" (str/upper-case promo))))

               :else
               (str (str/upper-case kind)
                    (cond
                      (empty? rivals) ""
                      (not-any? #(= (board/file-of from) (board/file-of (first %))) rivals)
                      (file-letter from)
                      (not-any? #(= (board/rank-of from) (board/rank-of (first %))) rivals)
                      (rank-digit from)
                      :else (fen/square-name from))
                    (when capture? "x")
                    (fen/square-name to)))]
    (str text (suffix-of pos move rivals))))

(defn- illegal
  "The refusal of a SAN text no legal move in `pos` answers; `legal` is every
  legal move of the position in SAN, so a reader can retry from the list."
  [pos san fen-text]
  {:error :chess/illegal-san :san san :fen fen-text
   :legal (mapv :san (sans pos))})

(defn- found-move
  "The internal move `san` names in `pos`: a SAN text, else a legal UCI move;
  nil when neither."
  [pos san]
  (or (first (candidate-moves pos (normalize san)))
      (when-let [as-uci (board/uci->move (str/lower-case (str/trim (str san))))]
        (some #{as-uci} (board/moves pos)))))

(defn san->uci
  "The UCI move a SAN string names in a position: {:ok \"g1f3\"}. Check and
  annotation marks are optional, 0-0 is read as O-O, and a legal UCI move is
  accepted as it is. Otherwise {:error :chess/illegal-san :san :fen :legal}.

  Only the pieces of the named kind that could reach the named square are
  generated and tested, not every legal move of the position."
  [pos san]
  (if-let [found (found-move pos san)]
    {:ok (board/move->uci found)}
    (illegal pos san (fen/emit pos))))

(defn read-move
  "The internal move [from to promo] a SAN (or UCI) text names in `pos`, or
  nil when no legal move answers it. The cheapest way to replay a game: no
  SAN is written back and no refusal is built."
  [pos san]
  (found-move pos san))

(defn- moves-of
  "The SAN of the legal `move`: its rivals for disambiguation are the legal
  moves of the same kind of piece onto the same square, found without the
  whole move list of the position."
  [pos [from to :as move]]
  (let [kind (board/kind-of (nth (:board pos) from))]
    (text-of pos (if (= "k" kind) [] (board/moves-of-kind-to pos kind to)) move)))

(defn line
  "Play a line given in SAN or UCI (each move in either). Answers
    {:ok {:uci [..] :san [..] :position final-position :fen final-fen}}
  or the first refusal with the 0-based :ply it happened at and :played,
  the SAN of the moves before it."
  [pos moves]
  (loop [pos pos moves moves ucis [] played []]
    (if (empty? moves)
      {:ok {:uci ucis :san played :position pos :fen (fen/emit pos)}}
      (if-let [found (found-move pos (first moves))]
        (recur (board/apply-move pos found)
               (rest moves)
               (conj ucis (board/move->uci found))
               (conj played (moves-of pos found)))
        (assoc (illegal pos (first moves) (fen/emit pos))
               :ply (count played) :played played)))))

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
