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

(defn- file-number
  "0 to 7 for the file letters a to h; nil for any other character."
  [c]
  (case c \a 0 \b 1 \c 2 \d 3 \e 4 \f 5 \g 6 \h 7 nil))

(defn- rank-number
  "0 to 7 for the rank digits 1 to 8; nil for any other character."
  [c]
  (case c \1 0 \2 1 \3 2 \4 3 \5 4 \6 5 \7 6 \8 7 nil))

(defn- piece-kind
  "The kind of piece a SAN piece letter names: \"n\" for N; nil for any other
  character."
  [c]
  (case c \N "n" \B "b" \R "r" \Q "q" \K "k" nil))

(defn- promotion-kind
  "The kind of piece a SAN promotion letter names: \"q\" for Q; nil for any
  other character."
  [c]
  (case c \Q "q" \R "r" \B "b" \N "n" nil))

(defn- castling
  "The internal castling move `text` names on side `turn`, when the text is a
  castling form at all."
  [turn text]
  (if-not (contains? #{"O-O" "O-O-O"} text)
    nil
    (let [base (if (= :w turn) 4 60)]
      [base (+ base (if (= "O-O-O" text) -2 2)) nil])))

(defn- hint-of
  "The disambiguation `text` holds between the indexes `start` and `end`:
  {} for none, {:file n}, {:rank n} or both for a whole square; nil when what
  stands there is none of these."
  [text start end]
  (case (- end start)
    0 {}
    1 (let [c (nth text start)]
        (if-let [file (file-number c)]
          {:file file}
          (when-let [rank (rank-number c)] {:rank rank})))
    2 (let [file (file-number (nth text start))
            rank (rank-number (nth text (inc start)))]
        (when (and file rank) {:file file :rank rank}))
    nil))

(defn- shaped
  "What a normalized SAN text says of its move:
    {:kind :to :promo :capture? :file :rank}
  with :file and :rank the disambiguation it gives; nil when the text is not
  written as a SAN move. A pawn move has no piece letter, names the file it
  comes from when it captures and only then, and may end in a promotion
  letter. A piece may be told apart by its file, its rank (`R5d4`) or its
  square (`Qh4e1`)."
  [text]
  (let [n     (count text)
        piece (when (pos? n) (piece-kind (nth text 0)))
        start (if piece 1 0)
        promo (when (and (pos? n) (nil? piece)) (promotion-kind (nth text (dec n))))
        end   (if promo (dec n) n)
        cut   (- end 2)]
    (when (>= cut start)
      (let [file     (file-number (nth text cut))
            rank     (rank-number (nth text (inc cut)))
            capture? (and (> cut start) (= \x (nth text (dec cut))))
            hint     (when (and file rank)
                       (hint-of text start (if capture? (dec cut) cut)))]
        (when (and hint (or piece (if capture? (:file hint) (empty? hint))))
          (assoc hint
                 :kind (or piece "p")
                 :to (+ file (* 8 rank))
                 :promo promo
                 :capture? capture?))))))

(defn- castle-moves
  "The castling move `castle` when it is legal in `pos`, as a vector of one
  move or none. Only a king's move counts: another piece that stands on the
  king's square and moves two files is no castle."
  [{:keys [board] :as pos} castle]
  (if (= "k" (board/kind-of (nth board (first castle))))
    (filterv #(= castle %) (board/moves pos))
    []))

(defn- answers?
  "True when the legal move [from to promo] is one the shaped text could mean:
  it starts where the disambiguation says, promotes to the piece named, and
  captures when the text has an x and only then."
  [board {:keys [kind file rank promo capture?]} [from to p]]
  (and (= promo p)
       (or (nil? file) (= file (board/file-of from)))
       (or (nil? rank) (= rank (board/rank-of from)))
       (= capture? (or (some? (nth board to))
                       (and (= "p" kind)
                            (not= (board/file-of from) (board/file-of to)))))))

(defn- candidate-moves
  "The legal moves the normalized text `text` could name in `pos`: a castling
  form names the castle of the side to move, anything else the moves of the
  named kind onto the named square that answer the text (see answers?).
  A hint that names more than the position needs (a rival that is pinned) is
  still accepted: it picks out the move all the same. More than one move is
  an ambiguous text."
  [pos text]
  (if-let [castle (castling (:turn pos) text)]
    (castle-moves pos castle)
    (if-let [{:keys [kind to] :as said} (shaped text)]
      (filterv #(answers? (:board pos) said %) (board/moves-of-kind-to pos kind to))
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

(defn- san-in
  "The SAN of the legal `move` in `pos`: its rivals for disambiguation are the
  legal moves of the same kind of piece onto the same square, found without
  the whole move list of the position."
  [pos [from to :as move]]
  (let [kind (board/kind-of (nth (:board pos) from))]
    (text-of pos (if (= "k" kind) [] (board/moves-of-kind-to pos kind to)) move)))

(defn- uci-move
  "The legal move `san` is the UCI text of, in either case; nil when it is
  not one."
  [pos san]
  (let [text (str/lower-case (str/trim (str san)))
        move (board/uci->move text)]
    (when (and move (= text (board/move->uci move)))
      (some #{move} (board/moves pos)))))

(defn- found-move
  "The internal move `san` names in `pos`: the one legal move its SAN reading
  could mean, else the legal UCI move it is; nil when it is neither, and when
  two or more legal moves answer it. `B1c3` reads both ways: it is the
  bishop's move when that is its SAN, else the UCI move b1c3 when legal."
  [pos san]
  (let [text  (normalize san)
        found (candidate-moves pos text)
        named (when (= 1 (count found)) (first found))
        uci   (uci-move pos san)]
    (if (and named uci (not= text (normalize (san-in pos named))))
      uci
      (or named uci))))

(defn san->uci
  "The UCI move a SAN string names in a position: {:ok \"g1f3\"}. Check and
  annotation marks are optional, 0-0 is read as O-O, and a legal UCI move is
  accepted as it is. Otherwise {:error :chess/illegal-san :san :fen :legal}:
  for a text no legal move answers, for one that two or more answer (`Nd2`
  with knights on b1 and f3), and for any string that is no move at all.

  Only the pieces of the named kind that could reach the named square are
  generated and tested, not every legal move of the position."
  [pos san]
  (if-let [found (found-move pos san)]
    {:ok (board/move->uci found)}
    (illegal pos san (fen/emit pos))))

(defn read-move
  "The internal move [from to promo] a SAN (or UCI) text names in `pos`, or
  nil when no legal move answers it or more than one does. The cheapest way
  to replay a game: no SAN is written back and no refusal is built."
  [pos san]
  (found-move pos san))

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
               (conj played (san-in pos found)))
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
