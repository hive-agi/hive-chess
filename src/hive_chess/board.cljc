(ns hive-chess.board
  "The rules of chess over the position value of hive-chess.fen: legal moves,
  making a move, and how a position stands. Pure and portable.

  At the API a move is a UCI string (\"e2e4\", \"e7e8q\"). Inside, a move is
  [from to promotion], squares as indexes and promotion nil or one of
  \"q\" \"r\" \"b\" \"n\". A refusal is an error value, never an exception."
  (:require [clojure.string :as str]
            [hive-chess.fen :as fen]))

;; ---------------------------------------------------------------------------
;; Pieces and geometry

(def ^:private white-pieces #{"P" "N" "B" "R" "Q" "K"})

(defn color-of
  "The side a piece belongs to: :w or :b; nil for an empty square."
  [piece]
  (when piece (if (contains? white-pieces piece) :w :b)))

(defn kind-of
  "The lower-case letter of a piece's kind: \"p\" \"n\" \"b\" \"r\" \"q\" \"k\"."
  [piece]
  (when piece (str/lower-case piece)))

(defn- other [color] (if (= :w color) :b :w))

(defn- piece-of [color kind]
  (if (= :w color) (str/upper-case kind) kind))

(defn file-of [sq] (mod sq 8))
(defn rank-of [sq] (quot sq 8))

(defn- step
  "The square [df dr] away from sq, or nil when that leaves the board."
  [sq [df dr]]
  (let [f (+ (file-of sq) df)
        r (+ (rank-of sq) dr)]
    (when (and (<= 0 f 7) (<= 0 r 7))
      (+ f (* 8 r)))))

(def ^:private knight-steps [[1 2] [2 1] [2 -1] [1 -2] [-1 -2] [-2 -1] [-2 1] [-1 2]])
(def ^:private king-steps   [[1 0] [1 1] [0 1] [-1 1] [-1 0] [-1 -1] [0 -1] [1 -1]])
(def ^:private bishop-dirs  [[1 1] [-1 1] [-1 -1] [1 -1]])
(def ^:private rook-dirs    [[1 0] [0 1] [-1 0] [0 -1]])

(defn- targets [steps]
  (mapv (fn [sq] (vec (keep #(step sq %) steps))) (range 64)))

(defn- ray [sq dir]
  (vec (take-while some? (rest (iterate #(when % (step % dir)) sq)))))

(defn- rays [dirs]
  (mapv (fn [sq] (mapv #(ray sq %) dirs)) (range 64)))

(def ^:private knight-targets (targets knight-steps))
(def ^:private king-targets   (targets king-steps))
(def ^:private bishop-rays    (rays bishop-dirs))
(def ^:private rook-rays      (rays rook-dirs))

;; ---------------------------------------------------------------------------
;; Attacks

(defn- first-piece
  "The first piece met along a ray of squares, or nil."
  [board squares]
  (some #(nth board %) squares))

(defn- slider-attacks? [board rays-at sliders]
  (some #(contains? sliders (first-piece board %)) rays-at))

(defn attacked?
  "True when a piece of color `by` attacks square sq."
  [board sq by]
  (let [pawn-rank (if (= :w by) -1 1)]
    (boolean
     (or (some #(= (piece-of by "n") (nth board %)) (nth knight-targets sq))
         (some #(= (piece-of by "k") (nth board %)) (nth king-targets sq))
         (some #(when-let [from (step sq [% pawn-rank])]
                  (= (piece-of by "p") (nth board from)))
               [-1 1])
         (slider-attacks? board (nth rook-rays sq)
                          #{(piece-of by "r") (piece-of by "q")})
         (slider-attacks? board (nth bishop-rays sq)
                          #{(piece-of by "b") (piece-of by "q")})))))

(defn- first-occupied
  "The first occupied square along a ray of squares, or nil."
  [board squares]
  (first (filter #(nth board %) squares)))

(defn attackers
  "The squares of the pieces of color `by` that attack square sq: pawns,
  knights and the king, then every slider with a clear line to it."
  [board sq by]
  (let [pawn-rank (if (= :w by) -1 1)
        holds     (fn [kind] #(= (piece-of by kind) (nth board %)))
        along     (fn [rays-at kinds]
                    (keep (fn [squares]
                            (when-let [from (first-occupied board squares)]
                              (when (contains? kinds (nth board from)) from)))
                          rays-at))]
    (vec (concat
          (keep #(when-let [from (step sq [% pawn-rank])]
                   (when ((holds "p") from) from))
                [-1 1])
          (filter (holds "n") (nth knight-targets sq))
          (filter (holds "k") (nth king-targets sq))
          (along (nth bishop-rays sq) #{(piece-of by "b") (piece-of by "q")})
          (along (nth rook-rays sq) #{(piece-of by "r") (piece-of by "q")})))))

(defn rays-of
  "The rays a piece of `kind` standing on sq slides along, each a vector of
  squares outwards from it; empty for a piece that does not slide."
  [kind sq]
  (case kind
    "b" (nth bishop-rays sq)
    "r" (nth rook-rays sq)
    "q" (into (nth bishop-rays sq) (nth rook-rays sq))
    []))

(defn king-square
  "The square the king of `color` stands on."
  [board color]
  (let [king (piece-of color "k")]
    (first (filter #(= king (nth board %)) (range 64)))))

(defn in-check?
  "True when the side to move is in check."
  [{:keys [board turn]}]
  (attacked? board (king-square board turn) (other turn)))

;; ---------------------------------------------------------------------------
;; Pseudo-legal moves: every rule except leaving one's own king attacked

(def ^:private promotions ["q" "r" "b" "n"])

(defn- pawn-arrivals
  "The moves of one pawn step from -> to, four of them on the last rank."
  [color from to]
  (if (= (rank-of to) (if (= :w color) 7 0))
    (mapv #(vector from to %) promotions)
    [[from to nil]]))

(defn- pawn-moves [{:keys [board ep]} color from]
  (let [dir   (if (= :w color) 1 -1)
        one   (step from [0 dir])
        two   (when (= (rank-of from) (if (= :w color) 1 6))
                (step one [0 dir]))
        enemy (other color)]
    (concat
     (when (and one (nil? (nth board one)))
       (concat (pawn-arrivals color from one)
               (when (and two (nil? (nth board two)))
                 [[from two nil]])))
     (mapcat (fn [df]
               (when-let [to (step from [df dir])]
                 (when (or (= enemy (color-of (nth board to))) (= to ep))
                   (pawn-arrivals color from to))))
             [-1 1]))))

(defn- leaper-moves [board color from squares]
  (keep #(when (not= color (color-of (nth board %))) [from % nil]) squares))

(defn- slider-moves [board color from rays-at]
  (mapcat
   (fn [squares]
     (loop [squares squares acc []]
       (if (empty? squares)
         acc
         (let [to (first squares)
               occupant (nth board to)]
           (cond
             (nil? occupant)              (recur (rest squares) (conj acc [from to nil]))
             (= color (color-of occupant)) acc
             :else                         (conj acc [from to nil]))))))
   rays-at))

(def ^:private castles
  "Per right: king from/to, rook from, squares that must be empty, squares
  the king stands on or crosses (none may be attacked)."
  {"K" {:color :w :king [4 6]   :rook 7  :empty [5 6]     :safe [4 5 6]}
   "Q" {:color :w :king [4 2]   :rook 0  :empty [1 2 3]   :safe [4 3 2]}
   "k" {:color :b :king [60 62] :rook 63 :empty [61 62]   :safe [60 61 62]}
   "q" {:color :b :king [60 58] :rook 56 :empty [57 58 59] :safe [60 59 58]}})

(defn- castling-moves [{:keys [board castling]} color]
  (keep (fn [[right {:keys [king rook safe] :as c}]]
          (when (and (= color (:color c))
                     (contains? castling right)
                     (= (piece-of color "k") (nth board (first king)))
                     (= (piece-of color "r") (nth board rook))
                     (every? #(nil? (nth board %)) (:empty c))
                     (not-any? #(attacked? board % (other color)) safe))
            [(first king) (second king) nil]))
        castles))

(defn- piece-moves [{:keys [board] :as pos} color from]
  (case (kind-of (nth board from))
    "p" (pawn-moves pos color from)
    "n" (leaper-moves board color from (nth knight-targets from))
    "k" (leaper-moves board color from (nth king-targets from))
    "b" (slider-moves board color from (nth bishop-rays from))
    "r" (slider-moves board color from (nth rook-rays from))
    "q" (slider-moves board color from (concat (nth bishop-rays from)
                                              (nth rook-rays from)))))

(defn- pseudo-moves [{:keys [board turn] :as pos}]
  (concat
   (mapcat #(when (= turn (color-of (nth board %))) (piece-moves pos turn %))
           (range 64))
   (castling-moves pos turn)))

;; ---------------------------------------------------------------------------
;; Making a move

(def ^:private rook-castles {6 [7 5] 2 [0 3] 62 [63 61] 58 [56 59]})

(def ^:private rights-lost
  "Castling rights that end when a piece leaves or is captured on a square."
  {4 #{"K" "Q"} 0 #{"Q"} 7 #{"K"} 60 #{"k" "q"} 56 #{"q"} 63 #{"k"}})

(defn- castle? [kind from to]
  (and (= "k" kind) (= 2 (abs (- (file-of to) (file-of from))))))

(defn- board-after [{:keys [board turn ep]} [from to promo]]
  (let [piece (nth board from)
        kind  (kind-of piece)
        moved (-> board
                  (assoc from nil)
                  (assoc to (if promo (piece-of turn promo) piece)))]
    (cond
      (and (= "p" kind) (= to ep))
      (assoc moved (if (= :w turn) (- to 8) (+ to 8)) nil)

      (castle? kind from to)
      (let [[rook-from rook-to] (rook-castles to)]
        (-> moved
            (assoc rook-from nil)
            (assoc rook-to (piece-of turn "r"))))

      :else moved)))

(defn apply-move
  "The position after an internal move [from to promo]. The move is taken to
  be legal; use make-move for one that came from outside."
  [{:keys [board turn castling halfmove fullmove] :as pos} [from to :as move]]
  (let [kind    (kind-of (nth board from))
        capture (or (some? (nth board to))
                    (and (= "p" kind) (= to (:ep pos))))]
    {:board    (board-after pos move)
     :turn     (other turn)
     :castling (reduce disj castling (concat (rights-lost from) (rights-lost to)))
     :ep       (when (and (= "p" kind) (= 16 (abs (- to from))))
                 (quot (+ from to) 2))
     :halfmove (if (or capture (= "p" kind)) 0 (inc halfmove))
     :fullmove (if (= :b turn) (inc fullmove) fullmove)}))

(defn pseudo-legal?
  "True when [from to promo] is a move the piece on `from` could make: the
  square is that side's piece and the target is one of its pseudo moves, a
  castle included. King safety is not asked."
  [{:keys [board turn] :as pos} [from to :as move]]
  (boolean
   (when (and from to (= (piece-of turn (kind-of (nth board from)))
                         (nth board from)))
     (or (some #{move} (piece-moves pos turn from))
         (and (= "k" (kind-of (nth board from)))
              (some (fn [[_ {:keys [king]}]] (= [from to] king))
                    castles))))))

(defn legal?
  "True when the internal move [from to promo] leaves the mover's own king
  safe, so that a move generator or a SAN reader may accept it."
  [pos [from :as move]]
  (let [turn  (:turn pos)
        board (board-after pos move)]
    (not (attacked? board (king-square board turn) (other turn)))))

(defn- first-pieces
  "The square of the first piece on each of `squares` (the rays of a target
  square), one per ray: the only places a slider could reach the target from."
  [board squares]
  (keep #(first (filter (fn [sq] (some? (nth board sq))) %)) squares))

(defn- push-backs
  "The squares a pawn of `color` could have pushed onto `to` from: one and two
  ranks behind it."
  [color to]
  (let [dir (if (= :w color) -8 8)]
    (remove nil? [(when (< -1 (+ to dir) 64) (+ to dir))
                  (when (< -1 (+ to (* 2 dir)) 64) (+ to (* 2 dir)))])))

(defn- diag-backs
  "The squares a pawn of `color` could have captured onto `to` from."
  [color to]
  (let [dir (if (= :w color) -8 8)]
    (keep (fn [df] (let [from (+ to df dir)]
                     (when (and (< -1 from 64)
                                (= (file-of from) (+ (file-of to) df)))
                       from)))
          [-1 1])))

(defn- board-file [sq] (mod sq 8))

(defn- castle-king-squares
  "The king squares a castling move onto `to` starts from."
  [to]
  (keep (fn [[_ {:keys [king]}]] (when (= to (second king)) (first king))) castles))

(defn attacker-squares
  "The squares from which a piece of `kind` of `color` could move onto `to`.
  A superset of the real attackers: the caller still tests the moves."
  [board color kind to]
  (case kind
    "p" (concat (diag-backs color to) (push-backs color to))
    "n" (nth knight-targets to)
    "k" (concat (nth king-targets to) (castle-king-squares to))
    "b" (first-pieces board (nth bishop-rays to))
    "r" (first-pieces board (nth rook-rays to))
    "q" (first-pieces board (concat (nth bishop-rays to) (nth rook-rays to)))))

(defn moves-of-kind-to
  "The legal moves of the side to move whose piece is of `kind` and whose
  target square is `to`. Only pieces of that kind are looked at and only the
  squares `to` is reached from, instead of the whole move list of the
  position: this is how a SAN reader finds the one move a text names. Each
  promotion is its own move, and the legality check runs only on those."
  [{:keys [board turn] :as pos} kind to]
  (let [piece (piece-of turn kind)]
    (filterv #(legal? pos %)
             (mapcat (fn [from]
                       (when (= piece (nth board from))
                         (filter (fn [[_ t]] (= t to)) (piece-moves pos turn from))))
                     (distinct (attacker-squares board turn kind to))))))

(defn moves
  "The legal moves of the side to move, as internal [from to promo] vectors."
  [{:keys [turn] :as pos}]
  (filterv (fn [move]
             (let [board (board-after pos move)]
               (not (attacked? board (king-square board turn) (other turn)))))
           (pseudo-moves pos)))

;; ---------------------------------------------------------------------------
;; The UCI face

(defn move->uci
  "\"e7e8q\" for [52 60 \"q\"]."
  [[from to promo]]
  (str (fen/square-name from) (fen/square-name to) promo))

(defn uci->move
  "[52 60 \"q\"] for \"e7e8q\"; nil when the text is not a UCI move."
  [text]
  (let [text (str/lower-case (str text))
        n    (count text)]
    (when (contains? #{4 5} n)
      (let [from  (fen/square-index (subs text 0 2))
            to    (fen/square-index (subs text 2 4))
            promo (when (= 5 n) (subs text 4 5))]
        (when (and from to (or (nil? promo) (contains? (set promotions) promo)))
          [from to promo])))))

(defn legal-moves
  "The legal moves of the side to move, as UCI strings."
  [pos]
  (mapv move->uci (moves pos)))

(defn make-move
  "Play one UCI move. {:ok position}, or an error value:
  :chess/invalid-move when the text is not a move, :chess/illegal-move
  (with :legal, every legal move) when the rules refuse it."
  [pos uci]
  (let [move  (uci->move uci)
        legal (moves pos)]
    (cond
      (nil? move)
      {:error :chess/invalid-move :move uci
       :problem "expected UCI notation such as e2e4 or e7e8q"}

      (some #(= move %) legal)
      {:ok (apply-move pos move)}

      :else
      {:error :chess/illegal-move :move uci :fen (fen/emit pos)
       :legal (mapv move->uci legal)})))

(defn play
  "Play UCI moves in order. {:ok position}, or the first refusal with the
  0-based :ply it happened at."
  [pos ucis]
  (loop [pos pos ucis ucis ply 0]
    (if (empty? ucis)
      {:ok pos}
      (let [result (make-move pos (first ucis))]
        (if (:error result)
          (assoc result :ply ply)
          (recur (:ok result) (rest ucis) (inc ply)))))))

;; ---------------------------------------------------------------------------
;; How a position stands

(defn- square-shade [sq] (mod (+ (file-of sq) (rank-of sq)) 2))

(defn insufficient-material?
  "True when neither side can ever mate: bare kings, one minor piece, or
  only bishops that all stand on one shade."
  [{:keys [board]}]
  (let [others (keep (fn [sq]
                       (let [kind (kind-of (nth board sq))]
                         (when (and kind (not= "k" kind)) [kind sq])))
                     (range 64))
        kinds  (map first others)]
    (or (empty? others)
        (and (= 1 (count others)) (contains? #{"n" "b"} (first kinds)))
        (and (every? #(= "b" %) kinds)
             (apply = (map (comp square-shade second) others))))))

(defn status
  "How the position stands for the side to move:
    {:turn :w|:b :check? bool :legal-count n
     :result nil | :checkmate | :stalemate | :draw
     :draw-reasons #{:fifty-move :insufficient-material}}"
  [{:keys [turn halfmove] :as pos}]
  (let [n       (count (moves pos))
        check   (in-check? pos)
        reasons (cond-> #{}
                  (>= halfmove 100)            (conj :fifty-move)
                  (insufficient-material? pos) (conj :insufficient-material))]
    {:turn         turn
     :check?       check
     :legal-count  n
     :result       (cond
                     (and (zero? n) check) :checkmate
                     (zero? n)             :stalemate
                     (seq reasons)         :draw
                     :else                 nil)
     :draw-reasons reasons}))

(defn perft
  "The number of move sequences of the given length from a position: the
  standard test of a move generator."
  [pos depth]
  (cond
    (zero? depth) 1
    (= 1 depth)   (count (moves pos))
    :else         (reduce + (map #(perft (apply-move pos %) (dec depth))
                                 (moves pos)))))

(defn render
  "An eight-line text diagram, rank 8 first, with file and rank labels."
  [{:keys [board]}]
  (str (str/join
        "\n"
        (map (fn [rank]
               (str (inc rank) " "
                    (str/join " " (map #(or (nth board (+ % (* 8 rank))) ".")
                                       (range 8)))))
             (reverse (range 8))))
       "\n  a b c d e f g h"))
