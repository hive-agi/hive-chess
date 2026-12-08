(ns hive-chess.tactics
  "What stands on the board that a player should see: which captures win
  material, what a side threatens, which pieces are forked, pinned or
  skewered, and what one move did. Pure and portable.

  Everything here is read off one position by geometry, a static exchange
  count on one square and a one-move lookahead for mate. Nothing searches: an
  engine judges a position, this names what is in it. Squares leave this
  namespace as names (\"f7\") and pieces as words (\"knight\")."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

;; ---------------------------------------------------------------------------
;; Pieces

(def piece-values
  "What a piece is worth in pawns, for counting an exchange. The king's value
  only orders it last among the pieces that could capture."
  {"p" 1 "n" 3 "b" 3 "r" 5 "q" 9 "k" 100})

(def piece-names
  {"p" "pawn" "n" "knight" "b" "bishop" "r" "rook" "q" "queen" "k" "king"})

(defn value-of
  "The value of a piece in pawns; 0 for an empty square."
  [piece]
  (get piece-values (board/kind-of piece) 0))

(defn piece-name
  "The word for a piece: \"knight\" for \"N\" or \"n\"."
  [piece]
  (get piece-names (board/kind-of piece)))

(defn- other [color] (if (= :w color) :b :w))

(defn- squares-of
  "The squares the pieces of `color` stand on."
  [board color]
  (filter #(= color (board/color-of (nth board %))) (range 64)))

(defn material
  "The material of each side in pawns, kings left out: {:w n :b n}."
  [board]
  (reduce (fn [sums piece]
            (if (and piece (not= "k" (board/kind-of piece)))
              (update sums (board/color-of piece) + (value-of piece))
              sums))
          {:w 0 :b 0}
          board))

;; ---------------------------------------------------------------------------
;; Captures and the exchange on one square

(defn- moved
  "The board after the piece on `from` lands on `to`."
  [board from to]
  (-> board (assoc to (nth board from)) (assoc from nil)))

(defn- legal-capture?
  "True when the piece of `by` on `from` may capture on `to`: doing so does
  not leave its own king attacked."
  [board from to by]
  (let [after (moved board from to)
        king  (board/king-square after by)]
    (or (nil? king)
        (not (board/attacked? after king (other by))))))

(defn capturers
  "The squares of the pieces of `by` that can legally capture on sq."
  [board sq by]
  (filterv #(legal-capture? board % sq by) (board/attackers board sq by)))

(declare capture-gain)

(defn exchange
  "What `by` wins, in pawns, by starting the captures on sq with its least
  valuable piece, both sides capturing while it pays: the static exchange
  count. 0 when `by` has no capture there or the best one loses material."
  [board sq by]
  (let [from-squares (capturers board sq by)]
    (if (empty? from-squares)
      0
      (max 0 (capture-gain board
                           (apply min-key #(value-of (nth board %)) from-squares)
                           sq)))))

(defn capture-gain
  "What the piece on `from` wins by capturing on sq once the other side has
  answered as well as it can; negative when the capture loses material."
  [board from sq]
  (let [by (board/color-of (nth board from))]
    (- (value-of (nth board sq))
       (exchange (moved board from sq) sq (other by)))))

(defn- winning-captures
  "Every capture of `by` that wins material: rows of {:from :to :gain}, one
  per capturing piece and target. The king is never a target."
  [board by]
  (for [to    (squares-of board (other by))
        :when (not= "k" (board/kind-of (nth board to)))
        from  (capturers board to by)
        :let  [gain (capture-gain board from to)]
        :when (pos? gain)]
    {:from from :to to :gain gain}))

;; ---------------------------------------------------------------------------
;; Lines: pins and skewers

(defn- undefended? [board sq]
  (empty? (board/attackers board sq (board/color-of (nth board sq)))))

(defn- line-up
  "What the slider of `by` on `from` does to the first two pieces on one of
  its rays, when both are the enemy's: a pin (the front piece shields a king
  or a more valuable piece) or a skewer (the front piece must move and the
  one behind it falls); nil otherwise."
  [board by from ray]
  (let [[front back] (filter #(nth board %) ray)
        enemy        (other by)]
    (when (and front back
               (= enemy (board/color-of (nth board front)))
               (= enemy (board/color-of (nth board back))))
      (let [slider (value-of (nth board from))
            a      (nth board front)
            b      (nth board back)
            row    {:from from :front front :back back}
            ;; a skewer by a piece the other side simply takes is none
            safe?  (zero? (exchange board from enemy))]
        (cond
          (= "k" (board/kind-of b))
          (when (not= "p" (board/kind-of a)) (assoc row :kind :pin :absolute? true))

          (= "k" (board/kind-of a))
          (when safe? (assoc row :kind :skewer))

          (and (not= "p" (board/kind-of a))
               (> (value-of b) (value-of a))
               (or (> (value-of b) slider) (undefended? board back)))
          (assoc row :kind :pin :absolute? false)

          (and safe?
               (> (value-of a) (value-of b))
               (> (value-of a) slider)
               (or (> (value-of b) slider) (undefended? board back)))
          (assoc row :kind :skewer))))))

(defn- line-ups
  "Every pin and skewer the sliders of `by` hold on the board."
  [board by]
  (for [from (squares-of board by)
        ray  (board/rays-of (board/kind-of (nth board from)) from)
        :let [found (line-up board by from ray)]
        :when found]
    found))

;; ---------------------------------------------------------------------------
;; Threats

(defn- named
  "A square as a piece on a square: {:piece \"knight\" :square \"c6\"}."
  [board sq]
  {:piece (piece-name (nth board sq)) :square (fen/square-name sq)})

(defn- plain-capture
  "A capture written without a position to disambiguate it: `Bxf7`, `exd5`."
  [board from to]
  (let [kind (board/kind-of (nth board from))]
    (str (if (= "p" kind)
           (subs (fen/square-name from) 0 1)
           (str/upper-case kind))
         "x" (fen/square-name to))))

(defn- capture-san
  "The SAN of the capture from -> to among the legal moves `sans`, a queen
  promotion when it promotes; written plainly when there is no legal list."
  [board sans from to]
  (let [uci (str (fen/square-name from) (fen/square-name to))]
    (or (:san (first (filter #(= uci (:uci %)) sans)))
        (:san (first (filter #(= (str uci "q") (:uci %)) sans)))
        (plain-capture board from to))))

(defn- forks
  "The pieces of `by` that attack two or more things at once: targets they
  win, and the king when they give check."
  [board by captures]
  (let [king     (board/king-square board (other by))
        checkers (set (when king (board/attackers board king by)))]
    (for [[from rows] (group-by :from captures)
          :let [targets (cond-> (mapv #(named board (:to %)) (sort-by (comp - :gain) rows))
                          (contains? checkers from)
                          (->> (into [(named board king)])))]
          ;; a pawn beside a real target is not a fork worth the name
          :when (and (<= 2 (count (remove #(= "pawn" (:piece %)) targets)))
                     ;; nor is a piece the other side simply takes
                     (zero? (exchange board from (other by))))]
      (assoc (named board from) :targets targets))))

(defn- best-per-target
  "One row per target square: the capture that wins the most, by the least
  valuable piece when several win the same."
  [board captures]
  (for [[_ rows] (group-by :to captures)]
    (first (sort-by (juxt (comp - :gain) #(value-of (nth board (:from %)))) rows))))

(declare motifs)

(defn threats
  "What the side `by` would do in `position` if it were its move, whoever is
  to move there:
    {:mates      [san ...]            ; mate in one
     :captures   [{:san :piece :square :with :gain :undefended?} ...]
     :forks      [{:piece :square :targets [{:piece :square} ...]} ...]
     :pins       [{:piece :square :pinned {...} :to {...} :absolute?} ...]
     :skewers    [{:piece :square :front {...} :back {...}} ...]
     :promotions [san ...]}
  A capture is listed when the exchange on its square wins material, most
  won first. Mate and promotion need the legal moves of `by`, so they are
  empty when the other side is in check there (the position with `by` to
  move would be illegal)."
  [{:keys [board turn] :as position} by]
  (let [enemy    (other by)
        king     (board/king-square board enemy)
        checked? (boolean (and king (board/attacked? board king by)))
        sans     (when-not checked?
                   (san/sans (assoc position :turn by
                                    :ep (when (= by turn) (:ep position)))))
        mates    (filterv #(str/ends-with? % "#") (map :san sans))
        captures (winning-captures board by)
        held     (motifs board by)]
    {:mates      mates
     :captures   (->> (best-per-target board captures)
                      (sort-by (comp - :gain))
                      (map (fn [{:keys [from to gain]}]
                             (assoc (named board to)
                                    :from (fen/square-name from)
                                    :san (capture-san board sans from to)
                                    :with (piece-name (nth board from))
                                    :gain gain
                                    :undefended? (undefended? board to))))
                      (remove #(contains? (set mates) (:san %)))
                      vec)
     :forks      (:forks held)
     :pins       (:pins held)
     :skewers    (:skewers held)
     :promotions (vec (for [{:keys [uci san]} sans
                            :when (and (= 5 (count uci)) (str/ends-with? uci "q")
                                       (not (str/ends-with? san "#")))]
                        san))}))

(defn relative-pins
  "The pins of `by` on a piece that shields something more valuable than
  itself which is not the king: the pinned piece may move, at a price."
  [{:keys [board]} by]
  (vec (for [{:keys [kind from front back absolute?]} (line-ups board by)
             :when (and (= :pin kind) (not absolute?))]
         (assoc (named board from)
                :pinned (named board front) :to (named board back)
                :absolute? false))))

(defn motifs
  "The forks, absolute pins and skewers `by` holds on `board`, in the shapes
  of `threats`. Geometry only, no legal moves: cheap enough to run on every
  ply of every game of a base."
  [board by]
  (let [lined (line-ups board by)]
    {:forks   (vec (forks board by (winning-captures board by)))
     :pins    (vec (for [{:keys [from front back absolute?]} lined
                         :when absolute?]
                     (assoc (named board from)
                            :pinned (named board front) :to (named board back)
                            :absolute? true)))
     :skewers (vec (for [{:keys [kind from front back]} lined
                         :when (= :skewer kind)]
                     (assoc (named board from)
                            :front (named board front) :back (named board back))))}))

;; ---------------------------------------------------------------------------
;; One move

(defn move-shape
  "What the legal UCI move `uci` does in `position`, without naming it in SAN
  or asking whether the game ended: every key of `move-facts` but :san,
  :checkmate? and :stalemate?."
  [{:keys [board turn ep] :as position} uci]
  (let [[from to promo :as move] (board/uci->move uci)
        piece    (nth board from)
        kind     (board/kind-of piece)
        passant? (and (= "p" kind) (= to ep) (nil? (nth board to)))
        victim   (if passant? "p" (nth board to))
        after    (board/apply-move position move)
        enemy    (other turn)
        king     (board/king-square (:board after) enemy)
        checkers (if king (board/attackers (:board after) king turn) [])
        castle   (when (and (= "k" kind) (= 2 (abs (- to from))))
                   (if (> to from) :kingside :queenside))
        retake   (exchange (:board after) to enemy)
        hidden   (when-not castle (first (remove #(= to %) checkers)))]
    {:uci              uci
     :piece            (piece-name piece)
     :from             (fen/square-name from)
     :to               (fen/square-name to)
     :after            after
     :captured         (when victim (piece-name victim))
     :en-passant?      passant?
     :castle           castle
     :promotion        (when promo (piece-name promo))
     :check?           (boolean (seq checkers))
     :double-check?    (<= 2 (count checkers))
     :discovered-check (when hidden (named (:board after) hidden))
     :retake           retake
     :net              (- (+ (value-of victim)
                             (if promo (- (value-of promo) 1) 0))
                          retake)}))

(defn move-facts
  "What the legal UCI move `uci` does in `position`:
    {:uci :san :piece :from :to :after           ; :after is the position reached
     :captured piece-word | nil  :en-passant? :castle :kingside|:queenside|nil
     :promotion piece-word | nil
     :check? :checkmate? :stalemate? :double-check? :discovered-check {...}|nil
     :retake n   ; what the other side wins by capturing on the arrival square
     :net n}     ; material won by the move once that capture is counted
  A negative :net means the move gives up material on its arrival square: a
  sacrifice or a mistake, which only a search can tell apart."
  [position uci]
  (let [shape  (move-shape position uci)
        status (board/status (:after shape))]
    (assoc shape
           :san        (:ok (san/uci->san position uci))
           :checkmate? (= :checkmate (:result status))
           :stalemate? (= :stalemate (:result status)))))
