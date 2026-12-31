(ns hive-chess.survey
  "What a set of games has in common, and what sets it apart from the rest of
  the base: where the pieces usually stand, which moves and themes recur, how
  the games ended. Pure and portable.

  A game is reduced to features, each a small vector:
    [:piece \"white\" \"bishop\" \"g2\"]   a piece on a square at the snapshot ply
    [:pawn \"black\" \"d6\"]               a pawn on a square at the snapshot ply
    [:move \"white\" \"Bg2\"]              a move played up to the snapshot ply
    [:castle \"white\" \"kingside\"]       a side castled on a wing
    [:theme :fork]                        a theme the game shows
    [:opening \"B06 Modern Defence\"]      the ECO and Opening tags
  A survey counts, for every feature, the share of the selected games that
  have it and the share of the whole base that has it. The ratio of the two
  (the lift) is what makes a feature characteristic: a bishop on g7 in 95% of
  the selection means little if 95% of the base has it too.

  The snapshot is the record's mainline replayed from its start up to the
  snapshot ply (the position keys a record holds are hashes, not boards)."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]
            [hive-chess.tactics :as tactics]))

(def default-at
  "The ply of the snapshot when a request names none: after Black's 12th
  move, when most openings have shown where their pieces go."
  24)

(def ^:private home-board
  "The initial board: a piece still on its first square says nothing."
  (:board (:ok (fen/parse fen/startpos))))

(defn- side [color] (if (= :w color) "white" "black"))

(defn- start-of
  "The position a record starts from: its :start FEN, else the initial
  position; nil when the FEN does not read."
  [{:keys [start]}]
  (:ok (fen/parse (or start fen/startpos))))

(defn- snapshot-board
  "The board of a record after ply `at`, or after its last ply when it is
  shorter; nil when the record does not replay. The position keys are
  hashes, so the snapshot is replayed from the record's start: at most `at`
  plies, each resolved by the piece and square its SAN names."
  [{:keys [sans] :as record} at]
  (when-let [start (start-of record)]
    (loop [position start sans (seq (take at sans))]
      (if (nil? sans)
        (:board position)
        (when-let [move (san/read-move position (first sans))]
          (recur (board/apply-move position move) (next sans)))))))

(defn- placement
  "The features of where the pieces stand on a board, pieces that never left
  their first square left out."
  [board]
  (for [sq (range 64)
        :let [piece (nth board sq)]
        :when (and piece (not= piece (nth home-board sq)))]
    (if (= "p" (board/kind-of piece))
      [:pawn (side (board/color-of piece)) (fen/square-name sq)]
      [:piece (side (board/color-of piece)) (tactics/piece-name piece) (fen/square-name sq)])))

(def ^:private marks #{\+ \# \! \?})

(defn- bare
  "A SAN move without its check, mate and annotation marks."
  [san]
  (apply str (remove marks (str san))))

(defn- played
  "The features of the moves a record played up to ply `at`, and of the wing
  each side castled on anywhere in the game."
  [{:keys [sans] :as record} at]
  (let [first-turn (or (:turn (start-of record)) :w)
        turn-of    (fn [index] (if (even? index)
                                 first-turn
                                 (if (= :w first-turn) :b :w)))]
    (concat
     (for [[index san] (map-indexed vector (take at sans))]
       [:move (side (turn-of index)) (bare san)])
     (for [[index san] (map-indexed vector sans)
           :let [move (bare san)]
           :when (str/starts-with? move "O-O")]
       [:castle (side (turn-of index)) (if (= "O-O-O" move) "queenside" "kingside")]))))

(defn- opening-name [headers]
  (let [text (str/trim (str (get headers "ECO") " " (get headers "Opening")))]
    (when-not (str/blank? text) text)))

(defn game-features
  "The set of features of one game record, given the theme occurrences found
  for it and the snapshot ply."
  [record occurrences at]
  (set (concat
        (when-let [board (snapshot-board record at)] (placement board))
        (played record at)
        (for [occurrence occurrences] [:theme (:theme occurrence)])
        (when-let [opening (opening-name (:headers record))] [[:opening opening]]))))

;; ---------------------------------------------------------------------------
;; Counting

(defn- percent [n total] (if (pos? total) (quot (+ (* 200 n) total) (* 2 total)) 0))

(defn- capital [text] (str (str/upper-case (subs text 0 1)) (subs text 1)))

(defn- what
  "A feature as people say it."
  [[kind a b c]]
  (case kind
    :piece   (str (capital a) " " b " on " c)
    :pawn    (str (capital a) " pawn on " b)
    :move    (str (capital a) " plays " b)
    :castle  (str (capital a) " castles " b)
    :theme   (str "Theme: " (name a))
    :opening (str "Opening: " a)))

(defn- tally
  "{feature number-of-games} over the feature sets of some games."
  [feature-sets]
  (frequencies (mapcat seq feature-sets)))

(defn- rows
  "One row per feature of the selection: its share there, its share in the
  whole base and the lift between them, in tenths kept as a decimal."
  [chosen whole chosen-count whole-count]
  (for [[feature n] chosen
        :let [share (percent n chosen-count)
              base  (percent (get whole feature 0) whole-count)]]
    {:feature feature
     :what    (what feature)
     :games   n
     :share   share
     :base    base
     :lift    (/ (quot (* 10 share) (max 1 base)) 10.0)}))

(defn- top
  "The `n` rows of one kind with at least `least` percent share, most shared
  first."
  [found kind least n]
  (->> found
       (filter #(and (= kind (first (:feature %))) (<= least (:share %))))
       (sort-by (juxt (comp - :share) :what))
       (take n)
       (mapv #(dissoc % :feature))))

(def ^:private outcomes {"1-0" :white "0-1" :black "1/2-1/2" :draw})

(defn- score
  "How the games ended, and White's score in percent."
  [records]
  (let [counted (merge {:white 0 :draw 0 :black 0}
                       (frequencies (keep #(get outcomes (:result %)) records)))
        decided (+ (:white counted) (:draw counted) (:black counted))]
    (assoc counted :white-score
           (if (pos? decided)
             (quot (+ (* 100 (:white counted)) (* 50 (:draw counted))) decided)
             0))))

(defn survey
  "What the `selected` records share, against all `records` of the base.
  `themes-by-id` is {game-id [occurrence ...]}; opts may carry :at, the ply of
  the snapshot. Answers
    {:ok {:games n :base n :at ply :score {...} :plies average-length
          :pieces [...] :pawns [...] :moves [...] :castling [...]
          :themes [...] :openings [...]
          :distinctive [...]   ; what sets the selection apart from the base
          :summary [text ...]}}
  each row being {:what :games :share :base :lift}, shares in percent. A
  feature is listed as distinctive when at least 30% of the selection has it
  and that is at least half again its share in the base."
  [records themes-by-id selected {:keys [at]}]
  (let [at       (or at default-at)
        ;; each game is reduced once, and the selection reads what the base
        ;; pass already found
        by-id    (into {}
                       (map (fn [record]
                              [(:id record)
                               (game-features record (get themes-by-id (:id record)) at)]))
                       records)
        features (fn [record]
                   (or (get by-id (:id record))
                       (game-features record (get themes-by-id (:id record)) at)))
        whole    (tally (vals by-id))
        chosen   (tally (map features selected))
        n        (count selected)
        found    (rows chosen whole n (count records))
        apart    (->> found
                      (filter #(and (<= 30 (:share %)) (<= 1.5 (:lift %))
                                    (not= :opening (first (:feature %)))))
                      (sort-by (juxt (comp - :lift) (comp - :share) :what))
                      (take 15)
                      (mapv #(dissoc % :feature)))]
    {:ok {:games       n
          :base        (count records)
          :at          at
          :score       (score selected)
          :plies       (if (pos? n) (quot (reduce + (map :plies selected)) n) 0)
          :pieces      (top found :piece 30 14)
          :pawns       (top found :pawn 30 10)
          :moves       (top found :move 30 14)
          :castling    (top found :castle 1 4)
          :themes      (top found :theme 1 30)
          :openings    (top found :opening 1 6)
          :distinctive apart
          :summary     (mapv (fn [{:keys [what share base]}]
                               (str what ": " share "% of these games, "
                                    base "% of the base."))
                             apart)}}))
