(ns hive-chess.themes
  "The recurring patterns of a game, found by replaying it: tactics (fork,
  pin, skewer, discovered and double check), sacrifices that won, how a mate
  was given, special moves, and the kind of endgame it reached. Pure and
  portable.

  A game answers with its occurrences, in the order they happen:
    {:theme :fork :ply 29 :side \"white\" :san \"Bxd7+\" :detail \"...\"}
  :ply counts the mainline from 1 and names the move that shows the theme, so
  the position to solve is the one before it (ply - 1) and the one after it
  is where the pattern stands on the board. Over a base, `counts` says how
  often each theme occurs and `study` picks the games that show one.

  Every detector reads geometry and material; none searches. A theme is what
  can be seen on the board, not a judgment that the move was best."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]
            [hive-chess.tactics :as tactics]))

(def version
  "The detectors' version. A store that keeps occurrences on disk drops what
  an older version found."
  1)

(def catalog
  "Every theme and what it means, in the order they are offered."
  [[:fork "one piece attacks two or more pieces it can win, or the king and a piece"]
   [:pin "a piece cannot move because the king stands behind it on a line"]
   [:skewer "a piece must move off a line and the one behind it falls"]
   [:discovered-check "a piece moves away and the piece behind it gives check"]
   [:double-check "two pieces give check at once"]
   [:sacrifice "the side that won gave up material that was taken"]
   [:queen-sacrifice "the side that won gave up its queen"]
   [:checkmate "the game ended in mate"]
   [:back-rank-mate "mate on the back rank, the king shut in by its own pieces"]
   [:smothered-mate "a knight mates a king surrounded by its own pieces"]
   [:promotion "a pawn promoted"]
   [:underpromotion "a pawn promoted to a rook, bishop or knight"]
   [:en-passant "a pawn was captured en passant"]
   [:opposite-castling "the kings castled on opposite wings"]
   [:pawn-endgame "kings and pawns only"]
   [:rook-endgame "rooks and pawns only"]
   [:queen-endgame "queens and pawns only"]
   [:bishop-endgame "bishops and pawns only"]
   [:opposite-bishops-endgame "one bishop each, on squares of opposite colour"]
   [:knight-endgame "knights and pawns only"]
   [:bishop-vs-knight-endgame "a bishop against a knight"]
   [:rook-vs-minor-endgame "a rook against a bishop or a knight"]
   [:queen-vs-rook-endgame "a queen against a rook"]])

(def ^:private known (set (map first catalog)))

(def ^:private mate-mark (str \#))

(defn- side [color] (if (= :w color) "white" "black"))

(defn- other [color] (if (= :w color) :b :w))

(defn- on [{:keys [piece square]}] (str "the " piece " on " square))

;; ---------------------------------------------------------------------------
;; Tactics that a move brought onto the board

(defn- held
  "The forks, pins and skewers of one side as {key detail}."
  [board color]
  (let [{:keys [forks pins skewers]} (tactics/motifs board color)]
    (into {}
          (concat
           (for [fork forks]
             [[:fork (:square fork)]
              (str (on fork) " forks " (str/join " and " (map on (:targets fork))))])
           (for [pin pins]
             [[:pin (:square pin) (:square (:pinned pin))]
              (str (on pin) " pins " (on (:pinned pin)) " to the king")])
           (for [skewer skewers]
             [[:skewer (:square skewer) (:square (:front skewer))]
              (str (on skewer) " skewers " (on (:front skewer))
                   ", with " (on (:back skewer)) " behind it")])))))

(defn- held-by-both
  "What each side holds on a board: {:w {key detail} :b {key detail}}."
  [board]
  {:w (held board :w) :b (held board :b)})

(defn- brought
  "The occurrences of the tactics either side holds after a move (`now`)
  that it did not hold before it (`had`), both as `held-by-both` answers."
  [had now]
  (for [color [:w :b]
        [key detail] (get now color)
        :when (not (contains? (get had color) key))]
    {:theme (first key) :side (side color) :detail detail}))

;; ---------------------------------------------------------------------------
;; How the mate was given

(defn- neighbours
  "The squares next to sq, with the rank step of each: [[square rank-step]]."
  [sq]
  (for [df [-1 0 1] dr [-1 0 1]
        :when (not (and (zero? df) (zero? dr)))
        :let  [file (+ (board/file-of sq) df)
               rank (+ (board/rank-of sq) dr)]
        :when (and (<= 0 file 7) (<= 0 rank 7))]
    [(+ file (* 8 rank)) dr]))

(defn- own? [board color sq] (= color (board/color-of (nth board sq))))

(defn- mate-themes
  "The mating patterns of a position in which `mated` is checkmated."
  [board mated]
  (let [king     (board/king-square board mated)
        checkers (board/attackers board king (other mated))
        kinds    (set (map #(board/kind-of (nth board %)) checkers))
        around   (neighbours king)
        forward  (if (= :w mated) 1 -1)
        home?    (= (board/rank-of king) (if (= :w mated) 0 7))]
    (cond-> [:checkmate]
      (and home?
           (some #(and (contains? #{"r" "q"} (board/kind-of (nth board %)))
                       (= (board/rank-of %) (board/rank-of king)))
                 checkers)
           (every? (fn [[sq step]] (or (not= forward step) (own? board mated sq))) around))
      (conj :back-rank-mate)

      (and (= #{"n"} kinds)
           (every? (fn [[sq _]] (own? board mated sq)) around))
      (conj :smothered-mate))))

;; ---------------------------------------------------------------------------
;; What one move shows

(defn- winner [result] (get {"1-0" :w "0-1" :b} result))

(defn- move-themes
  "The occurrences one move shows by itself. `taken-next?` says whether the
  other side then captured on the square the move arrived at."
  [shape san mover result taken-next?]
  (let [{:keys [promotion en-passant? double-check? discovered-check net piece to after]} shape
        offered? (and (<= net -2) taken-next? (= mover (winner result)))]
    (concat
     (when discovered-check
       [{:theme :discovered-check
         :detail (str "check from " (on discovered-check))}])
     (when double-check? [{:theme :double-check}])
     (when en-passant? [{:theme :en-passant}])
     (when promotion [{:theme :promotion :detail (str "to a " promotion)}])
     (when (and promotion (not= "queen" promotion))
       [{:theme :underpromotion :detail (str "to a " promotion)}])
     (when offered?
       [{:theme :sacrifice :detail (str "gives up the " (or promotion piece) " on " to)}])
     (when (and offered? (= "queen" (or promotion piece)))
       [{:theme :queen-sacrifice :detail (str "gives up the queen on " to)}])
     (when (str/ends-with? (str san) mate-mark)
       (for [theme (mate-themes (:board after) (other mover))]
         {:theme theme})))))

;; ---------------------------------------------------------------------------
;; Endgames

(defn- shade [sq] (mod (+ (board/file-of sq) (board/rank-of sq)) 2))

(defn- officers
  "The pieces of `color` that are neither king nor pawn: [[kind square]]."
  [board color]
  (for [sq (range 64)
        :let [piece (nth board sq)
              kind  (board/kind-of piece)]
        :when (and piece (= color (board/color-of piece))
                   (not (contains? #{"k" "p"} kind)))]
    [kind sq]))

(def ^:private rook-and-minor
  "The two pairs of kinds that make a rook against a minor piece."
  (hash-set (hash-set "r" "b") (hash-set "r" "n")))

(defn endgame-class
  "The kind of endgame a board shows, or nil while it is not one of them."
  [board]
  (let [white (officers board :w)
        black (officers board :b)
        kinds (map first (concat white black))
        all?  (fn [kind] (and (seq kinds) (every? #(= kind %) kinds)))
        one?  (and (= 1 (count white)) (= 1 (count black)))
        pair  (set kinds)]
    (cond
      (empty? kinds) (when (some #(= "p" (board/kind-of %)) board) :pawn-endgame)
      (all? "r")     :rook-endgame
      (all? "q")     :queen-endgame
      (all? "n")     :knight-endgame
      (all? "b")     (if (and one? (not= (shade (second (first white)))
                                         (shade (second (first black)))))
                       :opposite-bishops-endgame
                       :bishop-endgame)
      (and one? (= (hash-set "b" "n") pair))    :bishop-vs-knight-endgame
      (and one? (contains? rook-and-minor pair)) :rook-vs-minor-endgame
      (and one? (= (hash-set "q" "r") pair))    :queen-vs-rook-endgame)))

(def ^:private endgame-plies
  "How many positions in a row must show an endgame before it counts: a
  capture that is answered at once passes through one without being one."
  4)

(defn- endgames
  "One occurrence per kind of endgame the game stayed in: the first ply of
  the first stretch of `endgame-plies` positions that show it, or of a
  shorter one the game ends in. `classes` holds the class after each ply."
  [classes]
  (let [stretches (partition-by second (map-indexed vector classes))
        last-ply  (count classes)]
    (vals
     (reduce (fn [found stretch]
               (let [[index class] (first stretch)
                     ply           (inc index)
                     ends-game?    (= last-ply (+ index (count stretch)))]
                 (if (and class (not (contains? found class))
                          (or (<= endgame-plies (count stretch)) ends-game?))
                   (assoc found class {:theme class :ply ply})
                   found)))
             {}
             stretches))))

;; ---------------------------------------------------------------------------
;; A game

(defn- castled
  "The wings each side has castled on after `shape`, and the occurrence when
  that makes them opposite."
  [wings mover shape]
  (if-let [wing (:castle shape)]
    (let [wings (assoc wings mover wing)]
      [wings (when (and (:w wings) (:b wings) (not= (:w wings) (:b wings)))
               [{:theme :opposite-castling}])])
    [wings nil]))

(defn- accepted
  "The sacrifice occurrences of the move before (`pending`), now that
  `shape` has captured on the square it arrived at; nil otherwise."
  [pending shape result]
  (when (and pending (:captured shape) (= (:to shape) (:to (:shape pending))))
    (let [{:keys [san mover ply]} pending]
      (for [theme (move-themes (:shape pending) san mover result true)
            :when (contains? #{:sacrifice :queen-sacrifice} (:theme theme))]
        (assoc theme :ply ply :side (side mover) :san san)))))

(defn game-themes
  "The occurrences of a game record ({:start fen-or-nil :sans [...] :result}),
  ordered by ply; an empty vector when the game does not replay."
  [{:keys [start sans result]}]
  (let [parsed (fen/parse (or start fen/startpos))]
    (if (:error parsed)
      []
      (loop [position (:ok parsed) sans (seq sans) ply 1 wings {} pending nil
             had (held-by-both (:board (:ok parsed)))
             classes [] found []]
        (if (nil? sans)
          (vec (sort-by :ply (concat found (endgames classes))))
          (let [text   (first sans)
                played (san/san->uci position text)]
            (if (:error played)
              []
              (let [mover (:turn position)
                    shape (tactics/move-shape position (:ok played))
                    after (:after shape)
                    now   (held-by-both (:board after))
                    [wings opposite] (castled wings mover shape)
                    here  (concat
                           (for [theme (concat (move-themes shape text mover result false)
                                               opposite)]
                             (assoc theme :side (side mover)))
                           ;; a mated king is attacked along with whatever
                           ;; stands beside it: that is the mate, not a fork
                           (when-not (str/ends-with? text mate-mark)
                             (brought had now)))]
                (recur after
                       (next sans)
                       (inc ply)
                       wings
                       {:shape shape :san text :mover mover :ply ply}
                       now
                       (conj classes (endgame-class (:board after)))
                       (into found
                             (concat (accepted pending shape result)
                                     (map #(assoc % :ply ply :san text) here))))))))))))

;; ---------------------------------------------------------------------------
;; A base

(defn theme-key
  "The theme a request names (\"fork\", \"back-rank-mate\", :fork), or nil when
  it is not one of the catalog."
  [theme]
  (let [key (when theme
              (keyword (str/replace (str/lower-case (name theme)) "_" "-")))]
    (when (contains? known key) key)))

(defn counts
  "How often each theme occurs in `themes-by-id` ({game-id [occurrence ...]}):
  the themes that occur at all, most games first, each with what it means."
  [themes-by-id]
  (let [about (into {} catalog)
        rows  (for [[id occurrences] themes-by-id
                    occurrence occurrences]
                [(:theme occurrence) id])]
    (->> (group-by first rows)
         (map (fn [[theme hits]]
                {:theme       theme
                 :games       (count (set (map second hits)))
                 :occurrences (count hits)
                 :about       (get about theme)}))
         (sort-by (juxt (comp - :games) (comp name :theme)))
         vec)))

(def ^:private study-limit 30)

(defn- won? [record occurrence]
  (= (:side occurrence) (some-> (winner (:result record)) side)))

(defn study
  "The occurrences of one theme in `records`, each with the game it is in:
    {:ok {:theme :about :total n :games n
          :occurrences [{:game id :white :black :result :date :ply :at :side
                         :san :detail} ...]}}
  :at is the ply before the move, the position to solve; `show` with that
  game and :at puts it on the board. The query is {:theme t} plus optional
  :side (\"white\" or \"black\", the side the theme belongs to), :won (true
  keeps only the occurrences of the side that won the game) and :limit (how
  many occurrences to answer with, 30 by default, at most 200). An unknown
  theme is refused naming the known ones."
  [records themes-by-id {:keys [theme won limit] :as query}]
  (let [key (theme-key theme)]
    (if (nil? key)
      {:error :chess/unknown-theme :theme theme
       :known (mapv (comp name first) catalog)
       :problem "expected one of the known themes"}
      (let [wanted (some-> (:side query) str str/lower-case)
            hits   (for [record records
                         occurrence (get themes-by-id (:id record))
                         :when (and (= key (:theme occurrence))
                                    (or (nil? wanted) (= wanted (:side occurrence)))
                                    (or (not won) (won? record occurrence)))]
                     (let [headers (:headers record)]
                       (cond-> {:game   (:id record)
                                :white  (get headers "White")
                                :black  (get headers "Black")
                                :result (:result record)
                                :ply    (:ply occurrence)
                                :at     (dec (:ply occurrence))}
                         (get headers "Date")  (assoc :date (get headers "Date"))
                         (:side occurrence)    (assoc :side (:side occurrence))
                         (:san occurrence)     (assoc :san (:san occurrence))
                         (:detail occurrence)  (assoc :detail (:detail occurrence)))))]
        {:ok {:theme       key
              :about       (get (into {} catalog) key)
              :total       (count hits)
              :games       (count (set (map :game hits)))
              :occurrences (vec (take (min 200 (max 1 (or limit study-limit))) hits))}}))))
