(ns hive-chess.base
  "A study base of games: PGN dumps split, each game read as a record with the
  position key of every ply, indexed by the move played from a position, and
  searched by what a game is.

  Pure and portable (no JVM, no regex): the store of hive-chess.base.store
  only carries these records to disk and back. A game record is
    {:id :source :headers :result :start :plies :sans :keys :pgn}
  where :keys holds the position key before every ply and after the last one,
  so a game of n plies has n+1 of them. A position key is the first four FEN
  fields of a position (placement, side, castling, en passant): the four that
  say which position it is, without the move counters that differ between two
  move orders reaching it."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]
            [hive-chess.san :as san]))

;; ---------------------------------------------------------------------------
;; Splitting a dump

(defn- comment-state
  "The brace-comment state after reading `line`: inside a comment stays inside
  until a closing brace, and outside one a brace opens a comment."
  [line inside?]
  (reduce (fn [state c]
            (cond
              (= c \{) true
              (= c \}) false
              :else    state))
          inside?
          line))

(defn- closed
  "`games` with `current` added as a game, unless it is blank."
  [games current]
  (let [text (str/trim (str/join "\n" current))]
    (if (str/blank? text) games (conj games text))))

(defn split-games
  "The single-game PGN texts of a dump, in order. A game starts at the first
  line after a blank one that begins with `[Event `, and a line inside a brace
  comment starts nothing even when it begins that way."
  [text]
  (loop [lines   (seq (str/split-lines (str text)))
         inside? false
         current []
         games   []]
    (if (nil? lines)
      (closed games current)
      (let [line    (first lines)
            starts? (and (not inside?) (str/starts-with? line "[Event "))
            games   (if starts? (closed games current) games)
            current (if starts? [line] (conj current line))]
        (recur (next lines) (comment-state line inside?) current games)))))

;; ---------------------------------------------------------------------------
;; Records

(defn- split-on-space
  "The parts of `text` between its spaces."
  [text]
  (loop [text (str text) acc []]
    (if-let [i (str/index-of text " ")]
      (recur (subs text (inc i)) (conj acc (subs text 0 i)))
      (conj acc text))))

(defn- capture-of
  "The square one file over from `sq` and one rank behind the side to move,
  whose pawn could capture onto `sq`; nil off the board."
  [sq turn]
  (let [file (board/file-of sq)
        rank (+ (board/rank-of sq) (if (= :w turn) -1 1))]
    (when (<= 0 file 7)
      (when (<= 0 rank 7)
        (+ file (* 8 rank))))))

(defn- reachable-ep?
  "True when the en passant square is one a pawn of the side to move can
  actually capture onto. Two move orders that reach one position differ in
  their FEN only by such a square, so it is dropped when nobody can use it."
  [{:keys [board turn ep]}]
  (boolean
   (when ep
     (let [pawn (if (= :w turn) "P" "p")]
       (some #(when-let [from (capture-of ep turn)]
                (when (and (= from %) (= pawn (nth board from))) true))
             [(dec ep) (inc ep)])))))

(defn position-key
  "Which position this is, for comparing positions across games: the first
  four FEN fields, with an en passant square no pawn can use written as `-`."
  [position]
  (let [fields (take 4 (split-on-space (fen/emit position)))]
    (str/join " " (if (reachable-ep? position)
                    fields
                    (concat (take 3 fields) ["-"])))))

(defn- mainline-keys
  "The position key before every ply of `sans` played from `position`, and the
  one after the last ply: {:ok keys}, or a refusal when a ply does not play."
  [position sans]
  (loop [position position sans sans acc [(position-key position)]]
    (if (empty? sans)
      {:ok (vec acc)}
      (let [played (san/line position [(first sans)])]
        (if (:error played)
          (assoc played :ply (- (count acc) 1))
          (recur (get-in played [:ok :position])
                 (rest sans)
                 (conj acc (position-key (get-in played [:ok :position])))))))))

(defn- mainline
  "The SAN of a parsed mainline. The tree a parse answers with IS the
  mainline; each node's :variations are its alternatives, which are left to
  the annotate side."
  [tree]
  (mapv :san tree))

(defn- with-index [refusal index]
  (cond-> refusal (some? index) (assoc :index index)))

(defn- start-position
  "The position a game's headers start it from: its FEN tag, else the initial
  position."
  [headers]
  (fen/parse (or (get headers "FEN") fen/startpos)))

(defn game-record
  "The record of one game: {:ok record}, or the refusal of pgn/parse (or of
  the game's FEN tag or of an illegal ply) with the game's `index` in the dump
  when one is given. Only the mainline is read; variations are ignored."
  ([id source text] (game-record id source text nil))
  ([id source text index]
   (let [parsed (pgn/parse text)]
     (if (:error parsed)
       (with-index parsed index)
       (let [{:keys [headers tree result fen]} (:ok parsed)
             start (start-position headers)]
         (if (:error start)
           (with-index start index)
           (let [sans (mainline tree)
                 keys (mainline-keys (:ok start) sans)]
             (if (:error keys)
               (with-index (:error keys) index)
               {:ok {:id      id
                     :source  source
                     :headers headers
                     :result  (or result "*")
                     :start   fen
                     :plies   (count sans)
                     :sans    sans
                     :keys    (:ok keys)
                     :pgn     (str text)}}))))))))

(defn summary
  "What a game is, for a list: who played, how it ended, when, where and in
  which round."
  [record]
  (let [headers (:headers record)]
    (cond-> {:id     (:id record)
             :white  (get headers "White")
             :black  (get headers "Black")
             :result (:result record)}
      (get headers "Date")  (assoc :date (get headers "Date"))
      (get headers "Event") (assoc :event (get headers "Event"))
      (get headers "Round") (assoc :round (get headers "Round")))))

(def ^:private outcomes
  "How each result counts from White's side. A game still under way (`*`) is
  counted as a draw, the only bucket that neither side wins."
  {"1-0" :white "0-1" :black "1/2-1/2" :draw})

(defn- count-move
  "One game's move out of one position, counted under the game's result."
  [index key san outcome id]
  (update-in index [key san]
             (fn [cell]
               (let [cell (or cell {:games [] :white 0 :draw 0 :black 0})]
                 (cond-> (update cell outcome inc)
                   (not (some #{id} (:games cell))) (update :games conj id))))))

(defn index
  "The index of `records`: {position-key {san {:games [ids] :white n :draw n
  :black n}}}. Each move a game played is counted under the game's result, in
  the position it was played from."
  [records]
  (reduce (fn [index {:keys [id keys sans result]}]
            (let [outcome (get outcomes result :draw)]
              (reduce (fn [index [key san]] (count-move index key san outcome id))
                      index
                      (map vector keys sans))))
          {}
          records))

(defn- score
  "The white points of a move, as a percentage of its games: 100 per White
  win, 50 per draw."
  [{:keys [white draw black]}]
  (let [total (+ white draw black)]
    (if (pos? total)
      (quot (+ (* 100 white) (* 50 draw)) total)
      0)))

(defn- games-by-id
  "The summary of each of the ids, in the order given, dropping an id the
  records do not hold."
  [records ids]
  (let [by-id (into {} (map (juxt :id summary)) records)]
    (vec (keep by-id ids))))

(defn explore
  "What the base played from `key`: every move out of it, most played first,
  each with its counts, its White-point-of-view score in percent, and up to
  five of the games that played it. Answers {:ok {:total n :moves [...]}};
  a position the base never reached answers with an empty :moves."
  [index records key]
  (let [ranked (mapv (fn [[san {:keys [games white draw black]}]]
                       {:san   san
                        :count (count games)
                        :white white
                        :draw  draw
                        :black black
                        :score (score {:white white :draw draw :black black})
                        :games (games-by-id records (take 5 games))})
                     (sort-by (fn [[_ counts]] (- (count (:games counts))))
                              (seq (get index key {}))))]
    {:ok {:total (reduce + (map :count ranked)) :moves ranked}}))

(def ^:private summary-limit
  "How many games find-games answers with at most."
  50)

(defn- folded
  "`text` lower-cased, for a case-insensitive comparison; an empty string for
  nil."
  [text]
  (str/lower-case (str text)))

(defn- contains-text?
  "True when `wanted` is a substring of `text`, ignoring case."
  [text wanted]
  (str/includes? (folded text) (folded wanted)))

(defn- year-of [record]
  (let [date (str (get-in record [:headers "Date"]))]
    (when (<= 4 (count date)) (subs date 0 4))))

(defn- name-matches?
  "True when a game matches the `wanted` player as White or as Black; the
  `{side wanted}` pairs are the sides to look at."
  [headers pairs]
  (some (fn [[side wanted]] (contains-text? (get headers side) wanted)) pairs))

(defn- matches?
  "True when a record answers every filter of `query`. Names and the event are
  case-insensitive substrings, the result is exact, the year is the year of
  the Date tag, and :opening-sans means the first moves are exactly that
  list."
  [record query]
  (let [{:keys [player white black event result year opening-sans]} query
        headers (:headers record)
        pairs   (concat (when player [["White" player] ["Black" player]])
                        (when white [["White" white]])
                        (when black [["Black" black]]))]
    (and (or (empty? pairs) (name-matches? headers pairs))
         (or (nil? event) (contains-text? (get headers "Event") event))
         (or (nil? result) (= result (:result record)))
         (or (nil? year) (= (str year) (year-of record)))
         (or (empty? opening-sans)
             (= (vec opening-sans) (vec (take (count opening-sans) (:sans record))))))))

(defn matching
  "The records that answer every filter of `query` (the filters of
  `find-games`), all of them and in order."
  [records query]
  (filter #(matches? % query) records))

(defn find-games
  "The summaries of the games matching `query`
  {:player :white :black :event :result :year :opening-sans [san ...]}, at
  most 50 of them. Answers {:ok {:total n :games [...]}}."
  [records query]
  (let [hits (matching records query)]
    {:ok {:total (count hits) :games (mapv summary (take summary-limit hits))}}))
