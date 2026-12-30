(ns hive-chess.base
  "A study base of games: PGN dumps split, each game read as a record with the
  position key of every ply, indexed by the move played from a position, and
  searched by what a game is.

  Pure and portable (no JVM, no regex): the store of hive-chess.base.store
  only carries these records to disk and back. A game record is
    {:id :source :headers :result :start :plies :sans :keys :pgn}
  where :keys holds the position key before every ply and after the last one,
  so a game of n plies has n+1 of them. A position key is a 64-bit hash of
  the four things that say which position it is (placement, side, castling,
  usable en passant square), without the move counters that differ between
  two move orders reaching it; see position-key and key-version."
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
  actually capture onto: a pawn of that side stands on a file next to the
  square, on the rank behind it. Two move orders that reach one position
  differ only by such a square, so it is dropped when nobody can use it.
  (Before key-version 2 this was tested on the wrong squares and never held,
  so every key dropped the square.)"
  [{:keys [board turn ep]}]
  (boolean
   (when ep
     (let [pawn (if (= :w turn) "P" "p")]
       (some (fn [beside]
               (when (= (board/rank-of beside) (board/rank-of ep))
                 (when-let [from (capture-of beside turn)]
                   (= pawn (nth board from)))))
             (filter #(<= 0 % 63) [(dec ep) (inc ep)]))))))

(def key-version
  "The kind of position key a record's :keys hold. A cached record of another
  version is re-derived from its PGN (version 1 was the four-field FEN
  string; 2 is the 64-bit Zobrist hash below)."
  2)

(defn- longs-vec
  "`xs` as a vector of primitive longs where the host has one."
  [xs]
  #?(:clj (into (vector-of :long) xs) :cljs (vec xs)))

#?(:clj
   (defn- mix64
     "The splitmix64 finalizer: a well-spread 64-bit value for `z`."
     ^long [^long z]
     (let [z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 30))
                                 -4658895280553007687)
           z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 27))
                                 -7723592293110705685)]
       (bit-xor z (unsigned-bit-shift-right z 31)))))

#?(:clj
   (def ^:private zobrist
     "The random 64-bit words of the key: 12 pieces x 64 squares, then the
     side to move, the four castling rights and the eight en passant files.
     Fixed (a seeded splitmix64 stream), so a key means the same in every
     run and in every cached record."
     (let [table (long-array 781)]
       (dotimes [i 781]
         (aset table i (mix64 (unchecked-multiply (inc i) -7046029254386353131))))
       table)))

(def ^:private piece-index
  {"P" 0 "N" 1 "B" 2 "R" 3 "Q" 4 "K" 5 "p" 6 "n" 7 "b" 8 "r" 9 "q" 10 "k" 11})

(def ^:private castling-index {"K" 769 "Q" 770 "k" 771 "q" 772})

(defn- fen-key
  "The four-field FEN key: placement, side, castling, en passant (written
  `-` when no pawn can use it)."
  [position]
  (let [fields (take 4 (split-on-space (fen/emit position)))]
    (str/join " " (if (reachable-ep? position)
                    fields
                    (concat (take 3 fields) ["-"])))))

(defn position-key
  "Which position this is, for comparing positions across games: a 64-bit
  Zobrist hash of the four things that make two positions one, the
  placement, the side to move, the castling rights and the en passant square
  when a pawn of the side to move can actually capture onto it (the move
  counters are left out, so two move orders reaching one position share a
  key). Two different positions collide with probability about 2^-64 per
  pair: for the 1.3 million positions of 16,000 games, about 5 in 10^8 for
  any collision at all, which is negligible for a study base."
  [{:keys [board turn castling ep] :as position}]
  #?(:clj
     (let [z (longs zobrist)
           placed (loop [sq 0 h 0]
                    (if (= 64 sq)
                      h
                      (let [piece (nth board sq)]
                        (recur (inc sq)
                               (if piece
                                 (bit-xor h (aget z (+ (* 64 (long (piece-index piece))) sq)))
                                 h)))))
           sided  (if (= :b turn) (bit-xor placed (aget z 768)) placed)
           rights (reduce (fn [h right] (bit-xor (long h) (aget z (long (castling-index right)))))
                          sided castling)]
       (if (reachable-ep? position)
         (bit-xor (long rights) (aget z (+ 773 (long (board/file-of ep)))))
         rights))
     :cljs (fen-key position)))

(defn- intern-san
  "One shared copy of a SAN text: a base of thousands of games holds only a
  few thousand distinct moves."
  [text]
  #?(:clj (.intern ^String text) :cljs text))

(defn- mainline-keys
  "The SANs of `sans` as the rules write them, and the position key before
  every ply and after the last one, played from `position` in one pass:
  {:ok {:sans [..] :keys [..]}}, or a refusal naming the ply that does not
  play. Each SAN is resolved by the piece and square it names, never by the
  full move list."
  [position sans]
  (loop [position position sans (seq sans) out [] keys [(position-key position)]]
    (if (nil? sans)
      {:ok {:sans out :keys (longs-vec keys)}}
      (let [text (first sans)
            move (san/read-move position text)]
        (if (nil? move)
          {:error :chess/illegal-move-in-pgn :ply (count out) :san text :path []
           :fen (fen/emit position)}
          (let [after (board/apply-move position move)]
            (recur after (next sans) (conj out (intern-san text))
                   (conj keys (position-key after)))))))))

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

(defn- branched?
  "True when some node of the mainline carries a variation."
  [tree]
  (boolean (some #(seq (:variations %)) tree)))

(defn game-record
  "The record of one game: {:ok record}, or the refusal of the PGN (malformed,
  a bad FEN tag, or an illegal ply) with the game's `index` in the dump when
  one is given. Only the mainline is kept; a game with variations still has
  them checked against the rules, as pgn/parse would.

  The text is read once (pgn/parse-tree) and the mainline replayed once,
  giving the keys on the way, instead of a full parse and a second replay.
  The record's :keys are 64-bit position keys (see position-key) and its
  :sans interned strings; :key-version says which kind of key it holds."
  ([id source text] (game-record id source text nil))
  ([id source text index]
   (let [parsed (pgn/parse-tree text)]
     (if (:error parsed)
       (with-index parsed index)
       (let [{:keys [headers tree result fen position]} (:ok parsed)
             checked (when (branched? tree) (pgn/check-tree position tree))]
         (if (:error checked)
           (with-index checked index)
           (let [played (mainline-keys position (mainline tree))]
             (if (:error played)
               (with-index played index)
               (let [{:keys [sans keys]} (:ok played)]
                 {:ok {:id          id
                       :source      source
                       :headers     headers
                       :result      (or result "*")
                       :start       fen
                       :plies       (count sans)
                       :sans        sans
                       :keys        keys
                       :key-version key-version
                       :pgn         (str text)}})))))))))

(defn compact
  "`record` as the base keeps it in memory and in its record cache: without
  the PGN text, the keys a primitive long vector, the SANs interned and
  the headers a plain map. A record of either shape answers every search."
  [record]
  (-> (dissoc record :pgn)
      (update :headers #(into {} %))
      (update :sans #(into [] (map intern-san) %))
      (update :keys longs-vec)))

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
  "One game's move out of one position, counted under the game's result, in
  the cells {san {:games [ids] :white n :draw n :black n}} of that position."
  [cells san outcome id]
  (update cells san
          (fn [cell]
            (let [cell (or cell {:games [] :white 0 :draw 0 :black 0})]
              (cond-> (update cell outcome inc)
                (not (some #{id} (:games cell))) (update :games conj id))))))

(def ^:private outcome-code {:white 0 :draw 1 :black 2})
(def ^:private code-outcome [:white :draw :black])

(defn- posting
  "One ply of the index, packed in a long: the game's ordinal in the index's
  :ids, the move's ordinal in its :sans table, and the game's outcome."
  [game san outcome]
  (+ (* game 4194304) (* san 4) (outcome-code outcome)))

(defn- posting-game [p] (quot p 4194304))
(defn- posting-san [p] (quot (mod p 4194304) 4))
(defn- posting-outcome [p] (code-outcome (mod p 4)))

(defn- entry-order
  "Index entries [key posting] sort by key, then posting: by game in import
  order, then by move."
  [[ka pa] [kb pb]]
  (let [by-key (compare ka kb)]
    (if (zero? by-key) (compare pa pb) by-key)))

(defn- merged
  "The two sorted entry sequences as one: the old index's [keys postings]
  and the new entries, already sorted."
  [old-keys old-postings fresh]
  (let [n (count old-keys)]
    (loop [i 0 fresh (seq fresh) ks (transient []) ps (transient [])]
      (let [old   (when (< i n) [(nth old-keys i) (nth old-postings i)])
            new   (first fresh)
            take-old? (and old (or (nil? new) (neg? (entry-order old new))))]
        (cond
          take-old? (recur (inc i) fresh (conj! ks (first old)) (conj! ps (second old)))
          new       (recur i (next fresh) (conj! ks (first new)) (conj! ps (second new)))
          :else     [(longs-vec (persistent! ks)) (longs-vec (persistent! ps))])))))

(def empty-index
  "The index of no games."
  {:ids [] :sans [] :keys (longs-vec []) :postings (longs-vec [])})

(defn index-into
  "`index` with `records` added: (index-into (index a) b) is (index (concat a
  b)). Only the new records are read: their plies are sorted and merged into
  the index's sorted arrays.

  The index is flat, so that a base of thousands of games stays small: :ids
  the game ids in import order, :sans the distinct moves in order of first
  appearance, and two parallel sorted vectors of longs, :keys the position
  key before a ply and :postings that ply's game, move and outcome. The
  index holds game ids, never records; `cells` reads one position back."
  [index records]
  (let [{:keys [ids sans]} (or index empty-index)
        san-of (zipmap sans (range))
        step   (fn [[san-of sans entries game] {:keys [keys result] :as record}]
                 (let [outcome (get outcomes result :draw)]
                   (loop [plies (map vector keys (:sans record)) san-of san-of sans sans
                          entries entries]
                     (if-let [[key san] (first plies)]
                       (let [known (get san-of san)
                             code  (or known (count sans))]
                         (recur (rest plies)
                                (if known san-of (assoc san-of san code))
                                (if known sans (conj sans san))
                                (conj entries [key (posting game code outcome)])))
                       [san-of sans entries (inc game)]))))
        [_ sans entries _] (reduce step [san-of sans [] (count ids)] records)
        [ks ps] (merged (:keys index empty-index) (:postings index empty-index)
                        (sort entry-order entries))]
    {:ids      (into ids (map :id) records)
     :sans     sans
     :keys     ks
     :postings ps}))

(defn index
  "The index of `records` (see index-into): each move a game played is
  counted under the game's result, in the position it was played from."
  [records]
  (index-into empty-index records))

(defn- first-at-least
  "The first position in the sorted `keys` holding `key` or more."
  [keys key]
  (loop [lo 0 hi (count keys)]
    (if (< lo hi)
      (let [mid (quot (+ lo hi) 2)]
        (if (neg? (compare (nth keys mid) key))
          (recur (inc mid) hi)
          (recur lo mid)))
      lo)))

(defn cells
  "What the index says was played from the position `key`:
  {san {:games [ids] :white n :draw n :black n}}, the games in import order;
  empty when no game reached it."
  [{:keys [ids sans keys postings]} key]
  (loop [i (first-at-least keys key) found {}]
    (if (and (< i (count keys)) (= key (nth keys i)))
      (let [p (nth postings i)]
        (recur (inc i)
               (count-move found (nth sans (posting-san p)) (posting-outcome p)
                           (nth ids (posting-game p)))))
      found)))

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
  (let [wanted (set ids)
        by-id  (into {} (comp (filter #(contains? wanted (:id %)))
                              (map (juxt :id summary)))
                     records)]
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
                              (seq (cells index key))))]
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
