(ns hive-chess.game
  "A study of one game that lasts: the game tree with its branches, the
  comment, mark and arrows of every move, and the move the study stands on.
  Pure and portable; a study is plain data, so a store keeps it as it is.

  The tree is the tree of hive-chess.pgn: a vector of nodes, each
    {:san :nags :comment :arrows :variations [tree ...]}
  where a variation is an alternative to the move of the node that holds it.
  A place in the tree is a path: [] is the start, [i] is mainline move i
  (counted from 0), and [i v j] is move j of variation v of mainline move i,
  to any depth. The study's :cursor is such a path, and it names the position
  AFTER that move.

  Playing a move from the cursor follows the tree when the move is already
  there and grows a branch when it is not, so a line an explanation plays out
  becomes a branch a reader can step through. Every refusal is an error value
  in the :chess/* family."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]
            [hive-chess.san :as san]
            [hive-chess.tactics :as tactics]))

;; ---------------------------------------------------------------------------
;; Paths

(defn- node-keys
  "The get-in keys of the node at a non-empty path."
  [path]
  (into [(first path)]
        (mapcat (fn [[variation index]] [:variations variation index]))
        (partition 2 (rest path))))

(defn- line-keys
  "The get-in keys of the line (the vector of nodes) that holds the node at a
  non-empty path; empty for the mainline."
  [path]
  (pop (node-keys path)))

(defn- line-at [tree keys] (if (empty? keys) tree (get-in tree keys)))

(defn- put-line [tree keys line] (if (empty? keys) line (assoc-in tree keys line)))

(defn node-at
  "The node at `path`, or nil when the tree has none there (and for the start)."
  [tree path]
  (when (and (seq path) (odd? (count path)) (every? #(and (integer? %) (<= 0 %)) path))
    (get-in tree (node-keys path))))

(defn- next-path
  "The path of the move after the one at `path`, in the same line."
  [path]
  (if (empty? path) [0] (conj (pop path) (inc (peek path)))))

(defn- previous-path
  "The path of the move before the one at `path`: the one before it in its
  line, or, from the first move of a variation, the move before the one the
  variation replaces. [] from a first move of the game."
  [path]
  (cond
    (empty? path)       []
    (pos? (peek path))  (conj (pop path) (dec (peek path)))
    (= 1 (count path))  []
    :else               (previous-path (pop (pop path)))))

(defn sans-to
  "The moves from the start to the move at `path`, in SAN."
  [tree path]
  (loop [line tree path (seq path) out []]
    (if (nil? path)
      out
      (let [index (first path)
            more  (next path)]
        (if (nil? more)
          (into out (map :san) (subvec line 0 (inc index)))
          (recur (get-in line [index :variations (first more)])
                 (next more)
                 (into out (map :san) (subvec line 0 index))))))))

;; ---------------------------------------------------------------------------
;; Opening a study

(defn- bare-node [san]
  {:san san :nags [] :comment nil :arrows [] :variations []})

(declare checked-line arrow arrow-colors)

(defn- parts
  "The parts of `text` between the occurrences of `separator`."
  [text separator]
  (loop [text (str text) out []]
    (if-let [index (str/index-of text separator)]
      (recur (subs text (+ index (count separator))) (conj out (subs text 0 index)))
      (conj out text))))

(defn- read-cal
  "A comment with its [%cal ...] command read out of it: the arrows other
  boards write into a PGN comment come back as the arrows of the move."
  [comment]
  (let [text  (str comment)
        open  (str/index-of text "[%cal ")
        close (when open (str/index-of text "]" open))]
    (if close
      (let [letters (into {} (map (fn [[color letter]] [letter color])) arrow-colors)]
        {:comment (not-empty (str/trim (str (subs text 0 open) (subs text (inc close)))))
         :arrows  (vec (keep (fn [item]
                               (let [item (str/trim item)]
                                 (when (= 5 (count item))
                                   (arrow {:from  (subs item 1 3)
                                           :to    (subs item 3 5)
                                           :color (get letters (subs item 0 1))}))))
                             (parts (subs text (+ open 6) close) ",")))})
      {:comment comment :arrows []})))

(defn- checked-node
  "One node read in `position`: its move in the SAN this core writes, its
  variations checked from the same position."
  [position node path]
  (let [found (san/san->uci position (:san node))]
    (if (:error found)
      (assoc found :path path)
      (let [built (reduce (fn [acc [index variation]]
                            (let [line (checked-line position variation (conj path index))]
                              (if (:error line) (reduced line) (update acc :ok conj (:ok line)))))
                          {:ok []}
                          (map-indexed vector (:variations node)))]
        (if (:error built)
          built
          {:ok   (let [read (read-cal (:comment node))]
                   {:san        (:ok (san/uci->san position (:ok found)))
                    :nags       (vec (:nags node))
                    :comment    (:comment read)
                    :arrows     (into (vec (:arrows node)) (:arrows read))
                    :variations (:ok built)})
           :next (:ok (board/make-move position (:ok found)))})))))

(defn- checked-line
  "A line of nodes played from `position`: {:ok line}, or the refusal of the
  first move that does not play, with the path it stands at."
  [position line prefix]
  (loop [position position index 0 out []]
    (if (= index (count line))
      {:ok out}
      (let [node (checked-node position (nth line index) (conj prefix index))]
        (if (:error node)
          node
          (recur (:next node) (inc index) (conj out (:ok node))))))))

(defn open
  "A study of a game: {:ok game}. `spec` names the game as
    {:id text :fen fen :moves [san-or-uci ...] :tree tree :headers {tag value}}
  with either :moves (a mainline) or :tree (a tree with variations, as
  hive-chess.pgn/parse answers it); :fen defaults to the initial position.
  Every move is checked and written in SAN. The cursor starts on the last
  mainline move."
  [{:keys [id fen moves tree headers]}]
  (let [parsed (fen/parse (or fen :startpos))]
    (if (:error parsed)
      parsed
      (let [line (checked-line (:ok parsed) (or tree (mapv bare-node moves)) [])]
        (if (:error line)
          line
          {:ok {:id      id
                :start   (:ok parsed)
                :tree    (:ok line)
                :cursor  (if (seq (:ok line)) [(dec (count (:ok line)))] [])
                :headers (or headers {})
                :comment nil}})))))

;; ---------------------------------------------------------------------------
;; Where the study stands

(defn position-at
  "The position after the move at `path`: {:ok position}, or a refusal when
  the tree has no move there."
  [{:keys [start tree]} path]
  (cond
    (empty? path)          {:ok start}
    (node-at tree path)    {:ok (:position (:ok (san/line start (sans-to tree path))))}
    :else                  {:error :chess/no-such-move :path (vec path)
                            :problem "the game tree has no move at that path"}))

(defn position
  "The position the study stands on."
  [game]
  (:ok (position-at game (:cursor game))))

(defn- continuations
  "The moves the tree holds from the place at `path`: the next move of the
  line first, then the variations that replace it, each with the path it
  leads to."
  [tree path]
  (let [following (next-path path)]
    (if-let [node (node-at tree following)]
      (into [{:san (:san node) :path following}]
            (map-indexed (fn [index variation]
                           {:san (:san (first variation)) :path (conj following index 0)}))
            (:variations node))
      [])))

(def mark-of
  "The move mark of each Numeric Annotation Glyph."
  (into {} (map (fn [[mark nag]] [nag mark])) pgn/nag-of))

(defn- mark-at [node] (some mark-of (:nags node)))

(defn describe
  "The study as a reader needs it: where it stands, how it got there, what the
  move there carries, and where the tree goes on from it."
  [{:keys [id tree cursor start headers] :as game}]
  (let [node     (node-at tree cursor)
        standing (position game)
        sans     (sans-to tree cursor)
        status   (board/status standing)]
    (cond-> {:id        id
             :path      cursor
             :mainline? (>= 1 (count cursor))
             :ply       (count sans)
             :line      (san/numbered start sans)
             :fen       (fen/emit standing)
             :turn      (if (= :w (:turn standing)) "white" "black")
             :check     (:check? status)
             :next      (continuations tree cursor)
             :plies     (count tree)}
      (seq headers)        (assoc :headers headers)
      (:result status)     (assoc :result (name (:result status)))
      (:san node)          (assoc :move (:san node))
      (mark-at node)       (assoc :mark (mark-at node))
      (:comment node)      (assoc :comment (:comment node))
      (seq (:arrows node)) (assoc :arrows (:arrows node))
      (and (empty? cursor) (:comment game)) (assoc :comment (:comment game)))))

;; ---------------------------------------------------------------------------
;; Moving through the tree

(defn goto
  "Stand on another move: {:ply n} for the mainline (0 is the start) or
  {:path path} for any move of the tree."
  [{:keys [tree] :as game} {:keys [ply path]}]
  (let [wanted (cond
                 path          (vec path)
                 (nil? ply)    nil
                 (zero? ply)   []
                 :else         [(dec ply)])]
    (cond
      (nil? wanted)
      {:error :chess/no-place :problem "name a place with ply (mainline) or path"}

      (or (empty? wanted) (node-at tree wanted))
      {:ok (assoc game :cursor wanted)}

      :else
      {:error :chess/no-such-move :path wanted :plies (count tree)
       :problem "the game tree has no move there"})))

(defn back
  "Stand on the move before the cursor's."
  [game]
  {:ok (update game :cursor previous-path)})

(defn forward
  "Stand on the next move of the cursor's line; refused at its end."
  [{:keys [tree cursor] :as game}]
  (let [following (next-path cursor)]
    (if (node-at tree following)
      {:ok (assoc game :cursor following)}
      {:error :chess/end-of-line :path cursor :problem "the line ends here"})))

;; ---------------------------------------------------------------------------
;; Growing the tree

(defn- step
  "Play one move from the cursor: follow the tree where it already holds the
  move, add it at the end of a line, or open a variation beside the move the
  line holds there."
  [{:keys [tree cursor] :as game} move]
  (let [standing (position game)
        found    (san/san->uci standing move)]
    (if (:error found)
      (assoc found :path cursor)
      (let [san       (:ok (san/uci->san standing (:ok found)))
            following (next-path cursor)
            keys      (line-keys following)
            line      (line-at tree keys)
            held      (get line (peek following))
            beside    (when held
                        (first (keep-indexed (fn [index variation]
                                               (when (= san (:san (first variation))) index))
                                             (:variations held))))]
        {:ok (cond
               (nil? held)
               (assoc game
                      :tree (put-line tree keys (conj line (bare-node san)))
                      :cursor following)

               (= san (:san held))
               (assoc game :cursor following)

               beside
               (assoc game :cursor (conj following beside 0))

               :else
               (assoc game
                      :tree (update-in tree (conj (node-keys following) :variations)
                                       conj [(bare-node san)])
                      :cursor (conj following (count (:variations held)) 0)))}))))

(defn play
  "Play `moves` (SAN or UCI) from the cursor, one after the other. A move the
  tree already holds is followed; a new one at the end of a line extends it;
  a new one where the line goes on differently opens a branch. The cursor
  ends on the last move. An illegal move is refused with the legal ones and
  nothing is played."
  [game moves]
  (reduce (fn [acc move]
            (let [stepped (step (:ok acc) move)]
              (if (:error stepped) (reduced stepped) stepped)))
          {:ok game}
          moves))

(defn branch
  "Add a line to the tree without moving the cursor: `moves` played from the
  position before mainline move :at (counted in plies from 1), or from the
  cursor when :at is absent, with an optional :comment on its last move.
  Answers {:ok game :path path-of-the-last-move}."
  [game {:keys [at moves comment]}]
  (let [from (if at (goto game {:ply (dec at)}) {:ok game})]
    (cond
      (:error from) from
      (empty? moves) {:error :chess/empty-variation
                      :problem "a branch needs at least one move"}
      :else
      (let [played (play (:ok from) moves)]
        (if (:error played)
          played
          (let [end (:cursor (:ok played))]
            {:ok   (cond-> (assoc (:ok played) :cursor (:cursor game))
                     comment (assoc-in (into [:tree] (conj (node-keys end) :comment)) comment))
             :path end}))))))

(defn prune
  "Remove the branch the cursor stands in, and stand on the move it replaced.
  Refused on the mainline, which is the game itself."
  [{:keys [tree cursor] :as game}]
  (if (>= 1 (count cursor))
    {:error :chess/not-a-branch :path cursor
     :problem "the cursor is on the mainline; only a branch can be removed"}
    (let [holder  (vec (drop-last 2 cursor))
          index   (nth cursor (- (count cursor) 2))
          keys    (conj (node-keys holder) :variations)
          kept    (vec (keep-indexed (fn [i variation] (when (not= i index) variation))
                                     (get-in tree keys)))]
      {:ok (assoc game :tree (assoc-in tree keys kept) :cursor holder)})))

;; ---------------------------------------------------------------------------
;; Notes on a move

(def arrow-colors
  "The colours an arrow may have, and the letter PGN writes for each."
  {"green" "G" "red" "R" "yellow" "Y" "blue" "B"})

(defn- arrow
  "An arrow as the study keeps it, or nil when its squares or colour are not
  real."
  [{:keys [from to color]}]
  (let [from  (str/lower-case (str from))
        to    (str/lower-case (str to))
        color (str/lower-case (str (or color "green")))]
    (when (and (fen/square-index from) (fen/square-index to) (not= from to)
               (contains? arrow-colors color))
      {:from from :to to :color color})))

(defn note
  "Write on the cursor's move: :comment (text; \"\" clears it), :mark (one of
  ! ? !! ?? !? ?!; \"\" clears it) and :arrows (a list of {:from :to :color},
  replacing the ones there; [] clears them). At the start, :comment is the
  game's comment and a mark or arrows are refused."
  [{:keys [cursor] :as game} {:keys [comment mark arrows] :as written}]
  (let [nag    (get pgn/nag-of mark)
        drawn  (map arrow arrows)
        at     (when (seq cursor) (into [:tree] (node-keys cursor)))]
    (cond
      (and (seq mark) (nil? nag))
      {:error :chess/unknown-mark :mark mark :problem "expected one of ! ? !! ?? !? ?!"}

      (some nil? drawn)
      {:error :chess/invalid-arrow :arrows (vec arrows)
       :problem "an arrow needs from and to squares and a colour of green, red, yellow or blue"}

      (and (nil? at) (or (contains? written :mark) (contains? written :arrows)))
      {:error :chess/no-move-here :problem "the start has no move to mark or draw on"}

      (nil? at)
      {:ok (cond-> game (contains? written :comment) (assoc :comment (not-empty comment)))}

      :else
      {:ok (cond-> game
             (contains? written :comment) (assoc-in (conj at :comment) (not-empty comment))
             (contains? written :mark)    (assoc-in (conj at :nags) (if nag [nag] []))
             (contains? written :arrows)  (assoc-in (conj at :arrows) (vec drawn)))})))

(defn- threat-lines
  "The arrows of one side's threats in `position`, in `color`: its mates in
  one, then the captures that win material."
  [position side color found]
  (concat
   (for [san (:mates found)
         :let [uci (:ok (san/san->uci (assoc position :turn side :ep nil) san))]
         :when uci]
     {:from (subs uci 0 2) :to (subs uci 2 4) :color color})
   (for [{:keys [from square]} (:captures found)]
     {:from from :to square :color color})))

(defn threat-arrows
  "The arrows of what stands in `position`: green for what the side to move
  can play at once (mate, a capture that wins material), red for what the
  other side threatens, yellow for a pin. At most `limit` per side."
  ([position] (threat-arrows position 4))
  ([position limit]
   (let [mover   (:turn position)
         waiting (if (= :w mover) :b :w)
         mine    (tactics/threats position mover)
         theirs  (tactics/threats position waiting)
         pinned  (fn [found]
                   (for [{:keys [square pinned]} (:pins found)]
                     {:from square :to (:square pinned) :color "yellow"}))]
     (vec (distinct (concat (take limit (threat-lines position mover "green" mine))
                            (take limit (threat-lines position waiting "red" theirs))
                            (pinned mine)
                            (pinned theirs)))))))

;; ---------------------------------------------------------------------------
;; The study as PGN and as a document for a board

(defn- cal
  "The arrows of a move as the PGN comment command other boards read."
  [arrows]
  (when (seq arrows)
    (str "[%cal "
         (str/join "," (map (fn [{:keys [from to color]}]
                              (str (get arrow-colors color) from to))
                            arrows))
         "]")))

(defn- written-line
  "A line with the arrows of each move folded into its comment."
  [line]
  (mapv (fn [node]
          (let [text (str/trim (str (:comment node) " " (cal (:arrows node))))]
            (assoc node
                   :comment (not-empty text)
                   :variations (mapv written-line (:variations node)))))
        line))

(defn pgn
  "The study as PGN: every branch as a variation, every comment and mark, and
  the arrows as [%cal ...] in the comment of their move."
  [{:keys [start tree headers comment]}]
  (pgn/render {:position start :tree (written-line tree) :headers headers :comment comment}))

(defn place-key
  "A name for a position that a board can compute too: the piece placement,
  the side to move and the move number."
  [position]
  (let [fields (parts (fen/emit position) " ")]
    (str (nth fields 0) " " (nth fields 1) " " (nth fields 5))))

(defn- spoken
  "The text a board shows for a move: the mark in front of the comment."
  [node]
  (not-empty (str/trim (str (mark-at node) " " (:comment node)))))

(defn- notes
  "{place-key {:text :arrows}} for every move of a line that carries a
  comment, a mark or arrows, variations included."
  [position line]
  (loop [position position nodes (seq line) out {}]
    (if (nil? nodes)
      out
      (let [node  (first nodes)
            after (:position (:ok (san/line position [(:san node)])))
            inner (reduce (fn [acc variation] (merge acc (notes position variation)))
                          {}
                          (:variations node))
            text  (spoken node)
            here  (when (or text (seq (:arrows node)))
                    {(place-key after) (cond-> {}
                                         text                 (assoc :text text)
                                         (seq (:arrows node)) (assoc :arrows (:arrows node)))})]
        (recur after (next nodes) (merge out inner here))))))

(defn document
  "What a board needs to show the study: the PGN, the mainline ply to stand
  on (the ply a branch leaves the mainline at, when the cursor is in one),
  the mainline comments by ply for a board that knows no branches, the notes
  of every move by place key, and the place key of the cursor."
  [{:keys [start tree cursor comment] :as game}]
  (let [mainline (into {}
                       (keep-indexed (fn [index node]
                                       (when-let [text (spoken node)] [(inc index) text])))
                       tree)]
    (cond-> {:pgn    (pgn game)
             :at     (cond
                       (empty? cursor)      0
                       (= 1 (count cursor)) (inc (first cursor))
                       :else                (first cursor))
             :notes  (notes start tree)
             :cursor (place-key (position game))}
      (or comment (seq mainline))
      (assoc :comments (cond-> mainline comment (assoc 0 comment))))))
