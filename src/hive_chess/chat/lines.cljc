(ns hive-chess.chat.lines
  "The lines an agent writes into its answer, as variations of the study, and
  as references a board can follow. Portable.

  An answer names lines in backticks: `5...Be6 6.Nge2 Bc8`. A model asked to
  put its lines on the board as branches often writes them only into the text,
  so the text is read after the turn: every quoted line that starts with a
  move number is played from that move of the game and becomes a variation the
  reader can step through. Quoted moves without a number continue the line
  quoted before them in the same paragraph (`5...Nxe4` is not an escape:
  `6.fxg4 Nxc3 7.bxc3`). The paragraph, without its backticks, is the comment
  on the line's first new move.

  Every quoted line that can be played, a move of the game itself included,
  is also a reference: its text and the place key of the position it leads
  to, so a board can go there when the reader clicks it in the answer.

  The board is the judge of what is a move: a quoted word that is not a legal
  move from where the line stands (`d4/e4`, `Bxc4` played too early) leaves
  the rest of the line out. A line already in the tree adds nothing, so its
  notes are kept. No regex: move numbers and backticks are read by character."
  (:require [clojure.string :as str]
            [hive-chess.game :as game]
            [hive-chess.san :as san]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:private comment-limit 400)

(def ^:private blank-char? #{\space \tab \newline \return})

(defn- digit? [c] (<= 48 (int c) 57))

(defn- words
  "A text cut at whitespace."
  [s]
  (->> (partition-by blank-char? s)
       (remove #(blank-char? (first %)))
       (map #(apply str %))))

(defn- numbered
  "A word as [move-number dots rest] when it opens with a move number
  (`5.`, `5...`, `5.f3`, `5...Be6`), else nil."
  [word]
  (let [digits (count (take-while digit? word))
        dots   (count (take-while #{\.} (drop digits word)))]
    (when (and (pos? digits) (pos? dots))
      [#?(:clj (Long/parseLong (subs word 0 digits)) :cljs (js/parseInt (subs word 0 digits) 10))
       dots
       (subs word (+ digits dots))])))

(defn- quoted-line
  "A quoted text as {:ply n-or-nil :moves [word…]}: :ply is the ply its first
  move number names (white's move n is 2n-1, black's 2n), nil when the text
  opens with a move. nil when it holds no move."
  [quoted]
  (loop [ws (words quoted) ply nil moves []]
    (if-let [word (first ws)]
      (if-let [[n dots rest] (numbered word)]
        (let [ply (or ply (when (empty? moves) (+ (* 2 (dec n)) (if (>= dots 3) 2 1))))]
          (recur (next ws) ply (if (str/blank? rest) moves (conj moves rest))))
        (recur (next ws) ply (conj moves word)))
      (when (seq moves) {:ply ply :moves moves}))))

(defn- quoted-parts
  "The texts between backticks."
  [paragraph]
  (loop [cs (seq paragraph) inside? false current [] out []]
    (cond
      (nil? cs)         out
      (= \` (first cs)) (recur (next cs) (not inside?) []
                               (if inside? (conj out (apply str current)) out))
      inside?           (recur (next cs) true (conj current (first cs)) out)
      :else             (recur (next cs) false current out))))

(defn- without-marker
  "A paragraph without the list marker it may open with (`1.`, `-`, `*`)."
  [paragraph]
  (let [t          (str/triml paragraph)
        first-word (first (words t))
        [_ dots rest] (when first-word (numbered first-word))]
    (cond
      (and (= 1 dots) (str/blank? rest)) (str/triml (subs t (count first-word)))
      (or (str/starts-with? t "- ") (str/starts-with? t "* ")) (subs t 2)
      :else t)))

(defn- comment-of [paragraph]
  (let [text (str/trim (str/replace (without-marker paragraph) "`" ""))]
    (if (> (count text) comment-limit)
      (str (subs text 0 (dec comment-limit)) "…")
      text)))

(defn- paragraph-lines
  "The lines quoted in one paragraph:
  [{:at ply :moves [san…] :comment text :quoted [[text moves-so-far]…]}]."
  [paragraph]
  (let [lines (reduce (fn [lines part]
                        (if-let [t (quoted-line part)]
                          (cond
                            ;; a numbered quote starts a line, unless its number
                            ;; is the next move of the line quoted before it
                            (and (:ply t)
                                 (not (and (seq lines)
                                           (= (:ply t) (+ (:at (peek lines))
                                                          (count (:moves (peek lines))))))))
                            (conj lines {:at (:ply t) :moves (:moves t)
                                         :quoted [[part (count (:moves t))]]})

                            (seq lines)
                            (let [i     (dec (count lines))
                                  moves (into (get-in lines [i :moves]) (:moves t))]
                              (-> lines
                                  (assoc-in [i :moves] moves)
                                  (update-in [i :quoted] conj [part (count moves)])))

                            :else lines)
                          lines))
                      []
                      (quoted-parts paragraph))]
    (mapv #(assoc % :comment (comment-of paragraph)) lines)))

;; ---------------------------------------------------------------------------
;; Lines written in plain prose: `(6.Nge2 Bc8 7.Ng3)` without backticks

(def ^:private san-chars (set "abcdefgh12345678KQRBNOx=+#!?-"))
(def ^:private san-start (set "abcdefghKQRBNO"))
(def ^:private opening   #{\( \[})
(def ^:private closing   #{\) \] \, \; \: \.})

(defn- san-ish?
  "Could the word be a move in SAN? The board decides later; this only keeps
  prose words out."
  [w]
  (and (<= 2 (count w) 8)
       (contains? san-start (first w))
       (every? san-chars w)
       (or (= \O (first w)) (some digit? w))))

(defn- shape
  "A prose word as {:lead :core :trail :kind}: the brackets before it, the
  punctuation after it, and :kind :number (`8.`), :numbered (`8...e5`),
  :move (`Nf3`), or nil."
  [w]
  (let [lead  (apply str (take-while opening w))
        body  (subs w (count lead))
        n     (numbered body)]
    (if (and n (str/blank? (nth n 2)))
      {:lead lead :core body :trail "" :kind :number}
      (let [trail (apply str (reverse (take-while closing (reverse body))))
            core  (subs body 0 (- (count body) (count trail)))
            n     (numbered core)]
        {:lead lead :core core :trail trail
         :kind (cond
                 (and n (san-ish? (nth n 2))) :numbered
                 n                            nil
                 (san-ish? core)              :move)}))))

(defn- run-at
  "The prose run of moves starting at chunk `i`: the index of its last chunk,
  or nil when no run starts there. A run opens on a move number, or on a
  bracket when `continuing?` (a line already ran in this paragraph); it goes
  on over moves and move numbers, and stops at a bracket or after
  punctuation."
  [chunks i continuing?]
  (let [first-word (shape (nth chunks i))
        starts?    (case (:kind first-word)
                     (:number :numbered) true
                     :move (and continuing? (seq (:lead first-word)))
                     false)
        word-at    (fn [k] (when (< k (count chunks)) (shape (nth chunks k))))]
    (when starts?
      (loop [k i w first-word moves? (not= :number (:kind first-word))]
        (let [next-k (+ k 2)
              nw     (word-at next-k)]
          (if (and (str/blank? (:trail w))
                   nw (:kind nw) (str/blank? (:lead nw))
                   (not (and (= :number (:kind w)) (#{:number :numbered} (:kind nw)) (= k i))))
            (recur next-k nw (or moves? (not= :number (:kind nw))))
            (when moves? k)))))))

(defn- marked-prose
  "Plain text with every run of moves put in backticks."
  [text continuing?]
  (let [chunks (mapv #(apply str %) (partition-by blank-char? text))]
    (loop [i 0 out [] continuing? continuing?]
      (if (>= i (count chunks))
        [(apply str out) continuing?]
        (let [chunk (nth chunks i)
              end   (when-not (blank-char? (first chunk)) (run-at chunks i continuing?))]
          (if-not end
            (recur (inc i) (conj out chunk) continuing?)
            (let [first-word (shape (nth chunks i))
                  last-word  (shape (nth chunks end))
                  inner      (if (> end i)
                               (concat [(:core first-word)]
                                       (subvec chunks (inc i) end)
                                       [(:core last-word)])
                               [(:core first-word)])]
              (recur (inc end)
                     (conj out (:lead first-word) "`" (apply str inner) "`"
                           (if (> end i) (:trail last-word) (:trail first-word)))
                     true))))))))

(defn marked
  "The answer with every line written in plain prose put in backticks, as if
  the agent had quoted it: `(6.Nge2 Bc8 7.Ng3)` becomes (`6.Nge2 Bc8 7.Ng3`).
  What is already quoted stays as it is."
  [text]
  (->> (str/split (str text) #"\n" -1)  ; pattern-exempt: a literal newline, the last one kept
       (map (fn [paragraph]
              (let [parts (str/split paragraph #"`" -1)]  ; pattern-exempt: a literal backtick
                (loop [ps parts i 0 out [] continuing? false]
                  (if-let [p (first ps)]
                    (if (odd? i)
                      (recur (next ps) (inc i) (conj out (str "`" p "`")) true)
                      (let [[m c] (marked-prose p continuing?)]
                        (recur (next ps) (inc i) (conj out m) c)))
                    (apply str out))))))
       (str/join "\n")))

(defn lines-of
  "Every numbered line quoted in an answer:
  [{:at ply :moves [san…] :comment text :quoted [[text moves-so-far]…]}],
  :at counted in plies from 1, as `game/branch` takes it."
  [text]
  (into [] (mapcat paragraph-lines) (str/split-lines (str text))))

(defn- new-node?
  [g path]
  (nil? (game/node-at (:tree g) path)))

(defn- longest-legal
  "The longest start of `moves` the game can play from before mainline ply
  `at`, with the path it ends on: {:moves :ok :path}, or nil."
  [g at moves]
  (some (fn [n]
          (let [b (game/branch g {:at at :moves (subvec moves 0 n)})]
            (when-not (:error b) (assoc b :moves (subvec moves 0 n)))))
        (range (count moves) 0 -1)))

(defn- grown-by
  [{:keys [game refs]} {:keys [at moves comment quoted]}]
  (let [moves (vec moves)
        legal (longest-legal game at moves)]
    (if-not legal
      {:game game :refs refs}
      (let [first-move (game/branch game {:at at :moves (subvec moves 0 1)})
            grown      (cond
                         (not (new-node? game (:path legal)))
                         game

                         ;; the comment on the line's first move, then the rest of the line
                         (new-node? game (:path first-move))
                         (let [opened (game/branch game {:at at :moves (subvec moves 0 1)
                                                         :comment comment})]
                           (:ok (game/branch (:ok opened) {:at at :moves (:moves legal)})))

                         :else
                         (:ok (game/branch game {:at at :moves (:moves legal) :comment comment})))
            here       (game/position-at grown (if (<= at 1) [] [(- at 2)]))
            refs       (reduce (fn [refs [text upto]]
                                 (let [played (when (and (:ok here) (<= upto (count (:moves legal))))
                                                (san/line (:ok here) (subvec moves 0 upto)))]
                                   (if-let [position (:position (:ok played))]
                                     (assoc refs text (game/place-key position))
                                     refs)))
                               refs
                               quoted)]
        {:game grown :refs refs}))))

(defn grown
  "`g` with every line quoted in `text` added as a variation, and the
  references of the answer, and the answer with its prose lines quoted
  (`marked`): {:game g :refs {quoted-text place-key} :text marked-text}. The
  cursor does not move."
  [g text]
  (let [text (marked text)]
    (assoc (reduce grown-by {:game g :refs {}} (lines-of text)) :text text)))
