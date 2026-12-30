(ns hive-chess.pgn
  "An annotated game tree rendered as PGN and read back from it. Pure and
  portable.

  A tree is a vector of nodes, one per move of a line:
    {:san \"Nf3\" :nags [1] :comment \"develops\" :variations [tree ...]}
  A variation is an alternative to the move of the node that holds it, so it
  starts from the same position as that move."
  (:require [clojure.string :as str]
            [hive-chess.fen :as fen]
            [hive-chess.san :as san]))

(def nag-of
  "The Numeric Annotation Glyph of each move mark."
  {"!" 1 "?" 2 "!!" 3 "??" 4 "!?" 5 "?!" 6})

(defn- comment-text
  "A comment made safe for PGN braces: a closing brace would end it early."
  [text]
  (str "{" (str/replace (str/trim (str text)) "}" ")") "}"))

(defn- movetext
  "The words of one line. `turn` and `number` describe the position the line
  starts from. A Black move is numbered (`12...`) when it opens the line or
  follows any token a reader would have to skip: a NAG, a comment or a
  variation."
  [turn number nodes]
  (loop [nodes nodes turn turn number number numbered? true out []]
    (if (empty? nodes)
      out
      (let [{:keys [san nags comment variations]} (first nodes)
            label  (cond
                     (= :w turn) (str number ".")
                     numbered?   (str number "..."))
            words  (cond-> out
                     label          (conj label)
                     true           (conj san)
                     (seq nags)     (into (map #(str "$" %) nags))
                     comment        (conj (comment-text comment))
                     (seq variations)
                     (into (mapcat (fn [variation]
                                     (concat [(str \()] (movetext turn number variation) [(str \))]))
                                   variations)))]
        (recur (rest nodes)
               (if (= :w turn) :b :w)
               (if (= :b turn) (inc number) number)
               (boolean (or (seq nags) comment (seq variations)))
               words)))))

(def ^:private roster ["Event" "Site" "Date" "Round" "White" "Black" "Result"])

(defn- header-order
  "The sort key of a tag outside the seven-tag roster: PGN wants SetUp before
  the FEN it applies to, and both before any other extra tag."
  [tag]
  (cond
    (= "SetUp" tag) [0 tag]
    (= "FEN" tag)   [1 tag]
    :else           [2 tag]))

(defn- header-lines [headers]
  (let [named (merge {"Event" "?" "Site" "?" "Date" "????.??.??" "Round" "?"
                      "White" "?" "Black" "?" "Result" "*"}
                     headers)
        extra (sort-by header-order (remove (set roster) (keys named)))]
    (map (fn [k] (str "[" k " \"" (str/replace (str (get named k)) "\"" "'") "\"]"))
         (concat roster extra))))

(defn render
  "The PGN text of a game:
    {:position position   ; the position the tree starts from
     :tree     tree
     :headers  {\"White\" \"...\"}   ; optional; string keys
     :comment  \"...\"}             ; optional, placed before the first move
  A start other than the initial position is written with SetUp and FEN."
  [{:keys [position tree headers comment]}]
  (let [start   (fen/emit position)
        headers (cond-> (or headers {})
                  (not= fen/startpos start) (assoc "SetUp" "1" "FEN" start))
        result  (get headers "Result" "*")]
    (str (str/join "\n" (header-lines headers))
         "\n\n"
         (str/join " " (concat (when comment [(comment-text comment)])
                               (movetext (:turn position) (:fullmove position) tree)
                               [result]))
         "\n")))

;; ---------------------------------------------------------------------------
;; Reading PGN back into the tree: a character tokenizer, then a parser

(def ^:private whitespace-chars #{\space \tab \newline \return})

(def ^:private digit-chars #{\0 \1 \2 \3 \4 \5 \6 \7 \8 \9})

(def ^:private letter-chars (set (map char (concat (range 65 91) (range 97 123)))))

(def ^:private move-chars (into (set "=+#-") (concat letter-chars digit-chars)))

(def ^:private mark-chars #{\! \?})

(def ^:private result-texts ["1-0" "0-1" "1/2-1/2"])

(defn- refuse
  "An invalid-PGN error naming the character index the trouble starts at."
  [index problem]
  {:error :chess/invalid-pgn :token index :problem problem})

(defn- nag-numbers
  "The glyph numbers of the suffix marks glued to a move: `!?` is 5."
  [marks]
  (loop [ms (seq marks) out []]
    (if (empty? ms)
      out
      (recur (drop 2 ms) (conj out (get nag-of (apply str (take 2 ms))))))))

(defn- step-to [next-index] {:token nil :next next-index})

(defn- skip-to-line-end [cs i]
  (let [n (count cs)]
    (loop [i i]
      (if (or (>= i n) (= \newline (nth cs i)))
        i
        (recur (inc i))))))

(defn- skip-whitespace [cs i]
  (let [n (count cs)]
    (loop [j i]
      (if (and (< j n) (contains? whitespace-chars (nth cs j)))
        (recur (inc j))
        j))))

(defn- scan-digits-length [cs i]
  (let [n (count cs)]
    (loop [j i]
      (if (and (< j n) (contains? digit-chars (nth cs j)))
        (recur (inc j))
        j))))

(defn- scan-comment
  "The text of the brace comment opening at i. Nothing but the closing brace
  ends it, so a brace inside is harmless."
  [cs i]
  (let [n (count cs)]
    (loop [j (inc i) out []]
      (if (>= j n)
        (refuse i "a comment is not closed with a closing brace")
        (if (= \} (nth cs j))
          {:ok (apply str out) :next (inc j)}
          (recur (inc j) (conj out (nth cs j))))))))

(defn- scan-tag-value
  "The text of a quoted tag value opening at i; a backslash takes the next
  character literally."
  [cs i]
  (let [n (count cs)]
    (loop [j i out []]
      (cond
        (>= j n) (refuse i "a tag value is not closed with a quote")

        (= \\ (nth cs j))
        (if (< (inc j) n)
          (recur (+ j 2) (conj out (nth cs (inc j))))
          (refuse i "a tag value ends in a lone backslash"))

        (= \" (nth cs j)) {:ok (apply str out) :next (inc j)}

        :else (recur (inc j) (conj out (nth cs j)))))))

(defn- scan-tag
  "The tag pair opening at i: a name, a quoted value and a closing bracket."
  [cs i]
  (let [n         (count cs)
        name-from (skip-whitespace cs (inc i))
        name-to   (loop [k name-from]
                    (if (and (< k n)
                             (not (contains? whitespace-chars (nth cs k)))
                             (not= \" (nth cs k))
                             (not= \] (nth cs k)))
                      (recur (inc k))
                      k))
        quote-at  (skip-whitespace cs name-to)]
    (cond
      (= name-from name-to) (refuse i "a tag pair needs a tag name")

      (not= \" (nth cs quote-at nil))
      (refuse quote-at "a tag name must be followed by a quoted value")

      :else
      (let [value (scan-tag-value cs (inc quote-at))]
        (if (:error value)
          value
          (let [close-at (skip-whitespace cs (:next value))]
            (if (= \] (nth cs close-at nil))
              {:token {:type :tag
                       :name  (apply str (subvec cs name-from name-to))
                       :value (:ok value)}
               :next  (inc close-at)}
              (refuse (:next value)
                      "a tag value must be closed with a quote and a bracket"))))))))

(defn- scan-nag-number
  "A run of suffix marks read as glyph numbers: `!?` is 5, `!!??` is 3 and 4."
  [cs i]
  (let [n (count cs)
        to (loop [k i]
             (if (and (< k n) (contains? mark-chars (nth cs k))) (recur (inc k)) k))]
    {:token {:type :nag :numbers (nag-numbers (apply str (subvec cs i to)))}
     :next to}))

(defn- scan-nag [cs i]
  (let [to (scan-digits-length cs (inc i))]
    (if (= to (inc i))
      (refuse i "a dollar sign needs a glyph number")
      {:token {:type :nag :numbers [(parse-long (apply str (subvec cs (inc i) to)))]}
       :next  to})))

(defn- scan-move
  "A move token and the suffix marks glued to it. Starting on a digit, the
  move number and result forms are tried first."
  [cs i]
  (let [n      (count cs)
        digit? (contains? digit-chars (nth cs i))
        found  (when digit?
                 (first (filter #(and (<= (+ i (count %)) n)
                                      (= % (apply str (subvec cs i (+ i (count %))))))
                                result-texts)))
        stops  (scan-digits-length cs i)
        dots   (when (and digit? (not found) (< stops n) (= \. (nth cs stops)))
                 (loop [k stops]
                   (if (and (< k n) (= \. (nth cs k))) (recur (inc k)) k)))
        after  (or (when found (+ i (count found))) dots i)
        to     (if found
                 after
                 (loop [j after]
                   (if (and (< j n) (contains? move-chars (nth cs j)))
                     (recur (inc j))
                     j)))
        marks-to (if found
                   to
                   (loop [k to]
                     (if (and (< k n) (contains? mark-chars (nth cs k)))
                       (recur (inc k))
                       k)))]
    (cond
      found
      {:token {:type :result :text found} :next to}

      dots
      {:token {:type :move-number :text (apply str (subvec cs i dots))} :next dots}

      (= to i)
      (refuse i (str "unexpected character " (nth cs i)))

      :else
      {:token {:type :move
               :text (apply str (subvec cs i to))
               :nags (nag-numbers (apply str (subvec cs to marks-to)))}
       :next marks-to})))

(defn- token-at
  "The token the text opens with at index i."
  [cs i c]
  (cond
    (contains? whitespace-chars c) (step-to (inc i))
    (= \; c) (step-to (skip-to-line-end cs (inc i)))
    (= \( c) {:token {:type :lparen} :next (inc i)}
    (= \) c) {:token {:type :rparen} :next (inc i)}
    (= \* c) {:token {:type :result :text "*"} :next (inc i)}
    (= \{ c) (let [found (scan-comment cs i)]
               (if (:error found)
                 found
                 {:token {:type :comment :text (:ok found)} :next (:next found)}))
    (= \$ c) (scan-nag cs i)
    (contains? mark-chars c) (scan-nag-number cs i)
    (= \[ c) (scan-tag cs i)
    (or (contains? digit-chars c) (contains? letter-chars c)) (scan-move cs i)
    :else (refuse i (str "unexpected character " c))))

(defn- tokenize
  "The tokens of a PGN text, each with the character index it starts at."
  [text]
  (let [cs (vec text)
        n  (count cs)]
    (loop [i 0 acc []]
      (if (>= i n)
        {:ok acc}
        (let [found (token-at cs i (nth cs i))]
          (if (:error found)
            found
            (recur (:next found)
                   (if-let [token (:token found)]
                     (conj acc (assoc token :at i))
                     acc))))))))

(declare check-line)

(defn- parse-line
  "The nodes of one line, from token index i. At depth above zero running out
  of tokens is an unclosed variation; at zero the line just ends. Answers
  {:ok {:nodes nodes :next index}}, the index the line stopped at (past the
  closing parenthesis of a variation), or an error value."
  [tokens i depth]
  (loop [i i nodes [] pending nil]
    (let [token (nth tokens i nil)
          kind  (:type token)
          last? (dec (count nodes))]
      (cond
        (nil? token)
        (if (pos? depth)
          (refuse i "a variation is not closed with a closing parenthesis")
          {:ok {:nodes nodes :next i}})

        (= :rparen kind)
        (if (pos? depth)
          {:ok {:nodes nodes :next (inc i)}}
          (refuse (:at token) "a closing parenthesis with no variation open"))

        (= :result kind) {:ok {:nodes nodes :next i}}

        (= :tag kind) (refuse (:at token) "a tag pair inside the movetext")

        (= :move-number kind) (recur (inc i) nodes pending)

        (= :comment kind)
        (if (empty? nodes)
          (recur (inc i) nodes
                 (if pending (str pending " " (:text token)) (:text token)))
          (recur (inc i)
                 (update-in nodes [last? :comment]
                            #(if % (str % " " (:text token)) (:text token)))
                 pending))

        (= :nag kind)
        (if (empty? nodes)
          (refuse (:at token) "an annotation with no move to attach to")
          (recur (inc i) (update-in nodes [last? :nags] into (:numbers token)) pending))

        (= :move kind)
        (recur (inc i)
               (conj nodes {:san (:text token)
                            :nags (vec (:nags token))
                            :comment pending
                            :variations []})
               nil)

        :else
        (if (empty? nodes)
          (refuse (:at token) "a variation with no move to attach to")
          (let [inner (parse-line tokens (inc i) (inc depth))]
            (if (:error inner)
              inner
              (recur (:next (:ok inner))
                     (update-in nodes [last? :variations] conj (:nodes (:ok inner)))
                     pending))))))))

(defn- read-header-block
  "The tag pairs a text opens with, as {:ok {:headers headers :rest tokens}}.
  A tag pair that turns up later, inside the movetext, is refused."
  [tokens]
  (let [read (loop [rest-tokens tokens headers {}]
               (if (= :tag (:type (first rest-tokens)))
                 (recur (rest rest-tokens)
                        (assoc headers
                               (:name (first rest-tokens))
                               (:value (first rest-tokens))))
                 {:headers headers :rest rest-tokens}))]
    (if-let [stray (first (filter #(= :tag (:type %)) (:rest read)))]
      (refuse (:at stray) "a tag pair inside the movetext")
      {:ok read})))

(defn- result-token
  "The Result tag when it names a result, else nil."
  [headers]
  (let [written (get headers "Result")]
    (when (some #{written} result-texts) written)))

(defn- read-tail
  "What follows the movetext: the result token, then trailing comments.
  Answers {:ok result}, falling back to the Result tag or `*`."
  [tokens i fallback]
  (let [n (count tokens)]
    (loop [i i result nil]
      (if (>= i n)
        {:ok (or result fallback "*")}
        (let [token (nth tokens i)
              kind  (:type token)]
          (cond
            (= :comment kind) (recur (inc i) result)

            (= :result kind)
            (if result
              (refuse (:at token) "a second result")
              (recur (inc i) (:text token)))

            :else (refuse (:at token) "a token after the end of the movetext")))))))

(defn- check-variations [position variations path]
  (loop [vs variations]
    (if (empty? vs)
      {:ok position}
      (let [inside (check-line position (first vs) path)]
        (if (:error inside) inside (recur (rest vs)))))))

(defn- check-line
  "Replay a line from position through hive-chess.san/line. Answers
  {:ok final-position} or the first refusal, named by :ply and by :path, the
  variation indexes it was reached through."
  [position nodes path]
  (loop [nodes nodes position position ply 0]
    (if (empty? nodes)
      {:ok position}
      (let [{:keys [san variations]} (first nodes)
            played (san/line position [san])]
        (if (:error played)
          {:error :chess/illegal-move-in-pgn
           :ply ply :san san :path path
           :fen (:fen played) :legal (:legal played)}
          (let [inside (check-variations position variations (conj path ply))]
            (if (:error inside)
              inside
              (recur (rest nodes) (:position (:ok played)) (inc ply)))))))))

(defn parse-tree
  "The game a PGN text describes, read but NOT replayed:
    {:ok {:headers {tag value} :fen start-fen-or-nil :tree tree :result result
          :position start-position}}
  or the refusal of a malformed text or of its FEN tag. The moves are not
  checked against the rules: `parse` does that, and a reader that replays the
  mainline itself (hive-chess.base) need not pay for it twice."
  [text]
  (let [tokens (tokenize (str text))]
    (if (:error tokens)
      tokens
      (let [block (read-header-block (:ok tokens))]
        (if (:error block)
          block
          (let [{:keys [headers rest]} (:ok block)
                line (parse-line rest 0 0)]
            (if (:error line)
              line
              (let [tail (read-tail rest (:next (:ok line)) (result-token headers))]
                (if (:error tail)
                  tail
                  (let [start-text (get headers "FEN")
                        start      (fen/parse (or start-text fen/startpos))]
                    (if (:error start)
                      (assoc start :token (:at (first (filter #(= "FEN" (:name %)) (:ok tokens)))))
                      {:ok {:headers  headers
                            :fen      start-text
                            :tree     (:nodes (:ok line))
                            :result   (:ok tail)
                            :position (:ok start)}})))))))))))

(defn check-tree
  "Replay every line of a parsed `tree` from `position`: {:ok final-position}
  or the refusal {:error :chess/illegal-move-in-pgn :ply :san :path ...} of
  the first move the rules refuse."
  [position tree]
  (check-line position tree []))

(defn parse
  "The game a PGN text describes:
    {:ok {:headers {tag value} :fen start-fen-or-nil :tree tree :result result}}
  where the tree is exactly what render takes. A malformed text answers
  {:error :chess/invalid-pgn :token index :problem text} and an illegal move
  {:error :chess/illegal-move-in-pgn :ply n :san text :path [variation-index ...]};
  nothing throws.

  Every line is replayed with hive-chess.san/line from the start position (the
  FEN tag, else the initial position); a variation is replayed from the
  position before the move it replaces."
  [text]
  (let [read (parse-tree text)]
    (if (:error read)
      read
      (let [played (check-tree (:position (:ok read)) (:tree (:ok read)))]
        (if (:error played)
          played
          {:ok (dissoc (:ok read) :position)})))))
