(ns hive-chess.pgn
  "An annotated game tree rendered as PGN. Pure and portable.

  A tree is a vector of nodes, one per move of a line:
    {:san \"Nf3\" :nags [1] :comment \"develops\" :variations [tree ...]}
  A variation is an alternative to the move of the node that holds it, so it
  starts from the same position as that move."
  (:require [clojure.string :as str]
            [hive-chess.fen :as fen]))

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
  follows a comment or a variation."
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
                                     (concat ["("] (movetext turn number variation) [")"]))
                                   variations)))]
        (recur (rest nodes)
               (if (= :w turn) :b :w)
               (if (= :b turn) (inc number) number)
               (boolean (or comment (seq variations)))
               words)))))

(def ^:private roster ["Event" "Site" "Date" "Round" "White" "Black" "Result"])

(defn- header-lines [headers]
  (let [named (merge {"Event" "?" "Site" "?" "Date" "????.??.??" "Round" "?"
                      "White" "?" "Black" "?" "Result" "*"}
                     headers)]
    (map (fn [k] (str "[" k " \"" (str/replace (str (get named k)) "\"" "'") "\"]"))
         (concat roster (sort (remove (set roster) (keys named)))))))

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
