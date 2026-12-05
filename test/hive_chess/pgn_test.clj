(ns hive-chess.pgn-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]
            [hive-chess.san :as san]))

(defn- pos [text] (:ok (fen/parse text)))

(defn- default-headers []
  ["[Event \"?\"]" "[Site \"?\"]" "[Date \"????.??.??\"]" "[Round \"?\"]"
   "[White \"?\"]" "[Black \"?\"]" "[Result \"*\"]"])

(defn- doc
  "A whole PGN document: the header lines, a blank line, the movetext."
  [headers movetext]
  (str (str/join "\n" headers) "\n\n" movetext "\n"))

(defn- movetext
  "The movetext block of a rendered game: after the blank line, result kept."
  [text]
  (str/trimr (last (str/split text #"\n\n"))))

(defn- header-lines-of [text]
  (vec (remove str/blank? (str/split-lines (first (str/split text #"\n\n"))))))

(defn- render-start [tree] (pgn/render {:position (pos fen/startpos) :tree tree}))

;; A legal position with Black to move: 1. e4.
(def black-to-move "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1")

(defn- render-after-e4 [tree]
  (pgn/render {:position (pos black-to-move) :tree tree}))

(deftest mainline
  (is (= (doc (default-headers) "1. e4 e5 2. Nf3 *")
         (render-start [{:san "e4"} {:san "e5"} {:san "Nf3"}])))
  (testing "an empty game is the headers, a blank line and the result"
    (is (= (doc (default-headers) "*") (render-start [])))))

(deftest a-black-move-is-numbered-after-a-comment
  (is (= "1. e4 {x} 1... e5 2. Nf3 *"
         (movetext (render-start [{:san "e4" :comment "x"}
                                  {:san "e5"} {:san "Nf3"}])))
      "the Black move after a comment carries its number"))

(deftest a-black-move-is-numbered-after-a-variation
  (testing "in a line that starts with White"
    (is (= "1. e4 e5 ( 1... c5 ) 2. Nf3 *"
           (movetext (render-start [{:san "e4"}
                                    {:san "e5" :variations [[{:san "c5"}]]}
                                    {:san "Nf3"}])))))
  (testing "in a line that starts with Black"
    (is (= "1... e5 ( 1... c5 ) 2. Nf3 *"
           (movetext (render-after-e4 [{:san "e5" :variations [[{:san "c5"}]]}
                                       {:san "Nf3"}]))))))

(deftest a-black-move-opens-a-line-numbered
  (is (= "1... e5 2. Nf3 Nc6 *"
         (movetext (render-after-e4 [{:san "e5"} {:san "Nf3"} {:san "Nc6"}]))))
  (testing "and keeps its number after a comment of its own"
    (is (= "1... e5 {x} 2. Nf3 *"
           (movetext (render-after-e4 [{:san "e5" :comment "x"}
                                       {:san "Nf3"}]))))))

(deftest a-variation-is-parenthesised-and-carries-the-move-number
  (testing "it starts at the number of the move it replaces"
    (is (= "1. e4 ( 1. d4 d5 ) 1... e5 *"
           (movetext (render-start [{:san "e4" :variations [[{:san "d4"} {:san "d5"}]]}
                                    {:san "e5"}])))))
  (testing "several variations each get their own parentheses"
    (is (= "1. e4 ( 1. d4 ) ( 1. c4 ) 1... e5 *"
           (movetext (render-start [{:san "e4" :variations [[{:san "d4"}] [{:san "c4"}]]}
                                    {:san "e5"}])))))
  (testing "nested variations stay nested"
    (is (= "1. e4 ( 1. d4 ( 1. Nf6 ) ) *"
           (movetext (render-start [{:san "e4"
                                     :variations [[{:san "d4"
                                                    :variations [[{:san "Nf6"}]]}]]}])))))
  (testing "the mainline carries on after the variation closes"
    (is (= "1. e4 e5 2. Nf3 ( 2. d4 d5 ) 2... Nc6 *"
           (movetext (render-start [{:san "e4"} {:san "e5"}
                                    {:san "Nf3" :variations [[{:san "d4"} {:san "d5"}]]}
                                    {:san "Nc6"}]))))))

(deftest nags-print-as-dollar-number
  (is (= "1. e4 $1 $4 1... e5 *"
         (movetext (render-start [{:san "e4" :nags [1 4]}
                                  {:san "e5"}]))))
  (testing "every mark in the table has its glyph"
    (is (= {"!" 1 "?" 2 "!!" 3 "??" 4 "!?" 5 "?!" 6} pgn/nag-of))))

(deftest a-comment-cannot-be-ended-early
  (let [text (render-start [{:san "e4" :comment "a } b"} {:san "e5"}])]
    (is (= "1. e4 {a ) b} 1... e5 *" (movetext text)))
    (is (= 1 (count (re-seq #"\}" (movetext text))))
        "only the closing brace that ends the comment")
    (testing "the game comment is defended the same way"
      (let [text (pgn/render {:position (pos fen/startpos) :tree [{:san "e4"}]
                              :comment "pre } amble"})]
        (is (str/includes? (movetext text) "{pre ) amble}"))))
    (testing "an opening brace in a comment is harmless"
      (is (= "1. e4 {a { b} *"
             (movetext (render-start [{:san "e4" :comment "a { b"}])))))
    (testing "the text is trimmed"
      (is (= "1. e4 {note} *"
             (movetext (render-start [{:san "e4" :comment "  note  "}])))))))

(deftest a-foreign-start-position-writes-setup-and-fen
  (let [start "8/8/8/8/8/8/8/K1k5 w - - 0 1"
        text  (pgn/render {:position (pos start) :tree [{:san "Ka2"}]})
        heads (header-lines-of text)]
    (is (= (str "[FEN \"" start "\"]") (nth heads 8)))
    (is (= "[SetUp \"1\"]" (nth heads 7))
        "SetUp comes before the FEN it applies to")
    (testing "and the movetext starts from that position's own numbering"
      (is (= "1. Ka2 *" (movetext text)))))
  (testing "the initial position writes no SetUp and no FEN"
    (let [heads (header-lines-of (render-start [{:san "e4"}]))]
      (is (= 7 (count heads)))
      (is (not (some #(str/starts-with? % "[FEN") heads)))
      (is (not (some #(str/starts-with? % "[SetUp") heads))))))

(deftest headers-given-replace-the-defaults
  (let [plain (header-lines-of (render-start [{:san "e4"}]))]
    (is (= 7 (count plain))))
  (let [given {"Event" "World Championship" "White" "Kasparov" "Black" "Karpov"
               "Result" "1-0"}
        text  (pgn/render {:position (pos fen/startpos) :tree [{:san "e4"}]
                           :headers given})
        heads (header-lines-of text)]
    (is (= ["[Event \"World Championship\"]" "[Site \"?\"]" "[Date \"????.??.??\"]"
            "[Round \"?\"]" "[White \"Kasparov\"]" "[Black \"Karpov\"]" "[Result \"1-0\"]"]
           heads))
    (testing "the result tag is the closing movetext token"
      (is (= "1. e4 1-0" (movetext text))))))

(deftest headers-beyond-the-roster-are-kept-after-it
  (let [more  (pgn/render {:position (pos fen/startpos) :tree [{:san "e4"}]
                           :headers {"Annotator" "me" "White" "A"}})
        heads (header-lines-of more)]
    (is (= "[Annotator \"me\"]" (last heads)))
    (is (= "[White \"A\"]" (nth heads 4)))))

(deftest header-values-are-escaped
  (let [heads (header-lines-of
               (pgn/render {:position (pos fen/startpos) :tree [{:san "e4"}]
                            :headers {"White" "The \"Great\" One"}}))]
    (is (= "[White \"The 'Great' One\"]" (nth heads 4)))))

;; ---------------------------------------------------------------------------
;; Reading PGN back: headers, comments, NAGs, variations, the result

(defn- game-of
  "A document whose mainline is the legal SAN moves given, from the start."
  [sans]
  (pgn/render {:position (pos fen/startpos) :tree (mapv (fn [s] {:san s}) sans)}))

(deftest parse-reads-a-mainline
  (let [parsed (pgn/parse (game-of ["e4" "e5" "Nf3" "Nc6" "Bb5"]))]
    (is (= ["e4" "e5" "Nf3" "Nc6" "Bb5"] (mapv :san (:tree (:ok parsed)))))
    (is (= "*" (:result (:ok parsed))))
    (is (nil? (:fen (:ok parsed))))
    (is (= "?" (get-in parsed [:ok :headers "Event"])))))

(deftest parse-reads-tag-pairs
  (let [parsed (pgn/parse (str (str/join "\n" ["[Event \"Club Night\"]"
                                               "[White \"Spassky\"]"
                                               "[Annotator \"a \\\"quoted\\\" name\"]"])
                              "\n\n1. e4 *"))
        headers (:headers (:ok parsed))]
    (is (= "Club Night" (get headers "Event")))
    (is (= "Spassky" (get headers "White")))
    (is (= "a \"quoted\" name" (get headers "Annotator"))
        "a backslash escapes a quote")))

(deftest parse-reads-comments
  (is (= "king pawn"
         (:comment (first (:tree (:ok (pgn/parse "1. e4 {king pawn} *")))))))
  (testing "a comment before the first move belongs to it"
    (is (= "pre amble" (:comment (first (:tree (:ok (pgn/parse "{pre amble} 1. e4 *"))))))))
  (testing "a comment attaches to the move it follows, and only that one"
    (let [tree (:tree (:ok (pgn/parse "1. e4 e5 2. Nf3 {x y} Nc6 *")))]
      (is (= [nil nil "x y" nil] (mapv :comment tree)))))
  (testing "an opening brace inside the comment is harmless"
    (is (= "a { b" (:comment (first (:tree (:ok (pgn/parse "1. e4 {a { b} *")))))))))

(deftest parse-reads-nags-both-ways
  (testing "written as $n"
    (is (= [1 4] (:nags (first (:tree (:ok (pgn/parse "1. e4 $1 $4 *"))))))))
  (testing "written as suffix marks"
    (is (= [1] (:nags (first (:tree (:ok (pgn/parse "1. e4! e5 *")))))))
    (is (= [3] (:nags (first (:tree (:ok (pgn/parse "1. e4!! e5 *")))))))
    (is (= [4] (:nags (first (:tree (:ok (pgn/parse "1. e4?? e5 *")))))))
    (is (= [5] (:nags (first (:tree (:ok (pgn/parse "1. e4!? e5 *")))))))
    (is (= [6] (:nags (first (:tree (:ok (pgn/parse "1. e4?! e5 *")))))))
    (is (= [[5] [6]] (mapv :nags (:tree (:ok (pgn/parse "1. e4!? e5?! *"))))))
    (is (= ["e4" "e5"] (mapv :san (:tree (:ok (pgn/parse "1. e4! e5?! *")))))
        "a mark is not part of the move")))

(deftest parse-reads-nested-variations
  (let [tree (:tree (:ok (pgn/parse "1. e4 ( 1. d4 d5 ( 1... Nf6 ) ) 1... e5 2. Nf3 *")))
        main (first tree)
        inner (first (:variations main))]
    (is (= "e4" (:san main)))
    (is (= ["d4" "d5"] (mapv :san inner)))
    (is (= ["Nf6"] (mapv :san (first (:variations (second inner))))))
    (is (= ["e5" "Nf3"] (mapv :san (rest tree))) "the mainline carries on")))

(deftest parse-reads-move-numbers-and-the-result
  (testing "move numbers of either form are skipped"
    (is (= ["e4" "e5" "Nf3"]
           (mapv :san (:tree (:ok (pgn/parse "1. e4 1... e5 2. Nf3 *")))))))
  (doseq [result ["1-0" "0-1" "1/2-1/2" "*"]]
    (is (= result (:result (:ok (pgn/parse (str "1. e4 " result)))))))
  (testing "the Result tag stands in when the movetext has no token"
    (is (= "0-1" (:result (:ok (pgn/parse "[Result \"0-1\"]\n\n1. e4"))))))
  (testing "a movetext result beats a disagreeing tag"
    (is (= "1-0" (:result (:ok (pgn/parse "[Result \"0-1\"]\n\n1. e4 1-0")))))))

(deftest parse-reads-a-foreign-start-position
  (let [start  "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1"
        parsed (pgn/parse (str "[SetUp \"1\"]\n[FEN \"" start "\"]\n\n1. O-O *"))]
    (is (= start (:fen (:ok parsed))))
    (is (= ["O-O"] (mapv :san (:tree (:ok parsed)))))
    (testing "a FEN that will not parse is refused"
      (is (= :chess/invalid-fen (:error (pgn/parse "[FEN \"nonsense\"]\n\n1. e4 *")))))))

(deftest parse-refuses-malformed-text
  (testing "an unclosed comment"
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4 {no end")))))
  (testing "an unclosed variation"
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4 ( 1. d4 d5")))))
  (testing "a stray closing parenthesis"
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4 ) *"))))
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4 e5 ( 1... c5 ) ) *")))))
  (testing "a tag pair inside the movetext"
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4\n[White \"x\"]\n 1... e5 *")))))
  (testing "a marker with nothing to attach to"
    (is (= :chess/invalid-pgn (:error (pgn/parse "$1 1. e4 *"))))
    (is (= :chess/invalid-pgn (:error (pgn/parse "( 1. d4 ) *")))))
  (testing "a dollar sign with no number"
    (is (= :chess/invalid-pgn (:error (pgn/parse "1. e4 $ e5")))))
  (testing "and names the index the trouble starts at"
    (let [refusal (pgn/parse "1. e4 ) *")]
      (is (integer? (:token refusal)))
      (is (string? (:problem refusal))))))

(deftest parse-refuses-an-illegal-move-naming-its-ply
  (let [refusal (pgn/parse (game-of ["e4" "e5" "Ke3"]))]
    (is (= :chess/illegal-move-in-pgn (:error refusal)))
    (is (= 2 (:ply refusal)))
    (is (= "Ke3" (:san refusal)))
    (is (some #{"Nf3"} (:legal refusal))))
  (testing "inside a variation the path is named and the ply is the variation's own"
    (let [refusal (pgn/parse "1. e4 e5 ( 1... c5 2. Ke3 ) *")]
      (is (= [1] (:path refusal)))
      (is (= 1 (:ply refusal)))))
  (testing "a variation is judged from the position before the move it replaces"
    (is (:ok (pgn/parse "1. e4 ( 1. d4 d5 ) e5 *")))
    (is (= :chess/illegal-move-in-pgn (:error (pgn/parse "1. e4 ( 1. e5 ) *"))))))

;; ---------------------------------------------------------------------------
;; Property: parsing the text render writes gives the tree back

(def ^:private comment-chars
  (vec "abcxyz019.,;:!?+-=/()"))

(def ^:private gen-comment
  (gen/fmap (fn [cs]
              (let [text (str/trim (apply str cs))]
                (if (str/blank? text) "note" text)))
            (gen/vector (gen/elements comment-chars) 1 14)))

(declare gen-line)

(defn- gen-node
  "A generator of one node and of the position it leads to: a random legal
  move, sometimes a comment, NAGs, and while `depth` allows a variation
  (which starts from the position before the move)."
  [position depth]
  (let [legals (san/sans position)]
    (gen/fmap
     (fn [[move comment nags variation]]
       {:node {:san        (:san move)
               :nags       (vec nags)
               :comment    comment
               :variations (if variation [variation] [])}
        :after (:ok (board/make-move position (:uci move)))})
     (gen/tuple (gen/elements legals)
                (gen/one-of [(gen/return nil) gen-comment])
                (gen/vector (gen/choose 1 6) 0 2)
                (if (pos? depth)
                  (gen/one-of [(gen/return nil)
                               (gen/bind (gen/choose 1 3)
                                         (fn [n] (gen-line position (dec depth) n)))])
                  (gen/return nil))))))

(defn- gen-line
  "A generator of a line of exactly `length` moves of random legal play."
  [position depth length]
  (if (or (zero? length) (empty? (board/moves position)))
    (gen/return [])
    (gen/bind (gen-node position depth)
              (fn [{:keys [node after]}]
                (gen/fmap #(into [node] %) (gen-line after depth (dec length)))))))

(def ^:private gen-tree
  (gen/bind (gen/choose 1 12) (fn [n] (gen-line (pos fen/startpos) 2 n))))

(defspec parse-of-render-is-the-tree 30
  (prop/for-all [tree gen-tree]
    (let [text   (pgn/render {:position (pos fen/startpos) :tree tree})
          parsed (pgn/parse text)]
      (and (contains? parsed :ok)
           (= tree (:tree (:ok parsed)))
           (= "*" (:result (:ok parsed)))))))
