(ns hive-chess.pgn-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]))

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
