(ns hive-chess.game-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.game :as game]
            [hive-chess.pgn :as pgn]))

(def spanish ["e4" "e5" "Nf3" "Nc6" "Bb5" "a6"])

(defn- opened
  ([] (opened spanish))
  ([moves] (:ok (game/open {:id "t" :moves moves}))))

(defn- line [g] (:line (game/describe g)))

;; ---------------------------------------------------------------------------
;; Opening

(deftest open-reads-a-mainline
  (let [g (opened)]
    (is (= [5] (:cursor g)))
    (is (= "1. e4 e5 2. Nf3 Nc6 3. Bb5 a6" (line g)))
    (is (= 6 (count (:tree g))))
    (testing "moves in UCI are written in SAN"
      (is (= ["e4" "e5"] (mapv :san (:tree (opened ["e2e4" "e7e5"]))))))
    (testing "an empty game stands at the start"
      (is (= [] (:cursor (opened [])))))))

(deftest open-refuses-what-does-not-play
  (is (= :chess/invalid-fen (:error (game/open {:fen "nope" :moves []}))))
  (let [refusal (game/open {:moves ["e4" "Ke3"]})]
    (is (= :chess/illegal-san (:error refusal)))
    (is (= [1] (:path refusal))))
  (testing "a variation is checked from the position of the move it replaces"
    (let [refusal (game/open {:tree [{:san "e4" :variations [[{:san "d4"} {:san "Ke3"}]]}]})]
      (is (= :chess/illegal-san (:error refusal)))
      (is (= [0 0 1] (:path refusal))))))

(deftest open-reads-a-tree-with-variations
  (let [parsed (:ok (pgn/parse "1. e4 e5 (1... c5 2. Nf3 {the Sicilian}) 2. Nf3 $1 *"))
        g      (:ok (game/open {:tree (:tree parsed)}))]
    (is (= "1. e4 e5 2. Nf3" (line g)))
    (is (= "the Sicilian" (:comment (game/node-at (:tree g) [1 0 1]))))
    (is (= [1] (:nags (game/node-at (:tree g) [2]))))))

;; ---------------------------------------------------------------------------
;; Paths and moving

(deftest goto-names-a-move-by-ply-or-path
  (let [g (opened)]
    (is (= [] (:cursor (:ok (game/goto g {:ply 0})))))
    (is (= [2] (:cursor (:ok (game/goto g {:ply 3})))))
    (is (= "1. e4 e5 2. Nf3" (line (:ok (game/goto g {:path [2]})))))
    (is (= :chess/no-such-move (:error (game/goto g {:ply 99}))))
    (is (= :chess/no-such-move (:error (game/goto g {:path [2 0 0]}))))
    (is (= :chess/no-place (:error (game/goto g {}))))))

(deftest back-and-forward-walk-a-line
  (let [g (opened)]
    (is (= [4] (:cursor (:ok (game/back g)))))
    (is (= :chess/end-of-line (:error (game/forward g))))
    (is (= [0] (:cursor (:ok (game/forward (:ok (game/goto g {:ply 0})))))))
    (testing "back from the start stays at the start"
      (is (= [] (:cursor (:ok (game/back (:ok (game/goto g {:ply 0}))))))))))

;; ---------------------------------------------------------------------------
;; Growing the tree

(deftest play-follows-extends-and-branches
  (let [g (opened)]
    (testing "a move at the end of the line extends it"
      (let [more (:ok (game/play g ["Ba4" "Nf6"]))]
        (is (= [7] (:cursor more)))
        (is (= 8 (count (:tree more))))))
    (testing "a move the line already holds is followed, and nothing is added"
      (let [same (:ok (game/play (:ok (game/goto g {:ply 2})) ["Nf3"]))]
        (is (= [2] (:cursor same)))
        (is (= (:tree g) (:tree same)))))
    (testing "a different move where the line goes on opens a branch"
      (let [italian (:ok (game/play (:ok (game/goto g {:ply 4})) ["Bc4" "Bc5"]))]
        (is (= [4 0 1] (:cursor italian)))
        (is (= "1. e4 e5 2. Nf3 Nc6 3. Bc4 Bc5" (line italian)))
        (is (= 6 (count (:tree italian))))
        (testing "playing the same branch again follows it"
          (let [again (:ok (game/play (:ok (game/goto italian {:ply 4})) ["Bc4"]))]
            (is (= [4 0 0] (:cursor again)))
            (is (= (:tree italian) (:tree again)))))
        (testing "a second alternative is a second branch of the same move"
          (let [scotch (:ok (game/play (:ok (game/goto italian {:ply 4})) ["d4"]))]
            (is (= [4 1 0] (:cursor scotch)))))
        (testing "a branch inside a branch"
          (let [deeper (:ok (game/play (:ok (game/goto italian {:path [4 0 0]})) ["Nf6"]))]
            (is (= [4 0 1 0 0] (:cursor deeper)))
            (is (= "1. e4 e5 2. Nf3 Nc6 3. Bc4 Nf6" (line deeper)))))))))

(deftest play-refuses-an-illegal-move-and-plays-nothing
  (let [g       (opened)
        refusal (game/play g ["Ba4" "Kd7" "O-O"])]
    (is (= :chess/illegal-san (:error refusal)))
    (is (some #{"Nf6"} (:legal refusal)))
    (testing "the study is as it was"
      (is (= 6 (count (:tree g)))))))

(deftest back-leaves-a-branch-by-the-move-it-replaced
  (let [g (:ok (game/play (:ok (game/goto (opened) {:ply 4})) ["Bc4" "Bc5"]))]
    (is (= [4 0 0] (:cursor (:ok (game/back g)))))
    (is (= [3] (:cursor (:ok (game/back (:ok (game/back g)))))))))

(deftest branch-adds-a-line-without-moving
  (let [g     (opened)
        added (game/branch g {:at 5 :moves ["Bc4" "Bc5"] :comment "the Italian"})]
    (is (= [4 0 1] (:path added)))
    (is (= [5] (:cursor (:ok added))))
    (is (= "the Italian" (:comment (game/node-at (:tree (:ok added)) [4 0 1]))))
    (testing "without :at the line starts where the study stands"
      (let [here (game/branch (:ok (game/goto g {:ply 2})) {:moves ["Nc3"]})]
        (is (= [2 0 0] (:path here)))
        (is (= [1] (:cursor (:ok here))))))
    (testing "refusals"
      (is (= :chess/empty-variation (:error (game/branch g {:at 5 :moves []}))))
      (is (= :chess/illegal-san (:error (game/branch g {:at 5 :moves ["Ke3"]}))))
      (is (= :chess/no-such-move (:error (game/branch g {:at 40 :moves ["e4"]})))))))

(deftest prune-removes-the-branch-the-study-stands-in
  (let [g      (:ok (game/play (:ok (game/goto (opened) {:ply 4})) ["Bc4" "Bc5"]))
        pruned (:ok (game/prune g))]
    (is (= [4] (:cursor pruned)))
    (is (= (:tree (opened)) (:tree pruned)))
    (is (= :chess/not-a-branch (:error (game/prune (opened)))))))

;; ---------------------------------------------------------------------------
;; Notes

(deftest note-writes-on-the-move-the-study-stands-on
  (let [g (:ok (game/note (opened) {:comment "asks the bishop" :mark "!?"
                                    :arrows [{:from "A6" :to "b5" :color "RED"}
                                             {:from "b5" :to "a4"}]}))
        d (game/describe g)]
    (is (= "asks the bishop" (:comment d)))
    (is (= "!?" (:mark d)))
    (is (= [{:from "a6" :to "b5" :color "red"} {:from "b5" :to "a4" :color "green"}]
           (:arrows d)))
    (testing "only what is given is written"
      (let [kept (game/describe (:ok (game/note g {:mark "!"})))]
        (is (= "asks the bishop" (:comment kept)))
        (is (= "!" (:mark kept)))))
    (testing "an empty value clears"
      (let [cleared (game/describe (:ok (game/note g {:comment "" :mark "" :arrows []})))]
        (is (nil? (:comment cleared)))
        (is (nil? (:mark cleared)))
        (is (nil? (:arrows cleared)))))))

(deftest note-refusals
  (let [g (opened)]
    (is (= :chess/unknown-mark (:error (game/note g {:mark "x"}))))
    (is (= :chess/invalid-arrow (:error (game/note g {:arrows [{:from "z9" :to "a1"}]}))))
    (is (= :chess/invalid-arrow (:error (game/note g {:arrows [{:from "a1" :to "a1"}]}))))
    (is (= :chess/invalid-arrow
           (:error (game/note g {:arrows [{:from "a1" :to "a2" :color "pink"}]})))))
  (testing "at the start a comment is the game's, and there is no move to mark"
    (let [start (:ok (game/goto (opened) {:ply 0}))]
      (is (= "A Spanish game." (:comment (game/describe (:ok (game/note start {:comment "A Spanish game."}))))))
      (is (= :chess/no-move-here (:error (game/note start {:mark "!"})))))))

(deftest threat-arrows-colour-the-sides
  (let [position (game/position (opened ["e4" "e5" "Bc4" "Nc6" "Qh5" "Nf6"]))
        arrows   (game/threat-arrows position)]
    (testing "green: what White, to move, can play"
      (is (some #{{:from "h5" :to "f7" :color "green"}} arrows))
      (is (some #{{:from "c4" :to "f7" :color "green"}} arrows)))
    (testing "red: what Black threatens"
      (is (some #{{:from "f6" :to "h5" :color "red"}} arrows)))
    (testing "yellow: a pin"
      (is (some #{{:from "b5" :to "c6" :color "yellow"}}
                (game/threat-arrows
                 (game/position (opened ["e4" "e5" "Nf3" "Nc6" "Bb5" "d6"]))))))
    (testing "a quiet position has none"
      (is (empty? (game/threat-arrows (game/position (opened []))))))))

;; ---------------------------------------------------------------------------
;; PGN and the document for a board

(defn- studied []
  (let [g0    (:ok (game/note (:ok (game/goto (opened) {:ply 5}))
                              {:comment "The Ruy Lopez." :mark "!"
                               :arrows [{:from "b5" :to "c6" :color "red"}]}))
        added (game/branch g0 {:at 5 :moves ["Bc4" "Bc5"] :comment "The Italian."})]
    (:ok (game/goto (:ok added) {:path (:path added)}))))

(deftest pgn-writes-branches-marks-comments-and-arrows
  (let [text (last (str/split-lines (game/pgn (studied))))]
    (is (= (str "1. e4 e5 2. Nf3 Nc6 3. Bb5 $1 {The Ruy Lopez. [%cal Rb5c6]} "
                "( 3. Bc4 Bc5 {The Italian.} ) 3... a6 *")
           text))))

(deftest pgn-reads-back-into-the-same-tree
  (let [g      (studied)
        parsed (:ok (pgn/parse (game/pgn g)))
        again  (:ok (game/open {:tree (:tree parsed)}))]
    (is (= (:tree g) (:tree again)))
    (testing "the arrows another board wrote in a comment are read as arrows"
      (is (= [{:from "b5" :to "c6" :color "red"}]
             (:arrows (game/node-at (:tree again) [4]))))
      (is (= "The Ruy Lopez." (:comment (game/node-at (:tree again) [4])))))))

(deftest document-carries-what-a-board-needs
  (let [g   (studied)
        doc (game/document g)]
    (testing "the cursor is in a branch: the board stands where it leaves the mainline"
      (is (= 4 (:at doc)))
      (is (= (game/place-key (game/position g)) (:cursor doc))))
    (testing "the mainline comments by ply, for a board that knows no branches"
      (is (= {5 "! The Ruy Lopez."} (:comments doc))))
    (testing "the notes of every move by its place, branches included"
      (is (= 2 (count (:notes doc))))
      (is (= {:text "The Italian."} (get (:notes doc) (:cursor doc))))
      (is (= {:text "! The Ruy Lopez." :arrows [{:from "b5" :to "c6" :color "red"}]}
             (get (:notes doc)
                  "r1bqkbnr/pppp1ppp/2n5/1B2p3/4P3/5N2/PPPP1PPP/RNBQK2R b 3"))))
    (testing "on the mainline the ply is the cursor's"
      (is (= 5 (:at (game/document (:ok (game/goto g {:ply 5})))))))
    (testing "a game without notes has no comments key"
      (is (not (contains? (game/document (opened)) :comments))))))

(deftest place-key-names-a-position
  (is (= "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w 1"
         (game/place-key (game/position (opened [])))))
  (is (= "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b 1"
         (game/place-key (game/position (opened ["e4"]))))))

(deftest describe-says-where-the-tree-goes-on
  (let [g (:ok (game/goto (studied) {:ply 4}))
        d (game/describe g)]
    (is (= [{:san "Bb5" :path [4]} {:san "Bc4" :path [4 0 0]}] (:next d)))
    (is (true? (:mainline? d)))
    (is (= "white" (:turn d)))
    (is (= 4 (:ply d)))
    (is (= 6 (:plies d))))
  (testing "a finished game says how it ended"
    (is (= "checkmate"
           (:result (game/describe (opened ["f3" "e5" "g4" "Qh4#"])))))))
