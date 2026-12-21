(ns hive-chess.chat.lines-test
  "The lines of an answer become variations of the study and references the
  board can follow. The answer is one an agent gave on this very game."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.chat.lines :as lines]
            [hive-chess.fen :as fen]
            [hive-chess.game :as game]))

(def answer
  (str "You're reading the position right — Black's last move (`4...Bg4`) runs into `5.f3`.\n"
       "\n"
       "What the engine sees:\n"
       "\n"
       "1. `5...Be6` (best, +0.9) — retreat: `6.Nge2 Bc8 7.Ng3 Nc6 8.Be3 e5 9.dxe5 Qxd1+ 10.Rxd1 Nxe5` then `Bxc4`.\n"
       "2. `5...Bh5 6.h4` (+1.87) — worst practical choice.\n"
       "3. `5...Nxe4` is not an escape: `6.fxg4 Nxc3 7.bxc3` and White is winning.\n"
       "4. The centre (`d4/e4`) is White's.\n"))

(defn- opened []
  (:ok (game/open {:id "t" :moves ["d4" "d5" "c4" "Nf6" "Nc3" "dxc4" "e4" "Bg4" "f3"]})))

(deftest the-quoted-lines-are-read-with-their-move-numbers
  (let [ls (lines/lines-of answer)]
    (is (= [8 10 10 10] (mapv :at ls)))
    (testing "a quote that goes on from the one before it continues its line"
      (is (= ["Bg4" "f3"] (:moves (first ls))))
      (is (= ["Be6" "Nge2" "Bc8" "Ng3" "Nc6" "Be3" "e5" "dxe5" "Qxd1+" "Rxd1" "Nxe5" "Bxc4"]
             (:moves (nth ls 1)))))
    (testing "the comment is the paragraph without its list marker and backticks"
      (is (= "5...Bh5 6.h4 (+1.87) — worst practical choice." (:comment (nth ls 2)))))
    (testing "a quoted word that is no move number and no move is still read, the board judges it"
      (is (not-any? #(= ["d4/e4"] (:moves %)) ls)))))

(deftest the-lines-become-variations-and-the-mainline-stays
  (let [g     (opened)
        {grown :game refs :refs} (lines/grown g answer)]
    (is (= (:cursor g) (:cursor grown)) "the cursor does not move")
    (testing "the moves of the game are kept as they were"
      (is (= (mapv :san (:tree g)) (mapv :san (take 9 (:tree grown))))))
    (testing "past the game's last move the first line continues it, the others branch from it"
      (is (= "Be6" (:san (game/node-at (:tree grown) [9]))))
      (is (= [["Bh5" "h4"] ["Nxe4" "fxg4" "Nxc3" "bxc3"]]
             (mapv #(mapv :san %) (:variations (game/node-at (:tree grown) [9]))))))
    (testing "the paragraph is the comment of the line's first move"
      (is (= "5...Bh5 6.h4 (+1.87) — worst practical choice."
             (:comment (first (first (:variations (game/node-at (:tree grown) [9]))))))))
    (testing "the references name the position each quoted text leads to"
      (is (= "rn1qkb1r/ppp1pppp/5n2/8/2pPP1b1/2N5/PP3PPP/R1BQKBNR w 5" (refs "4...Bg4")))
      (is (= "rn1qkb1r/ppp1pppp/5n2/8/2pPP1b1/2N2P2/PP4PP/R1BQKBNR b 5" (refs "5.f3")))
      (is (string? (refs "5...Be6")))
      (is (string? (refs "Bxc4")))
      (is (string? (refs "6.fxg4 Nxc3 7.bxc3")))
      (is (nil? (refs "d4/e4"))))
    (testing "a second reading adds nothing"
      (is (= (:tree grown) (:tree (:game (lines/grown grown answer))))))))
