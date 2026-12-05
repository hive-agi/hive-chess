(ns hive-chess.uci-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-chess.uci :as uci]))

(defn- transcript [name]
  (->> (io/resource (str "uci/" name)) slurp str/split-lines (mapv uci/parse-line)))

(deftest render-commands
  (is (= "uci" (uci/render [:uci])))
  (is (= "isready" (uci/render [:isready])))
  (is (= "setoption name MultiPV value 3" (uci/render [:setoption "MultiPV" 3])))
  (is (= "setoption name Clear Hash" (uci/render [:setoption "Clear Hash"])))
  (is (= "position startpos" (uci/render [:position {}])))
  (is (= "position startpos moves e2e4 e7e5"
         (uci/render [:position {:fen :startpos :moves ["e2e4" "e7e5"]}])))
  (is (= "position fen 8/8/8/8/8/8/8/K1k5 w - - 0 1 moves a1a2"
         (uci/render [:position {:fen "8/8/8/8/8/8/8/K1k5 w - - 0 1" :moves ["a1a2"]}])))
  (is (= "go nodes 200" (uci/render [:go {:nodes 200}])))
  (is (= "go movetime 1500" (uci/render [:go {:movetime-ms 1500}])))
  (is (= "go infinite" (uci/render [:go {:infinite true}])))
  (is (nil? (uci/render [:no-such-command]))))

(deftest parse-handshake-lines
  (is (= {:uci/kind :id :field :name :value "Lc0 v0.33.0-rc0"}
         (uci/parse-line "id name Lc0 v0.33.0-rc0")))
  (is (= {:uci/kind :id :field :author :value "The LCZero Authors."}
         (uci/parse-line "id author The LCZero Authors.")))
  (is (= {:uci/kind :uciok} (uci/parse-line "uciok")))
  (is (= {:uci/kind :readyok} (uci/parse-line "readyok\r")))
  (is (= {:uci/kind :option :name "Hash" :type :spin :default "16" :min 1 :max 33554432}
         (uci/parse-line "option name Hash type spin default 16 min 1 max 33554432")))
  (is (= {:uci/kind :option :name "Clear Hash" :type :button}
         (uci/parse-line "option name Clear Hash type button")))
  (is (= {:uci/kind :option :name "Backend" :type :combo :default "cuda-auto"
          :vars ["cuda-auto" "eigen"]}
         (uci/parse-line "option name Backend type combo default cuda-auto var cuda-auto var eigen")))
  (is (= {:uci/kind :option :name "WeightsFile" :type :string :default ""}
         (uci/parse-line "option name WeightsFile type string default"))))

(deftest parse-info-lines
  (testing "an Lc0 line with wdl"
    (is (= {:uci/kind :info :depth 5 :seldepth 14 :time-ms 45 :nodes 203
            :score {:kind :cp :value 10} :wdl {:win 225 :draw 595 :loss 180}
            :nps 4951 :tbhits 0 :multipv 1 :pv ["g1f3" "b8c6"]}
           (uci/parse-line "info depth 5 seldepth 14 time 45 nodes 203 score cp 10 wdl 225 595 180 nps 4951 tbhits 0 multipv 1 pv g1f3 b8c6"))))
  (testing "a Stockfish bound and a mate score"
    (is (= {:kind :cp :value 31 :bound :lower}
           (:score (uci/parse-line "info depth 12 score cp 31 lowerbound nodes 9 pv e2e4"))))
    (is (= {:kind :mate :value -3}
           (:score (uci/parse-line "info depth 9 score mate -3 pv h7h8")))))
  (testing "info string passes through whole"
    (is (= {:uci/kind :info :string "NNUE evaluation using nn-1.nnue (133MiB)"}
           (uci/parse-line "info string NNUE evaluation using nn-1.nnue (133MiB)"))))
  (testing "unknown tokens are kept, never dropped and never fatal"
    (is (= {:uci/kind :info :depth 3 :uci/extra ["movesleft" "42" "depth"]}
           (uci/parse-line "info depth 3 movesleft 42 depth")))
    (is (= {:uci/kind :info :uci/extra ["score" "banana"] :nodes 1}
           (uci/parse-line "info score banana nodes 1")))
    (is (= {:uci/kind :info :currmove "e2e4" :currmovenumber 1}
           (uci/parse-line "info currmove e2e4 currmovenumber 1")))))

(deftest parse-bestmove-and-noise
  (is (= {:uci/kind :bestmove :move "g1f3" :ponder "b8c6"}
         (uci/parse-line "bestmove g1f3 ponder b8c6")))
  (is (= {:uci/kind :bestmove :move "e7e8q"} (uci/parse-line "bestmove e7e8q")))
  (is (= {:uci/kind :bestmove :move "(none)"} (uci/parse-line "bestmove (none)")))
  (is (= {:uci/kind :unknown :line ""} (uci/parse-line "")))
  (is (= {:uci/kind :unknown :line ""} (uci/parse-line nil)))
  (is (= {:uci/kind :unknown :line "bestmove"} (uci/parse-line "bestmove")))
  (is (= {:uci/kind :unknown :line "Stockfish 18 by the Stockfish developers"}
         (uci/parse-line "Stockfish 18 by the Stockfish developers"))))

(deftest lines-fold
  (testing "the last pv per multipv wins, ordered by multipv"
    (is (= [{:multipv 1 :depth 2 :nodes 20 :score {:kind :cp :value 5} :pv ["e2e4"]}
            {:multipv 2 :depth 1 :nodes 10 :score {:kind :cp :value 1} :pv ["d2d4"]}]
           (uci/lines (map uci/parse-line
                           ["info depth 1 multipv 2 nodes 10 score cp 1 pv d2d4"
                            "info depth 1 multipv 1 nodes 10 score cp 3 pv g1f3"
                            "info depth 2 multipv 1 nodes 20 score cp 5 pv e2e4"
                            "info depth 3 nodes 30"
                            "bestmove e2e4"])))))
  (testing "a bound does not replace an exact score"
    (is (= [{:multipv 1 :depth 7 :nodes 0 :score {:kind :cp :value 20} :pv ["e2e4"]}]
           (uci/lines (map uci/parse-line
                           ["info depth 7 score cp 20 pv e2e4"
                            "info depth 8 score cp 45 lowerbound pv d2d4"])))))
  (testing "a bound is better than nothing"
    (is (= [{:kind :cp :value 45}]
           (map :score (uci/lines [(uci/parse-line "info depth 8 score cp 45 lowerbound pv d2d4")]))))))

(deftest recorded-lc0-search
  (let [parsed (transcript "lc0-e4e5.txt")
        lines  (uci/lines parsed)]
    (testing "every line of a real session is recognized"
      (is (empty? (filter #(= :unknown (:uci/kind %)) parsed))))
    (is (some #(= {:uci/kind :uciok} %) parsed))
    (is (some #(= {:uci/kind :readyok} %) parsed))
    (is (= "WeightsFile" (:name (first (filter #(= "WeightsFile" (:name %)) parsed)))))
    (is (= [1 2 3] (mapv :multipv lines)))
    (is (every? #(= 1000 (apply + (vals (:wdl %)))) lines))
    (is (every? #(= :cp (get-in % [:score :kind])) lines))
    (is (= {:uci/kind :bestmove :move "g1f3" :ponder "b8c6"} (uci/bestmove parsed)))
    (is (= (:move (uci/bestmove parsed)) (first (:pv (first lines)))))))

(def ^:private gen-move
  (gen/fmap (fn [[a b c d]] (str a b c d))
            (gen/tuple (gen/elements "abcdefgh") (gen/elements "12345678")
                       (gen/elements "abcdefgh") (gen/elements "12345678"))))

(defspec info-round-trip 200
  (prop/for-all [depth gen/nat
                 multipv (gen/choose 1 5)
                 nodes gen/nat
                 cp (gen/choose -3000 3000)
                 pv (gen/not-empty (gen/vector gen-move))]
    (let [line (str "info depth " depth " multipv " multipv " nodes " nodes
                    " score cp " cp " pv " (str/join " " pv))]
      (= [{:multipv multipv :depth depth :nodes nodes
           :score {:kind :cp :value cp} :pv pv}]
         (uci/lines [(uci/parse-line line)])))))

(defspec position-render-keeps-every-move 200
  (prop/for-all [moves (gen/vector gen-move)]
    (= (into ["position" "startpos"] (when (seq moves) (cons "moves" moves)))
       (uci/tokens (uci/render [:position {:moves moves}])))))
