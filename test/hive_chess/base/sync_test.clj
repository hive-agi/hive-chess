(ns hive-chess.base.sync-test
  "The base in memory against the directory: after an import, finished or not,
  it holds what the directory holds, each game once, and a record cache is
  used only for the PGN it was read from."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.base :as base]
            [hive-chess.base.store :as store]
            [hive-chess.ports :as ports])
  (:import (java.util.concurrent CountDownLatch)))

(def ^:private fixture
  (slurp (io/resource "base-fixture.pgn")))

(defn- game-text
  "One short game between two named players."
  [white black moves result]
  (str "[Event \"Sync\"]\n[White \"" white "\"]\n[Black \"" black "\"]\n"
       "[Date \"2025.01.01\"]\n[Result \"" result "\"]\n\n" moves " " result "\n"))

(def ^:private other-game
  (game-text "Edsger Dijkstra" "Tony Hoare" "1. e4 c5 2. Nf3 d6" "1-0"))

(defn- tmp-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "hive-chess-sync-" (System/nanoTime)))]
    (.mkdirs dir)
    (str dir)))

(defn- counting-reader
  "A game reader that counts its calls in `calls`, else hive-chess.base's."
  [calls]
  (fn [& args]
    (swap! calls inc)
    (apply base/game-record args)))

(defn- import! [base text] (ports/import-games! base {:pgn text}))

(defn- held [base] (:ok (ports/records base)))

(defn- id-of
  "The id the base files the game of a PGN text under."
  [text]
  (store/game-id (:ok (base/game-record nil "test" text))))

(defn- pgn-file [dir id] (io/file dir "games" (str id ".pgn")))

(defn- ids-on-disk [dir]
  (into #{} (map #(str/replace (.getName %) ".pgn" "")) (.listFiles (io/file dir "games"))))

(defn- whole?
  "True when the base holds each game of the directory once, and its index is
  the index of its records."
  [base dir]
  (let [{:keys [records index]} (held base)]
    (and (= (count records) (count (ids-on-disk dir)))
         (= (into #{} (map :id) records) (ids-on-disk dir))
         (= (base/index records) index))))

;; ---------------------------------------------------------------------------
;; After an import

(deftest a-game-another-store-imported-is-held-after-the-next-import
  (let [dir   (tmp-dir)
        calls (atom 0)
        here  (store/store dir {:read-game (counting-reader calls)})
        there (store/store dir)]
    (import! here fixture)
    (import! there other-game)
    (reset! calls 0)
    (testing "importing the very game: it is a duplicate, and it is held"
      (is (= {:imported 0 :duplicates 1 :failed 0 :total 4} (:ok (import! here other-game))))
      (is (whole? here dir))
      (is (= 1 (:total (:ok (ports/find-games! here {:white "dijkstra"})))))
      (is (= 1 @calls) "only the dump was read, the game itself came from its cache"))
    (testing "importing something else shows it too"
      (import! there (game-text "Grace Hopper" "Ada Lovelace" "1. d4 f5" "0-1"))
      (is (= 6 (:total (:ok (import! here (game-text "Alan Turing" "Kurt Godel" "1. c4 e5" "*"))))))
      (is (whole? here dir)))))

(deftest an-import-that-stops-midway-leaves-its-games-held
  (let [dir     (tmp-dir)
        base    (store/store dir)
        [one two three] (base/split-games fixture)
        blocked (pgn-file dir (id-of two))]
    ;; a directory where the second game's file belongs: it cannot be written
    (.mkdirs blocked)
    (is (= :chess/base-unwritable (:error (import! base fixture))))
    (is (= [(id-of one)] (mapv :id (:records (held base)))) "the game written before the stop")
    (is (= 1 (:total (:ok (ports/explore-position! base {})))))
    (testing "and a retry imports the rest"
      (.delete blocked)
      (is (= {:imported 2 :duplicates 1 :failed 0 :total 3} (:ok (import! base fixture))))
      (is (= (mapv id-of [one two three]) (mapv :id (:records (held base)))))
      (is (whole? base dir)))))

(deftest simultaneous-imports-hold-each-game-once
  (dotimes [_ 5]
    (let [dir     (tmp-dir)
          base    (store/store dir)
          dump    (str/join "\n" (for [i (range 40)] (game-text (str "White " i) "Black" "1. e4 e5" "1-0")))
          start   (CountDownLatch. 1)
          imports (doall (repeatedly 6 #(future (.await start) (:ok (import! base dump)))))]
      (.countDown start)
      (let [answers (mapv deref imports)]
        (is (= 40 (reduce + (map :imported answers))) "each game is imported by one of them")
        (is (= 200 (reduce + (map :duplicates answers))))
        (is (= 40 (count (:records (held base)))))
        (is (whole? base dir))))))

(deftest an-import-that-adds-nothing-changes-nothing
  (let [calls  (atom 0)
        base   (store/store (tmp-dir) {:read-game (counting-reader calls)})
        _      (import! base (str fixture "\n" other-game))
        before (held base)
        _      (reset! calls 0)
        answer (:ok (import! base other-game))
        after  (held base)]
    (is (= {:imported 0 :duplicates 1 :failed 0 :total 4} answer))
    (is (= 1 @calls) "only the dump was read")
    (is (identical? (:records before) (:records after)))
    (is (identical? (:index before) (:index after)))))

(deftest a-game-whose-file-is-gone-is-dropped-by-the-next-import
  (let [dir  (tmp-dir)
        base (store/store dir)]
    (import! base fixture)
    (.delete (pgn-file dir (id-of (first (base/split-games fixture)))))
    (is (= 3 (:total (:ok (import! base other-game)))))
    (is (whole? base dir))))

;; ---------------------------------------------------------------------------
;; A game file edited in place

(def ^:private played (game-text "Ada" "Grace" "1. e4 e5 2. Nf3 Nc6" "1-0"))
(def ^:private edited (game-text "Ada" "Barbara" "1. d4 d5 2. c4 e6 3. Nc3" "0-1"))
(def ^:private same-size (game-text "Ada" "Grace" "1. e4 e5 2. Nc3 Nc6" "1-0"))

(defn- edited-base
  "A directory whose one game was imported as `played`, opened, and then
  rewritten in place as `text`: its path and the game's id."
  [text]
  (let [dir (tmp-dir)
        id  (id-of played)]
    (import! (store/store dir) played)
    (spit (pgn-file dir id) text)
    (.setLastModified (pgn-file dir id) (+ 5000 (System/currentTimeMillis)))
    [dir id]))

(deftest an-edited-game-is-read-again-when-the-base-is-opened
  (let [[dir id] (edited-base edited)
        calls    (atom 0)
        base     (store/store dir {:read-game (counting-reader calls)})
        record   (first (:records (held base)))]
    (is (= id (:id record)) "the game keeps the id it is filed under")
    (is (= ["d4" "d5" "c4" "e6" "Nc3"] (:sans record)))
    (is (= "Barbara" (get-in record [:headers "Black"])))
    (is (= "0-1" (:result record)))
    (is (= ["d4"] (mapv :san (:moves (:ok (ports/explore-position! base {}))))))
    (is (= 1 @calls))
    (testing "and its cache is written again, for the next start"
      (is (= (held base) (held (store/store dir {:read-game (counting-reader calls)}))))
      (is (= 1 @calls)))))

(deftest an-edit-of-the-same-size-is-seen-by-its-time
  (is (= (count played) (count same-size)))
  (let [[dir] (edited-base same-size)]
    (is (= ["e4" "e5" "Nc3" "Nc6"] (:sans (first (:records (held (store/store dir)))))))))

(deftest an-edited-game-is-read-again-by-a-base-already-open
  (let [dir  (tmp-dir)
        id   (id-of played)
        base (store/store dir)]
    (import! base (str played "\n" other-game))
    (spit (pgn-file dir id) edited)
    (testing "asked for by id, its moves are those of the PGN it comes with"
      (let [game (:ok (ports/game-by-id base id))]
        (is (= edited (:pgn game)))
        (is (= ["d4" "d5" "c4" "e6" "Nc3"] (:sans game)))))
    (testing "and by the next import"
      (spit (pgn-file dir id) (str played "\n\n"))
      (import! base other-game)
      (is (= ["e4" "e5" "Nf3" "Nc6"] (:sans (first (:records (held base))))))
      (is (whole? base dir)))
    (testing "an edit that is no legal game takes it out until it is one again"
      (spit (pgn-file dir id) (game-text "Ada" "Grace" "1. e4 Ke3" "*"))
      (is (= 1 (:total (:ok (import! base other-game)))))
      (is (= :chess/no-game (:error (ports/game-by-id base id))))
      (spit (pgn-file dir id) played)
      (is (= 2 (:total (:ok (import! base other-game)))))
      (is (whole? base dir)))))

(deftest an-edited-game-loses-the-themes-found-in-it-before
  (let [mate     (game-text "Ada" "Grace" "1. e4 e5 2. Bc4 Nc6 3. Qh5 Nf6 4. Qxf7#" "1-0")
        dir      (tmp-dir)
        id       (id-of played)
        themes   (fn [base] (into #{} (map :theme) (get (:ok (ports/game-themes base)) id)))
        base     (store/store dir)]
    (import! base (str played "\n" other-game))
    (is (not (contains? (themes base) :checkmate)))
    (spit (pgn-file dir id) mate)
    (is (contains? (themes (store/store dir)) :checkmate) "for a base opened after the edit")
    (import! base other-game)
    (is (contains? (themes base) :checkmate) "and for the one open during it")))
