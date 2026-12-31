(ns hive-chess.base.store-test
  "The game base on disk, over a temp directory: import is idempotent, a broken
  game is skipped and counted, and the searches read what was imported."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.base :as base]
            [hive-chess.base.store :as store]
            [hive-chess.ports :as ports]))

(def ^:private fixture
  (slurp (io/resource "base-fixture.pgn")))

(defn- tmp-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "hive-chess-base-" (System/nanoTime)))]
    (.mkdirs dir)
    (str dir)))

(defn- a-base [] (store/store (tmp-dir)))

(deftest import-counts-and-keeps-every-game
  (let [base   (a-base)
        answer (:ok (ports/import-games! base {:pgn fixture}))]
    (is (= 3 (:imported answer)))
    (is (= 0 (:duplicates answer)))
    (is (= 0 (:failed answer)))
    (is (= 3 (:total answer)))
    (testing "each game is its own file under games/"
      (is (= 3 (count (.listFiles (io/file (io/file (:dir @(:state base))) "games"))))))))

(deftest import-twice-adds-nothing
  (let [base (a-base)]
    (ports/import-games! base {:pgn fixture})
    (let [again (:ok (ports/import-games! base {:pgn fixture}))]
      (is (= 0 (:imported again)))
      (is (= 3 (:duplicates again)))
      (is (= 3 (:total again))))))

(deftest import-reads-a-file-path
  (let [base (a-base)
        file (io/file (tmp-dir) "dump.pgn")]
    (spit file fixture)
    (is (= 3 (:imported (:ok (ports/import-games! base {:path (str file)})))))))

(deftest import-skips-a-broken-game-and-counts-it
  (let [base (a-base)
        dump (str fixture "\n[Event \"Broken\"]\n\n1. e4 Ke3 *\n")
        answer (:ok (ports/import-games! base {:pgn dump}))]
    (is (= 3 (:imported answer)))
    (is (= 1 (:failed answer)))
    (testing "and the good games are still searchable"
      (is (= 3 (:total (:ok (ports/find-games! base {}))))))))

(deftest import-counts-a-misspelt-or-ambiguous-move-as-a-failed-game
  (let [dump   (str "[Event \"Misspelt\"]\n\n1. Nlf3 *\n\n"
                    "[Event \"Ambiguous\"]\n\n1. Nf3 a6 2. d3 a5 3. Nd2 *\n\n"
                    fixture)
        answer (:ok (ports/import-games! (a-base) {:pgn dump}))]
    (is (= {:imported 3 :duplicates 0 :failed 2 :total 3} answer))))

(deftest import-without-a-source-is-refused
  (let [base   (a-base)
        refusal (ports/import-games! base {})]
    (is (= :chess/base-no-source (:error refusal)))))

(deftest import-of-a-missing-path-is-refused
  (is (= :chess/base-unreadable
         (:error (ports/import-games! (a-base) {:path "/nowhere/x.pgn"})))))

(deftest games-are-found-by-the-filters
  (let [base (a-base)]
    (ports/import-games! base {:pgn fixture})
    (let [found (:ok (ports/find-games! base {:player "lovelace"}))]
      (is (= 2 (:total found)))
      (is (= 2 (count (:games found)))))))

(deftest explore-answers-a-position
  (let [base (a-base)]
    (ports/import-games! base {:pgn fixture})
    (let [answer (:ok (ports/explore-position! base {}))]
      (is (= 3 (:total answer)))
      (is (= ["e4" "d4"] (map :san (:moves answer)))))))

(deftest explore-refuses-a-bad-fen-and-an-illegal-move
  (let [base (a-base)]
    (is (= :chess/invalid-fen (:error (ports/explore-position! base {:fen "nope"}))))
    (is (= :chess/illegal-san (:error (ports/explore-position! base {:moves ["Ke3"]}))))))

(deftest a-game-is-read-back-by-id
  (let [base (a-base)]
    (ports/import-games! base {:pgn fixture})
    (let [id     (:id (first (:games (:ok (ports/find-games! base {:white "lovelace"})))))
          record (:ok (ports/game-by-id base id))]
      (is (= 14 (:plies record)))
      (is (= id (:id record)) "and its id is the file's stem, without .pgn")
      (is (= "Ada Lovelace" (get-in record [:headers "White"])))
      (testing "and its PGN comes back whole"
        (is (clojure.string/includes? (:pgn record) "1. e4 e5"))))))

(deftest an-unknown-game-id-is-refused
  (is (= :chess/no-game (:error (ports/game-by-id (a-base) "nope")))))

(deftest a-new-store-reads-what-another-wrote
  (let [dir (tmp-dir)]
    (ports/import-games! (store/store dir) {:pgn fixture})
    (is (= 3 (:total (:ok (ports/find-games! (store/store dir) {})))))))

(deftest records-answers-the-games-and-an-index
  (let [base (a-base)]
    (ports/import-games! base {:pgn fixture})
    (let [answer (:ok (ports/records base))]
      (is (= 3 (count (:records answer))))
      (is (map? (:index answer))))))

;; ---------------------------------------------------------------------------
;; The record cache: a base opened again reads EDN, not PGN

(defn- counting-reader
  "A game reader that counts its calls in `calls`, else hive-chess.base's."
  [calls]
  (fn [& args]
    (swap! calls inc)
    (apply base/game-record args)))

(defn- record-files [dir]
  (sort (map #(.getName %) (or (.listFiles (io/file dir "records")) []))))

(deftest import-writes-a-record-cache-beside-each-game
  (let [dir (tmp-dir)]
    (ports/import-games! (store/store dir) {:pgn fixture})
    (is (= 3 (count (record-files dir))))
    (let [cached (edn/read-string (slurp (first (.listFiles (io/file dir "records")))))]
      (is (= base/key-version (:key-version cached)))
      (is (nil? (:pgn cached)) "the PGN stays in games/")
      (is (= (inc (:plies cached)) (count (:keys cached)))))))

(deftest a-store-on-an-existing-base-explores-without-reading-pgn
  (let [dir   (tmp-dir)
        _     (ports/import-games! (store/store dir) {:pgn fixture})
        calls (atom 0)
        again (store/store dir {:read-game (counting-reader calls)})
        answer (:ok (ports/explore-position! again {}))]
    (is (= 3 (:total answer)))
    (is (= ["e4" "d4"] (map :san (:moves answer))))
    (is (= 0 @calls) "every game came from its record cache")
    (testing "and a game read by id still has its PGN"
      (let [id (:id (first (:games (:ok (ports/find-games! again {:white "lovelace"})))))]
        (is (str/includes? (:pgn (:ok (ports/game-by-id again id))) "1. e4 e5"))))))

(defn- break-one-cache!
  "Apply `f` to the first record cache file of `dir`; answers its file."
  [dir f]
  (let [file (first (sort-by #(.getName %) (.listFiles (io/file dir "records"))))]
    (f file)
    file))

(deftest a-missing-cache-is-rebuilt-from-the-pgn
  (let [dir   (tmp-dir)
        _     (ports/import-games! (store/store dir) {:pgn fixture})
        file  (break-one-cache! dir #(.delete %))
        calls (atom 0)
        again (store/store dir {:read-game (counting-reader calls)})]
    (is (= 3 (:total (:ok (ports/explore-position! again {})))))
    (is (= 1 @calls) "only the game without a cache was parsed")
    (is (.isFile file) "and its cache is written again")))

(deftest a-corrupt-cache-is-rebuilt-from-the-pgn
  (let [dir   (tmp-dir)
        _     (ports/import-games! (store/store dir) {:pgn fixture})
        file  (break-one-cache! dir #(spit % "{:id \"half a reco"))
        calls (atom 0)
        again (store/store dir {:read-game (counting-reader calls)})]
    (is (= 3 (:total (:ok (ports/explore-position! again {})))))
    (is (= 1 @calls))
    (is (= base/key-version (:key-version (edn/read-string (slurp file)))))))

(deftest a-cache-of-another-key-version-is-re-derived
  (let [dir   (tmp-dir)
        _     (ports/import-games! (store/store dir) {:pgn fixture})
        file  (break-one-cache! dir (fn [f]
                                      (spit f (pr-str (-> (edn/read-string (slurp f))
                                                          (assoc :key-version 1)
                                                          (update :keys #(mapv str %)))))))
        calls (atom 0)
        again (store/store dir {:read-game (counting-reader calls)})]
    (is (= 3 (:total (:ok (ports/explore-position! again {})))))
    (is (= 1 @calls) "the stale cache was re-derived from its PGN")
    (is (every? integer? (:keys (edn/read-string (slurp file)))))))

(def ^:private second-dump
  (str "[Event \"Second Dump\"]\n[White \"Edsger Dijkstra\"]\n[Black \"Tony Hoare\"]\n"
       "[Date \"2025.01.01\"]\n[Result \"1-0\"]\n\n1. e4 c5 2. Nf3 d6 1-0\n"))

(deftest a-second-import-adds-to-the-base-without-re-reading-the-first
  (let [calls (atom 0)
        base  (store/store (tmp-dir) {:read-game (counting-reader calls)})
        _     (ports/import-games! base {:pgn fixture})
        first-records (:records (:ok (ports/records base)))
        _     (reset! calls 0)
        answer (:ok (ports/import-games! base {:pgn second-dump}))
        after (:ok (ports/records base))]
    (is (= 1 (:imported answer)))
    (is (= 4 (:total answer)) "the totals grow by the new game")
    (is (= 1 @calls) "only the new dump's game was read")
    (is (every? true? (map identical? first-records (:records after)))
        "the first dump's records are the very same objects")
    (is (= (base/index (:records after)) (:index after))
        "and the index grown is the index of all four")
    (is (= 4 (:total (:ok (ports/explore-position! base {})))))))
