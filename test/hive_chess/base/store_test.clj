(ns hive-chess.base.store-test
  "The game base on disk, over a temp directory: import is idempotent, a broken
  game is skipped and counted, and the searches read what was imported."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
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
