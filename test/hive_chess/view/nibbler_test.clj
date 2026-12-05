(ns hive-chess.view.nibbler-test
  "The Nibbler boundary without Nibbler: a temp directory, a recording
  launch!, and file contents written with spit."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-chess.ports :as ports]
            [hive-chess.view.nibbler :as nibbler])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:dynamic *dir*
  "The throwaway directory of the running test."
  nil)

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "hive-chess-nibbler" (make-array FileAttribute 0))))

(defn- cleanup!
  "Delete the tree of `dir`, deepest entry first."
  [dir]
  (doseq [file (reverse (sort-by #(count (str %)) (file-seq dir)))]
    (io/delete-file file true)))

(defn- dir-fixture
  "A fresh directory per test, removed whatever the test did."
  [f]
  (let [dir (temp-dir)]
    (try
      (binding [*dir* dir] (f))
      (finally (cleanup! dir)))))

(use-fixtures :each dir-fixture)

(defn- record-launch!
  "A launch! that records every argv it is handed and answers {:ok ...}."
  [calls]
  (fn [argv]
    (swap! calls conj argv)
    {:ok {:pid 4242}}))

(defn- engine-file
  "A file named engines.json in `dir` holding `content`."
  [dir content]
  (let [file (io/file dir "engines.json")]
    (spit file content)
    file))

(defn- out-dir []
  (str (io/file *dir* "pgn")))

(defn- view
  "A Nibbler over the test directory, recording its launches in `calls`."
  [calls]
  (nibbler/nibbler {:engines-file (str (engine-file *dir* "{}"))
                    :out-dir (out-dir)
                    :launch! (record-launch! calls)}))

(defn- catalog-view
  "A Nibbler whose engine list is the text `content`."
  [content]
  (nibbler/nibbler {:engines-file (str (engine-file *dir* content))
                    :out-dir (out-dir)}))

(def ^:private real-shaped-list
  "A copy of the shape Nibbler writes, tab indented and all: an object keyed
  by engine path, each value an object with \"args\" and \"options\"."
  (str "{\n\t\"/usr/games/lc0\": {\n\t\t\"args\": [],\n\t\t\"options\": {\n"
       "\t\t\t\"WeightsFile\": \"/w.pb.gz\",\n\t\t\t\"Backend\": \"cuda-auto\"\n"
       "\t\t},\n\t\t\"search_nodes\": null,\n\t\t\"search_nodes_special\": 10000,\n"
       "\t\t\"limit_by_time\": false\n\t}\n}\n"))

;; ---------------------------------------------------------------------------
;; The catalog

(deftest a-real-shaped-engine-list-becomes-specs
  (let [specs (ports/engine-specs (catalog-view real-shaped-list))]
    (is (= {:ok [{:id "lc0" :path "/usr/games/lc0" :args []
                  :options {"WeightsFile" "/w.pb.gz" "Backend" "cuda-auto"}}]}
           specs))
    (testing "the id is the file name of the path, never the whole path"
      (is (= "lc0" (get-in specs [:ok 0 :id]))))))

(deftest several-engines-come-back-sorted-by-id
  (let [content (str "{\"/usr/bin/stockfish\": {\"args\": [], \"options\": {}},"
                     "\"/usr/games/lc0\": {\"args\": [\"--verbose\"], \"options\": {}},"
                     "\"/opt/berserk\": {\"args\": [\"uci\"], \"options\": {\"Hash\": 256}}}")
        specs   (ports/engine-specs (catalog-view content))]
    (is (nil? (:error specs)))
    (is (= ["berserk" "lc0" "stockfish"] (mapv :id (:ok specs))))
    (is (= ["uci"] (get-in specs [:ok 0 :args])))
    (is (= {"Hash" 256} (get-in specs [:ok 0 :options])))
    (is (= ["--verbose"] (get-in specs [:ok 1 :args])))))

(deftest an-entry-without-args-or-options-is-tolerated
  (is (= {:ok [{:id "lc0" :path "/usr/games/lc0" :args [] :options {}}]}
         (ports/engine-specs (catalog-view "{\"/usr/games/lc0\": {}}")))))

(deftest an-entry-whose-config-is-not-an-object-is-empty
  (is (= {:ok [{:id "lc0" :path "/usr/games/lc0" :args [] :options {}}]}
         (ports/engine-specs (catalog-view "{\"/usr/games/lc0\": 7}")))))

(deftest a-missing-list-is-no-engine-list
  (let [missing (str (io/file *dir* "nothing.json"))
        specs   (-> (nibbler/nibbler {:engines-file missing :out-dir (out-dir)})
                    ports/engine-specs)]
    (is (= :chess/no-engine-list (:error specs)))
    (is (= missing (:path specs)))))

(deftest a-directory-where-a-list-is-expected-is-no-engine-list
  (let [as-dir (io/file *dir* "engines.json")]
    (.mkdirs as-dir)
    (is (= :chess/no-engine-list
           (:error (ports/engine-specs
                    (nibbler/nibbler {:engines-file (str as-dir) :out-dir (out-dir)})))))))

(deftest malformed-json-is-an-invalid-list
  (doseq [bad ["{" "not json at all" "{\"/usr/games/lc0\" " "[]" "null"]]
    (testing (str "content " (pr-str bad))
      (let [refusal (ports/engine-specs (catalog-view bad))]
        (is (= :chess/invalid-engine-list (:error refusal)))
        (is (string? (:problem refusal)))
        (is (= (str (io/file *dir* "engines.json")) (:path refusal)))))))

(deftest an-empty-list-is-an-empty-catalog
  (is (= {:ok []} (ports/engine-specs (catalog-view "{}")))))

(deftest the-catalog-is-read-on-every-call
  (let [file (engine-file *dir* "{}")
        view (nibbler/nibbler {:engines-file (str file) :out-dir (out-dir)})]
    (is (= {:ok []} (ports/engine-specs view)))
    (spit file real-shaped-list)
    (is (= ["lc0"] (mapv :id (:ok (ports/engine-specs view)))))))

(deftest the-default-engines-file-is-nibblers-own
  (is (= (str (System/getProperty "user.home") "/.config/Nibbler/engines.json")
         (:engines-file (:opts (nibbler/nibbler {:out-dir (out-dir)}))))))

(deftest the-default-out-dir-lives-under-the-user-share
  (is (= (str (System/getProperty "user.home") "/.local/share/hive-chess/pgn")
         (:out-dir (:opts (nibbler/nibbler))))))

(deftest the-default-command-is-nibbler
  (is (= ["nibbler"] (:command (:opts (nibbler/nibbler))))))

(deftest the-view-id-is-nibbler
  (is (= :nibbler (ports/view-id (nibbler/nibbler)))))

;; ---------------------------------------------------------------------------
;; show!

(deftest show-writes-the-pgn-and-opens-it
  (let [calls (atom [])
        view  (nibbler/nibbler {:engines-file (str (engine-file *dir* "{}"))
                                :command ["nibbler" "--new-game"]
                                :out-dir (out-dir)
                                :launch! (record-launch! calls)})
        pgn   "[Event \"?\"]\n\n1. e4 e5 *\n"
        shown (ports/show! view {:pgn pgn})]
    (testing "the ok value names the view and the file"
      (is (= :nibbler (:view (:ok shown))))
      (is (.isFile (io/file (get-in shown [:ok :file])))))
    (testing "the file holds exactly the PGN"
      (is (= pgn (slurp (:file (:ok shown))))))
    (testing "the file is named for the game and sits in the out dir"
      (let [name (.getName (io/file (:file (:ok shown))))]
        (is (str/starts-with? name "hive-chess-"))
        (is (str/ends-with? name ".pgn"))
        (is (= (.getCanonicalPath (io/file (out-dir)))
               (.getCanonicalPath (.getParentFile (io/file (:file (:ok shown)))))))))
    (testing "the launcher got the command plus the path, exactly once"
      (is (= 1 (count @calls)))
      (is (= ["nibbler" "--new-game"] (pop (first @calls))))
      (is (= (get-in shown [:ok :file]) (peek (first @calls)))))))

(deftest show-creates-a-missing-output-directory
  (let [out   (io/file *dir* "deep" "deeper" "pgn")
        view  (nibbler/nibbler {:engines-file (str (engine-file *dir* "{}"))
                                :out-dir (str out)
                                :launch! (record-launch! (atom []))})
        shown (ports/show! view {:pgn "1. e4 *"})]
    (is (nil? (:error shown)))
    (is (.isDirectory out))))

(deftest two-shows-write-two-distinct-files
  (let [view (view (atom []))
        one  (:file (:ok (ports/show! view {:pgn "1. e4 *"})))
        two  (:file (:ok (ports/show! view {:pgn "1. d4 *"})))]
    (testing "even inside one millisecond the second file does not overwrite the first"
      (is (not= one two))
      (is (= "1. e4 *" (slurp one)))
      (is (= "1. d4 *" (slurp two))))
    (is (str/starts-with? two (out-dir)))))

(deftest the-command-vector-plus-one-path-is-what-is-launched
  (let [calls (atom [])
        shown (ports/show! (view calls) {:pgn "1. e4 *"})]
    (is (= 2 (count (first @calls))))
    (is (= ["nibbler"] (pop (first @calls))))
    (is (= (get-in shown [:ok :file]) (peek (first @calls))))))

(deftest show-refuses-a-document-without-a-pgn
  (let [calls (atom [])
        view  (view calls)]
    (testing "no :pgn at all"
      (let [refusal (ports/show! view {:fen "8/8/8/8/8/8/8/K1k5 w - - 0 1"})]
        (is (= :chess/no-document (:error refusal)))
        (is (= [:fen] (:document refusal)))))
    (testing "a blank pgn"
      (is (= :chess/no-document (:error (ports/show! view {:pgn "   \n "})))))
    (testing "a pgn that is not text"
      (is (= :chess/no-document (:error (ports/show! view {:pgn 42}))))))
  (testing "nothing was launched and no file was written"
    (is (not (.exists (io/file (out-dir)))))))

(deftest a-launcher-that-throws-is-an-error-value
  (let [view    (nibbler/nibbler
                 {:engines-file (str (engine-file *dir* "{}"))
                  :out-dir (out-dir)
                  :launch! (fn [argv]
                             (throw (java.io.IOException. (str "no program " (first argv)))))})
        refusal (ports/show! view {:pgn "1. e4 *"})]
    (is (= :chess/view-launch-failed (:error refusal)))
    (is (str/includes? (:problem refusal) "no program nibbler"))
    (testing "the file is named anyway, so the human can open it by hand"
      (is (.isFile (io/file (:file refusal)))))))

(deftest a-launcher-that-refuses-is-passed-straight-through
  (let [view    (nibbler/nibbler
                 {:engines-file (str (engine-file *dir* "{}"))
                  :out-dir (out-dir)
                  :launch! (fn [_] {:error :chess/view-launch-failed
                                    :problem "not on this host"})})
        refusal (ports/show! view {:pgn "1. e4 *"})]
    (is (= :chess/view-launch-failed (:error refusal)))
    (testing "the pgn was still written first"
      (is (= 1 (count (filter #(str/ends-with? (.getName ^File %) ".pgn")
                              (file-seq (io/file (out-dir))))))))))

(deftest an-output-path-that-cannot-be-made-is-refused
  (let [blocker (io/file *dir* "blocked")
        _       (spit blocker "not a directory")
        calls   (atom [])
        view    (nibbler/nibbler {:engines-file (str (engine-file *dir* "{}"))
                                  :out-dir (str (io/file blocker "pgn"))
                                  :launch! (record-launch! calls)})
        refusal (ports/show! view {:pgn "1. e4 *"})]
    (is (= :chess/view-unwritable (:error refusal)))
    (is (= (str (io/file blocker "pgn")) (:out-dir refusal)))
    (is (empty? @calls))))

(deftest show-answers-a-bare-ok-map
  (let [shown (ports/show! (view (atom [])) {:pgn "1. e4 *"})]
    (is (nil? (:error shown)))
    (is (= [:ok] (keys shown)))))
