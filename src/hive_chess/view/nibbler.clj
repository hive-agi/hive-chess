(ns hive-chess.view.nibbler
  "Nibbler as both the engine catalog and the board view. JVM boundary.

  Nibbler keeps an engine list of its own (~/.config/Nibbler/engines.json, a
  JSON object keyed by the engine executable, each value with \"args\" and
  \"options\"); this namespace reads that list as the catalog. As the view it
  writes the PGN to a file and hands the file to the program as its last
  argument. Nothing here is portable: the default launcher is a
  ProcessBuilder.

  Every refusal is an error value in the :chess/* family. Nothing throws out
  of a public function: the JVM exceptions of the file system and of process
  start land in the answer with the binding that caught them named."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-chess.ports :as ports])
  (:import (java.io File IOException)
           (java.lang ProcessBuilder$Redirect)
           (java.util List)))

(defn launch-detached!
  "The default launch!: start `argv` with its output discarded and do not
  wait for it. The child gets /dev/null as its input, so it never holds the
  reader of the process that started it."
  [argv]
  (let [builder (ProcessBuilder. ^List (vec (map str argv)))]
    (.redirectInput builder (ProcessBuilder$Redirect/from (io/file "/dev/null")))
    (.redirectOutput builder ProcessBuilder$Redirect/DISCARD)
    (.redirectError builder ProcessBuilder$Redirect/DISCARD)
    {:ok {:pid (.pid (.start builder))}}))

(def defaults
  "Where the view looks and what it runs when the caller says nothing."
  {:engines-file (str (System/getProperty "user.home")
                      "/.config/Nibbler/engines.json")
   :command      ["nibbler"]
   :out-dir      (str (System/getProperty "user.home")
                      "/.local/share/hive-chess/pgn")
   :launch!      launch-detached!})

;; ---------------------------------------------------------------------------
;; The engine catalog

(defn- engine-entry
  "One catalog entry, from the path (the key of the list) and the config
  written under it. The JSON object arrives with string keys, so the fields
  are read as strings; a value that is not an object counts as an empty
  config, and an \"args\" that is not a list is dropped."
  [[path config]]
  (let [config  (if (map? config) config {})
        args    (get config "args")]
    {:id      (.getName (File. (str path)))
     :path    (str path)
     :args    (if (sequential? args) (vec args) [])
     :options (let [options (get config "options")]
                (if (map? options) options {}))}))

(defn- parse-engine-list
  "The parsed object of the list text, or a refusal. Truncated JSON arrives as
  an EOFException, which is why the catch is not narrowed to RuntimeException."
  [path text]
  (let [parsed (try
                 (json/read-str text)
                 (catch Exception json-failure
                   {:error :chess/invalid-engine-list :path path
                    :problem (ex-message json-failure)}))]
    (cond
      (:error parsed)
      parsed

      (map? parsed)
      {:ok parsed}

      :else
      {:error :chess/invalid-engine-list :path path
       :problem "expected a JSON object keyed by engine path"})))

(defn- read-engine-list
  "The parsed engine list at `path`, or a refusal naming the path."
  [path]
  (let [file (io/file path)]
    (if (.isFile file)
      (try
        (parse-engine-list path (slurp file))
        (catch IOException io-failure
          {:error :chess/no-engine-list :path path
           :problem (ex-message io-failure)}))
      {:error :chess/no-engine-list :path path
       :problem "no engine list at that path"})))

(defn engine-list
  "The raw engine list at `path`: {:ok {engine-path config}}, unread as specs.
  For a caller that wants the paths exactly as Nibbler wrote them."
  [path]
  (read-engine-list path))

(defn- specs [path]
  (let [listed (read-engine-list path)]
    (if (:error listed)
      listed
      {:ok (vec (sort-by :id (map engine-entry (:ok listed))))})))

;; ---------------------------------------------------------------------------
;; The board view

(defn- next-stamp
  "The next filename stamp: the epoch millisecond, pushed past the previous
  one when two shows land in the same millisecond, so no file is overwritten."
  [stamp]
  (let [now (System/currentTimeMillis)]
    (if (> now @stamp)
      (do (reset! stamp now) now)
      (swap! stamp inc))))

(defn- pgn-file
  "A new PGN path under `out-dir`: hive-chess-<epoch-ms>.pgn."
  [stamp out-dir]
  (io/file (io/file out-dir) (str "hive-chess-" (next-stamp stamp) ".pgn")))

(defn- write-pgn
  "Write `pgn` to `file`, whose directory is created first. {:ok file} or a
  refusal."
  [out-dir file pgn]
  (let [dir (io/file out-dir)]
    (if-not (or (.isDirectory dir) (.mkdirs dir))
      {:error :chess/view-unwritable :out-dir out-dir
       :problem "the output directory could not be created"}
      (let [written (try
                      (spit file pgn)
                      {:ok file}
                      (catch IOException io-failure
                        {:error :chess/view-unwritable :out-dir out-dir
                         :file (str file) :problem (ex-message io-failure)}))]
        written))))

(defn- show-pgn
  "The body of show!: a document of {:pgn text} written out and opened."
  [{:keys [command out-dir launch! stamp]} document]
  (let [pgn (:pgn document)]
    (cond
      (not (string? pgn))
      {:error :chess/no-document :document (vec (keys document))
       :problem "the view needs a document of {:pgn text}"}

      (str/blank? pgn)
      {:error :chess/no-document :document [:pgn]
       :problem "the PGN is empty"}

      :else
      (let [file    (pgn-file stamp out-dir)
            argv    (conj (vec command) (str file))
            written (write-pgn out-dir file pgn)]
        (if (:error written)
          written
          (let [started (try
                          (launch! argv)
                          (catch Exception launch-failure
                            {:error :chess/view-launch-failed :command argv
                             :file (str file)
                             :problem (ex-message launch-failure)}))]
            (if (:error started)
              started
              {:ok {:view :nibbler :file (str file)}})))))))

(defrecord Nibbler [opts]
  ports/IEngineCatalog
  (engine-specs [_] (specs (:engines-file opts)))
  ports/IBoardView
  (view-id [_] :nibbler)
  (show! [_ document] (show-pgn opts document)))

(defn nibbler
  "Nibbler behind both ports. opts, all optional:
    :engines-file  the JSON engine list to read (default ~/.config/Nibbler/engines.json)
    :command       the argv prefix of the program (default [\"nibbler\"])
    :out-dir       where PGNs are written (default ~/.local/share/hive-chess/pgn)
    :launch!       a function of one argv, called with `:command` plus the file
  The catalog is read on every call, so an engine added in Nibbler is seen
  without a restart. Nothing is launched until show!."
  ([] (nibbler {}))
  ([opts] (->Nibbler (merge defaults {:stamp (atom 0)} opts))))
