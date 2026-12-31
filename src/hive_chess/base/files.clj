(ns hive-chess.base.files
  "The files of a game base under its directory `dir`. JVM boundary.

    games/<id>.pgn     the PGN of one game
    records/<id>.edn   the cache of the game's record, without the PGN
    themes.edn         the themes found in the games

  A game file is known by its stamp, its size and the time it was written. A
  record cache holds the stamp of the PGN it was read from and is used only
  while the file still has it: a game edited in place is read again."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-chess.base :as base]
            [hive-chess.themes :as themes])
  (:import (java.io File IOException)
           (java.nio.file CopyOption Files LinkOption StandardCopyOption)
           (java.nio.file.attribute BasicFileAttributes)
           (java.util.concurrent TimeUnit)))

(defn- games-dir ^File [dir] (io/file (io/file dir) "games"))

(defn- game-file ^File [dir id] (io/file (games-dir dir) (str id ".pgn")))

(defn- record-file ^File [dir id] (io/file (io/file dir) "records" (str id ".edn")))

(defn- themes-file ^File [dir] (io/file (io/file dir) "themes.edn"))

(defn- read-edn
  "The map a file holds as EDN; nil when there is no file or it holds none."
  [^File file]
  (let [read (when (.isFile file)
               (try
                 (edn/read-string (slurp file))
                 (catch Exception unreadable
                   (when unreadable nil))))]
    (when (map? read) read)))

(defn- write-edn!
  "Write `value` as EDN to a file that only saves work to the next start; a
  file that cannot be written is left unwritten."
  [^File file value]
  (try
    (io/make-parents file)
    (spit file (pr-str value))
    (catch IOException unwritable
      (when unwritable nil))))

;; ---------------------------------------------------------------------------
;; Themes: found once per game, kept beside the games

(defn kept-themes
  "The occurrences on disk, {game-id [occurrence ...]}: empty when the file
  is absent, does not read, or was written by other detectors than these."
  [dir]
  (let [read (read-edn (themes-file dir))]
    (if (and (= themes/version (:version read)) (map? (:themes read)))
      (:themes read)
      {})))

(defn keep-themes!
  "Write the occurrences under `dir`."
  [dir found]
  (write-edn! (themes-file dir) {:version themes/version :themes found}))

(def ^:private themes-lock (Object.))

(defn- forget-themes!
  "Drop what is kept of the themes of the game `id`."
  [dir id]
  (locking themes-lock
    (let [kept (kept-themes dir)]
      (when (contains? kept id)
        (keep-themes! dir (dissoc kept id))))))

;; ---------------------------------------------------------------------------
;; Game files

(defn- file-stamp
  "What tells one content of `file` from another without reading it: [size
  nanoseconds], its size in bytes and the time it was last written; nil when
  there is no such file."
  [^File file]
  (try
    (let [^BasicFileAttributes seen
          (Files/readAttributes (.toPath file) BasicFileAttributes
                                ^"[Ljava.nio.file.LinkOption;" (make-array LinkOption 0))]
      (when (.isRegularFile seen)
        [(.size seen) (.to (.lastModifiedTime seen) TimeUnit/NANOSECONDS)]))
    (catch IOException absent
      (when absent nil))))

(defn stamp
  "The stamp of the game file `id`; nil when there is none."
  [dir id]
  (file-stamp (game-file dir id)))

(defn games
  "The game files of `dir` in the order of their names, each as [id stamp]."
  [dir]
  (into []
        (keep (fn [^File file]
                (let [name (.getName file)]
                  (when (str/ends-with? name ".pgn")
                    (when-let [seen (file-stamp file)]
                      [(subs name 0 (- (count name) (count ".pgn"))) seen])))))
        (sort-by #(.getName ^File %) (or (.listFiles (games-dir dir)) []))))

(defn pgn
  "The PGN text of the game file `id`."
  [dir id]
  (slurp (game-file dir id)))

(def ^:private cached-fields
  "What the record cache holds of a record: everything but the PGN text,
  which stays in its games/ file."
  [:id :source :headers :result :start :plies :sans :keys :key-version])

(defn- write-record!
  "Write the cache of `record`, read from the PGN file with the stamp `seen`."
  [dir record seen]
  (write-edn! (record-file dir (:id record))
              (-> (select-keys record cached-fields)
                  (update :keys vec)
                  (assoc :pgn-stamp seen))))

(defn write-game!
  "File `record` under its :id: its :pgn, whole or not at all, and its record
  cache. Answers the stamp of the game file."
  [dir {:keys [id pgn] :as record}]
  (let [file (game-file dir id)]
    (io/make-parents file)
    (let [part (File/createTempFile id ".part" (games-dir dir))]
      (try
        (spit part pgn)
        (let [seen (file-stamp part)]
          (Files/move (.toPath part) (.toPath file)
                      (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
          (write-record! dir record seen)
          seen)
        (finally (.delete part))))))

(defn- cached-record
  "The record cached for `id`, or nil when there is none, it does not read as
  EDN, it is not a record of that game, its keys are of another key-version,
  or the PGN file it was read from had another stamp than `seen`: each of
  those is re-derived from the PGN."
  [dir id seen]
  (let [read (read-edn (record-file dir id))]
    (when (and (= id (:id read))
               (= seen (:pgn-stamp read))
               (= base/key-version (:key-version read))
               (vector? (:sans read))
               (vector? (:keys read))
               (every? int? (:keys read))
               (= (count (:keys read)) (inc (count (:sans read)))))
      (base/compact (dissoc read :pgn-stamp)))))

(defn- derived-record
  "The record of the game file `id`, which has the stamp `seen`, read from its
  PGN with `read-game`, its cache written; nil when the game does not read.
  When the cache it replaces held another game, the themes kept under `id`
  are dropped."
  [dir read-game id seen]
  (let [read (read-game id (str (game-file dir id)) (pgn dir id))]
    (when-not (:error read)
      (let [record (base/compact (:ok read))
            before (read-edn (record-file dir id))
            played (juxt :start :sans :result)]
        (when (and before (not= (played before) (played record)))
          (forget-themes! dir id))
        (write-record! dir record seen)
        record))))

(defn read-listed
  "The game file listed as [id stamp], read: [[id stamp] record], the record
  from its cache, else from its PGN with `read-game`, and nil for a PGN that
  is no legal game. nil when the file itself cannot be read."
  [dir read-game [id seen :as listed]]
  (try
    [listed (or (cached-record dir id seen)
                (derived-record dir read-game id seen))]
    (catch IOException unreadable
      (when unreadable nil))))
