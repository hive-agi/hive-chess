(ns hive-chess.study.store
  "The studies on disk: one EDN file per study under <dir>/<id>.edn, so a
  study outlives the process that opened it. JVM boundary; what a study is
  belongs to hive-chess.study.

  A study read once is kept in an atom. Every refusal is an error value in
  the :chess/* family; nothing throws out of a public function."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-chess.ports :as ports]
            [hive-chess.study :as study])
  (:import (java.io IOException)
           (java.util UUID)))

(defn default-dir
  "Where the studies live when the caller names no directory."
  []
  (str (System/getProperty "user.home") "/.local/share/hive-chess/studies"))

(defn new-id
  "A fresh study id: short enough to say, long enough not to collide here."
  []
  (subs (str (UUID/randomUUID)) 0 8))

(def ^:private id-chars
  (set "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_"))

(defn- safe-id?
  "True when `id` can name a file: letters, digits, dash and underscore only,
  so an id never walks out of the directory."
  [id]
  (and (string? id) (seq id) (<= (count id) 64) (every? id-chars id)))

(defn- file-of [dir id] (io/file (io/file dir) (str id ".edn")))

(defn- no-study [id]
  {:error :chess/no-study :id id :problem "there is no study with that id"})

(defn- read-study
  "The study in `file`, or nil when it is absent or does not read as one."
  [file]
  (when (.isFile file)
    (try
      (let [read (edn/read-string (slurp file))]
        (when (and (map? read) (:id read) (:game read)) read))
      (catch Exception unreadable-study
        (when unreadable-study nil)))))

(defrecord Store [dir cache]
  ports/IStudies
  (keep-study! [_ found]
    (let [id (:id found)]
      (if-not (safe-id? id)
        {:error :chess/invalid-study-id :id id
         :problem "a study id is letters, digits, dash and underscore"}
        (let [stamped (assoc found :updated (System/currentTimeMillis))
              file    (file-of dir id)]
          (try
            (io/make-parents file)
            (spit file (pr-str stamped))
            (swap! cache assoc id stamped)
            {:ok stamped}
            (catch IOException unwritable-study
              {:error :chess/study-unwritable :dir dir
               :problem (ex-message unwritable-study)}))))))

  (study-of [_ id]
    (cond
      (not (safe-id? id)) (no-study id)
      (get @cache id)     {:ok (get @cache id)}
      :else
      (if-let [read (read-study (file-of dir id))]
        (do (swap! cache assoc id read) {:ok read})
        (no-study id))))

  (study-list [_]
    (let [files (filter #(str/ends-with? (.getName %) ".edn")
                        (or (.listFiles (io/file dir)) []))]
      {:ok (->> (keep read-study files)
                (sort-by #(- (or (:updated %) 0)))
                (mapv study/summary))}))

  (drop-study! [_ id]
    (when (safe-id? id)
      (swap! cache dissoc id)
      (let [file (file-of dir id)]
        (when (.isFile file) (.delete file))))
    {:ok {:id id}}))

(defn store
  "The studies at `dir` (default: ~/.local/share/hive-chess/studies). Nothing
  is read until the first call."
  ([] (store (default-dir)))
  ([dir] (->Store dir (atom {}))))
