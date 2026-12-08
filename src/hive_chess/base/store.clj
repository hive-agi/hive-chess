(ns hive-chess.base.store
  "The game base on disk: one PGN file per game under <dir>/games/, named by a
  hash of what the game is, so importing the same dump twice adds nothing.
  JVM boundary; the parsing and the searching are hive-chess.base's.

  The loaded records and their index are cached in an atom and rebuilt after
  an import, so a search does not read the directory again. Every refusal is
  an error value in the :chess/* family; nothing throws out of a public
  function."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-chess.base :as base]
            [hive-chess.fen :as fen]
            [hive-chess.ports :as ports]
            [hive-chess.san :as san]
            [hive-chess.themes :as themes])
  (:import (java.io File IOException)
           (java.security MessageDigest)))

(defn default-dir
  "Where the base lives when the caller names no directory."
  []
  (str (System/getProperty "user.home") "/.local/share/hive-chess/base"))

(defn- games-dir [dir] (io/file (io/file dir) "games"))

(defn- hex
  "`text` as lower-case hex, of the digest algorithm's bytes."
  [text]
  (let [digest (MessageDigest/getInstance "SHA-1")]
    (apply str (map #(format "%02x" %) (.digest digest (.getBytes (str text) "UTF-8"))))))

(defn game-id
  "A stable id for a game: its mainline, players and date hashed, so the same
  game imported from two dumps is one game."
  [{:keys [headers sans]}]
  (subs (hex (str (get headers "White") "|" (get headers "Black") "|"
                  (get headers "Date") "|" (str/join " " sans)))
        0 16))

(defn- game-file [dir id] (io/file (games-dir dir) (str id ".pgn")))

(defn- stem
  "`file`'s name without its extension: the id the game was filed under."
  [file]
  (let [name (.getName file)]
    (subs name 0 (- (count name) (count ".pgn")))))

(defn- rebuild!
  "Load every game file into `state` and index the records."
  [state dir]
  (let [files (sort (filter #(str/ends-with? (.getName %) ".pgn")
                            (or (.listFiles (games-dir dir)) [])))
        found (reduce (fn [records file]
                        (let [read (base/game-record (stem file) (str file) (slurp file))]
                          (if (:error read) records (conj records (:ok read)))))
                      []
                      files)]
    (reset! state {:dir dir :records found :index (base/index found)})
    found))

(defn- loaded [state]
  (or (:records @state)
      (rebuild! state (:dir @state))))

;; ---------------------------------------------------------------------------
;; Themes: found once per game, kept beside the games

(defn- themes-file [dir] (io/file (io/file dir) "themes.edn"))

(defn- kept-themes
  "The occurrences on disk, {game-id [occurrence ...]}: empty when the file
  is absent, does not read, or was written by other detectors than these."
  [dir]
  (let [file (themes-file dir)
        read (when (.isFile file)
               (try
                 (edn/read-string (slurp file))
                 (catch Exception unreadable-themes
                   (when unreadable-themes nil))))]
    (if (and (map? read) (= themes/version (:version read)) (map? (:themes read)))
      (:themes read)
      {})))

(defn- keep-themes!
  "Write the occurrences under `dir`. A directory that cannot be written
  costs the next start a recount and nothing else, so the failure is dropped."
  [dir found]
  (try
    (let [file (themes-file dir)]
      (io/make-parents file)
      (spit file (pr-str {:version themes/version :themes found})))
    (catch IOException unwritable-themes
      (when unwritable-themes nil))))

(defn- themed
  "The occurrences of every loaded game. A game's id is a hash of what the
  game is, so what was found for an id stays true: only a game the file does
  not hold is replayed."
  [state]
  (let [records (loaded state)]
    (or (:themes @state)
        (let [dir   (:dir @state)
              kept  (kept-themes dir)
              ;; replaying a game is the cost of a base-wide study, and the
              ;; games do not depend on each other: they are replayed in
              ;; parallel
              found (into {}
                          (pmap (fn [record]
                                  [(:id record)
                                   (or (get kept (:id record))
                                       (themes/game-themes record))])
                                records))]
          (when (not= found kept) (keep-themes! dir found))
          (swap! state assoc :themes found)
          found))))

(defn- keep-game
  "Write `record` under `dir` unless its file is already there. Answers
  :imported or :duplicates."
  [dir record]
  (let [file (game-file dir (:id record))]
    (if (.isFile file)
      :duplicates
      (do (io/make-parents file)
          (spit file (:pgn record))
          :imported))))

(defn- import-text
  "Import every game of `text`. Games that do not parse to a legal record are
  counted failed and skipped."
  [state dir source text]
  (let [counted (reduce (fn [tally [i game]]
                          (let [parsed (base/game-record nil source game i)]
                            (if (:error parsed)
                              (update tally :failed inc)
                              (let [record (assoc (:ok parsed) :id
                                                  (game-id (:ok parsed)))]
                                (update tally (keep-game dir record) inc)))))
                        {:imported 0 :duplicates 0 :failed 0}
                        (map-indexed vector (base/split-games text)))]
    (rebuild! state dir)
    (assoc counted :total (count (:records @state)))))

(defn- read-source
  "The PGN text an import request names: its :pgn, or the file at :path.
  Answers {:ok text :source name}, or a refusal."
  [{:keys [path pgn]}]
  (cond
    pgn  {:ok (str pgn) :source "pgn"}

    path
    (let [file (io/file (str path))]
      (if (.isFile file)
        (try
          {:ok (slurp file) :source (str path)}
          (catch IOException unreadable
            {:error :chess/base-unreadable :path (str path)
             :problem (ex-message unreadable)}))
        {:error :chess/base-unreadable :path (str path)
         :problem "no PGN file at that path"}))

    :else
    {:error :chess/base-no-source :problem "the import needs :path or :pgn"}))

(defrecord Store [state]
  ports/IGameBase
  (import-games! [_ request]
    (let [{:keys [dir]} @state
          source (read-source request)]
      (if (:error source)
        source
        (let [importer (try
                         (import-text state dir (:source source) (:ok source))
                         (catch IOException unwritable
                           {:error :chess/base-unwritable :dir dir
                            :problem (ex-message unwritable)}))]
          (if (:error importer) importer {:ok importer})))))

  (records [_]
    ;; the records are loaded first: the index only exists once they are
    (let [records (loaded state)]
      {:ok {:records records :index (:index @state)}}))

  (explore-position! [_ {:keys [fen moves]}]
    (let [parsed (fen/parse (or fen :startpos))]
      (if (:error parsed)
        parsed
        (let [played (san/line (:ok parsed) (or moves []))]
          (if (:error played)
            played
            (let [position (:position (:ok played))
                  key      (base/position-key position)
                  ;; loaded before the index is read: on a cold base the index
                  ;; is built by this very call
                  records  (loaded state)]
              (base/explore (:index @state) records key)))))))

  (find-games! [_ query] (base/find-games (loaded state) query))

  (game-by-id [_ id]
    (if-let [found (first (filter #(= id (:id %)) (loaded state)))]
      {:ok found}
      {:error :chess/no-game :id id :problem "the base holds no game with that id"}))

  (game-themes [_] {:ok (themed state)}))

(defn store
  "A base at `dir` (default: ~/.local/share/hive-chess/base). Nothing is read
  until the first call."
  ([] (store (default-dir)))
  ([dir] (->Store (atom {:dir dir}))))

(defn warm!
  "Load the base now, so the first search does not pay for the directory scan."
  [base]
  (loaded (:state base)))
