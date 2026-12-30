(ns hive-chess.base.store
  "The game base on disk: one PGN file per game under <dir>/games/, named by a
  hash of what the game is, so importing the same dump twice adds nothing.
  JVM boundary; the parsing and the searching are hive-chess.base's.

  Beside each game a record cache, <dir>/records/<id>.edn, holds the game's
  record without its PGN, so opening a base reads EDN and parses no PGN; a
  game with no usable cache (missing, corrupt, or of another key-version) is
  parsed once and its cache written. The loaded records and their index are
  held in an atom; an import adds its new games to them without reloading. Every refusal is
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

(defn- records-dir [dir] (io/file (io/file dir) "records"))

(defn- record-file [dir id] (io/file (records-dir dir) (str id ".edn")))

(def ^:private cached-fields
  "What the record cache holds of a record: everything but the PGN text,
  which stays in its games/ file."
  [:id :source :headers :result :start :plies :sans :keys :key-version])

(defn- write-record!
  "Write the cache of `record` under `dir`. A directory that cannot be
  written costs the next start a parse of that game and nothing else, so the
  failure is dropped."
  [dir record]
  (try
    (let [file (record-file dir (:id record))]
      (io/make-parents file)
      (spit file (pr-str (update (select-keys record cached-fields) :keys vec))))
    (catch IOException unwritable-record
      (when unwritable-record nil))))

(defn- cached-record
  "The record cached for `id`, or nil when there is none, it does not read as
  EDN, it is not a record of that game, or its keys are of another
  key-version: each of those is re-derived from the PGN."
  [dir id]
  (let [file (record-file dir id)
        read (when (.isFile file)
               (try
                 (edn/read-string (slurp file))
                 (catch Exception unreadable-record
                   (when unreadable-record nil))))]
    (when (and (map? read)
               (= id (:id read))
               (= base/key-version (:key-version read))
               (vector? (:sans read))
               (vector? (:keys read))
               (= (count (:keys read)) (inc (count (:sans read)))))
      (base/compact read))))

(defn- derived-record
  "The record of the game file `id` read with `read-game` (hive-chess.base/
  game-record unless the store was given another), its cache written; nil
  when the game does not read."
  [dir read-game file id]
  (let [read (read-game id (str file) (slurp file))]
    (when-not (:error read)
      (let [record (base/compact (:ok read))]
        (write-record! dir record)
        record))))

(defn- rebuild!
  "Load every game of the directory into `state` and index the records. A
  game's cached record (records/<id>.edn) is read as EDN; only a game without
  a usable cache is read from its PGN, once, and its cache written."
  [state dir]
  (let [read-game (or (:read-game @state) base/game-record)
        files     (sort-by #(.getName ^File %)
                           (filter #(str/ends-with? (.getName ^File %) ".pgn")
                                   (or (.listFiles (games-dir dir)) [])))
        ids       (mapv stem files)
        cached    (mapv #(cached-record dir %) ids)
        derived   (vec (pmap (fn [file id hit]
                               (or hit (derived-record dir read-game file id)))
                             files ids cached))
        found     (filterv some? derived)]
    (swap! state assoc :records found :index (base/index found))
    (swap! state dissoc :themes)
    found))

(defn- loaded [state]
  (or (:records @state)
      (locking state
        (or (:records @state)
            (rebuild! state (:dir @state))))))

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
  "Write `record` under `dir` unless its file is already there: the PGN in
  games/ and the record cache in records/. Answers :imported or :duplicates."
  [dir record]
  (let [file (game-file dir (:id record))]
    (if (.isFile file)
      :duplicates
      (do (io/make-parents file)
          (spit file (:pgn record))
          (write-record! dir record)
          :imported))))

(defn- import-text
  "Import every game of `text`. Games that do not parse to a legal record are
  counted failed and skipped. The base is loaded once if it was not, and the
  new games are added to it: the records conj'd and the index grown with
  them alone, so a second dump does not re-read the first. The games are
  read in parallel and kept in dump order."
  [state dir source text]
  (let [read-game (or (:read-game @state) base/game-record)
        _         (loaded state)
        parsed    (pmap (fn [i game]
                          (let [read (read-game nil source game i)]
                            (if (:error read)
                              read
                              (let [record (:ok read)]
                                (assoc (base/compact record)
                                       :id (game-id record) :pgn (:pgn record))))))
                        (range) (base/split-games text))
        [counted fresh]
        (reduce (fn [[tally fresh] record]
                  (if (:error record)
                    [(update tally :failed inc) fresh]
                    (let [kept (keep-game dir record)]
                      [(update tally kept inc)
                       (if (= :imported kept) (conj fresh (dissoc record :pgn)) fresh)])))
                [{:imported 0 :duplicates 0 :failed 0} []]
                parsed)]
    (when (seq fresh)
      (swap! state (fn [{:keys [records index] :as now}]
                     (-> now
                         (assoc :records (into records fresh)
                                :index (base/index-into index fresh))
                         (dissoc :themes)))))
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
      ;; the PGN text is not held in memory: it is read from its file when a
      ;; game is asked for by id
      (let [file (game-file (:dir @state) id)]
        {:ok (cond-> found (.isFile file) (assoc :pgn (slurp file)))})
      {:error :chess/no-game :id id :problem "the base holds no game with that id"}))

  (game-themes [_] {:ok (themed state)}))

(defn store
  "A base at `dir` (default: ~/.local/share/hive-chess/base). Nothing is read
  until the first call. `opts` may give :read-game, the function a game's PGN
  is read with, (fn [id source text index] {:ok record}|refusal), default
  hive-chess.base/game-record: the seam a test counts PGN reads through."
  ([] (store (default-dir)))
  ([dir] (store dir {}))
  ([dir {:keys [read-game]}]
   (->Store (atom (cond-> {:dir dir} read-game (assoc :read-game read-game))))))

(defn warm!
  "Load the base now, so the first search does not pay for the directory scan."
  [base]
  (loaded (:state base)))
