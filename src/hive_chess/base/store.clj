(ns hive-chess.base.store
  "The game base on disk: one PGN file per game under <dir>/games/, named by a
  hash of what the game is, so importing the same dump twice adds nothing.
  JVM boundary; the parsing and the searching are hive-chess.base's, the files
  hive-chess.base.files'.

  Beside each game a record cache, <dir>/records/<id>.edn, holds the game's
  record without its PGN, so opening a base reads EDN and parses no PGN; a
  game with no usable cache (missing, corrupt, of another key-version, or of
  a PGN file edited since) is parsed once and its cache written.

  The loaded records and their index are held in an atom. After an import,
  finished or not, they are what the directory holds, whoever wrote it: the
  files are listed and only the new and the changed ones are read. Every
  refusal is an error value in the :chess/* family; nothing throws out of a
  public function."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-chess.base :as base]
            [hive-chess.base.files :as files]
            [hive-chess.fen :as fen]
            [hive-chess.ports :as ports]
            [hive-chess.san :as san]
            [hive-chess.themes :as themes])
  (:import (java.io IOException)
           (java.security MessageDigest)))

(defn default-dir
  "Where the base lives when the caller names no directory."
  []
  (str (System/getProperty "user.home") "/.local/share/hive-chess/base"))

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

;; ---------------------------------------------------------------------------
;; The base in memory, kept to what the directory holds

(defn- brought-to
  "The loaded base `now` brought to the game files `on-disk`, [[id stamp] ...]:
  `changed` is the set of those that are new or not as they were loaded, and
  `read` what they hold, [[[id stamp] record-or-nil] ...]. A game keeps its
  place; one whose file is gone or no longer reads is dropped. When games were
  only added, the records and the index grow by them alone. A file that could
  not be read is left out of the :stamps and counts as changed next time."
  [{:keys [records index] :as now} on-disk changed read]
  (let [ids       (fn [listed] (into #{} (map first) listed))
        same      (ids (remove changed on-disk))
        record-of (into {} (map (fn [[[id] record]] [id record])) read)
        known     (into #{} (map :id) records)
        added     (into [] (comp (remove (comp known ffirst)) (keep second)) read)
        grown?    (every? (comp same :id) records)
        kept      (if grown?
                    (or records [])
                    (into [] (keep #(if (same (:id %)) % (record-of (:id %)))) records))
        all       (into kept added)]
    (-> now
        (assoc :records all
               :index (cond
                        (not grown?)                  (base/index all)
                        (or (seq added) (nil? index)) (base/index-into (or index base/empty-index) added)
                        :else                         index)
               :stamps (into (into {} (remove changed) on-disk) (map first) read))
        (dissoc :themes))))

(defn- refresh!
  "Bring the base in `state` to what its directory holds, each game once, and
  answer its records. The game files are listed, and only those that are new
  or not as they were when last read are read; when there are none, nothing
  changes. `fresh`, [[[id stamp] record] ...] in dump order, is what an import
  has just written and need not read back."
  [state fresh]
  (locking state
    (let [{:keys [dir records stamps read-game]} @state
          on-disk (files/games dir)
          changed (into #{} (remove (fn [[id seen]] (= seen (get stamps id)))) on-disk)]
      (when (or (nil? records) (seq changed) (not= (count on-disk) (count stamps)))
        (let [ours   (filterv (comp changed first) fresh)
              others (remove (into #{} (map first) ours) (filter changed on-disk))
              read   (into ours
                           (remove nil?)
                           (pmap #(files/read-listed dir (or read-game base/game-record) %)
                                 others))]
          (swap! state brought-to on-disk changed read)))
      (:records @state))))

(defn- loaded
  "The records of the base, read from its directory the first time."
  [state]
  (or (:records @state)
      (locking state
        (or (:records @state)
            (refresh! state [])))))

(defn- snapshot
  "The loaded base as one value: the :records and the :index of them."
  [state]
  (loaded state)
  (select-keys @state [:records :index]))

;; ---------------------------------------------------------------------------
;; Themes: found once per game, kept beside the games

(defn- themed
  "The occurrences of every loaded game. Only a game the themes file does not
  hold is replayed, the games in parallel. What is found is kept only while
  the records are still those it was found in."
  [state]
  (let [records (loaded state)]
    (or (:themes @state)
        (let [dir   (:dir @state)
              kept  (files/kept-themes dir)
              found (into {}
                          (pmap (fn [record]
                                  [(:id record)
                                   (or (get kept (:id record))
                                       (themes/game-themes record))])
                                records))]
          (locking state
            (when (identical? records (:records @state))
              (when (not= found kept) (files/keep-themes! dir found))
              (swap! state assoc :themes found)))
          found))))

(defn- keep-game!
  "File `record` under the directory of the base unless its game is already
  there. A game written is added to the atom `written` as [[id stamp] record].
  Answers :imported or :duplicates. Imports of one base write one game at a
  time."
  [state written {:keys [id] :as record}]
  (locking state
    (let [dir (:dir @state)]
      (if (files/stamp dir id)
        :duplicates
        (let [seen (files/write-game! dir record)]
          (swap! written conj [[id seen] (dissoc record :pgn)])
          :imported)))))

(defn- import-text
  "Import every game of `text`. Games that do not parse to a legal record are
  counted failed and skipped. The games are read in parallel and kept in dump
  order. Whether the import ends or stops midway, the base in memory is then
  brought to what the directory holds (see refresh!): the games written here,
  and any that another process wrote, without reading the others again."
  [state source text]
  (let [read-game (or (:read-game @state) base/game-record)
        _         (loaded state)
        written   (atom [])
        parsed    (pmap (fn [i game]
                          (let [read (read-game nil source game i)]
                            (if (:error read)
                              read
                              (let [record (:ok read)]
                                (assoc (base/compact record)
                                       :id (game-id record) :pgn (:pgn record))))))
                        (range) (base/split-games text))
        counted   (try
                    (reduce (fn [tally record]
                              (update tally
                                      (if (:error record)
                                        :failed
                                        (keep-game! state written record))
                                      inc))
                            {:imported 0 :duplicates 0 :failed 0}
                            parsed)
                    (finally (refresh! state @written)))]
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
                         (import-text state (:source source) (:ok source))
                         (catch IOException unwritable
                           {:error :chess/base-unwritable :dir dir
                            :problem (ex-message unwritable)}))]
          (if (:error importer) importer {:ok importer})))))

  (records [_] {:ok (snapshot state)})

  (explore-position! [_ {:keys [fen moves]}]
    (let [parsed (fen/parse (or fen :startpos))]
      (if (:error parsed)
        parsed
        (let [played (san/line (:ok parsed) (or moves []))]
          (if (:error played)
            played
            (let [{:keys [records index]} (snapshot state)]
              (base/explore index records
                            (base/position-key (:position (:ok played))))))))))

  (find-games! [_ query] (base/find-games (loaded state) query))

  (game-by-id [_ id]
    ;; the PGN text is not held in memory: it is read from its file when a
    ;; game is asked for by id, so an edited file is read again before that
    (let [dir   (:dir @state)
          held  (fn [] (first (filter #(= id (:id %)) (loaded state))))
          found (when (held)
                  (when (not= (files/stamp dir id) (get (:stamps @state) id))
                    (refresh! state []))
                  (held))]
      (if found
        {:ok (cond-> found (files/stamp dir id) (assoc :pgn (files/pgn dir id)))}
        {:error :chess/no-game :id id :problem "the base holds no game with that id"})))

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
