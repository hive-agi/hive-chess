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
            [hive-chess.ports :as ports]
            [hive-chess.view.control :as control])
  (:import (java.io File IOException)
           (java.lang ProcessBuilder$Redirect)
           (java.util List)))

(defn launch-detached!
  "The default launch!: start `argv` with its output discarded and do not
  wait for it. The child gets /dev/null as its input, so it never holds the
  reader of the process that started it. `env` (a map of name to value) is
  added to the child's environment: that is how the Nibbler fork is told
  where to open its control socket."
  ([argv] (launch-detached! argv {}))
  ([argv env]
   (let [builder (ProcessBuilder. ^List (vec (map str argv)))]
     (doseq [[k v] env]
       (.put (.environment builder) (str k) (str v)))
     (.redirectInput builder (ProcessBuilder$Redirect/from (io/file "/dev/null")))
     (.redirectOutput builder ProcessBuilder$Redirect/DISCARD)
     (.redirectError builder ProcessBuilder$Redirect/DISCARD)
     {:ok {:pid (.pid (.start builder))}})))

(def defaults
  "Where the view looks and what it runs when the caller says nothing.
  :launch! is absent on purpose: `nibbler` builds the default one, which
  needs the control socket path. The socket path is the fork's own default,
  so a window the user started by hand is found and driven too."
  {:engines-file   (str (System/getProperty "user.home")
                        "/.config/Nibbler/engines.json")
   :command        ["nibbler"]
   :out-dir        (str (System/getProperty "user.home")
                        "/.local/share/hive-chess/pgn")
   :control-socket (str (or (System/getenv "XDG_RUNTIME_DIR")
                            (System/getProperty "java.io.tmpdir"))
                        "/nibbler-control.sock")
   :window-wait-ms 15000})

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
  "Write `pgn` to `file`, creating the out directory first. {:ok file} or a
  refusal naming the directory, so a show! can say where it could not write."
  [out-dir file pgn]
  (let [dir (io/file out-dir)]
    (if-not (or (.isDirectory dir) (.mkdirs dir))
      {:error :chess/view-unwritable :out-dir out-dir
       :problem "the output directory could not be created"}
      (try
        (spit file pgn)
        {:ok file}
        (catch IOException io-failure
          {:error :chess/view-unwritable :out-dir out-dir
           :file (str file) :problem (ex-message io-failure)})))))

(defn- load-args
  "The arguments of the fork's load_pgn: the PGN, the ply to stand on (-1
  leaves the board where Nibbler puts it) and, when there are comments, a JSON
  object of ply to text for the fork's comment box."
  [pgn at comments]
  (cond-> [pgn (or at -1)]
    (seq comments) (conj (json/write-str (into {} (map (fn [[ply text]] [(str ply) (str text)]))
                                               comments)))))

(defn- study-args
  "The arguments of load_pgn for a document that carries what a study adds:
  :notes ({place {:text :arrows}}, for any move of the tree, branches
  included), :cursor (the place to stand on) and :say (text for the comment
  box once the game is loaded). They travel as one JSON object in a fourth
  argument, after the comments (an empty object when there are none); a fork
  that knows only three arguments drops it and shows the mainline as before.
  Without any of the three this is `load-args`."
  [{:keys [pgn at comments notes cursor say refs]}]
  (if (or (seq notes) cursor say)
    (conj (if (seq comments) (load-args pgn at comments) [pgn (or at -1) "{}"])
          (json/write-str (cond-> {}
                            (seq notes) (assoc :notes notes)
                            cursor      (assoc :cursor cursor)
                            say         (assoc :say (str say))
                            (seq refs)  (assoc :refs refs))))
    (load-args pgn at comments)))

(defn- open-window
  "Start the program on `file`. When the program is the fork, wait for its
  control socket and load the game there, at the asked ply and with its
  comments. The game is loaded again over the socket, and not just moved to
  the ply, because Nibbler reads the file of its command line asynchronously:
  a bare goto would run before that load and be undone by it. A stock Nibbler
  never opens the socket, and then the game stays where Nibbler put it."
  [{:keys [command launch! control-socket window-wait-ms]} file {:keys [at] :as document}]
  (let [argv    (conj (vec command) (str file))
        started (try
                  (launch! argv)
                  (catch Exception launch-failure
                    {:error :chess/view-launch-failed :command argv
                     :file (str file)
                     :problem (ex-message launch-failure)}))]
    (if (:error started)
      started
      (let [placed? (and (or at (some seq (map document [:comments :notes]))
                             (:cursor document) (:say document))
                         control-socket
                         (control/await-window control-socket window-wait-ms)
                         (:ok (control/call! control-socket "load_pgn"
                                             (study-args document))))]
        {:ok (cond-> {:view :nibbler :file (str file) :window :opened}
               at (assoc :at at :placed (boolean placed?)))}))))

(defn- show-pgn
  "The body of show!: a document of {:pgn text :at ply :comments {ply text}}
  put on the board.

  The PGN is always written to a file, so there is a record of what was
  shown. Then the window that is already open takes it over the control
  socket of the Nibbler fork (the board changes in place, at ply :at, and the
  fork shows the comment of the move on the board); when no window answers
  there, one is opened on the file."
  [{:keys [out-dir stamp control-socket] :as opts} document]
  (let [pgn (:pgn document)
        at  (:at document)]
    (cond
      (not (string? pgn))
      {:error :chess/no-document :document (vec (keys document))
       :problem "the view needs a document of {:pgn text}"}

      (str/blank? pgn)
      {:error :chess/no-document :document [:pgn]
       :problem "the PGN is empty"}

      :else
      (let [file    (pgn-file stamp out-dir)
            written (write-pgn out-dir file pgn)]
        (if (:error written)
          written
          (let [sent (when control-socket
                       (control/call! control-socket "load_pgn" (study-args document)))]
            (if (:ok sent)
              {:ok (cond-> {:view :nibbler :file (str file) :window :updated}
                     at (assoc :at at :placed true))}
              (open-window opts file document))))))))

(defrecord Nibbler [opts]
  ports/IEngineCatalog
  (engine-specs [_] (specs (:engines-file opts)))
  ports/IBoardView
  (view-id [_] :nibbler)
  (show! [_ document] (show-pgn opts document)))

(defn nibbler
  "Nibbler behind both ports. opts, all optional:
    :engines-file    the JSON engine list to read (default ~/.config/Nibbler/engines.json)
    :command         the argv prefix of the program (default [\"nibbler\"])
    :out-dir         where PGNs are written (default ~/.local/share/hive-chess/pgn)
    :control-socket  where the Nibbler fork listens (default
                     $XDG_RUNTIME_DIR/hive-chess-nibbler.sock); nil turns the
                     live board off and every show opens a window
    :window-wait-ms  how long a show waits for a window it just opened
    :launch!         a function of one argv, called with `:command` plus the
                     file; the default starts it detached and tells it the
                     control socket through NIBBLER_CONTROL_SOCKET
  A caller that brings its own :launch! owns the window, so it gets no control
  socket unless it names one: a test double must never reach a real window.
  The catalog is read on every call, so an engine added in Nibbler is seen
  without a restart. Nothing is launched until show!."
  ([] (nibbler {}))
  ([opts]
   (let [base   (cond-> defaults (:launch! opts) (dissoc :control-socket))
         merged (merge base {:stamp (atom 0)} opts)
         socket (:control-socket merged)
         env    (if socket {"NIBBLER_CONTROL_SOCKET" socket} {})]
     (->Nibbler (cond-> merged
                  (not (:launch! merged))
                  (assoc :launch! (fn [argv] (launch-detached! argv env))))))))
