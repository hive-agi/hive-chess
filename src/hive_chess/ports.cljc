(ns hive-chess.ports
  "The ports of hive-chess. Protocols only, no requires: this namespace loads
  on every host the portable core reaches (JVM, ClojureScript, cljrs, cljw).

  Every method answers a hive-dsl Result ({:ok value} or an error value with
  a keyword :error in the :chess/* family). No method throws for a refusal.

  Shapes named here (Analysis, Line, Position) are the types of the DomainSpec
  generated from modules/chess/proto/chess/v1/chess.proto.")

(defprotocol IEngine
  "One chess engine session. An implementation owns the transport (a UCI
  subprocess on the JVM, a Wasm worker in a browser) and MUST follow the
  :chess/engine machine of the DomainSpec: a command the machine's guard
  refuses in the current phase is answered as an error, never sent."
  (engine-id [this]
    "A stable keyword or string naming the engine, e.g. \"lc0\".")
  (start! [this]
    "Launch and handshake (uci, setoption, isready). Ok value: a map with
    :name, :author and :options as the engine declared them.")
  (analyse! [this request]
    "Search one position and wait for bestmove. request:
      {:fen string            ; the root position, or :startpos
       :moves [uci-move ...]  ; optional, played from :fen
       :multipv pos-int       ; optional, default 1
       :limit {:nodes n | :movetime-ms n | :depth n}}
    Ok value: an Analysis map (:position :engine :lines :bestmove), lines
    ordered by :multipv, each the deepest the engine reported.")
  (stop! [this]
    "Ask a running search to end early. The pending analyse! still returns.")
  (quit! [this]
    "End the session and release the transport. Idempotent."))

(defprotocol IEngineCatalog
  "Where engine launch specs come from: this project's config, or the engine
  list a GUI already keeps (Nibbler's engines.json)."
  (engine-specs [this]
    "Ok value: a vector of {:id :path :args [string] :options {name value}}."))

(defprotocol IBoardView
  "A place a human can look at what the LLM is talking about."
  (view-id [this]
    "A stable keyword naming the view, e.g. :nibbler.")
  (show! [this document]
    "Display a document: {:pgn string} (an annotated game tree) or
    {:fen string}. Ok value: a map describing what was opened."))

(defprotocol IStudies
  "Where studies live between calls: a study is a long-lived session on one
  game (hive-chess.study), plain data an implementation keeps as it is. A
  study outlives the process that opened it."
  (keep-study! [this study]
    "Keep `study` under its :id, replacing what was kept there. Ok value: the
     study.")
  (study-of [this id]
    "Ok value: the study `id`, or a :chess/no-study refusal.")
  (study-list [this]
    "Ok value: a vector of {:id :title :plies :updated}, newest first.")
  (drop-study! [this id]
    "Forget the study `id`. Ok value: {:id id}; idempotent."))

(defprotocol IGameBase
  "A study base of games a model can read: a dump imported once, then searched
  by who played and what was played. The records themselves are plain data of
  hive-chess.base. Implementations own the storage (a directory on the JVM);
  the pure index, explore and find live in hive-chess.base and are called with
  what the implementation loaded."
  (import-games! [this request]
    "Read a PGN file `{:path p}` or PGN text `{:pgn text}` and keep every new
     game once. Ok value: {:imported n :duplicates n :failed n :total n}.")
  (records [this]
    "Ok value: every kept game record, plus the index of them as :index.")
  (explore-position! [this request]
    "What the base played from the position a request names (`:fen` and
     `:moves`, as every position request does). Ok value: hive-chess.base/explore.")
  (find-games! [this request]
    "The games matching `query` (see hive-chess.base/find-games).")
  (game-by-id [this id]
    "Ok value: the record of the game `id`, or a :chess/no-game refusal.")
  (game-themes [this]
    "Ok value: {game-id [occurrence ...]} for every kept game, the occurrences
     being those of hive-chess.themes/game-themes. An implementation finds
     them once per game and keeps them."))
