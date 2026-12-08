(ns hive-chess.tools
  "FACADE. The one MCP tool, `chess`.

   One tool and not six because the six commands are a single vocabulary over
   one request shape: a position, the moves played from it, and what to do
   with it. Splitting them would repeat the whole position schema six times as
   a permanent tax on every client that mounts this addon.

   This namespace is wiring only. Every decision about chess lives in
   hive-chess.service, which stays portable and takes the engine and the view
   as arguments; the handler receives both through `ctx` so a test can hand it
   doubles."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-chess.service :as service]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def commands
  "Every command this tool accepts, in the order they are offered."
  ["analyse" "position" "line" "threats" "explain" "annotate" "show" "engines"
   "import" "games" "explore" "themes" "study" "survey"])

;; =============================================================================
;; Rendering
;; =============================================================================

(defn- text
  [s]
  {:content [{:type "text" :text (if (string? s) s (json/write-str s))}]})

(defn- qualified
  "A `:chess/*` error keyword as `chess/illegal-san`, without the colon.

   The keyword is the stable handle an agent branches on; the colon of the
   printed form is noise in a text line that begins with it."
  [error]
  (str (namespace error) "/" (name error)))

(defn- failure
  "An error value as an MCP error result.

   The reason keyword comes first so that the first token of the text is a
   machine-readable handle, then the problem, then the rest of the refusal as
   JSON (which move, at which ply, what was played before it), then what was
   legal: a model that was refused an illegal move can see which one it was
   and retry from the legal list without another call."
  [refusal]
  (let [{:keys [error problem legal]} refusal
        detail (dissoc refusal :error :problem :legal)]
    {:isError true
     :content [{:type "text"
                :text (str (qualified error) ": " problem
                           (when (seq detail)
                             (str "\n" (json/write-str detail :escape-slash false)))
                           (when (seq legal) (str "\nlegal: " (str/join " " legal))))}]}))

(defn- render
  "An ok value as JSON text, or an error value as an error result."
  [answer]
  (if (:error answer)
    (failure answer)
    (text (:ok answer))))

;; =============================================================================
;; Argument normalization
;; =============================================================================

(defn- kebab
  "`image_index` and \"image-index\" both become :image-index."
  [k]
  (keyword (str/replace (name k) "_" "-")))

(defn params->map
  "A JSON params object to the kebab-case keyword map the service wants.

   Accepts string or keyword keys in either spelling: a client that read the
   wire contract sends snake_case, one that read a description sends
   kebab-case, and punishing either would be a puzzle."
  [params]
  (into {} (map (fn [[k v]] [(kebab k) v])) (or params {})))

(defn- ->int [v]
  (cond
    (nil? v) nil
    (integer? v) v
    (string? v) (parse-long (str/trim v))
    :else nil))

(defn- truthy?
  "A JSON flag: true, or the text \"true\" a client that sends strings writes."
  [v]
  (or (true? v) (= "true" (some-> v str str/trim str/lower-case))))

(defn- variations [vs]
  (mapv (fn [v] (select-keys (params->map v) [:moves :comment])) (or vs [])))

(defn- annotation
  "One annotation object, with its string keys made keywords.

   The service takes {:at n :mark m :comment c :variations [...]}; JSON hands
   the keys as strings and `at` as a number or a numeric string."
  [a]
  (let [m (params->map a)]
    (cond-> (select-keys m [:mark :comment])
      (some? (:at m)) (assoc :at (->int (:at m)))
      (seq (:variations m)) (assoc :variations (variations (:variations m))))))

(defn- position-request
  "The part of a request that names a position, shared by every command. A
   `game` names the position instead: that game's mainline."
  [p]
  (cond-> {}
    (:fen p) (assoc :fen (:fen p))
    (:moves p) (assoc :moves (vec (:moves p)))
    (:game p) (assoc :game (:game p))))

(defn- base-request
  "A request for the game base: the position (or the game id) plus the search
   filters of games and explore."
  [p]
  (cond-> (position-request p)
    (:path p) (assoc :path (:path p))
    (:pgn p) (assoc :pgn (:pgn p))
    (:player p) (assoc :player (:player p))
    (:white p) (assoc :white (:white p))
    (:black p) (assoc :black (:black p))
    (:event p) (assoc :event (:event p))
    (:result p) (assoc :result (:result p))
    (:year p) (assoc :year (->int (:year p)))
    (seq (:opening-sans p)) (assoc :opening-sans (vec (:opening-sans p)))
    (:theme p) (assoc :theme (:theme p))
    (:side p) (assoc :side (:side p))
    (truthy? (:won p)) (assoc :won true)
    (->int (:limit p)) (assoc :limit (->int (:limit p)))
    (->int (:at p)) (assoc :at (->int (:at p)))))

(defn- limit-request
  "The search limit, one of nodes, movetime-ms or depth."
  [p]
  (cond-> {}
    (->int (:nodes p)) (assoc :nodes (->int (:nodes p)))
    (->int (:movetime-ms p)) (assoc :movetime-ms (->int (:movetime-ms p)))
    (->int (:depth p)) (assoc :depth (->int (:depth p)))
    (->int (:multipv p)) (assoc :multipv (->int (:multipv p)))))

(defn- annotated-request
  "The full request of annotate, and of show which is annotate plus a window
   and the ply (`at`) the board should stand on. A `game` names the moves.

   PGN tag names are strings (\"White\", \"Result\"). A host hands the headers
   object with keyword keys, and a keyword printed into a tag pair comes out
   as `[:White ...]` beside an untouched `[White \"?\"]`, so the names are made
   strings here."
  [p]
  (cond-> (position-request p)
    (seq (:annotations p)) (assoc :annotations (mapv annotation (:annotations p)))
    (:headers p) (assoc :headers (into {} (map (fn [[k v]] [(name k) (str v)]))
                                       (:headers p)))
    (:comment p) (assoc :comment (:comment p))
    (->int (:at p)) (assoc :at (->int (:at p)))
    (truthy? (:explain p)) (assoc :explain true)))

;; =============================================================================
;; Dispatch
;; =============================================================================

(defn- unknown-command
  [command]
  {:isError true
   :content [{:type "text"
              :text (str "Unknown command " (pr-str command) ". One of: "
                         (str/join ", " commands) ".")}]})

(defn- with-engine
  "Run `f` on the engine `id` names, or answer why there is none."
  [ctx id f]
  (let [looked-up ((:engine-for ctx) id)]
    (if (:error looked-up)
      (failure looked-up)
      (f (:ok looked-up)))))

(defn- with-engine-when-limited
  "Run `f` on the engine when the request says how hard to search (nodes,
   movetime-ms or depth), else on nil. Explaining a game is free without an
   engine and costs one search per move with one, so the engine is started
   only for a caller that asked for it."
  [ctx p f]
  (if (seq (dissoc (limit-request p) :multipv))
    (with-engine ctx (:engine p) f)
    (f nil)))

(defn- based
  "A request with the ctx's base under :base, which is how the service reads a
   `game` id. Without a base the key is absent and a `game` is ignored."
  [ctx request]
  (cond-> request (:base ctx) (assoc :base (:base ctx))))

(defn- with-base
  "Run `f` on the ctx's base, or answer that there is none."
  [ctx f]
  (if-let [base (:base ctx)]
    (f base)
    (failure {:error :chess/no-base
              :problem "the addon was mounted without a game base"})))

(defn- run-command
  [ctx command p]
  (case command
    "position" (render (service/position (based ctx (position-request p))))

    "line" (render (service/line (based ctx (position-request p))))

    "annotate" (render (service/annotate (based ctx (annotated-request p))))

    "threats" (render (service/threats (based ctx (position-request p))))

    "explain" (with-engine-when-limited
                ctx p
                (fn [engine]
                  (render (service/explain engine
                                           (based ctx (merge (annotated-request p)
                                                             (limit-request p)))))))

    "show" (with-engine-when-limited
             ctx (if (truthy? (:explain p)) p {})
             (fn [engine]
               (render (service/show (:view ctx) engine
                                     (based ctx (merge (annotated-request p)
                                                       (limit-request p)))))))

    "themes" (with-base ctx #(render (service/themes % (base-request p))))

    "study" (with-base ctx #(render (service/study % (base-request p))))

    "survey" (with-base ctx #(render (service/survey % (base-request p))))

    "engines" (render (service/engines (:catalog ctx)))

    "import" (with-base ctx #(render (service/import-games % (base-request p))))

    "games" (with-base ctx #(render (service/find-games % (base-request p))))

    "explore" (with-base ctx #(render (service/explore % (base-request p))))

    "analyse" (with-engine ctx (:engine p)
                (fn [engine]
                  (render (service/analyse engine
                                           (based ctx (merge (position-request p)
                                                             (limit-request p)))))))

    (unknown-command command)))

(defn handler
  "The tool handler. Never throws: an unexpected exception is reported as
   chess/internal, so a client always gets an answer it can read."
  [ctx params]
  (try
    (let [p       (params->map params)
          command (some-> (get p :command) str str/trim not-empty)]
      (if command
        (run-command ctx command p)
        (unknown-command nil)))
    (catch Exception why-the-command-failed
      (failure {:error :chess/internal
                :problem (ex-message why-the-command-failed)}))))

;; =============================================================================
;; The tool
;; =============================================================================

(defn tool-def
  "The `chess` tool, closed over `ctx`
   ({:engine-for (fn [id] -> {:ok engine} | error) :view IBoardView
     :catalog IEngineCatalog})."
  [ctx]
  {:name "chess"
   :description
   (str "Chess on a real engine. The engine calculates, you explain: analyse a position "
        "before you judge it and never invent an evaluation. Commands: analyse (engine "
        "lines, best first), position (FEN, diagram, legal moves), line (check moves), "
        "threats (mates, winning captures, forks, pins), explain (a comment and the "
        "threats for every move; a search limit adds engine evals and marks), annotate "
        "(marks, comments, variations as PGN), show (put the game on the user's Nibbler "
        "board; `at` picks the ply, `explain` comments every move), engines, import "
        "(keep a PGN dump in the base), games (find by player, event, result, year, "
        "opening), explore (what the base played from a position), themes (themes of "
        "the base, counted), study (games showing a `theme`, and where), survey (what a "
        "set of games shares against the base: piece squares, moves, themes). "
        "A `game` id stands in for `moves`. "
        "Name the position with fen and moves; moves are SAN or UCI. A refusal names the "
        "problem and the legal moves.")
   :inputSchema {:type "object"
                 :additionalProperties false
                 :properties
                 {"command" {:type "string" :enum commands
                             :description "What to do. Required."}
                  "fen" {:type "string"
                         :description "The position in FEN. Default: the initial position."}
                  "moves" {:type "array" :items {:type "string"}
                           :description "Moves played from fen, in SAN or UCI. study and survey: with fen, a position the games must have passed through, by any move order."}
                  "multipv" {:type "integer" :minimum 1
                             :description "How many lines the engine reports. Default 1."}
                  "nodes" {:type "integer" :minimum 1
                           :description "Search limit: nodes per line."}
                  "movetime_ms" {:type "integer" :minimum 1
                                 :description "Search limit: milliseconds."}
                  "depth" {:type "integer" :minimum 1
                           :description "Search limit: plies."}
                  "engine" {:type "string"
                            :description "Engine id. Default: the configured engine."}
                  "at" {:type "integer" :minimum 0
                        :description "show: the ply the board stands on. 0 is the start, 1 is after White's first move. Default: the end. survey: the ply at which the pieces are counted. Default 24."}
                  "annotations" {:type "array"
                                 :items {:type "object"
                                         :properties
                                         {"at" {:type "integer" :minimum 1
                                                :description "Which mainline move, counted in plies from 1 (White's first move is 1, Black's first is 2)."}
                                          "mark" {:type "string" :enum ["!" "?" "!!" "??" "!?" "?!"]
                                                  :description "NAG mark."}
                                          "comment" {:type "string"}
                                          "variations" {:type "array"
                                                        :items {:type "object"
                                                                :properties
                                                                {"moves" {:type "array" :items {:type "string"}}
                                                                 "comment" {:type "string"}}
                                                                :required ["moves"]}}}
                                         :required ["at"]}
                                 :description "Annotations for annotate and show."}
                  "headers" {:type "object"
                             :description "PGN tag pairs, e.g. White, Black, Event."}
                  "comment" {:type "string"
                             :description "A game comment, before the first move."}
                  "game" {:type "string"
                          :description "A game id of the base, played as the moves of show, line, annotate and analyse; at still picks the ply. Its start position and mainline are used; any moves given are played on from there."}
                  "path" {:type "string"
                          :description "import: the PGN file to read."}
                  "pgn" {:type "string"
                         :description "import: PGN text, instead of path."}
                  "player" {:type "string"
                            :description "games: a player name, as White or as Black, matched as a case-insensitive substring."}
                  "white" {:type "string"
                           :description "games: the White player's name, a case-insensitive substring."}
                  "black" {:type "string"
                           :description "games: the Black player's name, a case-insensitive substring."}
                  "event" {:type "string"
                           :description "games: an event name, a case-insensitive substring."}
                  "result" {:type "string" :enum ["1-0" "0-1" "1/2-1/2" "*"]
                            :description "games: the exact result."}
                  "year" {:type "integer"
                          :description "games: the year of the game's date."}
                  "opening-sans" {:type "array" :items {:type "string"}
                                  :description "games: the first moves of the game, in SAN. `moves` also sets them, read as SAN or UCI."}
                  "explain" {:type "boolean"
                             :description "show: comment every move with what it did and the threats, under your own annotations. With nodes, movetime_ms or depth the engine's evaluation is added."}
                  "theme" {:type "string"
                           :description "study: the theme to pick games by (fork, pin, skewer, discovered-check, double-check, sacrifice, queen-sacrifice, checkmate, back-rank-mate, smothered-mate, promotion, underpromotion, en-passant, opposite-castling, pawn-endgame, rook-endgame, queen-endgame, bishop-endgame, opposite-bishops-endgame, knight-endgame, bishop-vs-knight-endgame, rook-vs-minor-endgame, queen-vs-rook-endgame). survey: only the games that show it."}
                  "side" {:type "string" :enum ["white" "black"]
                          :description "study: the side the theme belongs to."}
                  "won" {:type "boolean"
                         :description "study: only the occurrences of the side that won the game."}
                  "limit" {:type "integer" :minimum 1
                           :description "study: how many occurrences to answer with. Default 30."}}
                 :required ["command"]}
   ;; Not read-only: show writes a PGN file and changes or opens a window.
   :annotations {:readOnlyHint false :destructiveHint false
                 :idempotentHint true :openWorldHint true}
   :handler (fn [params] (handler ctx params))})
