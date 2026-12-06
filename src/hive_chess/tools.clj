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
  ["analyse" "position" "line" "annotate" "show" "engines"])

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
  "The part of a request that names a position, shared by every command."
  [p]
  (cond-> {}
    (:fen p) (assoc :fen (:fen p))
    (:moves p) (assoc :moves (vec (:moves p)))))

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
   and the ply (`at`) the board should stand on.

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
    (->int (:at p)) (assoc :at (->int (:at p)))))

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

(defn- run-command
  [ctx command p]
  (case command
    "position" (render (service/position (position-request p)))

    "line" (render (service/line (position-request p)))

    "annotate" (render (service/annotate (annotated-request p)))

    "show" (render (service/show (:view ctx) (annotated-request p)))

    "engines" (render (service/engines (:catalog ctx)))

    "analyse" (with-engine ctx (:engine p)
                (fn [engine]
                  (render (service/analyse engine (merge (position-request p)
                                                         (limit-request p))))))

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
        "lines with eval, best first), position (FEN, diagram, legal moves, result), line "
        "(check moves and see where they lead), annotate (marks, comments and variations "
        "as PGN), show (put the annotated game on the user's Nibbler board; the open "
        "window changes in place, and `at` picks the ply it stands on, so call show again "
        "with another `at` to walk the user through the game), engines (list engines). "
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
                           :description "Moves played from fen, in SAN or UCI."}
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
                        :description "show: the ply the board stands on. 0 is the start, 1 is after White's first move. Default: the end."}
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
                             :description "A game comment, before the first move."}}
                 :required ["command"]}
   ;; Not read-only: show writes a PGN file and changes or opens a window.
   :annotations {:readOnlyHint false :destructiveHint false
                 :idempotentHint true :openWorldHint true}
   :handler (fn [params] (handler ctx params))})
