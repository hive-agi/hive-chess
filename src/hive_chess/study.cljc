(ns hive-chess.study
  "A study: one long-lived session on one game. It holds the game
  (hive-chess.game), the talk about it and the agent session that talk runs
  in, and it offers the verbs a reader or an agent works the game with. Pure
  and portable but for the ports it is handed.

  A study is plain data:
    {:id :title :game game :talk [{:role :text}] :agent-session id :follow? bool}

  The verbs are data too (`verbs`): a name, what it does, the JSON schema of
  its arguments and a function of the study, the arguments and the
  environment. That one table is the `chess session` command, and it is the
  MCP tool catalog an agent is handed (propolis IMcpToolCatalog and
  IMcpToolCaller over one study), so the two cannot drift.

  The environment is what the host wires: {:engine-for :view :studies}. A
  verb that needs a part the host did not wire is refused by name."
  (:require [clojure.string :as str]
            [hive-chess.commentary :as commentary]
            [hive-chess.fen :as fen]
            [hive-chess.game :as game]
            [hive-chess.ports :as ports]
            [hive-chess.san :as san]
            [hive-chess.service :as service]
            [propolis.core.errors :as errors]
            [propolis.mcp.ports :as mcp]))

;; ---------------------------------------------------------------------------
;; The study value

(defn- title-of [headers id]
  (let [white (get headers "White")
        black (get headers "Black")]
    (if (and white black) (str white " - " black) (str "Study " id))))

(defn open
  "A study of the game `spec` names (see hive-chess.game/open), under `id`:
  {:ok study}, or the refusal of the game."
  [id spec]
  (let [opened (game/open (assoc spec :id id))]
    (if (:error opened)
      opened
      {:ok {:id            id
            :title         (or (:title spec) (title-of (:headers spec) id))
            :game          (:ok opened)
            :talk          []
            :agent-session nil
            :follow?       false}})))

(defn state
  "The study as a reader needs it: the game where it stands, and what the
  study itself carries."
  [{:keys [id title game talk follow?]}]
  (assoc (game/describe game)
         :id id
         :title title
         :talk (count talk)
         :on-board follow?))

(defn summary
  "One line of a list of studies."
  [{:keys [id title game talk updated follow?]}]
  (cond-> {:id id :title title :plies (count (:tree game)) :talk (count talk)
           :on-board (boolean follow?)}
    updated (assoc :updated updated)))

;; ---------------------------------------------------------------------------
;; Arguments

(defn- kebab [k] (keyword (str/replace (name k) "_" "-")))

(defn normal
  "Arguments with every map key a kebab-case keyword, to any depth: a JSON
  object arrives with string or snake_case keys."
  [value]
  (cond
    (map? value)        (into {} (map (fn [[k v]] [(kebab k) (normal v)])) value)
    (sequential? value) (mapv normal value)
    :else               value))

(defn- truthy? [v] (or (true? v) (= "true" (str/lower-case (str v)))))

;; ---------------------------------------------------------------------------
;; Verbs

(defn- with-game
  "The answer of a verb that changes the game: the study with it, and the
  state it now stands in (plus `extra`)."
  ([study changed] (with-game study changed nil))
  ([study changed extra]
   (if (:error changed)
     changed
     (let [study (assoc study :game (:ok changed))]
       {:ok {:study study :answer (merge (state study) extra)}}))))

(defn- explained
  "The game with a comment on every mainline move that has none (or on every
  one, with :overwrite), and with the arrows of its threats when :draw."
  [{:keys [start tree] :as game} {:keys [overwrite] arrows :draw}]
  (let [ucis  (:uci (:ok (san/line start (mapv :san tree))))
        notes (commentary/line-notes start ucis)]
    (assoc game :tree
           (vec (map-indexed
                 (fn [index node]
                   (let [found (nth notes index)]
                     (cond-> node
                       (or (truthy? overwrite) (str/blank? (:comment node)))
                       (assoc :comment (:comment found))

                       (and (truthy? arrows)
                            (or (truthy? overwrite) (empty? (:arrows node))))
                       (assoc :arrows (game/threat-arrows (:position found))))))
                 tree)))))

(defn- analysed
  "The engine's lines for the position the study stands on."
  [{:keys [game]} args env]
  (let [engine-for (:engine-for env)
        looked-up  (if engine-for
                     (engine-for (:engine args))
                     {:error :chess/no-engine :problem "no engine is wired to this host"})]
    (if (:error looked-up)
      looked-up
      (service/analyse (:ok looked-up)
                       (merge {:fen   (fen/emit (:start game))
                               :moves (game/sans-to (:tree game) (:cursor game))}
                              (select-keys args [:multipv :nodes :movetime-ms :depth]))))))

(defn- shown
  "Put the study on the board: {:ok answer-of-the-view}, or why not."
  [{:keys [game]} env]
  (if-let [view (:view env)]
    (ports/show! view (game/document game))
    {:error :chess/no-view :problem "no board is wired to this host"}))

(def ^:private place-schema
  {"ply"  {:type "integer" :minimum 0
           :description "A mainline move counted in plies; 0 is the start."}
   "path" {:type "array" :items {:type "integer"}
           :description "Any move of the tree: [i] mainline move i (from 0), [i v j] move j of variation v of it."}})

(def ^:private arrows-schema
  {:type "array"
   :items {:type "object"
           :properties {"from"  {:type "string"}
                        "to"    {:type "string"}
                        "color" {:type "string" :enum ["green" "red" "yellow" "blue"]}}
           :required ["from" "to"]}})

(def verbs
  "Every verb of a study, in the order they are offered."
  [{:name "state"
    :about "Where the study stands: the line, the position, the note on the move, the moves the tree goes on with."
    :schema {}
    :run (fn [study _ _] {:ok {:study study :answer (state study)}})}

   {:name "goto"
    :about "Stand on another move."
    :schema place-schema
    :run (fn [study args _] (with-game study (game/goto (:game study) args)))}

   {:name "back"
    :about "Stand on the move before."
    :schema {}
    :run (fn [study _ _] (with-game study (game/back (:game study))))}

   {:name "forward"
    :about "Stand on the next move of the line."
    :schema {}
    :run (fn [study _ _] (with-game study (game/forward (:game study))))}

   {:name "play"
    :about (str "Move the game itself on from where the study stands, and stand on the last move "
                "(a move the game does not hold there opens a branch). To show the reader a line, "
                "use branch: it leaves the game where it is.")
    :schema {"moves" {:type "array" :items {:type "string"} :description "SAN or UCI."}}
    :required ["moves"]
    :run (fn [study args _] (with-game study (game/play (:game study) (:moves args))))}

   {:name "branch"
    :about "Add a line to the game as a branch, without moving: an alternative to mainline move `at`, or from where the study stands."
    :schema {"at"      {:type "integer" :minimum 1
                        :description "The mainline move the line replaces, in plies from 1."}
             "moves"   {:type "array" :items {:type "string"}}
             "comment" {:type "string" :description "Written on the last move of the line."}}
    :required ["moves"]
    :run (fn [study args _]
           (let [added (game/branch (:game study) args)]
             (with-game study added {:branch (:path added)})))}

   {:name "prune"
    :about "Remove the branch the study stands in."
    :schema {}
    :run (fn [study _ _] (with-game study (game/prune (:game study))))}

   {:name "note"
    :about "Write on the move the study stands on: a comment, a mark, arrows. An empty value clears it."
    :schema {"comment" {:type "string"}
             "mark"    {:type "string" :enum ["!" "?" "!!" "??" "!?" "?!" ""]}
             "arrows"  arrows-schema}
    :run (fn [study args _]
           (with-game study (game/note (:game study)
                                       (select-keys args [:comment :mark :arrows]))))}

   {:name "threats"
    :about "What each side threatens where the study stands, read off the board. With draw, the arrows are put on the move."
    :schema {"draw" {:type "boolean"}}
    :run (fn [study args _]
           (let [position (game/position (:game study))
                 found    (commentary/position-notes position)
                 arrows   (game/threat-arrows position)
                 answer   (assoc found :arrows arrows)]
             (if (truthy? (:draw args))
               (with-game study (game/note (:game study) {:arrows arrows}) answer)
               {:ok {:study study :answer answer}})))}

   {:name "explain"
    :about "Comment every mainline move that has no comment with what it did and the threats; with draw, the arrows of the threats too."
    :schema {"draw"      {:type "boolean"}
             "overwrite" {:type "boolean" :description "Replace the comments already there."}}
    :run (fn [study args _]
           (with-game study {:ok (explained (:game study) args)}
             {:commented (count (:tree (:game study)))}))}

   {:name "analyse"
    :about "Ask the engine about the position the study stands on."
    :schema {"multipv"     {:type "integer" :minimum 1}
             "nodes"       {:type "integer" :minimum 1}
             "movetime_ms" {:type "integer" :minimum 1}
             "depth"       {:type "integer" :minimum 1}
             "engine"      {:type "string"}}
    :run (fn [study args env]
           (let [answer (analysed study args env)]
             (if (:error answer) answer {:ok {:study study :answer (:ok answer)}})))}

   {:name "pgn"
    :about "The study as PGN, branches and notes included."
    :schema {}
    :run (fn [study _ _] {:ok {:study study :answer {:pgn (game/pgn (:game study))}}})}

   {:name "show"
    :about "Put the study on the board, and keep the board following it."
    :schema {}
    :run (fn [study _ env]
           (let [answer (shown study env)]
             (if (:error answer)
               answer
               {:ok {:study (assoc study :follow? true) :answer (:ok answer)}})))}])

(def ^:private by-name (into {} (map (juxt :name identity)) verbs))

(def verb-names (mapv :name verbs))

(def ^:private quiet
  "The verbs that leave the game as it was: the board has nothing new to show."
  #{"state" "threats" "analyse" "pgn" "show"})

(defn act
  "Run one verb on a study: {:ok {:study study :answer answer}}, or a refusal.
  A study the board follows is shown again after a verb that changed it; the
  board's answer travels under :board."
  [study verb args env]
  (if-let [found (get by-name (str verb))]
    (let [args (normal (or args {}))
          done ((:run found) study args env)]
      (if (or (:error done)
              (not (:follow? (:study (:ok done))))
              (and (contains? quiet (:name found)) (not (truthy? (:draw args)))))
        done
        (let [board (shown (:study (:ok done)) env)]
          (assoc-in done [:ok :answer :board]
                    (if (:error board) (name (:error board)) (:ok board))))))
    {:error :chess/unknown-verb :verb verb :known verb-names
     :problem "expected one of the verbs of a study"}))

(defn act!
  "Run one verb on the study `id` of `studies` and keep what it left:
  {:ok answer}, or a refusal."
  [studies id verb args env]
  (let [found (ports/study-of studies id)]
    (if (:error found)
      found
      (let [done (act (:ok found) verb args env)]
        (if (:error done)
          done
          (let [kept (ports/keep-study! studies (:study (:ok done)))]
            (if (:error kept) kept {:ok (:answer (:ok done))})))))))

;; ---------------------------------------------------------------------------
;; The verbs as the MCP tool catalog of one study

(defn- tool [{:keys [name about schema required]}]
  {:name        name
   :description about
   :inputSchema (cond-> {:type "object" :properties schema}
                  (seq required) (assoc :required required))})

(defrecord StudyTools [studies id env]
  mcp/IMcpToolCatalog
  (list-tools [_ _] {:tools (mapv tool verbs)})

  mcp/IMcpToolCaller
  (call-tool [_ req]
    (if (contains? by-name (str (:name req)))
      (let [answer (act! studies id (:name req) (:arguments req) env)]
        (if (:error answer)
          {:content [{:type "text"
                      :text (str (namespace (:error answer)) "/" (name (:error answer))
                                 ": " (:problem answer)
                                 (when (seq (:legal answer))
                                   (str " legal: " (str/join " " (:legal answer)))))}]
           :isError true}
          {:content [{:type "text" :text (pr-str (:ok answer))}]
           :structuredContent (:ok answer)}))
      (errors/error :jsonrpc/invalid-params
                    {:message (str "unknown tool " (pr-str (:name req)))}))))

(defn tools
  "The tool catalog of the study `id`: its verbs behind the MCP ports of
  propolis, for an agent that is handed tools as a catalog."
  [studies id env]
  (->StudyTools studies id env))
