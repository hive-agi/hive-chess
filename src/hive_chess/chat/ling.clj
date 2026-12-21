(ns hive-chess.chat.ling
  "A hive ling behind the ACP ports of propolis: the agent a study talks to
  when the host is hive-mcp. JVM boundary.

  The host is never required. Its two entry points, the `agent` tool and the
  `transcript` tool, are resolved through hive-addon.host at call time, so
  this namespace loads where there is no host and answers a refusal there.

  One ACP session is one conversation that lasts. A turn is one headless ling:
  the first is spawned with the prompt as its task, every later one resumes
  the chat-point run of the turn before it, so the ling remembers what was
  said. A turn ends when the host no longer lists the ling; its answer is the
  final text of its transcript, handed to the client as one
  agent_message_chunk. The run ids of a session are kept in a file beside the
  studies, so a conversation survives a restart of the host.

  The ling works the study through the host's `chess` tool, which it has only
  when the hive.chess addon is mounted there."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-addon.host :as host]
            [hive-chess.chat :as chat]
            [propolis.acp.v1.ports :as acp]
            [propolis.core.errors :as errors])
  (:import (java.io IOException)
           (java.util UUID)))

(def agent-tool-symbol 'hive-mcp.tools.consolidated.agent/handle-agent)

(def transcript-tool-symbol 'hive-mcp.tools.consolidated.transcript/handle-transcript)

(host/defsoft agent-tool agent-tool-symbol
  :doc "The host's `agent` tool: spawn, status and kill of a ling.")

(host/defsoft transcript-tool transcript-tool-symbol
  :doc "The host's `transcript` tool: the report of a ling's run.")

(defn available?
  "True when the host this adapter drives is loaded."
  []
  (host/available? agent-tool-symbol))

(def runtime-guard
  "What every prompt to a ling carries about the shared runtime."
  (str "Guard: port 7910 is the operator-managed Hive MCP nREPL. Never signal, stop, "
       "restart or replace that process or its listener."))

(def defaults
  {:spawn-mode "hive-agent"   ; the backend that records chat points, which a resume needs
   :tier       "cheap"
   :turns      40
   :timeout-ms 600000
   :poll-ms    1500
   ;; The host refuses a ling without a parent. A study's chat is not called
   ;; from any coordinator window, so its lings hang under a lane of their own;
   ;; the host makes the coordinator:<session> row on the first spawn.
   :parent     "coordinator:hive-chess"})

;; ---------------------------------------------------------------------------
;; What the host answers

(defn- answered
  "An MCP result of a host tool as {:ok map}, or {:error text}. A text that is
  not a JSON object is kept under :text; an absent host is an error.

  hive-mcp's consolidated tools answer one content item, {:type \"text\" :text
  ... :isError ...}, and the MCP layer wraps it in :content only on the wire.
  Called in process, the item comes bare, so both shapes are read."
  [result]
  (let [text (if (string? (:text result))
               (:text result)
               (get-in result [:content 0 :text]))]
    (cond
      (not (string? text)) {:error "the host did not answer (is hive-mcp loaded?)"}
      (:isError result)    {:error text}
      :else
      (let [read (try
                   (json/read-str text :key-fn keyword)
                   (catch Exception not-json
                     (when not-json nil)))]
        {:ok (if (map? read) read {:text text})}))))

(defn- gone?
  "True when the host no longer lists the ling: its run has ended."
  [status]
  (let [said (str (:error status) (:text (:ok status)))]
    (str/includes? (str/lower-case said) "not found")))

;; ---------------------------------------------------------------------------
;; The sessions, kept on disk

(defn- sessions-file [dir] (io/file (io/file dir) "agent-sessions.edn"))

(defn- read-sessions
  "The sessions on disk, {session-id {:study :turn :run}}; empty when there
  are none or the file does not read."
  [dir]
  (let [file (sessions-file dir)]
    (if (.isFile file)
      (try
        (let [read (edn/read-string (slurp file))]
          (if (map? read) read {}))
        (catch Exception unreadable-sessions
          (if unreadable-sessions {} {})))
      {})))

(defn- keep-sessions!
  "Write the sessions under `dir`. A directory that cannot be written costs a
  conversation its memory across a restart and nothing else."
  [dir sessions]
  (try
    (let [file (sessions-file dir)]
      (io/make-parents file)
      (spit file (pr-str sessions)))
    (catch IOException unwritable-sessions
      (when unwritable-sessions nil))))

;; ---------------------------------------------------------------------------
;; One turn

(defn- spawn-params
  "The arguments of `agent spawn` for one turn: a fresh ling with the prompt
  as its task, or one that resumes the run of the turn before."
  [{:keys [cwd model tier presets turns spawn-mode parent]} ling run resumed text]
  (cond-> {:command     "spawn"
           :type        "ling"
           :name        ling
           :cwd         cwd
           :spawn_mode  spawn-mode
           :chat_run_id run
           :turn_budget {:initial turns}}
    parent        (assoc :parent parent)
    resumed       (assoc :resume {:run_id resumed :prompt text})
    (not resumed) (assoc :task text)
    model         (assoc :model model)
    (and tier (not model)) (assoc :tier tier)
    (seq presets) (assoc :presets (vec presets))))

(defn- finished
  "Wait until the host no longer lists the ling, at most :timeout-ms. True
  when it ended, false when the time ran out."
  [{:keys [agent! timeout-ms poll-ms sleep!]} ling]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond
        (gone? (answered (agent! {:command "status" :agent_id ling}))) true
        (> (System/currentTimeMillis) deadline)                        false
        :else (do (sleep! poll-ms) (recur))))))

(defn- turn
  "Run one turn as a ling: {:ok final-text}, or {:error text}."
  [{:keys [agent! transcript!] :as opts} ling run resumed text]
  (let [spawned (answered (agent! (spawn-params opts ling run resumed text)))]
    (cond
      (:error spawned)
      spawned

      (false? (:success (:ok spawned)))
      {:error (str "the host did not spawn a ling: " (pr-str (:ok spawned)))}

      (not (finished opts ling))
      (do (agent! {:command "kill" :agent_id ling})
          {:error "the ling did not finish in time and was stopped"})

      :else
      (let [report (answered (transcript! {:command "report" :agent_id ling}))
            said   (:final-text (:ok report))]
        (cond
          (:error report)     report
          (str/blank? said)   {:error "the ling ended without an answer"}
          :else               {:ok said})))))

;; ---------------------------------------------------------------------------
;; The agent

(defn- prompt-text [req]
  (str/join "\n" (keep :text (:prompt req))))

(defrecord LingAgent [opts sessions]
  acp/IAcpSessions
  (new-session [_ req]
    (let [study (get (:_meta req) chat/study-key)
          id    (str "chess-" (or study "study") "-" (subs (str (UUID/randomUUID)) 0 8))]
      (swap! sessions assoc id {:study study :turn 0 :run nil})
      (keep-sessions! (:dir opts) @sessions)
      {:sessionId id}))

  acp/IAcpSessionDirectory
  (session-exists? [_ session-id] (contains? @sessions session-id))

  acp/IAcpPrompter
  (prompt [_ req emit!]
    (let [id      (:sessionId req)
          session (get @sessions id)]
      (if (nil? session)
        (errors/error :acp/resource-not-found {:message (str "no session " id)})
        (let [n      (inc (:turn session))
              ling   (str id "-" n)
              run    (str (UUID/randomUUID))
              _      (swap! sessions assoc-in [id :ling] ling)
              answer (turn opts ling run (:run session)
                           (str (prompt-text req) "\n\n" runtime-guard))]
          (swap! sessions update id dissoc :ling)
          (if (:error answer)
            (errors/error :jsonrpc/internal-error {:message (:error answer)})
            (do (swap! sessions update id assoc :turn n :run run)
                (keep-sessions! (:dir opts) @sessions)
                (emit! {:sessionId id
                        :update    {:sessionUpdate "agent_message_chunk"
                                    :content       {:type "text" :text (:ok answer)}}})
                {:stopReason "end_turn"}))))))

  (cancel [_ notification]
    (when-let [ling (get-in @sessions [(:sessionId notification) :ling])]
      ((:agent! opts) {:command "kill" :agent_id ling}))
    nil))

(defn ling-agent
  "A ling agent. opts, all optional but :dir:
    :dir          where the sessions are kept (the studies directory)
    :cwd          the working directory of the lings
    :model        the model of the lings; without it :tier routes (default cheap)
    :presets      presets of the lings
    :parent       the agent the lings work for (default coordinator:hive-chess)
    :turns        the turn budget of one answer (default 40)
    :timeout-ms   how long one answer may take (default ten minutes)
    :poll-ms      how often the host is asked whether the ling ended
    :agent!       the host's `agent` tool, a function of its arguments
    :transcript!  the host's `transcript` tool
    :sleep!       how to wait between polls
  The last three default to the host, soft-resolved, and to Thread/sleep; a
  test hands its own."
  [opts]
  (let [merged (merge defaults
                      {:cwd         (System/getProperty "user.dir")
                       :agent!      agent-tool
                       :transcript! transcript-tool
                       :sleep!      (fn [ms] (Thread/sleep (long ms)))}
                      opts)]
    (->LingAgent merged (atom (if (:dir merged) (read-sessions (:dir merged)) {})))))
