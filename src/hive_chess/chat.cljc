(ns hive-chess.chat
  "The agent-loop seam: talking with an agent about a study. Portable.

  hive-chess runs no language model. The agent is whatever the host injects,
  and the contract between the two is the ACP v1 ports of propolis: an agent
  is a value that satisfies `IAcpSessions` (new-session) and `IAcpPrompter`
  (prompt), and hive-chess is its client. One study holds one agent session
  for as long as it lives, so the agent keeps what was said; a session the
  agent no longer knows is opened again once.

  A turn: the reader's words go out as a prompt with where the study stands;
  the agent works the game through the study's verbs (it is told the study's
  id, and the verbs are the `chess session` command and the tool catalog of
  hive-chess.study/tools); what it says comes back as agent_message_chunk
  updates, which are joined into the reply and handed to `:on-update` as they
  arrive, for a board that shows the answer while it is written.

  The agent changes the study while the turn runs, so the study is read again
  after the turn before the talk is written on it."
  (:require [clojure.string :as str]
            [hive-chess.chat.lines :as lines]
            [hive-chess.ports :as ports]
            [hive-chess.study :as study]
            [propolis.acp.v1.ports :as acp]
            [propolis.core.errors :as errors]))

(def study-key
  "The _meta key a new session carries the study's id under."
  "hive-chess/study")

(def brief-key
  "The _meta key a new session carries the brief under."
  "hive-chess/brief")

(defn brief
  "What an agent is told once, when its session on the study `id` opens."
  [id]
  (str "You are the commentator of a chess study, a long-lived session on one game. "
       "Its id is " id ". Work the game only through the chess tool: command "
       "\"session\", id \"" id "\", and `do` one of: " (str/join ", " study/verb-names) ". "
       "Never calculate or judge a position yourself: ask the engine (do=analyse) or "
       "the board (do=threats) first, and say what they said. "
       "The engine is shared with the reader's board: the position the board shows, and "
       "any position it has already searched, are answered at once from its deep search; "
       "any other position costs a search of up to twenty seconds, so analyse few of them "
       "and give a time (movetime_ms), not a depth. "
       "Your answer is interactive: write every move or line in backticks with its move "
       "number, `6.Nge2 Bc8 7.Ng3` or `8...e5 9.dxe5 Qxd1+`. Each such quote is played on "
       "the board as a variation, with its paragraph as the note, and becomes a link the "
       "reader clicks to see the position. A quote without a number (`Bxc4`) goes on from "
       "the line quoted before it in the same paragraph. So give every idea its own short "
       "line: the best move, the tempting mistake and what refutes it, the plan; one "
       "paragraph per line, saying why. Never do=play to show a line: play moves the game "
       "itself. "
       "Write what you say about a move on that move (do=note: comment, mark, arrows). "
       "Draw the threats you mention as arrows: green for an idea of the side to move, "
       "red for a threat against it, yellow for a pin, blue for a plan. "
       "Answer the reader in a few sentences; the board shows your notes."))

(def ^:private reminder
  "What every prompt says again, for a session opened before the brief said it."
  (str "[answer: quote every line in backticks with its move number, `6.Nge2 Bc8` or "
       "`8...e5`; each becomes a variation on the board and a link; one short line per "
       "idea, one paragraph each]"))

(defn- context
  "Where the study stands, as the lines that open every prompt."
  [found]
  (let [{:keys [line fen turn move comment path]} (study/state found)]
    (str "[study " (:id found) "; "
         (if (str/blank? line) "at the start" (str "after " line))
         "; " turn " to move; fen " fen "; path " (pr-str path)
         (when move (str "; on " move))
         (when comment (str "; note: " comment))
         "]")))

(defn said
  "The text a session update adds to the agent's answer, or nil."
  [notification]
  (let [update (:update notification)]
    (when (= "agent_message_chunk" (:sessionUpdate update))
      (get-in update [:content :text]))))

(defn- refusal
  "A propolis error value as a refusal of this addon."
  [error]
  {:error   :chess/chat-failed
   :code    (:code error)
   :reason  (some-> (:propolis/error error) name)
   :problem (or (:message error) "the agent refused the request")})

(defn- opened
  "A new agent session for a study: {:ok session-id}, or a refusal."
  [agent found env]
  (let [answer (acp/new-session agent {:cwd        (or (:cwd env) "/")
                                       :mcpServers []
                                       :_meta      {study-key (:id found)
                                                    brief-key (brief (:id found))}})]
    (cond
      (errors/error? answer)        (refusal answer)
      (string? (:sessionId answer)) {:ok (:sessionId answer)}
      :else                         {:error :chess/chat-failed
                                     :problem "the agent opened no session"})))

(defn- turn
  "One prompt in an agent session: {:ok {:reply text :stop-reason reason}},
  or a refusal. Every update is handed to `on-update` as it arrives."
  [agent session-id text on-update]
  (let [heard  (atom [])
        answer (acp/prompt agent
                           {:sessionId session-id
                            :prompt    [{:type "text" :text text}]}
                           (fn [notification]
                             (when-let [chunk (said notification)]
                               (swap! heard conj chunk))
                             (when on-update (on-update notification))
                             nil))]
    (if (errors/error? answer)
      (assoc (refusal answer) :lost? (= :acp/resource-not-found (:propolis/error answer)))
      {:ok {:reply       (str/trim (str/join @heard))
            :stop-reason (:stopReason answer)}})))

(defn- asked
  "The prompt of one question: the brief when the session is new, where the
  study stands, then the reader's words."
  [found text fresh?]
  (str (when fresh? (str (brief (:id found)) "\n\n"))
       (context found) "\n"
       reminder "\n\n"
       text))

(defn ask!
  "Ask the agent about the study `id`. `env` carries the :agent (a value
  satisfying the ACP session and prompt ports), optionally :on-update (a
  function of every session update) and :cwd. Answers
    {:ok {:reply text :stop-reason reason :state state-of-the-study
          :refs {quoted-line place-key}}}
  The study is kept with the question and the answer added to its talk, and
  every line the answer quotes added to its tree (hive-chess.chat.lines). A
  host without an agent, an unknown study and an agent's refusal are refusals."
  [studies id text env]
  (let [agent (:agent env)
        found (ports/study-of studies id)]
    (cond
      (nil? agent)
      {:error :chess/no-agent :problem "no agent loop is wired to this host"}

      (:error found)
      found

      (str/blank? (str text))
      {:error :chess/nothing-asked :problem "the question is empty"}

      :else
      (loop [found (:ok found) retried? false]
        (let [known   (:agent-session found)
              session (if known {:ok known} (opened agent found env))]
          (if (:error session)
            session
            (let [found  (assoc found :agent-session (:ok session))
                  _      (ports/keep-study! studies found)
                  answer (turn agent (:ok session) (asked found text (nil? known))
                               (:on-update env))]
              (cond
                ;; the agent forgot a session this study remembered: open
                ;; another one, once
                (and (:error answer) (:lost? answer) known (not retried?))
                (recur (assoc found :agent-session nil) true)

                (:error answer)
                (dissoc answer :lost?)

                :else
                (let [after (or (:ok (ports/study-of studies id)) found)
                      lines (lines/grown (:game after) (:reply (:ok answer)))
                      reply (:text lines)
                      kept  (-> after
                                (assoc :game (:game lines))
                                (update :talk into
                                        [{:role "reader" :text (str text)}
                                         {:role "agent" :text reply}]))]
                  (ports/keep-study! studies kept)
                  {:ok (assoc (:ok answer)
                              :reply reply
                              :state (study/state kept)
                              :refs (:refs lines))})))))))))
