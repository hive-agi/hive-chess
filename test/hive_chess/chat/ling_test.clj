(ns hive-chess.chat.ling-test
  "The ling agent against a stand-in for the host's `agent` and `transcript`
  tools: what it spawns, how it waits, how a later turn resumes the one
  before, and what it answers when the host refuses."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.chat :as chat]
            [hive-chess.chat.ling :as ling]
            [hive-chess.ports :as ports]
            [hive-chess.study :as study]
            [hive-chess.study.store :as store]
            [propolis.acp.v1.ports :as acp]
            [propolis.core.errors :as errors]))

(defn- temp-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "hive-chess-ling-" (System/nanoTime)))]
    (.mkdirs dir)
    (str dir)))

(defn- envelope
  "An MCP result carrying `value` as JSON text, as the host's tools answer."
  [value]
  {:content [{:type "text" :text (json/write-str value)}]})

(defn- plain [text] {:content [{:type "text" :text text}]})

(defn- host
  "A stand-in host. `calls` keeps every tool call; a ling is listed for
  `polls` status calls after its spawn and then is gone; its report says
  `(answer spawn-params)`. `spawn` may replace the spawn answer."
  [{:keys [calls polls answer spawn]
    :or   {polls 2 answer (fn [_] "The answer.") spawn (fn [_] (envelope {:success true}))}}]
  (let [left   (atom {})
        params (atom {})]
    {:agent!
     (fn [p]
       (swap! calls conj [:agent p])
       (case (:command p)
         "spawn"  (do (swap! left assoc (:name p) polls)
                      (swap! params assoc (:name p) p)
                      (spawn p))
         "status" (if (pos? (get @left (:agent_id p) 0))
                    (do (swap! left update (:agent_id p) dec)
                        (envelope {:agent-id (:agent_id p) :status "working"}))
                    (plain (str "Agent not found: " (:agent_id p))))
         "kill"   (envelope {:killed (:agent_id p)})))
     :transcript!
     (fn [p]
       (swap! calls conj [:transcript p])
       (envelope {:agent-id (:agent_id p) :final-text (answer (get @params (:agent_id p)))
                  :ending "text"}))
     :sleep! (fn [_] nil)}))

(defn- prompted
  "Open a session for study `id` and prompt it: [session-id answer chunks]."
  [agent id text]
  (let [session (:sessionId (acp/new-session agent {:cwd "/" :mcpServers []
                                                    :_meta {chat/study-key id}}))
        heard   (atom [])
        answer  (acp/prompt agent {:sessionId session :prompt [{:type "text" :text text}]}
                            #(swap! heard conj %))]
    [session answer @heard]))

(defn- spawns [calls] (filter #(= "spawn" (:command (second %))) @calls))

(deftest a-turn-is-one-ling
  (let [calls (atom [])
        agent (ling/ling-agent (merge (host {:calls calls}) {:dir (temp-dir) :cwd "/work"}))
        [session answer heard] (prompted agent "s1" "Why a6?")]
    (is (str/starts-with? session "chess-s1-"))
    (is (= {:stopReason "end_turn"} answer))
    (testing "the answer is the ling's final text, as one message chunk"
      (is (= [{:sessionId session
               :update {:sessionUpdate "agent_message_chunk"
                        :content {:type "text" :text "The answer."}}}]
             heard)))
    (testing "the ling is spawned headless with the prompt as its task"
      (let [[_ p] (first (spawns calls))]
        (is (= (str session "-1") (:name p)))
        (is (= "ling" (:type p)))
        (is (= "hive-agent" (:spawn_mode p)))
        (is (= "/work" (:cwd p)))
        (is (= "cheap" (:tier p)))
        (testing "under a parent, which the host requires of every ling"
          (is (= "coordinator:hive-chess" (:parent p))))
        (is (= {:initial 40} (:turn_budget p)))
        (is (string? (:chat_run_id p)))
        (is (str/starts-with? (:task p) "Why a6?"))
        (is (not (contains? p :resume)))
        (testing "and is told to leave the shared runtime alone"
          (is (str/includes? (:task p) "port 7910")))))
    (testing "it is waited for until the host no longer lists it, then its report is read"
      (is (= ["spawn" "status" "status" "status"]
             (mapv (comp :command second) (filter #(= :agent (first %)) @calls))))
      (is (= [[:transcript {:command "report" :agent_id (str session "-1")}]]
             (filter #(= :transcript (first %)) @calls))))))

(deftest a-later-turn-resumes-the-run-of-the-one-before
  (let [calls (atom [])
        agent (ling/ling-agent (merge (host {:calls calls}) {:dir (temp-dir)}))
        [session _ _] (prompted agent "s1" "First.")]
    (acp/prompt agent {:sessionId session :prompt [{:type "text" :text "Second."}]} (fn [_] nil))
    (let [[[_ first-spawn] [_ second-spawn]] (spawns calls)]
      (is (= (str session "-2") (:name second-spawn)))
      (is (= (:chat_run_id first-spawn) (:run_id (:resume second-spawn))))
      (is (str/starts-with? (:prompt (:resume second-spawn)) "Second."))
      (is (not (contains? second-spawn :task)))
      (is (not= (:chat_run_id first-spawn) (:chat_run_id second-spawn))))))

(deftest a-session-survives-a-restart
  (let [dir   (temp-dir)
        calls (atom [])
        agent (ling/ling-agent (merge (host {:calls calls}) {:dir dir}))
        [session _ _] (prompted agent "s1" "First.")
        again (ling/ling-agent (merge (host {:calls calls}) {:dir dir}))]
    (is (true? (acp/session-exists? again session)))
    (acp/prompt again {:sessionId session :prompt [{:type "text" :text "Second."}]} (fn [_] nil))
    (let [[[_ first-spawn] [_ second-spawn]] (spawns calls)]
      (is (= (:chat_run_id first-spawn) (:run_id (:resume second-spawn)))))
    (testing "a session nobody opened is not found"
      (is (false? (acp/session-exists? again "nope")))
      (is (= :acp/resource-not-found
             (:propolis/error (acp/prompt again {:sessionId "nope" :prompt []} (fn [_] nil))))))))

(deftest the-model-and-presets-are-the-configs
  (let [calls (atom [])
        agent (ling/ling-agent (merge (host {:calls calls})
                                      {:dir (temp-dir) :model "claude-opus-5-5"
                                       :presets ["researcher"] :turns 12}))]
    (prompted agent "s1" "Why?")
    (let [[_ p] (first (spawns calls))]
      (is (= "claude-opus-5-5" (:model p)))
      (testing "a named model is not routed by tier as well"
        (is (not (contains? p :tier))))
      (is (= ["researcher"] (:presets p)))
      (is (= {:initial 12} (:turn_budget p))))))

(deftest what-the-host-refuses-is-an-error-value
  (testing "a spawn the host refuses"
    (let [agent (ling/ling-agent (merge (host {:calls (atom [])
                                               :spawn (fn [_] {:isError true
                                                               :content [{:type "text"
                                                                          :text "spawn gate: no"}]})})
                                        {:dir (temp-dir)}))
          [_ answer heard] (prompted agent "s1" "Why?")]
      (is (= :jsonrpc/internal-error (:propolis/error answer)))
      (is (= "spawn gate: no" (:message answer)))
      (is (empty? heard))))
  (testing "a spawn that answers success false"
    (let [agent (ling/ling-agent (merge (host {:calls (atom [])
                                               :spawn (fn [_] (envelope {:success false
                                                                         :reason "no slot"}))})
                                        {:dir (temp-dir)}))
          [_ answer _] (prompted agent "s1" "Why?")]
      (is (errors/error? answer))
      (is (str/includes? (:message answer) "no slot"))))
  (testing "a ling that ends without saying anything"
    (let [agent (ling/ling-agent (merge (host {:calls (atom []) :answer (fn [_] "")})
                                        {:dir (temp-dir)}))
          [_ answer _] (prompted agent "s1" "Why?")]
      (is (= "the ling ended without an answer" (:message answer)))))
  (testing "a failed turn does not advance the conversation"
    (let [calls (atom [])
          fail? (atom true)
          agent (ling/ling-agent (merge (host {:calls calls
                                               :answer (fn [_] (if @fail? "" "ok"))})
                                        {:dir (temp-dir)}))
          [session _ _] (prompted agent "s1" "First.")]
      (reset! fail? false)
      (acp/prompt agent {:sessionId session :prompt [{:type "text" :text "Again."}]} (fn [_] nil))
      (let [[_ retry] (second (spawns calls))]
        (is (= (str session "-1") (:name retry)))
        (is (not (contains? retry :resume)))))))

(deftest a-ling-that-does-not-finish-is-stopped
  (let [calls (atom [])
        agent (ling/ling-agent (merge (host {:calls calls :polls 1000000})
                                      {:dir (temp-dir) :timeout-ms -1}))
        [session answer _] (prompted agent "s1" "Why?")]
    (is (= "the ling did not finish in time and was stopped" (:message answer)))
    (is (some #(= [:agent {:command "kill" :agent_id (str session "-1")}] %) @calls))))

(defn- bare
  "An MCP result as hive-mcp's consolidated tools return it in process: one
  content item, not wrapped in :content."
  [{:keys [content isError]}]
  (cond-> (first content) isError (assoc :isError true)))

(deftest the-host-answers-a-bare-content-item
  (testing "hive-mcp's handle-agent and handle-transcript answer {:type :text :isError}, unwrapped"
    (let [calls  (atom [])
          {:keys [agent! transcript!] :as h} (host {:calls calls})
          agent  (ling/ling-agent (merge h {:dir (temp-dir)
                                            :agent! (comp bare agent!)
                                            :transcript! (comp bare transcript!)}))
          [_ answer heard] (prompted agent "s1" "Why?")]
      (is (= {:stopReason "end_turn"} answer))
      (is (= "The answer." (get-in (first heard) [:update :content :text]))))))

(deftest without-a-host-the-agent-says-so
  (testing "the host's tools are soft: absent, they answer an error and nothing throws"
    (is (false? (ling/available?)))
    (let [agent (ling/ling-agent {:dir (temp-dir) :sleep! (fn [_] nil)})
          [_ answer _] (prompted agent "s1" "Why?")]
      (is (= :jsonrpc/internal-error (:propolis/error answer)))
      (is (str/includes? (:message answer) "the host did not answer")))))

(deftest a-study-talks-to-a-ling
  (let [studies (store/store (temp-dir))
        calls   (atom [])
        agent   (ling/ling-agent (merge (host {:calls calls
                                               :answer (fn [p] (str "Heard: "
                                                                    (count (or (:task p)
                                                                               (:prompt (:resume p))))
                                                                    " chars"))})
                                        {:dir (temp-dir)}))]
    (ports/keep-study! studies (:ok (study/open "s1" {:moves ["e4" "e5"]})))
    (let [answer (:ok (chat/ask! studies "s1" "Why e5?" {:agent agent}))]
      (is (str/starts-with? (:reply answer) "Heard: "))
      (is (= "end_turn" (:stop-reason answer))))
    (testing "the ling is told the study's id and how to work it"
      (let [[_ p] (first (spawns calls))]
        (is (str/includes? (:task p) "command \"session\", id \"s1\""))
        (is (str/includes? (:task p) "[study s1; after 1. e4 e5;"))
        (is (str/includes? (:task p) "Why e5?"))))
    (testing "the study remembers the agent session"
      (is (str/starts-with? (:agent-session (:ok (ports/study-of studies "s1"))) "chess-s1-")))))
