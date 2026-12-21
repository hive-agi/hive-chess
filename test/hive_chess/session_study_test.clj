(ns hive-chess.session-study-test
  "A study (the long-lived session on one game) end to end: its verbs, its
  tool catalog, the store on disk, the talk with an agent over the ACP ports
  of propolis, the `chess session` command and what the board window's events
  do. The agent, the engine and the view are doubles; the studies are a real
  store in a temp directory."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.chat :as chat]
            [hive-chess.game :as game]
            [hive-chess.ports :as ports]
            [hive-chess.study :as study]
            [hive-chess.study.store :as store]
            [hive-chess.tools :as tools]
            [hive-chess.view.events :as events]
            [hive-chess.view.nibbler :as nibbler]
            [propolis.acp.v1.ports :as acp]
            [propolis.core.errors :as errors]
            [propolis.mcp.ports :as mcp]))

(def spanish ["e4" "e5" "Nf3" "Nc6" "Bb5" "a6"])

(defn- temp-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "hive-chess-studies-" (System/nanoTime)))]
    (.mkdirs dir)
    (str dir)))

(defn- studies [] (store/store (temp-dir)))

(defn- kept
  "A store holding one study of the Spanish game, and its id."
  ([] (kept (studies)))
  ([found]
   (ports/keep-study! found (:ok (study/open "s1" {:moves spanish})))
   found))

(defn- recording-view [seen]
  (reify ports/IBoardView
    (view-id [_] :fake)
    (show! [_ document] (swap! seen conj document) {:ok {:view :fake}})))

(defn- said-chunk [session text]
  {:sessionId session
   :update {:sessionUpdate "agent_message_chunk" :content {:type "text" :text text}}})

(defn- scripted-agent
  "An agent behind the ACP ports. `log` keeps [:new meta] and [:prompt
  session text]; `turn` is a function of the request that may work the study
  and answers the chunks to say, or a propolis error value to refuse with."
  [log turn]
  (let [sessions (atom 0)]
    (reify
      acp/IAcpSessions
      (new-session [_ req]
        (swap! log conj [:new (:_meta req)])
        {:sessionId (str "agent-" (swap! sessions inc))})
      acp/IAcpPrompter
      (prompt [_ req emit!]
        (swap! log conj [:prompt (:sessionId req) (:text (first (:prompt req)))])
        (let [said (turn req)]
          (if (errors/error? said)
            said
            (do (doseq [text said] (emit! (said-chunk (:sessionId req) text)))
                {:stopReason "end_turn"}))))
      (cancel [_ _] nil))))

;; ---------------------------------------------------------------------------
;; The study and its verbs

(deftest open-makes-a-study-of-a-game
  (let [found (:ok (study/open "s1" {:moves spanish :headers {"White" "A" "Black" "B"}}))]
    (is (= "s1" (:id found)))
    (is (= "A - B" (:title found)))
    (is (= [] (:talk found)))
    (is (false? (:follow? found)))
    (is (= "1. e4 e5 2. Nf3 Nc6 3. Bb5 a6" (:line (study/state found))))
    (testing "a study without players is named by its id"
      (is (= "Study x" (:title (:ok (study/open "x" {:moves []}))))))
    (testing "a game that does not play is refused"
      (is (= :chess/illegal-san (:error (study/open "x" {:moves ["Ke3"]})))))))

(deftest verbs-work-the-game
  (let [found (:ok (study/open "s1" {:moves spanish}))
        run   (fn [found verb args] (study/act found verb args {}))]
    (testing "goto, back and forward answer where the study stands"
      (is (= [3] (:path (:answer (:ok (run found "goto" {:ply 4}))))))
      (is (= [4] (:path (:answer (:ok (run found "back" {}))))))
      (is (= :chess/end-of-line (:error (run found "forward" {})))))
    (testing "play opens a branch and branch adds one without moving"
      (let [played (:ok (run (:study (:ok (run found "goto" {:ply 4}))) "play" {:moves ["Bc4"]}))]
        (is (= [4 0 0] (:path (:answer played)))))
      (let [added (:ok (run found "branch" {:at 5 :moves ["Bc4" "Bc5"] :comment "Italian"}))]
        (is (= [4 0 1] (:branch (:answer added))))
        (is (= [5] (:path (:answer added))))))
    (testing "note writes on the move, with keys in any spelling"
      (let [noted (:ok (run found "note" {"comment" "asks the bishop" "mark" "!"
                                          "arrows" [{"from" "a6" "to" "b5" "color" "red"}]}))]
        (is (= "asks the bishop" (:comment (:answer noted))))
        (is (= [{:from "a6" :to "b5" :color "red"}] (:arrows (:answer noted))))))
    (testing "pgn answers the text"
      (is (str/includes? (:pgn (:answer (:ok (run found "pgn" {})))) "3. Bb5 a6")))
    (testing "an unknown verb names the known ones"
      (let [refusal (run found "castle" {})]
        (is (= :chess/unknown-verb (:error refusal)))
        (is (some #{"branch"} (:known refusal)))))))

(deftest threats-and-explain-read-the-board
  (let [found (:ok (study/open "s1" {:moves ["e4" "e5" "Bc4" "Nc6" "Qh5" "Nf6"]}))]
    (testing "threats says what stands, and with draw puts the arrows on the move"
      (let [said (:answer (:ok (study/act found "threats" {} {})))]
        (is (= ["Qxf7#"] (:mates (:to-move said))))
        (is (some #{{:from "h5" :to "f7" :color "green"}} (:arrows said)))
        (is (nil? (:arrows (study/state found)))))
      (let [drawn (:ok (study/act found "threats" {:draw true} {}))]
        (is (seq (:arrows (study/state (:study drawn)))))))
    (testing "explain comments every move that has no comment"
      (let [noted     (:study (:ok (study/act found "note" {:comment "Mine."} {})))
            explained (:ok (study/act noted "explain" {} {}))
            tree      (:tree (:game (:study explained)))]
        (is (= 6 (:commented (:answer explained))))
        (is (= "Pawn to e4, a centre square." (:comment (first tree))))
        (is (= "Mine." (:comment (last tree))))
        (is (every? #(empty? (:arrows %)) tree))
        (testing "with overwrite the comment there is replaced, with draw the threats are drawn"
          (let [tree (:tree (:game (:study (:ok (study/act noted "explain"
                                                           {:overwrite true :draw true} {})))))]
            (is (str/starts-with? (:comment (last tree)) "Develops the knight to f6."))
            (is (some #{{:from "h5" :to "f7" :color "green"}} (:arrows (last tree))))))))))

(deftest analyse-asks-the-engine-where-the-study-stands
  (let [seen   (atom [])
        engine (reify ports/IEngine
                 (engine-id [_] "fake")
                 (start! [_] {:ok {}})
                 (analyse! [_ request]
                   (swap! seen conj request)
                   {:ok {:engine "fake"
                         :lines [{:multipv 1 :score {:kind :cp :value 20} :pv ["b5a4"]}]}})
                 (stop! [_] {:ok nil})
                 (quit! [_] {:ok nil}))
        found  (:ok (study/open "s1" {:moves spanish}))
        answer (study/act found "analyse" {:nodes 50}
                          {:engine-for (fn [_] {:ok engine})})]
    (is (= "Ba4" (:best (:answer (:ok answer)))))
    (is (= ["e2e4" "e7e5" "g1f3" "b8c6" "f1b5" "a7a6"] (:moves (first @seen))))
    (is (= {:nodes 50} (:limit (first @seen))))
    (testing "a host without an engine says so"
      (is (= :chess/no-engine (:error (study/act found "analyse" {} {})))))))

(deftest show-puts-the-study-on-the-board-and-the-board-then-follows
  (let [seen  (atom [])
        env   {:view (recording-view seen)}
        found (:ok (study/open "s1" {:moves spanish}))
        shown (:ok (study/act found "show" {} env))]
    (is (true? (:follow? (:study shown))))
    (is (= 6 (:at (first @seen))))
    (testing "a verb that changes the game shows it again"
      (let [noted (:ok (study/act (:study shown) "note" {:comment "x"} env))]
        (is (= 2 (count @seen)))
        (is (= {:view :fake} (:board (:answer noted))))
        (is (= {6 "x"} (:comments (last @seen))))))
    (testing "a verb that only reads does not"
      (study/act (:study shown) "state" {} env)
      (is (= 2 (count @seen))))
    (testing "a study that was never shown is not put on the board"
      (study/act found "note" {:comment "x"} env)
      (is (= 2 (count @seen))))
    (testing "a host without a board says so"
      (is (= :chess/no-view (:error (study/act found "show" {} {})))))))

;; ---------------------------------------------------------------------------
;; The store

(deftest the-store-keeps-a-study-across-processes
  (let [dir   (temp-dir)
        found (:ok (study/open "s1" {:moves spanish}))]
    (is (= "s1" (:id (:ok (ports/keep-study! (store/store dir) found)))))
    (testing "another store over the directory reads it back as it was"
      (let [read (:ok (ports/study-of (store/store dir) "s1"))]
        (is (= (:game found) (:game read)))
        (is (integer? (:updated read)))))
    (testing "the list is the summaries, newest first"
      (let [both (store/store dir)]
        (ports/keep-study! both (:ok (study/open "s2" {:moves ["d4"]})))
        (is (= ["s2" "s1"] (mapv :id (:ok (ports/study-list both)))))
        (is (= {:id "s2" :title "Study s2" :plies 1 :talk 0 :on-board false}
               (dissoc (first (:ok (ports/study-list both))) :updated)))))
    (testing "a dropped study is gone, and dropping it again is fine"
      (let [found (store/store dir)]
        (is (= {:id "s1"} (:ok (ports/drop-study! found "s1"))))
        (is (= :chess/no-study (:error (ports/study-of found "s1"))))
        (is (= {:id "s1"} (:ok (ports/drop-study! found "s1"))))))))

(deftest the-store-refuses-an-id-that-is-not-a-file-name
  (let [found (studies)]
    (is (= :chess/invalid-study-id
           (:error (ports/keep-study! found (assoc (:ok (study/open "x" {:moves []}))
                                                   :id "../escape")))))
    (is (= :chess/no-study (:error (ports/study-of found "../escape"))))
    (is (= :chess/no-study (:error (ports/study-of found "nope"))))
    (is (= [] (:ok (ports/study-list found))))))

(deftest ids-are-short-and-distinct
  (let [ids (repeatedly 20 store/new-id)]
    (is (every? #(= 8 (count %)) ids))
    (is (apply distinct? ids))))

;; ---------------------------------------------------------------------------
;; The verbs as an MCP tool catalog

(deftest the-catalog-lists-every-verb-as-a-tool
  (let [catalog (study/tools (kept) "s1" {})
        listed  (:tools (mcp/list-tools catalog {}))]
    (is (= study/verb-names (mapv :name listed)))
    (is (every? #(and (seq (:description %)) (= "object" (:type (:inputSchema %)))) listed))
    (is (= ["moves"] (:required (:inputSchema (first (filter #(= "play" (:name %)) listed))))))))

(deftest the-catalog-calls-a-verb-on-its-study
  (let [found   (kept)
        catalog (study/tools found "s1" {})
        answer  (mcp/call-tool catalog {:name "branch"
                                        :arguments {"at" 5 "moves" ["Bc4"] "comment" "Italian"}})]
    (is (not (:isError answer)))
    (is (= [4 0 0] (:branch (:structuredContent answer))))
    (testing "what the verb left is kept"
      (is (= "Italian"
             (:comment (game/node-at (:tree (:game (:ok (ports/study-of found "s1")))) [4 0 0])))))
    (testing "a refusal of the verb is a tool error with the legal moves"
      (let [refused (mcp/call-tool catalog {:name "play" :arguments {:moves ["Kd7"]}})]
        (is (true? (:isError refused)))
        (is (str/starts-with? (:text (first (:content refused))) "chess/illegal-san"))
        (is (str/includes? (:text (first (:content refused))) "legal:"))))
    (testing "an unknown tool is a protocol error"
      (is (= :jsonrpc/invalid-params
             (:propolis/error (mcp/call-tool catalog {:name "nope" :arguments {}})))))))

;; ---------------------------------------------------------------------------
;; Talking with an agent

(deftest ask-runs-one-turn-in-a-session-that-lasts
  (let [found  (kept)
        log    (atom [])
        agent  (scripted-agent log (fn [_]
                                     (study/act! found "s1" "branch"
                                                 {:at 5 :moves ["Bc4"] :comment "Italian"} {})
                                     ["a6 asks the bishop; " "see the Italian branch."]))
        heard  (atom [])
        env    {:agent agent :on-update #(swap! heard conj %)}
        answer (:ok (chat/ask! found "s1" "Why a6?" env))]
    (is (= "a6 asks the bishop; see the Italian branch." (:reply answer)))
    (is (= "end_turn" (:stop-reason answer)))
    (is (= 2 (count @heard)))
    (testing "the session is opened with the study's id and the brief"
      (let [[_ meta] (first @log)]
        (is (= "s1" (get meta chat/study-key)))
        (is (str/includes? (get meta chat/brief-key) "in backticks with its move number"))))
    (testing "the first prompt carries the brief, where the study stands, and the question"
      (let [[_ session text] (second @log)]
        (is (= "agent-1" session))
        (is (str/starts-with? text "You are the commentator"))
        (is (str/includes? text "[study s1; after 1. e4 e5 2. Nf3 Nc6 3. Bb5 a6; white to move;"))
        (is (str/ends-with? text "Why a6?"))))
    (testing "what the agent did to the study during the turn is kept, with the talk"
      (let [after (:ok (ports/study-of found "s1"))]
        (is (= "agent-1" (:agent-session after)))
        (is (= [{:role "reader" :text "Why a6?"}
                {:role "agent" :text "a6 asks the bishop; see the Italian branch."}]
               (:talk after)))
        (is (= "Italian" (:comment (game/node-at (:tree (:game after)) [4 0 0]))))
        (is (= 2 (:talk (:state answer))))))
    (testing "a second question goes to the same session, without the brief"
      (chat/ask! found "s1" "And then?" env)
      (is (= 1 (count (filter #(= :new (first %)) @log))))
      (let [[_ session text] (last @log)]
        (is (= "agent-1" session))
        (is (str/starts-with? text "[study s1;"))))))

(deftest a-session-the-agent-forgot-is-opened-again-once
  (let [found  (kept)
        log    (atom [])
        calls  (atom 0)
        agent  (scripted-agent log (fn [_]
                                     (if (= 1 (swap! calls inc))
                                       (errors/error :acp/resource-not-found)
                                       ["back again"])))]
    (ports/keep-study! found (assoc (:ok (ports/study-of found "s1")) :agent-session "old"))
    (is (= "back again" (:reply (:ok (chat/ask! found "s1" "Still there?" {:agent agent})))))
    (is (= [:prompt :new :prompt] (mapv first @log)))
    (is (= "old" (second (first @log))))
    (is (= "agent-1" (:agent-session (:ok (ports/study-of found "s1")))))
    (testing "an agent that keeps refusing is a refusal, not a loop"
      (let [deaf (scripted-agent (atom []) (fn [_] (errors/error :acp/resource-not-found)))]
        (ports/keep-study! found (assoc (:ok (ports/study-of found "s1")) :agent-session "old"))
        (is (= :chess/chat-failed (:error (chat/ask! found "s1" "Hello?" {:agent deaf}))))))))

(deftest ask-refusals
  (let [found (kept)
        agent (scripted-agent (atom []) (fn [_] ["x"]))]
    (is (= :chess/no-agent (:error (chat/ask! found "s1" "Why?" {}))))
    (is (= :chess/no-study (:error (chat/ask! found "nope" "Why?" {:agent agent}))))
    (is (= :chess/nothing-asked (:error (chat/ask! found "s1" "  " {:agent agent}))))
    (testing "the agent's refusal is the answer, with its code"
      (let [refusing (scripted-agent (atom []) (fn [_] (errors/error :jsonrpc/internal-error
                                                                      {:message "model down"})))
            refusal  (chat/ask! found "s1" "Why?" {:agent refusing})]
        (is (= :chess/chat-failed (:error refusal)))
        (is (= -32603 (:code refusal)))
        (is (= "model down" (:problem refusal)))
        (is (not (contains? refusal :lost?)))))))

;; ---------------------------------------------------------------------------
;; The `chess session` command

(defn- ctx
  ([] (ctx {}))
  ([extra]
   (let [shown (atom [])]
     (merge {:studies (studies)
             :view    (recording-view shown)
             :shown   shown}
            extra))))

(defn- run [c params] ((:handler (tools/tool-def c)) params))

(defn- body [result] (get-in result [:content 0 :text]))

(defn- parsed [result] (json/read-str (body result) :key-fn keyword))

(deftest the-tool-offers-the-session-command
  (let [tool (tools/tool-def (ctx))]
    (is (some #{"session"} tools/commands))
    (is (str/includes? (:description tool) "session"))
    (is (< (count (str/split (:description tool) (re-pattern "\\s+"))) 165))
    (doseq [property ["do" "id" "text" "ply" "place" "mark" "arrows" "draw" "overwrite"]]
      (is (contains? (get-in tool [:inputSchema :properties]) property) property))
    (testing "every verb of a study can be asked for"
      (is (every? (set (get-in tool [:inputSchema :properties "do" :enum])) study/verb-names)))))

(deftest a-session-through-the-handler
  (let [c      (ctx)
        opened (parsed (run c {"command" "session" "do" "open" "moves" spanish}))
        id     (:id opened)]
    (is (= 8 (count id)))
    (is (= "1. e4 e5 2. Nf3 Nc6 3. Bb5 a6" (:line opened)))
    (testing "the verbs take the study by id"
      (is (= [4 0 1] (:branch (parsed (run c {"command" "session" "do" "branch" "id" id
                                              "at" 5 "moves" ["Bc4" "Bc5"]
                                              "comment" "Italian"})))))
      (is (= "Italian" (:comment (parsed (run c {"command" "session" "do" "goto" "id" id
                                                 "place" [4 0 1]})))))
      (is (= [2] (:path (parsed (run c {"command" "session" "do" "goto" "id" id "ply" "3"})))))
      (is (= "!" (:mark (parsed (run c {"command" "session" "do" "note" "id" id "mark" "!"
                                        "arrows" [{"from" "g1" "to" "f3"}]}))))))
    (testing "show puts it on the board, with the notes by place"
      (run c {"command" "session" "do" "show" "id" id})
      (is (= 3 (:at (last @(:shown c)))))
      (is (= [{:from "g1" :to "f3" :color "green"}]
             (:arrows (get (:notes (last @(:shown c))) (:cursor (last @(:shown c))))))))
    (testing "list names the studies, and is what no `do` means"
      (is (= [id] (mapv :id (:studies (parsed (run c {"command" "session"}))))))
      (is (true? (:on-board (first (:studies (parsed (run c {"command" "session" "do" "list"}))))))))
    (testing "close forgets it"
      (is (= {:id id} (parsed (run c {"command" "session" "do" "close" "id" id}))))
      (is (str/starts-with? (body (run c {"command" "session" "do" "state" "id" id}))
                            "chess/no-study"))))) 

(deftest open-takes-an-id-a-pgn-and-a-fen
  (let [c (ctx)]
    (is (= "mine" (:id (parsed (run c {"command" "session" "do" "open" "id" "mine"
                                       "moves" ["e4"]})))))
    (testing "a PGN keeps its variations and comments"
      (let [id (:id (parsed (run c {"command" "session" "do" "open"
                                    "pgn" "1. e4 e5 (1... c5 {Sicilian}) 2. Nf3 *"})))]
        (is (= "Sicilian" (:comment (parsed (run c {"command" "session" "do" "goto" "id" id
                                                    "place" [1 0 0]})))))))
    (testing "a FEN is the start"
      (is (= "black" (:turn (parsed (run c {"command" "session" "do" "open"
                                            "fen" "8/8/8/8/8/8/8/K1k5 b - - 0 1"}))))))
    (testing "refusals are error results"
      (is (str/starts-with? (body (run c {"command" "session" "do" "open" "moves" ["Ke3"]}))
                            "chess/illegal-san"))
      (is (str/starts-with? (body (run c {"command" "session" "do" "state"})) "chess/no-study"))
      (is (str/starts-with? (body (run (dissoc c :studies) {"command" "session"}))
                            "chess/no-studies")))))

(deftest ask-through-the-handler
  (let [log   (atom [])
        c     (ctx)
        agent (scripted-agent log (fn [_]
                                    (let [id (get (second (first @log)) chat/study-key)]
                                      (study/act! (:studies c) id "note" {:comment "The point."} {}))
                                    ["Because of the bishop."]))
        c     (assoc c :agent agent)
        id    (:id (parsed (run c {"command" "session" "do" "open" "moves" spanish})))]
    (testing "without a board, the answer is just answered"
      (let [answer (parsed (run c {"command" "session" "do" "ask" "id" id "text" "Why a6?"}))]
        (is (= "Because of the bishop." (:reply answer)))
        (is (= "The point." (:comment (:state answer))))
        (is (empty? @(:shown c)))))
    (testing "a study on the board is shown again, with the answer for the comment box"
      (run c {"command" "session" "do" "show" "id" id})
      (run c {"command" "session" "do" "ask" "id" id "text" "And now?"})
      (is (= "Because of the bishop." (:say (last @(:shown c)))))
      (is (= {6 "The point."} (:comments (last @(:shown c))))))
    (testing "a host without an agent says so"
      (is (str/starts-with? (body (run (dissoc c :agent) {"command" "session" "do" "ask" "id" id
                                                          "text" "Why?"}))
                            "chess/no-agent")))))

;; ---------------------------------------------------------------------------
;; What the board window's events do

(defn- board-env [found agent]
  (let [told  (atom [])
        shown (atom [])
        ids   (atom 0)]
    {:studies found
     :agent   agent
     :view    (recording-view shown)
     :tell    (fn [call args] (swap! told conj [call args]) {:ok true})
     :new-id  (fn [] (str "board-" (swap! ids inc)))
     :told    told
     :shown   shown}))

(def ^:private uci-spanish ["e2e4" "e7e5" "g1f3" "b8c6" "f1b5" "a7a6"])

(deftest a-question-from-the-window-opens-a-study-of-what-it-shows
  (let [found (studies)
        agent (scripted-agent (atom []) (fn [_] ["Half an " "answer."]))
        env   (board-env found agent)]
    (events/handle! env {:event "ask" :text "Why a6?" :moves uci-spanish})
    (let [made (:ok (ports/study-of found "board-1"))]
      (is (= "On the board" (:title made)))
      (is (true? (:follow? made)))
      (is (= "1. e4 e5 2. Nf3 Nc6 3. Bb5 a6" (:line (study/state made))))
      (is (= 2 (count (:talk made)))))
    (testing "the answer is written into the comment box while it arrives"
      (is (= [["say" ["Half an "]] ["say" ["Half an answer."]]] @(:told env))))
    (testing "and the study is shown again when the turn ends, with the answer"
      (is (= "Half an answer." (:say (first @(:shown env)))))
      (is (= 6 (:at (first @(:shown env))))))))

(deftest a-question-about-the-study-on-the-board-stands-where-the-window-stands
  (let [found (kept)
        log   (atom [])
        agent (scripted-agent log (fn [_] ["ok"]))
        env   (board-env found agent)]
    (ports/keep-study! found (assoc (:ok (ports/study-of found "s1")) :follow? true))
    (testing "the window went back two moves and played another: a branch of the same study"
      (events/handle! env {:event "ask" :text "And Bc4?"
                           :moves ["e2e4" "e7e5" "g1f3" "b8c6" "f1c4"]
                           :start "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"})
      (let [after (:ok (ports/study-of found "s1"))]
        (is (= [4 0 0] (:cursor (:game after))))
        (is (= 6 (count (:tree (:game after)))))
        (is (= ["s1"] (mapv :id (:ok (ports/study-list found)))))
        (is (str/includes? (nth (last @log) 2) "after 1. e4 e5 2. Nf3 Nc6 3. Bc4;"))))
    (testing "the window shows another game: a new study takes the board"
      (events/handle! env {:event "ask" :text "What is this?" :moves []
                           :start "8/8/8/8/8/8/8/K1k5 w - - 0 1"})
      (is (true? (:follow? (:ok (ports/study-of found "board-1")))))
      (is (false? (:follow? (:ok (ports/study-of found "s1"))))))))

(deftest what-goes-wrong-with-a-question-is-said-in-the-window
  (let [found (studies)]
    (testing "no agent"
      (let [env (dissoc (board-env found nil) :agent)]
        (events/handle! env {:event "ask" :text "Why?" :moves ["e2e4"]})
        (is (= [["say" ["chess/no-agent: no agent loop is wired to this host"]]]
               @(:told env)))))
    (testing "moves that do not play"
      (let [env (board-env found (scripted-agent (atom []) (fn [_] ["x"])))]
        (events/handle! env {:event "ask" :text "Why?" :moves ["e2e5"]})
        (is (str/starts-with? (first (second (first @(:told env)))) "chess/illegal-san"))))
    (testing "an agent that throws"
      (let [env (board-env found (reify
                                   acp/IAcpSessions
                                   (new-session [_ _] (throw (ex-info "boom" {})))))]
        (events/handle! env {:event "ask" :text "Why?" :moves []})
        (is (= [["say" ["chess/internal: boom"]]] @(:told env)))))))

(deftest a-position-event-draws-the-threats
  (let [env (board-env (studies) nil)]
    (events/handle! env {:event "position"
                         :fen "r1bqkb1r/pppp1ppp/2n2n2/4p2Q/2B1P3/8/PPPP1PPP/RNB1K1NR w KQkq - 4 4"})
    (let [[call [arrows]] (first @(:told env))]
      (is (= "arrows" call))
      (is (some #{{:from "h5" :to "f7" :color "green"}}
                (json/read-str arrows :key-fn keyword))))
    (testing "a FEN that does not read, and an event of another kind, do nothing"
      (events/handle! env {:event "position" :fen "nope"})
      (events/handle! env {:event "resize"})
      (is (= 1 (count @(:told env)))))))

;; ---------------------------------------------------------------------------
;; What reaches the window

(deftest the-board-is-sent-a-studys-notes-in-a-fourth-argument
  (let [args #'nibbler/study-args]
    (testing "a plain document is sent as before"
      (is (= ["pgn" -1] (args {:pgn "pgn"})))
      (is (= ["pgn" 3 "{\"3\":\"x\"}"] (args {:pgn "pgn" :at 3 :comments {3 "x"}}))))
    (testing "notes, the cursor and the text to say travel after the comments"
      (let [sent (args {:pgn "pgn" :at 4 :comments {5 "x"}
                        :notes {"place" {:text "t" :arrows [{:from "a1" :to "a2" :color "red"}]}}
                        :cursor "place" :say "hello"})]
        (is (= 4 (count sent)))
        (is (= {"5" "x"} (json/read-str (nth sent 2))))
        (is (= {"notes"  {"place" {"text" "t"
                                   "arrows" [{"from" "a1" "to" "a2" "color" "red"}]}}
                "cursor" "place"
                "say"    "hello"}
               (json/read-str (nth sent 3))))))
    (testing "without comments the third argument is an empty object"
      (is (= ["pgn" -1 "{}" "{\"say\":\"hi\"}"] (args {:pgn "pgn" :say "hi"}))))))
