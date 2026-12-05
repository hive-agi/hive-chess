(ns hive-chess.tools-test
  "The tool surface, over doubles. No engine process, no window."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.ports :as ports]
            [hive-chess.tools :as tools]))

(def canned
  {:engine "fake"
   :lines [{:multipv 1 :depth 5 :score {:kind :cp :value 31} :pv ["e2e4" "e7e5"]}]
   :bestmove "e2e4"})

(defn- fake-engine
  "An IEngine that answers `answer` and records every request."
  ([seen] (fake-engine seen {:ok canned}))
  ([seen answer]
   (reify ports/IEngine
     (engine-id [_] "fake")
     (start! [_] {:ok {:name "Fake" :author "test" :options {}}})
     (analyse! [_ request] (swap! seen conj request) answer)
     (stop! [_] {:ok nil})
     (quit! [_] {:ok nil}))))

(defn- recording-view
  [seen]
  (reify ports/IBoardView
    (view-id [_] :fake)
    (show! [_ document] (swap! seen conj document) {:ok {:view :fake}})))

(defn- catalog
  [specs]
  (reify ports/IEngineCatalog
    (engine-specs [_] specs)))

(defn- ctx
  ([] (ctx {}))
  ([{:keys [answer requests shown specs]
     :or   {answer   {:ok canned}
            requests (atom [])
            shown    (atom [])
            specs    {:ok [{:id "fake" :path "/bin/false" :args [] :options {}}]}}}]
   {:engine-for (fn [id]
                  (cond
                    (:error specs)
                    specs

                    :else
                    (if-let [spec (if id
                                    (first (filter #(= (str id) (str (:id %)))
                                                   (:ok specs)))
                                    (first (:ok specs)))]
                      {:ok (fake-engine requests answer)}
                      {:error :chess/no-engine :engine id
                       :problem "the engine list holds no engine with that id"})))
    :view (recording-view shown)
    :catalog (catalog specs)}))

(defn- run
  ([params] (run (ctx) params))
  ([c params] ((:handler (tools/tool-def c)) params)))

(defn- body
  "The text of the single content item of a result."
  [result]
  (get-in result [:content 0 :text]))

(defn- parsed
  [result]
  (json/read-str (body result) :key-fn keyword))

;; ---------------------------------------------------------------------------
;; The tool definition

(deftest tool-def-shape
  (let [tool (tools/tool-def (ctx))]
    (is (= "chess" (:name tool)))
    (testing "the description says the engine calculates and the model explains"
      (is (str/includes? (:description tool) "engine calculates"))
      (is (str/includes? (:description tool) "you explain"))
      (is (< (count (str/split (:description tool) (re-pattern "\\s+"))) 120)))
    (testing "and lists every command"
      (doseq [c ["analyse" "position" "line" "annotate" "show" "engines"]]
        (is (str/includes? (:description tool) c))))
    (testing "the schema names the six commands and requires one"
      (is (= ["analyse" "position" "line" "annotate" "show" "engines"]
             (get-in tool [:inputSchema :properties "command" :enum])))
      (is (= ["command"] (get-in tool [:inputSchema :required]))))
    (testing "every documented property is present"
      (doseq [k ["fen" "moves" "multipv" "nodes" "movetime_ms" "depth"
                 "engine" "annotations" "headers" "comment"]]
        (is (contains? (get-in tool [:inputSchema :properties]) k) k)))
    (is (fn? (:handler tool)))))

;; ---------------------------------------------------------------------------
;; Every command once

(deftest position-through-the-handler
  (let [result (run {"command" "position" "moves" ["e4" "e5"]})]
    (is (not (:isError result)))
    (is (= "white" (:turn (parsed result))))
    (is (str/starts-with? (:board (parsed result)) "8 "))))

(deftest line-through-the-handler
  (let [result (run {"command" "line" "moves" ["e4" "e5" "Nf3"]})]
    (is (not (:isError result)))
    (is (= "1. e4 e5 2. Nf3" (:moves (parsed result))))))

(deftest analyse-through-the-handler
  (let [requests (atom [])
        result   (run (ctx {:requests requests})
                      {"command" "analyse" "multipv" 2 "nodes" 500})]
    (is (not (:isError result)))
    (testing "the engine got the root FEN, unmoved, and the limit"
      (is (= 1 (count @requests)))
      (is (= "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
             (:fen (first @requests))))
      (is (= {:nodes 500} (:limit (first @requests))))
      (is (= 2 (:multipv (first @requests)))))
    (testing "and the answer carries a line with SAN and an eval"
      (is (= "e4" (:best (parsed result))))
      (is (= "+0.31" (get-in (parsed result) [:lines 0 :eval]))))))

(deftest analyse-with-moves-hands-them-over-in-uci
  (let [requests (atom [])]
    (run (ctx {:requests requests}) {"command" "analyse" "moves" ["e4" "e5" "Nf3"]})
    (testing "the root stays the start and the moves are converted"
      (is (= "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
             (:fen (first @requests))))
      (is (= ["e2e4" "e7e5" "g1f3"] (:moves (first @requests)))))))

(deftest analyse-limit-spellings
  (let [requests (atom [])]
    (run (ctx {:requests requests}) {"command" "analyse" "movetime-ms" 250})
    (is (= {:movetime-ms 250} (:limit (first @requests))))
    (run (ctx {:requests requests}) {"command" "analyse" "depth" 7})
    (is (= {:depth 7} (:limit (last @requests))))))

(deftest annotate-through-the-handler
  (let [result (run {"command" "annotate"
                     "moves" ["e4" "e5"]
                     "annotations" [{"at" 1 "mark" "!" "comment" "best"
                                     "variations" [{"moves" ["d4"] "comment" "instead"}]}]})]
    (is (not (:isError result)))
    (let [pgn (:pgn (parsed result))]
      (is (str/includes? pgn "1. e4 $1 {best} ( 1. d4 {instead} )"))
      (is (str/includes? pgn "1... e5")))))

(deftest show-through-the-handler
  (let [shown  (atom [])
        result (run (ctx {:shown shown}) {"command" "show" "moves" ["e4"]
                                          "annotations" [{"at" 1 "mark" "!?"}]})]
    (is (not (:isError result)))
    (is (= 1 (count @shown)) "the view was shown the game")
    (is (str/includes? (get-in @shown [0 :pgn]) "$5"))))

(deftest engines-through-the-handler
  (let [result (run {"command" "engines"})]
    (is (not (:isError result)))
    (is (= [{:id "fake" :path "/bin/false" :args [] :options {}}] (parsed result)))))

;; ---------------------------------------------------------------------------
;; Key spellings

(deftest both-key-spellings-and-spellings-of-values
  (testing "string keys in snake_case"
    (is (not (:isError (run {"command" "position" "moves" ["e4"]})))))
  (testing "keyword keys in kebab-case"
    (is (not (:isError (run {:command "position" :moves ["e4"]})))))
  (testing "keyword keys in snake_case, and string keys in kebab-case"
    (is (not (:isError (run {:command "position" :movetime_ms 10 "moves" ["e4"]}))))
    (is (not (:isError (run {"command" "position" "multipv" 2 "moves" ["e4"]})))))
  (testing "a numeric string is read as a number"
    (let [requests (atom [])]
      (run (ctx {:requests requests}) {"command" "analyse" "depth" "6" "multipv" "3"})
      (is (= 6 (get-in (first @requests) [:limit :depth])))
      (is (= 3 (:multipv (first @requests)))))))

;; ---------------------------------------------------------------------------
;; Refusals

(deftest an-illegal-move-renders-an-error-result
  (let [result (run {"command" "line" "moves" ["e4" "e5" "Ke3"]})]
    (is (true? (:isError result)))
    (testing "the text starts with the qualified keyword"
      (is (str/starts-with? (body result) "chess/illegal-san: ")))
    (testing "and offers what was legal"
      (is (str/includes? (body result) "\nlegal: "))
      (is (str/includes? (body result) "Nf3")))))

(deftest an-invalid-fen-renders-an-error-result
  (let [result (run {"command" "position" "fen" "nope"})]
    (is (true? (:isError result)))
    (is (str/starts-with? (body result) "chess/invalid-fen: "))))

(deftest an-unknown-command-lists-the-valid-ones
  (doseq [params [{"command" "fork"} {"command" ""} {}]]
    (let [result (run params)]
      (is (true? (:isError result)))
      (doseq [c ["analyse" "position" "line" "annotate" "show" "engines"]]
        (is (str/includes? (body result) c))))))

(deftest a-refused-engine-renders-an-error-result
  (let [result (run (ctx {:specs {:error :chess/no-engine-list :path "/tmp/none.json"}})
                    {"command" "analyse"})]
    (is (true? (:isError result)))
    (is (str/starts-with? (body result) "chess/no-engine-list: "))))

(deftest a-throwing-engine-becomes-internal-not-a-throw
  (let [engine (reify ports/IEngine
                 (engine-id [_] "boom")
                 (start! [_] (throw (ex-info "start blew up" {})))
                 (analyse! [_ _] (throw (ex-info "search blew up" {})))
                 (stop! [_] {:ok nil})
                 (quit! [_] {:ok nil}))
        c      {:engine-for (fn [_] {:ok engine})
                :view (recording-view (atom []))
                :catalog (catalog {:ok []})}
        result (run c {"command" "analyse"})]
    (is (true? (:isError result)) "isError rather than a throw")
    (is (str/starts-with? (body result) "chess/internal: "))
    (is (str/includes? (body result) "search blew up"))))

(deftest an-unknown-engine-id-is-named
  (let [result (run {"command" "analyse" "engine" "stockfish"})]
    (is (true? (:isError result)))
    (is (str/starts-with? (body result) "chess/no-engine: "))))
