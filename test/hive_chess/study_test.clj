(ns hive-chess.study-test
  "Explaining a game and studying the base, end to end: through the service,
  the store on disk and the tool handler. The engine and the view are
  doubles; the base is a real store in a temp directory."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.base.store :as store]
            [hive-chess.ports :as ports]
            [hive-chess.service :as service]
            [hive-chess.themes :as themes]
            [hive-chess.tools :as tools]))

(def opera-pgn
  (str "[Event \"Opera\"]\n[Site \"Paris\"]\n[Date \"1858.11.02\"]\n[Round \"?\"]\n"
       "[White \"Paul Morphy\"]\n[Black \"Duke Karl and Count Isouard\"]\n"
       "[Result \"1-0\"]\n\n"
       "1. e4 e5 2. Nf3 d6 3. d4 Bg4 4. dxe5 Bxf3 5. Qxf3 dxe5 6. Bc4 Nf6 7. Qb3 Qe7 "
       "8. Nc3 c6 9. Bg5 b5 10. Nxb5 cxb5 11. Bxb5+ Nbd7 12. O-O-O Rd8 13. Rxd7 Rxd7 "
       "14. Rd1 Qe6 15. Bxd7+ Nxd7 16. Qb8+ Nxb8 17. Rd8# 1-0\n"))

(def scholars ["e4" "e5" "Qh5" "Nc6" "Bc4" "Nf6" "Qxf7#"])

(defn- temp-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "hive-chess-study-" (System/nanoTime)))]
    (.mkdirs dir)
    (str dir)))

(defn- filled-base
  "A store holding the three fixture games and the Opera game."
  ([] (filled-base (temp-dir)))
  ([dir]
   (let [base (store/store dir)]
     (ports/import-games! base {:pgn (slurp (io/resource "base-fixture.pgn"))})
     (ports/import-games! base {:pgn opera-pgn})
     base)))

(defn- opera-id [base]
  (get-in (service/find-games base {:white "morphy"}) [:ok :games 0 :id]))

(defn- scripted-engine
  "An IEngine whose line for a request is (script number-of-moves), or the
  refusal `script` is when it is one; every request is kept in `seen`."
  [seen script]
  (reify ports/IEngine
    (engine-id [_] "fake")
    (start! [_] {:ok {:name "Fake" :author "test" :options {}}})
    (analyse! [_ request]
      (swap! seen conj request)
      (if (map? script)
        script
        {:ok {:engine "fake" :lines [(script (count (:moves request)))]}}))
    (stop! [_] {:ok nil})
    (quit! [_] {:ok nil})))

(defn- blunder-script
  "Level everywhere, except that after 3... Nf6 White mates in one, and before
  it the engine wanted 3... g6."
  [played]
  (case played
    5 {:multipv 1 :score {:kind :cp :value 0} :pv ["g7g6"]}
    6 {:multipv 1 :score {:kind :mate :value 1} :pv ["h5f7"]}
    {:multipv 1 :score {:kind :cp :value 0} :pv []}))

;; ---------------------------------------------------------------------------
;; The service: threats and explain

(deftest threats-of-a-position
  (let [answer (:ok (service/threats {:moves (vec (butlast scholars))}))]
    (is (= "white" (:turn answer)))
    (is (false? (:check answer)))
    (is (= ["Qxf7#"] (get-in answer [:to-move :mates])))
    (is (= "white" (get-in answer [:to-move :side])))
    (is (= "black" (get-in answer [:threats :side])))
    (is (= "Nxh5" (get-in answer [:threats :captures 0 :san])))
    (is (str/includes? (:comment answer) "Qxf7# (mate)")))
  (testing "a refusal of the position is the answer"
    (is (= :chess/illegal-san (:error (service/threats {:moves ["e4" "Ke3"]}))))))

(deftest explain-comments-every-move-without-an-engine
  (let [answer (:ok (service/explain nil {:moves scholars}))
        plies  (:plies answer)]
    (is (= 7 (count plies)))
    (is (= ["1. e4" "1... e5" "2. Qh5" "2... Nc6" "3. Bc4" "3... Nf6" "4. Qxf7#"]
           (mapv :move plies)))
    (is (every? #(not (str/blank? (:comment %))) plies))
    (is (not-any? :eval plies))
    (testing "the threat of the move that made it is in the row and in the PGN"
      (is (= ["Qxf7#" "Bxf7+ (wins the pawn on f7)"] (:new (nth plies 4))))
      (is (str/includes? (:pgn answer) "3. Bc4 {Develops the bishop to c4. Threatens mate: Qxf7#.")))
    (testing "the last comment is the mate"
      (is (str/ends-with? (:comment (last plies)) "Checkmate.")))))

(deftest explain-keeps-the-requests-own-annotations-above
  (let [answer (:ok (service/explain nil {:moves scholars
                                          :annotations [{:at 6 :mark "?"
                                                         :comment "Misses the threat."}]}))]
    (is (str/includes? (:pgn answer) "3... Nf6 $2 {Misses the threat.\nDevelops the knight to f6."))
    (testing "an annotation of a move the line does not have is refused"
      (is (= :chess/annotation-out-of-range
             (:error (service/explain nil {:moves scholars
                                           :annotations [{:at 9 :comment "x"}]})))))))

(deftest explain-with-an-engine-adds-evals-marks-and-its-choice
  (let [seen   (atom [])
        answer (:ok (service/explain (scripted-engine seen blunder-script)
                                     {:moves scholars :nodes 10}))
        plies  (:plies answer)]
    (testing "every position but the mate is searched once, with the limit"
      (is (= [0 1 2 3 4 5 6] (mapv (comp count :moves) @seen)))
      (is (every? #(= {:nodes 10} (:limit %)) @seen)))
    (testing "a level move is given its evaluation and no mark"
      (is (= "0.00" (:eval (first plies))))
      (is (nil? (:mark (first plies))))
      (is (str/ends-with? (:comment (first plies)) "Engine: 0.00.")))
    (testing "the move that allows mate is marked, with what the engine wanted"
      (let [blunder (nth plies 5)]
        (is (= "??" (:mark blunder)))
        (is (= "g6" (:best blunder)))
        (is (= "+M1" (:eval blunder)))
        (is (str/ends-with? (:comment blunder) "Engine: +M1; it preferred g6 (0.00)."))))
    (testing "the mating move has no position after it to judge"
      (is (nil? (:eval (last plies)))))
    (testing "the mark and the engine's choice are in the PGN"
      (is (str/includes? (:pgn answer) "3... Nf6 $4"))
      (is (str/includes? (:pgn answer) "g6 {the engine's choice}")))))

(deftest explain-does-not-search-without-a-limit
  (let [seen (atom [])]
    (is (:ok (service/explain (scripted-engine seen blunder-script) {:moves scholars})))
    (is (empty? @seen))))

(deftest explain-answers-the-engines-refusal
  (let [refusal (service/explain (scripted-engine (atom []) {:error :chess/engine-died
                                                             :problem "gone"})
                                 {:moves scholars :depth 4})]
    (is (= :chess/engine-died (:error refusal)))
    (is (= 0 (:ply refusal)))))

(deftest a-request-mark-wins-over-the-engines
  (let [answer (:ok (service/explain (scripted-engine (atom []) blunder-script)
                                     {:moves scholars :nodes 10
                                      :annotations [{:at 6 :mark "?!"}]}))]
    (is (str/includes? (:pgn answer) "3... Nf6 $6"))))

;; ---------------------------------------------------------------------------
;; The service over a base: themes, study, survey

(deftest themes-of-the-base
  (let [base   (filled-base)
        answer (:ok (service/themes base {}))]
    (is (= 4 (:games answer)))
    (is (some #(= {:theme :queen-sacrifice :games 1 :occurrences 1}
                  (select-keys % [:theme :games :occurrences]))
              (:themes answer)))
    (is (some #{"smothered-mate"} (:known answer)))))

(deftest themes-of-one-game
  (let [base   (filled-base)
        answer (:ok (service/themes base {:game (opera-id base)}))]
    (is (= "Paul Morphy" (get-in answer [:game :white])))
    (is (= [:pin :sacrifice :pin :sacrifice :queen-sacrifice :checkmate]
           (mapv :theme (:themes answer))))
    (is (= :chess/no-game (:error (service/themes base {:game "nope"}))))))

(deftest study-finds-the-games-of-a-theme
  (let [base   (filled-base)
        answer (:ok (service/study base {:theme "queen-sacrifice"}))]
    (is (= 1 (:total answer)))
    (is (= {:game (opera-id base) :white "Paul Morphy" :ply 31 :at 30 :san "Qb8+"}
           (select-keys (first (:occurrences answer)) [:game :white :ply :at :san])))
    (testing "the filters of find-games narrow it"
      (is (= 0 (:total (:ok (service/study base {:theme "checkmate" :white "lovelace"})))))
      (is (= 1 (:total (:ok (service/study base {:theme "checkmate" :player "morphy"}))))))
    (testing "and so does a position the game passed through"
      (is (= 1 (:total (:ok (service/study base {:theme "checkmate"
                                                 :moves ["e4" "e5" "Nf3" "d6"]})))))
      (is (= 0 (:total (:ok (service/study base {:theme "checkmate" :moves ["d4"]}))))))
    (testing "an unknown theme and an illegal position are refused"
      (is (= :chess/unknown-theme (:error (service/study base {:theme "zugzwang"}))))
      (is (= :chess/illegal-san
             (:error (service/study base {:theme "pin" :moves ["Ke3"]})))))))

(deftest a-position-is-reached-by-any-move-order
  (let [base (filled-base)]
    (testing "1. Nf3 e5?? is not it, but 1. e4 e5 2. Nf3 by another order of White's moves is"
      (is (= 3 (:games (:ok (service/survey base {:moves ["e4" "e5" "Nf3"]})))))
      (is (= 2 (:games (:ok (service/survey base {:moves ["e4" "e5" "Nf3" "Nc6"]}))))))))

(deftest survey-of-a-selection
  (let [base   (filled-base)
        answer (:ok (service/survey base {:white "morphy"}))]
    (is (= 1 (:games answer)))
    (is (= 4 (:base answer)))
    (is (= {:what "White castles queenside" :games 1 :share 100 :base 25 :lift 4.0}
           (first (filter #(= "White castles queenside" (:what %)) (:castling answer)))))
    (is (seq (:distinctive answer)))
    (is (every? #(<= 1.5 (:lift %)) (:distinctive answer)))
    (testing "the whole base, when nothing selects"
      (is (= 4 (:games (:ok (service/survey base {}))))))
    (testing "the games that show a theme"
      (is (= 1 (:games (:ok (service/survey base {:theme "sacrifice"})))))
      (is (= :chess/unknown-theme (:error (service/survey base {:theme "nope"})))))
    (testing "the snapshot ply is the request's"
      (is (= 6 (:at (:ok (service/survey base {:at 6}))))))))

;; ---------------------------------------------------------------------------
;; The store keeps what it found

(deftest the-store-keeps-the-themes-on-disk
  (let [dir   (temp-dir)
        base  (filled-base dir)
        found (:ok (ports/game-themes base))
        file  (io/file dir "themes.edn")]
    (is (= 4 (count found)))
    (is (.isFile file))
    (is (= {:version themes/version :themes found} (edn/read-string (slurp file))))
    (testing "another store over the directory reads them instead of replaying"
      (let [id (opera-id base)]
        (spit file (pr-str {:version themes/version
                            :themes (assoc found id [{:theme :fork :ply 1}])}))
        (is (= [{:theme :fork :ply 1}]
               (get (:ok (ports/game-themes (store/store dir))) id)))))
    (testing "what other detectors wrote is dropped and found again"
      (spit file (pr-str {:version -1 :themes {}}))
      (is (= found (:ok (ports/game-themes (store/store dir)))))
      (is (= themes/version (:version (edn/read-string (slurp file))))))
    (testing "a file that does not read is found again too"
      (spit file "{:version")
      (is (= found (:ok (ports/game-themes (store/store dir))))))))

(deftest an-import-is-seen-by-the-themes
  (let [base (store/store (temp-dir))]
    (ports/import-games! base {:pgn (slurp (io/resource "base-fixture.pgn"))})
    (is (= 3 (count (:ok (ports/game-themes base)))))
    (ports/import-games! base {:pgn opera-pgn})
    (is (= 4 (count (:ok (ports/game-themes base)))))
    (is (= 1 (:total (:ok (service/study base {:theme "queen-sacrifice"})))))))

;; ---------------------------------------------------------------------------
;; The tool handler

(defn- recording-view [seen]
  (reify ports/IBoardView
    (view-id [_] :fake)
    (show! [_ document] (swap! seen conj document) {:ok {:view :fake}})))

(defn- ctx
  "A tool ctx over a filled base, with the engine requests under :requests
  and what was shown under :shown."
  []
  (let [requests (atom [])
        shown    (atom [])]
    {:engine-for (fn [_] {:ok (scripted-engine requests blunder-script)})
     :view       (recording-view shown)
     :catalog    (reify ports/IEngineCatalog (engine-specs [_] {:ok []}))
     :base       (filled-base)
     :requests   requests
     :shown      shown}))

(defn- run [c params] ((:handler (tools/tool-def c)) params))

(defn- body [result] (get-in result [:content 0 :text]))

(defn- parsed [result] (json/read-str (body result) :key-fn keyword))

(deftest the-tool-offers-the-commands
  (let [tool (tools/tool-def (ctx))]
    (doseq [command ["threats" "explain" "themes" "study" "survey"]]
      (is (some #{command} tools/commands) command)
      (is (str/includes? (:description tool) command) command))
    (doseq [property ["explain" "theme" "side" "won" "limit"]]
      (is (contains? (get-in tool [:inputSchema :properties]) property) property))))

(deftest threats-through-the-handler
  (let [result (run (ctx) {"command" "threats" "moves" (vec (butlast scholars))})]
    (is (not (:isError result)))
    (is (= ["Qxf7#"] (get-in (parsed result) [:to-move :mates])))))

(deftest explain-through-the-handler
  (let [c      (ctx)
        result (run c {"command" "explain" "moves" scholars})]
    (is (not (:isError result)))
    (is (= 7 (count (:plies (parsed result)))))
    (testing "no engine is asked without a search limit"
      (is (empty? @(:requests c))))
    (testing "with one, every position is searched"
      (let [searched (parsed (run c {"command" "explain" "moves" scholars "nodes" 10}))]
        (is (= 7 (count @(:requests c))))
        (is (= "??" (get-in searched [:plies 5 :mark])))))))

(deftest explain-a-game-of-the-base-carries-its-tags
  (let [c      (ctx)
        result (run c {"command" "explain" "game" (opera-id (:base c))})]
    (is (= 33 (count (:plies (parsed result)))))
    (is (str/includes? (:pgn (parsed result)) "[White \"Paul Morphy\"]"))
    (is (str/includes? (:pgn (parsed result)) "[Result \"1-0\"]"))))

(deftest show-with-explain-puts-a-comment-on-every-move
  (let [c      (ctx)
        result (run c {"command" "show" "game" (opera-id (:base c)) "at" 30
                       "explain" true
                       "annotations" [{"at" 31 "comment" "The point."}]})
        shown  (first @(:shown c))]
    (is (not (:isError result)))
    (is (= 30 (:at shown)))
    (is (= (set (range 1 34)) (set (keys (:comments shown)))))
    (testing "the request's comment is above the generated one"
      (is (str/starts-with? (get (:comments shown) 31) "The point.\nQueen to b8.")))
    (testing "the threats are in the comment the board shows"
      (is (str/includes? (get (:comments shown) 11) "Threatens mate: Qxf7#.")))
    (testing "no engine is asked without a search limit"
      (is (empty? @(:requests c))))))

(deftest show-without-explain-is-as-before
  (let [c (ctx)]
    (run c {"command" "show" "moves" ["e4" "e5"]})
    (is (nil? (:comments (first @(:shown c)))))
    (testing "a search limit alone does not start the engine"
      (run c {"command" "show" "moves" ["e4" "e5"] "nodes" 10})
      (is (empty? @(:requests c))))))

(deftest themes-study-and-survey-through-the-handler
  (let [c  (ctx)
        id (opera-id (:base c))]
    (testing "themes"
      (let [answer (parsed (run c {"command" "themes"}))]
        (is (= 4 (:games answer)))
        (is (some #(= "queen-sacrifice" (:theme %)) (:themes answer)))))
    (testing "themes of one game"
      (is (= "checkmate"
             (:theme (last (:themes (parsed (run c {"command" "themes" "game" id}))))))))
    (testing "study, narrowed by side and by who won"
      (let [answer (parsed (run c {"command" "study" "theme" "queen_sacrifice"
                                   "side" "white" "won" true "limit" 5}))]
        (is (= 1 (:total answer)))
        (is (= {:game id :at 30 :san "Qb8+"}
               (select-keys (first (:occurrences answer)) [:game :at :san])))))
    (testing "survey"
      (let [answer (parsed (run c {"command" "survey" "white" "morphy" "at" 20}))]
        (is (= 1 (:games answer)))
        (is (= 20 (:at answer)))
        (is (seq (:distinctive answer)))))
    (testing "an unknown theme is an error result naming the known ones"
      (let [result (run c {"command" "study" "theme" "zugzwang"})]
        (is (true? (:isError result)))
        (is (str/starts-with? (body result) "chess/unknown-theme: "))
        (is (str/includes? (body result) "back-rank-mate"))))))

(deftest the-study-commands-say-so-without-a-base
  (let [bare (dissoc (ctx) :base)]
    (doseq [command ["themes" "study" "survey"]]
      (let [result (run bare {"command" command "theme" "fork"})]
        (is (true? (:isError result)) command)
        (is (str/starts-with? (body result) "chess/no-base") command)))))
