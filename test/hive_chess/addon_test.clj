(ns hive-chess.addon-test
  "The addon contract: it must mount without launching anything, publish one
   tool, report health before and after, and shut down twice."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as addon]
            [hive-chess.addon :as chess-addon]))

(defn- temp-engines-file
  "An engines list in a temp directory. The path is a fake program, so an
   engine created from it would fail to launch if anything did launch."
  []
  (let [dir  (io/file (System/getProperty "java.io.tmpdir")
                      (str "hive-chess-addon-" (System/nanoTime)))
        file (io/file dir "engines.json")]
    (.mkdirs dir)
    (spit file "{\"/nowhere/lc0-fake\": {\"args\": [], \"options\": {}}}")
    (.deleteOnExit file)
    (str file)))

(defn- ctor
  []
  ;; :board-events false: a mounted addon listens to the board window's chat
  ;; box, and a test must never reach a window that happens to be open.
  (chess-addon/addon-ctor {:engines-file (temp-engines-file)
                           :out-dir (str (System/getProperty "java.io.tmpdir"))
                           :studies-dir (str (System/getProperty "java.io.tmpdir")
                                             "/hive-chess-addon-studies-" (System/nanoTime))
                           :board-events false
                           ;; Nor its control socket: an analyse shares the GPU with
                           ;; the window behind it, and would pause a real one.
                           :control-socket (str (System/getProperty "java.io.tmpdir")
                                                "/hive-chess-no-window-" (System/nanoTime) ".sock")}))

(deftest addon-ctor-answers-an-addon
  (let [a (ctor)]
    (is (satisfies? addon/IAddon a))
    (is (= "hive.chess" (addon/addon-id a)))
    (is (= :external (addon/addon-type a)))
    (is (= #{:tools :health-reporting} (addon/capabilities a)))))

(deftest tools-before-init-is-empty
  (is (= [] (addon/tools (ctor)))))

(deftest health-before-init-is-down-and-does-not-throw
  (let [report (addon/health (ctor))]
    (is (= :down (:status report)))
    (is (false? (get-in report [:details :initialized?])))))

(deftest initialize-launches-nothing
  (let [a      (ctor)
        result (addon/initialize! a {})]
    (is (true? (:success? result)))
    (testing "the catalog is known, but no engine was created and none has a phase"
      (is (empty? (get-in (addon/health a) [:details :engines])))
      (is (= ["lc0-fake"] (get-in (addon/health a) [:details :engines-known]))))
    (testing "the first analyse is what creates one"
      ((:handler (first (addon/tools a))) {"command" "analyse"})
      (is (= ["lc0-fake"] (keys (get-in (addon/health a) [:details :engines])))))))

(deftest initialize-is-idempotent
  (let [a (ctor)]
    (addon/initialize! a {})
    (is (true? (:already-initialized? (addon/initialize! a {}))))))

(deftest tools-publishes-one-tool-named-chess
  (let [a (ctor)]
    (addon/initialize! a {})
    (let [defs (addon/tools a)]
      (is (= 1 (count defs)))
      (is (= "chess" (:name (first defs))))
      (is (fn? (:handler (first defs)))))))

(deftest health-after-init-reports-the-engines-file
  (let [a (ctor)]
    (addon/initialize! a {})
    (let [report (addon/health a)]
      (is (contains? #{:ok :degraded} (:status report)))
      (is (= ["lc0-fake"] (get-in report [:details :engines-known]))))))

(deftest health-of-a-missing-engine-list-is-degraded
  (let [a (chess-addon/addon-ctor {:engines-file "/nowhere/engines.json"})]
    (addon/initialize! a {})
    (let [report (addon/health a)]
      (is (= :degraded (:status report)))
      (is (= :chess/no-engine-list (get-in report [:details :reason])))
      (is (= [] (get-in report [:details :engines-known]))))))

(deftest health-never-throws-on-a-broken-config
  (let [a (chess-addon/addon-ctor {:engines-file nil})]
    (addon/initialize! a {})
    (is (contains? #{:ok :degraded :down} (:status (addon/health a))))))

(deftest shutdown-is-safe-twice
  (let [a (ctor)]
    (addon/initialize! a {})
    (is (nil? (addon/shutdown! a)))
    (is (nil? (addon/shutdown! a)))
    (is (= :down (:status (addon/health a))))
    (is (= [] (addon/tools a)))))

(deftest shutdown-without-init-is-safe
  (is (nil? (addon/shutdown! (ctor)))))

(deftest the-handler-answers-an-engine-refusal-not-a-throw
  (let [a (ctor)]
    (addon/initialize! a {})
    ;; The fake path does not exist, so the engine fails to launch and the
    ;; failure has to arrive as a result.
    (let [result ((:handler (first (addon/tools a))) {"command" "analyse"})]
      (is (true? (:isError result)))
      (is (string? (get-in result [:content 0 :text]))))))
