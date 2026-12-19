(ns hive-chess.engine-conformance-test
  "The steps the UCI process adapter actually takes, recorded as traces of the
  :chess/engine machine, replayed by hive-test.conformance against the machine
  compiled from the DomainSpec. A step the machine does not allow from where
  the adapter was is a :bad-trace; a session step that answers another state
  than the machine is a :mismatch."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-chess.domain.generated.chess :as generated]
            [hive-chess.engine.process :as process]
            [hive-chess.ports :as ports]
            [hive-chess.session :as session]
            [hive-domain.core :as domain]
            [hive-domain.stateful :as stateful]
            [hive-test.conformance :as conformance]))

(def ^:private script
  (.getAbsolutePath (io/file "test/resources" "fake-uci.sh")))

(def recording
  "Engine opts that make the adapter record its steps for `process/traces`."
  {:record-traces? true})

(defn- fake [mode & [opts]]
  (process/engine {:id "fake" :path "bash" :args [script mode]}
                  (merge recording opts)))

(def compiled-machine
  "The :chess/engine machine as hive-domain compiles it from the spec."
  (get-in (domain/compile-domain generated/spec {}) [:machines :chess/engine]))

(def model
  "The compiled machine as a hive-test.stateful Machine: one command per
  transition, its guard as :pre and its updates as :next."
  (stateful/machine compiled-machine))

(def session-impl
  "The session the adapter steps, as a conformance implementation."
  {:init     (fn [] session/initial)
   :commands (into {}
                   (map (fn [id] [id (fn [state _input]
                                       (let [{:keys [ok error]} (session/fire state id)]
                                         (or ok (throw (ex-info "session refused a step the model allows"
                                                                {:transition id :error error})))))]))
                   session/transition-ids)
   :abstract identity})

(defn- run-scenario!
  "Drive one fake engine through `f`, quit it, and answer its traces."
  [mode opts f]
  (let [engine (fake mode opts)]
    (try (f engine)
         (finally (ports/quit! engine)))
    (process/traces engine)))

(defn recorded-traces
  "Every session of the adapter over the scripted engine: two searches on one
  process, a search stopped at its budget, an engine that dies mid-search and
  is relaunched, a launch that fails, a stop refused at rest. Every engine is
  made with `recording` on."
  []
  (vec (concat
        (run-scenario! "ok" {}
                       (fn [e]
                         (ports/analyse! e {:fen :startpos :limit {:nodes 10}})
                         (ports/analyse! e {:fen :startpos :limit {:nodes 10}})))
        (run-scenario! "slow" {:search-timeout-ms 300}
                       (fn [e] (ports/analyse! e {:fen :startpos :limit {:nodes 10}})))
        (run-scenario! "die" {}
                       (fn [e] (ports/analyse! e {:fen :startpos :limit {:nodes 10}})))
        (let [engine (process/engine {:id "none" :path "/nonexistent/uci-engine" :args []}
                                     recording)]
          (try (ports/analyse! engine {:fen :startpos :limit {:nodes 10}})
               (finally (ports/quit! engine)))
          (process/traces engine))
        (run-scenario! "ok" {}
                       (fn [e]
                         (ports/start! e)
                         (ports/stop! e))))))

(deftest the-compiled-machine-starts-where-the-session-starts
  (is (= session/initial ((:init model))))
  (is (= session/transition-ids (set (keys (:commands model))))))

(deftest the-adapter-only-takes-steps-the-machine-allows
  (let [traces (recorded-traces)
        result (conformance/conform session-impl model traces)]
    (testing "every recorded session is a run of the machine and replays on the session"
      (is (= :tested (:status result)) (conformance/report-str result)))
    (testing "the scenarios exercise every transition of the machine"
      (is (empty? (:uncovered result)) (conformance/report-str result)))
    (testing "something was replayed"
      (is (<= 5 (:traces result)))
      (is (pos? (:steps result))))))

(deftest a-step-the-machine-forbids-is-caught
  (testing "go straight after launch, with no handshake and no position"
    (let [bad {:init session/initial
               :steps [{:command :chess/launch :input {}
                        :state-after {:phase :handshake :position-set false :bestmove-owed 0}}
                       {:command :chess/go :input {}
                        :state-after {:phase :searching :position-set false :bestmove-owed 1}}]}
          result (conformance/conform session-impl model [bad])]
      (is (= :failed (:status result)))
      (is (= :bad-trace (get-in result [:failure :reason])))
      (is (= :not-enabled (get-in result [:failure :rule]))))))

(deftest every-state-the-model-reaches-conforms
  (let [result (conformance/check session-impl model {:seeds (vec (range 16)) :walk-length 24})]
    (is (= :tested (:status result)) (conformance/report-str result))
    (is (empty? (:uncovered result)))))
