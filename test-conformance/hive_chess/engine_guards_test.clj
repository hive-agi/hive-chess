(ns hive-chess.engine-guards-test
  "Every conjunct of every guard of the :chess/engine machine is there for a
  law: drop one and some law of the spec refutes the weakened machine."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.engine-conformance-test :refer [compiled-machine]]
            [hive-domain.mutate :as mutate]))

(defn- survivors
  "The transitions with a guard conjunct that no law of `machine` defends."
  [machine]
  (into (sorted-set) (map :transition) (mutate/unjustified machine)))

(deftest no-guard-can-be-weakened-unnoticed
  (is (seq (mutate/guard-mutants compiled-machine)))
  (is (= #{} (survivors compiled-machine))))

(deftest the-step-laws-are-what-justifies-three-guards
  (testing "the invariants alone do not see these moves"
    (is (= #{:chess/best-move :chess/crash :chess/go}
           (survivors (dissoc compiled-machine :relations))))))
