(ns hive-chess.session-equivalence-test
  "hive-chess.session reads the machine's expressions itself, so that the
  library needs no generator at runtime. Here that reader is compared with
  hive-domain.transition, the interpreter of the generator, on every declared
  state and every transition: the machine is finite, so this is all of it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.session :as session]
            [hive-domain.transition :as transition]))

(defn- reference
  "What the generator's interpreter answers for `id` in `state`: the next
  state, or nil."
  [state id]
  (transition/step (assoc (get-in session/machine [:transitions id])
                          :state-domain (:state-domain session/machine))
                   state {}))

(deftest the-session-steps-as-the-generator-does
  (let [cases (for [state (:state-domain session/machine)
                    id    session/transition-ids]
                [state id])]
    (is (= 64 (count cases)) "eight states by eight transitions")
    (doseq [[state id] cases]
      (testing (str id " from " state)
        (is (= (reference state id) (:ok (session/fire state id))))))
    (testing "the comparison saw both answers"
      (is (some (fn [[state id]] (reference state id)) cases))
      (is (some (fn [[state id]] (nil? (reference state id))) cases)))))

(deftest a-state-outside-the-machine-is-refused
  (let [stray {:phase :searching :position-set false :bestmove-owed 1}]
    (doseq [id session/transition-ids]
      (is (nil? (reference stray id)))
      (is (= :chess/engine-refused (:error (session/fire stray id)))))))
