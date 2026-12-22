(ns hive-chess.session
  "The engine session as the :chess/engine machine of the DomainSpec.

  An engine adapter holds one session state and asks `fire` before every
  command it sends and for every reply that changes the phase. The guards and
  updates are the ones generated from chess.proto, read here as data: there is
  no second copy of the rules, only a small reader of the expressions they are
  written in. The conformance suite (test-conformance) holds that reader to
  the generator's own interpreter on every state and transition."
  (:require [hive-chess.domain.generated.chess :as generated]))

(def machine (get-in generated/spec [:machines :chess/engine]))

(def initial (:initial machine))

(def ^:private transitions (:transitions machine))

(def ^:private states
  "Every state the machine declares. A step never leaves this set."
  (set (:state-domain machine)))

(def transition-ids (set (keys transitions)))

(defn- value
  "The value of a guard or update expression in `state`. The vocabulary is what
  chess.proto uses; anything else is a spec this reader does not know, and it
  throws instead of guessing."
  [state expression]
  (if-not (vector? expression)
    expression
    (let [[op & args] expression]
      (case op
        :var (if (= [:state] args)
               state
               (throw (ex-info "unknown variable in the engine machine"
                               {:expression expression})))
        :get (get (value state (first args)) (second args))
        :=   (apply = (map #(value state %) args))
        :in  (contains? (second args) (value state (first args)))
        :and (every? #(value state %) args)
        (throw (ex-info "unknown operator in the engine machine"
                        {:expression expression}))))))

(defn- step
  "The state after `declared` fires in `state`, or nil when its guard does not
  hold there. Every update reads the state before the step."
  [{:keys [guard updates]} state]
  (when (and (contains? states state) (true? (value state guard)))
    (let [next-state (into state
                           (map (fn [[field expression]]
                                  [field (value state expression)]))
                           updates)]
      (when (contains? states next-state)
        next-state))))

(defn fire
  "Take transition `id` from `state`. {:ok next-state}, or the refusal
  {:error :chess/engine-refused :transition id :phase phase} when the
  machine's guard does not hold there."
  [state id]
  (if-let [declared (get transitions id)]
    (if-let [next-state (step declared state)]
      {:ok next-state}
      {:error :chess/engine-refused :transition id :phase (:phase state)
       :problem (str "the engine session does not allow " (name id)
                     " while it is " (name (:phase state)))})
    {:error :chess/unknown-transition :transition id}))

(defn phase [state] (:phase state))
