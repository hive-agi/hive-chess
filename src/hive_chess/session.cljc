(ns hive-chess.session
  "The engine session as the :chess/engine machine of the DomainSpec.

  An engine adapter holds one session state and asks `fire` before every
  command it sends and for every reply that changes the phase. The guards and
  updates are the ones generated from chess.proto, stepped by
  hive-domain.transition: there is no second copy of the rules here."
  (:require [hive-chess.domain.generated.chess :as generated]
            [hive-domain.transition :as transition]))

(def machine (get-in generated/spec [:machines :chess/engine]))

(def initial (:initial machine))

(def ^:private transitions
  (into {}
        (map (fn [[id declared]]
               [id (assoc declared :state-domain (:state-domain machine))]))
        (:transitions machine)))

(def transition-ids (set (keys transitions)))

(defn fire
  "Take transition `id` from `state`. {:ok next-state}, or the refusal
  {:error :chess/engine-refused :transition id :phase phase} when the
  machine's guard does not hold there."
  [state id]
  (if-let [declared (get transitions id)]
    (if-let [next-state (transition/step declared state {})]
      {:ok next-state}
      {:error :chess/engine-refused :transition id :phase (:phase state)
       :problem (str "the engine session does not allow " (name id)
                     " while it is " (name (:phase state)))})
    {:error :chess/unknown-transition :transition id}))

(defn phase [state] (:phase state))
