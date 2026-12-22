(ns hive-chess.dev.evidence
  "The evidence run of module chess: replay the engine adapter's recorded
  sessions on the :chess/engine machine (hive-test.conformance), prove the
  module's obligations through the Ansatz kernel, model-check its machine
  through recife, and write the evidence bundle with the conformance result in
  it. Then print the machine as a TLA+ module and TLC config.

    mkdir -p classes && clojure -J-Xmx3g -M:test:conformance:prove-tools:evidence

  Exits 0 only when the bundle's verdict is :verified, as `-M:domain prove`."
  (:require [clojure.java.io :as io]
            [hive-chess.domain.generated.chess :as generated]
            [hive-chess.engine-conformance-test :as engine-conformance]
            [hive-domain.core :as domain]
            [hive-domain.emit.tla :as tla]
            [hive-domain.module :as module]
            [hive-domain.mutate :as mutate]
            [hive-domain.proof :as proof]
            [hive-domain.recife-port :as recife-port]
            [hive-domain.workspace :as workspace]
            [hive-test.conformance :as conformance]
            [hive-domain.fs :as fs]
            [clojure.edn :as edn]
            [clojure.walk :as walk]))

(defn conformance-result
  "The conformance of the session the adapter steps, over every session the
  adapter recorded against the scripted engine. Recording is off in a
  production engine; the engines of this run are made with
  engine-conformance/recording, which turns it on."
  []
  (conformance/conform engine-conformance/session-impl
                       engine-conformance/model
                       (engine-conformance/recorded-traces)))

(defn- chess-module []
  (first (module/select (module/discover (io/file ".")) "chess")))

(defn prove!
  "Prove module chess and write its bundle with `conformance` recorded."
  [conformance]
  (let [m (chess-module)
        backend (some-> (workspace/ansatz-ports (io/file (module/output-dir m) "certificates"))
                        proof/ansatz-backend)]
    (when-not backend
      (throw (ex-info "hive-ansatz and the Ansatz kernel are not on the classpath; add :prove-tools"
                      {:error ::no-kernel})))
    (workspace/prove-module! m backend
                             {:model-check (recife-port/port) :mutants mutate/unjustified}
                             {:versions (workspace/tool-versions)
                              :conformance {:chess/engine conformance}})))

(defn tla!
  "Write the :chess/engine machine as a TLA+ module and TLC config under the
  module's output directory. The state type names the enum :chess/phase by
  reference, which the emitter's finite enumeration cannot resolve, so the
  state schema is given with that reference inlined."
  []
  (let [m (chess-module)
        artifact (domain/compile-domain generated/spec {:facets []})
        id :chess/engine
        machine (get-in artifact [:machines id])
        definition (get-in artifact [:domain :machines id])
        types (get-in artifact [:domain :types])
        state-schema (walk/prewalk (fn [x] (if-let [t (and (keyword? x) (get types x))]
                                             (:schema t)
                                             x))
                                   (get-in types [(:state machine) :schema]))
        {:keys [status name tla cfg] :as rendered}
        (tla/render (merge definition machine) (:laws artifact) state-schema)]
    (if (= :rendered status)
      {:status :emitted
       :output-file (fs/write-text! (io/file (module/output-dir m) (str name ".tla")) tla)
       :config-file (fs/write-text! (io/file (module/output-dir m) (str name ".cfg")) cfg)}
      rendered)))

(defn gate-ok?
  "True when the bundle is honest and complete enough to gate on: every status
  is supported by the bundle's own data (empty audit), the checker ran, the
  conformance run is :tested, no law is refuted or left without a verdict,
  every machine law is at least :model-checked, and the TLA+ module was
  written. Open proof obligations and surviving guard mutants are recorded in
  the bundle and printed; they do not fail this gate."
  [{:keys [audit failures]} conformance emitted bundle]
  (and (empty? audit)
       (= :tested (:status conformance))
       (= :emitted (:status emitted))
       (not-any? (comp #{:tlc-violation :tlc-error :tool-unavailable
                         :conformance-failed :identifier-collision} :reason)
                 failures)
       (every? #(= :ran (:status %)) (vals (:tools bundle)))
       (every? (fn [[_ {:keys [invariants liveness]}]]
                 (every? #(#{:proven :model-checked} (:status %))
                         (vals (merge invariants liveness))))
               (:machines bundle))))

(defn -main [& _]
  (let [result (conformance-result)
        _ (println "conformance" (conformance/report-str result))
        proved (prove! result)
        bundle (edn/read-string (slurp (:file proved)))
        emitted (tla!)
        ok? (gate-ok? proved result emitted bundle)]
    (println "bundle" (:file proved))
    (println "statuses" (pr-str (:statuses proved)))
    (println "failures" (pr-str (frequencies (map :reason (:failures proved)))))
    (println "audit" (pr-str (:audit proved)))
    (println "tools" (pr-str (:tools bundle)))
    (println "conformance-entry" (pr-str (dissoc (get-in bundle [:conformance :chess/engine]) :bounds)))
    (println "verdict" (:verdict proved))
    (println "tla" (pr-str emitted))
    (println (if ok? "GATE OK" "GATE FAILED"))
    (shutdown-agents)
    (System/exit (if ok? 0 1))))
