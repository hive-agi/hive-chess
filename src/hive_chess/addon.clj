(ns hive-chess.addon
  "The IAddon. Wiring only.

   Note what this namespace does NOT require: `hive-mcp`. hive-mcp is the
   host, a runtime rather than a dependency, and a load-time require on it
   would make the published jar unresolvable from a maven fetch. What the host
   needs from this addon is expressed as a contract,
   `hive-addon.protocol/IAddon`, and the host injects itself.

   `initialize!` deliberately does NOT launch an engine. A chess engine is a
   subprocess holding a GPU; mounting an addon must not pay for one that the
   session never uses, so engines are created on the first analyse that names
   them and kept per id until shutdown. The same holds for the view: Nibbler
   is only started by a show."
  (:require [hive-addon.protocol :as addon]
            [hive-chess.base.store :as store]
            [hive-chess.chat.ling :as ling]
            [hive-chess.engine.process :as process]
            [hive-chess.engine.shared :as shared]
            [hive-chess.ports :as ports]
            [hive-chess.study.store :as study-store]
            [hive-chess.tools :as tools]
            [hive-chess.view.control :as control]
            [hive-chess.view.events :as events]
            [hive-chess.view.nibbler :as nibbler]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def owner "hive.chess")

(def default-config
  "What holds when the host passes no config of its own.

   :engine-options caps Lc0's batch, because this engine usually runs beside
   the one Nibbler started on the same GPU: at the default batch a second Lc0
   fails with a CUDA out-of-memory on an 8 GB card.

   :engine-fallback is what the engine falls back to when even that fails (the
   card is full, or the CUDA backend throws): Lc0's CPU backend. It is some
   hundred times slower, so the node count is capped; the answer of a search
   that ran this way says so under `degraded`."
  {:engine-options  {"lc0" {"BackendOptions" "max_batch=64"}}
   :engine-fallback {"lc0" {:options   {"Backend" "eigen" "BackendOptions" ""}
                            :max-nodes 100}}})

;; ---------------------------------------------------------------------------
;; Engines, created on demand

(defn- spec-for
  "The catalog entry an analyse asked for. `id` nil means the default: the
   configured :engine, else the first spec the catalog lists."
  [specs id default-id]
  (let [wanted (or id default-id)]
    (if wanted
      (first (filter #(= (str wanted) (str (:id %))) specs))
      (first specs))))

(defn- ensure-engine
  "The engine for `id`, created once and kept. An error value names the
   engines file, because that is the file a user has to fix.

   The catalog entry is Nibbler's own; `:engine-options` of the addon config
   ({engine-id {option value}}) is laid over its options, and
   `:engine-fallback` ({engine-id {:options {...} :max-nodes n}}) becomes the
   engine's fallback. That is where a host sharing one GPU between Nibbler's
   engine and this one caps the batch size and names a CPU backend, without
   editing the list Nibbler owns.

   Creation is under a lock on the engine table: a client that sends several
   calls at once must get ONE engine per id. Without it each call made its
   own, every one launched a process, and all but the last were orphaned
   holding GPU memory."
  [state id]
  (let [{:keys [ready? catalog engines settings]} @state
        path (:engines-file settings)]
    (if-not ready?
      {:error :chess/no-engine :path path
       :problem "the addon is not initialized"}
      (let [listed (ports/engine-specs catalog)]
        (if (:error listed)
          (assoc listed :path path)
          (let [chosen (spec-for (:ok listed) id (:engine settings))]
            (cond
              (nil? chosen)
              {:error :chess/no-engine :engine id :path path
               :known (mapv :id (:ok listed))
               :problem (if (or id (:engine settings))
                          "the engine list holds no engine with that id"
                          "the engine list is empty")}

              :else
              (let [key      (str (:id chosen))
                    overlay  (get (:engine-options settings) key)
                    fallback (get (:engine-fallback settings) key)]
                (locking engines
                  (if-let [made (get @engines key)]
                    {:ok made}
                    (let [own    (process/engine (cond-> (update chosen :options merge overlay)
                                                   fallback (assoc :fallback fallback)))
                          ;; With a board window, its engine and this one share
                          ;; the GPU as under a mutex (hive-chess.engine.shared).
                          socket (:control-socket (:opts (:view @state)))
                          made   (if (and socket (not (false? (:share-gpu settings))))
                                   (shared/shared own
                                                  (fn [call args] (control/call! socket call args))
                                                  (or (:gpu-sharing settings) {}))
                                   own)]
                      (swap! engines assoc key made)
                      {:ok made})))))))))))

(defn- health-of
  "The health report body. Split out of the method so that its one catch
   covers every step, and so the report stays readable."
  [state]
  (let [{:keys [ready? catalog engines settings]} @state]
    (if-not ready?
      {:status :down :details {:initialized? false}}
      (let [listed  (ports/engine-specs catalog)
            known   (if (:error listed) [] (mapv :id (:ok listed)))
            created (if engines @engines {})
            phases  (into {} (map (fn [[id e]] [id (process/phase (shared/underlying e))]) created))
            live    (filter #{:idle :searching :stopping} (vals phases))]
        {:status (if (and (seq known) (seq live)) :ok :degraded)
         :details {:initialized? true
                   :engines-file  (:engines-file settings)
                   :engines-known known
                   :engines       phases
                   :reason        (cond
                                    (:error listed) (:error listed)
                                    (empty? known)  :chess/no-engine
                                    (empty? live)   :no-engine-started)
                   :hint          (cond
                                    (:error listed) "The engine list could not be read; Nibbler's engines.json is where engines come from."
                                    (empty? known)  "The engine list is empty; add an engine in Nibbler."
                                    (empty? live)   "No engine is running yet; the first analyse starts one.")}}))))

;; ---------------------------------------------------------------------------
;; The addon

(defrecord ChessAddon [state config]
  addon/IAddon

  (addon-id [_] owner)
  (addon-type [_] :external)
  (capabilities [_] #{:tools :health-reporting})

  (initialize! [_ cfg]
    (try
      (if (:ready? @state)
        {:success? true :already-initialized? true}
        (let [settings (merge config cfg)
              opts     (cond-> {}
                         (:engines-file settings) (assoc :engines-file (:engines-file settings))
                         (:command settings) (assoc :command (:command settings))
                         (:out-dir settings) (assoc :out-dir (:out-dir settings))
                         (:launch! settings) (assoc :launch! (:launch! settings))
                         (contains? settings :control-socket)
                         (assoc :control-socket (:control-socket settings)))
              ;; Nibbler is both ports: the engine list it already keeps is the
              ;; catalog, and the window it opens is the view.
              view     (nibbler/nibbler opts)
              base     (store/store (or (:base-dir settings) (store/default-dir)))
              ;; Studies outlive the process: they are files. The agent a
              ;; study talks to is the host's to give (:agent, any value
              ;; behind the ACP ports of propolis); without one, `session
              ;; do=ask` says so and every other verb works.
              studies-dir (or (:studies-dir settings) (study-store/default-dir))
              studies  (study-store/store studies-dir)
              ;; On hive-mcp the agent is a ling, unless the config gives
              ;; another (:agent) or turns it off (:ling-agent false). Where
              ;; the host is absent there is none.
              agent    (or (:agent settings)
                           (when (and (not (false? (:ling-agent settings)))
                                      (ling/available?))
                             (ling/ling-agent
                              (cond-> {:dir studies-dir}
                                (:agent-cwd settings)     (assoc :cwd (:agent-cwd settings))
                                (:agent-model settings)   (assoc :model (:agent-model settings))
                                (:agent-tier settings)    (assoc :tier (:agent-tier settings))
                                (:agent-presets settings) (assoc :presets (:agent-presets settings))
                                (:agent-turns settings)   (assoc :turns (:agent-turns settings))))))
              ctx      (cond-> {:engine-for (fn [id] (ensure-engine state id))
                                :view view
                                :catalog view
                                :base base
                                :studies studies}
                         agent (assoc :agent agent))
              ;; The window's chat box and its threats tick are heard on a
              ;; real window only: a host that brings its own :launch! has no
              ;; control socket, and :board-events false turns the listener
              ;; off. Each event is handled off the reading thread, because a
              ;; question takes as long as the agent does.
              socket   (:control-socket (:opts view))
              deaf     (when (and socket (not (false? (:board-events settings))))
                         (let [env (assoc (select-keys ctx [:studies :agent :view])
                                          :tell (fn [call args]
                                                  (control/call! socket call args)))]
                           (control/listen! socket
                                            (fn [event]
                                              (future (events/handle! env event))))))]
          ;; Nothing is launched here. The engine atom starts empty on purpose:
          ;; an engine exists once something asks for it.
          (reset! state {:ready?   true
                         :settings settings
                         :view     view
                         :catalog  view
                         :ctx      ctx
                         :deaf     deaf
                         :engines  (atom {})})
          {:success? true :errors []}))
      (catch Exception why-the-init-failed
        {:success? false
         :errors [(str "hive-chess failed to initialize: " (ex-message why-the-init-failed))]})))

  (shutdown! [_]
    (let [{:keys [engines deaf]} @state]
      ;; stop hearing the window before the engines go
      (when deaf (deaf))
      (doseq [engine (vals (if engines @engines {}))]
        ;; quit! is idempotent by contract; a double shutdown must not throw
        (try
          (ports/quit! engine)
          (catch Exception why-the-quit-failed
            (when why-the-quit-failed :ignored))))
      (when engines (reset! engines {})))
    (reset! state {:ready? false})
    nil)

  (tools [_]
    (let [{:keys [ready? ctx]} @state]
      (if ready?
        [(tools/tool-def ctx)]
        [])))

  (schema-extensions [_] {})

  (excluded-tools [_] #{})

  (hooks [_] {})

  ;; Health must never throw: a health check that dies reports nothing, and
  ;; that reads as a broken host rather than as an engine nobody started.
  (health [_]
    (try
      (health-of state)
      (catch Exception why-the-health-failed
        {:status :down
         :details {:initialized? true
                   :reason :chess/health-failed
                   :problem (ex-message why-the-health-failed)}}))))

(defn- user-config
  "The map in ~/.config/hive-chess/config.edn, or {} when there is none or it
   does not read as a map. This is where what belongs to one machine lives:
   the path of the Nibbler fork (:command), the engine to prefer. It must not
   live in the manifest, which is the same for every host."
  []
  (let [file (io/file (System/getProperty "user.home") ".config" "hive-chess" "config.edn")]
    (if (.isFile file)
      (try
        (let [read (edn/read-string (slurp file))]
          (if (map? read) read {}))
        (catch Exception why-the-config-was-unreadable
          (if why-the-config-was-unreadable {} {})))
      {})))

(defn addon-ctor
  "Host entry point. `config` may carry :engines-file, :engine, :command,
   :out-dir, :launch!, :control-socket, :engine-options, :engine-fallback and
   :base-dir (where the game base is kept; default ~/.local/share/hive-chess/base).
   The order of precedence is the user's ~/.config/hive-chess/config.edn, then
   `config` (the manifest), then `default-config`; anything still absent
   resolves to Nibbler's own defaults."
  [config]
  (->ChessAddon (atom {:ready? false}) (merge default-config config (user-config))))
