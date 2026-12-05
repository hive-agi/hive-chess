(ns hive-chess.session-test
  "The :chess/engine machine as session.cljc exposes it: the guards, the
  updates and the refusals, with no process anywhere."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-chess.session :as session]))

(defn- ok
  "Fire `id` from `state`, asserting that the machine allows it, and answer the
  next state."
  [state id]
  (let [result (session/fire state id)]
    (is (map? (:ok result)) (str "expected " id " to be allowed, got " result))
    (:ok result)))

(defn- ready-state
  "The session at rest with a position set, reached through the whole
  handshake, so a test can start a search from it."
  []
  (-> session/initial (ok :chess/launch) (ok :chess/ready) (ok :chess/set-position)))

(deftest initial-state-is-down
  (is (= {:phase :down :position-set false :bestmove-owed 0} session/initial))
  (is (= :down (session/phase session/initial)))
  (testing "the machine declares the transitions the adapter uses"
    (is (= #{:chess/launch :chess/ready :chess/set-position :chess/go :chess/stop
             :chess/best-move :chess/crash :chess/quit}
           session/transition-ids))))

(deftest the-happy-path
  (testing "launch reaches the handshake"
    (let [launched (ok session/initial :chess/launch)]
      (is (= :handshake (session/phase launched)))
      (is (false? (:position-set launched)))
      (testing "ready reaches idle with nothing owed"
        (let [ready (ok launched :chess/ready)]
          (is (= :idle (session/phase ready)))
          (is (false? (:position-set ready)))
          (is (zero? (:bestmove-owed ready)))
          (testing "set-position marks the position"
            (let [positioned (ok ready :chess/set-position)]
              (is (true? (:position-set positioned)))
              (testing "go starts a search that owes its bestmove"
                (let [searching (ok positioned :chess/go)]
                  (is (= :searching (session/phase searching)))
                  (is (= 1 (:bestmove-owed searching)))
                  (testing "stop moves to stopping, still owing the bestmove"
                    (let [stopping (ok searching :chess/stop)]
                      (is (= :stopping (session/phase stopping)))
                      (is (= 1 (:bestmove-owed stopping)))
                      (testing "best-move ends the search and is accepted from stopping"
                        (let [idle (ok stopping :chess/best-move)]
                          (is (= :idle (session/phase idle)))
                          (is (zero? (:bestmove-owed idle)))
                          (testing "quit clears the position and ends the session"
                            (let [quit (ok idle :chess/quit)]
                              (is (= :quit (session/phase quit)))
                              (is (false? (:position-set quit))))))))))))))))))

(deftest best-move-is-accepted-straight-from-searching
  (let [answering (ok (ok (ready-state) :chess/go) :chess/best-move)]
    (is (= :idle (session/phase answering)))
    (is (zero? (:bestmove-owed answering)))
    (testing "the position stays set, so another search may follow"
      (is (true? (:position-set answering)))
      (is (= :searching (session/phase (ok answering :chess/go)))))))

(deftest go-before-a-position-is-refused
  (let [idle (-> session/initial (ok :chess/launch) (ok :chess/ready))
        refusal (session/fire idle :chess/go)]
    (is (= :chess/engine-refused (:error refusal)))
    (is (= :chess/go (:transition refusal)))
    (is (= :idle (:phase refusal)))
    (is (false? (:position-set idle)))
    (testing "the problem names the situation"
      (is (string? (:problem refusal)))
      (is (pos? (count (:problem refusal)))))
    (testing "the state is untouched, so the machine can still be driven on"
      (is (= :searching (session/phase (ok (ok idle :chess/set-position) :chess/go)))))))

(deftest a-second-go-is-refused
  (let [searching (ok (ready-state) :chess/go)
        refusal (session/fire searching :chess/go)]
    (is (= :chess/engine-refused (:error refusal)))
    (is (= :searching (:phase refusal)))
    (is (not (contains? refusal :ok)))
    (testing "the session keeps searching, one bestmove owed"
      (is (= 1 (:bestmove-owed searching)))
      (is (= :stopping (session/phase (ok searching :chess/stop)))))))

(deftest set-position-is-refused-while-searching
  (let [searching (ok (ready-state) :chess/go)
        refusal (session/fire searching :chess/set-position)]
    (is (= :chess/engine-refused (:error refusal)))
    (is (= :searching (:phase refusal)))))

(deftest ready-is-refused-outside-the-handshake
  (doseq [state [session/initial (ready-state) (ok (ready-state) :chess/go)]]
    (is (= :chess/engine-refused (:error (session/fire state :chess/ready))))))

(deftest quit-needs-a-running-session
  (doseq [state [session/initial (ok (ready-state) :chess/go)]]
    (is (= :chess/engine-refused (:error (session/fire state :chess/quit)))))
  (testing "quit is allowed from the handshake and from idle"
    (is (= :quit (session/phase (ok (ok session/initial :chess/launch) :chess/quit))))
    (is (= :quit (session/phase (ok (ready-state) :chess/quit))))))

(deftest crash-reaches-the-initial-state-from-every-live-phase
  (let [searching (ok (ready-state) :chess/go)]
    (doseq [[phase state] [[:handshake (ok session/initial :chess/launch)]
                           [:idle (ready-state)]
                           [:searching searching]
                           [:stopping (ok searching :chess/stop)]]]
      (testing (str "crash from " (name phase))
        (is (= session/initial (:ok (session/fire state :chess/crash))))))))

(deftest crash-from-down-is-refused
  (let [refusal (session/fire session/initial :chess/crash)]
    (is (= :chess/engine-refused (:error refusal)))
    (is (= :down (:phase refusal)))))

(deftest crash-from-quit-is-refused
  (let [quit (ok (ready-state) :chess/quit)
        refusal (session/fire quit :chess/crash)]
    (is (= :chess/engine-refused (:error refusal)))
    (is (= :quit (:phase refusal)))
    (is (= :chess/crash (:transition refusal)))))

(deftest an-unknown-transition-is-named
  (doseq [state [session/initial (ready-state)]]
    (is (= {:error :chess/unknown-transition :transition :chess/frobnicate}
           (session/fire state :chess/frobnicate))))
  (is (= {:error :chess/unknown-transition :transition "go"}
         (session/fire session/initial "go"))))
