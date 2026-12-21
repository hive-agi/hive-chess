(ns hive-chess.view.events
  "What hive-chess does with what the board window says. JVM boundary: the
  events arrive from hive-chess.view.control/listen!.

  Two events are heard:
    ask       the reader typed a question in the window's chat box
    position  the window shows another position while its threats tick is on

  A question is put to the agent about the study on the board, standing where
  the window stands. When the window shows another game than that study, a
  study of what it shows is opened and becomes the one on the board. The
  answer is written into the comment box while it arrives, and the study is
  shown again when the turn ends, so the branches and notes the agent added
  are on the board.

  `env` is {:studies :agent :view :tell :new-id}: `:tell` is a function of a
  control call's name and arguments (\"say\" [text], \"arrows\" [json]) that
  sends it to the window, so a test can keep what would have been sent."
  (:require [clojure.data.json :as json]
            [hive-chess.chat :as chat]
            [hive-chess.fen :as fen]
            [hive-chess.game :as game]
            [hive-chess.ports :as ports]
            [hive-chess.study :as study]
            [hive-chess.study.store :as study-store]))

(defn- study-on-board
  "The study the board follows, the one kept last when there are several; nil
  when there is none."
  [studies]
  (when-let [id (some (fn [{:keys [id on-board]}] (when on-board id))
                      (:ok (ports/study-list studies)))]
    (:ok (ports/study-of studies id))))

(defn- same-game?
  "True when the window's root position is the one the study starts from; a
  window that names no root is taken to show the study's game."
  [found start]
  (or (nil? start)
      (let [parsed (fen/parse start)]
        (and (not (:error parsed))
             (= (game/place-key (:ok parsed))
                (game/place-key (:start (:game found))))))))

(defn- standing-there
  "The study on the board with its cursor where the window stands: {:ok
  study}. The study the board follows is used when the window still shows its
  game and the window's moves play in it (a move it does not hold opens a
  branch). Otherwise a study of what the window shows is opened, and the old
  one stops being followed."
  [{:keys [studies new-id]} {:keys [moves start]}]
  (let [found (study-on-board studies)
        there (when (and found (same-game? found start))
                (let [played (game/play (:ok (game/goto (:game found) {:ply 0}))
                                        (or moves []))]
                  (when-not (:error played)
                    (assoc found :game (:ok played)))))]
    (if there
      {:ok there}
      (let [opened (study/open ((or new-id study-store/new-id))
                               (cond-> {:moves (vec moves) :title "On the board"}
                                 start (assoc :fen start)))]
        (if (:error opened)
          opened
          (do (when found
                (ports/keep-study! studies (assoc found :follow? false)))
              {:ok (assoc (:ok opened) :follow? true)}))))))

(defn- spoken
  "A refusal as one line for the comment box."
  [refusal]
  (str (namespace (:error refusal)) "/" (name (:error refusal)) ": " (:problem refusal)))

(defn- ask!
  "Put the reader's question to the agent, about the position the window
  shows."
  [{:keys [studies tell view] :as env} event]
  (let [there (standing-there env event)]
    (if (:error there)
      (tell "say" [(spoken there)])
      (let [id     (:id (:ok there))
            _      (ports/keep-study! studies (:ok there))
            heard  (atom "")
            answer (chat/ask! studies id (:text event)
                              (assoc env :on-update
                                     (fn [notification]
                                       (when-let [chunk (chat/said notification)]
                                         (tell "say" [(swap! heard str chunk)])))))]
        (if (:error answer)
          (tell "say" [(spoken answer)])
          (let [after (:ok (ports/study-of studies id))
                reply (:reply (:ok answer))]
            (if view
              (ports/show! view (assoc (game/document (:game after))
                                       :say reply
                                       :refs (:refs (:ok answer))))
              (tell "say" [reply]))))))))

(defn- threats!
  "Draw what each side threatens in the position the window shows."
  [{:keys [tell]} event]
  (let [parsed (fen/parse (str (:fen event)))]
    (when-not (:error parsed)
      (tell "arrows" [(json/write-str (game/threat-arrows (:ok parsed)))]))))

(defn handle!
  "Act on one event of the window. Never throws: what went wrong is said in
  the window's comment box."
  [{:keys [tell] :as env} event]
  (try
    (case (:event event)
      "ask"      (ask! env event)
      "position" (threats! env event)
      nil)
    (catch Exception why-the-event-failed
      (tell "say" [(str "chess/internal: " (ex-message why-the-event-failed))]))))
