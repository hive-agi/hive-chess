(ns hive-chess.service
  "What the tool surface offers, over the ports. Pure and portable: the
  engine and the view arrive as arguments.

  Every request names a position the same way: :fen (default: the initial
  position) and :moves played from it, each in SAN or UCI. Every answer is a
  plain map; a refusal is an error value that says what to fix."
  (:require [clojure.string :as str]
            [hive-chess.board :as board]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]
            [hive-chess.ports :as ports]
            [hive-chess.san :as san]))

(declare named-request)

(defn- reach
  "The position a request names: {:ok {:start :position :uci :san :fen}}, or
  the refusal of its game id, its FEN or one of its moves."
  [request]
  (let [named (named-request request)]
    (if (:error named)
      named
      (let [{:keys [fen moves]} (:ok named)
            parsed (fen/parse (or fen :startpos))]
        (if (:error parsed)
          parsed
          (let [played (san/line (:ok parsed) (or moves []))]
            (if (:error played)
              played
              {:ok (assoc (:ok played) :start (:ok parsed))})))))))

(defn- named-request
  "The request with `:game` replaced by that game of the request's `:base`:
  its start and its mainline, and `:base` dropped from what the rest reads.
  Answers {:ok request} unchanged when no game is named, or the refusal of the
  unknown id."
  [{:keys [base game] :as request}]
  (if (and base game)
    (let [found (ports/game-by-id base game)]
      (if (:error found)
        found
        (let [{:keys [start sans]} (:ok found)
              played (cond-> (dissoc request :base) true (assoc :moves (vec sans)))]
          {:ok (cond-> played start (assoc :fen start))})))
    {:ok (dissoc request :base)}))

(defn- side [turn] (if (= :w turn) "white" "black"))

(defn eval-text
  "A score as people write it, from White's point of view: \"+0.31\",
  \"-1.20\", \"0.00\", \"+M3\" (White mates in 3), \"-M2\". The engine's
  score is from the point of view of the side to move, `turn`."
  [turn {:keys [kind value]}]
  (let [white (if (= :w turn) value (- value))
        sign  (cond (pos? white) "+" (neg? white) "-" :else "")
        size  (abs white)]
    (if (= :mate kind)
      (str (if (= "" sign) (if (= :w turn) "-" "+") sign) "M" size)
      (str sign (quot size 100) "." (when (< (rem size 100) 10) "0") (rem size 100)))))

(defn- described [position]
  (let [{:keys [check? result draw-reasons]} (board/status position)]
    (cond-> {:fen    (fen/emit position)
             :turn   (side (:turn position))
             :check  check?
             :legal  (mapv :san (san/sans position))}
      result             (assoc :result (name result))
      (seq draw-reasons) (assoc :draw-reasons (mapv name (sort draw-reasons))))))

(defn position
  "Describe a position: FEN, a text diagram, the side to move, check, the
  result when the game is over, and every legal move in SAN."
  [request]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [{:keys [start position] :as reached-ok} (:ok reached)
            played (:san reached-ok)]
        {:ok (cond-> (assoc (described position) :board (board/render position))
               (seq played) (assoc :played (san/numbered start played)))}))))

(defn- described-line
  "One engine line for a reader: SAN, a numbered text, and the evaluation
  from White's point of view. An engine PV that stops being legal is cut
  where it does."
  [position {:keys [pv score] :as line}]
  (let [played (san/line position pv)
        sans   (if (:error played) (:played played) (get-in played [:ok :san]))]
    (cond-> (-> line
                (dissoc :pv)
                (assoc :uci (vec (take (count sans) pv))
                       :san sans
                       :moves (san/numbered position sans)))
      score (assoc :eval (eval-text (:turn position) score)))))

(defn- limit-of [{:keys [nodes movetime-ms depth]}]
  (cond
    nodes       {:nodes nodes}
    movetime-ms {:movetime-ms movetime-ms}
    depth       {:depth depth}))

(defn analyse
  "Ask the engine about a position. Besides the position, the request may
  carry :multipv (how many lines) and one limit: :nodes, :movetime-ms or
  :depth. The answer lists the engine's lines best first. When the engine ran
  on its fallback (a slower backend, fewer nodes) the answer carries
  :degraded, so a reader knows the lines are shallower than asked."
  [engine request]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [{:keys [start position uci]} (:ok reached)
            status (board/status position)]
        (if (contains? #{:checkmate :stalemate} (:result status))
          {:error :chess/game-over :result (name (:result status))
           :fen (fen/emit position)
           :problem "the position has no legal move, so there is nothing to analyse"}
          (let [answer (ports/analyse! engine
                                       {:fen     (fen/emit start)
                                        :moves   uci
                                        :multipv (:multipv request)
                                        :limit   (limit-of request)})]
            (if (:error answer)
              answer
              (let [lines    (mapv #(described-line position %) (get-in answer [:ok :lines]))
                    degraded (get-in answer [:ok :degraded])]
                {:ok (cond-> {:fen    (fen/emit position)
                              :turn   (side (:turn position))
                              :engine (get-in answer [:ok :engine])
                              :best   (first (:san (first lines)))
                              :lines  lines
                              :note   "eval is from White's point of view; score and wdl (permille) are for the side to move"}
                       degraded (assoc :degraded degraded))}))))))))

(defn line
  "Check a line: play :moves from :fen and answer the moves in SAN and UCI,
  the numbered text and the position reached. An illegal move is refused
  naming its ply, the moves played before it and what was legal there."
  [request]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [{:keys [start position] :as reached-ok} (:ok reached)
            ucis   (:uci reached-ok)
            sans   (:san reached-ok)]
        {:ok (assoc (described position)
                    :uci ucis :san sans
                    :moves (san/numbered start sans))}))))

;; ---------------------------------------------------------------------------
;; Annotation

(defn- variation-nodes
  "The nodes of one variation played from `position`, or its refusal."
  [position {:keys [moves comment]}]
  (let [played (san/line position moves)]
    (cond
      (:error played) played
      (empty? moves)  {:error :chess/empty-variation
                       :problem "a variation needs at least one move"}
      :else
      (let [nodes (mapv (fn [s] {:san s}) (get-in played [:ok :san]))]
        {:ok (cond-> nodes
               comment (assoc-in [(dec (count nodes)) :comment] comment))}))))

(defn- annotated-node
  "The tree node of mainline move `san` played from `position`, carrying the
  annotation written for it, or the refusal of one of its variations."
  [position san {:keys [comment mark variations]}]
  (let [built (map #(variation-nodes position (if (map? %) % {:moves %})) variations)
        nag   (get pgn/nag-of mark)]
    (cond
      (and mark (nil? nag))
      {:error :chess/unknown-mark :mark mark
       :problem "expected one of ! ? !! ?? !? ?!"}

      (some :error built)
      (let [[index refusal] (first (keep-indexed (fn [i b] (when (:error b) [i b])) built))]
        (assoc refusal :variation index))

      :else
      {:ok (cond-> {:san san}
             nag         (assoc :nags [nag])
             comment     (assoc :comment comment)
             (seq built) (assoc :variations (mapv :ok built)))})))

(defn- tree
  "The annotated tree of the mainline, or the first refusal with the 1-based
  :at of the move whose annotation was refused."
  [start ucis sans by-move]
  (loop [position start index 0 nodes []]
    (if (= index (count ucis))
      {:ok nodes}
      (let [node (annotated-node position (nth sans index) (get by-move (inc index)))]
        (if (:error node)
          (assoc node :at (inc index))
          (recur (:ok (board/make-move position (nth ucis index)))
                 (inc index)
                 (conj nodes (:ok node))))))))

(defn annotate
  "Build an annotated game as PGN. The request carries the position, the
  mainline in :moves, and :annotations, a list of
    {:at 3            ; which mainline move, counted from 1
     :mark \"!?\"       ; optional: ! ? !! ?? !? ?!
     :comment \"...\"   ; optional
     :variations [{:moves [\"Nf3\" \"Nc6\"] :comment \"...\"}]}  ; optional
  A variation is an alternative to the move it is attached to. Optional
  :headers (a map of PGN tags) and :comment (placed before the first move).
  Every move, in the mainline and in each variation, is checked."
  [{:keys [annotations headers comment] :as request}]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [{:keys [start position] :as reached-ok} (:ok reached)
            ucis    (:uci reached-ok)
            sans    (:san reached-ok)
            by-move (into {} (map (juxt :at identity)) annotations)
            stray   (remove #(and (integer? %) (<= 1 % (count ucis))) (keys by-move))]
        (if (seq stray)
          {:error :chess/annotation-out-of-range :at (vec stray) :moves (count ucis)
           :problem "each annotation needs :at, the number of a mainline move counted from 1"}
          (let [built (tree start ucis sans by-move)]
            (if (:error built)
              built
              {:ok {:pgn   (pgn/render {:position start :tree (:ok built)
                                        :headers headers :comment comment})
                    :fen   (fen/emit position)
                    :moves (san/numbered start sans)}})))))))

(defn- spoken-comments
  "What a view that shows one comment at a time needs: {ply text}, ply 0 being
  the game comment. A mark is put in front of its comment, and a variation is
  spelled out under it, because such a view has no other place for either."
  [request]
  (let [of-move (fn [{:keys [mark comment variations]}]
                  (let [lines (concat
                               [(str/trim (str (when mark (str mark " ")) comment))]
                               (for [{:keys [moves comment]} variations]
                                 (str "Instead: " (str/join " " moves)
                                      (when comment (str " (" comment ")")))))]
                    (str/join "\n" (remove str/blank? lines))))]
    (cond-> (into {}
                  (for [annotation (:annotations request)
                        :let [text (of-move annotation)]
                        :when (and (:at annotation) (not (str/blank? text)))]
                    [(:at annotation) text]))
      (not (str/blank? (str (:comment request)))) (assoc 0 (:comment request)))))

(defn show
  "Put an annotated game (the request of `annotate`) or a bare position in
  front of a human, in the view. :at names the ply the board should stand on
  (0 is the start, 1 is after White's first move); without it the view
  decides. The comments also travel beside the PGN as {ply text}, for a view
  that shows the comment of the move on the board."
  [view request]
  (let [annotated (annotate request)]
    (if (:error annotated)
      annotated
      (let [at       (:at request)
            comments (spoken-comments request)
            shown    (ports/show! view (cond-> {:pgn (get-in annotated [:ok :pgn])}
                                         at (assoc :at at)
                                         (seq comments) (assoc :comments comments)))]
        (if (:error shown)
          shown
          {:ok (merge (:ok annotated) (:ok shown))})))))

(defn engines
  "The engines the catalog knows."
  [catalog]
  (ports/engine-specs catalog))

(defn import-games
  "Import a PGN dump into `base`: the file at :path, or the text :pgn. Every
  new game is kept once and a game that does not read as legal is skipped and
  counted. Answers the counts."
  [base request]
  (ports/import-games! base (select-keys request [:path :pgn])))

(defn find-games
  "The games of `base` matching the request: :player (either side), :white,
  :black, :event, :result, :year, :opening-sans, and :moves as the first moves
  of the game (SAN or UCI, read from the start). At most 50 summaries."
  [base {:keys [moves] :as request}]
  (let [opening (when (seq moves)
                  (san/line (:ok (fen/parse fen/startpos)) moves))]
    (if (and opening (:error opening))
      opening
      (ports/find-games! base (cond-> (select-keys request
                                                   [:player :white :black :event
                                                    :result :year :opening-sans])
                               moves (assoc :opening-sans (get-in opening [:ok :san])))))))

(defn explore
  "What `base` played from the position the request names, most played first,
  with the counts, the score and a few of the games. The position is named
  like every other: :fen and :moves."
  [base request]
  (ports/explore-position! base (select-keys request [:fen :moves])))
