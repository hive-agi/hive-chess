(ns hive-chess.service
  "What the tool surface offers, over the ports. Pure and portable: the
  engine and the view arrive as arguments.

  Every request names a position the same way: :fen (default: the initial
  position) and :moves played from it, each in SAN or UCI. Every answer is a
  plain map; a refusal is an error value that says what to fix."
  (:require [clojure.string :as str]
            [hive-chess.base :as base]
            [hive-chess.board :as board]
            [hive-chess.commentary :as commentary]
            [hive-chess.fen :as fen]
            [hive-chess.pgn :as pgn]
            [hive-chess.ports :as ports]
            [hive-chess.san :as san]
            [hive-chess.survey :as survey]
            [hive-chess.themes :as themes]))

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
              {:ok (cond-> (assoc (:ok played) :start (:ok parsed))
                     ;; the tags of a game named by id, for what renders it
                     (:headers (:ok named)) (assoc :headers (:headers (:ok named))))})))))))

(def ^:private game-tags
  "The tags of a base game that travel with it when it is named by id."
  ["Event" "Site" "Date" "Round" "White" "Black" "Result" "ECO" "Opening"])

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
        (let [{:keys [start sans headers]} (:ok found)
              ;; the game's own tags, so what is annotated or shown says who
              ;; played; a tag the request gives wins
              tags   (merge (select-keys headers game-tags) (:headers request))
              played (cond-> (assoc (dissoc request :base) :moves (vec sans))
                       (seq tags) (assoc :headers tags))]
          {:ok (cond-> played start (assoc :fen start))})))
    {:ok (dissoc request :base)}))

(defn study-spec
  "What a study is opened on (the spec of hive-chess.game/open), from a
  request that names a game: `:pgn` text, read with its variations, comments
  and marks; or a position like every other request (`:fen` and `:moves`, or
  a `:game` of the base, which brings its tags). {:ok spec}, or the refusal."
  [request]
  (if (:pgn request)
    (let [parsed (pgn/parse (:pgn request))]
      (if (:error parsed)
        parsed
        (let [{:keys [tree headers]} (:ok parsed)]
          {:ok (cond-> {:tree tree :headers headers}
                 (get headers "FEN") (assoc :fen (get headers "FEN")))})))
    (let [reached (reach request)]
      (if (:error reached)
        reached
        (let [{:keys [start san headers]} (:ok reached)]
          {:ok (cond-> {:fen (fen/emit start) :moves san}
                 headers (assoc :headers headers))})))))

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
                                        :headers (or (:headers reached-ok) headers)
                                        :comment comment})
                    :fen   (fen/emit position)
                    :moves (san/numbered start sans)}})))))))

;; ---------------------------------------------------------------------------
;; Explaining: a comment and the threats for every move

(defn threats
  "What stands in the position a request names: what the side to move can
  play at once and what the other side threatens (mate in one, captures that
  win material, forks, pins, skewers, promotions), as data and as one line
  of text. Read off the board; no engine is asked."
  [request]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [position (:position (:ok reached))
            notes    (commentary/position-notes position)
            mover    (side (:turn position))
            waiting  (if (= "white" mover) "black" "white")]
        {:ok {:fen     (fen/emit position)
              :turn    mover
              :check   (board/in-check? position)
              :to-move (assoc (:to-move notes) :side mover)
              :threats (assoc (:waiting notes) :side waiting)
              :comment (:comment notes)}}))))

(def ^:private mate-score
  "A mate as centipawns, so a mate and an evaluation compare on one scale."
  100000)

(defn- white-cp
  "An engine score as centipawns from White's point of view."
  [turn {:keys [kind value]}]
  (let [mine (cond
               (not= :mate kind) value
               (pos? value)      (- mate-score value)
               :else             (- (abs value) mate-score))]
    (if (= :w turn) mine (- mine))))

(defn- judged-position
  "The engine's view of the position after `index` plies: {:ok {:cp :eval
  :best :best-uci}}, {:ok nil} when the game is over there, or the engine's
  refusal with the :ply it was asked about."
  [engine start ucis limit index position]
  (if (contains? #{:checkmate :stalemate} (:result (board/status position)))
    {:ok nil}
    (let [answer (ports/analyse! engine {:fen     (fen/emit start)
                                         :moves   (vec (take index ucis))
                                         :multipv 1
                                         :limit   limit})]
      (if (:error answer)
        (assoc answer :ply index)
        (let [{:keys [score pv]} (first (get-in answer [:ok :lines]))]
          {:ok (when score
                 {:cp       (white-cp (:turn position) score)
                  :eval     (eval-text (:turn position) score)
                  :best-uci (first pv)
                  :best     (:ok (san/uci->san position (first pv)))})})))))

(defn- judgments
  "The engine's view of every position of a line, the start included: {:ok
  [view ...]}, or the first refusal."
  [engine start ucis limit positions]
  (reduce (fn [judged [index position]]
            (let [view (judged-position engine start ucis limit index position)]
              (if (:error view)
                (reduced view)
                (update judged :ok conj (:ok view)))))
          {:ok []}
          (map-indexed vector positions)))

(def ^:private marks-by-loss
  "The mark a move earns by the centipawns it lost against the engine's
  choice, largest loss first."
  [[300 "??"] [150 "?"] [75 "?!"]])

(def ^:private decided-cp
  "Past this evaluation, for the same side before and after, a loss is not
  marked: a won game stays won."
  800)

(defn- verdict
  "What the engine adds to one move: {:eval :text} and, when the move lost
  against the engine's choice, {:mark :best}. `before` and `after` are the
  views of the positions around it; nil when the game ended with the move."
  [mover uci before after]
  (when after
    (let [loss     (when before
                     (* (if (= :w mover) 1 -1) (- (:cp before) (:cp after))))
          decided? (and before
                        (pos? (* (:cp before) (:cp after)))
                        (<= decided-cp (min (abs (:cp before)) (abs (:cp after)))))
          mark     (when (and loss (not decided?) (not= uci (:best-uci before)))
                     (some (fn [[least mark]] (when (<= least loss) mark)) marks-by-loss))
          better   (when mark (:best before))]
      (cond-> {:eval (:eval after)
               :text (str "Engine: " (:eval after)
                          (when better
                            (str "; it preferred " better " (" (:eval before) ")"))
                          ".")}
        mark   (assoc :mark mark)
        better (assoc :best better)))))

(defn- explained-plies
  "One row per move of the line: its number, its comment (the board's facts,
  then the engine's verdict when there is one) and the threats it created."
  [positions notes judged]
  (vec (map-indexed
        (fn [index note]
          (let [position (nth positions index)
                engine   (when judged
                           (verdict (:turn position) (:uci note)
                                    (nth judged index) (nth judged (inc index))))]
            (cond-> {:ply      (inc index)
                     :move     (san/numbered position [(:san note)])
                     :comment  (str/join " " (remove nil? [(:comment note) (:text engine)]))
                     :new      (:new note)
                     :standing (:standing note)}
              (:eval engine) (assoc :eval (:eval engine))
              (:mark engine) (assoc :mark (:mark engine))
              (:best engine) (assoc :best (:best engine)))))
        notes)))

(defn- merged-annotations
  "The request's annotations with every move's explanation under them: the
  request's own comment comes first and its mark and variations win. An
  annotation that names no move of the line is kept, for annotate to refuse."
  [annotations plies]
  (let [by-move (into {} (map (juxt :at identity)) annotations)
        moves   (set (map :ply plies))]
    (into (mapv (fn [{:keys [ply comment mark best]}]
                  (let [own (get by-move ply)]
                    (cond-> (assoc (or own {})
                                   :at ply
                                   :comment (str/join "\n" (remove str/blank?
                                                                   [(:comment own) comment])))
                      (and mark (not (:mark own)))
                      (assoc :mark mark)

                      (and best (empty? (:variations own)))
                      (assoc :variations [{:moves [best] :comment "the engine's choice"}]))))
                plies)
          (remove #(contains? moves (:at %)) annotations))))

(defn- explained
  "The request with an annotation for every move of its line, and the rows
  they were built from: {:ok {:request request :plies [...]}}. The engine is
  asked only when there is one and the request carries a search limit; its
  refusal is the answer."
  [engine request]
  (let [reached (reach request)]
    (if (:error reached)
      reached
      (let [{:keys [start uci]} (:ok reached)
            notes     (commentary/line-notes start uci)
            positions (into [start] (map :position notes))
            limit     (limit-of request)
            judged    (if (and engine limit)
                        (judgments engine start uci limit positions)
                        {:ok nil})]
        (if (:error judged)
          judged
          (let [plies (explained-plies positions notes (:ok judged))]
            {:ok {:request (assoc request :annotations
                                  (merged-annotations (:annotations request) plies))
                  :plies   plies}}))))))

(defn explain
  "Comment every move of a line: what the move did (a capture and how the
  exchange stands, a check, a castle), the threats it created, the ones still
  standing and what it left for the other side. Answers the rows under :plies
  and the whole as annotated PGN under :pgn; the request's own :annotations
  are kept above the generated comments.

  The comments are facts of the board. With an `engine` and a search limit
  (:nodes, :movetime-ms or :depth) every position is searched as well: each
  comment then ends with the evaluation, and a move that lost against the
  engine's choice gets a mark (?!, ?, ??) and that choice as a variation."
  [engine request]
  (let [built (explained engine request)]
    (if (:error built)
      built
      (let [annotated (annotate (:request (:ok built)))]
        (if (:error annotated)
          annotated
          {:ok (assoc (:ok annotated) :plies (:plies (:ok built)))})))))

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
  that shows the comment of the move on the board.

  With :explain true every move gets the comment of `explain` (what it did,
  the threats, and the engine's evaluation when `engine` and a search limit
  are given), under whatever the request's own annotation says for it."
  ([view request] (show view nil request))
  ([view engine request]
   (let [built (if (:explain request)
                 (explained engine request)
                 {:ok {:request request}})]
     (if (:error built)
       built
       (let [request   (:request (:ok built))
             annotated (annotate request)]
         (if (:error annotated)
           annotated
           (let [at       (:at request)
                 comments (spoken-comments request)
                 shown    (ports/show! view (cond-> {:pgn (get-in annotated [:ok :pgn])}
                                              at (assoc :at at)
                                              (seq comments) (assoc :comments comments)))]
             (if (:error shown)
               shown
               {:ok (merge (:ok annotated) (:ok shown))}))))))))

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

;; ---------------------------------------------------------------------------
;; Studying the base: themes, and what a set of games has in common

(def ^:private game-filters
  "The filters of find-games a study or a survey may also carry."
  [:player :white :black :event :result :year :opening-sans])

(defn- through
  "The key of the position a request names with :fen and :moves, for keeping
  the games that passed through it: {:ok key}, {:ok nil} when it names none,
  or the refusal of the position."
  [request]
  (if (or (:fen request) (seq (:moves request)))
    (let [reached (reach (select-keys request [:fen :moves]))]
      (if (:error reached)
        reached
        {:ok (base/position-key (:position (:ok reached)))}))
    {:ok nil}))

(defn- chosen
  "The games of `base` a request selects, with everything a study needs:
  {:ok {:records all :themes {id occurrences} :selected [record ...]}}. The
  selection is the filters of find-games, and :fen with :moves name a
  position the games must have passed through, by whatever move order."
  [base request]
  (let [loaded (ports/records base)
        themed (ports/game-themes base)
        key    (through request)]
    (cond
      (:error loaded) loaded
      (:error themed) themed
      (:error key)    key
      :else
      (let [records (:records (:ok loaded))
            passed? (fn [record] (some #(= (:ok key) %) (:keys record)))]
        {:ok {:records  records
              :themes   (:ok themed)
              :selected (cond->> (base/matching records (select-keys request game-filters))
                          (:ok key) (filter passed?))}}))))

(defn themes
  "The themes of the base: how many games show each one, most games first,
  with what each means and the names of all that are looked for. With :game,
  the occurrences of that one game instead, in the order they happen."
  [base request]
  (if-let [id (:game request)]
    (let [found  (ports/game-by-id base id)
          themed (ports/game-themes base)]
      (cond
        (:error found)  found
        (:error themed) themed
        :else {:ok {:game   (base/summary (:ok found))
                    :themes (get (:ok themed) id [])}}))
    (let [themed (ports/game-themes base)]
      (if (:error themed)
        themed
        {:ok {:games  (count (:ok themed))
              :themes (themes/counts (:ok themed))
              :known  (mapv (comp name first) themes/catalog)}}))))

(defn study
  "The games of `base` that show a :theme, for studying it: each occurrence
  with its game, the move, and :at, the ply of the position to solve (`show`
  that game at that ply). The games may be narrowed with the filters of
  find-games, with a position they passed through (:fen and :moves), with
  :side (whose theme it is) and :won (only the side that won); :limit caps
  the occurrences answered."
  [base request]
  (let [picked (chosen base request)]
    (if (:error picked)
      picked
      (themes/study (:selected (:ok picked))
                    (:themes (:ok picked))
                    (select-keys request [:theme :side :won :limit])))))

(defn survey
  "What a set of games of `base` has in common, against the whole base: where
  the pieces and pawns stand at ply :at (default 24), the moves played up to
  it, castling, themes, results, and under :distinctive what sets the set
  apart. The set is chosen like a study's: the filters of find-games, a
  position the games passed through (:fen and :moves), and :theme for the
  games that show one. Without any of them the whole base is surveyed."
  [base request]
  (let [picked (chosen base request)
        theme  (when (:theme request) (themes/theme-key (:theme request)))]
    (cond
      (:error picked)
      picked

      (and (:theme request) (nil? theme))
      {:error :chess/unknown-theme :theme (:theme request)
       :known (mapv (comp name first) themes/catalog)
       :problem "expected one of the known themes"}

      :else
      (let [{:keys [records selected] :as found} (:ok picked)
            by-id (:themes found)
            shows (fn [record]
                    (some #(= theme (:theme %)) (get by-id (:id record))))]
        (survey/survey records by-id
                       (cond->> selected theme (filter shows))
                       (select-keys request [:at]))))))
