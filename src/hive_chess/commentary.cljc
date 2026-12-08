(ns hive-chess.commentary
  "A comment for every move of a line, written from what hive-chess.tactics
  reads off the board: what the move did, what the side that moved now
  threatens, and what it left for the other side. Pure and portable.

  The text states facts of the position. It never says a move is good or bad:
  that is an engine's judgment, which hive-chess.service adds beside it when
  an engine is asked."
  (:require [clojure.string :as str]
            [hive-chess.tactics :as tactics]))

(defn- side-name [color] (if (= :w color) "White" "Black"))

(defn- other [color] (if (= :w color) :b :w))

(defn- on
  "\"the knight on c6\"."
  [{:keys [piece square]}]
  (str "the " piece " on " square))

(defn- listed
  "\"a\", \"a and b\", \"a, b and c\"."
  [items]
  (let [items (vec items)]
    (case (count items)
      0 ""
      1 (first items)
      (str (str/join ", " (pop items)) " and " (peek items)))))

;; ---------------------------------------------------------------------------
;; Threats as items: a key to compare two positions by, and a text

(def ^:private worth
  {"pawn" 1 "knight" 3 "bishop" 3 "rook" 5 "queen" 9})

(defn- whole-piece?
  "True when the capture wins the whole piece it takes, not just an exchange."
  [{:keys [piece gain]}]
  (= gain (get worth piece)))

(defn- items
  "The threats of one side as a flat list of {:kind :key :text :label}: the
  text is a clause for a new threat, the label names a standing one."
  [{:keys [mates captures forks pins skewers promotions]}]
  (concat
   (for [san mates]
     {:kind :mate :key [:mate san] :text san :label (str san " (mate)")})
   (for [{:keys [targets square] :as fork} forks]
     {:kind :fork :key [:fork square (set (map :square targets))]
      :text (str (on fork) " forks " (listed (map on targets)))
      :label (str "the fork from " square)})
   (for [{:keys [pinned to] :as pin} pins]
     {:kind :pin :key [:pin (:square pin) (:square pinned)]
      :text (str (on pin) " pins " (on pinned) " to " (on to))
      :label (str "the pin on " (:square pinned))})
   (for [{:keys [front back] :as skewer} skewers]
     {:kind :skewer :key [:skewer (:square skewer) (:square front)]
      :text (str (on skewer) " skewers " (on front) ", with " (on back) " behind it")
      :label (str "the skewer on " (:square front))})
   (for [{:keys [san piece square] :as capture} captures]
     {:kind :capture :key [:capture square]
      :text (str san " (wins " (if (whole-piece? capture)
                                 (on {:piece piece :square square})
                                 (str "material on " square)) ")")
      :label san})
   (for [san promotions]
     {:kind :promotion :key [:promotion san] :text san :label san})))

(defn- of-kind [kind found] (filter #(= kind (:kind %)) found))

(defn- sentence [& parts] (str (apply str parts) "."))

(defn- capitalized [text]
  (if (str/blank? text) text (str (str/upper-case (subs text 0 1)) (subs text 1))))

(defn- threat-sentences
  "The sentences for the threats a move created."
  [fresh]
  (concat
   (when-let [mates (seq (of-kind :mate fresh))]
     [(sentence "Threatens mate: " (listed (map :text mates)))])
   (for [fork (of-kind :fork fresh)] (sentence "Fork: " (:text fork)))
   (for [pin (of-kind :pin fresh)] (sentence "Pin: " (:text pin)))
   (for [skewer (of-kind :skewer fresh)] (sentence "Skewer: " (:text skewer)))
   (when-let [captures (seq (of-kind :capture fresh))]
     [(sentence "Threatens " (listed (map :text (take 3 captures))))])
   (when-let [promotions (seq (of-kind :promotion fresh))]
     [(sentence "Threatens to promote: " (listed (map :text promotions)))])))

;; ---------------------------------------------------------------------------
;; What the move did

(def ^:private home-squares
  "Where the knights and bishops start: leaving one is development."
  #{"b1" "g1" "c1" "f1" "b8" "g8" "c8" "f8"})

(def ^:private centre #{"d4" "e4" "d5" "e5"})

(defn- quiet
  "A sentence for a move that neither captures nor castles."
  [{:keys [piece from to]}]
  (cond
    (and (contains? #{"knight" "bishop"} piece) (contains? home-squares from))
    (sentence "Develops the " piece " to " to)

    (and (= "pawn" piece) (contains? centre to))
    (sentence "Pawn to " to ", a centre square")

    :else
    (sentence (capitalized piece) " to " to)))

(defn- taken
  "A sentence for a capture, saying how the exchange on its square stands."
  [{:keys [piece to captured retake net en-passant?]} previous]
  (let [what (str "the " captured " on " to (when en-passant? " en passant"))]
    (cond
      (and (:captured previous) (= to (:to previous)) (not (neg? net)))
      (sentence "Recaptures on " to)

      (zero? retake)
      (sentence "Wins " what)

      (pos? net)
      (sentence "Takes " what " and stays ahead after the recapture")

      (zero? net)
      (sentence "Takes " what "; the " piece " can be taken back: an even trade")

      :else
      (sentence "Takes " what ", but the " piece
                " can be taken there for more: a sacrifice or a mistake"))))

(defn- did
  "The sentences for what a move did. `previous` is the facts of the move
  before it, when there was one."
  [{:keys [piece to captured castle promotion retake checkmate? stalemate?
           double-check? discovered-check check?] :as facts} previous]
  (remove nil?
          [(cond
             castle   (sentence "Castles " (name castle))
             captured (taken facts previous)
             :else    (quiet facts))
           (when (and (not captured) (not castle) (pos? retake))
             (sentence "The " (or promotion piece) " can be taken on " to
                       ": a sacrifice or a mistake"))
           (when promotion (sentence "Promotes to a " promotion))
           (cond
             checkmate?       "Checkmate."
             stalemate?       "Stalemate."
             double-check?    "Double check."
             discovered-check (sentence "Discovered check from " (on discovered-check))
             check?           "Check.")]))

;; ---------------------------------------------------------------------------
;; One ply, a whole line

(defn- left-for
  "The sentences for what the side to move can do at once: mate, or a
  capture that wins material anywhere but on the square just arrived at
  (that capture is already said with the move)."
  [color {:keys [mates captures]} to]
  (let [captures (remove #(= to (:square %)) captures)]
    (remove nil?
            [(when (seq mates)
               (sentence (side-name color) " can mate: " (listed mates)))
             (when (seq captures)
               (sentence (side-name color) " can win material: "
                         (listed (map (fn [{:keys [san piece square]}]
                                        (str san " (" piece " on " square ")"))
                                      (take 3 captures)))))])))

(defn ply-notes
  "The notes of one legal move `uci` played in `position`:
    {:san :uci :facts            ; hive-chess.tactics/move-facts, without :after
     :threatens {...}            ; hive-chess.tactics/threats of the side that moved
     :new [text ...]             ; the threats this move created
     :standing [label ...]       ; the ones that were already there
     :allows {...}               ; what the side to move can do at once
     :comment text               ; all of it as sentences
     :position position}         ; the position reached
  `previous` is the facts of the move played before, for telling a recapture."
  ([position uci] (ply-notes position uci nil))
  ([position uci previous]
   (let [mover     (:turn position)
         facts     (tactics/move-facts position uci)
         after     (:after facts)
         over?     (or (:checkmate? facts) (:stalemate? facts))
         threatens (when-not over? (tactics/threats after mover))
         before    (set (map :key (items (tactics/threats position mover))))
         found     (items threatens)
         fresh     (remove #(contains? before (:key %)) found)
         standing  (filter #(contains? before (:key %)) found)
         allows    (when-not over? (tactics/threats after (other mover)))
         ;; a pin, skewer or fork the other side holds only since this move:
         ;; the mover walked into it
         theirs    (set (map :key (items (tactics/threats position (other mover)))))
         walked    (when allows
                     (filter #(and (contains? #{:pin :skewer :fork} (:kind %))
                                   (not (contains? theirs (:key %))))
                             (items allows)))
         lines     (concat
                    (did facts previous)
                    (threat-sentences fresh)
                    (when (seq standing)
                      [(sentence "Still there: " (listed (map :label (take 3 standing))))])
                    (threat-sentences walked)
                    (when allows (left-for (other mover) allows (:to facts))))]
     {:san       (:san facts)
      :uci       uci
      :facts     (dissoc facts :after)
      :threatens threatens
      :new       (mapv :text fresh)
      :standing  (mapv :label standing)
      :allows    (when allows (select-keys allows [:mates :captures]))
      :comment   (str/join " " lines)
      :position  after})))

(defn position-notes
  "What stands in one position, for both sides:
    {:to-move {...}   ; hive-chess.tactics/threats of the side to move
     :waiting {...}   ; and of the other side, were it to move
     :comment text}"
  [position]
  (let [mover   (:turn position)
        waiting (other mover)
        mine    (tactics/threats position mover)
        theirs  (tactics/threats position waiting)
        said    (fn [found]
                  (if-let [texts (seq (map #(if (= :mate (:kind %)) (:label %) (:text %))
                                           (items found)))]
                    (str/join "; " texts)
                    "nothing forcing"))]
    {:to-move mine
     :waiting theirs
     :comment (str (side-name mover) " to move can play: " (said mine) ". "
                   (side-name waiting) " threatens: " (said theirs) ".")}))

(defn line-notes
  "The notes of every move of a legal UCI line played from `position`, in
  order."
  [position ucis]
  (loop [position position ucis ucis previous nil acc []]
    (if (empty? ucis)
      acc
      (let [notes (ply-notes position (first ucis) previous)]
        (recur (:position notes) (rest ucis) (:facts notes) (conj acc notes))))))
