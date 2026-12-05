(ns hive-chess.uci
  "The UCI protocol codec. Pure and portable: commands are data rendered to
  one line each, engine output is parsed one line at a time into data, and
  nothing here throws or touches a process."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; Rendering: a command is a vector, [kind & args].

(defn- position-line [{:keys [fen moves]}]
  (str "position "
       (if (or (nil? fen) (= :startpos fen)) "startpos" (str "fen " fen))
       (when (seq moves) (str " moves " (str/join " " moves)))))

(defn- go-line [{:keys [nodes movetime-ms depth infinite]}]
  (str "go"
       (when nodes (str " nodes " nodes))
       (when movetime-ms (str " movetime " movetime-ms))
       (when depth (str " depth " depth))
       (when infinite " infinite")))

(defn render
  "The line (no newline) for one command:
    [:uci] [:isready] [:ucinewgame] [:stop] [:quit]
    [:setoption name value]
    [:position {:fen string-or-:startpos :moves [uci-move ...]}]
    [:go {:nodes n :movetime-ms n :depth n :infinite bool}]
  An unknown kind answers nil."
  [[kind a b]]
  (case kind
    :uci        "uci"
    :isready    "isready"
    :ucinewgame "ucinewgame"
    :stop       "stop"
    :quit       "quit"
    :setoption  (str "setoption name " a (when (some? b) (str " value " b)))
    :position   (position-line a)
    :go         (go-line a)
    nil))

;; ---------------------------------------------------------------------------
;; Parsing

(def ^:private blank-chars #{\space \tab \newline \return})

(defn- blank-char? [c] (contains? blank-chars c))

(defn tokens
  "The whitespace-separated words of a line, in order."
  [line]
  (->> (partition-by blank-char? (str line))
       (remove #(blank-char? (first %)))
       (mapv #(apply str %))))

(defn- after
  "The text of `line` after its first n words, trimmed."
  [line n]
  (loop [s (str/trim (str line)) n n]
    (if (zero? n)
      s
      (let [i (first (keep-indexed (fn [i c] (when (blank-char? c) i)) s))]
        (if i
          (recur (str/triml (subs s i)) (dec n))
          "")))))

(def ^:private option-keys #{"name" "type" "default" "min" "max" "var"})

(defn- option-fields
  "Group the tokens after `option` under the keyword each run follows."
  [toks]
  (loop [toks toks acc []]
    (if (empty? toks)
      acc
      (let [t (first toks)]
        (cond
          (contains? option-keys t)
          (recur (rest toks) (conj acc [t []]))

          (seq acc)
          (recur (rest toks) (update-in acc [(dec (count acc)) 1] conj t))

          :else
          (recur (rest toks) acc))))))

(defn- parse-option [toks]
  (reduce
   (fn [m [k words]]
     (let [text (str/join " " words)]
       (case k
         "name"    (assoc m :name text)
         "type"    (assoc m :type (keyword text))
         "default" (assoc m :default text)
         "min"     (assoc m :min (parse-long text))
         "max"     (assoc m :max (parse-long text))
         "var"     (update m :vars (fnil conj []) text)
         m)))
   {:uci/kind :option}
   (option-fields toks)))

(def ^:private info-int-keys
  {"depth" :depth "seldepth" :seldepth "multipv" :multipv "nodes" :nodes
   "nps" :nps "time" :time-ms "hashfull" :hashfull "tbhits" :tbhits
   "currmovenumber" :currmovenumber "cpuload" :cpuload})

(defn- extra [m token]
  (update m :uci/extra (fnil conj []) token))

(defn- parse-score
  "Read `cp n` or `mate n` and an optional bound from toks (after `score`).
  Answers [score-map-or-nil remaining-tokens]."
  [toks]
  (let [[kind text & more] toks
        n (and text (parse-long text))]
    (if (and (contains? #{"cp" "mate"} kind) n)
      (let [bound ({"lowerbound" :lower "upperbound" :upper} (first more))]
        [(cond-> {:kind (keyword kind) :value n} bound (assoc :bound bound))
         (if bound (rest more) more)])
      [nil toks])))

(defn- parse-wdl [toks]
  (let [[w d l] (map #(and % (parse-long %)) (take 3 toks))]
    (if (and w d l)
      [{:win w :draw d :loss l} (drop 3 toks)]
      [nil toks])))

(defn- parse-info [toks]
  (loop [toks toks m {:uci/kind :info}]
    (if (empty? toks)
      m
      (let [[t & more] toks]
        (cond
          (contains? info-int-keys t)
          (let [n (and (first more) (parse-long (first more)))]
            (if n
              (recur (rest more) (assoc m (info-int-keys t) n))
              (recur more (extra m t))))

          (= "score" t)
          (let [[score more'] (parse-score more)]
            (recur more' (if score (assoc m :score score) (extra m t))))

          (= "wdl" t)
          (let [[wdl more'] (parse-wdl more)]
            (recur more' (if wdl (assoc m :wdl wdl) (extra m t))))

          (and (= "currmove" t) (first more))
          (recur (rest more) (assoc m :currmove (first more)))

          (= "pv" t)
          (assoc m :pv (vec more))

          :else
          (recur more (extra m t)))))))

(defn parse-line
  "One line of engine output as data, keyed by :uci/kind:
    :id       {:field :name|:author :value string}
    :option   {:name :type :default :min :max :vars}
    :uciok, :readyok
    :info     {:depth :seldepth :multipv :nodes :nps :time-ms :hashfull
               :tbhits :score {:kind :cp|:mate :value n :bound :lower|:upper}
               :wdl {:win :draw :loss} :currmove :pv [uci-move ...]
               :uci/extra [unknown tokens]}  or  {:string text}
    :bestmove {:move uci-move :ponder uci-move}
    :unknown  {:line the-line}
  Never throws."
  [line]
  (let [line (str line)
        toks (tokens line)
        [head second-token] toks]
    (cond
      (= "uciok" head)   {:uci/kind :uciok}
      (= "readyok" head) {:uci/kind :readyok}

      (and (= "id" head) (contains? #{"name" "author"} second-token))
      {:uci/kind :id :field (keyword second-token) :value (after line 2)}

      (= "option" head)
      (parse-option (rest toks))

      (and (= "info" head) (= "string" second-token))
      {:uci/kind :info :string (after line 2)}

      (= "info" head)
      (parse-info (rest toks))

      (and (= "bestmove" head) second-token)
      (let [[_ move ponder-key ponder] toks]
        (cond-> {:uci/kind :bestmove :move move}
          (and (= "ponder" ponder-key) ponder) (assoc :ponder ponder)))

      :else
      {:uci/kind :unknown :line line})))

;; ---------------------------------------------------------------------------
;; Folding a search's info lines into its result

(defn- line-of [info]
  (cond-> {:multipv (:multipv info 1)
           :depth   (:depth info 0)
           :nodes   (:nodes info 0)
           :pv      (:pv info)}
    (:score info) (assoc :score (select-keys (:score info) [:kind :value]))
    (:wdl info)   (assoc :wdl (:wdl info))))

(defn- exact? [info]
  (nil? (get-in info [:score :bound])))

(defn lines
  "Fold parsed lines of one search into its principal variations: for each
  multipv the LAST info that carried a pv, ordered by multipv. An info whose
  score is only a bound (an aspiration-window fail) replaces nothing exact.
  Each line has the shape of :chess/line of the DomainSpec, without :san."
  [parsed]
  (->> parsed
       (filter #(and (= :info (:uci/kind %)) (seq (:pv %))))
       (reduce (fn [acc info]
                 (let [k (:multipv info 1)
                       held (get acc k)]
                   (if (and held (exact? held) (not (exact? info)))
                     acc
                     (assoc acc k info))))
               {})
       (sort-by key)
       (mapv (comp line-of val))))

(defn bestmove
  "The :bestmove entry among parsed lines, or nil."
  [parsed]
  (last (filter #(= :bestmove (:uci/kind %)) parsed)))
