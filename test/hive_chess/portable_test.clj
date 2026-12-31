(ns hive-chess.portable-test
  "The rules core holds no host code outside a reader conditional: what a
  ClojureScript reader sees of each file names no Java class, calls no
  interop method and asks no character for its number."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(defn- as-cljs
  "`form` with every reader conditional replaced by its ClojureScript branch."
  [form]
  (cond
    (reader-conditional? form) (let [branches (apply hash-map (:form form))]
                                 (as-cljs (get branches :cljs (:default branches))))
    (map? form)                (into {} (map (fn [[k v]] [(as-cljs k) (as-cljs v)])) form)
    (set? form)                (into #{} (map as-cljs) form)
    (vector? form)             (mapv as-cljs form)
    (seq? form)                (doall (map as-cljs form))
    :else                      form))

(defn- forms-of
  "The top-level forms of a source file on the classpath, as ClojureScript
  reads them."
  [path]
  (with-open [reader (java.io.PushbackReader. (io/reader (io/resource path)))]
    (binding [*ns* (create-ns 'hive-chess.portable-test.scratch)]
      (loop [forms []]
        (let [form (read {:read-cond :preserve :eof ::end} reader)]
          (if (= ::end form)
            forms
            (recur (conj forms (as-cljs form)))))))))

(defn- host-code?
  "True for a symbol that names a Java class or an interop method, and for a
  call that turns a character into a number."
  [form]
  (cond
    (symbol? form) (let [space (or (namespace form) "")
                         named (name form)]
                     (or (str/starts-with? space "java.")
                         (and (seq space) (Character/isUpperCase (char (first space))))
                         (and (< 1 (count named)) (str/starts-with? named "."))))
    (seq? form)    (contains? '#{int long char} (first form))
    :else          false))

(deftest the-rules-core-has-no-host-code
  (doseq [path ["hive_chess/fen.cljc" "hive_chess/board.cljc" "hive_chess/san.cljc"
                "hive_chess/pgn.cljc" "hive_chess/uci.cljc"]]
    (is (= [] (filterv host-code? (tree-seq coll? seq (forms-of path)))) path)))
