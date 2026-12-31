(ns hive-knowledge.var-seam-test
  "Invariant gate for hive-knowledge's re-export aliases (epic
   20260821211613-0c0e618f).

   A `(def x owner/x)` (with or without a docstring) stores the fn OBJECT, so
   a fix reloaded into the owner never reaches callers entering through the
   alias. Each fn alias is a delegating defn instead; data aliases stay defs.
   This ns rebinds a leaf and asserts it is seen through the alias, keeps a
   control showing a captured copy is stale, and censuses src/ so a fn-valued
   frozen alias cannot return."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.graph.navigate :as navigate]
            [hive-knowledge.graph.navigate.traverse :as traverse]))

(defn- with-rebound-leaf
  "alter-var-root, not with-redefs: the rebinding must reach code that
   resolves the var LATER, which is what a reload does."
  [leaf-var replacement f]
  (let [original @leaf-var]
    (try
      (alter-var-root leaf-var (constantly replacement))
      (f)
      (finally (alter-var-root leaf-var (constantly original))))))

(deftest alias-sees-a-rebound-leaf-test
  (testing "navigate.traverse/handle-outline rebound is seen through graph.navigate"
    (with-rebound-leaf #'traverse/handle-outline (fn [& _] ::rebound)
      (fn [] (is (= ::rebound (navigate/handle-outline {})))))))

(deftest frozen-copy-is-stale-control-test
  (let [frozen traverse/handle-outline]
    (with-rebound-leaf #'traverse/handle-outline (fn [& _] ::rebound)
      (fn []
        (is (= ::rebound (navigate/handle-outline {})) "the alias followed the var")
        (is (not (identical? frozen @#'traverse/handle-outline))
            "the captured object is the OLD fn: the staleness the seam removes")))))

;; -----------------------------------------------------------------------------
;; Census over src/: `(def name owner/sym)` and `(def name "doc" owner/sym)`
;; -----------------------------------------------------------------------------

(def ^:private frozen-alias-pattern
  #"(?m)^\(def\s+(?:\^:\S+\s+)*([^\s\)\^\"]+)\s+(?:\"[^\"\\]*+(?:\\.[^\"\\]*+)*+\"\s+)?([a-zA-Z][\w.\-]*/[^\s\)]+)\s*\)")

(defn- src-files []
  (->> (file-seq (io/file "src"))
       (filter #(re-find #"\.clj[c]?$" (.getName ^java.io.File %)))))

(defn- file-ns [f]
  (some->> (slurp f) (re-find #"\(ns\s+(?:\^\S+\s+)?([^\s\)]+)") second symbol))

(defn census
  "Every [ns name target fn?] row for a frozen-looking alias under src/.
   Namespaces that fail to load are reported with :unloadable."
  []
  (for [f (src-files)
        :let [ns-sym (file-ns f)]
        :when ns-sym
        [_ n target] (re-seq frozen-alias-pattern (slurp f))]
    (let [loaded? (try (require ns-sym) true (catch Throwable _ false))
          v       (when loaded? (ns-resolve ns-sym (symbol n)))]
      {:ns ns-sym :name n :target target
       :fn? (boolean (and v (fn? @v)))
       :unloadable (not loaded?)})))

(deftest no-fn-valued-frozen-alias-in-src-test
  (let [rows (vec (census))]
    (is (seq (src-files)) "src/ was found (non-vacuity)")
    (is (= [] (vec (sort (map #(str (:ns %) "/" (:name %)) (filter :fn? rows)))))
        "these defs capture a fn object instead of delegating through the var")))
