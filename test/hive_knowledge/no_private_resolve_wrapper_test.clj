(ns hive-knowledge.no-private-resolve-wrapper-test
  "hive-dsl.resolve/try-resolve is the one soft resolver: a qualified symbol in,
   the var or nil out, Throwable rescued. A private defn under src/ whose body is
   only (requiring-resolve ..), bare or inside rescue or try, is another copy of
   it. This gate fails on a new one. The copies that differ on purpose are listed
   in `allowed`, each with the reason it stays."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]))

(def allowed
  "Private wrappers that stay, keyed by qualified name, with why."
  {'hive-knowledge.basic-tools.overload/try-resolve
   "test seam: overload tests with-redefs this var"
   'hive-knowledge.graph.synthetic/try-resolve-fn
   "test seam: synthetic GC tests with-redefs this var"
   'hive-knowledge.lsp-inference.persist/resolve-fn
   "catches Exception only and logs the failure at debug"
   'hive-knowledge.crystal.tools/resolve-add-edge!
   "takes no argument: resolves one fixed symbol"
   'hive-knowledge.contracts-provider/resolve-fn
   "logs the failure at warn"
   'hive-knowledge.graph-algos.adapters.default/safe-resolve
   "catches Exception only and logs the failure at debug"
   'hive-knowledge.graph-algos.synth.loop-conductance/safe-resolve
   "catches Exception only and logs the failure at debug"
   'hive-knowledge.graph.synthetic-quality/safe-resolve
   "catches Exception only and logs the failure at debug"})

(defn- clj-sources []
  (->> (file-seq (io/file "src"))
       (filter #(.isFile ^java.io.File %))
       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))))

(defn- top-level-forms [^java.io.File file]
  (->> (n/children (p/parse-file-all file))
       (filter #(= :list (n/tag %)))
       (keep #(try (n/sexpr %) (catch Exception _ nil)))))

(defn- core-call
  "The call a body reduces to once rescue and try are peeled off."
  [form]
  (if (and (seq? form) (symbol? (first form)))
    (case (name (first form))
      "rescue" (recur (last form))
      "try"    (recur (second form))
      form)
    form))

(defn- private-defn? [form]
  (and (seq? form)
       (symbol? (second form))
       (or (= 'defn- (first form))
           (and (= 'defn (first form)) (:private (meta (second form)))))))

(defn- resolve-wrapper? [form]
  (when (private-defn? form)
    (let [body (drop-while #(or (string? %) (map? %)) (nnext form))
          [params & exprs] body]
      (and (vector? params)
           (= 1 (count exprs))
           (let [c (core-call (first exprs))]
             (and (seq? c) (= 'requiring-resolve (first c))))))))

(defn- wrappers
  "Qualified names of every private requiring-resolve wrapper under src/."
  []
  (set (for [f (clj-sources)
             :let [[ns-decl & forms] (top-level-forms f)]
             :when (and (seq? ns-decl) (= 'ns (first ns-decl)))
             form forms
             :when (resolve-wrapper? form)]
         (symbol (str (second ns-decl)) (str (second form))))))

(deftest no-new-private-resolve-wrapper-test
  (let [found (wrappers)
        new   (sort (remove (set (keys allowed)) found))]
    (is (seq (clj-sources)) "sources were found, so an empty result means something")
    (is (empty? new)
        (str "private requiring-resolve wrappers; call hive-dsl.resolve/try-resolve "
             "instead, or add the var to `allowed` with the reason it differs: "
             (vec new)))))

(deftest allowed-wrappers-still-exist-test
  ;; A removed or migrated wrapper leaves its entry behind; drop it from `allowed`.
  (let [stale (sort (remove (wrappers) (keys allowed)))]
    (is (empty? stale) (str "entries in `allowed` that are no longer wrappers: " (vec stale)))))
