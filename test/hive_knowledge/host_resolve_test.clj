(ns hive-knowledge.host-resolve-test
  "Every hive-mcp symbol that src/ resolves at run time (a quoted
   'hive-mcp.<ns>/<name> handed to requiring-resolve, resolve, find-var,
   ns-resolve or a local resolve-api! helper) must exist on the declared test
   classpath, which carries the hive-mcp host jar (deps.edn :test alias).

   A soft resolve of a namespace that does not exist answers nil, and the
   caller treats nil as 'host absent' and carries on, so a renamed or invented
   namespace fails silently (kanban [HK-HISTORY-DEAD-FACADE]). This test makes
   the silence loud. `known-dead` pins the symbols that are dead today, each
   with its follow-up; a new dead resolve fails, and so does a pinned one that
   resolves again or leaves the source, so the pin list only shrinks.

   Symbols built at run time from strings are not seen."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private quoted-host-symbol
  #"'(hive-mcp\.[A-Za-z0-9.\-]+)/([^\s\)\]\}\"]+)")

(defn- source-files []
  (->> (file-seq (io/file "src"))
       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))
       (sort-by str)))

(defn- host-resolves
  "{symbol [\"path:line\" ...]} for every quoted hive-mcp symbol in src/."
  []
  (reduce (fn [acc [f n line]]
            (reduce (fn [acc [_ ns-part name-part]]
                      (update acc (symbol ns-part name-part) (fnil conj [])
                              (str f ":" n)))
                    acc
                    (re-seq quoted-host-symbol line)))
          {}
          (for [f (source-files)
                [i line] (map-indexed vector (str/split-lines (slurp f)))]
            [f (inc i) line])))

(defn- ns-file-on-classpath? [ns-sym]
  (let [base (-> (str ns-sym) (str/replace "-" "_") (str/replace "." "/"))]
    (boolean (some #(io/resource (str base %)) [".clj" ".cljc" "__init.class"]))))

(defn- verdict
  "How `sym` stands on this classpath: :ok, :absent-ns (no such namespace),
   :absent-var (the namespace has no such var) or :load-error."
  [sym]
  (if-not (ns-file-on-classpath? (symbol (namespace sym)))
    :absent-ns
    (try (if (requiring-resolve sym) :ok :absent-var)
         (catch Throwable _ :load-error))))

(def ^:private known-dead
  "Dead resolves that are allowed for a written reason. Empty since
   [HK-DEAD-RESOLVES]: every resolve the HK-HISTORY-DEAD-FACADE report listed
   was re-pointed at a seam that exists."
  '#{})

(def ^:private host-on-classpath?
  (ns-file-on-classpath? 'hive-mcp.vectordb.kanban-facade))

(deftest host-jar-is-on-the-test-classpath
  (is host-on-classpath? "the :test alias must carry the hive-mcp host jar"))

(deftest every-run-time-resolved-host-symbol-exists
  (when host-on-classpath?
    (let [resolves (host-resolves)
          verdicts (into {} (map (juxt identity verdict)) (keys resolves))
          dead     (into {} (remove (comp #{:ok :load-error} val)) verdicts)]
      (testing "a run-time resolve names a symbol the host does not have"
        (is (empty? (apply dissoc dead known-dead))
            (pr-str (into (sorted-map)
                          (map (fn [[s v]] [s [v (resolves s)]]))
                          (apply dissoc dead known-dead)))))
      (testing "a pinned dead symbol resolves again or left the source: unpin it"
        (is (= known-dead (set (filter dead known-dead)))
            (pr-str (remove dead known-dead)))))))
