;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.malli-kondo-types
  "Emit registered malli m/=> function-schemas as a clj-kondo :type-mismatch
   imports config, scoped to a project. Idempotent: rewrites only on change.

   Registry-sourced: reads (malli.core/function-schemas); an ns contributes only
   after it is evaluated in this JVM."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [malli.clj-kondo :as mck]))

(defn imports-config-path
  "Absolute path to a project's malli-types clj-kondo imports config."
  [project-root]
  (str project-root "/.clj-kondo/imports/metosin/malli-types-clj/config.edn"))

(defn- ns->abs-file
  "Absolute source path backing a loaded ns symbol on the classpath, or nil."
  [ns-sym]
  (some (fn [ext]
          (let [rel (-> (name ns-sym)
                        (str/replace "-" "_")
                        (str/replace "." "/")
                        (str ext))]
            (some-> (io/resource rel) .getFile)))
        [".clj" ".cljc"]))

(defn project-ns-syms
  "Loaded ns symbols with m/=> schemas whose source file lives under project-root."
  [project-root]
  (let [root (str project-root)]
    (->> (keys (m/function-schemas))
         (filter (fn [ns-sym]
                   (when-let [f (ns->abs-file ns-sym)]
                     (str/starts-with? f root))))
         sort
         vec)))

(defn collect-project
  "Collected malli.clj-kondo schema descriptors for project-root's schema nses."
  [project-root]
  (into [] (mapcat mck/collect) (project-ns-syms project-root)))

(defn emit-types!
  "Write project-root's registered m/=> schemas as a clj-kondo :type-mismatch
   imports config. Idempotent: skips the write when the config is unchanged.

   :nses  explicit ns-symbol coll, overriding project auto-discovery.

   Returns {:status :written|:unchanged|:noop :path str :ns-count n :fn-count n}."
  [project-root & {:keys [nses]}]
  (let [nses'     (if (seq nses) (mapv symbol nses) (project-ns-syms project-root))
        collected (into [] (mapcat mck/collect) nses')
        path      (imports-config-path project-root)]
    (if (empty? collected)
      {:status :noop :path path :ns-count 0 :fn-count 0}
      (let [cfg   (mck/linter-config collected)
            prior (when (.exists (io/file path))
                    (try (edn/read-string (slurp path)) (catch Throwable _ nil)))
            stats {:path     path
                   :ns-count (count (distinct (map :ns collected)))
                   :fn-count (count collected)}]
        (if (= prior cfg)
          (assoc stats :status :unchanged)
          (do (mck/save! cfg :clj {:clj-kondo-dir-path [(str project-root)]})
              (assoc stats :status :written)))))))

(m/=> imports-config-path [:=> [:cat :string] :string])

(m/=> ns->abs-file [:=> [:cat :symbol] [:maybe :string]])

(m/=> project-ns-syms [:=> [:cat :string] [:sequential :symbol]])

(m/=> collect-project [:=> [:cat :string] [:sequential :map]])

(m/=> emit-types! [:=> [:cat :string [:* :any]] :map])