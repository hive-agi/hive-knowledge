;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.kondo-heal-oracle
  "Live macro oracle for kondo-heal. Resolves a finding to its enclosing macro
   (rewrite-clj + live ns aliases) and classifies that macro into a MacroKind
   via Var introspection. Impure: slurps files, resolves Vars in the running
   image. Supplies the ports injected into hive-knowledge.audit.kondo-heal.

   Requires the finding's namespace to be loaded."
  (:require [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-knowledge.audit.kondo-heal :as kh]
            [malli.core :as m]))

;; ── enclosing-macro resolution ────────────────────────────────────────────

(defn ancestor-heads
  "Innermost-first vector of enclosing list-head symbols at [row col] in source."
  [source row col]
  (let [leaf (z/find-last-by-pos (z/of-string source {:track-position? true}) [row col])]
    (loop [zz leaf acc []]
      (if (nil? zz)
        acc
        (recur (z/up zz)
               (if (z/list? zz)
                 (let [h (some-> zz z/down z/sexpr)]
                   (if (symbol? h) (conj acc h) acc))
                 acc))))))

(defn- core-macro? [v]
  (= "clojure.core" (str (ns-name (:ns (meta v))))))

(defn resolve-enclosing
  "Finding -> fully-qualified name of the nearest non-core macro ancestor, or
   nil. Parses the file's own ns :require aliases/refers, so it resolves even
   when the finding's namespace is not loaded; target macro nss load on demand."
  [{:keys [filename row col]}]
  (when-let [src (try (slurp filename) (catch Throwable _ nil))]
    (let [ns-form (try (read-string src) (catch Throwable _ nil))
          clauses (->> ns-form (filter seq?)
                       (some #(when (= :require (first %)) (rest %))))
          {:keys [aliases refers]}
          (reduce (fn [acc c]
                    (if (vector? c)
                      (let [[lib & opts] c
                            om (apply hash-map opts)
                            acc (cond-> acc (symbol? (:as om)) (assoc-in [:aliases (:as om)] lib))
                            rfs (:refer om)]
                        (if (coll? rfs)
                          (reduce #(assoc-in %1 [:refers %2] lib) acc rfs)
                          acc))
                      acc))
                  {:aliases {} :refers {}} clauses)
          file-ns (when (symbol? (second ns-form)) (second ns-form))
          rr (fn [lib nm] (try (requiring-resolve (symbol (name lib) (name nm)))
                               (catch Throwable _ nil)))
          resolve-head (fn [h]
                         (if (qualified-symbol? h)
                           (when-let [lib (get aliases (symbol (namespace h)))]
                             (rr lib (symbol (name h))))
                           (or (when-let [lib (get refers h)] (rr lib h))
                               (when-let [nso (and file-ns (find-ns file-ns))]
                                 (ns-resolve nso h)))))]
      (some (fn [h]
              (when-let [v (resolve-head h)]
                (when (and (:macro (meta v)) (not (core-macro? v)))
                  (str (symbol v)))))
            (ancestor-heads src row col)))))

;; ── macro classification ──────────────────────────────────────────────────

(def curated-binding
  "Macro qn -> :lint-as target where the arglist shape alone is ambiguous."
  {"uncomplicate.commons.core/with-release" "clojure.core/let"
   "uncomplicate.commons.core/let-release"  "clojure.core/let"
   "clojure.core.logic/fresh"               "clojure.core/fn"
   "clojure.core.logic/run"                 "clojure.core/fn"
   "clojure.core.logic/run*"                "clojure.core/fn"
   "clojure.core.logic/project"             "clojure.core/fn"})

(def curated-generative
  "Macros that generate extra vars — need a clj-kondo hook, not :lint-as."
  #{"hive-dsl.adt/defadt"})

(defn target-for
  "Pick a :lint-as target for macro qn given its arglists: curated override,
   else test/property/bench generator -> deftest (defn breaks their non-defn
   shape), else def* -> defn, leading-binding-vector -> let, else nil."
  [qn arglists]
  (or (curated-binding qn)
      (let [nm   (name (symbol qn))
            arg1 (ffirst arglists)]
        (cond
          (and (str/starts-with? nm "def") (symbol? arg1)
               (re-find #"defprop|test|bench|spec" nm)) "clojure.test/deftest"
          (and (str/starts-with? nm "def") (symbol? arg1)) "clojure.core/defn"
          (vector? arg1)                                   "clojure.core/let"
          :else                                            nil))))

(defn macro-oracle
  "head-qn -> MacroKind. Port 2 for kondo-heal. A qualified head's namespace
   loads on demand."
  [qn]
  (let [s (symbol qn)
        v (try (if (qualified-symbol? s) (requiring-resolve s) (resolve s))
               (catch Throwable _unresolvable-is-unknown nil))]
    (cond
      (or (nil? v) (not (:macro (meta v)))) (kh/macro-kind :macro-kind/unknown {})
      (contains? curated-generative qn)     (kh/macro-kind :macro-kind/generative {})
      :else (if-let [t (target-for qn (:arglists (meta v)))]
              (kh/macro-kind :macro-kind/binding {:target-qn t})
              (kh/macro-kind :macro-kind/unknown {})))))

(defn ports
  "Injected port map for kh/default-classifiers."
  []
  {:resolve-enclosing resolve-enclosing
   :macro-oracle      macro-oracle})

;; ── Contracts ───────────────────────────────────────────────────────────────

(def ^:private MacroKindValue
  [:multi {:dispatch :adt/variant}
   [:macro-kind/binding
    [:map [:adt/type [:= :MacroKind]] [:adt/variant [:= :macro-kind/binding]]
     [:target-qn :string]]]
   [:macro-kind/generative
    [:map [:adt/type [:= :MacroKind]] [:adt/variant [:= :macro-kind/generative]]]]
   [:macro-kind/unknown
    [:map [:adt/type [:= :MacroKind]] [:adt/variant [:= :macro-kind/unknown]]]]])

(m/=> ancestor-heads [:=> [:cat :string :int :int] [:vector :symbol]])
(m/=> resolve-enclosing
      [:=> [:cat [:map [:filename {:optional true} [:maybe :string]]
                  [:row {:optional true} [:maybe :int]]
                  [:col {:optional true} [:maybe :int]]]]
       [:maybe :string]])
(m/=> target-for
      [:=> [:cat :string [:maybe [:sequential [:sequential :any]]]]
       [:maybe [:enum "clojure.core/let" "clojure.core/fn" "clojure.test/deftest"
                "clojure.core/defn"]]])
(m/=> macro-oracle [:=> [:cat :string] MacroKindValue])
(m/=> ports [:=> [:cat] [:map [:resolve-enclosing ifn?] [:macro-oracle ifn?]]])
