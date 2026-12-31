;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.kondo-heal-apply
  "Boundary for kondo-heal: run strict clj-kondo, preview the heal plan, and
   judge whether an apply regressed. Impure — shells clj-kondo, reads files.

   A :lint-as guess can inject :syntax / :conflicting-fn-arity when the target
   shape mismatches the macro; verify-apply flags those so a caller rolls back.

   The program is reached through one port, `*kondo-runner*` (an IKondoRunner,
   read at call time). The default runner locates clj-kondo through
   hive-system's binary registry and refuses with :kondo/not-installed when it
   is absent; a caller, a test above all, binds its own runner instead."
  (:require [clojure.java.shell :as sh]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.audit.kondo-heal :as kh]
            [hive-knowledge.audit.kondo-heal-oracle :as o]
            [hive-system.shell.binary :as binary]
            [malli.core :as m]))

;; =============================================================================
;; Port: the clj-kondo run
;; =============================================================================

(defprotocol IKondoRunner
  "Runs clj-kondo: the one place this namespace reaches the program."
  (-run [this root args]
    "Run clj-kondo with ARGS (strings) in directory ROOT.
     -> {:exit int :out string :err string}"))

(def kondo-binary
  "clj-kondo's identity in hive-system's binary registry."
  #:binary{:id :clj-kondo :bin "clj-kondo"})

(def ^:private kondo-registered
  "Registers `kondo-binary` on load. `def`, not `defonce`: a reload
   re-registers, and registration is keyed by id, so it is idempotent."
  (binary/register! kondo-binary))

(defrecord ShellKondoRunner []
  IKondoRunner
  (-run [_ root args]
    (let [located (binary/locate :clj-kondo)]
      (if (r/ok? located)
        (apply sh/sh (concat [(:path (:ok located))] args [:dir root]))
        (throw (ex-info "clj-kondo is not installed on this host: strict lint cannot run"
                        {:type :kondo/not-installed :root root :args (vec args)
                         :locate located}))))))

(def ^:dynamic *kondo-runner*
  "The runner `kondo-run` uses. Read at CALL time, so a binding is honoured by
   every caller downstream (heal-preview, apply-heal!, kondo-sync) without any
   of them growing a runner parameter."
  (->ShellKondoRunner))

(defn kondo-run
  "Run clj-kondo with ARGS under ROOT through `*kondo-runner*`.
   -> {:exit int :out string :err string}"
  [root args]
  (-run *kondo-runner* root args))

(def dangerous-types
  "Error types that signal a bad :lint-as target (macro-shape mismatch)."
  #{:syntax :conflicting-fn-arity "syntax" "conflicting-fn-arity"})

(defn regressions
  "New error findings in `after` absent from `before` (keyed file+row+type)."
  [before after]
  (let [k    (juxt :filename :row :type)
        seen (set (map k before))]
    (vec (remove #(contains? seen (k %)) after))))

(defn verify-apply
  "Pure verdict over before/after error findings.
   {:regressions [f] :introduced-types #{t} :regressed? bool};
   regressed? when any regression carries a dangerous type."
  [before after]
  (let [regs (regressions before after)]
    {:regressions       regs
     :introduced-types  (set (map :type regs))
     :regressed?        (boolean (some dangerous-types (map :type regs)))}))

(defn strict-findings
  "Run strict clj-kondo over `paths` (relative to `root`); return error findings
   with absolute :filename."
  [root paths]
  (let [args   (concat ["--lint"] paths ["--config" "{:output {:format :edn}}"])
        out    (:out (kondo-run root args))
        parsed (try (edn/read-string out) (catch Throwable _ {:findings []}))]
    (->> (:findings parsed)
         (filter #(= :error (:level %)))
         (mapv (fn [f] (update f :filename
                               #(if (str/starts-with? % "/") % (str root "/" %))))))))

(defn heal-preview
  "Read-only: lint `paths` under `root`, classify via the live oracle, return the
   generated :lint-as config + counts. No writes."
  [root paths]
  (let [errs (strict-findings root paths)
        p    (kh/plan (kh/default-classifiers (o/ports)) errs)]
    {:errors       (count errs)
     :lint-as      (kh/->lint-as-config p)
     :needs-hook   (:needs-hook p)
     :genuine      (frequencies (map :type (:genuine p)))
     :unclassified (count (:unclassified p))}))

(defn config-path
  "Absolute path to a project's clj-kondo config."
  [root]
  (str root "/.clj-kondo/config.edn"))

(defn read-config
  "Read a project's .clj-kondo/config.edn as EDN, or {} when absent/unreadable."
  [root]
  (try (edn/read-string (slurp (config-path root)))
       (catch Throwable _ {})))

(defn merge-lint-as
  "Merge a generated :lint-as fragment (symbol->symbol) into config's :lint-as.
   Existing entries win: additive and idempotent, never clobbers manual config."
  [config fragment]
  (update config :lint-as #(merge (or fragment {}) (or % {}))))

(defn lint-as-ops
  "Pure: carto refactor-tx op specs that register each `fragment` entry
   (symbol->symbol) under :lint-as of the EDN file at `path`. One
   :edn-assoc-in per entry, sorted, so the tx is deterministic and the rest of
   the file (formatting, comments) is left to carto's CST edit."
  [path fragment]
  (mapv (fn [[sym target]]
          {:op :edn-assoc-in :file path
           :key-path [":lint-as" (str sym)] :new-body (str target)})
        (sort-by (comp str key) fragment)))

(defn carto-config-writer
  "Default config-writer port: route `ops` through carto's refactor-tx
   (atomic, snapshot-rollback, comment/format preserving) when hive-carto is
   on the classpath. Returns nil when it is not, so the caller falls back."
  []
  (when-let [handle (try (requiring-resolve
                          'hive-carto.cartography.handlers.refactor-tx/handle-refactor-tx)
                         (catch Throwable _hive-carto-not-on-classpath nil))]
    (fn [root ops]
      (handle {:scope root :skip-verify? true :ops ops}))))

(defn write-lint-as!
  "Register `fragment` under :lint-as in `root`'s config.edn. Writes through
   `writer` (fn [root ops], default `carto-config-writer`); with no writer
   available it falls back to a raw spit of the merged config. The write is
   judged by its post-condition, not the writer's reply: true when every
   fragment key is present in the re-read config."
  ([root current fragment] (write-lint-as! root current fragment (carto-config-writer)))
  ([root current fragment writer]
   (let [path (config-path root)]
     (if writer
       (try (writer root (lint-as-ops path fragment))
            (catch Throwable _writer-failed-postcondition-decides nil))
       (spit path (pr-str (merge-lint-as current fragment))))
     (let [written (:lint-as (read-config root))]
       (every? #(contains? written %) (keys fragment))))))

(defn apply-heal!
  "Heal `paths` under `root`. Read-only when :dry-run? (default true).

   No new registrations             -> {:status :noop}.
   :dry-run? with pending entries    -> {:status :preview :would-add {sym sym} :needs-hook #{}}.
   Otherwise: write the merged :lint-as, re-lint, verify-apply, and on a
   regression restore the exact prior bytes:
     {:status :applied|:rolled-back :verdict {...} :before n :after n}."
  [root paths & {:keys [dry-run?] :or {dry-run? true}}]
  (let [preview    (heal-preview root paths)
        fragment   (get-in preview [:lint-as :lint-as])
        needs-hook (:needs-hook preview)]
    (if (empty? fragment)
      {:status :noop :needs-hook needs-hook}
      (let [path      (config-path root)
            snapshot  (slurp path)
            current   (edn/read-string snapshot)
            would-add (into (sorted-map)
                            (remove (fn [[k _]] (contains? (:lint-as current) k)) fragment))]
        (cond
          (empty? would-add)
          {:status :noop :needs-hook needs-hook}

          dry-run?
          {:status :preview :would-add would-add :needs-hook needs-hook}

          :else
          (let [before (strict-findings root paths)]
            (write-lint-as! root current would-add)
            (let [after   (strict-findings root paths)
                  verdict (verify-apply before after)]
              (if (:regressed? verdict)
                (do (spit path snapshot)
                    {:status :rolled-back :verdict verdict :would-add would-add
                     :needs-hook needs-hook})
                {:status :applied :verdict verdict :would-add would-add
                 :before (count before) :after (count after)
                 :needs-hook needs-hook}))))))))

(defn heal-check
  "Pure re-frame decision: map heal coeffects to the effect map.
   cofx {:root str :paths [str] :dirty? bool :healing? bool}
   -> {:kondo/heal {:root :paths :dry-run? true}} when a heal is warranted, else {}.
   Guards re-entrancy: emits nothing while a heal is already in flight."
  [{:keys [root paths dirty? healing?]}]
  (if (and root (seq paths) dirty? (not healing?))
    {:kondo/heal {:root root :paths paths :dry-run? true}}
    {}))

(m/=> kondo-run
      [:=> [:cat :string [:sequential :string]]
       [:map [:exit :int] [:out :string] [:err :string]]])

(m/=> regressions
      [:=> [:cat [:sequential :map] [:sequential :map]] [:sequential :map]])

(m/=> verify-apply
      [:=> [:cat [:sequential :map] [:sequential :map]]
       [:map
        [:regressions [:sequential :map]]
        [:introduced-types [:set :any]]
        [:regressed? :boolean]]])

(m/=> apply-heal! [:=> [:cat :string [:sequential :string] [:* :any]] :map])

(m/=> heal-check [:=> [:cat :map] :map])

(m/=> merge-lint-as [:=> [:cat :map :map] :map])

(m/=> read-config [:=> [:cat :string] :map])

(m/=> config-path [:=> [:cat :string] :string])
(m/=> strict-findings
      [:=> [:cat :string [:sequential :string]] [:vector :map]])

(m/=> heal-preview
      [:=> [:cat :string [:sequential :string]]
       [:map [:errors :int] [:lint-as :map] [:needs-hook [:set :string]]
        [:genuine [:map-of :any :int]] [:unclassified :int]]])

(m/=> lint-as-ops
      [:=> [:cat :string [:maybe [:map-of :any :any]]]
       [:vector [:map [:op [:= :edn-assoc-in]] [:file :string]
                 [:key-path [:tuple [:= ":lint-as"] :string]] [:new-body :string]]]])

(m/=> carto-config-writer
      [:=> [:cat] [:maybe [:fn {:gen/return (fn [_root _ops] nil)} ifn?]]])

(m/=> write-lint-as!
      [:function
       [:=> [:cat :string [:maybe :map] [:maybe [:map-of :any :any]]] :boolean]
       [:=> [:cat :string [:maybe :map] [:maybe [:map-of :any :any]]
             [:maybe [:fn {:gen/return (fn [_root _ops] nil)} ifn?]]] :boolean]])
