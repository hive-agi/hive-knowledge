;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.lifecycle.wrap-var
  "The one alter-var-root wrapper installer for addon hooks that reach into a
   host namespace.

   A wrapper guarded only by `(when-not (get (meta @v) meta-key) ...)` is a
   one-way latch: the second call sees the guard key and skips, so a hot reload
   loads new code the live var never reaches and the closure installed at the
   FIRST mount keeps serving. The reload reports success and the behaviour does
   not change.

   `wrap-root!` keeps a route back: it stashes the unwrapped root under
   `stash-key` on the installed value's metadata, so a later call re-wraps FROM
   that original with the CURRENT wrapper-fn. Re-wrapping stays idempotent in
   effect — one wrapper over one original, however many times it runs.

   `stash-key` is a parameter rather than a constant because a live image
   already carries wrappers stashed under a caller's own key; passing that key
   lets the caller adopt this namespace without re-latching its running image."
  (:require [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def default-stash-key
  "Metadata key holding the unwrapped root of a wrapped var."
  ::original)

(defn wrap-root!
  "Install `(wrapper-fn original)` as the root of `target-var`, tagged with
   `meta-key` and carrying the unwrapped root under `stash-key`.

   Returns true when it wrote, nil when there was nothing to do.
   wrapper-fn: (fn [original-fn] -> replacement-fn)."
  ([target-var meta-key wrapper-fn]
   (wrap-root! target-var meta-key wrapper-fn default-stash-key))
  ([target-var meta-key wrapper-fn stash-key]
   (let [current  @target-var
         m        (meta current)
         original (get m stash-key)]
     (when (or (not (get m meta-key)) original)
       (let [base (or original current)]
         (alter-var-root target-var
                         (constantly (with-meta (wrapper-fn base)
                                       {meta-key true stash-key base})))
         true)))))

(defn unwrap-root!
  "Restore the stashed unwrapped root of `target-var`.
   Returns true when it restored, nil when the var carries no stash."
  ([target-var]
   (unwrap-root! target-var default-stash-key))
  ([target-var stash-key]
   (when-let [base (get (meta @target-var) stash-key)]
     (alter-var-root target-var (constantly base))
     true)))

(defn wrap-var!
  "Resolve `sym` and wrap it via `wrap-root!`, logging `log-msg` when applied.
   Returns true when applied, nil when the symbol does not resolve or there was
   nothing to do."
  ([sym meta-key wrapper-fn log-msg]
   (wrap-var! sym meta-key wrapper-fn log-msg default-stash-key))
  ([sym meta-key wrapper-fn log-msg stash-key]
   (when-let [target-var (r/guard Exception nil (requiring-resolve sym))]
     (when (wrap-root! target-var meta-key wrapper-fn stash-key)
       (log/info log-msg)
       true))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private WrappedVar
  "A clojure.lang.Var — the target of alter-var-root. A var is not ifn?, so
   `[:fn var?]` would not accept it; instance check is the honest schema."
  [:fn {:error/message "should be a Var"} #(instance? clojure.lang.Var %)])

(def ^:private WrapperFn
  "(fn [original] -> replacement)."
  ifn?)

(m/=> wrap-root!
      [:function
       [:=> [:cat WrappedVar :keyword WrapperFn] [:maybe [:= true]]]
       [:=> [:cat WrappedVar :keyword WrapperFn :keyword] [:maybe [:= true]]]])

(m/=> unwrap-root!
      [:function
       [:=> [:cat WrappedVar] [:maybe [:= true]]]
       [:=> [:cat WrappedVar :keyword] [:maybe [:= true]]]])

(m/=> wrap-var!
      [:function
       [:=> [:cat symbol? :keyword WrapperFn :string] [:maybe [:= true]]]
       [:=> [:cat symbol? :keyword WrapperFn :string :keyword] [:maybe [:= true]]]])
