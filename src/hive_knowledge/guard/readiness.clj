;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.readiness
  "Readiness of the alternative a deny prescribes.

   A rule that refuses a tool usually names the one to use instead. When that
   alternative is not installed, the refusal leaves the agent with no way to do
   the work. A rule declares what its alternative needs under `:rule/requires`:

     :rule/requires [[:carto/tier \"rs\"]
                     [:bin \"cargo\"]
                     [:bin \"rustfmt\" {:install \"rustup component add rustfmt\"}]]

   Each requirement is `[kind arg]` or `[kind arg opts]`. A CHECKER per kind,
   (fn [arg opts] -> Readiness | nil), lives in an OPEN registry: a new kind is
   a registration, never an edit here.

     Readiness  {:ready? bool :install string}
     nil        the checker cannot say (its backing library is absent)

   `soften` turns a `:deny` into a `:warn` only on POSITIVE evidence that some
   requirement is not ready. An unknown kind, a malformed requirement, a nil
   answer or a throwing checker leaves the deny standing: a requirement that
   cannot be checked must not disarm a rule.

   Checking is effectful (PATH lookups, a tier probe), so it runs at the addon
   boundary, after the pure engine has decided.

   :carto/tier is soft-resolved: nothing here requires hive-carto, so its
   checker answers nil when hive-carto is not on the classpath."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-spi.guard.decision :as gd]
            [hive-dsl.resolve :refer [try-resolve]]))

;;; ===========================================================================
;;; Shapes
;;; ===========================================================================

(def Requirement
  "One entry of `:rule/requires`."
  (m/schema [:or
             [:tuple :keyword :string]
             [:tuple :keyword :string [:map {:closed false}
                                       [:install {:optional true} :string]]]]))

(def Readiness
  "A checker's answer when it can say."
  (m/schema [:map {:closed false}
             [:ready? :boolean]
             [:install {:optional true} [:maybe :string]]]))

(defn requirement?
  "True when `x` is a well-formed requirement. Pure; never throws."
  [x]
  (try (m/validate Requirement x) (catch Exception _ false)))

;; requirement? exists to answer "is x a Requirement" for arbitrary x; its
;; contract is intentionally permissive (:any in, :boolean out), not
;; :any-saturated (the output is tight).
(m/=> requirement? [:=> [:cat :any] :boolean])

;;; ===========================================================================
;;; Checking
;;; ===========================================================================

(defn check
  "Check one requirement against `registry` (kind -> checker).

   Returns a Result:
     (ok {:requirement req :ready? bool :install string})
     (err :readiness/malformed | :readiness/unknown-kind | :readiness/unknown
          | :readiness/checker-failed  {:requirement req ...})
   Never throws."
  [registry req]
  (if-not (requirement? req)
    (r/err :readiness/malformed {:requirement req})
    (let [[kind arg opts] req]
      (if-let [checker (get registry kind)]
        (let [res (try (r/ok (checker arg (or opts {})))
                       (catch Throwable t
                         (r/err :readiness/checker-failed
                                {:requirement req :message (ex-message t)})))]
          (cond
            (r/err? res) res

            (nil? (:ok res))
            (r/err :readiness/unknown {:requirement req})

            (not (m/validate Readiness (:ok res)))
            (r/err :readiness/checker-failed
                   {:requirement req :message "checker answered no Readiness"})

            :else
            (r/ok (cond-> (assoc (:ok res) :requirement req)
                    (:install opts) (assoc :install (:install opts))))))
        (r/err :readiness/unknown-kind {:requirement req :kind kind})))))

(m/=> check [:=> [:cat :map :any] :any])

(defn unready
  "The checked requirements of `requires` that are positively NOT ready, in
   order. Requirements that could not be checked are logged and skipped."
  [registry requires]
  (into []
        (keep (fn [req]
                (let [res (check registry req)]
                  (if (r/ok? res)
                    (when-not (:ready? (:ok res)) (:ok res))
                    (do (log/warn "guard: readiness not checked; the deny stands for it"
                                  (dissoc res :error) {:reason (:error res)})
                        nil)))))
        requires))

(m/=> unready [:=> [:cat :map [:sequential :any]] [:vector :map]])

(defn- requirement-label
  [[kind arg]]
  (str (if (namespace kind) (str (namespace kind) "/" (name kind)) (name kind)) " " arg))

(defn unready-reason
  "The text appended to a softened deny. Pure."
  [missing]
  (str "The prescribed alternative is not ready, so this is a warning, not a refusal. "
       "Ask the user to install it:\n"
       (str/join "\n"
                 (map (fn [{:keys [requirement install]}]
                        (str "  - " (requirement-label requirement)
                             (when-not (str/blank? install) (str ": " install))))
                      missing))))

(m/=> unready-reason [:=> [:cat [:sequential [:map {:closed false}]]] :string])

(defn soften
  "`decision`, downgraded to a `:warn` when it is a `:deny` and `missing` (the
   `unready` answer for its rule) is non-empty. Pure.

   The warn keeps the rule id and citations, appends `unready-reason` to the
   reason, and records `:guard/softened-from :deny` and `:guard/unready`."
  [decision missing]
  (if (and (= :deny (:guard/verdict decision)) (seq missing))
    (assoc decision
           :guard/verdict       :warn
           :guard/reason        (str (:guard/reason decision) "\n\n" (unready-reason missing))
           :guard/softened-from :deny
           :guard/unready       (mapv :requirement missing))
    decision))

(m/=> soften [:=> [:cat [:map {:closed false}] [:sequential [:map {:closed false}]]] [:map {:closed false}]])

(defn soften-unready
  "`decision` with every deny whose rule's `:rule/requires` is not ready
   softened to a warn.

     rules     the rule set `decision` was folded from
     registry  kind -> checker
     decide-fn (fn [rules event] -> decision), the engine's pure fold

   The fold reports ONE rule, so softening it could hide another deny that
   matched too. Each softened rule is therefore removed and the event folded
   again over the rest, until the answer is not a softenable deny; the
   softened warns and that last answer are folded together. A second deny
   whose alternative IS ready still refuses.

   Checks nothing unless `decision` is a `:deny` whose rule has requirements.
   Bounded by the rule count."
  [rules registry decision event decide-fn]
  (loop [rules rules, d decision, softened []]
    (let [rule    (when (= :deny (:guard/verdict d))
                    (some #(when (= (:rule/id %) (:guard/rule-id d)) %) rules))
          missing (when (seq (:rule/requires rule))
                    (unready registry (:rule/requires rule)))]
      (if (seq missing)
        (let [others (vec (remove #(= (:rule/id %) (:rule/id rule)) rules))]
          (recur others
                 (merge (decide-fn others event) (select-keys d [:guard/enforcing?]))
                 (conj softened (soften d missing))))
        (if (seq softened)
          (gd/strongest (conj softened d))
          d)))))

;; A decision is a :guard/*-namespaced map (hive-spi.guard.decision); the
;; verdict keyword is the only key this fn's callers rely on.
(m/=> soften-unready [:=> [:cat [:sequential [:map {:closed false}]] :map
                           [:map {:closed false}] [:map {:closed false}]
                           [:fn ifn?]]
                      [:map {:closed false}]])

;;; ===========================================================================
;;; Default checkers
;;; ===========================================================================

(def polyglot-tiers
  "What each foreign carto tier needs, by file extension: the language, the
   tier addon that claims it, and the toolchain binary its helper is built and
   run with. Data, so a rule's `:rule/requires` and the install it names are
   read from one place."
  {"rs"  {:language "Rust" :addon "hive-shape-rust" :bin "cargo"
          :install  "install Rust with rustup (https://rustup.rs), then `rustup default stable`"}
   "go"  {:language "Go"   :addon "hive-shape-go"   :bin "go"
          :install  "install Go (https://go.dev/dl) and put `go` on the PATH"}
   "zig" {:language "Zig"  :addon "hive-shape-zig"  :bin "zig"
          :install  "install Zig (https://ziglang.org/download) and put `zig` on the PATH"}})

(defn tier-requires
  "The `:rule/requires` a carto-first rule over `ext` sources declares: the
   carto tier for the extension and its toolchain binary. nil for an
   extension no foreign tier is known for. Pure."
  [ext]
  (when-let [{:keys [bin]} (get polyglot-tiers ext)]
    [[:carto/tier ext] [:bin bin]]))

(m/=> tier-requires [:=> [:cat :string] [:maybe [:vector Requirement]]])

(defn tier-install
  "The install text for the `ext` tier. `why` is :unclaimed (no tier claims
   the extension: mount the addon) or :toolchain (the tier is mounted but its
   toolchain is not usable). Pure."
  [ext why]
  (let [{:keys [language addon install]} (get polyglot-tiers ext)]
    (case why
      :unclaimed (str "no carto language tier claims ." ext " files: mount "
                      (or addon "the tier addon for that language"))
      :toolchain (str "the ." ext " tier's toolchain is not usable"
                      (when install (str " (" language ": " install ")"))))))

(m/=> tier-install [:=> [:cat :string [:enum :unclaimed :toolchain]] :string])

(defn bin-install
  "The install text for binary `bin`: the toolchain's own when `bin` is a
   known tier's (`polyglot-tiers`), else a generic PATH hint. Pure."
  [bin]
  (or (some (fn [[_ t]] (when (= bin (:bin t)) (:install t))) polyglot-tiers)
      (str "install `" bin "` and put it on the PATH")))

(m/=> bin-install [:=> [:cat :string] :string])

(defn on-path?
  "True when an executable file named `bin` is in one of `path`'s
   directories (a PATH string)."
  [path bin]
  (boolean
   (when-not (or (str/blank? path) (str/blank? bin) (str/includes? bin "/"))
     (some (fn [dir]
             (let [f (io/file dir bin)]
               (and (.isFile f) (.canExecute f))))
           (str/split path (re-pattern java.io.File/pathSeparator))))))

(m/=> on-path? [:=> [:cat :any :any] :boolean])

(defn make-bin-checker
  "A `:bin` checker over `path-fn`, (fn [] -> PATH string). The port lets a
   test name the PATH instead of depending on the machine's. The install
   named is `bin-install`'s."
  [path-fn]
  (fn [bin _opts]
    {:ready?  (on-path? (path-fn) bin)
     :install (bin-install bin)}))

(m/=> make-bin-checker [:=> [:cat [:fn ifn?]] [:fn ifn?]])

(def bin-checker
  "`:bin` over this process's PATH."
  (make-bin-checker #(System/getenv "PATH")))

(def ^:private tier-for-path-sym 'hive-carto.cartography.lang.tier/tier-for-path)
(def ^:private index-module-sym 'hive-carto.cartography.lang.ports/index-module)
(def ^:private lang-index-sym 'hive-carto.cartography.lang.ports/ILangIndex)

(defn carto-tier-port
  "The soft-resolved hive-carto port for `:carto/tier`, or nil when hive-carto
   is not on the classpath:
     {:tier-for (fn [path] -> tier|nil)
      :probe    (fn [tier] -> bool|nil)}   nil = the tier cannot index at all"
  []
  (let [tier-for (try-resolve tier-for-path-sym)
        index    (try-resolve index-module-sym)
        proto    (some-> (try-resolve lang-index-sym) deref)]
    (when (and tier-for index proto)
      {:tier-for tier-for
       :probe    (fn [tier]
                   (when (satisfies? proto tier)
                     (true? (:available? (index tier "." {:probe? true})))))})))

(m/=> carto-tier-port [:=> [:cat] [:maybe [:map {:closed false}]]])

(defn make-carto-tier-checker
  "A `:carto/tier` checker over `port-fn`, (fn [] -> carto-tier-port | nil).
   The arg is a file extension (\"rs\"). Answers nil when the port is absent
   or the tier cannot index (nothing to probe). The install named is the
   extension's own (`tier-install`)."
  [port-fn]
  (fn [ext _opts]
    (when-let [{:keys [tier-for probe]} (port-fn)]
      (let [tier (tier-for (str "readiness-probe." ext))]
        (if (nil? tier)
          {:ready?  false
           :install (tier-install ext :unclaimed)}
          (let [available (probe tier)]
            (when (some? available)
              {:ready?  available
               :install (tier-install ext :toolchain)})))))))

(m/=> make-carto-tier-checker [:=> [:cat [:fn ifn?]] [:fn ifn?]])

(def carto-tier-checker
  "`:carto/tier` over the soft-resolved hive-carto port."
  (make-carto-tier-checker carto-tier-port))

(def default-checkers
  "The checkers registered at load."
  {:bin        bin-checker
   :carto/tier carto-tier-checker})
