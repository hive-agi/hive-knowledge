;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.detectors
  "Pure detector functions for codebase health auditing.

   Each detector: collected-data -> [Finding]
   All functions are pure — no IO, no requiring-resolve.

   Finding ADT:
   {:category   :complexity|:coupling|:dead-code|:smell|:lint|:cycle|:layering|:impurity|:god-ns
    :severity   :error|:warning|:info
    :location   {:file str :line int :fn str :ns str}
    :message    str
    :metric     {:name str :value num :threshold num}  ;; optional
    :related-kg [{:id str :type kw :preview str}]}     ;; added by pipeline"
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Finding Constructor
;; =============================================================================

(defn make-finding
  "Construct a Finding. Required: category, severity, location, message."
  [{:keys [category severity location message metric]}]
  (cond-> {:category category
           :severity severity
           :location location
           :message  message}
    metric (assoc :metric metric)))

;; =============================================================================
;; Detector 1: Complexity (structural/parse form-complexity)
;; =============================================================================

(defn detect-complexity
  "Detect functions with excessive nesting, let-bindings, or cond-branches.

   Input:  [{:name str :ns str :file str :line int
             :nesting-depth int :let-bindings int :cond-branches int}]
   Output: [Finding]"
  [form-entries & [{:keys [max-nesting max-let-bindings max-cond-branches]
                    :or {max-nesting 5 max-let-bindings 10 max-cond-branches 8}}]]
  (let [_thresholds {:nesting-depth  max-nesting
                    :let-bindings   max-let-bindings
                    :cond-branches  max-cond-branches}]
    (->> form-entries
         (mapcat
          (fn [{:keys [name ns file line nesting-depth let-bindings cond-branches]}]
            (let [loc {:file file :line line :fn name :ns ns}]
              (cond-> []
                (and nesting-depth (> nesting-depth max-nesting))
                (conj (make-finding
                       {:category :complexity
                        :severity (if (> nesting-depth (* max-nesting 2)) :error :warning)
                        :location loc
                        :message  (str ns "/" name ": nesting depth " nesting-depth
                                       " (max: " max-nesting ")")
                        :metric   {:name "nesting-depth"
                                   :value nesting-depth
                                   :threshold max-nesting}}))

                (and let-bindings (> let-bindings max-let-bindings))
                (conj (make-finding
                       {:category :complexity
                        :severity :warning
                        :location loc
                        :message  (str ns "/" name ": " let-bindings " let-bindings"
                                       " (max: " max-let-bindings ")")
                        :metric   {:name "let-bindings"
                                   :value let-bindings
                                   :threshold max-let-bindings}}))

                (and cond-branches (> cond-branches max-cond-branches))
                (conj (make-finding
                       {:category :complexity
                        :severity :warning
                        :location loc
                        :message  (str ns "/" name ": " cond-branches " cond-branches"
                                       " (max: " max-cond-branches ")")
                        :metric   {:name "cond-branches"
                                   :value cond-branches
                                   :threshold max-cond-branches}}))))))
         vec)))

;; =============================================================================
;; Detector 2: Big Files (graph/codebase-map file stats)
;; =============================================================================

(defn detect-big-files
  "Detect files exceeding LOC or top-level form count thresholds.

   Input:  {file-path {:fns int :max-row int :ns sym :public int ...}}
   Output: [Finding]"
  [file-stats & [{:keys [max-loc max-forms]
                  :or {max-loc 300 max-forms 20}}]]
  (->> file-stats
       (mapcat
        (fn [[path {:keys [fns max-row ns]}]]
          (let [loc {:file (str path) :ns (str ns) :fn nil :line 1}]
            (cond-> []
              (and max-row (> max-row max-loc))
              (conj (make-finding
                     {:category :smell
                      :severity :warning
                      :location loc
                      :message  (str (last (str/split (str path) #"/"))
                                     ": ~" max-row " LOC (max: " max-loc ")")
                      :metric   {:name "loc" :value max-row :threshold max-loc}}))

              (and fns (> fns max-forms))
              (conj (make-finding
                     {:category :smell
                      :severity :warning
                      :location loc
                      :message  (str (last (str/split (str path) #"/"))
                                     ": " fns " top-level forms (max: " max-forms ")")
                      :metric   {:name "form-count" :value fns :threshold max-forms}}))))))
       vec))

;; =============================================================================
;; Detector 3: Fan-in/Fan-out Anomalies (graph/classify-fan-metrics)
;; =============================================================================

(defn- fan-key->parts
  "Parse 'ns:my.ns/fn-name' into {:ns str :fn str}."
  [k]
  (let [stripped (if (str/starts-with? k "ns:") (subs k 3) k)
        [ns-part fn-part] (str/split stripped #"/" 2)]
    {:ns ns-part :fn (or fn-part stripped)}))

(defn detect-fan-anomalies
  "Detect hub, complex, and hotspot functions from fan classification.

   Input:  {:hotspots [{:key str :fan-in int :fan-out int}]
            :hubs     [{:key str :fan-in int :fan-out int}]
            :complex  [{:key str :fan-in int :fan-out int}]}
   Output: [Finding]"
  [classified]
  (let [hotspots (mapv (fn [{:keys [key fan-in fan-out]}]
                         (let [{:keys [ns fn]} (fan-key->parts key)]
                           (make-finding
                            {:category :coupling
                             :severity :error
                             :location {:file nil :line nil :fn fn :ns ns}
                             :message  (str ns "/" fn ": hotspot"
                                            " (fan-in=" fan-in ", fan-out=" fan-out ")")
                             :metric   {:name "fan-in+fan-out"
                                        :value (+ fan-in fan-out)
                                        :threshold 13}})))
                       (:hotspots classified))
        hubs     (mapv (fn [{:keys [key fan-in]}]
                         (let [{:keys [ns fn]} (fan-key->parts key)]
                           (make-finding
                            {:category :coupling
                             :severity :warning
                             :location {:file nil :line nil :fn fn :ns ns}
                             :message  (str ns "/" fn ": hub (fan-in=" fan-in ")")
                             :metric   {:name "fan-in"
                                        :value fan-in
                                        :threshold 5}})))
                       (:hubs classified))
        complex  (mapv (fn [{:keys [key fan-out]}]
                         (let [{:keys [ns fn]} (fan-key->parts key)]
                           (make-finding
                            {:category :coupling
                             :severity :warning
                             :location {:file nil :line nil :fn fn :ns ns}
                             :message  (str ns "/" fn ": complex (fan-out=" fan-out ")")
                             :metric   {:name "fan-out"
                                        :value fan-out
                                        :threshold 8}})))
                       (:complex classified))]
    (into hotspots (into hubs complex))))

;; =============================================================================
;; Detector 4: Dead Code (graph/detect-dead-code)
;; =============================================================================

(defn detect-dead-code
  "Convert dead code detection results to Findings.

   Input:  {:dead-vars [{:ns sym :name sym :file str :row int}]
            :dead-count int}
   Output: [Finding]"
  [{:keys [dead-vars]}]
  (mapv (fn [{:keys [ns name file row]}]
          (make-finding
           {:category :dead-code
            :severity :info
            :location {:file (str file) :line row
                       :fn (str name) :ns (str ns)}
            :message  (str ns "/" name ": unused public var (0 callers)")}))
        dead-vars))

;; =============================================================================
;; Detector 5: Lint Issues (kondo findings)
;; =============================================================================

(defn detect-lint-issues
  "Convert kondo lint findings to audit Findings.

   Input:  [{:type str :message str :filename str :row int :col int :level kw}]
   Output: [Finding]"
  [kondo-findings]
  (->> kondo-findings
       (filter #(#{:error :warning "error" "warning"} (:level %)))
       (mapv (fn [{:keys [message filename row level]}]
               (make-finding
                {:category :lint
                 :severity (if (#{:error "error"} level) :error :warning)
                 :location {:file (str filename) :line row :fn nil :ns nil}
                 :message  (str (last (str/split (str filename) #"/"))
                                ":" row " " message)})))))

;; =============================================================================
;; Detector 6: Namespace Cycles (graph/detect-namespace-cycles)
;; =============================================================================

(defn detect-cycles
  "Convert namespace cycle detection to Findings.

   Input:  {:cycles [#{ns-sym}] :cycle-edges [{:from ns :to ns}]}
   Output: [Finding]"
  [{:keys [cycles]}]
  (mapv (fn [cycle-set]
          (let [ns-names (sort (map str cycle-set))
                display  (str/join " <-> " (take 3 ns-names))
                display  (if (> (count ns-names) 3)
                           (str display " +(" (- (count ns-names) 3) " more)")
                           display)]
            (make-finding
             {:category :cycle
              :severity :error
              :location {:file nil :line nil :fn nil :ns (first ns-names)}
              :message  (str "circular dependency: " display)
              :metric   {:name "cycle-size"
                         :value (count cycle-set)
                         :threshold 1}})))
        cycles))

;; =============================================================================
;; Detector 7: Layering Violations (graph/validate-layering)
;; =============================================================================

(defn detect-layering-violations
  "Convert layering validation results to Findings.

   Input:  {:violations [{:rule str :from ns-sym :to ns-sym}]
            :conformant? bool}
   Output: [Finding]"
  [{:keys [violations]}]
  (mapv (fn [{:keys [rule from to]}]
          (make-finding
           {:category :layering
            :severity :error
            :location {:file nil :line nil :fn nil :ns (str from)}
            :message  (str "layering violation [" rule "]: "
                           (str from) " -> " (str to))}))
        violations))

;; =============================================================================
;; Detector 8: Unmarked Impurity (graph/classify-purity)
;; =============================================================================

(defn detect-unmarked-impurity
  "Detect public functions classified as impure but not suffixed with '!'.

   Input:  {fn-key {:purity :pure|:impure :reason str}}
   Output: [Finding]"
  [purity-map]
  (->> purity-map
       (filter (fn [[k {:keys [purity]}]]
                 (and (= purity :impure)
                      (not (str/ends-with? k "!")))))
       (mapv (fn [[k {:keys [reason]}]]
               (let [{:keys [ns fn]} (fan-key->parts k)]
                 (make-finding
                  {:category :impurity
                   :severity :info
                   :location {:file nil :line nil :fn fn :ns ns}
                   :message  (str ns "/" fn ": impure but no ! suffix"
                                  (when reason (str " (" reason ")")))}))))))

;; =============================================================================
;; Detector 9: God Namespaces
;; =============================================================================

(defn detect-god-namespaces
  "Detect namespaces with excessive public function count.

   Input:  [{:ns str :var-count int :fan-in int :fan-out int :purity-ratio float}]
   Output: [Finding]"
  [ns-stats & [{:keys [max-public-vars] :or {max-public-vars 30}}]]
  (->> ns-stats
       (filter #(> (:var-count %) max-public-vars))
       (mapv (fn [{:keys [ns var-count]}]
               (make-finding
                {:category :god-ns
                 :severity :warning
                 :location {:file nil :line nil :fn nil :ns (str ns)}
                 :message  (str ns ": " var-count " public vars (max: " max-public-vars ")")
                 :metric   {:name "public-vars"
                            :value var-count
                            :threshold max-public-vars}})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Location
  [:map [:file [:maybe :string]] [:line [:maybe :int]]
   [:fn [:maybe :string]] [:ns [:maybe :string]]])

(def ^:private Finding
  [:map
   [:category [:enum :complexity :coupling :dead-code :smell :lint :cycle
               :layering :impurity :god-ns]]
   [:severity [:enum :error :warning :info]]
   [:location Location]
   [:message :string]
   [:metric {:optional true}
    [:map [:name :string] [:value number?] [:threshold number?]]]])

(m/=> make-finding
      [:=> [:cat [:map [:category :keyword] [:severity :keyword] [:location :map]
                  [:message :string] [:metric {:optional true} [:maybe :map]]]]
       [:map [:category :keyword] [:severity :keyword] [:location :map]
        [:message :string] [:metric {:optional true} :map]]])

(m/=> detect-complexity
      [:=> [:cat [:sequential [:map [:name :string] [:ns :string] [:file :string]
                               [:line [:maybe :int]]
                               [:nesting-depth {:optional true} [:maybe :int]]
                               [:let-bindings {:optional true} [:maybe :int]]
                               [:cond-branches {:optional true} [:maybe :int]]]]
            [:? [:maybe [:map [:max-nesting {:optional true} :int]
                         [:max-let-bindings {:optional true} :int]
                         [:max-cond-branches {:optional true} :int]]]]]
       [:vector Finding]])

(m/=> detect-big-files
      [:=> [:cat [:map-of [:or :string :symbol] [:map [:fns {:optional true} [:maybe :int]]
                                   [:max-row {:optional true} [:maybe :int]]
                                   [:ns {:optional true} :any]]]
            [:? [:maybe [:map [:max-loc {:optional true} :int]
                         [:max-forms {:optional true} :int]]]]]
       [:vector Finding]])

(m/=> detect-fan-anomalies
      [:=> [:cat [:map
                  [:hotspots {:optional true} [:sequential [:map [:key :string] [:fan-in :int] [:fan-out :int]]]]
                  [:hubs {:optional true} [:sequential [:map [:key :string] [:fan-in :int]]]]
                  [:complex {:optional true} [:sequential [:map [:key :string] [:fan-out :int]]]]]]
       [:vector Finding]])

(m/=> detect-dead-code
      [:=> [:cat [:map [:dead-vars {:optional true}
                        [:maybe [:sequential [:map [:ns [:or :symbol :string]] [:name [:or :symbol :string]]
                                              [:file {:optional true} [:maybe :string]]
                                              [:row {:optional true} [:maybe :int]]]]]]]]
       [:vector Finding]])

(m/=> detect-lint-issues
      [:=> [:cat [:sequential [:map [:message {:optional true} [:maybe :string]]
                               [:filename {:optional true} [:maybe :string]]
                               [:row {:optional true} [:maybe :int]]
                               [:level {:optional true} [:maybe [:or :keyword :string]]]]]]
       [:vector Finding]])

(m/=> detect-cycles
      [:=> [:cat [:map [:cycles {:optional true} [:maybe [:sequential [:set [:or :symbol :string]]]]]]]
       [:vector Finding]])

(m/=> detect-layering-violations
      [:=> [:cat [:map [:violations {:optional true}
                        [:maybe [:sequential [:map [:rule [:or :string :keyword]] [:from [:or :symbol :string]] [:to [:or :symbol :string]]]]]]]]
       [:vector Finding]])

(m/=> detect-unmarked-impurity
      [:=> [:cat [:map-of :string [:map [:purity {:optional true} [:maybe :keyword]]
                                   [:reason {:optional true} [:maybe :string]]]]]
       [:vector Finding]])

(m/=> detect-god-namespaces
      [:=> [:cat [:sequential [:map [:ns :string] [:var-count :int]]]
            [:? [:maybe [:map [:max-public-vars {:optional true} :int]]]]]
       [:vector Finding]])
