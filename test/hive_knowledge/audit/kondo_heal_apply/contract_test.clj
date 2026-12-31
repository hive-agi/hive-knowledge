(ns hive-knowledge.audit.kondo-heal-apply.contract-test
  "Facets for the pure verdict half of kondo-heal-apply: `verify-apply` and the
   coeffect decision `heal-check`."
  (:require [hive-knowledge.audit.kondo-heal-apply :as a]
            [hive-schemas.test :as hst]))

(def ^:private Finding
  [:map [:filename [:enum "a.clj" "b.clj"]] [:row [:int {:min 1 :max 4}]]
   [:type [:enum :syntax :unresolved-symbol "conflicting-fn-arity" :invalid-arity]]])

(hst/deftrifecta-from-schema verify-apply-law
  hive-knowledge.audit.kondo-heal-apply/verify-apply
  {:in          [:cat [:vector Finding] [:vector Finding]]
   :out         [:map [:regressions [:sequential :map]]
                 [:introduced-types [:set :any]] [:regressed? :boolean]]
   :rel         (fn [[before after] out]
                  (let [seen (set (map (juxt :filename :row :type) before))
                        regs (remove #(seen ((juxt :filename :row :type) %)) after)]
                    (and (= (vec regs) (:regressions out))
                         (= (set (map :type regs)) (:introduced-types out))
                         (= (boolean (some a/dangerous-types (map :type regs)))
                            (:regressed? out)))))
   :golden-path "test/golden/audit/kondo_heal_apply/verify-apply.edn"})

(hst/deftrifecta-from-schema heal-check-law
  hive-knowledge.audit.kondo-heal-apply/heal-check
  ;; Correlated generator: 2 of 3 inputs are the warranted shape, so the
  ;; heal-emitting branch is reached, not just the {} default.
  {:in          [:map {:gen/fmap (fn [[m k]] (if (pos? k) (assoc m :root "/p" :dirty? true :healing? false
                                                                 :paths (if (seq (:paths m)) (:paths m) ["src"]))
                                                     m))
                       :gen/schema [:tuple [:map [:root [:maybe [:enum "/p" "/q"]]]
                                            [:paths [:vector {:max 2} [:enum "src" "test"]]]
                                            [:dirty? :boolean] [:healing? :boolean]]
                                    [:int {:min 0 :max 2}]]}
                 [:root [:maybe [:enum "/p" "/q"]]]
                 [:paths [:vector {:max 2} [:enum "src" "test"]]]
                 [:dirty? :boolean] [:healing? :boolean]]
   :out         :map
   :rel         (fn [{:keys [root paths dirty? healing?]} out]
                  (if (and root (seq paths) dirty? (not healing?))
                    (= out {:kondo/heal {:root root :paths paths :dry-run? true}})
                    (= out {})))
   :golden-path "test/golden/audit/kondo_heal_apply/heal-check.edn"})
