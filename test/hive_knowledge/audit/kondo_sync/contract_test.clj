(ns hive-knowledge.audit.kondo-sync.contract-test
  "Facets for kondo-sync: the pure `sync-decision` law, `event->project`, and
   a golden over `sync!` with every effect injected through its effects map."
  (:require [hive-knowledge.audit.kondo-sync :as ks]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema sync-decision-law
  hive-knowledge.audit.kondo-sync/sync-decision
  {:in          [:map [:project-id [:enum "p" "" "q"]]
                 [:root [:maybe [:enum "/r" ""]]]
                 [:now-ms [:int {:min 0 :max 2000}]]
                 [:last-sync-ms [:maybe [:int {:min 0 :max 2000}]]]
                 [:min-interval-ms [:int {:min 1 :max 1000}]]
                 [:enabled? :boolean]]
   :out         [:map [:sync? :boolean] [:reason :keyword]]
   :rel         (fn [{:keys [project-id root now-ms last-sync-ms min-interval-ms enabled?]} out]
                  (let [expect (cond (not enabled?) :disabled
                                     (= "" project-id) :no-project
                                     (contains? #{nil ""} root) :no-root
                                     (and last-sync-ms (< (- now-ms last-sync-ms) min-interval-ms)) :debounced
                                     :else :ready)]
                    (and (= expect (:reason out)) (= (= :ready expect) (:sync? out)))))
   :golden-path "test/golden/audit/kondo_sync/sync-decision.edn"})

(hst/deftrifecta-from-schema event->project-law
  hive-knowledge.audit.kondo-sync/event->project
  {:in          [:map [:coeffects [:map [:event [:tuple [:= :carto/scan-finished]
                                                 [:map [:project-id [:enum "p" ""]]
                                                  [:root {:optional true} [:enum "/r" ""]]
                                                  [:scope {:optional true} [:enum "/s"]]]]]]]]
   :out         [:map [:project-id [:maybe :string]] [:root [:maybe :string]]]
   :rel         (fn [ctx out]
                  (let [p (second (get-in ctx [:coeffects :event]))]
                    (and (= (not-empty (:project-id p)) (:project-id out))
                         (= (not-empty (str (or (:root p) (:scope p)))) (:root out)))))
   :golden-path "test/golden/audit/kondo_sync/event-project.edn"})

(defn- effects
  "Effects map whose preview answers successive error counts from `counts`."
  [counts]
  (let [q (atom counts)]
    {:preview       (fn [_] (let [n (first @q)] (swap! q #(or (next %) %)) {:errors n}))
     :copy-configs! (constantly true)
     :heal!         (fn [root] {:status :applied :root root})}))

(deftest-golden sync-over-injected-effects
  "test/golden/audit/kondo_sync/sync.edn"
  {:clean  (ks/sync! "/r" (effects [0]))
   :synced (ks/sync! "/r" (effects [3 0]))
   :healed (ks/sync! "/r" (effects [3 2 1]))})
