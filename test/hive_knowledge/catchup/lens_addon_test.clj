(ns hive-knowledge.catchup.lens-addon-test
  "Facets for the `:catchup/lens` provider glue, driven by the `m/=>`
   contracts in `hive-knowledge.catchup.lens-addon`. The pure re-rank and
   atlas injection get trifectas; the store-reading provider gets a golden
   with a port stub (lens-test's TagQueryStore) installed and then restored."
  (:require [hive-knowledge.catchup.lens :as lens]
            [hive-knowledge.catchup.lens-addon :as addon]
            [hive-knowledge.catchup.lens-test :as lt]
            [hive-schemas.test :as hst]
            [hive-spi.memory.registry :as mp]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private Entries [:sequential {:gen/max 5} addon/Entry])

(hst/deftrifecta-from-schema lens-rerank-law
  hive-knowledge.catchup.lens-addon/lens-rerank
  {:in          [:cat Entries addon/RelevanceCtx]
   :out         [:vector addon/Entry]
   ;; lossless: same multiset; every atlas-tagged entry precedes every other
   ;; (within the atlas block, vocabulary overlap may reorder)
   :rel         (fn [[axs _ctx] out]
                  (let [atlas? (fn [e] (some (lens/atlas-tags lens/identity-lens)
                                             (map str (:tags e))))]
                    (and (= (frequencies axs) (frequencies out))
                         (= (frequencies (filter atlas? axs))
                            (frequencies (take-while atlas? out))))))
   :golden-path "test/golden/catchup/lens-addon-rerank.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema inject-atlas-law
  hive-knowledge.catchup.lens-addon/inject-atlas
  {:in          [:cat Entries Entries]
   :out         [:vector addon/Entry]
   ;; superset of axioms, axioms kept in order at the tail, atlas pins first
   :rel         (fn [[axs pins] out]
                  (let [seen (set (map :id axs))
                        fresh (remove #(seen (:id %)) pins)]
                    (= (concat fresh axs) out)))
   :golden-path "test/golden/catchup/lens-addon-inject-atlas.edn"
   :num-tests   150})

(def ^:private rows
  [{:id "k1" :project-id "hive" :tags ["kanban" "doing" "activation"]}
   {:id "p1" :project-id "global" :tags ["topic-pointer"] :content "index"}
   {:id "p2" :project-id "sibling" :tags ["library-pointer"] :content "leak"}])

(defn- with-stub
  "Install the stub store for `thunk`, then put back what was there."
  [thunk]
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (try
      (mp/set-store! (lt/->TagQueryStore rows))
      (thunk)
      (finally (if prior (mp/set-store! prior) (mp/reset-registry!))))))

(deftest-golden lens-provider-golden
  "test/golden/catchup/lens-addon-provider.edn"
  (with-stub
    (fn []
      {:inprogress (addon/inprogress-tags "hive")
       :atlas      (mapv :id (addon/atlas-entries "hive" lens/identity-lens))
       :provider   (mapv :id (addon/lens-provider
                              [{:id "a" :tags ["misc"]} {:id "b" :tags ["activation"]}]
                              {:project-id "hive"}))})))
