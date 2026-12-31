(ns hive-knowledge.agent.reconstruction-contract-test
  "Facets for `agent.reconstruction`'s pure stratum: the compact edge list
   and the bounded markdown render. `fetch-ref-data` / `gather-kg-context`
   reach the host's context store and KG through concrete namespaces
   (host.swarm, host.kg) with no injectable port, so they are covered only
   by their contracts and the empty-input golden below."
  (:require [clojure.string :as str]
            [hive-knowledge.agent.reconstruction :as rc]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private KgIn
  [:maybe
   [:map
    [:nodes [:set {:gen/max 4} [:enum "20260207023915-34ca6b05" "n2" "n3"]]]
    [:edges [:vector {:gen/max 3}
             [:map [:from [:enum "20260207023915-34ca6b05" "n2"]]
              [:to [:enum "n3" "n2"]]
              [:relation [:enum :implements :refines :custom-rel]]
              [:confidence {:optional true} [:maybe [:enum 0.5 1.0]]]]]]]])

(hst/deftrifecta-from-schema compress-kg-subgraph-law
  hive-knowledge.agent.reconstruction/compress-kg-subgraph
  {:in          KgIn
   :out         [:maybe :string]
   ;; nil without edges; otherwise a header plus one line per edge
   :rel         (fn [kg out]
                  (if (seq (:edges kg))
                    (and (str/starts-with? out (str "KG Subgraph (" (count (:nodes kg)) " nodes, "
                                                    (count (:edges kg)) " edges):"))
                         (= (inc (count (:edges kg))) (count (str/split-lines out))))
                    (nil? out)))
   :golden-path "test/golden/agent/reconstruction-compress.edn"
   :num-tests   200})

(def ^:private RefDataIn
  [:maybe
   [:map
    [:axioms {:optional true} [:vector {:gen/max 3} [:or [:string {:gen/max 200}] [:map [:content :string]]]]]
    [:decisions {:optional true} [:vector {:gen/max 3} :string]]
    [:priority-conventions {:optional true} [:vector {:gen/max 2} :string]]
    [:other {:optional true} [:or [:map-of [:enum :x :y] :int] :int]]]])

(hst/deftrifecta-from-schema render-compressed-context-law
  hive-knowledge.agent.reconstruction/render-compressed-context
  {:in          [:cat RefDataIn KgIn]
   :out         :string
   ;; bounded, headed, footed with the category count
   :rel         (fn [[refs _kg] out]
                  (and (str/starts-with? out "## Reconstructed Context (Compressed)")
                       (<= (count out) (+ rc/max-output-chars 20))
                       (str/includes? out (str "*Context: " (count refs) " ref categories"))))
   :golden-path "test/golden/agent/reconstruction-render.edn"
   :num-tests   200})

(deftest-golden reconstruction-empty-inputs-golden
  "test/golden/agent/reconstruction-empty.edn"
  {:fetch-none    (rc/fetch-ref-data {})
   :gather-none   (rc/gather-kg-context [] nil)
   :opts          (dissoc (rc/catchup-refs->ref-context-opts {:context-refs {}} "s") :reconstruct-fn)
   :opts-fn?      (fn? (:reconstruct-fn (rc/catchup-refs->ref-context-opts nil nil)))
   :reconstructed (rc/reconstruct-context {} [] nil)})
