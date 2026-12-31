(ns hive-knowledge.friction.block-cache-test
  "The :tool-friction catchup block opts into the host block cache with a
   policy whose drop-tags meet every tag friction writes carry, keyed by
   project only, and the opt-in is harmless on a host that ignores it."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.friction.addon :as fa]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.hypothesis :as hyp]
            [hive-spi.catchup.registry :as registry]
            [malli.core :as m]))

(def policy (:block/cache fa/block))

(deftest the-block-opts-in-with-a-project-keyed-policy
  (is (map? policy))
  (is (= [:project-id] (:key-by policy)))
  (is (pos? (:fresh-ms policy)))
  (is (< (:fresh-ms policy) (:max-age-ms policy))))

(def report
  {:tool "memory" :command "add" :kind :bug :cost :detour
   :observed "x" :origin :explicit :agent-id "ling-7"})

(deftest a-friction-report-write-drops-the-entry
  (is (seq (set/intersection (:drop-tags policy) (set (fc/report->tags report)))))
  (testing "a sighting (tags merged into an existing report) still carries the type tag"
    (is (seq (set/intersection (:drop-tags policy)
                               (set (fc/merge-sighting (fc/report->tags report) report)))))))

(def hypothesis
  "A valid friction.hypothesis/Hypothesis: the shape hypothesis->entry is
   contracted over, :experiment included (required since 377314c)."
  {:title "t" :hypothesis "h" :proposed-change "c"
   :variant-kind :code :surface {:tool "memory"}
   :falsify {:metric :pass :direction :increase
             :task-selector "memory add tasks"}
   :experiment {:kind :kpi :ref "memory add error-count"}
   :confidence :low :evidence-ids ["a"]})

(deftest a-hypothesis-write-drops-the-entry
  (is (m/validate hyp/Hypothesis hypothesis)
      "the fixture is a Hypothesis, so it follows the schema when the schema moves")
  (let [entry (hyp/hypothesis->entry hypothesis {:tool "memory" :key "k"})]
    (is (seq (set/intersection (:drop-tags policy) (set (:tags entry))))))
  (testing "a reviewed hypothesis keeps the family tag, so a verdict also drops it"
    (is (contains? (:drop-tags policy) hyp/family-tag))))

(deftest an-unrelated-write-does-not-drop-it
  (is (empty? (set/intersection (:drop-tags policy) #{"kanban" "decision" "agent:coordinator"}))))

(defn- host-key
  "The host's block-key rule (hive-mcp.tools.catchup.block-cache/block-key),
   restated: block id plus the ctx values the policy's :key-by names."
  [block ctx]
  (into [:block (:block/id block)] (map #(get ctx %))
        (or (:key-by (:block/cache block)) [:project-id :directory])))

(deftest every-caller-on-a-project-shares-one-entry
  (is (= (host-key fa/block {:project-id "hive" :directory "/a" :caller-id "ling-1"})
         (host-key fa/block {:project-id "hive" :directory "/b" :caller-id "coordinator:2"})))
  (is (not= (host-key fa/block {:project-id "hive"})
            (host-key fa/block {:project-id "other"}))))

(deftest a-registry-that-ignores-the-key-still-runs-the-block
  ;; hive-spi.catchup.registry's Block check is an open-map shape test, so the
  ;; :block/cache opt-in never fails registration.
  (let [stubbed (assoc fa/block :block/fn (fn [_] {:open []}))]
    (is (registry/block? stubbed) "an unknown key does not fail the shape check")
    (is (= {:open []} ((:block/fn stubbed) {:project-id "hive"})))))

(deftest install-registers-the-block-in-the-spi-registry
  ;; The host composes catchup from hive-spi.catchup.registry. A block parked
  ;; anywhere else (the retired hive-mcp.spi.catchup-registry) is never shown.
  ;; install-block! is the catchup half of install!, which also writes memory
  ;; types into the host config; this test touches the registry only.
  (let [id (:block/id fa/block)]
    (try
      (is (= id (fa/install-block!)))
      (is (registry/registered? id))
      (is (some #{fa/block} (registry/registered-blocks))
          "the registered block is the addon's own, cache policy included")
      (finally (registry/unregister-block! id)))))
