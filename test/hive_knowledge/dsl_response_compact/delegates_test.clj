(ns hive-knowledge.dsl-response-compact.delegates-test
  "The :dr/* extension delegates under their contracts, both ways a host runs
   them: with no extension (pass-through) and with the hive-knowledge.dsl.response
   impl registered under its key, as a host that mounts it does.

   Registration goes through the host registry (test-scope dependency); each
   key is deregistered after, so no other test sees an extension.
   minimal-entry's trifecta checks the real impl: ids kept, preview <= 80 chars."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-knowledge.dsl-response-compact :as drc]
            [hive-knowledge.dsl.response :as impl]
            [hive-mcp.extensions.registry :as registry]
            [hive-schemas.test :as hst]
            [malli.core :as m]
            [malli.generator :as mg]))

(def ^:private impls
  {:dr/omit      impl/omit-defaults
   :dr/strip     impl/strip-verbose
   :dr/abbrev    impl/abbreviate-keys
   :dr/entry     impl/minimal-entry
   :dr/text      impl/compress-mcp-text
   :dr/content   impl/compress-content
   :dr/batch-op  impl/compress-batch-op
   :dr/batch-env impl/compress-batch-envelope})

(defn- with-impls [t]
  (try
    (doseq [[k f] impls] (registry/register! k f))
    (t)
    (finally
      (doseq [k (keys impls)] (registry/deregister! k)))))

(use-fixtures :each with-impls)

(def ^:private Entry
  [:map [:id :string] [:type {:optional true} [:enum "note" "decision"]]
   [:content {:optional true} [:or :string [:map [:title :string]]]]
   [:tags {:optional true} [:vector {:gen/max 3} :string]]])

(hst/deftrifecta-from-schema minimal-entry-law
  hive-knowledge.dsl-response-compact/minimal-entry
  {:in          Entry
   :out         [:map [:id :string] [:T {:optional true} :string]
                 [:pv {:optional true} [:string {:max 80}]]
                 [:t {:optional true} [:vector :string]]]
   :rel         (fn [in out]
                  (and (= (:id in) (:id out))
                       (= (:type in) (:T out))
                       (= (seq (:tags in)) (seq (:t out)))))
   :golden-path "test/golden/dsl_response_compact/minimal-entry.edn"
   :num-tests   150})

(def ^:private checked
  '[omit-defaults strip-verbose abbreviate-keys minimal-entry
    compress-mcp-text compress-content compress-batch-op compress-batch-envelope])

(defn- violations
  "Each checked delegate on 60 sampled argument lists; [sym args out] for every
   output its contract's range rejects."
  [seed]
  (let [schemas (get (m/function-schemas) 'hive-knowledge.dsl-response-compact)]
    (for [s checked
          :let [[_ in out] (m/form (:schema (get schemas s)))
                f @(ns-resolve 'hive-knowledge.dsl-response-compact s)]
          args (mg/sample in {:size 20 :seed seed})
          :let [o (apply f args)]
          :when (not (m/validate out o))]
      [s args o])))

(defn- fresh-seed
  "A new sampling seed per run, so every run explores fresh argument lists;
   it is printed in the failure message so a red run replays exactly."
  []
  (.nextLong (java.util.Random.)))

(deftest delegates-honour-contracts-with-the-impl
  (let [seed (fresh-seed)]
    (is (empty? (take 3 (violations seed))) (str "seed " seed))))

(deftest delegates-honour-contracts-without-an-extension
  (doseq [k (keys impls)] (registry/deregister! k))
  (let [seed (fresh-seed)]
    (is (empty? (take 3 (violations seed))) (str "seed " seed))))

(deftest registered-impl-is-the-one-answering
  (is (= {:id "a"} (drc/omit-defaults {:id "a" :n 0 :tags []})))
  (is (= {:type "text" :text "{\"id\":\"a\",\"pv\":\"x\"}"}
         (drc/compress-mcp-text {:type "text" :text "{\"id\":\"a\",\"content\":\"x\"}"} :minimal)))
  (is (= {:id "op" :r 1} (drc/compress-batch-envelope
                          {:success true :waves {"wave_1" [{:id "op" :success true :result 1}]}}))))
