(ns hive-knowledge.dsl-response-compact.contracts-test
  "Trifectas for the pure calculations of `hive-knowledge.dsl-response-compact`:
   caller detection, compress-mode resolution and the compact batch envelope.

   The extension delegates (omit-defaults, compress, ...) return whatever the
   registered extension returns and are exempted from contracts; with no
   extension registered they pass their input through, checked below."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-knowledge.dsl-response-compact :as drc]
            [hive-schemas.test :as hst]))

(def ^:private CallerId
  [:or :nil :int
   [:string {:gen/fmap (fn [[p s]] (str p s))
             :gen/schema [:tuple [:enum "swarm-" "ling-" "coordinator" "" "lingo"] :string]}]])

(hst/deftrifecta-from-schema ling-caller-law
  hive-knowledge.dsl-response-compact/ling-caller?
  {:in          CallerId
   :out         [:maybe :boolean]
   :rel         (fn [id out]
                  (= (boolean out)
                     (boolean (and (string? id)
                                   (or (str/starts-with? id "swarm-")
                                       (str/starts-with? id "ling-"))))))
   :golden-path "test/golden/dsl_response_compact/ling-caller.edn"
   :num-tests   150})

(def ^:private CompressArgs
  [:map
   [:compact {:optional true}
    [:or :boolean :nil :int
     [:enum "compact" "minimal" "full" "bogus" :compact :minimal :full :bogus]]]
   [:_caller_id {:optional true} CallerId]])

(defn- expected-mode [{:keys [compact _caller_id]}]
  (cond
    (false? compact)   nil
    (true? compact)    :compact
    (or (string? compact) (keyword? compact))
    (#{:compact :minimal :full} (keyword compact))
    (nil? compact)     (when (drc/ling-caller? _caller_id) :compact)
    :else              nil))

(hst/deftrifecta-from-schema resolve-compress-mode-law
  hive-knowledge.dsl-response-compact/resolve-compress-mode
  {:in          CompressArgs
   :out         drc/CompressMode
   :rel         (fn [args out] (= out (expected-mode args)))
   :golden-path "test/golden/dsl_response_compact/resolve-compress-mode.edn"
   :num-tests   200})

(def ^:private Envelope
  [:map
   [:success :boolean]
   [:summary [:map [:total :int] [:success :int] [:failed :int] [:waves :int]]]
   [:waves [:map-of {:gen/max 3}
            [:enum "wave_1" "wave_2" "wave_10"]
            [:vector {:gen/max 3}
             [:map [:id :string] [:success :boolean]
              [:result {:optional true} :int] [:error {:optional true} :string]]]]]
   [:dry_run {:optional true} :boolean]
   [:plan {:optional true} [:map-of {:gen/max 2} :keyword :int]]
   [:errors {:optional true} [:vector {:gen/max 2} :string]]])

(defn- wave-n [k] (parse-long (re-find #"\d+" k)))

(hst/deftrifecta-from-schema format-results-compact-law
  hive-knowledge.dsl-response-compact/format-results-compact
  {:in          Envelope
   :out         drc/CompactEnvelope
   :rel         (fn [{:keys [success summary waves dry_run plan errors]} out]
                  (let [ordered (mapcat val (sort-by (comp wave-n key) waves))]
                    (and (= success (:ok out))
                         (= {:t (:total summary) :ok (:success summary)
                             :f (:failed summary) :w (:waves summary)} (:s out))
                         (if dry_run
                           (not (contains? out :r))
                           (= (map :id ordered) (map :id (:r out))))
                         (= (boolean (and dry_run plan)) (contains? out :p))
                         (= errors (:E out)))))
   :golden-path "test/golden/dsl_response_compact/format-results-compact.edn"
   :num-tests   150})

(deftest delegates-pass-input-through-without-extension
  (let [m {:id "x" :content "y" :tags []}]
    (is (= m (drc/omit-defaults m) (drc/strip-verbose m) (drc/abbreviate-keys m)
           (drc/minimal-entry m) (drc/compact-response m) (drc/minimal-response m)
           (drc/compress m :compact) (drc/compress-batch-op m) (drc/compress-batch-envelope m)))
    (is (= [m] (drc/compress-content [m] :minimal)))
    (is (= m (drc/compress-mcp-text m :compact)))))
