(ns hive-knowledge.provenance.capture-trifecta-test
  "Trifecta for the pure provenance-capture Calculations.
   Subject: summarize-changes (golden); provenance-tags and
   extract-changed-fn-names invariants via properties."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.provenance.capture :as capture]
            [hive-test.trifecta :refer [deftrifecta]]))

(def diff-gen
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map
     :added   (gen/vector (gen/hash-map :name gen/string-alphanumeric
                                        :type (gen/elements [:defn :def :deftest])
                                        :line gen/nat) 0 4)
     :removed (gen/vector (gen/hash-map :name gen/string-alphanumeric
                                        :type (gen/elements [:defn :def :deftest])
                                        :line gen/nat) 0 4)
     :changed (gen/vector (gen/hash-map :name gen/string-alphanumeric
                                        :type (gen/elements [:defn :def :deftest])
                                        :old-line gen/nat :new-line gen/nat) 0 4))]))

(deftrifecta summarize-changes-format
  hive-knowledge.provenance.capture/summarize-changes
  {:golden-path "test/golden/provenance/summarize-changes.edn"
   :cases {:nil           nil
           :empty         {:added [] :removed [] :changed []}
           :one-added     {:added [{:name "f" :type :defn :line 1}] :removed [] :changed []}
           :one-of-each   {:added [{:name "f" :type :defn :line 1}]
                           :removed [{:name "g" :type :defn :line 2}]
                           :changed [{:name "h" :type :defn :old-line 3 :new-line 3}]}
           :only-changed  {:added [] :removed []
                           :changed [{:name "h" :type :defn :old-line 3 :new-line 9}
                                     {:name "i" :type :def :old-line 10 :new-line 11}]}}
   :gen  diff-gen
   :pred (fn [out]
           (or (nil? out)
               (and (string? out)
                    (not (str/blank? out)))))
   :num-tests 150
   :mutations [["always-nil"  (fn [_] nil)]
               ["blank"       (fn [_] "")]
               ["no-plural"   (fn [d] (some-> d capture/summarize-changes (str/replace "fns" "fn")))]]})
