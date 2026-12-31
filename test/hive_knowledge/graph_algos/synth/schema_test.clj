(ns hive-knowledge.graph-algos.synth.schema-test
  "The synth value objects generate, and ok-of builds a Result schema that
   accepts exactly {:ok <valid>} and an err."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-knowledge.graph-algos.synth.schema :as s]
            [hive-schemas.test :as hst]))

(hst/deftrifecta-from-schema ok-of-law
  hive-knowledge.graph-algos.synth.schema/ok-of
  {:in        [:cat [:enum :int :string :keyword]]
   :out       [:tuple [:= :or] vector? vector?]
   ;; the built schema admits an ok of its type and any err, nothing else
   :rel       (fn [[t] out]
                (and (m/validate out {:ok (mg/generate t {:seed 1})})
                     (m/validate out {:error :boom})
                     (not (m/validate out {:ok [:not-a-scalar]}))))
   :num-tests 30})

(deftest every-schema-generates-what-it-validates
  (doseq [[nm sch] {'NodeId s/NodeId 'Err s/Err 'Ranked s/Ranked 'Scheduler s/Scheduler}]
    (is (every? #(m/validate sch %) (mg/sample sch {:size 10})) (str nm))))
