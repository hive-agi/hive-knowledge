(ns hive-knowledge.graph-algos.synth.test-support
  "Shared stubs for the synth loop facets: an IKgReader over a fixed edge
   list, uniform weights, a recording IKgWriter, and a fixture that restores
   every loop's global store after the test."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.loop-betweenness :as bc]
            [hive-knowledge.graph-algos.synth.loop-communities :as comm]
            [hive-knowledge.graph-algos.synth.loop-hits :as hits]
            [hive-knowledge.graph-algos.synth.loop-kcore :as kcore]
            [hive-knowledge.graph-algos.synth.loop-triangle :as tri]))

(defrecord StubReader [edges nodes-by-tag]
  p/IKgReader
  (-nodes [_ _] (vec (distinct (mapcat (juxt :from :to) edges))))
  (-edges [_ _] edges)
  (-node-ids-by-tag [_ _ tag] (get nodes-by-tag tag []))
  (-neighbors [_ _ _ _] []))

(defrecord UniformWeights []
  p/IEdgeWeights
  (-weight [_ _] 1.0)
  (-cut? [_ _] false))

(defrecord RecordingWriter [writes]
  p/IKgWriter
  (-write-attr [_ id attr value] (swap! writes conj {:id id :attr attr :value value}) true)
  (-batch-write [_ ops] (swap! writes into ops) (count ops))
  (-delete-attr [_ _ _] true))

(def kite
  "A 5-node graph: a triangle a-b-c, a tail c-d-e. Every score differs by node."
  [{:from "a" :to "b" :relation :relates :confidence 1.0}
   {:from "b" :to "c" :relation :relates :confidence 1.0}
   {:from "a" :to "c" :relation :relates :confidence 1.0}
   {:from "c" :to "d" :relation :relates :confidence 1.0}
   {:from "d" :to "e" :relation :relates :confidence 1.0}])

(defn reader
  ([] (reader kite {}))
  ([edges tags] (->StubReader edges tags)))

(def ^:private stores
  [bc/betweenness-store comm/community-store hits/hits-store kcore/kcore-store tri/triangle-store])

(defn restore-stores
  "Fixture: snapshot every loop store, run the test, put the snapshot back."
  [t]
  (let [saved (mapv deref stores)]
    (try (t) (finally (doseq [[a v] (map vector stores saved)] (reset! a v))))))
