(ns hive-knowledge.cbc.certificates
  "The certificate gate of the card-claim and card-triple machines.

   Each machine has a committed hive-domain certificate (reachable set,
   parents, goal ranks and a verdict per guard mutant). The gate checks it
   with hive-domain.certificate/check!, which requires mutant evidence, and
   pins the mutant counts with :expect: a surviving mutant is attested, not
   re-derived, so the counts are what stops a killed mutant from being
   relabelled as a survivor.

     clojure -M:test -m hive-knowledge.cbc.certificates            check every gate
     clojure -M:test -m hive-knowledge.cbc.certificates regenerate rewrite every certificate

   A certificate is bound to the machine's content hash and to the
   hive-domain version, so a change of either answers :stale with the
   command that regenerates it."
  (:require [hive-domain.certificate :as cert]))

(def ^:private dir "test/hive_knowledge/cbc/certificates/")

(def gates
  "Gate id -> the check! options of one machine. :expect is the mutant count
   the committed certificate carries; never add :require-mutants?."
  {:claim {:spec 'hive-knowledge.kanban.claim-model/spec
           :machine :claim/card
           :file (str dir "claim-card.cert.edn")
           :expect {:killed 47 :survived 9}}
   :triple {:spec 'hive-knowledge.cbc.card-triple/spec
            :machine :triple/card
            :file (str dir "triple-card.cert.edn")
            :expect {:killed 52 :survived 16}}})

(defn check!
  "check! every gate (or the ids in `:only`). Throws on the first that fails."
  [{:keys [only]}]
  (into (sorted-map)
        (for [[id options] (sort-by key gates)
              :when (or (nil? only) (contains? (set only) id))]
          [id (cert/check! (select-keys options [:spec :machine :file :expect]))])))

(defn regenerate!
  "Regenerate every certificate (or the ids in `:only`) and print the mutant
   counts to pin in `gates`."
  [{:keys [only]}]
  (into (sorted-map)
        (for [[id {:keys [spec machine file]}] (sort-by key gates)
              :when (or (nil? only) (contains? (set only) id))
              :let [c (cert/regenerate! {:spec spec :machine machine :out file :alias :test})
                    counts (frequencies (map :verdict (:mutants c)))
                    expect {:killed (get counts :killed 0) :survived (get counts :survived 0)}]]
          (do (println id "states" (count (:states c)) "expect" (pr-str expect))
              [id expect]))))

(defn compare!
  "Regenerate every committed certificate (or the ids in `:only`) and fail on
   any difference. This is the nightly derivation of attested survivors; the
   ordinary gate only checks their hashes and pinned counts."
  [{:keys [only]}]
  (into (sorted-map)
        (for [[id options] (sort-by key gates)
              :when (or (nil? only) (contains? (set only) id))]
          [id (cert/compare! (select-keys options [:spec :machine :file]))])))

(defn -main [& args]
  (case (first args)
    "regenerate" (regenerate! {})
    "compare" (compare! {})
    (check! {}))
  (shutdown-agents))
