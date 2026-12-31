(ns hive-knowledge.memory.usage-rerank-test
  "Tests for the opt-in usage / recency / usefulness rerank factor.

   Facets (card 20261216190325-37d2bb8b, review round 2):
   - trifecta over `usage-rerank/usage-factor`: golden cases, property
     totality/bounds over a GENERATED config, mutations (each must die).
   - property: monotone in helpful count (strict under the default weights).
   - property: axioms and conventions are unaffected by recency, under BOTH
     the string and the keyword spelling of the config.
   - property: flag OFF is the identity — the same vector, same objects,
     same order (no results change when off) — and rerank-opts reads no
     config and no clock when off.
   - golden: one fixed query set, flag off vs flag on at a fixed clock, with
     the store's real ZonedDateTime `:created` shape.
   - timestamps: epoch-ms parses the store's `...[Zone/Id]` string plus the
     java.time objects and java.util.Date.
   - defensive counts: a string or junk count never throws.
   - config: keyword spelling normalises; a config that would produce NaN is
     rejected at load; a non-finite factor answers 1.0.
   - the real flag seam: resolved default false, HIVE_RERANK_USAGE=true on,
     one pass through rerank-opts, and a mutant that flips the default fails.
   - wiring: smart-search's private `apply-usage-rerank` returns the merged
     list unchanged with the flag off, reads no attributes, and never throws."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-knowledge.memory.config :as memcfg]
            [hive-knowledge.memory.usage-rerank :as ur]
            [hive-knowledge.memory.smart-search]))

;; =============================================================================
;; Fixed clock + generators
;; =============================================================================

(def ^:private now-ms 1797459600000)   ;; 2026-12-16T15:40:00Z
(def ^:private cfg ur/default-config)

(def ^:private zone-created
  "The store's real :created shape: a ZonedDateTime printed with its zone id."
  "2026-01-14T16:04:46.801358924-03:00[America/Sao_Paulo]")

(def ^:private gen-attrs
  (gen/let [h       (gen/choose 0 50)
            u       (gen/choose 0 20)
            a       (gen/choose 0 500)
            t       (gen/elements ["axiom" "convention" "note" "decision" "principle"
                                   "knowledge" "unknown-type"])
            created (gen/elements [nil "2026-12-01T00:00:00Z" "2026-06-01T00:00:00Z"
                                   "2020-01-01T00:00:00Z" "not-a-date" zone-created])
            present (gen/vector (gen/elements
                                 [:helpful-count :unhelpful-count :access-count
                                  :type :created])
                                0 5)]
    (select-keys {:helpful-count h :unhelpful-count u :access-count a
                  :type t :created created}
                 present)))

(def ^:private gen-now
  (gen/elements [nil now-ms 0 (- now-ms (* 400 86400000))]))

(def ^:private gen-config
  "A VALID resolved config with the weights and the spelling varied: the
   properties hold over the config space an operator can actually write, not
   only the defaults. resolve-config normalises and validates, so whatever
   the generator writes it lands as a schema-valid config (or the default)."
  (gen/let [wu      (gen/elements [0.0 0.5 1.0 2.0])
            wa      (gen/elements [0.0 0.1 0.5 1.0])
            wr      (gen/elements [0.0 0.25 0.5 1.0])
            alpha   (gen/elements [0.5 1.0 2.0])
            beta    (gen/elements [0.5 1.0 2.0])
            lo      (gen/elements [0.25 0.5 1.0])
            hi      (gen/elements [1.0 1.5 2.0])
            scale   (gen/elements [0.0 0.05 0.1 0.25])
            cap     (gen/elements [1.0 1.5 2.0])
            hl      (gen/elements [30.0 180.0 365.0])
            spelling (gen/elements [:string :keyword])]
    (ur/resolve-config
     {:weights (cond-> {:usefulness wu :access wa :recency wr})
      :usefulness-prior {:alpha alpha :beta beta}
      :usefulness-range [lo hi]
      :access-scale scale
      :access-cap cap
      :default-half-life hl
      :half-lives (if (= spelling :keyword)
                    {:note hl :decision hl :principle hl :knowledge hl}
                    {"note" hl "decision" hl "principle" hl "knowledge" hl})
      :no-decay-types (if (= spelling :keyword)
                        #{:axiom :convention}
                        #{"axiom" "convention"})})))

(def ^:private gen-arg-vector
  (gen/let [attrs gen-attrs
            c     gen-config
            n     gen-now]
    [attrs c n]))

;; =============================================================================
;; Trifecta over the usage factor
;; =============================================================================

(deftrifecta usage-factor-contract
  hive-knowledge.memory.usage-rerank/usage-factor
  {:apply? true
   :cases {:fresh-note      [{:type "note" :created "2026-12-16T15:40:00Z"} cfg now-ms]
           :axiom-old       [{:type "axiom" :created "2019-01-01T00:00:00Z"
                              :helpful-count 5 :access-count 20} cfg now-ms]
           :convention-old  [{:type "convention" :created "2019-01-01T00:00:00Z"} cfg now-ms]
           :note-90d        [{:type "note" :created "2026-09-17T00:00:00Z"
                              :helpful-count 3 :access-count 4} cfg now-ms]
           :no-evidence     [{} cfg now-ms]
           :unhelpful-heavy [{:type "decision" :unhelpful-count 9 :helpful-count 1} cfg now-ms]
           :no-clock        [{:type "note" :created "2026-09-17T00:00:00Z"} cfg nil]
           :store-created   [{:type "note" :created zone-created
                              :helpful-count 3 :access-count 4} cfg now-ms]}
   :gen   gen-arg-vector
   :pred  (fn [f] (and (number? f) (not (Double/isNaN (double f)))
                       (not (Double/isInfinite (double f))) (>= (double f) 0.0)))
   :num-tests 100
   :mutations [[":always-1"      (fn [_ _ _] 1.0)]
               [":zero"          (fn [_ _ _] 0.0)]
               [":constant-half" (fn [_ _ _] 0.5)]
               [":negative"      (fn [_ _ _] -1.0)]
               [":nan"           (fn [_ _ _] Double/NaN)]]
   :assert (fn []
             (let [same-aged  (ur/usage-factor {:type "note" :created "2026-09-17T00:00:00Z"
                                                 :helpful-count 3 :access-count 4} cfg now-ms)
                   same-fresh (ur/usage-factor {:type "note" :created "2026-12-16T15:40:00Z"
                                                 :helpful-count 3 :access-count 4} cfg now-ms)
                   axiom-old  (ur/usage-factor {:type "axiom" :created "2015-01-01T00:00:00Z"
                                                 :helpful-count 3 :access-count 4} cfg now-ms)
                   axiom-new  (ur/usage-factor {:type "axiom" :created "2026-12-16T15:40:00Z"
                                                 :helpful-count 3 :access-count 4} cfg now-ms)
                   stored     (ur/usage-factor {:type "note" :created zone-created
                                                :helpful-count 3 :access-count 4} cfg now-ms)
                   iso        (ur/usage-factor {:type "note"
                                                :created "2026-01-14T19:04:46.801358924Z"
                                                :helpful-count 3 :access-count 4} cfg now-ms)]
               (is (= 1.0 (ur/usage-factor {} cfg now-ms))
                   "no evidence at all is exactly neutral")
               (is (> same-fresh same-aged)
                   "same feedback, same use: the fresh note beats the 90-day-old note")
               (is (== axiom-old axiom-new)
                   "an axiom's age never enters the factor")
               (is (== stored iso)
                   "the store's [Zone/Id] string and the same instant in UTC agree")
               (is (< stored same-fresh)
                   "the store's real :created shape actually decays (recency is live)")
               (is (< (ur/usage-factor {:type "note" :unhelpful-count 9 :helpful-count 1
                                        :created "2020-01-01T00:00:00Z"} cfg now-ms)
                      1.0)
                   "a long-unhelpful, ancient note is demoted below neutral")))}) 

;; =============================================================================
;; Property — monotone in helpful count (over generated configs too)
;; =============================================================================

(defspec usage-factor-monotone-in-helpful 200
  (prop/for-all [u       (gen/choose 0 20)
                 a       (gen/choose 0 200)
                 h1      (gen/choose 0 40)
                 h2      (gen/choose 1 50)
                 t       (gen/elements ["axiom" "convention" "note" "decision"])
                 created (gen/elements [nil "2026-12-01T00:00:00Z" "2020-01-01T00:00:00Z"
                                        zone-created])
                 c       gen-config]
    (let [lo (min h1 h2)
          hi (max h1 h2)
          f  (fn [h] (ur/usage-factor {:helpful-count h :unhelpful-count u
                                       :access-count a :type t :created created}
                                      c now-ms))]
      (<= (f lo) (f hi)))))

(defspec usage-factor-monotone-strict-on-defaults 200
  (prop/for-all [u       (gen/choose 0 20)
                 a       (gen/choose 0 200)
                 h1      (gen/choose 0 40)
                 h2      (gen/choose 1 50)
                 t       (gen/elements ["axiom" "convention" "note" "decision"])
                 created (gen/elements [nil "2026-12-01T00:00:00Z" "2020-01-01T00:00:00Z"
                                        zone-created])]
    (let [lo (min h1 h2)
          hi (max h1 h2)
          f  (fn [h] (ur/usage-factor {:helpful-count h :unhelpful-count u
                                       :access-count a :type t :created created}
                                      cfg now-ms))]
      (or (= lo hi) (< (f lo) (f hi))))))

(defspec usefulness-factor-monotone-and-bounded 200
  (prop/for-all [h1 (gen/choose 0 30)
                 h2 (gen/choose 0 30)
                 u  (gen/choose 0 30)
                 c  gen-config]
    (let [fa (ur/usefulness-factor {:helpful-count h1 :unhelpful-count u} c)
          fb (ur/usefulness-factor {:helpful-count h2 :unhelpful-count u} c)
          [lo hi] (:usefulness-range c)]
      (and (<= lo fa hi)
           (if (<= h1 h2) (<= fa fb) (>= fa fb))))))

;; =============================================================================
;; Property — axioms and conventions never decay, BOTH spellings
;; =============================================================================

(defspec no-decay-types-ignore-recency 200
  (prop/for-all [t       (gen/elements ["axiom" "convention"])
                 created (gen/elements ["2015-01-01T00:00:00Z" "2020-06-01T00:00:00Z"
                                        "2026-01-01T00:00:00Z" "2026-12-16T00:00:00Z"
                                        zone-created])
                 h       (gen/choose 0 20)
                 a       (gen/choose 0 200)
                 now     gen-now]
    (let [old   (ur/usage-factor {:type t :created "1999-01-01T00:00:00Z"
                                  :helpful-count h :access-count a} cfg now)
          brand (ur/usage-factor {:type t :created "2026-12-16T00:00:00Z"
                                  :helpful-count h :access-count a} cfg now)]
      (and (= 1.0 (ur/recency-factor {:type t :created created} cfg now))
           (== old brand)))))

(deftest axiom-never-decays-under-either-spelling
  (testing "string spelling (the default) and keyword spelling (what an operator writes)"
    (doseq [[label c] [[:default cfg]
                       [:keyword (ur/resolve-config
                                  {:half-lives {:axiom 1.0 :convention 1.0 :note 180.0}
                                   :no-decay-types #{:axiom :convention}})]
                       [:string (ur/resolve-config
                                 {:half-lives {"axiom" 1.0 "convention" 1.0 "note" 180.0}
                                  :no-decay-types #{"axiom" "convention"}})]
                       [:keyword-set-only (ur/resolve-config
                                           {:no-decay-types #{:axiom :convention}})]
                       [:string-set-only (ur/resolve-config
                                          {:no-decay-types #{"axiom" "convention"}})]]]
      (testing (str label)
        (is (nil? (ur/half-life-for "axiom" c)) "an axiom has no half-life")
        (is (nil? (ur/half-life-for :axiom c)) "keyword type input too")
        (is (nil? (ur/half-life-for "convention" c)))
        (is (= 1.0 (ur/recency-factor {:type "axiom"
                                       :created "2015-01-01T00:00:00Z"} c now-ms))
            "an ancient axiom does not decay")
        (is (= 1.0 (ur/recency-factor {:type :axiom
                                       :created zone-created} c now-ms))
            "whatever the store's timestamp shape")
        (is (some? (ur/half-life-for "note" c))
            "a note still has its half-life under the same config")))))

(deftest keyword-spelled-config-normalises-to-string
  (let [c (ur/resolve-config {:half-lives {:note 30.0} :no-decay-types #{:axiom :convention}})]
    (is (contains? (:half-lives c) "note") "keyword half-life keys become strings")
    (is (= #{"axiom" "convention"} (:no-decay-types c))
        "keyword no-decay members become strings")
    (is (= 30.0 (ur/half-life-for "note" c))
        "so a keyword half-life override is honoured, not silently ignored")
    (is (ur/valid-config? c) "and the normalised config is schema-valid")))

(defspec decaying-types-decay 100
  (prop/for-all [t (gen/elements ["note" "decision" "principle" "knowledge"])]
    (let [r (ur/recency-factor {:type t :created "2026-01-01T00:00:00Z"} cfg now-ms)]
      (and (< 0.0 r) (< r 1.0)))))

(defspec recency-never-above-one 100
  (prop/for-all [attrs gen-attrs
                 c     gen-config
                 n     gen-now]
    (let [r (ur/recency-factor attrs c n)]
      (and (<= 0.0 r) (<= r 1.0000000001)))))

;; =============================================================================
;; Property — flag OFF is the identity (no change to results when off)
;; =============================================================================

(def ^:private gen-result-list
  (gen/let [n   (gen/choose 1 8)
            ids (gen/vector-distinct (gen/fmap str gen/uuid) n)]
    (mapv (fn [id] {:id id :type "note" :distance (rand)}) ids)))

(def ^:private gen-attrs-map
  (gen/let [ids (gen/vector (gen/fmap str gen/uuid) 0 5)]
    (into {} (map (fn [id] [id {:helpful-count (rand-int 40) :access-count (rand-int 200)}])
                  ids))))

(defspec flag-off-returns-the-same-vector-identical-objects 200
  (prop/for-all [results gen-result-list
                 attrs   gen-attrs-map
                 c       (gen/elements [nil cfg])
                 now     gen-now]
    (let [out (ur/rerank-if-enabled results attrs
                                    {:enabled? false :config c :now-ms now})]
      (and (identical? results out)
           (= (mapv :id results) (mapv :id out))
           (every? true? (map identical? results out))))))

(defspec flag-off-never-reorders-even-with-extreme-usage 200
  (prop/for-all [results gen-result-list]
    (let [attrs (into {} (map (fn [r] [(:id r) {:helpful-count 999 :unhelpful-count 0
                                                :access-count 9999}])
                              results))
          out   (ur/rerank-if-enabled results attrs {:enabled? false})]
      (= (mapv :id results) (mapv :id out)))))

(defspec flag-on-is-a-permutation-of-the-same-objects 200
  (prop/for-all [results gen-result-list
                 attrs   gen-attrs-map
                 c       gen-config
                 now     gen-now]
    (let [out (ur/rerank-if-enabled results attrs
                                    {:enabled? true :config c :now-ms now})]
      (and (= (count results) (count out))
           (= (frequencies (map :id results)) (frequencies (map :id out)))
           (every? (fn [o] (some #(identical? % o) results)) out)))))

;; =============================================================================
;; Golden — one fixed query set, flag off vs flag on at a fixed clock
;; =============================================================================

(def ^:private fixed-queries
  "The fixed query set: each query's relevance-ordered candidate list (the
   order the relevance-only merge produces) plus the store attributes, with
   the store's REAL :created shape (ZonedDateTime with [Zone/Id])."
  [{:query   "memory rerank usage usefulness"
    :results [{:id "m-rerank" :title "Memory rerank"}
              {:id "m-decay"  :title "Decay scheduler"}
              {:id "m-axiom"  :title "Axiom: query before asking"}
              {:id "m-kanban" :title "Kanban claims"}]
    :attrs   {"m-rerank" {:helpful-count 12 :unhelpful-count 1 :access-count 40
                          :type "convention"
                          :created "2024-01-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "m-decay"  {:helpful-count 0 :unhelpful-count 0 :access-count 2
                          :type "note"
                          :created "2026-12-10T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "m-axiom"  {:helpful-count 8 :unhelpful-count 0 :access-count 300
                          :type "axiom"
                          :created "2019-05-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "m-kanban" {:helpful-count 0 :unhelpful-count 3 :access-count 1
                          :type "note"
                          :created "2025-01-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}}}
   {:query   "workspace claims settle card"
    :results [{:id "w-claim"  :title "Workspace claim"}
              {:id "w-settle" :title "Settle"}
              {:id "w-stale"  :title "Stale card claim"}]
    :attrs   {"w-claim"  {:helpful-count 4 :unhelpful-count 0 :access-count 25
                          :type "convention"
                          :created "2026-11-20T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "w-settle" {:helpful-count 1 :unhelpful-count 0 :access-count 3
                          :type "note"
                          :created "2026-12-15T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "w-stale"  {:helpful-count 0 :unhelpful-count 5 :access-count 0
                          :type "note"
                          :created "2024-03-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}}}
   {:query   "nrepl port 7910 guard worktree"
    :results [{:id "p-guard" :title "Port 7910 guard"}
              {:id "p-nrepl" :title "Own nREPL on a free port"}
              {:id "p-old"   :title "Old nREPL note"}]
    :attrs   {"p-guard" {:helpful-count 20 :unhelpful-count 0 :access-count 120
                         :type "axiom"
                         :created "2026-01-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "p-nrepl" {:helpful-count 0 :unhelpful-count 0 :access-count 0
                         :type "note"
                         :created "2026-12-16T00:00:00.000000000-03:00[America/Sao_Paulo]"}
              "p-old"   {:helpful-count 0 :unhelpful-count 0 :access-count 9
                         :type "note"
                         :created "2025-06-01T00:00:00.000000000-03:00[America/Sao_Paulo]"}}}])

(defn- usage-rounded [attrs id]
  (-> (ur/usage-factor (get attrs id) cfg now-ms)
      (* 1e6) Math/round (/ 1e6)))

(defn- query-set-contract
  "The snapshot: for each query, the ids with the flag off and on, plus the
   per-candidate usage factor rounded to 6 places."
  []
  (into (sorted-map)
        (map (fn [{:keys [query results attrs]}]
               [query
                {:off   (mapv :id (ur/rerank-if-enabled results attrs {:enabled? false}))
                 :on    (mapv :id (ur/rerank-if-enabled results attrs
                                                        {:enabled? true :config cfg
                                                         :now-ms now-ms}))
                 :usage (into (sorted-map)
                              (map (fn [r] [(:id r) (usage-rounded attrs (:id r))])
                                   results))}]))
        fixed-queries))

(defn- query-set-assertions []
  (let [snapshot (query-set-contract)]
    (is (= (count fixed-queries) (count snapshot)))
    (doseq [{:keys [query results]} fixed-queries]
      (let [off (get-in snapshot [query :off])
            on  (get-in snapshot [query :on])
            usg (get-in snapshot [query :usage])]
        (is (= (mapv :id results) off)
            "flag off keeps the input (relevance) order")
        (is (= (set (mapv :id results)) (set on))
            "flag on is a permutation of the same candidates")
        (is (every? #(pos? (double %)) (vals usg))
            "every candidate carries a positive usage factor")
        (is (every? #(<= 0.0 (double %) 1.84) (vals usg))
            "the factor stays inside its designed band (0, 1.837]"))))
  (is (some (fn [{:keys [query]}]
              (not= (get-in (query-set-contract) [query :off])
                    (get-in (query-set-contract) [query :on])))
            fixed-queries)
      "the factor is load-bearing: at least one query reorders when on"))

(defn- empty-snapshot-mutant [] (sorted-map))

(defn- off-equals-on-mutant []
  (into (sorted-map)
        (map (fn [q] [(:query q)
                      {:off   (mapv :id (:results q))
                       :on    (mapv :id (:results q))
                       :usage {}}])
             fixed-queries)))

(deftrifecta fixed-query-set
  hive-knowledge.memory.usage-rerank-test/query-set-contract
  {:golden-path "test/golden/memory/usage-rerank-query-set.edn"
   :golden-expr (query-set-contract)
   :mutations   [[":empty-snapshot" empty-snapshot-mutant]
                 [":off-equals-on" off-equals-on-mutant]
                 [":dropped-candidates" (fn []
                                          (into (sorted-map)
                                                (map (fn [q] [(:query q)
                                                              {:off (mapv :id (:results q))
                                                               :on  [(:id (first (:results q)))]
                                                               :usage {}}])
                                                     fixed-queries)))]]
   :assert query-set-assertions})

;; =============================================================================
;; Timestamps — the store's real :created shape
;; =============================================================================

(deftest epoch-ms-parses-every-shape-the-store-and-a-caller-can-hand
  (testing "the hive store's ZonedDateTime string, with its zone id in brackets"
    (is (= 1768417486801 (ur/epoch-ms "2026-01-14T16:04:46.801358924-03:00[America/Sao_Paulo]")))
    (is (= 1768417486801 (ur/epoch-ms "2026-01-14T19:04:46.801358924Z"))
        "the same instant written in UTC"))
  (testing "java.time objects"
    (let [zdt (java.time.ZonedDateTime/of 2026 1 14 16 4 46 801358924
                                          (java.time.ZoneId/of "America/Sao_Paulo"))
          odt (.toOffsetDateTime zdt)
          inst (.toInstant zdt)]
      (is (= 1768417486801 (ur/epoch-ms zdt)))
      (is (= 1768417486801 (ur/epoch-ms odt)))
      (is (= 1768417486801 (ur/epoch-ms inst))))
    (is (= 1767225600000 (ur/epoch-ms (java.time.LocalDate/of 2026 1 1))))
    (is (some? (ur/epoch-ms (java.time.LocalDateTime/of 2026 1 1 0 0)))))
  (testing "java.util.Date and inst?"
    (is (= 0 (ur/epoch-ms (java.util.Date. 0))))
    (is (= 1767225600000 (ur/epoch-ms (java.util.Date. 1767225600000)))))
  (testing "a number is already epoch ms"
    (is (= 42 (ur/epoch-ms 42))))
  (testing "unreadable answers nil, never throws"
    (is (nil? (ur/epoch-ms nil)))
    (is (nil? (ur/epoch-ms "not-a-date")))
    (is (nil? (ur/epoch-ms "")))
    (is (nil? (ur/epoch-ms {:a 1})))))

(deftest recency-is-live-on-the-store-timestamp-shape
  (let [stored {:type "note" :created zone-created :helpful-count 0 :access-count 0}
        fresh  {:type "note"
                :created "2026-12-16T15:40:00.000000000-03:00[America/Sao_Paulo]"}]
    (is (< (ur/recency-factor stored cfg now-ms) 1.0)
        "a 2026-01-14 note in the store's own shape decays — recency is NOT inert")
    (is (== (ur/recency-factor stored cfg now-ms)
            (ur/recency-factor (assoc stored :created (java.time.ZonedDateTime/parse zone-created))
                               cfg now-ms))
        "string and object shapes agree")
    (is (> (ur/recency-factor fresh cfg now-ms)
           (ur/recency-factor stored cfg now-ms)))))

;; =============================================================================
;; Defensive counts — a bad count must never throw out of the rerank
;; =============================================================================

(deftest count-coercion-is-total
  (is (= 12 (ur/count->long "12")) "a numeric string count is parsed")
  (is (= 0 (ur/count->long "junk")) "a non-numeric string is 0, not a throw")
  (is (= 0 (ur/count->long nil)))
  (is (= 0 (ur/count->long :nope)))
  (is (= 0 (ur/count->long {})))
  (is (= 0 (ur/count->long Double/NaN)))
  (is (= 0 (ur/count->long Double/POSITIVE_INFINITY)))
  (is (= 0 (ur/count->long -5)) "negative clamps to 0")
  (is (= 7 (ur/count->long 7.0)) "a float count works")
  (is (= 3 (ur/count->long 3))))

(deftest string-counts-never-throw-and-keep-the-rerank-live
  (let [attrs {"a" {:helpful-count "12" :unhelpful-count "0" :access-count "40"
                    :type "note" :created zone-created}
               "b" {:helpful-count "junk" :unhelpful-count :nope :access-count {}
                    :type "note" :created "2026-12-16T15:40:00Z"}}
        out   (ur/rerank-if-enabled [{:id "a"} {:id "b"}] attrs
                                     {:enabled? true :config cfg :now-ms now-ms})
        scored (ur/rerank-if-enabled [{:id "a"}] attrs
                                       {:enabled? true :config cfg :now-ms now-ms})]
    (is (= #{"a" "b"} (set (mapv :id out)))
        "a string/junk count is coerced, not thrown")
    (is (= "a" (:id (first out)))
        "the string counts are honoured: a's helpful/access beat b's fresh note")
    (is (= "a" (:id (first scored)))
        "and a string-counted entry scores at all — the call did not abort")))

;; =============================================================================
;; Config — validation at load, non-finite never reaches a score
;; =============================================================================

(deftest default-config-is-valid
  (is (ur/valid-config? ur/default-config))
  (is (= ur/default-config (ur/normalize-config ur/default-config))
      "normalisation is idempotent"))

(deftest nan-producing-configs-are-rejected-at-load
  (testing "alpha = beta = 0 (Beta(0,0) is 0/0 with no feedback)"
    (is (= ur/default-config (ur/resolve-config {:usefulness-prior {:alpha 0 :beta 0}})))
    (is (not (ur/valid-config? (assoc ur/default-config
                                      :usefulness-prior {:alpha 0 :beta 0})))))
  (testing "a negative access-scale or access-cap"
    (is (= ur/default-config (ur/resolve-config {:access-scale -1})))
    (is (= ur/default-config (ur/resolve-config {:access-cap -1})))
    (is (not (ur/valid-config? (assoc ur/default-config :access-scale -1))))
    (is (not (ur/valid-config? (assoc ur/default-config :access-cap -1)))))
  (testing "non-finite numbers"
    (is (= ur/default-config (ur/resolve-config {:access-scale Double/NaN})))
    (is (= ur/default-config (ur/resolve-config {:weights {:access Double/POSITIVE_INFINITY}})))
    (is (not (ur/valid-config? (assoc ur/default-config :default-half-life Double/NaN))))
    (is (not (ur/valid-config? (assoc ur/default-config :access-cap Double/POSITIVE_INFINITY)))))
  (testing "an inverted usefulness range"
    (is (= ur/default-config (ur/resolve-config {:usefulness-range [1.5 0.5]}))))
  (testing "a zero half-life is not a half-life"
    (is (= ur/default-config (ur/resolve-config {:default-half-life 0})))))

(deftest a-non-finite-factor-answers-neutral-not-nan
  (let [bad-cfg (assoc ur/default-config :usefulness-prior {:alpha 0.0 :beta 0.0})]
    (doseq [f [(ur/usefulness-factor {} bad-cfg)
               (ur/usage-factor {} bad-cfg now-ms)
               (ur/usage-factor {:type "note" :created zone-created
                                 :helpful-count 5 :access-count 5} bad-cfg now-ms)
               (ur/usage-factor {} (assoc ur/default-config :access-scale 1e308) now-ms)]]
      (is (not (Double/isNaN (double f))) "never NaN")
      (is (not (Double/isInfinite (double f))) "never Infinity")
      (is (>= (double f) 0.0) "still a non-negative score"))
    (is (== 1.0 (ur/usefulness-factor {} bad-cfg))
        "the broken factor itself is the neutral 1.0")
    (is (== 1.0 (ur/usage-factor {} bad-cfg now-ms))
        "so an entry with no other evidence scores exactly neutral")))

;; =============================================================================
;; The real flag seam
;; =============================================================================

(deftest flag-defaults-off-through-the-real-config
  (testing "the resolved flag is false with the shipped default"
    (let [res (memcfg/resolve-memory-config
               {:overrides-fn (constantly {})
                :env-fn       (constantly nil)})]
      (is (hive-dsl.result/ok? res))
      (is (false? (-> res :ok :rerank-usage-enabled?))
          ":rerank-usage-enabled? default must be false")))
  (testing "rerank-usage-enabled? answers false, and rerank-opts is OFF"
    (with-redefs [memcfg/rerank-usage-enabled? (constantly false)]
      (is (false? (ur/flag-enabled?)))
      (is (= {:enabled? false} (ur/rerank-opts))
          "the OFF policy carries the flag and nothing else — no config, no clock"))))

(deftest flag-turns-on-with-HIVE_RERANK_USAGE
  (testing "HIVE_RERANK_USAGE=true flips the resolved default on"
    (let [res (memcfg/resolve-memory-config
               {:overrides-fn (constantly {})
                :env-fn       #(get {"HIVE_RERANK_USAGE" "true"} %)})]
      (is (hive-dsl.result/ok? res))
      (is (true? (-> res :ok :rerank-usage-enabled?))
          "env=true must override the :default false")))
  (testing "the config-file override beats the env (same priority as logic-search)"
    (let [res (memcfg/resolve-memory-config
               {:overrides-fn (constantly {:rerank-usage-enabled? false})
                :env-fn       #(get {"HIVE_RERANK_USAGE" "true"} %)})]
      (is (hive-dsl.result/ok? res))
      (is (false? (-> res :ok :rerank-usage-enabled?)))))
  (testing "an unresolvable config resolves OFF, not ON"
    (with-redefs [memcfg/resolve-memory-config
                  (constantly (hive-dsl.result/err :config/boom {:tag :test}))]
      (is (false? (memcfg/rerank-usage-enabled? nil))
          "a factor nobody measured must not reorder because the host was absent"))))

(deftest end-to-end-through-rerank-opts
  (testing "flag ON: rerank-opts builds the whole policy and the rerank reorders"
    (let [opts (ur/rerank-opts {:flag-fn   (constantly true)
                                :config-fn (constantly cfg)
                                :now-fn    (constantly now-ms)})
          attrs {"a" {:helpful-count 0 :unhelpful-count 6 :access-count 0
                      :type "note" :created "2024-01-01T00:00:00Z"}
                 "b" {:helpful-count 30 :unhelpful-count 0 :access-count 50
                      :type "note" :created "2026-12-16T15:40:00Z"}}
          out (ur/rerank-if-enabled [{:id "a"} {:id "b"}] attrs opts)]
      (is (true? (:enabled? opts)))
      (is (= ["b" "a"] (mapv :id out)))))
  (testing "flag OFF: rerank-opts builds the OFF policy and the rerank is the identity"
    (let [opts (ur/rerank-opts {:flag-fn   (constantly false)
                                :config-fn (constantly cfg)
                                :now-fn    (constantly now-ms)})
          in   [{:id "a"} {:id "b"}]
          out  (ur/rerank-if-enabled in
                                     {"b" {:helpful-count 30 :access-count 50}}
                                     opts)]
      (is (= {:enabled? false} opts))
      (is (identical? in out)))))

(deftest rerank-opts-reads-no-config-and-no-clock-when-off
  (let [reads (atom [])
        opts  (ur/rerank-opts {:flag-fn   (constantly false)
                               :config-fn (fn [] (swap! reads conj :config) cfg)
                               :now-fn    (fn [] (swap! reads conj :clock) now-ms)})]
    (is (= {:enabled? false} opts))
    (is (empty? @reads) "the OFF path resolves the flag and nothing else")
    (reset! reads [])
    (let [on (ur/rerank-opts {:flag-fn   (constantly true)
                              :config-fn (fn [] (swap! reads conj :config) cfg)
                              :now-fn    (fn [] (swap! reads conj :clock) now-ms)})]
      (is (true? (:enabled? on)))
      (is (= [:config :clock] @reads)
          "the ON path resolves the config and the clock once"))))

;; A mutation that flips the default must fail a test. The subject is the
;; helper that answers the flag: flipping it to true must break the assertion
;; that the shipped default is OFF. (A mutant that always says false is
;; indistinguishable from the default here, which is exactly the point the
;; NO-SHIP finding makes about defaults; the flag-ON direction is covered by
;; flag-turns-on-with-HIVE_RERANK_USAGE above, through the real resolver.)
(deftest-mutations flag-default-mutation-is-caught
  hive-knowledge.memory.config/rerank-usage-enabled?
  [["default-flipped-to-true" (constantly true)]
   ["not-a-boolean-true" (constantly 1)]]
  (fn []
    (let [res (memcfg/resolve-memory-config
               {:overrides-fn (constantly {})
                :env-fn       (constantly nil)})]
      (is (false? (-> res :ok :rerank-usage-enabled?))
          "the shipped default is false")
      (is (false? (hive-knowledge.memory.config/rerank-usage-enabled?))
          "the helper answers false with no override"))))

;; =============================================================================
;; Wiring — the merge ignores a disabled policy and reads no attributes
;; =============================================================================

(defn- private-fn [sym]
  (deref (ns-resolve 'hive-knowledge.memory.smart-search sym)))

(deftest apply-usage-rerank-off-is-a-pass-through
  (let [apply-it (private-fn 'apply-usage-rerank)
        merged   [{:id "a"} {:id "b"} {:id "c"}]
        reads    (atom 0)
        out      (apply-it merged {:enabled? false
                                   :fetch-fn (fn [_] (swap! reads inc) [])})]
    (is (identical? merged out) "flag off returns the SAME vector")
    (is (zero? @reads) "flag off reads no attributes from the store")
    (is (identical? merged (apply-it merged nil))
        "a missing policy map is off")))

(deftest apply-usage-rerank-on-uses-injected-attrs
  (let [apply-it (private-fn 'apply-usage-rerank)
        merged   [{:id "bad"} {:id "good"}]
        attrs    {"bad"  {:helpful-count 0 :unhelpful-count 6 :access-count 0
                         :type "note" :created "2024-01-01T00:00:00Z"}
                  "good" {:helpful-count 30 :unhelpful-count 0 :access-count 50
                          :type "note" :created "2026-12-16T00:00:00Z"}}
        out      (apply-it merged {:enabled? true :config cfg :now-ms now-ms
                                   :attrs-by-id attrs})]
    (is (= ["good" "bad"] (mapv :id out))
        "an old, unhelpful rank 0 yields to a fresh, heavily-helpful rank 1")))

(deftest apply-usage-rerank-on-with-no-evidence-is-a-no-op
  (let [apply-it (private-fn 'apply-usage-rerank)
        merged   [{:id "a"} {:id "b"} {:id "c"}]
        out      (apply-it merged {:enabled? true :config cfg :now-ms now-ms
                                   :attrs-by-id {}})]
    (is (= (mapv :id merged) (mapv :id out))
        "no usage evidence at all leaves the relevance order untouched")))

(deftest apply-usage-rerank-is-total
  (let [apply-it (private-fn 'apply-usage-rerank)
        merged   [{:id "a"} {:id "b"}]
        boom     (fn [_] (throw (IllegalStateException. "store down")))
        out      (apply-it merged {:enabled? true :config cfg :now-ms now-ms
                                   :fetch-fn boom})]
    (is (= ["a" "b"] (mapv :id out))
        "a failing attribute fetch keeps the merged order; it never escapes")))

(deftest smart-search-merge-results-stays-unchanged-when-off
  (let [merge-results (private-fn 'merge-results)
        fetch-var (ns-resolve 'hive-knowledge.memory.smart-search
                              'fetch-entry-preview)
        exact {:id "exact" :type "convention" :project-id "hive"
               :preview "Stratified Design"}
        without-policy (with-redefs-fn
                         {fetch-var (constantly exact)}
                         #(merge-results [{:id "vanilla" :type "convention" :distance 0.4}]
                                         {"exact" #{"stratified-design"}}
                                         #{}
                                         10
                                         {:type "convention" :project-ids #{"hive"}}))
        with-off-policy (with-redefs-fn
                          {fetch-var (constantly exact)}
                          #(merge-results [{:id "vanilla" :type "convention" :distance 0.4}]
                                          {"exact" #{"stratified-design"}}
                                          #{}
                                          10
                                          {:type "convention" :project-ids #{"hive"}}
                                          {:enabled? false}))]
    (is (= (mapv :id without-policy) (mapv :id with-off-policy))
        "passing a disabled policy changes no id and no order")))