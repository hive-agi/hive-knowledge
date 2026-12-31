(ns hive-knowledge.working-memory.consolidation-test
  "Settle-time consolidation is idempotent per [id revision], folds every
   terminal entry of a workspace into ONE memory, writes abandoned entries as
   one line, and mints the derived-from edge once. Stub memory store and edge
   sink; no host."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.working-memory.consolidation :as cons]
            [hive-spi.memory.ports :as mem]
            [hive-spi.working-memory.ports :as ports]
            [hive-spi.working-memory.reference-store :as ref]))

(def ws "20261206145338-62fa303d")

(use-fixtures :each (fn [t] (cons/reset-cache!) (t) (cons/reset-cache!)))

(defrecord StubMem [entries adds updates]
  mem/IMemoryStore
  (add-entry! [_ e]
    (let [id (format "20261206%06d-%08x" (inc (count @entries)) (count @entries))]
      (swap! entries assoc id (assoc e :id id :created (str "t" (count @entries))))
      (swap! adds conj e)
      id))
  (get-entry [_ id] (get @entries id))
  (update-entry! [_ id u]
    (when (contains? @entries id)
      (swap! updates conj [id u])
      (get (swap! entries update id merge u) id)))
  (query-entries [_ {:keys [type tags]}]
    (->> (vals @entries)
         (filter #(= (name type) (name (:type %))))
         (filter (fn [e] (every? (fn [t] (some #(str/includes? % t) (:tags e))) tags)))
         vec)))

(defn stub-mem [] (->StubMem (atom {}) (atom []) (atom [])))

(defn deps [m edges]
  {:memory-store (constantly m)
   :link! (fn [from to rel] (swap! edges conj [from to rel]) (str "edge-" (count @edges)))
   :resolve-workspace {ws {:title "The card" :tags ["kanban" "scope:project:hive"]}}
   :now-iso (constantly "2026-12-06T18:00:00Z")})

(defn terminal!
  "Put KEY then move it to STATUS in the reference store; the stored entry."
  [store k claim status]
  (let [r (ports/put-cas! store {:workspace-id ws :key k :claim claim
                                 :owner {:agent "ling-a"} :status :working} nil)]
    (:entry (ports/put-cas! store (assoc (:entry r) :status status) (get-in r [:entry :revision])))))

(deftest first-settle-adds-one-memory-with-tags-duration-and-edge
  (let [m (stub-mem) edges (atom []) c (cons/consolidator (deps m edges))
        s (terminal! (ref/make-store) "plan" "the plan is green" :settled)
        r (ports/consolidate! c s)
        e (mem/get-entry m (:long-term-id r))]
    (is (:ok? r))
    (is (= [{:relation :derived-from :to ws}] (:edges r)))
    (is (= "knowledge" (:type e)))
    (is (= "long" (:duration e)))
    (is (= #{(str "wm-workspace:" ws) "run-spine" "scope:project:hive"} (set (:tags e))))
    (is (= "hive" (:project-id e)))
    (is (some? (:expires e)))
    (is (str/includes? (:content e) (cons/marker s)))
    (is (str/includes? (:content e) "the plan is green"))
    (is (= [[(:long-term-id r) ws :derived-from]] @edges))))

(deftest same-id-and-revision-twice-is-one-memory
  (let [m (stub-mem) edges (atom []) c (cons/consolidator (deps m edges))
        s (terminal! (ref/make-store) "plan" "green" :settled)
        r1 (ports/consolidate! c s)
        r2 (ports/consolidate! c s)]
    (is (= (:long-term-id r1) (:long-term-id r2)))
    (is (= 1 (count @(:adds m))))
    (is (empty? @(:updates m)) "the repeat changes nothing")
    (is (= 1 (count @edges)) "the edge is minted once")
    (testing "after the cache is lost the marker still makes it a no-op"
      (cons/reset-cache!)
      (is (= (:long-term-id r1) (:long-term-id (ports/consolidate! c s))))
      (is (= 1 (count @(:adds m))))
      (is (empty? @(:updates m))))))

(deftest two-settles-fold-into-one-id
  (let [m (stub-mem) edges (atom []) c (cons/consolidator (deps m edges))
        store (ref/make-store)
        r1 (ports/consolidate! c (terminal! store "a" "first claim" :settled))
        r2 (ports/consolidate! c (terminal! store "b" "second claim" :settled))
        content (:content (mem/get-entry m (:long-term-id r1)))]
    (is (= (:long-term-id r1) (:long-term-id r2)))
    (is (= 1 (count @(:adds m))))
    (is (= 1 (count @(:updates m))) "folded in place with update-entry!")
    (is (str/includes? content "first claim"))
    (is (str/includes? content "second claim"))
    (is (= 1 (count @edges)) "the edge is minted once")
    (is (= [{:relation :derived-from :to ws}] (:edges r2)))))

(deftest abandon-adds-a-line-not-a-memory
  (let [m (stub-mem) edges (atom []) c (cons/consolidator (deps m edges))
        store (ref/make-store)
        r1 (ports/consolidate! c (terminal! store "a" "kept" :settled))
        ab (terminal! store "b" (str "dead end\nbecause " (apply str (repeat 500 "z"))) :abandoned)
        r2 (ports/consolidate! c ab)
        content (:content (mem/get-entry m (:long-term-id r1)))
        tail (subs content (str/index-of content cons/abandoned-heading))
        line (first (filter #(str/includes? % (cons/marker ab)) (str/split-lines tail)))]
    (is (= (:long-term-id r1) (:long-term-id r2)))
    (is (= 1 (count @(:adds m))))
    (is (some? line) "the abandoned entry sits under ## Abandoned")
    (is (str/includes? line "dead end because"))
    (is (< (count line) 400) "one clipped line")
    (testing "an abandoned entry FIRST also lands as one line in a fresh memory"
      (cons/reset-cache!)
      (let [m2 (stub-mem) c2 (cons/consolidator (deps m2 (atom [])))
            r (ports/consolidate! c2 (terminal! (ref/make-store) "x" "nope" :abandoned))
            body (:content (mem/get-entry m2 (:long-term-id r)))]
        (is (:ok? r))
        (is (= 1 (count (filter #(str/includes? % "[wm:") (str/split-lines body)))))))))

(deftest a-long-claim-is-cut-with-a-pointer
  (let [m (stub-mem) c (cons/consolidator (deps m (atom [])))
        s (terminal! (ref/make-store) "big" (apply str (repeat 16000 "x")) :settled)
        content (:content (mem/get-entry m (:long-term-id (ports/consolidate! c s))))]
    (is (< (count content) 2500))
    (is (str/includes? content (str "workspace get workspace=" ws " key=big")))
    (is (str/includes? content (cons/marker s)))))

(deftest three-hundred-settled-claims-stay-bounded
  (let [m (stub-mem) c (cons/consolidator (deps m (atom [])))
        store (ref/make-store)
        settled (mapv #(terminal! store (str "k" %) (apply str (repeat 3000 (char (+ 97 (mod % 26))))) :settled)
                      (range 300))
        ids (mapv #(:long-term-id (ports/consolidate! c %)) settled)
        content (:content (mem/get-entry m (first ids)))]
    (is (= 1 (count (distinct ids))) "one memory")
    (is (<= (count content) cons/max-content-chars) (str "content " (count content) " chars"))
    (is (every? #(str/includes? content (cons/marker %)) settled) "every claim keeps its marker, so a refold is a no-op")
    (is (str/includes? content (str "workspace get workspace=" ws " key=k0")) "a rolled-up claim points at its entry")
    (is (str/includes? content (apply str (repeat 1500 "l"))) "the newest claim keeps its full section")
    (testing "refolding an old entry changes nothing"
      (let [n (count @(:updates m))]
        (ports/consolidate! c (first settled))
        (is (= n (count @(:updates m))))))))

(deftest refusals
  (let [c (cons/consolidator (deps (stub-mem) (atom [])))
        r (ports/put-cas! (ref/make-store) {:workspace-id ws :key "k" :claim "x"
                                            :owner {:agent "a"} :status :working} nil)]
    (is (= {:ok? false :error :wm/not-terminal} (ports/consolidate! c (:entry r))))
    (is (= {:ok? false :error :wm/invalid-entry} (ports/consolidate! c {:status :settled})))
    (is (= {:ok? false :error :wm/store-unavailable}
           (ports/consolidate! (cons/consolidator (assoc (deps nil (atom [])) :memory-store (constantly nil)))
                               (terminal! (ref/make-store) "k" "x" :settled))))))

(deftest a-failed-edge-is-retried-on-the-next-fold
  (let [m (stub-mem) calls (atom 0)
        c (cons/consolidator (assoc (deps m (atom []))
                                    :link! (fn [_ _ _] (if (= 1 (swap! calls inc)) (throw (ex-info "kg down" {})) "edge-1"))))
        store (ref/make-store)
        r1 (ports/consolidate! c (terminal! store "a" "x" :settled))
        r2 (ports/consolidate! c (terminal! store "b" "y" :settled))]
    (is (= [] (:edges r1)) "no edge reported when none was minted")
    (is (= [{:relation :derived-from :to ws}] (:edges r2)))
    (is (= 2 @calls))))
