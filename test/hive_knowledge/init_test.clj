(ns hive-knowledge.init-test
  "The extension initializer's static surface.

   Golden: the manifest's registry keys grouped by their opaque prefix (a
   dropped or renamed group shows up as a diff), the post-init hook ids, and
   the key set each runtime bridge resolves. The bridges only resolve vars;
   the host's memory store is never touched."
  (:require [clojure.test :refer [deftest is]]
            [hive-addon.protocol :as ap]
            [hive-knowledge.init :as init]
            [hive-test.golden :as golden]))

(defn- by-prefix [ks]
  (into (sorted-map)
        (map (fn [[p ks]] [p (count ks)]))
        (group-by namespace ks)))

(golden/deftest-golden init-surface-golden
  "test/golden/init/surface.edn"
  {:registered-key-count (count (init/registered-keys))
   :registered-by-prefix (by-prefix (init/registered-keys))
   ;; distinct: a namespace reload re-runs the top-level registrations into
   ;; the defonce atom; the ids, not the multiplicity, are the surface.
   :post-init-hook-ids   (vec (sort (distinct (map :id @@#'init/post-init-hooks))))
   :bridge-keys          (into (sorted-map)
                               (for [[k f] {:kg init/get-kg-impl :crystal init/get-crystal-impl
                                            :duration init/get-duration-impl :chroma init/get-chroma-impl
                                            :scope init/get-scope-impl :decay init/get-decay-impl}]
                                 [k (some-> (f) keys sort vec)]))})

(deftest registered-keys-are-qualified-keywords
  (is (every? qualified-keyword? (init/registered-keys))))

(deftest addon-ctor-builds-the-knowledge-addon
  (let [a (init/addon-ctor {})]
    (is (ap/addon? a))
    (is (= "hive.knowledge" (ap/addon-id a)))))

(deftest every-post-init-hook-symbol-resolves
  ;; The golden pins the hook ids, not the symbols; a typo in a symbol would
  ;; pass it and be skipped at debug level by step-run-hooks.
  (doseq [{:keys [id sym]} (distinct @@#'init/post-init-hooks)]
    (is (some? (requiring-resolve sym)) (str id " -> " sym))))
