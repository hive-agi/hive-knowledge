(ns hive-knowledge.audit.kondo-heal-apply-carto-test
  "apply-heal! registers :lint-as entries through a config-writer port (carto
   refactor-tx in production), not a raw spit."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.audit.kondo-heal-apply :as a]))

(def ^:private config-text
  "{:lint-as {old/form clojure.core/let} ;; keep this comment\n :hooks {}}\n")

(defn- temp-root []
  (let [root (str (java.nio.file.Files/createTempDirectory
                   "kondo-heal-carto" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.mkdirs (java.io.File. (str root "/.clj-kondo")))
    (spit (a/config-path root) config-text)
    root))

(defn lint-as-ops-case
  "Pure op-building scenario -> stable evidence."
  [scenario]
  (let [ops (a/lint-as-ops "/r/.clj-kondo/config.edn"
                           (case scenario
                             :empty {}
                             :one '{b/x clojure.core/let}
                             :sorted '{z/b clojure.core/let, a/b clojure.core/def}))]
    {:count (count ops)
     :ops (mapv #(select-keys % [:op :key-path :new-body]) ops)
     :all-edn-assoc? (every? #(= :edn-assoc-in (:op %)) ops)}))

(deftrifecta lint-as-ops
  lint-as-ops-case
  {:golden-path "test/golden/hive-knowledge/lint-as-ops.edn"
   :cases {:empty :empty :one :one :sorted :sorted}
   :gen (gen/elements [:empty :one :sorted])
   :pred (fn [out] (and (:all-edn-assoc? out) (= (:count out) (count (:ops out)))))
   :num-tests 20
   :mutations [["raw-spit-instead-of-ops"
                (fn [_] {:count 0 :ops [] :all-edn-assoc? true})]]})

(deftest write-lint-as-routes-through-the-writer-port
  (let [root (temp-root)
        seen (atom nil)
        ;; stub port: records the tx and applies it the way carto would,
        ;; keeping the comment (a textual splice, not pr-str of the map).
        writer (fn [r ops]
                 (reset! seen {:root r :ops ops})
                 (spit (a/config-path r)
                       (str/replace config-text "old/form clojure.core/let}"
                                    "old/form clojure.core/let, new/form clojure.core/defn}")))]
    (is (true? (a/write-lint-as! root (a/read-config root) '{new/form clojure.core/defn} writer)))
    (is (= root (:root @seen)))
    (is (= [{:op :edn-assoc-in :file (a/config-path root)
             :key-path [":lint-as" "new/form"] :new-body "clojure.core/defn"}]
           (:ops @seen)))
    (is (str/includes? (slurp (a/config-path root)) ";; keep this comment"))))

(deftest write-lint-as-is-judged-by-postcondition
  (testing "a writer that throws or does nothing -> false, config untouched"
    (let [root (temp-root)]
      (is (false? (a/write-lint-as! root (a/read-config root) '{n/f x/y}
                                    (fn [_ _] (throw (ex-info "boom" {}))))))
      (is (false? (a/write-lint-as! root (a/read-config root) '{n/f x/y} (fn [_ _] nil))))
      (is (= config-text (slurp (a/config-path root)))))))

(deftest write-lint-as-falls-back-to-merge-without-a-writer
  (let [root (temp-root)]
    (is (true? (a/write-lint-as! root (a/read-config root) '{n/f x/y} nil)))
    (is (= 'x/y (get-in (edn/read-string (slurp (a/config-path root))) [:lint-as 'n/f])))
    (is (= 'clojure.core/let (get-in (edn/read-string (slurp (a/config-path root))) [:lint-as 'old/form])))))
