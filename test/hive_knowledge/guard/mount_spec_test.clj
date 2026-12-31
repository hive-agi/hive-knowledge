;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.mount-spec-test
  "hive.guard mounts from its own META-INF/hive-addons manifest, so the host
   can `hot reload hive.guard` alone. These tests pin the facts that make that
   true: the manifest parses and names `addon-ctor`; it mounts after
   hive.knowledge; the constructor the host resolves from it yields the
   hive.guard IAddon; and the old post-init hook is gone, so the guard is not
   registered twice."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.init :as init]
            [hive-mcp.addons.manifest :as manifest]))

(defn- manifest-at [resource]
  (some-> (io/resource resource) slurp manifest/parse-manifest))

(def ^:private guard-resource
  "Not hive-guard.edn: hive-guard's jar ships that resource path for
   hive.guard.projections, and two entries under one path shadow each other."
  "META-INF/hive-addons/hive-knowledge-guard.edn")

(defn- guard-manifest []
  (:manifest (manifest-at guard-resource)))

(deftest the-guard-manifest-is-on-the-classpath-and-valid
  (let [{:keys [valid? manifest errors]} (manifest-at guard-resource)]
    (is (true? valid?) (pr-str errors))
    (is (= "hive.guard" (:addon/id manifest)))
    (is (= :addon (:addon/kind manifest)))
    (is (= "hive-knowledge.guard.addon" (:addon/init-ns manifest)))
    (is (= "addon-ctor" (:addon/init-fn manifest)))
    (is (= #{:health-reporting :tools} (:addon/capabilities manifest)))))

(deftest exactly-one-classpath-manifest-mounts-hive-guard
  (testing "the host discovers hive.guard once, whatever else ships under
            META-INF/hive-addons"
    (let [ids (map :addon/id (:manifests (manifest/scan-classpath-manifests)))]
      (is (= 1 (count (filter #{"hive.guard"} ids))) (pr-str (sort ids)))
      (is (= 1 (count (filter #{"hive.knowledge"} ids)))))))

(deftest the-guard-mounts-after-hive-knowledge
  (testing "the predicate hooks hive.knowledge registers on init must run before
            the guard loads its rules, so the guard depends on hive.knowledge"
    (let [guard (guard-manifest)
          hk    (:manifest (manifest-at "META-INF/hive-addons/hive-knowledge.edn"))
          order (mapv :addon/id (:ordered (manifest/manifests-load-order [guard hk])))]
      (is (contains? (set (:addon/dependencies guard)) "hive.knowledge"))
      (is (= ["hive.knowledge" "hive.guard"] order)))))

(deftest the-host-resolved-constructor-yields-the-guard-addon
  (let [m     (guard-manifest)
        ctor  (manifest/resolve-constructor m)
        addon (ctor {})]
    (is (= 'hive-knowledge.guard.addon/addon-ctor (manifest/manifest->init-sym m)))
    (is (satisfies? proto/IAddon addon))
    (is (= "hive.guard" (proto/addon-id addon)))
    (is (= :native (proto/addon-type addon)))
    (is (= #{:health-reporting :tools} (proto/capabilities addon)))))

(deftest addon-ctor-builds-a-fresh-uninitialized-addon-per-call
  (let [a (ga/addon-ctor {})
        b (ga/addon-ctor {:ignored true})]
    (is (not (identical? a b)))
    (is (= :down (:status (proto/health a))))
    (is (= :down (:status (proto/health b))))))

(deftest the-post-init-hook-no-longer-registers-the-guard
  (let [hook-ids (set (map :id @@#'init/post-init-hooks))]
    (is (not (contains? hook-ids :guard-addon)))
    (is (nil? (resolve 'hive-knowledge.guard.addon/init-guard-addon!)))))
