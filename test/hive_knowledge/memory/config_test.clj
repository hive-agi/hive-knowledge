;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.config-test
  "Contract + property tests for MemoryConfig.

   Auto-generated property tests via hive-di.testing/defconfig-tests
   (mirrors the cartography config tests, now in hive-carto).

   Adapter tests cover the resolution priority asserted by
   `resolve-memory-config`:
     caller-overrides > hive-mcp config-file > env > :default

   Tests inject `:overrides-fn (constantly {})` to skip the hive-mcp
   coupling — keeps the suite hive-mcp-free."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-di.testing :as ditest]
            [hive-knowledge.memory.config :as cfg]))

;; ---- Auto-generated property tests ----------------------------------------
;;
;; Generates:
;;   MemoryConfig-totality        — resolver never throws
;;   MemoryConfig-defaults-only   — defaults alone resolve
;;   MemoryConfig-roundtrip       — resolved config survives EDN round-trip
;;   MemoryConfig-field-mutations — removing each default is graceful

(ditest/defconfig-tests MemoryConfig cfg/MemoryConfig-fields
  :num-tests 100)

;; ---- Adapter priority tests -----------------------------------------------

(deftest defaults-only-resolves-on-empty-env
  (testing "Empty env + no overrides → :ok with declared defaults"
    (let [result (cfg/resolve-memory-config
                  {:overrides-fn (constantly {})
                   :env-fn       (constantly nil)})]
      (is (r/ok? result))
      (is (= :datahike (-> result :ok :kgmem-impl))
          ":kgmem-impl default must be :datahike")
      (is (true? (-> result :ok :logic-search-enabled?))
          ":logic-search-enabled? default must be true (post-W3 flip)"))))

(deftest env-overrides-default
  (testing "HIVE_LOGIC_SEARCH=false flips the default off"
    (let [env    {"HIVE_LOGIC_SEARCH" "false"}
          result (cfg/resolve-memory-config
                  {:overrides-fn (constantly {})
                   :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (false? (-> result :ok :logic-search-enabled?))
          "env=false must override the :default true"))))

(deftest file-overrides-win-over-env
  (testing "hive-mcp config-file beats env per priority"
    (let [env    {"HIVE_LOGIC_SEARCH" "true"}
          result (cfg/resolve-memory-config
                  {:overrides-fn (constantly {:logic-search-enabled? false})
                   :env-fn       #(get env %)})]
      (is (r/ok? result))
      (is (false? (-> result :ok :logic-search-enabled?))
          "config-file override must win over env"))))

(deftest caller-overrides-win-over-file
  (testing "explicit :caller-overrides beats overrides-fn (file)"
    (let [result (cfg/resolve-memory-config
                  {:caller-overrides {:logic-search-enabled? true}
                   :overrides-fn     (constantly {:logic-search-enabled? false})
                   :env-fn           (constantly nil)})]
      (is (r/ok? result))
      (is (true? (-> result :ok :logic-search-enabled?))
          "caller-overrides must win over file"))))

(deftest invalid-kgmem-impl-yields-err
  (testing "HIVE_KGMEM_IMPL outside :allowed → :err (no nil-mask)"
    (let [env    {"HIVE_KGMEM_IMPL" "datalevin"}
          result (cfg/resolve-memory-config
                  {:overrides-fn (constantly {})
                   :env-fn       #(get env %)})]
      (is (r/err? result)
          "Unknown adapter must error rather than fall through silently"))))

;; ---- logic-search-enabled? helper -----------------------------------------

(deftest logic-search-helper-override-wins
  (testing "Per-call override (true/false) trumps config resolution"
    (with-redefs [cfg/resolve-memory-config
                  (constantly {:ok {:logic-search-enabled? false :kgmem-impl :datahike}})]
      (is (true?  (cfg/logic-search-enabled? true))  "override=true wins")
      (is (false? (cfg/logic-search-enabled? false)) "override=false wins")
      (is (false? (cfg/logic-search-enabled? nil))   "nil defers to config (false)"))))

(deftest logic-search-helper-falls-back-true-on-config-err
  (testing "Config :err → helper returns true (post-W3 default ON)"
    (with-redefs [cfg/resolve-memory-config
                  (constantly (r/err :config/boom {:tag :test}))]
      (is (true? (cfg/logic-search-enabled? nil))
          "Helper must NOT crash when config fails — defaults ON"))))
