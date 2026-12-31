;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.role.tool-test
  "The `role` tool over port stubs: no memory store, no composer concretion,
   no running addon. `execute` is total and pure over {:store :composer}."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-contracts.role.ports :as rp]
            [hive-knowledge.role-addon :as role-addon]
            [hive-knowledge.role.tool :as tool]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.role.store :as role-store]))

(def ^:private reviewer
  {:role/id :role/reviewer :role/name "Reviewer"
   :role/system-prompt "Review carefully" :role/tags ["qa"]})

(defn- stub-store
  "IRoleStore over a fixed card; put-role! records into `puts`."
  [puts]
  (reify rp/IRoleStore
    (get-role [_ ref] (when (= ref :role/reviewer) reviewer))
    (list-roles [_ _] [reviewer])
    (put-role! [_ c]
      (swap! puts conj c)
      {:stored? true :role/id (:role/id c) :revision 1})))

(def ^:private stub-composer
  "IRoleComposer that echoes what the tool handed it."
  (reify rp/IRoleComposer
    (compose [_ ref step ctx]
      {:ref ref :step step :ctx ctx
       :context-bundle {:text "bundle" :entries [{:id 1} {:id 2}]}})))

(defn- ports [puts] {:store (stub-store puts) :composer stub-composer})

(def ^:private shared-ports (ports (atom [])))

(def ^:private cases
  {:list           [shared-ports "list" {}]
   :list-tags      [shared-ports "list" {:tags ["qa"] :limit "5"}]
   :get-bare       [shared-ports "get" {:role "reviewer"}]
   :get-qualified  [shared-ports "get" {:role "role/reviewer"}]
   :get-missing    [shared-ports "get" {:role "ghost"}]
   :get-blank      [shared-ports "get" {}]
   :preview        [shared-ports "compose-preview" {:role "reviewer" :model "opus" :task "t"}]
   :preview-card   [shared-ports "compose-preview" {:card {"id" "draft" "name" "Draft"}}]
   :preview-missing [shared-ports "compose-preview" {:role "ghost"}]
   :put-unconfirmed [shared-ports "put" {:card {"id" "x" "name" "X"}}]
   :put-confirmed  [shared-ports "put" {:card {"id" "x" "name" "X" "model" "haiku"}
                                        :i_mean_it true}]
   :put-invalid    [shared-ports "put" {:card {"name" "no id"} :i_mean_it true}]
   :unknown        [shared-ports "bogus" {}]})

(deftrifecta role-tool-execute-law
  hive-knowledge.role.tool/execute
  {:golden-path "test/golden/role/tool-execute.edn"
   :apply? true
   :cases cases
   :xf (fn [r] (dissoc r :explanation))
   :gen (gen/tuple (gen/return shared-ports)
                   (gen/elements ["list" "get" "compose-preview" "put" "create" "update" "delete" "bogus" nil])
                   (gen/elements [{} {:role "reviewer"} {:role ""} {:role "a/b/c"}
                                  {:card {"id" "z" "name" "Z"}}
                                  {:card {"name" "bad"} :i_mean_it true}]))
   :pred (fn [out] (boolean? (:ok? out)))
   :num-tests 100
   :mutations [["always-ok" (fn [_ _ _] {:ok? true :data {}})]
               ["never-ok" (fn [_ _ _] {:ok? false :error "x"})]]})

(deftest put-needs-explicit-confirmation
  (let [puts (atom [])
        p    (ports puts)]
    (testing "no i_mean_it: refused, store untouched"
      (let [r (tool/execute p "put" {:card {"id" "x" "name" "X"}})]
        (is (false? (:ok? r)))
        (is (true? (:confirmation-required? r)))
        (is (= [] @puts))))
    (testing "a truthy string is not confirmation"
      (is (false? (:ok? (tool/execute p "put" {:card {"id" "x" "name" "X"}
                                               :i_mean_it "true"}))))
      (is (= [] @puts)))
    (testing "confirmed: stored as a keyword-id card"
      (is (:ok? (tool/execute p "put" {:card {"id" "x" "name" "X" "model" "haiku"}
                                       :i_mean_it true})))
      (is (= :role/x (:role/id (first @puts))))
      (is (= :haiku (:role/model (first @puts)))))))

(deftest compose-preview-normalizes-the-role-id-and-trims-the-bundle
  (let [r (tool/execute (ports (atom [])) "compose-preview"
                        {:role "role/reviewer" :model "opus"})]
    (is (:ok? r))
    (is (= :role/reviewer (get-in r [:data :overlay :ref])))
    (is (= {:model :opus} (get-in r [:data :overlay :step])))
    (is (= {:text "bundle" :entry-count 2}
           (get-in r [:data :overlay :context-bundle])))))

(deftest handler-speaks-mcp-json
  (let [puts (atom [])
        h    (tool/handler (constantly (ports puts)))
        body (fn [resp] (json/parse-string (get-in resp [:content 0 :text]) true))
        ok   (h {"command" "get" "role" "reviewer"})
        bad  (h {"command" "put" "card" {"id" "x" "name" "X"}})
        down ((tool/handler (constantly nil)) {"command" "list"})]
    (is (nil? (:isError ok)))
    (is (true? (:ok? (body ok))))
    (is (true? (:isError bad)))
    (is (= [] @puts))
    (is (true? (:isError down)))))

(deftest addon-contributes-the-tool-and-verbs
  (let [a (role-addon/make-addon)]
    (is (= ["role"] (mapv :name (proto/tools a))))
    (is (= #{"r?" "r@" "r~" "r+" "rc+" "ru+" "r-"}
           (set (map :code (:multi/verb (proto/hooks a))))))
    (is (= ["role"] (mapv :tool-name (:multi/tool (proto/hooks a)))))
    (is (contains? (proto/hooks a) :spawn/opts-overlay))))

(defn- mutable-ports []
  (let [cards (atom {:role/reviewer reviewer})
        retired (atom [])
        store (reify rp/IRoleStore
                (get-role [_ id] (get @cards id))
                (list-roles [_ _] (vec (vals @cards)))
                (put-role! [_ c]
                  (swap! cards assoc (:role/id c) c)
                  {:stored? true :role/id (:role/id c) :revision 1})
                hive-knowledge.role.store/IRoleRetirement
                (retire-role! [_ id]
                  (swap! retired conj id)
                  (swap! cards dissoc id)
                  {:removed? true :role/id id}))]
    {:ports {:store store :composer stub-composer}
     :cards cards :retired retired}))

(deftest create-update-delete-obey-id-and-confirmation
  (let [{:keys [ports cards retired]} (mutable-ports)
        run (fn [cmd params] (tool/execute ports cmd params))
        draft {"id" "draft" "name" "Draft"}
        reviewer-card {"id" "reviewer" "name" "Reviewer 2"}]
    (is (:already-exists? (run "create" {:card reviewer-card})))
    (is (:not-found? (run "update" {:card draft})))
    (is (:ok? (run "create" {:card draft})))
    (is (= "Draft" (:role/name (get @cards :role/draft))))
    (is (:ok? (run "update" {:card {"id" "draft" "name" "Draft 2"}})))
    (is (= "Draft 2" (:role/name (get @cards :role/draft))))
    (is (false? (:ok? (run "create" {:card {"name" "Invalid"}}))))
    (is (false? (:ok? (run "update" {:card {"id" "draft" "name" 3}}))))
    (is (= ["create" "update" "delete"]
           (filter (set (get-in (tool/tool-def {:subsystem (constantly ports)})
                                [:inputSchema :properties "command" :enum]))
                   ["create" "update" "delete"])))
    (is (:confirmation-required? (run "delete" {:role "draft"})))
    (is (:confirmation-required? (run "delete" {:role "draft" :i_mean_it "true"})))
    (is (= [] @retired))
    (is (:not-found? (run "delete" {:role "absent" :i_mean_it true})))
    (let [result (run "delete" {:role "draft" :i_mean_it true})]
      (is (:ok? result))
      (is (= :role/draft (get-in result [:data :removed :role/id])))
      (is (= "Draft 2" (get-in result [:data :removed :role/name]))))
    (is (= [:role/draft] @retired))
    (is (nil? (get @cards :role/draft)))))

(deftest every-command-rejects-malformed-input-before-port-access
  (let [{:keys [ports cards retired]} (mutable-ports)
        bad [["list" {:tags 3}]
             ["get" {:role 3}]
             ["compose-preview" {:model []}]
             ["put" {:card 4 :i_mean_it true}]
             ["create" {:card 3}]
             ["update" {:card 3}]
             ["delete" {:role [] :i_mean_it true}]]]
    (doseq [[cmd params] bad]
      (let [result (tool/execute ports cmd params)]
        (is (false? (:ok? result)) cmd)
        (is (string? (:explanation result)) cmd)))
    (is (= #{:role/reviewer} (set (keys @cards))))
    (is (= [] @retired))))
