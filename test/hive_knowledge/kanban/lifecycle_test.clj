(ns hive-knowledge.kanban.lifecycle-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.enrichment :as enrichment]
            [hive-knowledge.kanban.history :as history]
            [hive-knowledge.kanban.lifecycle :as lifecycle]))

(defn- wrap-recorder
  [k calls]
  (fn [handler]
    (fn [args]
      (swap! calls conj k)
      (handler args))))

(defn- wrap-async-recorder
  [k calls]
  (fn [handler _tool-name]
    (fn [args]
      (swap! calls conj k)
      (handler args))))

(defn- stub-handle-kanban
  [_]
  [{:type "text" :text "ok"}])

(deftest hot-swap-includes-catchup-piggyback-wrapper-test
  (testing "kanban hot-swap middleware chain includes catchup-piggyback wrapper"
    (let [calls (atom [])
          looked-up (atom [])
          tools-atom (atom {"kanban" {:handler (fn [_] [{:type "text" :text "old"}])}})
          ctx-atom (atom {:tools tools-atom})
          resolve-api-stub
          (fn [sym]
            (swap! looked-up conj sym)
            (case sym
              hive-mcp.server.core/server-context-atom (r/ok ctx-atom)
              hive-mcp.server.routes/wrap-handler-retry (r/ok (wrap-recorder :retry calls))
              hive-mcp.server.routes/wrap-handler-async (r/ok (wrap-async-recorder :async calls))
              hive-mcp.server.routes/wrap-handler-normalize (r/ok (wrap-recorder :normalize calls))
              hive-mcp.server.routes/wrap-handler-compress (r/ok (wrap-recorder :compress calls))
              hive-mcp.server.routes/wrap-handler-async-piggyback (r/ok (wrap-recorder :async-pb calls))
              hive-mcp.server.routes/wrap-handler-memory-piggyback (r/ok (wrap-recorder :memory-pb calls))
              hive-mcp.server.routes/wrap-handler-catchup-piggyback (r/ok (wrap-recorder :catchup-pb calls))
              hive-mcp.server.routes/wrap-handler-piggyback (r/ok (wrap-recorder :hivemind-pb calls))
              hive-mcp.server.routes/wrap-handler-context (r/ok (wrap-recorder :context calls))
              hive-mcp.server.routes/wrap-handler-response (r/ok (wrap-recorder :response calls))
              (r/err :test/unexpected-symbol {:symbol sym})))]
      (with-redefs [lifecycle/resolve-api! resolve-api-stub
                    clojure.core/requiring-resolve
                    (fn [sym]
                      (case sym
                        hive-mcp.tools.consolidated.kanban/handle-kanban
                        #'stub-handle-kanban
                        (throw (ex-info "Unexpected requiring-resolve symbol" {:symbol sym}))))]
        (is (true? (#'lifecycle/hot-swap-server-handler!)))
        (is (some #{'hive-mcp.server.routes/wrap-handler-catchup-piggyback} @looked-up))
        (let [handler (get-in @tools-atom ["kanban" :handler])]
          (is (fn? handler))
          (handler {})
          (is (some #{:catchup-pb} @calls)))))))

(deftest done-move-keeps-append-description-and-add-tags-test
  (testing "with a captured entry, a done move still reaches the host handler with every field (HK-DEAD-RESOLVES hazard)"
    (let [seen     (atom nil)
          history  (atom 0)
          host-ans {:type "text" :text "{\"id\":\"t-1\",\"status\":\"done\",\"tags\":[\"verdict:pass\"]}"}
          original (fn [params] (reset! seen params) host-ans)
          params   {:task_id "t-1" :new_status "done" :directory "/tmp"
                    :append_description "REPORT: m-1" :add_tags ["verdict:pass"]}]
      (with-redefs [enrichment/capture-pre-done!
                    (fn [id] {:task-id id :entry {:id id :content {:title "ship"}}
                              :kg-edges {:outgoing [] :incoming []}})
                    enrichment/enrich-on-done!         (fn [_] nil)
                    history/move-to-done-with-history! (fn [& _] (swap! history inc) {:type "text" :text "{}"})]
        (let [resp (#'lifecycle/execute-done-history! original params)]
          (is (= "REPORT: m-1" (:append_description @seen)))
          (is (= ["verdict:pass"] (:add_tags @seen)))
          (is (= "done" (:new_status @seen)))
          (is (= host-ans resp))
          (is (zero? @history) "history's status-only move must not replace the host move"))))))

(deftest done-list-goes-through-the-host-list-handler-test
  (testing "status=done reaches the wrapped list handler instead of a bypass (KANBAN-DONE-LIST-EMPTY)"
    (let [seen     (atom nil)
          original (fn [params]
                     (reset! seen params)
                     {:type "text" :text "[{\"id\":\"d1\",\"status\":\"done\"}]"})
          wrapped  (#'lifecycle/wrap-list original)
          resp     (wrapped {:status "done" :directory "/tmp"})]
      (is (= "done" (:status @seen)))
      (is (= "[{\"id\":\"d1\",\"status\":\"done\"}]" (:text resp)))))
  (testing "a bare list still drops done rows"
    (let [wrapped (#'lifecycle/wrap-list
                   (fn [_] {:type "text" :text "[{\"id\":\"a\",\"status\":\"todo\"},{\"id\":\"b\",\"status\":\"done\"}]"}))]
      (is (not (re-find #"\"b\"" (:text (wrapped {}))))))))
