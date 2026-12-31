;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.project-scope-trifecta-test
  "Trifecta for the pure `expand-home`: property over the contract schema
   (a leading ~ is replaced, nothing else moves), mutants from the output
   schema. Trifecta for the pure `worktree-child-ids` over a stub
   filesystem: a linked worktree is a child exactly when its main checkout
   lies under the root."
  (:require [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-knowledge.guard.pred.project-scope :as ps]))

(hst/deftrifecta-from-schema expand-home-trifecta
  hive-knowledge.guard.pred.project-scope/expand-home
  {:in  [:cat :string :string]
   :out :string
   :rel (fn [[p home] out]
          (cond
            (= "~" p)                 (= home out)
            (str/starts-with? p "~/") (= (str home (subs p 1)) out)
            :else                     (= p out)))
   :num-tests 200})

(def ^:private wt-manifests
  {"/w/ws"         {:project-id "ws"}
   "/w/ws/a"       {:project-id "a" :parent "ws"}
   "/w/wt/new-fix" {:project-id "new" :parent "ws"}
   "/w/wt/a-fix"   {:project-id "a" :parent "ws"}
   "/w/wt/far-fix" {:project-id "far"}})

(def ^:private wt-checkouts
  {"/w/wt/new-fix" "/w/ws/new"
   "/w/wt/a-fix"   "/w/ws/a"
   "/w/wt/far-fix" "/w/far"})

(defn worktree-children
  "`worktree-child-ids` over a fixed stub filesystem: the contract view."
  [dirs root]
  (ps/worktree-child-ids dirs root wt-manifests #(get wt-checkouts % %)))

(def ^:private wt-dirs
  ["/w/ws" "/w/ws/a/src" "/w/wt/new-fix/src" "/w/wt/a-fix" "/w/wt/far-fix/x" "/tmp"])

(hst/deftrifecta-from-schema worktree-child-ids-trifecta
  hive-knowledge.guard.pred.project-scope-trifecta-test/worktree-children
  {:in  [:cat [:vector (into [:enum] wt-dirs)] [:enum "/w/ws" "/w/far" "/w"]]
   :out [:set :string]
   :rel (fn [[dirs root] out]
          (= out
             (into #{}
                   (keep (fn [d]
                           (let [wt (some #(when (or (= d %) (str/starts-with? d (str % "/"))) %)
                                          (keys wt-checkouts))
                                 main (get wt-checkouts wt)]
                             (when (and wt (or (= main root) (str/starts-with? main (str root "/"))))
                               (:project-id (wt-manifests wt))))))
                   dirs)))
   :num-tests 200})
