;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.polyglot-readiness-test
  "The first shipped rules that declare `:rule/requires`: the carto-first read
   denies for Rust, Go and Zig sources, whose prescribed alternative (carto
   over that language's tier) needs the tier and its toolchain. The block is
   the copy proposed for memory 20260529133309-1805d6d4, read through the
   same parser the memory source uses. Readiness is driven through the
   shipped checkers with their ports stubbed (tier port, PATH), registered
   through the addon's open registry."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.examples :as gx]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-knowledge.guard.readiness :as rd]))

(use-fixtures :each
  il/isolated-ledger
  (fn [f]
    (let [snapshot (mapv registry/projection (registry/harnesses))]
      (try (f)
           (finally
             (ga/register-readiness! :bin rd/bin-checker)
             (ga/register-readiness! :carto/tier rd/carto-tier-checker)
             (registry/clear!)
             (run! registry/register! snapshot))))))

;;; --- the rule block ----------------------------------------------------------

(def ^:private entry-id "20260529133309-1805d6d4")

(defn- tier-rules
  []
  (ms/parse-rules
   {:id      entry-id
    :content (str "```guard-rule\n"
                  (slurp (io/resource "hive_knowledge/guard/polyglot_tier_rules.edn"))
                  "\n```")}))

(def ^:private lang->ext {"rust" "rs" "go" "go" "zig" "zig"})

(defn- rule-ext [rule]
  (let [[_ a b] (re-find #"-(?:of|over)-(rust|go|zig)-source$" (name (:rule/id rule)))]
    (lang->ext (or a b))))

(deftest the-block-parses-holds-its-examples-and-declares-its-tier
  (let [rules (tier-rules)
        report (gx/audit rules)]
    (is (= 12 (count rules)) "four read acts x three languages")
    (is (= [] (:failed report)) (pr-str (remove #(= :ok (:status %)) (:results report))))
    (is (every? #(= :deny (:rule/verdict %)) rules))
    (is (every? #(= [entry-id] (:rule/citations %)) rules))
    (doseq [r rules]
      (is (= (rd/tier-requires (rule-ext r)) (:rule/requires r)) (pr-str (:rule/id r))))
    (is (= #{[[:carto/tier "rs"] [:bin "cargo"]]
             [[:carto/tier "go"] [:bin "go"]]
             [[:carto/tier "zig"] [:bin "zig"]]}
           (set (map :rule/requires rules))))))

(deftest tier-requires-and-installs-are-data
  (is (= [[:carto/tier "rs"] [:bin "cargo"]] (rd/tier-requires "rs")))
  (is (nil? (rd/tier-requires "clj")) "the Clojure tier is carto itself")
  (is (str/includes? (rd/tier-install "rs" :toolchain) "rustup default stable"))
  (is (str/includes? (rd/tier-install "go" :toolchain) "go.dev/dl"))
  (is (str/includes? (rd/tier-install "zig" :unclaimed) "hive-shape-zig"))
  (is (str/includes? (rd/bin-install "cargo") "rustup"))
  (is (= "install `jq` and put it on the PATH" (rd/bin-install "jq"))))

;;; --- through decide ---------------------------------------------------------

(defn- with-addon [rules f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test rules)]
                            :mode :enforce :ledger-path false})
      (f)
      (finally (proto/shutdown! a)))))

(defn- stub-tier!
  "Register the shipped `:carto/tier` checker over a stub port: every
   extension in `claimed` maps to a tier whose probe answers `available`."
  [claimed available]
  (ga/register-readiness!
   :carto/tier
   (rd/make-carto-tier-checker
    (constantly {:tier-for (fn [path] (some #(when (str/ends-with? path (str "." %)) %) claimed))
                 :probe    (constantly available)}))))

(defn- stub-path!
  "Register the shipped `:bin` checker over a PATH holding exactly `bins`."
  [bins]
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "polyglot-readiness-" (System/nanoTime)))]
    (.mkdirs dir)
    (doseq [b bins]
      (doto (io/file dir b) (spit "#!/bin/sh\n") (.setExecutable true)))
    (ga/register-readiness! :bin (rd/make-bin-checker (constantly (str dir))))))

(defn- bash [cmd] {:tool "Bash" :input {:command cmd}})

(deftest a-rust-read-warns-and-names-the-install-when-the-tier-is-not-ready
  (with-addon (tier-rules)
    (fn []
      (testing "tier claimed, toolchain usable, cargo on PATH -> the deny stands"
        (stub-tier! #{"rs" "go" "zig"} true)
        (stub-path! ["cargo" "go" "zig"])
        (let [d (ga/decide :mcp (bash "sed -n 1,40p src/main.rs"))]
          (is (= :deny (:guard/verdict d)))
          (is (= :guard/carto-first-no-shell-read-of-rust-source (:guard/rule-id d)))))
      (testing "the Rust toolchain is not usable -> warn naming rustup"
        (stub-tier! #{"rs" "go" "zig"} false)
        (stub-path! ["go" "zig"])
        (let [d (ga/decide :mcp (bash "sed -n 1,40p src/main.rs"))]
          (is (= :warn (:guard/verdict d)))
          (is (= :deny (:guard/softened-from d)))
          (is (= [[:carto/tier "rs"] [:bin "cargo"]] (:guard/unready d)))
          (is (str/includes? (:guard/reason d) "Ask the user to install"))
          (is (str/includes? (:guard/reason d) "rustup default stable"))))
      (testing "no tier claims .rs (addon not mounted) -> warn naming the addon"
        (stub-tier! #{"go" "zig"} true)
        (stub-path! ["cargo" "go" "zig"])
        (let [d (ga/decide :mcp (bash "cat src/main.rs"))]
          (is (= :warn (:guard/verdict d)))
          (is (= [[:carto/tier "rs"]] (:guard/unready d)))
          (is (str/includes? (:guard/reason d) "hive-shape-rust")))))))

(deftest go-and-zig-soften-independently
  (with-addon (tier-rules)
    (fn []
      (stub-tier! #{"rs" "go" "zig"} true)
      (stub-path! ["cargo" "go"])
      (is (= :deny (:guard/verdict (ga/decide :mcp (bash "cat main.go")))))
      (let [d (ga/decide :mcp {:tool "Grep" :input {:pattern "fn" :path "src/main.zig"}})]
        (is (= :warn (:guard/verdict d)))
        (is (= [[:bin "zig"]] (:guard/unready d)))
        (is (str/includes? (:guard/reason d) "ziglang.org"))))))

(deftest an-unknown-tier-answer-leaves-the-deny-standing
  (testing "hive-carto absent: the :carto/tier checker cannot say; PATH ready"
    (with-addon (tier-rules)
      (fn []
        (ga/register-readiness! :carto/tier (rd/make-carto-tier-checker (constantly nil)))
        (stub-path! ["cargo" "go" "zig"])
        (is (= :deny (:guard/verdict (ga/decide :mcp (bash "cat src/main.rs")))))))))
