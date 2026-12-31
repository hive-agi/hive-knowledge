;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.core-test
  "The pure decisions of the artifact verbs: example, property and contract
   facets over values."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.artifacts.core :as core]
            [malli.core :as m]
            [malli.generator :as mg]))

(def st {:exists? true :regular? true :symlink? false :normal-path "/p/.hive/artifacts/l/a.log"})

(deftest check-id-is-a-whole-string-single-segment
  (doseq [ok ["l" "lane-a" "a.b_c-1" "9x" (apply str (repeat 128 "a"))]]
    (is (nil? (core/check-id "lane" ok)) ok))
  (doseq [bad ["" "." ".." "a/b" "/a" "a/" "../x" "-x" ".x" "a b" "a\nb" "a\n" nil 5
               (apply str (repeat 129 "a"))]]
    (let [r (core/check-id "lane" bad)]
      (is (= :invalid-id (:refused r)) (pr-str bad))
      (is (seq (:reason r)))
      (is (seq (:fix r))))))

(defspec check-id-accepts-only-the-grammar 200
  (prop/for-all [s gen/string]
    (= (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}" s))
       (nil? (core/check-id "lane" s)))))

(deftest check-path-policy
  (let [ck (fn [lane path s] (core/check-path "/p" lane path s))]
    (is (= {:ok "/p/.hive/artifacts/l/a.log"} (ck "l" "/p/.hive/artifacts/l/a.log" st)))
    (is (= :outside-artifacts-root (:refused (ck "l" "/p/.artifacts/l/a.log" (assoc st :normal-path "/p/.artifacts/l/a.log")))))
    (is (= :outside-artifacts-root (:refused (ck "l" "/p/.hive/artifacts" (assoc st :normal-path "/p/.hive/artifacts")))))
    (is (= :lane-dir-mismatch (:refused (ck "x" "/p/.hive/artifacts/l/a.log" st))) "lane x, file in lane l")
    (is (some? (:refused (ck "l" "/p/.hive/artifacts/l/sub/../../y/a.log"
                             (assoc st :normal-path "/p/.hive/artifacts/y/a.log"))))
        "dotdot path never passes")
    (is (= :file-missing (:refused (ck "l" "/p/.hive/artifacts/l/a.log" (assoc st :exists? false)))))
    (is (= :symlink (:refused (ck "l" "/p/.hive/artifacts/l/a.log" (assoc st :symlink? true)))))
    (is (= :not-a-regular-file (:refused (ck "l" "/p/.hive/artifacts/l/a.log" (assoc st :regular? false)))))
    (is (= :path-missing (:refused (ck "l" nil {:exists? false}))))))

(deftest sensitive-needs-mode-600-or-400
  (is (nil? (core/sensitive-mode-error "/f" "600")))
  (is (nil? (core/sensitive-mode-error "/f" "400")))
  (is (= :sensitive-mode (:refused (core/sensitive-mode-error "/f" "644"))))
  (is (= :sensitive-mode (:refused (core/sensitive-mode-error "/f" nil)))))

(deftest candidate-and-entry-shapes
  (let [c (core/candidate {:lane "l" :kind ":Log" :card "c1" :sensitive "true" :duration "short"}
                          "/p/.hive/artifacts/l/a.log" (apply str (repeat 64 "a")) {:bytes 5 :mode "600"}
                          "2026-11-30T14:00:00Z")]
    (is (= :log (:artifact/kind c)))
    (is (= "l" (:lane/id c)))
    (is (= :short (:artifact/retention c)))
    (is (true? (:artifact/sensitive? c)))
    (is (= "c1" (:card/id c))))
  (is (= "medium" (core/duration-of {})))
  (is (= "long" (core/duration-of {:duration "long"})))
  (let [e (core/entry {:a 1} ["t"] "medium")]
    (is (= "artifact" (:type e)))
    (is (= "medium" (:duration e)))
    (is (= {:a 1} (core/parse-record e)))))

(deftest parse-record-never-throws
  (is (nil? (core/parse-record {:content "{:a"})))
  (is (nil? (core/parse-record {:content "[1 2]"})))
  (is (nil? (core/parse-record nil))))

(deftest exact-lane-is-not-a-substring-match
  (let [rows [{:id "1" :tags ["lane:foo" "kind:log"]}
              {:id "2" :tags ["lane:foo-2"]}
              {:id "3" :tags ["lane:foo-old"]}
              {:id "4" :tags ["xlane:foo"]}]]
    (is (= ["1"] (mapv :id (core/exact-lane rows "foo"))))))

(deftest verify-row-verdicts
  (let [rec {:artifact/path "/x" :artifact/sha256 "s1"}]
    (is (= :ok (:status (core/verify-row "i" rec {:exists? true} "s1"))))
    (is (= :drifted (:status (core/verify-row "i" rec {:exists? true} "s2"))))
    (is (= :unreadable (:status (core/verify-row "i" rec {:exists? true} nil))))
    (is (= :missing (:status (core/verify-row "i" rec {:exists? false} nil))))))

(def ld "/r")

(defn- rec [id path sha lane] {:id id :path path :sha sha :lane lane})
(def no-doubt {:filtered? false :unparsed 0})
(defn- rr
  "reap-report over fixtures written \"/r/..\": they live under the artifacts
   root \"/art\" (lane dir \"/art/r\"); answers come back unprefixed. EXTRA
   overrides report input keys (:symlinks :others :truncated?)."
  ([files records shas doubt] (rr files records shas doubt {}))
  ([files records shas doubt extra]
   (let [pre  #(str "/art" %)
         back (fn back [x] (cond (string? x) (if (str/starts-with? x "/art/") (subs x 4) x)
                                 (map? x) (update-vals x back)
                                 (sequential? x) (mapv back x)
                                 :else x))
         recs (mapv (fn [r] (let [path (pre (:path r))]
                              (merge (assoc r :path path) (core/path-key "/art" path))))
                    records)]
     (back (core/reap-report
            (merge {:root "/art" :lane-dir "/art/r" :lane "l"
                    :files (mapv pre files) :records recs
                    :file-shas (update-keys shas pre) :doubt doubt}
                   extra))))))

(deftest reap-report-classifies-without-deciding-anything
  (testing "a record naming the path with the same sha keeps it; the rest is a candidate"
    (let [r (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} no-doubt)]
      (is (= ["/r/a"] (:keep r)))
      (is (= ["/r/b"] (:debris r)))
      (is (false? (:store-suspect? r)))))
  (testing "R2: a record of another lane naming the path with ANOTHER sha is :drifted, kept, never debris"
    (let [r (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l") (rec "2" "/r/b" "old" "x")]
                {"/r/a" "s1" "/r/b" "new"} no-doubt)]
      (is (= [] (:debris r)))
      (is (= [{:path "/r/b" :ids ["2"] :expected "old" :actual "new"}] (:drifted r)))))
  (testing "files and no record inside the lane: the store is suspect, nothing is debris"
    (let [r (rr ["/r/a" "/r/b"] [] {} no-doubt)]
      (is (true? (:store-suspect? r)))
      (is (= [] (:debris r)))
      (is (= ["/r/a" "/r/b"] (:unverified r)))))
  (testing "R1: a store that may hide rows makes every unnamed file unverified"
    (let [r (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} {:filtered? true :unparsed 0})]
      (is (= ["/r/a"] (:keep r)))
      (is (= [] (:debris r)))
      (is (= ["/r/b"] (:unverified r)))
      (is (true? (:store-suspect? r)))))
  (testing "an unreadable artifact row is doubt too"
    (let [r (rr ["/r/b"] [(rec "1" "/r/a" "s1" "l")] {} {:filtered? false :unparsed 1})]
      (is (= [] (:debris r)))
      (is (= ["/r/b"] (:unverified r)))))
  (testing "a record whose path is outside the lane dir is misfiled and keeps nothing"
    (let [r (rr ["/r/a"] [(rec "9" "/other/a" "s" "l")] {} no-doubt)]
      (is (= [{:id "9" :path "/other/a"}] (:misfiled r)))
      (is (true? (:store-suspect? r)))
      (is (= [] (:debris r)))))
  (testing "skipped symlinks are carried through"
    (is (= ["/r/l"] (:symlink-skipped (rr [] [] {} no-doubt {:symlinks ["/art/r/l"]})))))
  (testing "a symlink or non-regular entry in the lane blocks debris for every file of it"
    (let [r (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} no-doubt {:symlinks ["/art/r/l"]})]
      (is (= [] (:debris r)))
      (is (= ["/r/b"] (:unverified r)))
      (is (some #{:symlink-in-lane} (:suspect-reasons r))))
    (is (= [] (:debris (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} no-doubt {:others ["/art/r/fifo"]})))))
  (testing "a scan that hit its cap names no debris"
    (let [r (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} no-doubt {:truncated? true})]
      (is (= [] (:debris r)))
      (is (= ["/r/b"] (:unverified r)))
      (is (some #{:scan-truncated} (:suspect-reasons r)))))
  (testing "a record whose path cannot be keyed claims nothing and makes the lane suspect"
    (let [bad (assoc (rec "9" "x" "s" "l") :path "relative/x" :unkeyable? true)
          r   (core/reap-report {:root "/art" :lane-dir "/art/r" :lane "l"
                                 :files ["/art/r/a" "/art/r/b"]
                                 :records [(assoc (rec "1" "/art/r/a" "s1" "l") :key "r/a") bad]
                                 :file-shas {"/art/r/a" "s1"} :doubt no-doubt})]
      (is (= [] (:debris r)))
      (is (= ["/art/r/b"] (:unverified r)))
      (is (= [{:id "9" :path "relative/x"}] (:unkeyed r)))
      (is (some #{:unkeyed-records} (:suspect-reasons r)))))
  (testing "path-key is lexical: spellings share a key, bad paths have none"
    (is (= {:key "r/a"} (core/path-key "/art" "/art/./r//x/../a")))
    (is (= {:unkeyable? true} (core/path-key "/art" "relative/a")))
    (is (= {:unkeyable? true} (core/path-key "/art" nil)))
    (is (= {:outside? true} (core/path-key "/art" "/etc/passwd")))
    (is (= {:outside? true} (core/path-key "/art" "/art")))))

(defspec reap-report-partitions-the-files 100
  (prop/for-all [files (gen/vector (gen/fmap #(str "/r/" %) gen/string-alphanumeric) 0 12)
                 live  (gen/vector (gen/fmap #(str "/r/" %) gen/string-alphanumeric) 0 12)
                 hide? gen/boolean]
    (let [recs (mapv (fn [p] (rec "x" p "s" "l")) live)
          shas (into {} (map (fn [p] [p "s"])) live)
          {:keys [keep debris unverified drifted]}
          (rr files recs shas {:filtered? hide? :unparsed 0})
          live (set live)]
      (and (= (sort files) (sort (concat keep debris unverified (map :path drifted))))
           (every? live keep)
           (not-any? live debris)
           (or (not hide?) (empty? debris))))))

(defn- r8-fixtures
  "N drifted files (a record names each with another sha) and N unnamed ones:
   [files records shas]."
  [n]
  (let [files (mapv #(format "/r/f%03d" %) (range n))
        bare  (mapv #(format "/r/u%03d" %) (range n))]
    [(into files bare)
     (mapv (fn [f] (rec (str "id-" f) f "old" "l")) files)
     (into (zipmap files (repeat "new")) (zipmap bare (repeat "new")))]))

(deftest n8-6-every-unbounded-list-is-capped-with-an-exact-count
  (let [n (+ 5 core/max-reply-paths)
        [files recs shas] (r8-fixtures n)
        r (rr files recs shas no-doubt)]
    (doseq [[k c] [[:drifted :drifted-count] [:debris :debris-count]]]
      (is (= core/max-reply-paths (count (get r k))) (name k))
      (is (= n (get r c)) (name c)))
    (testing "a suspect lane: unnamed files are unverified, debris is empty, both counted"
      (let [s (rr files recs shas {:filtered? true :unparsed 0})]
        (is (= [] (:debris s)))
        (is (= 0 (:debris-count s)))
        (is (= core/max-reply-paths (count (:unverified s))))
        (is (= n (:unverified-count s)))))
    (testing "the scanner's own lists are capped too"
      (let [many (mapv #(format "/r/s%03d" %) (range n))
            e    (rr [] [] {} no-doubt {:symlinks many :scan-errors many})
            g    (rr ["/r/a"] [] {} no-doubt {:truncated? true})
            g2   (core/reap-report {:root "/art" :lane-dir "/art/r" :lane "l"
                                    :files ["/art/r/a"]
                                    :records (mapv (fn [i] (assoc (rec (str "g" i) "/art/r/gone" "s" "l")
                                                                  :key (str "r/gone" i)))
                                                   (range n))
                                    :file-shas {} :doubt no-doubt})]
        (is (= core/max-reply-paths (count (:symlink-skipped e))))
        (is (= n (:symlink-skipped-count e)))
        (is (= core/max-reply-paths (count (:scan-errors e))))
        (is (= n (:scan-errors-count e)))
        (is (= 0 (:missing-records-count g)))
        (is (= core/max-reply-paths (count (:missing-records g2))))
        (is (= n (:missing-records-count g2)))))))

(deftest n7-1-a-lane-changed-during-the-scan-makes-it-suspect
  (let [doubt {:filtered? false :unparsed 0 :lane-changed? true}
        r     (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} doubt)]
    (is (some #{:lane-changed-during-scan} (:suspect-reasons r)))
    (is (true? (:store-suspect? r)))
    (is (= [] (:debris r)))
    (is (= ["/r/b"] (:unverified r)) "unnamed files are unverified, never debris")
    (is (not-any? #{:lane-changed-during-scan}
                  (:suspect-reasons
                   (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s1" "l")] {"/r/a" "s1"} no-doubt))))))

(deftest n6-7-every-id-that-shared-a-key-is-named-on-a-drifted-row
  (let [r (rr ["/r/a"] [(rec "1" "/r/a" "s1" "l") (rec "2" "/r/a" "s1" "x")] {"/r/a" "s2"} no-doubt)]
    (is (= [["1" "2"]] (mapv :ids (:drifted r))))
    (is (= [{:path "/r/a" :ids ["1" "2"] :expected "s1" :actual "s2"}] (:drifted r)))))

(deftest contracts-hold-for-generated-calls
  (testing "reap-report under its m/=> schema"
    (is (m/validate [:map [:keep [:vector :string]] [:debris [:vector :string]] [:store-suspect? :boolean]]
                    (rr ["/r/a" "/r/b"] [(rec "1" "/r/a" "s" "l")] {"/r/a" "s"} no-doubt))))
  (testing "the Stat schema generates stats check-path answers for"
    (doseq [s (mg/sample core/Stat {:size 5 :seed 1})]
      (is (map? (core/check-path "/p" "l" "/p/.hive/artifacts/l/a" s))))))
