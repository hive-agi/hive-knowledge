;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.verbs-test
  "The artifact verbs against stub ports (stubs ns). Nothing is redefined, and
   the schema is injected, so no unreleased hive-spi is needed."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.artifacts.addon :as addon]
            [hive-knowledge.artifacts.core :as core]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-knowledge.artifacts.stubs :as s :refer [lane-dir sha-a sha-b ctx]]
            [hive-knowledge.artifacts.verbs :as verbs]
            [hive-spi.memory.ports :as ports]))

(def p {:path (str lane-dir "/run.log") :lane "lane-a" :kind "log"})

(deftest register-writes-a-typed-record-with-explicit-duration
  (let [edges (atom [])
        c (ctx {(:path p) {:sha sha-a :bytes 42}} {:edges edges})
        r (verbs/register c (assoc p :card "card-1"))
        written (first @(:added (:store c)))]
    (is (= :registered (:status r)))
    (is (= "artifact" (:type written)))
    (is (= "medium" (:duration written)))
    (is (= ["lane:lane-a" "kind:log" (str "sha:" (subs sha-a 0 12)) "card:card-1"] (:tags written)))
    (is (not (str/includes? (:content written) "file bytes")) "content is the record, never file bytes")
    (is (= [[(:id r) "card-1" :relates "produced-by"]] @edges))
    (is (true? (:linked? r)))))

(deftest register-reports-the-reason-a-kg-edge-failed
  (let [c (assoc (ctx {(:path p) {:sha sha-a}}) :link! (fn [& _] (throw (ex-info "boom" {}))))
        r (verbs/register c (assoc p :card "c1"))]
    (is (= :registered (:status r)))
    (is (false? (:linked? r)))
    (is (str/includes? (:link-error r) "boom"))))

(deftest register-twice-answers-the-existing-record
  (let [c (ctx {(:path p) {:sha sha-a}})
        a (verbs/register c p)
        b (verbs/register c p)]
    (is (= :registered (:status a)))
    (is (= :exists (:status b)))
    (is (= (:id a) (:id b)))
    (is (= 1 (count @(:added (:store c)))))))

(deftest register-is-idempotent-past-a-capped-store-page
  (testing "the store cannot say whether its page was complete: refuse, never duplicate"
    (let [c (ctx {(:path p) {:sha sha-a}} {:store-opts {:cap verbs/page-size}})]
      (dotimes [i (+ verbs/page-size 3)] (s/put-entry! (:store c) "lane-a" (str lane-dir "/o" i) sha-b))
      (let [r (verbs/register c p)]
        (is (= :store-incomplete (:status r)))
        (is (= (+ verbs/page-size 3) (count @(:entries (:store c)))) "nothing written")))))

(deftest register-refuses-each-bad-path-with-a-fix
  (let [c (ctx {"/proj/.artifacts/x/a.log" {:sha sha-a}
                "/elsewhere/a.log" {:sha sha-a}
                "/proj/.hive/artifacts/lane-b/f.png" {:sha sha-a}
                (str lane-dir "/link.log") {:sha sha-a :symlink? true}})]
    (doseq [[path why] [["/proj/.artifacts/x/a.log" :outside-artifacts-root]
                        ["/elsewhere/a.log" :outside-artifacts-root]
                        [(str lane-dir "/../../x.log") :outside-artifacts-root]
                        ["/proj/.hive/artifacts/lane-b/f.png" :lane-dir-mismatch]
                        [(str lane-dir "/nope.log") :file-missing]
                        [(str lane-dir "/link.log") :symlink]
                        ["relative/a.log" :path-not-absolute]]]
      (let [r (verbs/register c (assoc p :path path))]
        (is (= :refused (:status r)) path)
        (is (= why (:why r)) path)
        (is (seq (:fix r)))))
    (is (empty? @(:added (:store c))))))

(deftest register-validates-ids-kind-duration
  (let [c (ctx {(:path p) {:sha sha-a}})]
    (doseq [bad [nil "" "." ".." "a/b" "../x"]]
      (is (#{:invalid :refused} (:status (verbs/register c (assoc p :lane bad)))) (pr-str bad)))
    (is (= :refused (:status (verbs/register c (assoc p :card "../etc")))))
    (is (= :invalid (:status (verbs/register c (assoc p :kind "mood")))))
    (is (= :invalid (:status (verbs/register c (assoc p :duration "forever")))))
    (is (empty? @(:added (:store c))))))

(deftest n6-7-register-checks-run-against-the-id-grammar
  (testing "a bad run id is refused with the id refusal and nothing is written"
    (doseq [bad ["." ".." "a/b" "../x" "-x" "a b" "a\nb" (apply str (repeat 129 "a"))]]
      (let [c (ctx {(:path p) {:sha sha-a}})
            r (verbs/register c (assoc p :run bad))]
        (is (= :refused (:status r)) (pr-str bad))
        (is (= :invalid-id (:why r)) (pr-str bad))
        (is (seq (:fix r)) (pr-str bad))
        (is (empty? @(:added (:store c))) (pr-str bad)))))
  (testing "a good run id, a blank one and none at all register"
    (doseq [ok ["run-2" "r.1_a" "" nil]]
      (let [c (ctx {(:path p) {:sha sha-a}})]
        (is (= :registered (:status (verbs/register c (assoc p :run ok)))) (pr-str ok))))))

(deftest register-refuses-sensitive-files-that-are-not-mode-600
  (let [c (ctx {(:path p) {:sha sha-a :mode "644"}})
        r (verbs/register c (assoc p :sensitive true))]
    (is (= :sensitive-mode (:why r)))
    (is (str/includes? (:fix r) "chmod 600"))
    (is (empty? @(:added (:store c))))
    (is (= :registered (:status (verbs/register (ctx {(:path p) {:sha sha-a :mode "600"}})
                                                (assoc p :sensitive true)))))))

(deftest register-refuses-a-file-that-changes-while-it-is-hashed
  (let [n (atom 0)
        base (ctx {(:path p) {:sha sha-a}})
        fs (reify fsp/IArtifactFs
             (stat [_ path] (assoc (fsp/stat (:fs base) path) :bytes (swap! n inc)))
             (hash-file [_ root path] (fsp/hash-file (:fs base) root path))
             (canonical [_ path] path)
             (find-project-root [_ d] d)
             (project-id [_ _] nil)
             (scan-dir [_ d] (fsp/scan-dir (:fs base) d)))
        r (verbs/register (assoc base :fs fs) p)]
    (is (= :changed-while-hashing (:why r)))))

(deftest register-refuses-a-schema-that-yields-no-lane-tag
  (let [sc (assoc (s/schema-port) :record->tags (constantly []))
        c (ctx {(:path p) {:sha sha-a}} {:schema sc})]
    (is (= :schema-partial (:why (verbs/register c p))))
    (is (empty? @(:added (:store c))))))

(deftest every-verb-says-schema-absent-without-the-schema
  (let [c (ctx {(:path p) {:sha sha-a}} {:schema (s/schema-port false)})]
    (doseq [[f params] [[verbs/register p] [verbs/list-lane {:lane "lane-a"}]
                        [verbs/verify {:lane "lane-a"}] [verbs/reap {:lane "lane-a"}]]]
      (is (= :schema-absent (:status (f c params)))))))

(deftest no-project-root-refuses
  (let [c (ctx {} {:root-dir nil})]
    (doseq [[f params] [[verbs/register p] [verbs/list-lane {:lane "lane-a"}]
                        [verbs/verify {:lane "lane-a"}] [verbs/reap {:lane "lane-a"}]]]
      (is (= :no-project-root (:why (f c params)))))))

(deftest list-flags-present-and-misfiled
  (let [c (ctx {(:path p) {:sha sha-a} (str lane-dir "/b.log") {:sha sha-b}})]
    (verbs/register c p)
    (verbs/register c (assoc p :path (str lane-dir "/b.log")))
    (s/put-entry! (:store c) "lane-a" "/elsewhere/x" sha-b)
    (swap! (:files (:fs c)) dissoc (str lane-dir "/b.log"))
    (let [r (verbs/list-lane c {:lane "lane-a"})
          by (into {} (map (juxt :path identity)) (:rows r))]
      (is (= 3 (:count r)))
      (is (true? (:present? (by (:path p)))))
      (is (false? (:present? (by (str lane-dir "/b.log")))))
      (is (true? (:misfiled? (by "/elsewhere/x"))))
      (is (false? (:misfiled? (by (:path p))))))
    (is (= :invalid (:status (verbs/list-lane c {}))))))

(deftest list-matches-the-lane-tag-exactly
  (let [c (ctx {} {:store-opts {:substring? true}})]
    (s/put-entry! (:store c) "lane-a" (str lane-dir "/a") sha-a)
    (s/put-entry! (:store c) "lane-a-2" "/proj/.hive/artifacts/lane-a-2/a" sha-a)
    (s/put-entry! (:store c) "lane-a-old" "/proj/.hive/artifacts/lane-a-old/a" sha-a)
    (is (= 1 (:count (verbs/list-lane c {:lane "lane-a"}))))))

(deftest verify-answers-ok-drifted-missing-unreadable-and-writes-nothing
  (let [pb (str lane-dir "/b.log") pc (str lane-dir "/c.log") pd (str lane-dir "/d.log")
        c (ctx {(:path p) {:sha sha-a} pb {:sha sha-a} pc {:sha sha-a} pd {:sha sha-a}})]
    (doseq [x [(:path p) pb pc pd]] (verbs/register c (assoc p :path x)))
    (swap! (:files (:fs c)) assoc-in [pb :sha] sha-b)
    (swap! (:files (:fs c)) dissoc pc)
    (swap! (:files (:fs c)) assoc-in [pd :sha] nil)
    (let [before (count @(:entries (:store c)))
          r (verbs/verify c {:lane "lane-a"})
          by (into {} (map (juxt :path :status)) (:rows r))]
      (is (= {(:path p) :ok pb :drifted pc :missing pd :unreadable} by))
      (is (= before (count @(:entries (:store c))))))))

;; ---------------------------------------------------------------- reap

(deftest the-fs-port-has-no-delete-operation
  (let [methods (set (map name (keys (:sigs fsp/IArtifactFs))))]
    (is (= #{"stat" "hash-file" "canonical" "find-project-root" "project-id" "scan-dir"} methods))
    (is (not-any? #(re-find #"delete|remove|move|write|unlink|truncate" %) methods))))

(deftest reap-is-report-only-and-has-no-execute
  (let [live (:path p) junk (str lane-dir "/junk.tmp")
        c (ctx {live {:sha sha-a} junk {:sha sha-b}})]
    (verbs/register c p)
    (let [r (verbs/reap c {:lane "lane-a"})
          r2 (verbs/reap c {:lane "lane-a" :execute true :root "/"})]
      (is (= :report (:status r)))
      (is (= [junk] (:debris r)))
      (is (= 1 (:keep r)))
      (is (= r r2) "execute= and root= do nothing"))
    (is (contains? @(:files (:fs c)) junk) "still there")
    (is (not-any? #(contains? (get-in addon/contribution ["artifact" :params]) %) ["execute" "root"]))))

(deftest reap-refuses-bad-lane-ids-before-any-path-is-built
  (let [c (ctx {"/proj/.hive/artifacts/x/a" {:sha sha-a}})]
    (doseq [bad ["." ".." "" "a/b" "../src" "/proj/.hive/artifacts"]]
      (is (#{:refused :invalid} (:status (verbs/reap c {:lane bad}))) (pr-str bad)))))

(deftest hazard-a-live-record-in-another-lane-dir-is-not-debris
  (testing "registered under lane x but stored in directory y: reaping y keeps it"
    (let [f "/proj/.hive/artifacts/y/f.png"
          c (ctx {f {:sha sha-a}})]
      (s/put-entry! (:store c) "x" f sha-a)
      (let [r (verbs/reap c {:lane "y"})]
        (is (= [] (:debris r)))
        (is (= 1 (:keep r))))))
  (testing "a record with no matching lane at all but a sha tag keeps the file"
    (let [f "/proj/.hive/artifacts/y/g.png"
          c (ctx {f {:sha sha-a} "/proj/.hive/artifacts/y/h.png" {:sha sha-b}})]
      (s/put-entry! (:store c) "x" f sha-a)
      (s/put-entry! (:store c) "y" "/proj/.hive/artifacts/y/h.png" sha-b)
      (is (= [] (:debris (verbs/reap c {:lane "y"})))))))

(deftest hazard-more-live-rows-than-one-page
  (testing "with a paged store every page is read: the 7th record keeps its file"
    (let [files (into {} (map (fn [i] [(str lane-dir "/f" i) {:sha sha-a}])) (range 7))
          c (assoc (ctx files) :store (s/paged-store {:page 3}))]
      (doseq [i (range 7)] (s/put-entry! (:store c) "lane-a" (str lane-dir "/f" i) sha-a))
      (let [r (verbs/reap c {:lane "lane-a"})]
        (is (= :report (:status r)))
        (is (= [] (:debris r)))
        (is (= 7 (:keep r))))))
  (testing "a store with no paged read and a full page: refuse, name nothing debris"
    (let [files (into {} (map (fn [i] [(str lane-dir "/f" i) {:sha sha-a}])) (range 3))
          c (ctx files {:store-opts {:cap verbs/page-size}})]
      (doseq [i (range (+ verbs/page-size 5))] (s/put-entry! (:store c) "lane-a" (str lane-dir "/f" i) sha-a))
      (is (= :store-incomplete (:status (verbs/reap c {:lane "lane-a"})))))))

(deftest hazard-substring-lane-matches-do-not-count
  (let [f (str lane-dir "/f") c (ctx {f {:sha sha-a}} {:store-opts {:substring? true}})]
    (s/put-entry! (:store c) "lane-a-2" "/proj/.hive/artifacts/lane-a-2/z" sha-b)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (true? (:store-suspect? r)) "no exact record for a lane that holds a file")
      (is (= [] (:debris r)))
      (is (= [f] (:unverified r))))))

(deftest hazard-an-empty-store-with-files-is-suspect-not-proof
  (let [f1 (str lane-dir "/a") f2 (str lane-dir "/b")
        c (ctx {f1 {:sha sha-a} f2 {:sha sha-b}})
        r (verbs/reap c {:lane "lane-a"})]
    (is (= :report (:status r)))
    (is (true? (:store-suspect? r)))
    (is (= [] (:debris r)))
    (is (= [f1 f2] (:unverified r)))))

(deftest hazard-a-record-in-another-spelling-of-the-path-still-keeps-the-file
  (let [f (str lane-dir "/a")
        c (ctx {f {:sha sha-a} (str lane-dir "/b") {:sha sha-b}})]
    (s/put-entry! (:store c) "lane-a" (str "/proj/.hive/./artifacts//lane-a/../lane-a/a") sha-a)
    (s/put-entry! (:store c) "lane-a" (str lane-dir "/b") sha-b)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= [] (:debris r)))
      (is (= 2 (:keep r))))))

(deftest hazard-a-record-outside-the-lane-dir-is-listed-misfiled
  (let [f (str lane-dir "/a") c (ctx {f {:sha sha-a}})]
    (s/put-entry! (:store c) "lane-a" "/elsewhere/q" sha-b)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= ["/elsewhere/q"] (map :path (:misfiled r))))
      (is (= [] (:debris r)) "no record inside the lane dir: suspect"))))

(deftest hazard-r1-a-store-that-hides-rows-never-yields-debris
  (testing "5 files, 5 records, the store shows 1: the 4 hidden rows' files are :unverified"
    (let [fs (mapv #(str lane-dir "/f" %) (range 5))
          c  (assoc (ctx (into {} (map (fn [f] [f {:sha sha-a}])) fs))
                    :store (s/hiding-store #(= (str lane-dir "/f0") (:artifact/path (edn/read-string (:content %))))))]
      (doseq [f fs] (s/put-entry! (:store c) "lane-a" f sha-a))
      (let [r (verbs/reap c {:lane "lane-a"})]
        (is (= :report (:status r)))
        (is (true? (:store-suspect? r)))
        (is (= [] (:debris r)) "nothing is debris while the store may hide rows")
        (is (= (vec (rest fs)) (:unverified r)))
        (is (= 1 (:keep r)))
        (is (some #{:store-is-decorated :call-scope-enabled} (:suspect-why r))))))
  (testing "a store whose own count differs from the rows read is doubt"
    (let [f (str lane-dir "/a") g (str lane-dir "/b")
          st (reify
               ports/IMemoryStore
               (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
               (query-entries [_ _] [{:id "1" :type "artifact" :tags ["lane:lane-a"]
                                      :content (pr-str {:artifact/path f :artifact/sha256 sha-a :lane/id "lane-a"})}])
               (store-status [_] {:backend "stub"})
               ports/IMemoryStoreCount
               (count-entries [_ _] 2))
          c (assoc (ctx {f {:sha sha-a} g {:sha sha-b}}) :store st)
          r (verbs/reap c {:lane "lane-a"})]
      (is (= [] (:debris r)))
      (is (= [g] (:unverified r)))
      (is (some #{:count-differs-from-rows-read} (:suspect-why r)))))
  (testing "an unreadable artifact row is doubt"
    (let [f (str lane-dir "/a") c (ctx {f {:sha sha-a}})]
      (ports/add-entry! (:store c) {:type "artifact" :content "{:broken" :tags ["lane:zzz"]})
      (let [r (verbs/reap c {:lane "lane-a"})]
        (is (= [] (:debris r)))
        (is (= [f] (:unverified r)))))))

(deftest hazard-r2-an-edited-file-with-a-record-in-another-lane-is-drifted-not-debris
  (let [f "/proj/.hive/artifacts/y/f.log"
        g "/proj/.hive/artifacts/y/other.log"
        c (ctx {f {:sha sha-b} g {:sha sha-b}})
        id-x (s/put-entry! (:store c) "x" f sha-a)] ;; registered with sha-a, edited since
    (s/put-entry! (:store c) "y" g sha-b)
    (let [r (verbs/reap c {:lane "y"})]
      (is (= [] (:debris r)))
      (is (= 1 (:keep r)) "only g is kept; f is drifted")
      (is (= [{:path f :ids [id-x] :expected sha-a :actual sha-b}] (:drifted r))))))

(deftest hazard-r3-register-stamps-project-id-and-expiry
  (let [c (ctx {(:path p) {:sha sha-a}})
        r (verbs/register c (assoc p :duration "short"))
        w (first @(:added (:store c)))]
    (is (= :registered (:status r)))
    (is (= "proj-id" (:project-id w)))
    (is (= "2026-12-07T14:00:00Z" (:expires w))))
  (let [c (ctx {(:path p) {:sha sha-a}})]
    (verbs/register c (assoc p :duration "permanent"))
    (is (not (contains? (first @(:added (:store c))) :expires)) "permanent never expires")))

(deftest a-failed-store-read-is-not-an-empty-lane
  (let [bad (reify ports/IMemoryStore
              (add-entry! [_ _] "x") (get-entry [_ _] nil)
              (update-entry! [_ _ _] nil)
              (query-entries [_ _] {:success? false :error :circuit-open}))
        c (assoc (ctx {(str lane-dir "/a") {:sha sha-a}}) :store bad)]
    (is (= :store-unavailable (:status (verbs/list-lane c {:lane "lane-a"}))))
    (is (= :store-unavailable (:status (verbs/verify c {:lane "lane-a"}))))
    (is (= :store-unavailable (:status (verbs/reap c {:lane "lane-a"}))))))

(deftest subdomain-handlers-reach-the-verbs-through-the-command-tree
  (let [c (ctx {(:path p) {:sha sha-a}})
        tree (addon/handlers (constantly c))
        call (fn [verb params] (edn/read-string (:text ((get tree verb) params))))]
    (is (= #{:register :list :verify :reap} (set (keys tree))))
    (is (= :registered (:status (call :register p))))
    (is (= 1 (:count (call :list {:lane "lane-a"}))))
    (is (= :report (:status (call :reap {:lane "lane-a"}))))
    (testing "no store configured"
      (let [none (addon/handlers (constantly (assoc c :store nil)))]
        (is (= :no-store (:status (edn/read-string (:text ((:list none) {:lane "x"}))))))))))

;; ---------------------------------------------------------------- V1: path safety

(def ^:private ok-path (str lane-dir "/ok.log"))

(def ^:private refused-paths
  "[record path, in-root file spec or nil, the status it must answer]"
  [["/dev/zero" nil :outside-root]
   ["/etc/passwd" nil :outside-root]
   [(str lane-dir "/../../../etc/passwd") nil :outside-root]
   ["/proj/.artifacts/old/a.log" nil :outside-root]
   ["relative/a.log" nil :unparsed]
   ["~/a.log" nil :unparsed]
   [nil nil :unparsed]
   ["" nil :unparsed]
   [(str lane-dir "/dir") {:dir? true} :not-regular-file]
   [(str lane-dir "/fifo") {:device? true} :not-regular-file]
   [(str lane-dir "/link") {:symlink? true :sha sha-a} :symlink]
   [(str lane-dir "/escape") {:real-path "/home/u/.ssh/id_ed25519" :sha sha-a} :outside-root]
   [(str lane-dir "/big") {:bytes (inc core/max-bytes) :sha sha-a} :too-large]])

(defn- path-hazard-ctx
  "A ctx whose store holds one good record and one record per refused path;
   returns [ctx ids] with ids in refused-paths order."
  []
  (let [files (into {ok-path {:sha sha-a}}
                    (keep (fn [[path spec _]] (when spec [path spec])))
                    refused-paths)
        c     (ctx files)]
    (s/put-entry! (:store c) "lane-a" ok-path sha-a)
    [c (mapv (fn [[path _ _]] (s/put-entry! (:store c) "lane-a" path sha-a)) refused-paths)]))

(defn- no-outside-calls? [c]
  (every? #(str/starts-with? (str (second %)) "/proj/.hive/artifacts/") (s/fs-calls c)))

(deftest v1-verify-never-reads-a-path-the-record-names-outside-the-artifacts-root
  (let [[c ids] (path-hazard-ctx)
        r  (verbs/verify c {:lane "lane-a"})
        by (into {} (map (juxt :id :status)) (:rows r))]
    (is (= :ok (:status r)))
    (doseq [[id [path _ why]] (map vector ids refused-paths)]
      (is (= why (by id)) (pr-str path)))
    (is (= :ok (by (:id (first (filter #(= ok-path (:path %)) (:rows r)))))))
    (is (= [[:sha256 ok-path]] (filter #(= :sha256 (first %)) (s/fs-calls c)))
        "the one good file is the only file ever hashed")
    (is (no-outside-calls? c) "no path outside the artifacts root reached the fs port")
    (is (= {:ok 1 :outside-root 5 :unparsed 4 :not-regular-file 2 :symlink 1 :too-large 1}
           (select-keys (:summary r) [:ok :outside-root :unparsed :not-regular-file :symlink :too-large])))))

(deftest v1-list-never-stats-a-path-outside-the-artifacts-root
  (let [[c ids] (path-hazard-ctx)
        r  (verbs/list-lane c {:lane "lane-a"})
        by (into {} (map (juxt :id identity)) (:rows r))]
    (doseq [[id [path _ why]] (map vector ids refused-paths)]
      (is (= why (:path-status (by id))) (pr-str path))
      (is (nil? (:present? (by id))) (str "never looked at: " (pr-str path))))
    (is (true? (:present? (first (filter #(= ok-path (:path %)) (:rows r))))))
    (is (empty? (filter #(= :sha256 (first %)) (s/fs-calls c))) "list never hashes")
    (is (no-outside-calls? c))))

(deftest v1-reap-never-hands-an-outside-record-path-to-the-fs
  (let [c (ctx {ok-path {:sha sha-a}})]
    (s/put-entry! (:store c) "lane-a" ok-path sha-a)
    (s/put-entry! (:store c) "lane-b" "/etc/shadow" sha-b)
    (s/put-entry! (:store c) "lane-b" "/dev/zero" sha-b)
    (s/put-entry! (:store c) "lane-b" "relative/x" sha-b)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= :report (:status r)))
      (is (true? (:store-suspect? r)) "a row without a usable path is doubt")
      (is (= [] (:debris r))))
    (is (every? #(not (#{"/etc/shadow" "/dev/zero" "relative/x"} (second %))) (s/fs-calls c)))
    (is (not-any? #(= :canonical (first %)) (filter #(not (str/starts-with? (str (second %)) "/proj/.hive/artifacts/")) (s/fs-calls c))))))

;; ---------------------------------------------------------------- V2: completeness is positive

(deftest v2-a-silently-clamping-store-never-yields-debris
  (testing "150 records, the store answers 100 without a word, no paging, no count"
    (let [c   (assoc (ctx {}) :store (s/clamping-store {:cap 100}))
          f7  (str lane-dir "/r7") f140 (str lane-dir "/r140") junk (str lane-dir "/junk.tmp")]
      (swap! (:files (:fs c)) assoc f7 {:sha sha-a} f140 {:sha sha-a} junk {:sha sha-b})
      (dotimes [i 150] (s/put-entry! (:store c) "lane-a" (str lane-dir "/r" i) sha-a))
      (let [r (verbs/reap c {:lane "lane-a"})]
        (is (= :report (:status r)))
        (is (true? (:store-suspect? r)))
        (is (= [] (:debris r)) "a count below the limit is not proof")
        (is (= [junk f140] (:unverified r)) "f140's record was clamped away, so it is unverified")
        (is (some #{:no-completeness-proof} (:suspect-why r))))))
  (testing "the same store with a true count is a positive claim again"
    (let [c (ctx {(str lane-dir "/a") {:sha sha-a} (str lane-dir "/junk") {:sha sha-b}})]
      (s/put-entry! (:store c) "lane-a" (str lane-dir "/a") sha-a)
      (is (= [(str lane-dir "/junk")] (:debris (verbs/reap c {:lane "lane-a"}))))))
  (testing "a count that disagrees with the rows read withdraws the claim"
    (let [f (str lane-dir "/a") g (str lane-dir "/b")
          st (reify
               ports/IMemoryStore
               (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
               (query-entries [_ _] [{:id "1" :type "artifact"
                                      :content (pr-str {:artifact/path f :artifact/sha256 sha-a :lane/id "lane-a"})}])
               (store-status [_] {:backend "stub"})
               ports/IMemoryStoreCount
               (count-entries [_ _] 1000))
          r (verbs/reap (assoc (ctx {f {:sha sha-a} g {:sha sha-b}}) :store st) {:lane "lane-a"})]
      (is (= [] (:debris r)))
      (is (= [g] (:unverified r))))))

(deftest v2-a-paged-walk-to-a-confirmed-end-is-positive
  (let [f (str lane-dir "/a") junk (str lane-dir "/junk")
        c (assoc (ctx {f {:sha sha-a} junk {:sha sha-b}}) :store (s/paged-store {:page 3}))]
    (dotimes [i 7] (s/put-entry! (:store c) "lane-b" (str "/proj/.hive/artifacts/lane-b/x" i) sha-a))
    (s/put-entry! (:store c) "lane-a" f sha-a)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (false? (:store-suspect? r)))
      (is (= [junk] (:debris r))))))

(deftest v5-a-store-status-with-odd-keys-is-doubt-never-a-crash
  (let [f (str lane-dir "/a") g (str lane-dir "/b")
        st (reify
             ports/IMemoryStore
             (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
             (query-entries [_ _] [{:id "1" :type "artifact"
                                    :content (pr-str {:artifact/path f :artifact/sha256 sha-a :lane/id "lane-a"})}])
             (store-status [_] {42 nil {:k 1} nil "entry-count" nil}))
        r (verbs/reap (assoc (ctx {f {:sha sha-a} g {:sha sha-b}}) :store st) {:lane "lane-a"})]
    (is (= :report (:status r)))
    (is (= [] (:debris r)))
    (is (some #{:status-counts-blanked} (:suspect-why r)))))

;; ---------------------------------------------------------------- V4: register race

(deftest v4-register-refuses-a-file-swapped-for-a-link-while-it-is-hashed
  (let [n    (atom 0)
        base (ctx {(:path p) {:sha sha-a}})
        fs (reify fsp/IArtifactFs
             (stat [_ path] (let [s (fsp/stat (:fs base) path)]
                              (if (> (swap! n inc) 2) (assoc s :symlink? true :regular? false) s)))
             (hash-file [_ root path] (fsp/hash-file (:fs base) root path))
             (canonical [_ path] path)
             (find-project-root [_ d] d)
             (project-id [_ _] nil)
             (scan-dir [_ d] (fsp/scan-dir (:fs base) d)))
        r (verbs/register (assoc base :fs fs) p)]
    (is (= :changed-while-hashing (:why r)))
    (is (empty? @(:added (:store base))))))

;; ---------------------------------------------------------------- F3: completeness cannot be forged

(defn- filtering-wrapper
  "A store wrapper that is NOT a decorator by the SPI's own test, answers a
   plain status and no count port, and hides every row but the ones VISIBLE?
   lets through: it claims a clean, confirmed-end walk."
  [inner visible?]
  (reify
    ports/IMemoryStore
    (add-entry! [_ e] (ports/add-entry! inner e))
    (get-entry [_ id] (ports/get-entry inner id))
    (update-entry! [_ _ _] nil)
    (query-entries [_ _] (throw (ex-info "the verbs must page" {})))
    (store-status [_] {:backend "stub"})
    ports/IMemoryStorePage
    (query-page [_ o] (update (ports/query-page inner o) :rows #(filterv visible? %)))))

(deftest f3-a-filtering-wrapper-that-claims-completeness-yields-store-suspect-never-debris
  (let [hidden (str lane-dir "/hidden") shown (str lane-dir "/shown") junk (str lane-dir "/junk")
        inner  (s/paged-store {:page 50})
        c      (assoc (ctx {hidden {:sha sha-a} shown {:sha sha-a} junk {:sha sha-b}})
                      :store (filtering-wrapper inner #(= shown (:artifact/path (edn/read-string (:content %))))))]
    (s/put-entry! inner "lane-a" hidden sha-a)
    (s/put-entry! inner "lane-a" shown sha-a)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= :report (:status r)))
      (is (true? (:store-suspect? r)))
      (is (= [] (:debris r)) "a wrapper's clean walk is no proof: nothing is debris")
      (is (= [hidden junk] (:unverified r)) "the file whose record was filtered out is unverified, not debris")
      (is (some #{:store-not-trusted} (:suspect-why r)))))
  (testing "the same store, trusted as a concrete adapter, is a positive claim: only the unnamed file is debris"
    (let [shown (str lane-dir "/shown") junk (str lane-dir "/junk")
          st (s/paged-store {:page 50})
          c  (assoc (ctx {shown {:sha sha-a} junk {:sha sha-b}}) :store st)]
      (s/put-entry! st "lane-a" shown sha-a)
      (is (= [junk] (:debris (verbs/reap c {:lane "lane-a"}))))))
  (testing "no trust test in the ctx at all: an unknown store type is never complete"
    (let [shown (str lane-dir "/shown") junk (str lane-dir "/junk")
          st (s/paged-store {:page 50})
          c  (dissoc (assoc (ctx {shown {:sha sha-a} junk {:sha sha-b}}) :store st) :trusted-store?)]
      (s/put-entry! st "lane-a" shown sha-a)
      (let [r (verbs/reap c {:lane "lane-a"})]
        (is (= [] (:debris r)))
        (is (= [junk] (:unverified r)))))))

(deftest f3-the-live-trust-test-names-concrete-adapters-only
  (is (false? (verbs/live-trusted-store? nil)))
  (is (false? (verbs/live-trusted-store? (s/hiding-store (constantly true)))) "a decorator")
  (is (false? (verbs/live-trusted-store? (filtering-wrapper (s/paged-store) (constantly true)))))
  (is (false? (verbs/live-trusted-store? (s/store))) "an unknown type"))

(defn- store-of-class
  "A bare instance of a class named CLASS-NAME, for the trust test only:
   hive-milvus is not on this classpath, so its name gets a stand-in class."
  [class-name]
  (let [cl (clojure.lang.DynamicClassLoader.)
        w  (clojure.asm.ClassWriter. 0)
        internal (.replace ^String class-name "." "/")]
    (.visit w clojure.asm.Opcodes/V1_8 clojure.asm.Opcodes/ACC_PUBLIC internal nil "java/lang/Object" nil)
    (let [mv (.visitMethod w clojure.asm.Opcodes/ACC_PUBLIC "<init>" "()V" nil nil)]
      (.visitCode mv)
      (.visitVarInsn mv clojure.asm.Opcodes/ALOAD 0)
      (.visitMethodInsn mv clojure.asm.Opcodes/INVOKESPECIAL "java/lang/Object" "<init>" "()V" false)
      (.visitInsn mv clojure.asm.Opcodes/RETURN)
      (.visitMaxs mv 1 1)
      (.visitEnd mv))
    (.visitEnd w)
    (.newInstance (.getConstructor (.defineClass cl class-name (.toByteArray w) nil) (make-array Class 0))
                  (object-array 0))))

(deftest b6-2-a-bounded-read-store-is-never-trusted
  (is (contains? verbs/bounded-read-store-classes "hive_milvus.store.MilvusMemoryStore"))
  (is (false? (verbs/live-trusted-store? (store-of-class "hive_milvus.store.MilvusMemoryStore")))
      "Milvus reads at bounded staleness")
  (is (true? (verbs/live-trusted-store? ((requiring-resolve 'hive-qdrant.store/map->QdrantMemoryStore) {})))
      "the Qdrant adapter stays trusted"))

(defn- stale-store
  "A paged store with a count that, like a read at bounded staleness, hides
   every row written in the last LAG-MS from BOTH its page read and its count:
   the two agree, and both miss the fresh row."
  [lag-ms]
  (let [inner  (s/paged-store {:page 50})
        born   (atom {})
        fresh? (fn [e] (> (get @born (:id e) 0) (- (System/currentTimeMillis) lag-ms)))
        rows   (fn [o] (filterv (complement fresh?)
                                (:rows (ports/query-page inner (assoc o :limit 100000 :cursor nil)))))]
    (reify
      ports/IMemoryStore
      (add-entry! [_ e] (let [id (ports/add-entry! inner e)] (swap! born assoc id (System/currentTimeMillis)) id))
      (get-entry [_ id] (ports/get-entry inner id))
      (update-entry! [_ _ _] nil)
      (query-entries [_ _] (throw (ex-info "the verbs must page" {})))
      (store-status [_] {:backend "stub"})
      ports/IMemoryStorePage
      (query-page [_ o] {:rows (rows o) :next-cursor nil})
      ports/IMemoryStoreCount
      (count-entries [_ o] (count (rows o))))))

(deftest b6-2-a-file-registered-just-before-reap-on-a-bounded-read-store-is-never-debris
  (let [old (str lane-dir "/old") fresh (str lane-dir "/fresh")
        st  (stale-store 500)
        c   (assoc (ctx {old {:sha sha-a} fresh {:sha sha-b}}) :store st
                   :trusted-store? (constantly :bounded-read))]
    (s/put-entry! st "lane-a" old sha-a)
    (Thread/sleep 600)
    (s/put-entry! st "lane-a" fresh sha-b)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= :report (:status r)))
      (is (= [] (:debris r)) "the fresh file is never debris")
      (is (= [fresh] (:unverified r)))
      (is (some #{:store-read-bounded} (:suspect-why r)))
      (is (not-any? #{:store-not-trusted} (:suspect-why r)) "a reason of its own"))
    (testing "the same store trusted outright shows the hazard the bounded mark closes"
      (is (= [fresh] (:debris (verbs/reap (assoc c :trusted-store? (constantly true)) {:lane "lane-a"})))))))

(deftest f3-a-paged-store-whose-count-disagrees-is-not-complete
  (let [f (str lane-dir "/a") g (str lane-dir "/b")
        inner (s/paged-store {:page 50})
        st (reify
             ports/IMemoryStore
             (add-entry! [_ e] (ports/add-entry! inner e)) (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
             (query-entries [_ _] (throw (ex-info "page" {})))
             (store-status [_] {:backend "stub"})
             ports/IMemoryStorePage
             (query-page [_ o] (ports/query-page inner o))
             ports/IMemoryStoreCount
             (count-entries [_ _] 5))
        c (assoc (ctx {f {:sha sha-a} g {:sha sha-b}}) :store st :trusted-store? (constantly true))]
    (s/put-entry! inner "lane-a" f sha-a)
    (let [r (verbs/reap c {:lane "lane-a"})]
      (is (= [] (:debris r)))
      (is (= [g] (:unverified r))))))

(deftest f3-a-walk-that-throws-or-never-ends-is-not-a-verdict
  (let [boom (reify ports/IMemoryStore
               (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
               (query-entries [_ _] [])
               (store-status [_] {})
               ports/IMemoryStorePage
               (query-page [_ _] (throw (ex-info "mid-walk" {}))))
        endless (reify ports/IMemoryStore
                  (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
                  (query-entries [_ _] [])
                  (store-status [_] {})
                  ports/IMemoryStorePage
                  (query-page [_ {:keys [cursor]}] {:rows [] :next-cursor (inc (or cursor 0))}))
        malformed (reify ports/IMemoryStore
                    (add-entry! [_ _] "x") (get-entry [_ _] nil) (update-entry! [_ _ _] nil)
                    (query-entries [_ _] [])
                    (store-status [_] {})
                    ports/IMemoryStorePage
                    (query-page [_ _] {:rows :nope}))]
    (is (thrown? Exception (verbs/reap (assoc (ctx {}) :store boom) {:lane "lane-a"})) "a throw never becomes a verdict")
    (is (= :store-incomplete (:status (verbs/reap (assoc (ctx {}) :store endless) {:lane "lane-a"}))))
    (is (= :store-unavailable (:status (verbs/reap (assoc (ctx {}) :store malformed) {:lane "lane-a"}))))))
