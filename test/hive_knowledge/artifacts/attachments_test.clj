;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.attachments-test
  "[KANBAN-IMAGES] attachment records: schema conformance, the owned
   content-addressed copy, and an attach/list/detach round trip, all on an
   isolated temp project root. Ports are passed in; nothing is redefined."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.artifacts.attachments :as att]
            [malli.core :as m])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.security MessageDigest)))

(def ^:dynamic *root* nil)

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (let [dir (.toFile (Files/createTempDirectory "kimg-" (make-array FileAttribute 0)))]
      (try (binding [*root* (.getCanonicalPath dir)] (t))
           (finally (delete-tree! dir))))))

(def ^:private png-bytes
  (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 0x0d 0x0a 0x1a 0x0a 1 2 3 4 5])))

(defn- write-file! [name ^bytes bs]
  (let [f (io/file *root* "incoming" name)]
    (io/make-parents f)
    (with-open [o (io/output-stream f)] (.write o bs))
    (.getPath f)))

(defn- sha-hex [^bytes bs]
  (apply str (map #(format "%02x" (bit-and % 0xff))
                  (.digest (MessageDigest/getInstance "SHA-256") bs))))

(defn- store [path & {:as o}]
  (att/store-image! (merge {:project-root *root* :image-path path
                            :now-iso (constantly "2026-12-17T00:00:00Z")}
                           o)))

(deftest the-record-schema
  (let [rec {:sha256 (apply str (repeat 64 "a")) :mime "image/png" :name "a.png"
             :path "/p/.hive/artifacts/kanban-images/aa" :caption nil :role "context"
             :added-by nil :added-at "2026-12-17T00:00:00Z"}]
    (is (att/valid-record? rec))
    (is (att/valid-record? (assoc rec :role "evidence" :evidence-sha "84b5fc5")))
    (is (not (att/valid-record? (assoc rec :role "decoration"))) "role is closed")
    (is (not (att/valid-record? (assoc rec :sha256 "abc"))) "sha256 is 64 hex")
    (is (not (att/valid-record? (assoc rec :bytes "iVBOR"))) "no bytes in a record")))

(deftest store-copies-into-the-owned-content-addressed-lane
  (let [src (write-file! "shot.png" png-bytes)
        {:keys [ok artifact] :as r} (store src :caption "the bug" :role "evidence"
                                           :added-by "ling-1" :evidence-sha "84b5fc5")]
    (is (m/validate att/StoreAnswer r))
    (is (att/valid-record? ok))
    (is (= (sha-hex png-bytes) (:sha256 ok)))
    (is (= (str *root* "/.hive/artifacts/kanban-images/" (sha-hex png-bytes)) (:path ok)))
    (is (= (seq png-bytes) (seq (Files/readAllBytes (.toPath (io/file (:path ok)))))))
    (is (= {:mime "image/png" :name "shot.png" :caption "the bug" :role "evidence"
            :added-by "ling-1" :added-at "2026-12-17T00:00:00Z" :evidence-sha "84b5fc5"}
           (dissoc ok :sha256 :path)))
    (is (= :not-registered (:status artifact)) "no register port: the copy stands, the answer says so")
    (testing "the copy outlives the user's file"
      (io/delete-file src)
      (is (.exists (io/file (:path ok)))))))

(deftest the-register-port-sees-the-owned-copy
  (let [seen (atom nil)
        r    (store (write-file! "a.png" png-bytes) :card-id "20261211164053-171d4df3"
                    :register! (fn [p] (reset! seen p) {:status :registered :id "m1"}))]
    (is (= {:status :registered :id "m1"} (:artifact r)))
    (is (= {:path (get-in r [:ok :path]) :lane "kanban-images" :kind "screenshot"
            :card "20261211164053-171d4df3" :duration "permanent"}
           @seen)))
  (testing "a throwing port does not lose the copy"
    (let [r (store (write-file! "b.png" png-bytes) :register! (fn [_] (throw (ex-info "store down" {}))))]
      (is (:ok r))
      (is (= :register-failed (get-in r [:artifact :status]))))))

(deftest the-same-image-twice-is-one-file
  (let [a (store (write-file! "a.png" png-bytes))
        b (store (write-file! "b.png" png-bytes))]
    (is (= (get-in a [:ok :path]) (get-in b [:ok :path])))
    (is (= 1 (count (remove #(.startsWith (.getName ^java.io.File %) ".")
                            (.listFiles (io/file *root* ".hive/artifacts/kanban-images"))))))))

(deftest refusals-name-the-fix
  (is (= :no-project-root (:error (att/store-image! {:project-root nil :image-path "/x.png"}))))
  (is (= :path-missing (:error (store nil))))
  (is (= :path-not-absolute (:error (store "rel/x.png"))))
  (is (= :invalid-file (:error (store (str *root* "/nope.png")))))
  (is (= :invalid-role (:error (store (write-file! "a.png" png-bytes) :role "decoration"))))
  (is (= :invalid-size (:error (store (write-file! "empty.png" (byte-array 0))))))
  (is (= :not-an-image (:error (store (write-file! "notes.txt" (.getBytes "hello"))))))
  (testing "a symbolic link is refused"
    (let [target (write-file! "real.png" png-bytes)
          link   (io/file *root* "incoming" "link.png")]
      (Files/createSymbolicLink (.toPath link) (.toPath (io/file target)) (make-array FileAttribute 0))
      (is (= :invalid-file (:error (store (.getPath link))))))))

(deftest attach-list-detach-round-trip
  (let [one  (:ok (store (write-file! "one.png" png-bytes) :caption "first"))
        two  (:ok (store (write-file! "two.png" (byte-array (concat png-bytes [9 9]))) :role "evidence"))
        card {:title "T" :attachments []}
        card (update card :attachments att/add-attachment one)
        card (update card :attachments att/add-attachment two)]
    (testing "list"
      (is (= [one two] (att/attachments-of card)))
      (is (every? #(m/validate att/Listing %) (att/listing (:attachments card))))
      (is (= [{:sha256 (:sha256 one) :path (:path one) :caption "first" :role "context"
               :name "one.png" :mime "image/png"}
              {:sha256 (:sha256 two) :path (:path two) :role "evidence"
               :name "two.png" :mime "image/png"}]
             (att/listing (:attachments card)))))
    (testing "a JSON-roundtripped card reads the same records"
      (is (= [one two] (att/attachments-of {"attachments" [(update-keys one name) (update-keys two name)]}))))
    (testing "attaching the same image again updates it in place"
      (let [again (att/add-attachment (:attachments card) (assoc one :caption "renamed"))]
        (is (= 2 (count again)))
        (is (= "renamed" (:caption (first again))))))
    (testing "detach by full sha or an 8+ char prefix"
      (is (= [two] (att/remove-attachment (:attachments card) (:sha256 one))))
      (is (= [one] (att/remove-attachment (:attachments card) (subs (:sha256 two) 0 8))))
      (is (= [one two] (att/remove-attachment (:attachments card) (subs (:sha256 two) 0 4)))
          "a short prefix detaches nothing")
      (is (= [one two] (att/remove-attachment (:attachments card) nil))))
    (testing "detach drops the record only; the owned file stays"
      (is (.exists (io/file (:path one)))))))
