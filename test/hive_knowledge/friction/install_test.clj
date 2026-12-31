;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.install-test
  "friction.addon/install! end to end, with the memory-type writer pointed at
   a temp config file through `host-types/*writer*`. The user's real
   ~/.config/hive-mcp/config.edn must come out of the run byte-identical:
   the host writer on the test classpath persists every registered type there."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.friction.addon :as fa]
            [hive-knowledge.host.memory-types :as host-types]
            [hive-spi.catchup.registry :as catchup-registry])
  (:import (java.security MessageDigest)))

(def real-config
  (io/file (System/getProperty "user.home") ".config" "hive-mcp" "config.edn"))

(defn- sha256 [f]
  (let [d (.digest (MessageDigest/getInstance "SHA-256")
                   (java.nio.file.Files/readAllBytes (.toPath (io/file f))))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn- snapshot
  "What identifies FILE on disk: present?, mtime and content hash."
  [f]
  (let [f (io/file f)]
    (if (.exists f)
      {:exists? true :mtime (.lastModified f) :sha256 (sha256 f)}
      {:exists? false})))

(defn- temp-config []
  (doto (java.io.File/createTempFile "hive-knowledge-friction-config" ".edn")
    (.deleteOnExit)
    (spit (pr-str {}))))

(defn- file-writer
  "A memory-type writer that persists the way the host does (read-modify-write
   under [:memory :type-registry :extensions]) into PATH instead of the real
   config."
  [path]
  (fn [type-kw type-def]
    (let [cur (edn/read-string (slurp path))]
      (spit path (pr-str (assoc-in cur [:memory :type-registry :extensions type-kw] type-def)))
      type-kw)))

(deftest the-writer-seam-routes-registration
  (let [calls (atom [])]
    (binding [host-types/*writer* (fn [k v] (swap! calls conj [k v]) k)]
      (is (= :x (host-types/register! :x {:abstraction 1}))))
    (is (= [[:x {:abstraction 1}]] @calls))))

(deftest install-writes-types-to-the-injected-config-only
  (let [before (snapshot real-config)
        tmp    (temp-config)]
    (try
      (binding [host-types/*writer* (file-writer tmp)]
        (let [r (fa/install!)]
          (is (= (set (keys fa/memory-types)) (set (:types r))))
          (is (= (:block/id fa/block) (:block r)))))
      (testing "every owned type landed in the temp config"
        (is (= fa/memory-types
               (get-in (edn/read-string (slurp tmp)) [:memory :type-registry :extensions]))))
      (finally
        (addon-cmds/retract! "memory" fa/contributor)
        (catchup-registry/unregister-block! (:block/id fa/block))
        (.delete tmp)))
    (testing "the real ~/.config/hive-mcp/config.edn is untouched (mtime + sha256)"
      (is (= before (snapshot real-config))))))
