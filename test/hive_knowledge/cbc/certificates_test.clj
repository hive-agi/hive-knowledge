(ns hive-knowledge.cbc.certificates-test
  "The committed certificates of the card-claim and card-triple machines pass
   hive-domain.certificate/check! with mutant evidence required and the mutant
   counts pinned, and the gate refuses a certificate without mutants, with
   other counts, or with a killed mutant relabelled as a survivor."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.certificate :as cert]
            [hive-domain.mutate :as mutate]
            [hive-knowledge.cbc.certificates :as certificates])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- gate
  "check! of `options`: [result-or-ex-data printed-output]."
  [options]
  (let [out (java.io.StringWriter.)
        result (try (binding [*out* out] (cert/check! options))
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    [result (str out)]))

(defn- temp-file [name]
  (str (io/file (.toFile (Files/createTempDirectory "hk-cert" (make-array FileAttribute 0)))
                name)))

(defn- gate-options [id]
  (select-keys (get certificates/gates id) [:spec :machine :file :expect]))

(deftest every-gate-pins-its-mutant-counts-and-never-waives-them
  (doseq [[id g] certificates/gates]
    (testing (str id)
      (is (= #{:killed :survived} (set (keys (:expect g)))))
      (is (every? nat-int? (vals (:expect g))))
      (is (pos? (get-in g [:expect :killed])))
      (is (not (contains? g :require-mutants?)))
      (is (.isFile (io/file (:file g))) (str (:file g) " is committed")))))

(deftest the-committed-certificates-pass-the-gate
  (doseq [id (sort (keys certificates/gates))]
    (testing (str id)
      (let [[result out] (gate (gate-options id))
            {:keys [killed survived]} (get-in certificates/gates [id :expect])]
        (is (:ok? result) out)
        (is (= killed (:killed result)) out)
        (is (= survived (count (:attested result))) out)
        (is (re-find #"killed mutants" out) out)))))

(deftest the-gate-entry-point-checks-every-machine
  (let [out (java.io.StringWriter.)
        results (binding [*out* out] (certificates/check! {}))]
    (is (= (set (keys certificates/gates)) (set (keys results))))
    (is (every? :ok? (vals results)) (str out))))

(deftest the-nightly-entry-point-compares-every-committed-certificate
  (let [seen (atom [])
        expected (into (sorted-map)
                       (map (fn [[id _]] [id [:difference id]]))
                       certificates/gates)]
    (with-redefs [cert/compare! (fn [options]
                                 (let [id (some (fn [[id gate]]
                                                  (when (= (:file gate) (:file options)) id))
                                                certificates/gates)]
                                   (swap! seen conj options)
                                   [:difference id]))]
      (is (= expected (certificates/compare! {}))))
    (is (= (set (map #(select-keys % [:spec :machine :file])
                     (vals certificates/gates)))
           (set @seen)))
    (is (every? #(not (contains? % :expect)) @seen))))

(deftest the-gate-refuses-a-certificate-without-mutants
  (doseq [id (sort (keys certificates/gates))]
    (let [stripped (temp-file (str (name id) ".cert.edn"))
          options (assoc (gate-options id) :file stripped)]
      (cert/write! stripped (dissoc (cert/read-certificate (:file (gate-options id))) :mutants))
      (testing (str id " with the pinned counts")
        (let [[result out] (gate options)]
          (is (= ::cert/gate-failed (:error result)))
          (is (re-find #"mutants-absent" out) out)))
      (testing (str id " and with check!'s default, without counts")
        (let [[result out] (gate (dissoc options :expect))]
          (is (= ::cert/gate-failed (:error result)))
          (is (re-find #"mutants-absent" out) out))))))

(deftest the-gate-refuses-other-mutant-counts
  (doseq [id (sort (keys certificates/gates))
          change [#(update % :killed inc) #(update % :survived inc) #(update % :killed dec)]]
    (let [options (update (gate-options id) :expect change)
          [result out] (gate options)]
      (is (= ::cert/gate-failed (:error result)) (str id " " (pr-str (:expect options))))
      (is (re-find #"unexpected-mutant-count" out) out))))

(defn- relabelled-certificate
  "Gate `id`'s certificate, copied to a temp file with its first killed mutant
   relabelled :survived under that mutant's correct hash. Answers
   {:file path :mutant the-view's-mutant-or-nil}."
  [id]
  (let [{:keys [spec machine file]} (gate-options id)
        view (cert/machine-view @(requiring-resolve spec) machine)
        certificate (cert/read-certificate file)
        i (first (keep-indexed (fn [i m] (when (= :killed (:verdict m)) i)) (:mutants certificate)))
        {:keys [transition dropped]} (nth (:mutants certificate) i)
        mutant (some #(when (and (= transition (:transition %)) (= dropped (:dropped %))) %)
                     (mutate/guard-mutants view))
        forged (temp-file (str (name id) ".cert.edn"))]
    (when mutant
      (cert/write! forged (assoc-in certificate [:mutants i]
                                    {:transition transition :dropped dropped :verdict :survived
                                     :mutant-hash (cert/machine-hash (:machine mutant))})))
    {:file forged :mutant mutant}))

(deftest the-pinned-counts-refuse-a-killed-mutant-relabelled-as-a-survivor
  (doseq [id (sort (keys certificates/gates))]
    (let [options (gate-options id)
          {forged :file mutant :mutant} (relabelled-certificate id)]
      (is (some? mutant) (str id ": the killed mutant is one of the view's guard mutants"))
      (testing (str id " without counts it is refused: check! asks for pinned counts")
        (let [[result out] (gate (-> options (dissoc :expect) (assoc :file forged)))]
          (is (= ::cert/gate-failed (:error result)))
          (is (re-find #"expect-absent" out) out)))
      (testing (str id " under the waiver the attested survivor is believed, so no gate waives")
        (is (:ok? (first (gate (-> options (dissoc :expect)
                                   (assoc :file forged :require-mutants? false)))))))
      (testing (str id " with the pinned counts it is refused")
        (let [[result out] (gate (assoc options :file forged))]
          (is (= ::cert/gate-failed (:error result)))
          (is (re-find #"unexpected-mutant-count" out) out))))))

(deftest the-gate-entry-point-refuses-a-relabelled-survivor
  (doseq [id (sort (keys certificates/gates))]
    (let [{forged :file} (relabelled-certificate id)
          out (java.io.StringWriter.)
          result (with-redefs [certificates/gates (assoc-in certificates/gates [id :file] forged)]
                   (try (binding [*out* out] (certificates/check! {:only [id]}))
                        (catch clojure.lang.ExceptionInfo e (ex-data e))))]
      (testing (str id ": certificates/check! carries the pinned counts to cert/check!")
        (is (= ::cert/gate-failed (:error result)) (str out))
        (is (re-find #"unexpected-mutant-count" (str out)) (str out))))))
