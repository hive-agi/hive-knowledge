;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.core-test
  "Pure findings calculations: schema, fingerprint, decide, merge, resolve."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.findings.core :as fc]))

(def finding
  {:finding/source      :hive-test
   :finding/kind        :failed
   :finding/detected-at :e2e
   :finding/run         "run-1"
   :finding/service     "billing"
   :finding/subject     "billing.handlers/charge"
   :finding/layer       :http
   :finding/reason      :status-mismatch
   :finding/evidence-ids [["run-1" 3 :o1]]
   :finding/artifacts   [{:path "out/a.png" :sha256 "abc" :kind :screenshot}]})

(deftest schema-accepts-a-valid-finding
  (is (nil? (fc/finding-errors finding)))
  (is (nil? (fc/finding-errors (assoc finding :finding/kind :blocking
                                      :finding/source :reachability))))
  (is (nil? (fc/finding-errors (assoc finding :finding/source :hive-domain)))))

(deftest schema-refuses-what-must-not-open-a-finding
  (doseq [k [:incomplete :unproven :stale :passed]]
    (testing (str "kind " k)
      (is (some? (:finding/kind (fc/finding-errors (assoc finding :finding/kind k)))))))
  (testing "closed map"
    (is (some? (fc/finding-errors (assoc finding :finding/extra 1)))))
  (testing "detected-at and source are closed enums"
    (is (some? (fc/finding-errors (assoc finding :finding/detected-at :somewhere))))
    (is (some? (fc/finding-errors (assoc finding :finding/source :guess)))))
  (testing "a missing run, service or subject"
    (is (some? (fc/finding-errors (dissoc finding :finding/run))))
    (is (some? (fc/finding-errors (dissoc finding :finding/service))))
    (is (some? (fc/finding-errors (assoc finding :finding/subject "  ")))))
  (testing "a blank or whitespace-only service, like a blank subject"
    (is (= {:finding/service ["must not be blank"]}
           (fc/finding-errors (assoc finding :finding/service "   "))))
    (is (some? (fc/finding-errors (assoc finding :finding/service ""))))
    (is (some? (fc/finding-errors (assoc finding :finding/service " \t\n")))))
  (testing "artifacts are plain maps with a path"
    (is (some? (fc/finding-errors (assoc finding :finding/artifacts [{:sha256 "x"}])))))
  (testing "a supplied fingerprint must be the right one"
    (is (nil? (fc/finding-errors (assoc finding :finding/fingerprint (fc/fingerprint finding)))))
    (is (some? (fc/finding-errors (assoc finding :finding/fingerprint "000000000000"))))))

(deftest fingerprint-is-twelve-hex-and-ignores-sighting-data
  (let [fp (fc/fingerprint finding)]
    (is (re-matches #"[0-9a-f]{12}" fp))
    (testing "two findings that differ only in run id share a fingerprint"
      (is (= fp (fc/fingerprint (assoc finding :finding/run "run-2")))))
    (testing "time, agent, evidence ids, artifacts and replay are sighting data"
      (is (= fp (fc/fingerprint (assoc finding
                                       :finding/at 1 :finding/evidence-ids [] :finding/artifacts []
                                       :finding/card "c1" :finding/source :autonomous
                                       :finding/detected-at :production
                                       :finding/replay {:store "s" :run "r" :pin {}})))))
    (testing "service, subject, layer and reason are identity"
      (doseq [[k v] {:finding/service "ledger" :finding/subject "other/op"
                     :finding/layer :db :finding/reason :timeout}]
        (is (not= fp (fc/fingerprint (assoc finding k v))) (str k))))
    (testing "a structured subject is a vector of strings, keywords and integers; a map is refused"
      (is (= {:error :findings/not-canonical :field :subject}
             (select-keys (fc/fingerprint (assoc finding :finding/subject {:event :a :path "/x"}))
                          [:error :field])))
      (is (re-matches #"[0-9a-f]{12}" (fc/fingerprint (assoc finding :finding/subject [:a "/x" 1])))))))

(deftest fingerprint-fields-cannot-bleed-into-each-other
  (let [base (dissoc finding :finding/layer :finding/reason)]
    (is (not= (fc/fingerprint (assoc base :finding/service "a|b" :finding/subject "c"))
              (fc/fingerprint (assoc base :finding/service "a" :finding/subject "b|c")))))
  (testing "nil and absent layer or reason agree"
    (is (= (fc/fingerprint (dissoc finding :finding/layer))
           (fc/fingerprint (assoc finding :finding/layer nil))))
    (is (= (fc/fingerprint (dissoc finding :finding/reason))
           (fc/fingerprint (assoc finding :finding/reason nil)))))
  (testing "strings are trimmed"
    (is (= (fc/fingerprint finding)
           (fc/fingerprint (assoc finding :finding/service " billing "))))))

(def hf1-vectors
  "Fixed hf1 vectors for a second implementation (hive-test, cljc):
   [finding canonical fingerprint]. Each hex was also checked outside the
   JVM with sha256sum over the canonical string."
  [[finding
    "hf1|s7:billings23:billing.handlers/chargek4:httpk15:status-mismatch"
    "b2a388e8d46e"]
   [(assoc finding :finding/subject "say \"hi\" \\ now\nnext\tend")
    "hf1|s7:billings23:say \"hi\" \\ now\nnext\tendk4:httpk15:status-mismatch"
    "a259341ae426"]
   [(assoc finding :finding/service "faturação" :finding/subject "cobrança/€ 日本")
    "hf1|s11:faturaçãos20:cobrança/€ 日本k4:httpk15:status-mismatch"
    "aca735f81da4"]
   [(assoc finding :finding/reason :http/status-mismatch)
    "hf1|s7:billings23:billing.handlers/chargek4:httpk20:http/status-mismatch"
    "3d0a3b9cd281"]
   [(assoc finding :finding/layer nil)
    "hf1|s7:billings23:billing.handlers/charge~k15:status-mismatch"
    "b32eda55795c"]
   [(assoc finding :finding/subject [:billing/charge :step 3])
    "hf1|s7:billing[3:k14:billing/chargek4:stepi3;k4:httpk15:status-mismatch"
    "b02796fab87b"]])

(deftest fingerprint-test-vectors
  ;; canonical = "hf1|" enc(service) enc(subject) enc(layer) enc(reason);
  ;; fingerprint = first 12 hex of sha256(utf8(canonical)).
  (doseq [[i [f c hex]] (map-indexed vector hf1-vectors)]
    (testing (str "vector " (inc i))
      (is (= c (fc/canonical f)))
      (is (= hex (fc/fingerprint f)))
      (is (= (str "finding-" hex) (fc/entry-id (fc/fingerprint f))))))
  (testing "1: plain strings"
    (is (= "b2a388e8d46e" (fc/fingerprint finding))))
  (testing "3: the length prefix counts UTF-8 bytes, not characters"
    (is (= 11 (fc/utf8-count "faturação")))
    (is (not= (count "faturação") (fc/utf8-count "faturação")))
    (is (= 20 (fc/utf8-count "cobrança/€ 日本")))
    (is (not= (count "cobrança/€ 日本") (fc/utf8-count "cobrança/€ 日本")))
    (is (= 4 (fc/utf8-count "😀")) "a surrogate pair is one 4-byte code point")))

(deftest fingerprint-ignores-printer-bindings
  (let [[f c hex] (first hf1-vectors)
        hostile   [[#'*print-namespace-maps* true]
                   [#'*print-length* 0]
                   [#'*print-level* 0]
                   [#'*print-readably* false]
                   [#'*print-meta* true]
                   [#'*print-dup* true]]]
    (doseq [[v x] hostile]
      (testing (str v " bound to " x)
        (with-bindings {v x}
          (is (= c (fc/canonical f)))
          (is (= hex (fc/fingerprint f))))))))

(deftest values-outside-the-grammar-are-refused
  (let [refused? (fn [f field]
                   (= {:error :findings/not-canonical :field field}
                      (select-keys (fc/fingerprint f) [:error :field])))]
    (doseq [[label v] {"map" {:a 1} "set" #{:a} "float" 1.5 "boolean" true
                       "symbol" 'x/y "integer above 2^53-1" 9007199254740992}]
      (testing (str label " as the subject")
        (is (refused? (assoc finding :finding/subject v) :subject))
        (is (contains? (fc/finding-errors (assoc finding :finding/subject v)) :finding/subject)))
      (testing (str label " inside a vector subject")
        (is (refused? (assoc finding :finding/subject [:a v]) :subject))))
    (testing "the largest safe integer is accepted, negative too"
      (is (string? (fc/canonical (assoc finding :finding/subject [9007199254740991 -9007199254740991])))))
    (testing "nesting deeper than 4, more than 32 elements"
      (is (string? (fc/canonical (assoc finding :finding/subject [[[["x"]]]]))))
      (is (refused? (assoc finding :finding/subject [[[[["x"]]]]]) :subject))
      (is (string? (fc/canonical (assoc finding :finding/subject (vec (range 32))))))
      (is (refused? (assoc finding :finding/subject (vec (range 33))) :subject))
      (is (refused? (assoc finding :finding/subject [:a (vec (range 33))]) :subject)))
    (testing "service, layer and reason"
      (is (refused? (assoc finding :finding/service :billing) :service))
      (is (refused? (assoc finding :finding/layer "http") :layer))
      (is (refused? (assoc finding :finding/reason "x") :reason)))))

(deftest the-trim-set-is-explicit
  (testing "billing followed by U+00A0 is billing"
    (is (= (fc/fingerprint finding)
           (fc/fingerprint (assoc finding :finding/service "billing\u00a0")))))
  (testing "every trim-set character, and only those, is trimmed"
    (is (= (fc/fingerprint finding)
           (fc/fingerprint (assoc finding :finding/service "\ufeff\u3000\u2003billing\u202f\u205f\u1680"))))
    (is (not= (fc/fingerprint finding)
              (fc/fingerprint (assoc finding :finding/service "billing\u200b")))
        "U+200B is not in the trim set"))
  (testing "a service of only trim-set characters is refused as blank"
    (is (= {:finding/service ["must not be blank"]}
           (fc/finding-errors (assoc finding :finding/service "\u00a0\u2003\ufeff"))))
    (is (= :service (:field (fc/fingerprint (assoc finding :finding/service "\u00a0 \u3000")))))))

(deftest fields-are-unambiguous
  (is (not= (fc/fingerprint (assoc finding :finding/subject ["a/b" "c"]))
            (fc/fingerprint (assoc finding :finding/subject ["a" "b/c"]))))
  (is (not= (fc/fingerprint (assoc finding :finding/subject "x"))
            (fc/fingerprint (assoc finding :finding/subject :x))))
  (is (not= (fc/fingerprint (assoc finding :finding/service "a b" :finding/subject "c"))
            (fc/fingerprint (assoc finding :finding/service "a" :finding/subject "b c")))))

(deftest unpaired-surrogates-are-refused
  ;; Review round 3, B8: the JVM encodes a lone surrogate as "?" (1 byte),
  ;; so the length prefix lied and these two findings collided.
  (let [refusal (fn [f] (select-keys (fc/fingerprint f) [:error :field]))]
    (testing "the reviewer's collision pair: the first is refused, the second fingerprinted"
      (is (= {:error :findings/not-canonical :field :service}
             (refusal (assoc finding :finding/service "\uD800\uD800q" :finding/subject "s9:abcdefghi"))))
      (is (re-matches #"[0-9a-f]{12}"
                      (fc/fingerprint (assoc finding :finding/service "??qs12:" :finding/subject "abcdefghi")))))
    (testing "the three lone surrogates are each refused"
      (doseq [s ["\uD800" "\uDC00" "\uDBFF"]]
        (is (= {:error :findings/not-canonical :field :subject}
               (refusal (assoc finding :finding/subject s)))
            (pr-str (map int s)))
        (is (contains? (fc/finding-errors (assoc finding :finding/subject s)) :finding/subject))))
    (testing "a valid pair (U+1F600 as its two code units) is accepted and counts 4 bytes"
      (is (not (fc/unpaired-surrogate? "\uD83D\uDE00")))
      (is (= 4 (fc/utf8-count "\uD83D\uDE00")))
      (is (= "hf1|s7:billings4:\uD83D\uDE00k4:httpk15:status-mismatch"
             (fc/canonical (assoc finding :finding/subject "\uD83D\uDE00")))))
    (testing "a lone surrogate in a keyword's text and inside a vector"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal (assoc finding :finding/subject (keyword "a\uD800")))))
      (is (= {:error :findings/not-canonical :field :reason}
             (refusal (assoc finding :finding/reason (keyword "x" "\uDC00")))))
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal (assoc finding :finding/subject [:a "b\uDC00"])))))))

(deftest a-sequential-subject-is-bounded-and-not-blank
  (testing "an infinite sequence is refused within 1 second, not walked"
    (let [r (deref (future (fc/fingerprint (assoc finding :finding/subject (range)))) 1000 ::timeout)]
      (is (= {:error :findings/not-canonical :field :subject}
             (select-keys r [:error :field])))))
  (testing "[], [nil], [\"\"] and '() are refused as a blank subject"
    (doseq [s [[] [nil] [""] '() [nil " "]]]
      (is (= {:finding/subject ["must not be blank"]}
             (fc/finding-errors (assoc finding :finding/subject s)))
          (pr-str s))
      (is (= {:error :findings/not-canonical :field :subject}
             (select-keys (fc/fingerprint (assoc finding :finding/subject s)) [:error :field]))
          (pr-str s))))
  (testing "strings inside a vector are trimmed"
    (is (= (fc/fingerprint (assoc finding :finding/subject ["a"]))
           (fc/fingerprint (assoc finding :finding/subject [" a "]))
           (fc/fingerprint (assoc finding :finding/subject ["\u00a0a\u3000"])))))
  (testing "the six hf1 vectors stay unchanged"
    (is (= ["b2a388e8d46e" "a259341ae426" "aca735f81da4" "3d0a3b9cd281" "b32eda55795c" "b02796fab87b"]
           (mapv (comp fc/fingerprint first) hf1-vectors)))
    (is (= (mapv second hf1-vectors) (mapv (comp fc/canonical first) hf1-vectors)))))

(defn- lazy-taking
  "A lazy sequence of N elements that throws when element N+1 is asked for.
   Nothing is realised until something walks it."
  [n]
  (lazy-cat (range n) (throw (ex-info "boom on realisation" {:at n}))))

(deftest a-lazy-sequence-realises-exactly-up-to-the-bound
  ;; Review round 4, N10: `bounded-count 33` realised the 34th element of a
  ;; lazy sequence. When that element threw, fingerprint, finding-errors and
  ;; record! threw instead of refusing. `(count (take 33 x))` realises only
  ;; what it counts, and a throw is turned into :findings/not-canonical.
  (let [refusal (fn [s] (select-keys (fc/fingerprint (assoc finding :finding/subject s))
                                     [:error :field]))]
    (testing "a 32-element tail that throws on the 33rd is refused, not thrown"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal (lazy-taking 32)))))
    (testing "a 33-element tail is refused the same way"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal (lazy-taking 33)))))
    (testing "a 31-element tail throws on the 32nd, which IS counted, and is still refused"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal (lazy-taking 31)))))
    (testing "finding-errors reports the field instead of throwing"
      (is (= {:finding/subject ["subject is outside the hf1 grammar: a non-blank string, a keyword, nil (layer and reason), an integer of magnitude at most 9007199254740991, or a vector of those (depth at most 4, at most 32 elements, at least one element that is not nil and not blank), with no unpaired UTF-16 surrogate in any text"]}
             (select-keys (fc/finding-errors (assoc finding :finding/subject (lazy-taking 32)))
                          [:finding/subject]))))
    (testing "a lazy tail inside a vector is refused too, and its refusal is not swallowed"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal [:a (lazy-taking 32)]))))
    (testing "an element that throws inside a nested vector refuses the outer one"
      (is (= {:error :findings/not-canonical :field :subject}
             (refusal [(lazy-seq (throw (ex-info "boom" {})))]))))
    (testing "a short, well-formed lazy sequence is still accepted and counts its real elements"
      (is (= "hf1|s7:billing[2:i1;i2;k4:httpk15:status-mismatch"
             (fc/canonical (assoc finding :finding/subject (map inc [0 1]))))))
    (testing "the bound is exactly 32 on a sequence that ends normally"
      (is (string? (fc/canonical (assoc finding :finding/subject (lazy-seq (range 32))))))
      (is (not (string? (fc/canonical (assoc finding :finding/subject (lazy-seq (range 33))))))))
    (testing "an infinite sequence still refuses within a second"
      (is (= {:error :findings/not-canonical :field :subject}
             (select-keys (deref (future (fc/fingerprint (assoc finding :finding/subject (range))))
                                 1000 ::timeout)
                          [:error :field]))))))

(deftest a-collection-over-the-element-bound-is-refused
  ;; The other half of `bounded-elements`: 32 elements are fine, 33 are not.
  ;; A regression to a plain `(count x)` or to `max-elements` instead of
  ;; `max-elements` + 1 would let a 33-element vector through.
  (let [refusal (fn [s] (select-keys (fc/fingerprint (assoc finding :finding/subject s))
                                     [:error :field]))
        canonical (fn [s] (fc/canonical (assoc finding :finding/subject s)))]
    (testing "32 elements are exactly the bound and pass"
      (is (string? (canonical (vec (range 32)))))
      (is (string? (canonical (mapv #(str "e" %) (range 32))))))
    (testing "33 elements are refused, in every collection flavour"
      (doseq [s [(vec (range 33)) (apply list (range 33)) (into-array Long (range 33))]]
        (is (= {:error :findings/not-canonical :field :subject} (refusal s))
            (str (type s) " of 33")))
      (is (= {:error :findings/not-canonical :field :subject} (refusal (range 33)))))
    (testing "a throw past the bound is refused, never thrown"
      ;; (take 33 x) asks for the 33rd element, so a 32-element tail that
      ;; throws there is refused too (see a-lazy-sequence-realises-exactly-up-to-the-bound).
      (is (= {:error :findings/not-canonical :field :subject} (refusal (lazy-taking 32))))
      (is (= {:error :findings/not-canonical :field :subject} (refusal (lazy-taking 33)))))
    (testing "the refusal names the element limit of the grammar"
      (is (re-find #"at most 32 elements" (:message (fc/canonical-result (assoc finding :finding/subject (vec (range 33))))))))))

(deftest blank-subjects-cannot-hide-one-level-down
  ;; Review round 4, N11 (amendment 20261204002711 point 1): these were
  ;; accepted because the old test only asked whether an element was nil or a
  ;; blank string, so a nested empty vector passed as the one non-blank
  ;; element of a subject that carries no text at all.
  (let [blank? (fn [s] (select-keys (fc/fingerprint (assoc finding :finding/subject s))
                                    [:error :field]))
        errors (fn [s] (fc/finding-errors (assoc finding :finding/subject s)))]
    (doseq [[label s] {"[[]]"              [[]]
                       "[[nil]]"           [[nil]]
                       "[[\"\"]]"          [[""]]
                       "[(keyword \"\")]"   [(keyword "")]
                       "[[[\"  \"]]]"      [[["  "]]]
                       "[[[]]]"            [[[]]]
                       "[nil []]"          [nil []]
                       "[[(keyword \"\")]]" [[(keyword "")]]}]
      (testing label
        (is (= {:error :findings/not-canonical :field :subject} (blank? s)))
        (is (= {:finding/subject ["must not be blank"]} (errors s)))))
    (testing "the bare blank keyword as the subject itself"
      (is (= {:error :findings/not-canonical :field :subject} (blank? (keyword ""))))
      (is (contains? (errors (keyword "")) :finding/subject)))
    (testing "a blank keyword inside a vector that also holds text is not blank"
      (is (string? (fc/canonical (assoc finding :finding/subject [:a (keyword "")]))))
      (is (string? (fc/canonical (assoc finding :finding/subject [[] "x"])))))
    (testing "a namespace-only keyword is text, not blank"
      (is (string? (fc/canonical (assoc finding :finding/subject (keyword "ns" ""))))))))

(deftest entry-id-is-deterministic
  (is (= "finding-26632be38a2a" (fc/entry-id "26632be38a2a")))
  (is (= (fc/entry-id (fc/fingerprint finding))
         (fc/entry-id (fc/fingerprint (assoc finding :finding/run "run-2"))))))

(deftest decide-absent-opens-present-sights
  (is (= {:action :open} (fc/decide nil)))
  (is (= :sight (:action (fc/decide (fc/finding->tags finding)))))
  (testing "a resolved finding seen again reopens and counts a regression"
    (let [tags (-> (fc/finding->tags finding)
                   (fc/resolve-tags {:resolution :fixed :introduced-at :code :prevented-by "law/x" :ref "abc123" :branch "staging"})
                   :tags)
          d (fc/decide tags)]
      (is (:reopen? d))
      (is (:regression? d))))
  (testing "an open or wontfix finding does not reopen"
    (is (not (:reopen? (fc/decide (fc/finding->tags finding)))))
    (let [tags (:tags (fc/resolve-tags (fc/finding->tags finding) {:resolution :wontfix}))]
      (is (not (:reopen? (fc/decide tags)))))))

(deftest merge-sighting-counts-and-tracks-runs
  (let [tags  (fc/finding->tags finding)
        again (fc/merge-sighting tags (assoc finding :finding/run "run-2"))]
    (is (= 2 (fc/sighting-count again)))
    (is (= ["run-1" "run-2"] (fc/tag-values again :run)))
    (is (= "open" (fc/tag-value again :status)))
    (is (= 1 (count (fc/tag-values again :fp))) "one fingerprint tag")
    (is (= ["run-1"] (fc/tag-values (fc/merge-sighting tags finding) :run))
        "the same run is not added twice"))
  (testing "regression"
    (let [fixed (:tags (fc/resolve-tags (fc/finding->tags finding)
                                        {:resolution :fixed :introduced-at :design
                                         :prevented-by :none :reason "no declaration yet" :ref "abc123" :branch "staging"}))
          back  (fc/merge-sighting fixed (assoc finding :finding/run "run-9"))]
      (is (= "open" (fc/tag-value back :status)))
      (is (= 1 (fc/regression-count back)))
      (is (= 2 (fc/sighting-count back))))))

(deftest resolve-check-rules
  (testing "fixed needs introduced-at and prevented-by"
    (is (= :ok (:status (fc/resolve-check {:resolution :fixed :introduced-at :code :prevented-by "guard/g1" :ref "abc123" :branch "staging"}))))
    (is (contains? (:errors (fc/resolve-check {:resolution :fixed :introduced-at :code}))
                   :prevented-by))
    (is (contains? (:errors (fc/resolve-check {:resolution :fixed :prevented-by "g"}))
                   :introduced-at))
    (is (contains? (:errors (fc/resolve-check {:resolution :fixed :introduced-at :nowhere :prevented-by "g"}))
                   :introduced-at)))
  (testing ":none needs a reason"
    (is (contains? (:errors (fc/resolve-check {:resolution :fixed :introduced-at :code :prevented-by :none}))
                   :reason))
    (is (= :ok (:status (fc/resolve-check {:resolution :fixed :introduced-at :adapter
                                           :prevented-by :none :reason "third party" :ref "abc123" :branch "staging"})))))
  (testing "fixed needs ref and branch: a fix on a branch the server does not load is not live"
    (let [ok {:resolution :fixed :introduced-at :code :prevented-by "guard/g1" :ref "abc123" :branch "staging"}]
      (is (= :ok (:status (fc/resolve-check ok))))
      (is (contains? (:errors (fc/resolve-check (dissoc ok :ref))) :ref))
      (is (contains? (:errors (fc/resolve-check (dissoc ok :branch))) :branch))
      (is (contains? (:errors (fc/resolve-check (assoc ok :ref "  "))) :ref))
      (is (contains? (:errors (fc/resolve-check (assoc ok :branch ""))) :branch))
      (is (= #{:ref :branch} (set (keys (:errors (fc/resolve-check (dissoc ok :ref :branch)))))))
      (testing "not required for wontfix"
        (is (= :ok (:status (fc/resolve-check {:resolution :wontfix})))))))
  (testing "other resolutions"
    (is (= :ok (:status (fc/resolve-check {:resolution :wontfix}))))
    (is (contains? (:errors (fc/resolve-check {:resolution :duplicate})) :duplicate-of))
    (is (contains? (:errors (fc/resolve-check {:resolution :bogus})) :resolution))))

(deftest resolve-tags-only-from-open
  (let [open (fc/finding->tags finding)
        r    (fc/resolve-tags open {:resolution :fixed :introduced-at :specification
                                    :prevented-by "type/Money" :ref "abc123" :branch "main"})]
    (is (= :resolved (:status r)))
    (is (= "resolved/fixed" (fc/tag-value (:tags r) :status)))
    (is (= "specification" (fc/tag-value (:tags r) :introduced-at)))
    (is (= "type/Money" (fc/tag-value (:tags r) :prevented-by)))
    (is (= "abc123" (fc/tag-value (:tags r) :ref)))
    (is (= "main" (fc/tag-value (:tags r) :branch)))
    (is (= :invalid (:status (fc/resolve-tags (:tags r) {:resolution :wontfix}))))))

(deftest card-and-summaries
  (let [req (fc/card-request (assoc finding :finding/replay {:store "s" :run "rp-1" :pin {}}) {})]
    (is (= "[FINDING] billing.handlers/charge: status-mismatch" (:title req)))
    (is (= #{"finding" (str "finding-fp:" (fc/fingerprint finding)) "run:run-1" "replay:rp-1"}
           (set (:tags req)))))
  (is (not-any? #(re-find #"^replay:" %) (:tags (fc/card-request finding {}))))
  (testing "rank by count, pair counts"
    (let [mk (fn [id n layer intro det]
               {:id id :count n :layer layer :introduced-at intro :detected-at det})
          rows [(mk "a" 1 :http :code :e2e) (mk "b" 3 :db :code :e2e) (mk "c" 3 :api :design :tlc)]]
      (is (= ["c" "b" "a"] (mapv :id (fc/rank-summaries rows))))
      (is (= {[:code :e2e] 2 [:design :tlc] 1} (fc/pair-counts rows))))))
