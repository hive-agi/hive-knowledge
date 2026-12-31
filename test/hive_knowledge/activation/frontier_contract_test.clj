(ns hive-knowledge.activation.frontier-contract-test
  "Schema-driven facets for `activation.frontier`: the title cut, the
   already-seen subtraction, and proposals through a stub IEntryPreview."
  (:require [clojure.string :as str]
            [clojure.test :refer [use-fixtures]]
            [hive-knowledge.activation.frontier :as fr]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private TitleIn
  ;; markdown heading marks, blank lines and long lines, so every branch runs
  [:cat [:maybe [:or [:enum "" "  \n" "# Head\nbody" "## \n\nsecond"]
                 [:string {:gen/min 0 :gen/max 120}]]]])

(defn- title-oracle [text]
  (let [line (first (remove str/blank? (map str/trim (str/split-lines (str text)))))]
    (when line
      (let [t (str/replace line #"^#+\s*" "")]
        (not-empty (if (> (count t) fr/max-title-chars)
                     (str (subs t 0 fr/max-title-chars) "...")
                     t))))))

(hst/deftrifecta-from-schema title-of-law
  hive-knowledge.activation.frontier/title-of
  {:in          TitleIn
   :out         [:maybe :string]
   :rel         (fn [[text] out] (= out (title-oracle text)))
   :golden-path "test/golden/activation/frontier-title-of.edn"
   :num-tests   300})

(def ^:private UnseenIn
  [:cat
   [:vector [:map [:id [:enum "a" "b" "c" "d"]]]]
   [:map
    [:pinned {:optional true} [:set [:enum "a" "b"]]]
    [:offered {:optional true} [:set [:enum "c"]]]]])

(hst/deftrifecta-from-schema unseen-law
  hive-knowledge.activation.frontier/unseen
  {:in          UnseenIn
   :out         [:vector fr/RingEntry]
   :rel         (fn [[cands {:keys [pinned offered]}] out]
                  (let [seen (into (set pinned) offered)]
                    (= out (vec (remove (comp seen :id) cands)))))
   :golden-path "test/golden/activation/frontier-unseen.edn"
   :num-tests   200})

;; --- proposals through the PORT -------------------------------------------

(defrecord MapPreview [m]
  fr/IEntryPreview
  (-preview [_ id] (get m id)))

(def ^:private previews
  {"t"  {:type "axiom" :title "Typed" :access-count 3}
   "n"  {:type nil :title "Untyped"}
   "x"  {:type "note" :title nil}})

(use-fixtures :each
  (fn [t] (binding [fr/*entry-preview* (->MapPreview previews)] (t))))

(deftest-golden propose-through-stub-golden
  "test/golden/activation/frontier-propose.edn"
  {:all      (fr/propose [{:id "t" :via :refines} {:id "n"} {:id "x"} {:id "missing"}] {})
   :seen     (fr/propose [{:id "t"} {:id "n"}] {:pinned #{"t"}})
   :limited  (fr/propose [{:id "t"} {:id "n"}] {} 1)
   :one      (fr/proposal {:id "t" :via :implements})
   :untitled (fr/proposal {:id "x"})})
