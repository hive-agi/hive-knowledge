(ns hive-knowledge.basic-tools.compression-test
  "Schema-driven facets for the pure compression functions."
  (:require [clojure.string :as str]
            [hive-knowledge.basic-tools.compression :as c]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema detect-language-law
  hive-knowledge.basic-tools.compression/detect-language
  {:in          [:enum "a/b.clj" "x.RS" "y.py" "z.tsx" "README" "w.unknownext" "q.cljc" "s.sh"]
   :out         c/Language
   :rel         (fn [path out]
                  (= out (case (str/lower-case (last (str/split path #"\.")))
                           ("clj" "cljc") :clojure "rs" :rust "py" :python "tsx" :typescript
                           "sh" :shell :unknown)))
   :golden-path "test/golden/basic_tools/compression/detect-language.edn"})

(def ^:private Line
  [:enum "(defn f [x]" "  (inc x))" ";; a comment" ";;; doc" "" "(comment" "  (f 1))"
   "(def k 1)" "#_(ignored)" "  body"])

(hst/deftrifecta-from-schema smart-truncate-law
  hive-knowledge.basic-tools.compression/smart-truncate
  {:in          [:cat [:string {:gen/schema [:vector {:min 1 :max 30} Line]
                                :gen/fmap   #(str/join "\n" %)}]
                 [:int {:min 4 :max 12}]]
   :out         :string
   :rel         (fn [[content n] out]
                  (if (<= (count (str/split-lines content)) n)
                    (= content out)
                    (and (<= (count (str/split-lines out)) (+ n 1))
                         (str/includes? out "lines omitted"))))
   :golden-path "test/golden/basic_tools/compression/smart-truncate.edn"})

(def ^:private sample
  (str/join "\n" ["(ns demo (:require [clojure.string :as str]))"
                  ";; plain comment"
                  ";;; doc comment"
                  "(defn f"
                  "  \"doc\""
                  "  [x]"
                  "  (let [y (inc x)]"
                  "    (* y 2)))"
                  "(comment"
                  "  (f 1))"
                  "#_(def ignored 1)"
                  "(def k 42)"]))

(deftest-golden compress-levels
  "test/golden/basic_tools/compression/compress-levels.edn"
  {:none       (c/compress sample {:level :none :lang :clojure})
   :minimal    (c/compress sample {:file-path "demo.clj"})
   :aggressive (c/compress sample {:file-path "demo.clj" :level :aggressive})
   :truncated  (c/compress sample {:lang :clojure :level :none :max-lines 5})
   :auto       (c/auto-compress sample {:file-path "demo.clj"})
   :rust       (c/minimal-filter "// c\n/* block\n x */\nfn main() {}" :rust)})
