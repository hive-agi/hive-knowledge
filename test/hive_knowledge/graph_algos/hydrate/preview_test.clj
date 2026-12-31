;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.hydrate.preview-test
  "preview-of over its m/=> contract: first 2 lines, <= 200 chars, nil in /
   nil out. IO hydrate is left untested: its only seam is a requiring-resolve
   of hive-mcp.vectordb.facade (recorded as a missing seam)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-knowledge.graph-algos.hydrate.preview :as preview]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

(hst/deftrifecta-from-schema preview-law
  hive-knowledge.graph-algos.hydrate.preview/preview-of
  {:in  [:maybe :string]
   :out [:maybe :string]
   ;; the preview never exceeds the char limit + the ellipsis, keeps at most
   ;; the first two lines, and nil content previews to nil.
   :rel (fn [content out]
          (if (nil? content)
            (nil? out)
            (and (string? out)
                 (<= (count out) (inc preview/preview-char-limit))
                 (let [body (str/replace out #"…$" "")]
                   (<= (count (str/split-lines body)) preview/preview-line-limit)))))
   :num-tests 50})

(deftest-golden preview-of-golden
  "test/golden/graph_algos/hydrate/preview-of.edn"
  {:short    (preview/preview-of "one line")
   :two      (preview/preview-of "first\nsecond\nthird")
   :long     (preview/preview-of (apply str (repeat 300 "x")))
   :multiline-long (preview/preview-of (str (apply str (repeat 150 "a"))
                                            "\n" (apply str (repeat 150 "b"))
                                            "\nignored"))
   :empty    (preview/preview-of "")
   :nil      (preview/preview-of nil)})

(deftest preview-contract-edge-cases
  (is (m/validate [:maybe :string] (preview/preview-of nil)))
  (is (= "" (preview/preview-of "")))
  (is (= 201 (count (preview/preview-of (apply str (repeat 500 "y")))))
      "200 chars + the ellipsis"))
