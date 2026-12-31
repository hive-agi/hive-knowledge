(ns hive-knowledge.role.composer-test
  "normalize-role-ref: the MCP role-id -> namespaced RoleCard-id convention.
   The composer record itself is port-driven; its laws live in the existing
   ref_test / host_seam_test port suites."
  (:require [clojure.test.check.generators :as gen]
            [hive-knowledge.role.composer :as composer]
            [hive-test.trifecta :refer [deftrifecta]]))

(deftrifecta normalize-role-ref-convention
  hive-knowledge.role.composer/normalize-role-ref
  {:golden-path "test/golden/role/normalize-role-ref.edn"
   :cases {:bare           "reviewer"
           :prefixed       "role/reviewer"
           :keyword        :role/qa
           :inline-map     {:role/id :role/x}
           :nil            nil
           :empty          ""
           :blank          "  "
           :trailing-space "qa "
           :double-ns      "a/b/c"
           :just-prefix    "role/"}
   :gen  (gen/one-of
          [(gen/fmap (fn [s] (str "role/" s)) gen/string-alphanumeric)
           gen/string-alphanumeric
           (gen/elements [:role/qa :inherit nil "role/" "a/b/c" " x" "x "])])
   :pred (fn [out]
           (or (nil? out)
               (keyword? out)
               (map? out)))
   :num-tests 150
   :mutations [["identity"      (fn [x] x)]
               ["always-nil"    (fn [_] nil)]
               ["always-bare-kw" (fn [x] (when (string? x) (keyword x)))]]})
