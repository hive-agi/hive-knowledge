(ns hive-knowledge.done-archive.contracts-test
  "Trifecta for the pure timestamp coercion `->inst`, driven by its contract's
   InstLike generator (Dates, the ISO-8601 spellings the kanban emits, junk
   strings, ints and nil)."
  (:require [hive-knowledge.done-archive :as da]
            [hive-schemas.test :as hst])
  (:import [java.util Date]))

(def ^:private known-millis
  {"2026-01-01T00:00:00Z"         1767225600000
   "2026-02-10T12:34:56+00:00"    1770726896000
   "2026-02-10T12:34:56Z[UTC]"    1770726896000
   "2026-02-10T12:34:56.123+0000" 1770726896123})

(hst/deftrifecta-from-schema inst-coercion-law
  hive-knowledge.done-archive/->inst
  {:in          da/InstLike
   :out         [:maybe [:fn {:gen/return (Date. 0)} #(instance? Date %)]]
   :rel         (fn [x out]
                  (cond
                    (instance? Date x)  (= x out)
                    (known-millis x)    (= (known-millis x) (.getTime ^Date out))
                    (string? x)         (or (nil? out) (instance? Date out))
                    :else               (nil? out)))
   :golden-path "test/golden/done_archive/inst-coercion.edn"
   :num-tests   200})
