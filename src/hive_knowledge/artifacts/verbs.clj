;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.verbs
  "Boundary of `memory artifact register|list|verify|reap`.

   NO verb here deletes, moves or rewrites a file: `reap` only REPORTS debris
   candidates, and the fs port has no delete operation at all.

   Strata: Collect (reads through the memory port and the fs port), Promote
   (hive-knowledge.artifacts.core, pure), Boundary (the one write: register's
   memory add). Every verb takes a CTX map of ports, so a test hands in stubs
   and nothing is redefined:

     :store         hive-spi IMemoryStore (add-entry!, query-entries; and
                    IMemoryStorePage when the store has it)
     :fs            hive-knowledge.artifacts.fs-port/IArtifactFs
     :project-root  the resolved project root (see addon); artifacts live
                    under <root>/.hive/artifacts/<lane>/ and nowhere else
     :now-iso       (fn [] \"2026-11-30T14:00:00Z\"), the clock
     :link!         (fn [from to relation predicate]) adds a KG edge, or nil
     :schema        the record schema port (record-port/port); default live

   Every verb answers a map with :status."
  (:require [clojure.string :as str]
            [hive-knowledge.artifacts.core :as core]
            [hive-knowledge.artifacts.fs-port :as fsp]
            [hive-knowledge.artifacts.record-port :as rec]
            [hive-spi.memory.decorate :as decorate]
            [hive-spi.memory.ports :as ports]
            [malli.core :as m]))

(def page-size "Rows per page of the live-record read." 200)

(def max-pages "Pages read before the read is called incomplete." 100)

(def record-fields
  "The columns a record read needs, asked of every paged read: a store that
   projects its pages by default (hive-qdrant leaves :content out unless
   asked) would otherwise answer rows with no record in them, and reap could
   never name debris there."
  ["id" "type" "tags" "content"])

(def max-hashes-per-call
  "Most files one reap call hashes. A file's hash is bounded by its own
   deadline already, but the NUMBER of hashes was not: a lane of many recorded
   files could hold the call for as long as there are files. Past this many,
   the remaining files are read no further and answer :drifted with a nil
   :actual, which is the conservative verdict: kept, never debris. The ctx may
   set :hash-budget to another number."
  2000)

(defn- hash-budget
  "The hash budget of CTX (its :hash-budget, else `max-hashes-per-call`)."
  [ctx]
  (or (:hash-budget ctx) max-hashes-per-call))

(defn- schema [ctx] (or (:schema ctx) (rec/port)))

(defn- schema-absent []
  {:status :schema-absent
   :reason "hive-spi.artifact.record is not on the classpath, or lacks a var the verbs need (hive-spi PR #3, not released yet)"
   :fix    "put a hive-spi that carries hive-spi.artifact.record on the classpath, e.g. local.deps.edn with hive-spi {:local/root ...}"})

(defn- refused [m] (assoc (select-keys m [:reason :fix]) :status :refused :why (:refused m)))

;; =============================================================================
;; Collect
;; =============================================================================

(def trusted-store-classes
  "Class names of the CONCRETE record store adapters whose own listing is the
   whole listing. Only these may make the positive completeness claim of a
   read. A wrapper, decorator, filter or any type not named here is never
   trusted: its reads are never complete, so reap answers :store-suspect and
   :unverified, never :debris. Names, not classes, so no adapter needs to be on
   this classpath."
  #{"hive_milvus.store.MilvusMemoryStore"
    "hive_qdrant.store.QdrantMemoryStore"})

(def bounded-read-store-classes
  "Class names of record store adapters that read at BOUNDED staleness, so
   their listing cannot back the completeness claim even though they are
   concrete adapters. hive-milvus `query-page` reads at :consistency-level
   :bounded and `count-entries` at the collection default (Bounded unless the
   collection was created otherwise): within the graceful time both can miss a
   row that was just inserted AND agree with each other, so a file registered
   moments before a reap would be called debris. Such a store is never
   trusted; reap names :store-read-bounded. Follow-up an earlier bug report: strong-consistency reads for the walk and the
   count in the SPI and hive-milvus; only then may it leave this set."
  #{"hive_milvus.store.MilvusMemoryStore"})

(defn- bounded-read-class?
  "Whether STORE's class is one of `bounded-read-store-classes`."
  [store]
  (boolean (and (some? store) (contains? bounded-read-store-classes (.getName (class store))))))

(defn live-trusted-store?
  "The default trust test of the live ctx: a store that is not a decorator,
   whose class is one of `trusted-store-classes`, and that does not read at
   bounded staleness (`bounded-read-store-classes`)."
  [store]
  (boolean (and (some? store)
                (not (decorate/decorator? store))
                (contains? trusted-store-classes (.getName (class store)))
                (not (bounded-read-class? store)))))

(defn- store-trust
  "How the ctx's trust test (:trusted-store?, default: nobody is trusted)
   judges STORE: :trusted (the test answered true), :bounded-read (the test
   answered :bounded-read, or the store's class reads at bounded staleness:
   never trusted) or :untrusted.

   A test that throws is no trust, with two exceptions that must not be
   swallowed by a verdict: an AssertionError is a bug and travels on, and a
   VirtualMachineError is beyond any verdict too. An interrupt is no trust,
   but the flag is set again, so the caller's loop can still notice it."
  [ctx store]
  (let [t (try (when (fn? (:trusted-store? ctx)) ((:trusted-store? ctx) store))
               (catch InterruptedException _ (.interrupt (Thread/currentThread)) nil)
               (catch AssertionError _ nil)
               (catch VirtualMachineError e (throw e))
               (catch Exception _ nil))]
    (cond
      (or (= :bounded-read t) (bounded-read-class? store)) :bounded-read
      (true? t)                                          :trusted
      :else                                              :untrusted)))

(defn- counted-complete?
  "True only when the store's OWN count for OPTS equals the N rows read: a
   positive claim that no row was clamped or hidden from this read. A store
   without a count port, a count that throws, or any other number is no proof."
  [store opts n]
  (boolean
   (and (satisfies? ports/IMemoryStoreCount store)
        (try (= (long n) (long (ports/count-entries store (select-keys opts [:type :tags]))))
             (catch Exception _ false)))))

(defn- read-all
  "{:rows [entry ..] :complete? bool} holding the rows matching OPTS, or
   {:failure answer}. :complete? is a POSITIVE claim, never inferred from a
   short answer, and only a CONCRETE record store adapter (TRUSTED? true, see
   `trusted-store?`) can make it: a wrapper, filter or any unknown store type
   is never complete, whatever its walk looked like. For a trusted store it is
   true for a paged walk that ended on a confirmed end (:next-cursor nil), and,
   when the store has a count port, only if the store's own count also equals
   the rows read; a non-paged store needs that count to equal the rows read.
   A non-paged store that answers fewer rows than asked may still have clamped
   silently, so its rows come back with :complete? false; a full page from it
   is refused as :store-incomplete."
  ([store opts] (read-all store opts false))
  ([store opts trusted?]
   (if (satisfies? ports/IMemoryStorePage store)
     (loop [cursor nil, n 0, acc []]
       (let [pg (ports/query-page store (assoc opts :output-fields record-fields :limit page-size :cursor cursor))]
         (cond
           (not (and (map? pg) (sequential? (:rows pg)) (every? map? (:rows pg))))
           {:failure {:status :store-unavailable
                      :message "the memory store failed the artifact read; nothing was judged"}}

           (nil? (:next-cursor pg))
           (let [rows (into acc (:rows pg))]
             {:rows rows
              :complete? (boolean (and trusted?
                                       (or (not (satisfies? ports/IMemoryStoreCount store))
                                           (counted-complete? store opts (count rows)))))})

           (>= (inc n) max-pages)
           {:failure {:status :store-incomplete
                      :message (str "the walk stopped after " max-pages " pages; nothing was judged")}}

           :else (recur (:next-cursor pg) (inc n) (into acc (:rows pg))))))
     (let [r (ports/query-entries store (assoc opts :limit page-size))]
       (cond
         (not (and (sequential? r) (every? map? r)))
         {:failure {:status :store-unavailable
                    :message "the memory store failed the artifact read; nothing was judged"}}

         (>= (count r) page-size)
         {:failure {:status :store-incomplete
                    :message (str "the store answered a full page of " page-size
                                  " rows and has no paged read: the answer may be capped, nothing was judged")}}

         :else {:rows (vec r)
                :complete? (boolean (and trusted? (counted-complete? store opts (count r))))})))))

(defn- lane-rows
  "{:rows [entry ..]} of the records carrying EXACTLY the tag lane:<lane>
   (the backend may match by substring), or {:failure answer}."
  [store lane]
  (let [r (read-all store {:type core/entry-type :tags [(core/lane-tag lane)]})]
    (if (:failure r) r {:rows (core/exact-lane (:rows r) lane)})))

(defn- no-lane [verb]
  {:status :invalid
   :errors {"lane" ["required"]}
   :example (str "memory command=\"artifact " verb "\" lane=<slug>")})

(defn- gate
  "nil when the schema, project root and lane id are all fine; else the
   refusal. Runs before any path is built."
  [{:keys [project-root] :as ctx} lane verb]
  (cond
    (not ((:available? (schema ctx)))) (schema-absent)

    (str/blank? (str lane)) (no-lane verb)

    (core/check-id "lane" lane) (refused (core/check-id "lane" lane))

    (str/blank? (str project-root))
    {:status :refused :why :no-project-root
     :reason "the project root could not be resolved"
     :fix    "pass directory=<a directory inside the project>; the root is the nearest parent holding .hive-project.edn or .git"}))

;; =============================================================================
;; register
;; =============================================================================

(defn- link-card!
  "Add the produced-by edge from artifact entry ID to CARD, when both a card
   and a link port exist. {:linked? bool :edge id-or-nil [:link-error why]}.
   A failure is reported with its reason, never swallowed."
  [{:keys [link!]} id card]
  (cond
    (str/blank? (str card)) {:linked? false :edge nil}
    (nil? link!)            {:linked? false :edge nil :link-error "no KG link port"}
    :else
    (try
      (let [edge (link! id (str card) :relates "produced-by")]
        (if edge
          {:linked? true :edge edge}
          {:linked? false :edge nil :link-error "the KG answered no edge"}))
      (catch Exception e
        {:linked? false :edge nil :link-error (str (class e) ": " (ex-message e))}))))

(defn- write-entry!
  "Write the record. EXTRA carries :project-id and :expires: the raw store port
   stamps neither (milvus stores \"\" for both), so the verb sets them."
  [store record tags duration extra]
  (let [res (ports/add-entry! store (core/entry record tags duration extra))]
    (if (string? res)
      {:status :registered :id res}
      {:status :not-written :result (pr-str (select-keys (when (map? res) res) [:queued :success? :error]))
       :note "the write may still land later; run `artifact list` before registering again"})))

(defn- params-error
  "The first invalid register param as an answer, or nil."
  [ctx {:keys [kind duration card run sensitive]}]
  (let [kinds (set ((:kinds (schema ctx))))
        k     (some-> kind str (str/replace #"^:" "") str/lower-case keyword)]
    (cond
      (not (contains? kinds k))
      {:status :invalid :errors {"kind" [(str "must be one of " (str/join ", " (map name (sort kinds))))]}}

      (and (some? duration) (not (contains? core/durations (str duration))))
      {:status :invalid :errors {"duration" [(str "must be one of " (str/join ", " (sort core/durations)))]}}

      (and (some? card) (not (str/blank? (str card))) (core/check-id "card" (str card)))
      (refused (core/check-id "card" (str card)))

      (and (some? run) (not (str/blank? (str run))) (core/check-id "run" (str run)))
      (refused (core/check-id "run" (str run)))

      (and (some? sensitive) (not (contains? #{true false "true" "false" "yes" "no" "1" "0"} sensitive)))
      {:status :invalid :errors {"sensitive" ["must be true or false"]}})))

(defn- hash-path
  "The fs port's race-free, bounded hash of PATH, read only from inside the
   artifacts root of the ctx's project root: {:status :ok :sha ..} or
   {:status s}. Never throws."
  [{:keys [fs project-root]} path]
  (try (let [r (fsp/hash-file fs (core/artifacts-root project-root) path)]
         (if (map? r) r {:status :unreadable}))
       (catch Exception _ {:status :unreadable})))

(defn- stable-stat+sha
  "{:st stat :sha sha} for NP, read as stat, hash, stat: a file that changed
   size or mtime, or turned into a link or a non-regular file, meanwhile
   answers {:changed? true}; unreadable (or over the size cap) {:unreadable? true};
   a regular file with more than one name (link count above 1) {:hardlinked? true},
   decided by the hash before any byte is read.
   The hash opens the file through the artifacts root handle, never following
   a link, and answers :changed-during-read when the file was swapped under it."
  [ctx np]
  (let [fs  (:fs ctx)
        s1  (fsp/stat fs np)
        h   (when (and (:exists? s1) (:regular? s1) (not (:symlink? s1))
                       (<= (:bytes s1 0) core/max-bytes))
              (hash-path ctx np))
        sha (when (= :ok (:status h)) (:sha h))
        s2  (fsp/stat fs np)
        k   [:bytes :mtime :symlink? :regular?]]
    (cond
      (= :hardlinked (:status h)) {:hardlinked? true}
      (= :changed-during-read (:status h)) {:changed? true}
      (nil? sha) {:unreadable? true}
      (not= (select-keys s1 k) (select-keys s2 k)) {:changed? true}
      :else {:st s2 :sha sha})))

(defn- register-new!
  "Hash, validate and write the record for the checked path NP."
  [{:keys [store fs now-iso] :as ctx} params np st0]
  (let [{:keys [st sha unreadable? changed? hardlinked?]} (stable-stat+sha ctx np)
        sc (schema ctx)]
    (cond
      hardlinked?
      {:status :refused :why :hardlinked
       :reason (str np " has more than one name (a hard link): its bytes may belong to a file kept in another lane or outside the artifacts root; nothing was read")
       :fix "copy the file under the lane directory (cp, not ln) and register the copy"}

      unreadable?
      {:status :refused :why :unreadable :reason (str np " could not be read")
       :fix "check the file permissions, then register it again"}

      changed?
      {:status :refused :why :changed-while-hashing
       :reason (str np " changed size or mtime while it was hashed")
       :fix "wait until the writer is done, then register it again"}

      :else
      (let [cand (core/candidate params np sha (or st st0) (now-iso))]
        (if-let [errs (and (not ((:valid? sc) cand)) ((:explain sc) cand))]
          {:status :invalid :errors (pr-str errs) :candidate cand}
          (let [tags (vec ((:record->tags sc) cand))]
            (if-not (some #{(core/lane-tag (:lane params))} tags)
              {:status :refused :why :schema-partial
               :reason "the schema port produced no lane tag for the record; it would be invisible to every lane query"
               :fix "use a hive-spi build whose hive-spi.artifact.record/record->tags is complete"}
              (let [rows (lane-rows store (:lane params))]
                (if (:failure rows)
                  (:failure rows)
                  (if-let [existing (core/same-record (:rows rows) sha np)]
                    {:status :exists :id (:id existing) :record (core/parse-record existing)}
                    (let [dur (core/duration-of params)
                          w   (write-entry! store cand tags dur
                                            {:project-id (fsp/project-id fs (:project-root ctx))
                                             :expires    (core/expires-at (now-iso) dur)})]
                      (if (= :registered (:status w))
                        (merge w {:record cand
                                  :root (:project-root ctx)
                                  :duration (core/duration-of params)
                                  :sha12 (rec/sha12 sha)}
                               (link-card! ctx (:id w) (:card params)))
                        w))))))))))))

(defn register
  "Register one file as an artifact record. PARAMS: path lane kind [card] [run]
   [duration] [sensitive]. Refuses (with the fix) an invalid lane or card id, a
   path outside <project root>/.hive/artifacts/<lane>/, a symlink, a missing
   file, a sensitive file whose mode is not 600/400, a file that changes while
   it is hashed, and a hard-linked file (:hardlinked: link count above 1, so a
   name of the same inode may lie in another lane or outside the artifacts
   root). The link count is read before the hash, and a hard-linked file is
   never read, so no record carries the sha of such an inode; a link made
   between the count read and the hash is not seen here, and the next reap of
   the lane reports it (:hardlink-in-lane). The same sha and path twice answers the existing record. The
   memory write always carries an explicit duration: the caller's, else medium."
  [{:keys [fs project-root] :as ctx} params]
  (or (gate ctx (:lane params) "register")
      (params-error ctx params)
      (let [path (:path params)
            st   (when (string? path) (fsp/stat fs path))
            chk  (core/check-path project-root (:lane params) path (or st {:exists? false}))]
        (if (:refused chk)
          (refused chk)
          (if-let [bad (and (core/truthy? (:sensitive params))
                            (core/sensitive-mode-error (:ok chk) (:mode st)))]
            (refused bad)
            (register-new! ctx params (:ok chk) st))))))

;; =============================================================================
;; list
;; =============================================================================

(defn- inspect-path
  "{:status s} when the record path RP may not be read (s: :unparsed
   :outside-root :symlink :not-regular-file :too-large), {:missing true} when
   the path is inside the artifacts root and no file is there, else
   {:path p :stat st} for a regular file inside the root that may be hashed.
   The path is gated TEXTUALLY first, so a path outside the root is never
   stat'ed; the stat of one inside the root is then checked on its resolved
   real path, so a link that leaves the root is refused before any read."
  [fs project-root rp]
  (let [v (core/path-verdict project-root rp)]
    (if-not (:ok v)
      {:status (:status v)}
      (let [p   (:ok v)
            st  (fsp/stat fs p)
            bad (core/readability project-root st)]
        (case bad
          nil      {:path p :stat st}
          :missing {:missing true :path p :stat st}
          {:status bad})))))

(defn list-lane
  "The records of LANE, one row each, with :present? per file and :misfiled?
   when the record's path lies outside the lane directory. A record whose
   path is not a regular file inside <root>/.hive/artifacts/ is never stat'ed
   past the gate: its row has :present? nil and :path-status saying why."
  [{:keys [store fs project-root] :as ctx} {:keys [lane]}]
  (or (gate ctx lane "list")
      (let [rows (lane-rows store lane)
            ldir (core/lane-dir project-root lane)]
        (if (:failure rows)
          (:failure rows)
          {:status :ok
           :lane   lane
           :root   ldir
           :count  (count (:rows rows))
           :rows   (mapv (fn [e]
                           (let [r  (core/parse-record e)
                                 ip (inspect-path fs project-root (:artifact/path r))]
                             (cond
                               (:status ip)  (core/list-row e nil ldir (:status ip))
                               (:missing ip) (core/list-row e false ldir)
                               :else         (core/list-row e true ldir))))
                         (:rows rows))}))))

;; =============================================================================
;; verify
;; =============================================================================

(defn- hashed-row
  "The verify row of a record whose path passed the gate: hashed through the
   artifacts root handle. A hash that did not finish names why (:read-timeout
   :read-busy :changed-during-read :symlink :outside-root :not-regular-file
   :too-large :unsupported-fs), never a guess; :missing and :unreadable keep
   their old verdicts."
  [ctx e r ip]
  (let [h (hash-path ctx (:path ip))]
    (case (:status h)
      :ok      (core/verify-row (:id e) r (:stat ip) (:sha h))
      :missing (core/verify-row (:id e) r {:exists? false} nil)
      :unreadable (core/verify-row (:id e) r (:stat ip) nil)
      (core/refused-row (:id e) r (:status h)))))

(defn verify
  "Recompute each record's sha: :ok, :drifted, :missing or :unreadable.
   Read-only. A record whose path is not a regular file inside
   <root>/.hive/artifacts/ (:unparsed :outside-root :symlink
   :not-regular-file) or is over the size cap (:too-large) is reported with
   that status and is never read or hashed. A read that swapped under the
   hash answers :changed-during-read, a blocked one :read-timeout, and when
   every hash worker is taken :read-busy; the verb goes on to the next record."
  [{:keys [store fs project-root] :as ctx} {:keys [lane]}]
  (or (gate ctx lane "verify")
      (let [rows (lane-rows store lane)]
        (if (:failure rows)
          (:failure rows)
          (let [res (mapv (fn [e]
                            (let [r  (core/parse-record e)
                                  ip (inspect-path fs project-root (:artifact/path r))]
                              (cond
                                (:status ip)  (core/refused-row (:id e) r (:status ip))
                                (:missing ip) (core/verify-row (:id e) r (:stat ip) nil)
                                :else         (hashed-row ctx e r ip))))
                          (:rows rows))]
            {:status  :ok
             :lane    lane
             :summary (core/summarize res)
             :rows    res})))))

;; =============================================================================
;; reap: report only
;; =============================================================================

(defn- keyed-records
  "ROWS (every artifact row of the store) as {:records [{:id :path :lane :sha
   :key | :unkeyable? | :outside?}] :unparsed n}. Each record carries the
   LEXICAL `core/path-key` of its recorded path below the artifacts root of
   PROJECT-ROOT. No file system call is made here or anywhere between the scan
   and the debris decision: a record's path is never canonicalised through the
   live file system, so a directory swapped for a link meanwhile cannot move a
   record off its file. A row that is not a readable record, or has no string
   path, counts as :unparsed (doubt). A record whose path cannot be keyed
   (relative, blank, NUL, ..) keeps :unkeyable? and makes the lane suspect, the
   conservative reading: it may name a file under another spelling."
  [project-root rows]
  (let [root (core/artifacts-root project-root)]
    (reduce (fn [acc e]
              (let [r (core/parse-record e)
                    p (:artifact/path r)]
                (if (string? p)
                    (update acc :records conj
                            (merge {:id (:id e) :path p
                                    :sha (:artifact/sha256 r) :lane (:lane/id r)}
                                   (core/path-key root p)))
                    (update acc :unparsed inc))))
            {:records [] :unparsed 0}
            rows)))

(defn- store-visibility-doubt
  "{:filtered? bool :why [..]}: whether the rows read may be less than the
   rows there are. COMPLETE? is the read's POSITIVE completeness claim (see
   read-all); without it the answer is :no-completeness-proof, because a
   store may clamp its answer silently and a short answer is not a proof.
   The memory SPI gives NO per-call 'rows were hidden' signal (the cloak
   visibility layer drops hidden rows silently), so a decorated store, a
   status that says a call scope is enabled, a status whose counts are
   blanked, or a store count that differs from the rows read also count as
   doubt. A status that cannot be read, or has odd keys, is doubt, never a
   throw."
  [store seen complete?]
  (let [st    (try (ports/store-status store) (catch Exception _ ::failed))
        blank (fn [m] (try (some (fn [[k v]] (and (nil? v) (re-find #"count" (str k)))) m)
                           (catch Exception _ true)))
        why   (cond-> []
                (not complete?)
                (conj :no-completeness-proof)
                (decorate/decorator? store)
                (conj :store-is-decorated)
                (= ::failed st)
                (conj :store-status-failed)
                (and (map? st) (contains? st :call-scope))
                (conj :call-scope-enabled)
                (and (map? st) (blank st))
                (conj :status-counts-blanked)
                (and (satisfies? ports/IMemoryStoreCount store)
                     (try (not= (long seen)
                                (long (ports/count-entries store {:type core/entry-type})))
                          (catch Exception _ true)))
                (conj :count-differs-from-rows-read))]
    {:filtered? (boolean (seq why)) :why why}))

(defn- all-artifact-records
  "{:records [..] :unparsed n :doubt {:filtered? :why}} of EVERY type=artifact
   row of the store, whatever its lane or tags, read by paged walk in ONE pass
   (not one read per file); or {:failure answer}. The match against files is
   by LEXICAL path key (`keyed-records`), never by sha, so an edited file still
   finds its record.
   The doubt includes :no-completeness-proof unless the read was positively
   complete, and a read is positively complete only for a store the ctx
   trusts as a concrete record store adapter (see `store-trust`);
   :store-not-trusted names that case, and :store-read-bounded a store that
   reads at bounded staleness (`bounded-read-store-classes`)."
  [{:keys [store project-root] :as ctx}]
  (let [trust    (store-trust ctx store)
        trusted? (= :trusted trust)
        r        (read-all store {:type core/entry-type} trusted?)]
    (if (:failure r)
      r
      (let [doubt (store-visibility-doubt store (count (:rows r)) (:complete? r))]
        (assoc (keyed-records project-root (:rows r))
               :doubt (cond-> doubt
                        (= :bounded-read trust) (-> (update :why conj :store-read-bounded)
                                                    (assoc :filtered? true))
                        (= :untrusted trust)    (-> (update :why conj :store-not-trusted)
                                                    (assoc :filtered? true))))))))

(defn- named-file-shas
  "{path sha} for the FILES some record in RECORDS names by lexical key (only
   those are hashed, each through the artifacts root handle). A file whose hash
   did not finish (timeout, busy, swapped, link, too large), and every named
   file past the call's hash budget, has a nil sha, which the report keeps as
   :drifted: never debris. Only the budget's worth of files is opened, so the
   number of reads of one call is bounded too, not just each read."
  [ctx files records]
  (let [root  (core/artifacts-root (:project-root ctx))
        named (set (keep :key records))
        left  (volatile! (hash-budget ctx))]
    (into {} (keep (fn [f]
                     (when (contains? named (:key (core/path-key root f)))
                       (if (pos? @left)
                         (do (vswap! left dec)
                             (let [h (hash-path ctx f)]
                               [f (when (= :ok (:status h)) (:sha h))]))
                         [f nil]))))
          files)))

(defn- reap-scanned
  "The report for the scanned lane directory SCAN (status :ok, root verified).
   The decision is a pure comparison of lexical keys (`core/reap-report`): the
   scan is the only look at the file system, and no path is canonicalised
   after it. A path the walk could not read is reported under :scan-errors and
   gives the suspect reason :scan-errors; a symlink or non-regular entry, an
   alias, a hard link, or a walk that hit its cap makes the lane
   :store-suspect (nothing is debris). When a recorded file of the lane is
   missing, the reply carries a :fix naming the way out."
  [ctx lane scan]
  (let [all  (all-artifact-records ctx)
        errs (vec (:errors scan))]
    (if (:failure all)
      (:failure all)
      (let [shas (named-file-shas ctx (:files scan) (:records all))
            rep  (core/reap-report {:root       (core/artifacts-root (:project-root ctx))
                                    :lane-dir   (core/lane-dir (:project-root ctx) lane)
                                    :lane       lane
                                    :files      (:files scan)
                                    :symlinks   (:symlinks scan)
                                    :others     (:others scan)
                                    :aliases    (vec (:aliases scan))
                                    :hardlinks  (vec (:hardlinks scan))
                                    :scan-errors errs
                                    :truncated? (boolean (:truncated? scan))
                                    :records    (:records all)
                                    :file-shas  shas
                                    :doubt      {:filtered? (get-in all [:doubt :filtered?])
                                                 :unparsed  (:unparsed all)
                                                 :lane-changed? (boolean (:children-changed? scan))}})]
        (cond-> (assoc rep
                       :status :report
                       :root (:root scan)
                       :keep (count (:keep rep))
                       :scan-errors (:scan-errors rep)
                       :scan-truncated? (boolean (:truncated? scan))
                       :suspect-why (vec (concat (:suspect-reasons rep) (get-in all [:doubt :why])))
                       :note (str "report only: nothing was deleted and no verb of this lane deletes. "
                                  ":debris means no record of any lane names the path (compared by lexical path, no file system call after the scan) and the lane is not suspect. "
                                  "A lane is suspect, :debris stays empty and every unnamed file is :unverified, when any of these holds: "
                                  "the scan met a symbolic link (:symlink-in-lane) or another entry kind such as a FIFO, device or socket (also :symlink-in-lane); "
                                  "it met a file or directory twice by identity (:alias-in-lane); a regular file has more than one name (:hardlink-in-lane); "
                                  "a direct child of the lane changed identity or appeared or vanished during the walk (:lane-changed-during-scan); "
                                  "the scan hit its cap (:scan-truncated) or failed (:scan-failed, :scan-unsupported-fs); a path could not be read (:scan-errors); "
                                  "a recorded file of the lane is missing from the scan (:record-file-missing); a record cannot be read or keyed (:unreadable-records, :unkeyed-records); "
                                  "a scanned file has no key (:unkeyable-file); the lane holds files and no record of its own (:no-record-inside-lane); "
                                  "or the store is not trusted for a complete read (:store-not-trusted, :store-read-bounded, :no-completeness-proof, :store-may-hide-rows). "
                                  "Only a concrete record store adapter can make that claim: any wrapper, decorator, metering layer (hive-mcp store-metrics wraps every memory store while metering is on) or cloak layer cannot. "
                                  ":drifted files have a record with another sha (or a hash that did not finish) and must be kept. "
                                  "Every capped list (that is :debris, :drifted, :unverified, :symlink-skipped, :scan-errors, :missing-records and :hardlinks) stops at " core/max-reply-paths " paths; the exact count of each whole list is beside it under the same key with a -count suffix. Review every row yourself. "
                                  "A link count (nlink) on a CIFS or a FUSE mount may not be meaningful, so :hardlink-in-lane there can be a false alarm or a miss."))
          (some #{:record-file-missing} (:suspect-reasons rep))
          (assoc :fix (str "a recorded file of this lane is missing: restore the file, or expire the record ids listed under "
                           ":missing-records (memory expire id=<id>); then run reap again"))
          (some #{:hardlink-in-lane} (:suspect-reasons rep))
          (assoc :fix (str "a file of this lane has more than one name (a hard link), so its inode may be kept elsewhere and verify answers :hardlinked for it (no sha, so drift is not detected). "
                           "Replace each listed path with a plain copy, `cp -p f f.tmp && mv f.tmp f`, or remove the extra name (the other link), then run reap again"))))))) 

(defn- empty-report
  "The report of a lane that was not walked at all: every list empty and every
   count zero, so a caller can read the same keys of every answer."
  [ldir]
  {:status :report :root ldir :keep 0
   :scan-errors [] :scan-errors-count 0
   :drifted [] :drifted-count 0
   :debris [] :debris-count 0
   :unverified [] :unverified-count 0
   :symlink-skipped [] :symlink-skipped-count 0
   :missing-records [] :missing-records-count 0
   :store-suspect? false})

(defn reap
  "REPORT the debris candidates of one lane directory. Never deletes, never
   moves, never writes: the fs port has no such operation. Answers
   {:status :report :root :keep n :drifted [..] :debris [..] :unverified [..]
    :misfiled [..] :symlink-skipped [..] :store-suspect? bool :suspect-why [..]}.

   Every artifact record of EVERY lane is read once and matched by LEXICAL
   path key (`core/path-key`), with no file system call after the scan.
   :debris is a file no record names, and only on a POSITIVE completeness
   claim: a store the ctx trusts as a concrete adapter that does not read at
   bounded staleness, a read walked to a confirmed end, no sign of hidden rows
   (a decorated or visibility-scoped store always shows one: the SPI cannot say
   whether rows were hidden), every row parsed, and a scan with no link, alias,
   error, cap or missing recorded file. Else the lane is :store-suspect, the
   reasons are under :suspect-why, and unnamed files are :unverified. A scan
   that failed (:scan-failed, :unsupported-fs) names nothing and says so."
  [{:keys [fs project-root] :as ctx} {:keys [lane]}]
  (or (gate ctx lane "reap")
      (let [ldir (core/lane-dir project-root lane)
            scan (fsp/scan-dir fs ldir)]
        (case (:status scan)
          :missing      (empty-report ldir)
          (:scan-failed :unsupported-fs)
          (assoc (empty-report ldir)
                 :scan-errors [ldir] :scan-errors-count 1
                 :store-suspect? true
                 :suspect-why [(core/scan-failure-reason (:status scan))]
                 :note (str "the scan failed (" (name (:status scan)) "): the lane directory could not be walked through a "
                            "secure directory handle, so nothing was judged and nothing is debris"))
          :symlink-root {:status :refused :why :symlink-root
                         :reason (str ldir " is a symbolic link")
                         :fix "a lane directory must be a real directory"}
          :ok
          (if (not= (:root scan) ldir)
            {:status :refused :why :root-symlinked
             :reason (str ldir " does not resolve to itself: a parent of it is a symbolic link")
             :fix "a parent of the lane directory (.hive or artifacts) is a symbolic link; replace it with a real directory. If /home itself is a link, every verb refuses: pass a directory by its real path"}
            (reap-scanned ctx lane scan))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Ctx
  [:map [:store :any] [:fs fsp/FsPort] [:project-root [:maybe :string]] [:now-iso fn?]
   [:link! {:optional true} [:maybe fn?]]
   [:schema {:optional true} [:maybe :map]]])

(def Reply [:map [:status :keyword]])

(m/=> register [:=> [:cat Ctx :map] Reply])
(m/=> list-lane [:=> [:cat Ctx :map] Reply])
(m/=> verify [:=> [:cat Ctx :map] Reply])
(m/=> reap [:=> [:cat Ctx :map] Reply])
