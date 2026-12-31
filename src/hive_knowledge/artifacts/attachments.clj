;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.attachments
  "Images attached to kanban cards [KANBAN-IMAGES].

   `store-image!` copies the caller's file into the hive-owned, content-
   addressed lane <project root>/.hive/artifacts/kanban-images/<sha256>, so the
   card keeps its picture after the user deletes the original. It answers the
   attachment RECORD (`Attachment`): sha256, mime, original name, the owned
   path, caption, role (context|evidence), added-by, added-at and the optional
   sha the evidence was taken on. The bytes are never part of a record.

   The copy is registered as an artifact record through the optional
   :register! port (the live one is `artifact register`, see
   `store-image-live!`); with no port, or a store that refuses, the copy still
   stands and the answer says why under :artifact.

   The card side is pure: `add-attachment`, `remove-attachment` and `listing`
   work over the card's :attachments vector, which the host writes into the
   card content. Nothing here deletes a file: detaching only drops the record,
   and the owned copy stays for `artifact reap` to report."
  (:require [clojure.string :as str]
            [hive-knowledge.artifacts.addon :as addon]
            [hive-knowledge.artifacts.core :as core]
            [hive-knowledge.artifacts.verbs :as verbs]
            [malli.core :as m])
  (:import (java.nio.file CopyOption Files LinkOption OpenOption Path Paths StandardCopyOption)
           (java.nio.file.attribute FileAttribute)
           (java.security MessageDigest)))

(def lane
  "The artifact lane attachments are copied into."
  "kanban-images")

(def max-image-bytes
  "Largest accepted attachment."
  (* 20 1024 1024))

(def roles
  "The roles an attachment may play on its card."
  #{"context" "evidence"})

(def Sha256 [:re #"^[0-9a-f]{64}$"])

(def Role (into [:enum] (sort roles)))

(def Attachment
  "One attachment record as the card stores it (JSON-safe: strings only)."
  [:map {:closed true}
   [:sha256 Sha256]
   [:mime :string]
   [:name :string]
   [:path :string]
   [:caption [:maybe :string]]
   [:role Role]
   [:added-by [:maybe :string]]
   [:added-at :string]
   [:evidence-sha {:optional true} [:maybe :string]]])

(def Listing
  "What a card read shows of one attachment: never the bytes."
  [:map {:closed true}
   [:sha256 Sha256]
   [:path :string]
   [:role :string]
   [:caption {:optional true} :string]
   [:name {:optional true} :string]
   [:mime {:optional true} :string]
   [:evidence-sha {:optional true} :string]])

(def StoreOpts
  "Input of `store-image!`."
  [:map
   [:project-root [:maybe :string]]
   [:image-path [:maybe :string]]
   [:card-id {:optional true} [:maybe :string]]
   [:caption {:optional true} [:maybe :string]]
   [:role {:optional true} [:maybe :string]]
   [:added-by {:optional true} [:maybe :string]]
   [:evidence-sha {:optional true} [:maybe :string]]
   [:now-iso {:optional true} [:maybe ifn?]]
   [:register! {:optional true} [:maybe ifn?]]])

(def StoreAnswer
  "Answer of `store-image!`: the record and the artifact registration
   outcome, or a refusal naming the fix."
  [:or
   [:map [:ok Attachment] [:artifact [:map-of :keyword :any]]]
   [:map [:error :keyword] [:message :string]]])

(defn valid-record?
  "True when X conforms to `Attachment`."
  [x]
  (m/validate Attachment x))

(defn- ->path ^Path [s] (Paths/get (str s) (make-array String 0)))

(defn- sha256-of
  "Hex sha256 of the file at PATH."
  ^String [^Path path]
  (let [md  (MessageDigest/getInstance "SHA-256")
        buf (byte-array 65536)]
    (with-open [in (Files/newInputStream path (make-array OpenOption 0))]
      (loop []
        (let [n (.read in buf)]
          (when (pos? n)
            (.update md buf 0 n)
            (recur)))))
    (apply str (map #(format "%02x" (bit-and % 0xff)) (.digest md)))))

(def ^:private ext->mime
  {"png" "image/png" "jpg" "image/jpeg" "jpeg" "image/jpeg" "gif" "image/gif"
   "webp" "image/webp" "svg" "image/svg+xml" "bmp" "image/bmp"})

(defn mime-of
  "The image mime type of file NAME: the probed type when it is an image,
   else the one its extension names; nil when neither is an image."
  [probed name]
  (or (when (and (string? probed) (str/starts-with? probed "image/")) probed)
      (get ext->mime (some-> (re-find #"\.([^.]+)$" (str name)) second str/lower-case))))

(defn normalize-role
  "ROLE (a string, a :keyword-like string, or nil) as a stored role string,
   context when absent or blank; nil when it is not one of `roles`."
  [role]
  (let [r (some-> role str str/trim (str/replace #"^:" "") str/lower-case)]
    (cond
      (str/blank? r)            "context"
      (contains? roles r)       r
      :else                     nil)))

(defn- blank->nil [s] (when-not (str/blank? (some-> s str)) (str s)))

(defn- refuse [k msg] {:error k :message msg})

(defn- copy-owned!
  "Copy SOURCE to TARGET through a temp file in DIR, verifying SHA; an
   existing TARGET (same content address) is kept as is."
  [^Path source ^Path dir ^Path target sha]
  (when-not (Files/exists target (make-array LinkOption 0))
    (let [tmp (Files/createTempFile dir ".upload-" ".tmp" (make-array FileAttribute 0))]
      (try
        (Files/copy source tmp ^"[Ljava.nio.file.CopyOption;" (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))
        (when-not (= sha (sha256-of tmp))
          (throw (ex-info "the attachment changed while it was copied" {:reason :source-drifted})))
        (try (Files/move tmp target ^"[Ljava.nio.file.CopyOption;" (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
             (catch java.nio.file.FileAlreadyExistsException _ nil))
        (finally (Files/deleteIfExists tmp))))))

(defn- register-outcome
  "Run the :register! port for the owned copy at PATH; never throws."
  [register! path card-id]
  (if-not register!
    {:status :not-registered :reason "no artifact register port"}
    (try
      (let [r (register! {:path path :lane lane :kind "screenshot" :card card-id :duration "permanent"})]
        (if (map? r) (select-keys r [:status :id :why :reason]) {:status :unknown}))
      (catch Exception e
        {:status :register-failed :reason (or (ex-message e) (str (class e)))}))))

(defn- record-of
  [{:keys [sha mime fname path caption role added-by evidence-sha now-iso]}]
  (cond-> {:sha256   sha
           :mime     mime
           :name     fname
           :path     path
           :caption  (blank->nil caption)
           :role     role
           :added-by (blank->nil added-by)
           :added-at (if now-iso (str (now-iso)) (str (java.time.Instant/now)))}
    (blank->nil evidence-sha) (assoc :evidence-sha (blank->nil evidence-sha))))

(defn- copy-and-record
  [{:keys [project-root ^Path source register! card-id] :as o}]
  (try
    (let [sha    (sha256-of source)
          dir    (->path (core/lane-dir project-root lane))
          _      (Files/createDirectories dir (make-array FileAttribute 0))
          target (.resolve dir ^String sha)
          _      (copy-owned! source dir target sha)
          path   (str target)]
      {:ok       (record-of (assoc o :sha sha :path path))
       :artifact (register-outcome register! path (blank->nil card-id))})
    (catch clojure.lang.ExceptionInfo e
      (refuse (or (:reason (ex-data e)) :copy-failed) (ex-message e)))
    (catch java.io.IOException e
      (refuse :copy-failed (str "copy failed: " (ex-message e))))))

(defn store-image!
  "Copy the image at :image-path into :project-root's kanban-images lane and
   answer {:ok record :artifact outcome}, or {:error k :message s} naming the
   fix. The source is never modified; a file already stored under the same
   sha is reused."
  [{:keys [project-root image-path role] :as opts}]
  (let [role*  (normalize-role role)
        source (when-not (str/blank? (str image-path)) (->path image-path))]
    (cond
      (str/blank? (str project-root))
      (refuse :no-project-root "the project root could not be resolved; pass directory=<a directory inside the project>")

      (nil? source)
      (refuse :path-missing "pass path=<absolute path of the image file>")

      (nil? role*)
      (refuse :invalid-role (str "role must be one of " (str/join ", " (sort roles))))

      (not (.isAbsolute source))
      (refuse :path-not-absolute (str "path is not absolute: " image-path))

      (not (Files/isRegularFile source (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))
      (refuse :invalid-file (str image-path " is not a regular file (or is a symbolic link)"))

      :else
      (let [bytes (Files/size source)
            fname (str (.getFileName source))
            mime  (mime-of (try (Files/probeContentType source) (catch Exception _ nil)) fname)]
        (cond
          (or (zero? bytes) (> bytes max-image-bytes))
          (refuse :invalid-size (str "an attachment must be 1.." max-image-bytes " bytes; this one is " bytes))

          (nil? mime)
          (refuse :not-an-image (str fname " is not an image (png, jpeg, gif, webp, svg, bmp)"))

          :else
          (copy-and-record (assoc opts :source source :fname fname :mime mime :role role*)))))))

(defn store-image-live!
  "`store-image!` with the live ports, from snake_case call PARAMS: the root
   from :directory, the copy registered through `artifact register` when a
   memory store is set. Registered as the :ka/store extension."
  [{:keys [directory path task_id caption role agent_id evidence_sha]}]
  (let [ctx (addon/live-ctx {:directory directory})]
    (store-image! {:project-root (:project-root ctx)
                   :image-path   (some-> path str)
                   :card-id      (some-> task_id str)
                   :caption      (some-> caption str)
                   :role         (some-> role name)
                   :added-by     (some-> agent_id str)
                   :evidence-sha (some-> evidence_sha str)
                   :register!    (when (:store ctx) #(verbs/register ctx %))})))

(defn attachments-of
  "The :attachments vector of card CONTENT (keyword- or string-keyed, as the
   store answered it), each record keyword-keyed. Never nil."
  [content]
  (let [v (or (get content :attachments) (get content "attachments"))]
    (if (sequential? v)
      (into [] (comp (filter map?) (map (fn [a] (into {} (map (fn [[k x]] [(keyword k) x])) a)))) v)
      [])))

(defn add-attachment
  "ATTACHMENTS with RECORD added; a record with the same sha256 is replaced
   in place, so attaching one file twice updates its caption and role."
  [attachments record]
  (let [v (vec attachments)
        i (first (keep-indexed (fn [i a] (when (= (:sha256 a) (:sha256 record)) i)) v))]
    (if i (assoc v i record) (conj v record))))

(defn remove-attachment
  "ATTACHMENTS without the record whose sha256 is SHA, or starts with SHA
   when SHA is at least 8 characters long. A blank SHA removes nothing."
  [attachments sha]
  (let [s    (str/lower-case (str/trim (str sha)))
        hit? (fn [a] (let [h (str (:sha256 a))]
                       (or (= h s) (and (>= (count s) 8) (str/starts-with? h s)))))]
    (if (str/blank? s) (vec attachments) (vec (remove hit? attachments)))))

(defn listing
  "What a card read shows of ATTACHMENTS: sha256, path, role and caption
   (plus name, mime and evidence-sha when known), never bytes."
  [attachments]
  (mapv (fn [a] (into {} (remove (comp nil? val))
                      (select-keys a [:sha256 :path :caption :role :name :mime :evidence-sha])))
        attachments))

(m/=> valid-record? [:=> [:cat :any] :boolean])
(m/=> mime-of [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :string]])
(m/=> normalize-role [:=> [:cat [:maybe :string]] [:maybe Role]])
(m/=> store-image! [:=> [:cat StoreOpts] StoreAnswer])
(m/=> store-image-live! [:=> [:cat [:map-of :keyword :any]] StoreAnswer])
(m/=> attachments-of [:=> [:cat [:maybe [:map-of :any :any]]] [:vector [:map-of :keyword :any]]])
(m/=> add-attachment [:=> [:cat [:sequential Attachment] Attachment] [:vector Attachment]])
(m/=> remove-attachment [:=> [:cat [:sequential Attachment] [:maybe :string]] [:vector Attachment]])
(m/=> listing [:=> [:cat [:sequential Attachment]] [:vector Listing]])
