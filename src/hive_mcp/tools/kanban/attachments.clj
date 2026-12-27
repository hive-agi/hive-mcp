(ns hive-mcp.tools.kanban.attachments
  "Images attached to kanban cards [KANBAN-IMAGES]: `kanban attach`,
   `kanban attachments`, `kanban detach`, and the listing `kanban get` shows.

   The bytes never touch the card. `attach` hands the file to the
   hive-knowledge `:ka/store` extension, which copies it into the hive-owned
   content-addressed lane <project root>/.hive/artifacts/kanban-images/<sha256>
   and answers the attachment record (sha256, mime, name, path, caption, role,
   added-by, added-at, evidence-sha). The record is written into the card
   content under :attachments by the `:kanban/attachments` event, under the
   same per-id lock and write-outcome check as every other kanban verb
   (`events/dispatch-committed!`). `detach` drops the record only; the owned
   file stays for `memory artifact reap` to report.

   The card-side functions are pure and take the content map, so a test
   drives them with no store."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive.events.cofx :as cofx]
            [hive.events.router :as router]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.fx-builders :as fxb]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.schema :as ks]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def store-extension
  "The hive-knowledge extension that stores an image and answers its record."
  :ka/store)

(def listing-keys
  "What a card read shows of one attachment: never the bytes."
  [:sha256 :path :caption :role :name :mime :evidence-sha])

(def ^:private Record [:map-of :keyword :any])

(defn attachments-of
  "The :attachments of card CONTENT (keyword- or string-keyed, as the store
   answered it), each record keyword-keyed. Never nil."
  [content]
  (let [v (when (map? content) (or (get content :attachments) (get content "attachments")))]
    (if (sequential? v)
      (into [] (comp (filter map?) (map (fn [a] (into {} (map (fn [[k x]] [(keyword k) x])) a)))) v)
      [])))

(defn listing
  "The listing of ATTACHMENTS: sha256, path, caption, role (plus name, mime
   and evidence-sha when known), nil fields dropped."
  [attachments]
  (mapv (fn [a] (into {} (remove (comp nil? val)) (select-keys a listing-keys))) attachments))

(defn with-attachment
  "ATTACHMENTS with RECORD added; a record with the same sha256 is replaced in
   place, so attaching one file twice updates its caption and role."
  [attachments record]
  (let [v (vec attachments)
        i (first (keep-indexed (fn [i a] (when (= (:sha256 a) (:sha256 record)) i)) v))]
    (if i (assoc v i record) (conj v record))))

(defn without-attachment
  "ATTACHMENTS without the record whose sha256 is SHA, or starts with SHA
   when SHA has at least 8 characters. A blank SHA removes nothing."
  [attachments sha]
  (let [s    (str/lower-case (str/trim (str sha)))
        hit? (fn [a] (let [h (str (:sha256 a))]
                       (or (= h s) (and (>= (count s) 8) (str/starts-with? h s)))))]
    (if (str/blank? s) (vec attachments) (vec (remove hit? attachments)))))

(defn attachments-fx
  "Pure handler of `:kanban/attachments`: the card content with its
   :attachments rewritten by OP (:add RECORD | :remove SHA), as one
   facade update. Answers nil for a missing or non-kanban entry. Whether a
   :remove matches a record is checked by `detach!` before it dispatches."
  [{:keys [:kanban/entry]} [_ {:keys [task-id op record sha]}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [content (or (kt/entry-content entry) {})
          before  (attachments-of content)
          after   (case op
                    :add    (with-attachment before record)
                    :remove (without-attachment before sha)
                    before)]
      (fxb/with-facade-update {} task-id
        {:content (-> content (dissoc "attachments") (assoc :attachments after))}))))

(defn register!
  "Register the `:kanban/attachments` event after the kanban events it builds
   on. Key-addressed, so idempotent and reload-safe. Returns true."
  []
  (events/init!)
  (router/reg-event-fx :kanban/attachments [(cofx/inject-cofx :kanban/entry)] attachments-fx)
  true)

(defn- commit!
  "Dispatch the attachments OP on TASK-ID as one locked commit. Result."
  [task-id payload]
  (register!)
  (events/dispatch-committed! [:kanban/attachments (assoc payload :task-id task-id)] task-id))

(defn- committed-attachments
  "The :attachments a committed Result wrote."
  [res]
  (attachments-of (get-in res [:ok :kanban/facade-update :payload :content])))

(defn- blank? [v] (str/blank? (str v)))

(defn attach!
  "Store the image of PARAMS (task_id path caption role evidence_sha
   directory agent_id) through STORE-FN (the :ka/store extension) and add its
   record to the card. Answers {:ok {:task_id :attachment :attachments :artifact}}
   or {:error message}."
  [store-fn {:keys [task_id path] :as params}]
  (cond
    (blank? task_id) {:error "kanban attach requires task_id"}
    (blank? path)    {:error "kanban attach requires path=<absolute path of the image file>"}
    (nil? store-fn)  {:error "kanban attach needs the hive-knowledge addon (:ka/store); it is not mounted"}
    :else
    (let [stored (try (store-fn params)
                      (catch Throwable t {:error :store-failed :message (or (ex-message t) (str (class t)))}))]
      (if-let [rec (:ok stored)]
        (let [res (commit! (str task_id) {:op :add :record rec})]
          (if (r/ok? res)
            {:ok {:task_id     (str task_id)
                  :attachment  (first (listing [rec]))
                  :attachments (listing (committed-attachments res))
                  :artifact    (:artifact stored)}}
            {:error (or (:message res) (str "attach failed: " (:error res)))}))
        {:error (str "kanban attach refused (" (some-> (:error stored) name) "): " (:message stored))}))))

(defn detach!
  "Drop the record whose sha256 is (or starts with, 8+ chars) PARAMS :sha256
   from the card whose current attachments are CURRENT (read by the caller).
   The owned file is kept. {:ok {...}} or {:error message}."
  [current {:keys [task_id sha256 sha]}]
  (let [s (or sha256 sha)]
    (cond
      (blank? task_id) {:error "kanban detach requires task_id"}
      (blank? s)       {:error "kanban detach requires sha256 (the full sha or its first 8+ characters, from kanban attachments)"}
      (= (count current) (count (without-attachment current s)))
      {:error (str "No attachment " s " on " task_id "; kanban attachments task_id=" task_id " lists them")}
      :else
      (let [res (commit! (str task_id) {:op :remove :sha (str s)})]
        (if (r/ok? res)
          {:ok {:task_id (str task_id) :detached (str s)
                :attachments (listing (committed-attachments res))
                :note "the record is gone; the owned file stays under .hive/artifacts/kanban-images/"}}
          {:error (or (:message res) (str "detach failed: " (:error res)))})))))

(defn live-store-fn
  "The :ka/store extension fn, or nil when hive-knowledge is not mounted."
  []
  (try (ext/get-extension store-extension) (catch Throwable _ nil)))

(m/=> attachments-of [:=> [:cat :any] [:vector Record]])
(m/=> listing [:=> [:cat [:sequential Record]] [:vector Record]])
(m/=> with-attachment [:=> [:cat [:sequential Record] Record] [:vector Record]])
(m/=> without-attachment [:=> [:cat [:sequential Record] :any] [:vector Record]])
(m/=> attachments-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe [:map-of :keyword :any]]])
(m/=> register! [:=> [:cat] [:= true]])
(m/=> attach! [:=> [:cat [:maybe ifn?] [:map-of :keyword :any]] [:or [:map [:ok :map]] [:map [:error :string]]]])
(m/=> detach! [:=> [:cat [:sequential Record] [:map-of :keyword :any]] [:or [:map [:ok :map]] [:map [:error :string]]]])
(m/=> live-store-fn [:=> [:cat] [:maybe ifn?]])
