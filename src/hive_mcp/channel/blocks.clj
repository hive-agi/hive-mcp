;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.channel.blocks
  "Delimited response blocks as an OPEN set: any addon registers one, the host
   renders whatever is registered and learns nothing about any of them.

   ## Why this exists

   The FRONTIER block was first landed the wrong way: a named key on the
   activation provider's answer, a bespoke clause in that provider's
   sanitizer, and a dedicated line in the middleware's `cond->`. Adding a
   SECOND such block meant editing the host again. That is the shape the
   ecosystem exists to avoid, and config.edn already shows the right one, where
   a memory store is `{:milvus {:addon :hive-milvus ...}}` and hive-mcp core
   knows no backend (axiom 20260711221408-2ae3b6ae).

   So: a block is a registered emitter, and WHICH emitters exist follows from
   which addons are configured. Adding one is an addon plus a config entry, not
   a commit here.

   ## The contract

   An addon registers under a `block`-namespaced key:

       (ext/register! :block/frontier (fn [ctx] -> body-or-nil))

   `ctx` is the per-request view `{:tool-name :cues :caller-id}`, which is what
   the pre-existing generic channel (`:cu/piggyback-drain`, keyed by caller-id
   alone) could not offer: it is buffered, so it cannot compute anything from
   the call it is riding. A block that wants to react to THIS call needs the
   ctx, and that is the whole reason this is a second seam rather than a reuse.

   The key's NAME becomes the tag: `:block/frontier` renders `---FRONTIER---`.
   A nil or blank body renders nothing, so an emitter with nothing to say costs
   one function call.

   ## Budget belongs here, not in each emitter's good manners

   A registry makes blocks cheap to add, and cheap-to-add is how a tool
   response turns into noise the agent learns to skip. `max-blocks` and
   `max-body-chars` are enforced in this loop, once, for everyone.

   Total: an emitter that throws costs its own block and nothing else."
  (:require [clojure.string :as str]
            [hive-mcp.channel.activation :as activation]
            [hive-mcp.extensions.registry :as ext]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def key-namespace
  "Extension keys in this namespace are block emitters."
  "block")

(def max-blocks
  "Blocks one response may carry, after sorting. A response is a working
   surface, not a dashboard."
  6)

(def max-body-chars
  "Per-block body ceiling. An emitter that ignores its own size does not get to
   spend the whole response."
  4000)

(def max-response-chars
  "Total block chars one response may carry, across every emitter.

   `max-blocks` x `max-body-chars` is 24000, which is a ceiling no response
   should ever spend on commentary. This is the limit that actually binds."
  6000)

(defonce ^{:private true :doc "Rendered but undelivered blocks, by caller and emitter key."}
  pending-blocks (atom {}))

(def ^:dynamic *lane*
  "The lane a strict `render` delivers on: :mcp (the middleware, the default)
   or :headless (the piggyback tap, bound by `render-on-lane`). It is only
   recorded, so the other lane never repeats a block; it never changes what
   `render` answers."
  :mcp)

(defonce ^{:private true
           :doc "caller -> lane -> {:n order :seen #{[tag body-hash]}}: what each lane
                 delivered to a caller on its latest strict render."}
  delivered (atom {}))

(def max-delivered-callers
  "Callers whose latest deliveries are remembered for the cross-lane check;
   past it the oldest are forgotten."
  512)

(defn- record-delivered!
  "Record the [tag body] pairs a strict render delivered to `caller` on
   `*lane*`, ordered by a JVM-wide counter. Bounded to `max-delivered-callers`."
  [caller blks]
  (let [n (System/nanoTime)
        seen (into #{} (map (fn [[tag body]] [tag (hash body)])) blks)]
    (swap! delivered
           (fn [m]
             (let [m (assoc-in m [caller *lane*] {:n n :seen seen})]
               (if (<= (count m) max-delivered-callers)
                 m
                 (let [newest (fn [[_ by-lane]] (reduce max 0 (map :n (vals by-lane))))]
                   (into {} (take max-delivered-callers)
                         (sort-by (comp - newest) m)))))))))

(defn- delivered-elsewhere
  "[tag body-hash] pairs another lane delivered to `caller` after `lane`'s own
   latest delivery to it."
  [caller lane]
  (let [by-lane (get @delivered caller)
        mine (get-in by-lane [lane :n] Long/MIN_VALUE)]
    (into #{} (comp (remove (fn [[l _]] (= l lane)))
                    (filter (fn [[_ {:keys [n]}]] (> n mine)))
                    (mapcat (comp :seen val)))
          by-lane)))

(defn emitter-keys
  "Registered block-emitter keys, sorted, so block ORDER in a response is
   deterministic rather than a function of registration order."
  []
  (->> (ext/registered-keys)
       (filter #(= key-namespace (namespace %)))
       sort
       vec))

(m/=> emitter-keys [:=> [:cat] [:vector :keyword]])

(defn tag-of
  "Wire tag for an emitter key: `:block/frontier` -> \"FRONTIER\"."
  [k]
  (str/upper-case (name k)))

(m/=> tag-of [:=> [:cat [:or :keyword :string :symbol]] :string])

(defn- emit-one
  "[tag body] or nil. An emitter can return {:body string :attach! thunk}
   to commit only an intact, selected block. `attach!` returns false if the
   staged body is stale; that block must not be sent."
  [k ctx]
  (try
    (when-let [f (ext/get-extension k)]
      (when-let [body (f ctx)]
        (let [attach! (when (map? body) (:attach! body))
              s (if attach! (:body body) (if (string? body) body (pr-str body)))
              tag (tag-of k)]
          (when-not (str/blank? s)
            (if attach!
              (when (<= (count s) max-body-chars)
                (with-meta [tag s] {:attach! attach!}))
              [tag (if (> (count s) max-body-chars)
                     (str (subs s 0 max-body-chars) " ...[truncated]")
                     s)])))))
    (catch Throwable t
      (log/debug t "blocks: emitter" k "failed; its block is skipped")
      nil)))

(def ^:dynamic *stage-attachments?*
  "When true, leave staged blocks for the caller to commit on attachment."
  false)

(defn attach!
  "Commit a selected block to an answer. False means omit this block."
  [block]
  (if-let [commit! (:attach! (meta block))]
    (try (boolean (commit!))
         (catch Exception e
           (log/debug e "blocks: attachment failed for" (first block))
           false))
    true))

(m/=> attach! [:=> [:cat [:tuple :string :string]] :boolean])

(defn- cue-hits
  "How many of `cues` appear in `body`. The relevance signal for ordering."
  [body cues]
  (let [hay (str/lower-case (str body))]
    (count (filter (fn [c]
                     (let [s (str/lower-case (str c))]
                       (and (>= (count s) 3) (str/includes? hay s))))
                   cues))))

(def BlockCtx
  "The per-request view an emitter receives. Cues come as a set from the
   activation seam, or as any collection."
  [:maybe [:map
           [:tool-name {:optional true} :any]
           [:cues {:optional true} [:maybe [:or [:set :any] [:sequential :any]]]]
           [:caller-id {:optional true} :any]
           [:block-char-budget {:optional true} [:int {:min 1}]]]])

(def Blocks
  "Rendered blocks: [tag body] pairs."
  [:vector [:tuple :string :string]])

(defn render
  "`[[tag body] ...]` for every registered emitter that produced something.

   Three limits apply, in order: `max-body-chars` per emitter, `max-blocks`
   per response, and `max-response-chars` across the whole response.

   The response budget exists because the per-block cap alone is not one:
   `max-blocks` x `max-body-chars` is the real ceiling a response carries, and
   it is paid on EVERY call for the rest of the session (principle
   20260727233018-067f33a2), so a registry that makes blocks cheap to add
   needs a ceiling that does not grow with the number of addons installed.

   Blocks are ordered by how many of this call's `:cues` they mention before
   the budget is applied, so when something must be cut it is the block with
   the least to do with this call rather than the one whose key sorts last.
   The highest-ranked block is always kept, so a single large block degrades
   the response rather than emptying it. Never throws.

   A strict caller budget retains emitted blocks that cannot fit, including
   values produced by one-shot emitters, for that caller's next response."
  ([ctx] (render ctx max-response-chars false))
  ([ctx budget] (render ctx budget true))
  ([ctx budget strict?]
   (try
     (if (pos? budget)
       (let [caller (:caller-id ctx)
             keys (emitter-keys)
             saved (when (and strict? caller) (get @pending-blocks caller))
             ctx (assoc ctx :block-char-budget (min budget max-response-chars))
             emitted (into [] (comp (keep (fn [k]
                                        (when-let [blk (or (get saved k) (emit-one k ctx))]
                                          [k blk])))
                                    (take max-blocks)) keys)
             cues (:cues ctx)
             ordered (if (seq cues)
                       (vec (sort-by (fn [[_ [tag body]]] [(- (cue-hits body cues)) tag]) emitted))
                       emitted)
             [included deferred]
             (loop [more ordered acc [] rejected [] used 0]
               (if-let [[k [tag body :as blk]] (first more)]
                 (let [size (if strict?
                              (+ (count body) (* 2 (count tag)) 17)
                              (count body))]
                   (if (or (and (not strict?) (empty? acc))
                           (<= (+ used size) (min budget max-response-chars)))
                     (recur (rest more) (conj acc [k blk]) rejected (+ used size))
                     (recur (rest more) acc (conj rejected [k blk]) used)))
                 [acc rejected]))]
         (when (and strict? caller)
           (swap! pending-blocks (fn [m]
                                   (let [still (into {} (concat (remove (fn [[k _]]
                                                                        (some #(= k (first %)) included)) saved)
                                                                 ;; A staged emitter still owns its mail; rebuild from it next time.
                                                                 (remove (comp :attach! meta second) deferred)))]
                                     (if (seq still) (assoc m caller still) (dissoc m caller))))))
         (let [out (mapv second included)
               out (if *stage-attachments?* out (filterv attach! out))]
           (when (and strict? caller)
             (record-delivered! caller (filterv #(not (:attach! (meta %))) out)))
           out))
       [])
     (catch Throwable t
       (log/debug t "blocks: render failed; response carries no blocks")
       []))))

;; Never throws: a failure renders no blocks.
(m/=> render
      [:function
       [:=> [:cat BlockCtx] Blocks]
       [:=> [:cat BlockCtx :int] Blocks]
       [:=> [:cat BlockCtx :int :boolean] Blocks]])

;; -----------------------------------------------------------------------------
;; The headless lane: the same `render`, the same strict budget, time-bounded.
;; -----------------------------------------------------------------------------

(def lane-deadline-ms
  "Longest a tool answer on the headless lane waits for the block emitters.
   It is the bound the activation seam already gives an addon provider on
   every tool response (`activation/deadline-ms`), reused rather than invented."
  activation/deadline-ms)

(defonce ^{:private true :doc "caller -> blocks a lane render produced after its deadline."}
  late-blocks (atom {}))

(defonce ^{:private true :doc "callers whose lane render is still running."}
  in-flight (atom #{}))

(defn- deliver-on-lane
  "Skip cross-lane repeats. Commit staged blocks only on the returning lane."
  [lane caller blks elsewhere]
  (let [staged? #(:attach! (meta %))
        out (filterv (fn [[tag body :as blk]]
                       (if (staged? blk)
                         (or *stage-attachments?* (attach! blk))
                         (not (contains? elsewhere [tag (hash body)])))) blks)]
    (binding [*lane* lane] (record-delivered! caller (remove staged? out)))
    out))

(defn render-on-lane
  "Strict render for another lane. Late ordinary blocks are retained; staged
   blocks are rebuilt from their source on the next call. Never throws."
  ([lane ctx] (render-on-lane lane ctx max-response-chars))
  ([lane ctx budget]
   (try
     (let [caller (:caller-id ctx)]
       (if (or (nil? caller) (not (pos? budget)) (empty? (emitter-keys)))
         []
         (let [elsewhere (delivered-elsewhere caller lane)
               [old _] (swap-vals! late-blocks dissoc caller)]
           (if-let [late (get old caller)]
             (deliver-on-lane lane caller late elsewhere)
             (let [[running _] (swap-vals! in-flight conj caller)]
               (if (contains? running caller)
                 []
                 (let [fut (binding [*lane* lane *stage-attachments?* true]
                             (future (try (render ctx budget true)
                                          (finally (swap! in-flight disj caller)))))
                       blks (deref fut lane-deadline-ms ::late)]
                   (if (= ::late blks)
                     (do (future (let [b (filterv #(not (:attach! (meta %))) @fut)]
                                   (when (seq b)
                                     (swap! late-blocks update caller (fnil into []) b))))
                         [])
                     (deliver-on-lane lane caller blks elsewhere)))))))))
     (catch Throwable t
       (log/debug t "blocks: lane render failed; answer carries no blocks")
       []))))

(m/=> render-on-lane
      [:function
       [:=> [:cat :keyword BlockCtx] Blocks]
       [:=> [:cat :keyword BlockCtx :int] Blocks]])
