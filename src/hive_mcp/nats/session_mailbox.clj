(ns hive-mcp.nats.session-mailbox
  "Push delivery of a coordinator session's HIVE_INBOX mail.

   A coordinator session is bound to the listener of its OWN inbox the first
   time the host learns its identity (hive-mcp.spi.session observer :start,
   fired by the first tool call), with no `inbox arm` by the agent. The
   listener (hive-mcp.nats.inbox-consumer/consume!, a port here) moves every
   message into this session's mailbox. Three readers take from the mailbox,
   and only through `take!`, so each message is handed over EXACTLY ONCE
   whichever reader comes first:
     - the ---INBOX--- piggyback block on the session's next tool call
       (`render-block`, registered as :block/inbox in hive-mcp.channel.blocks)
     - a parked `ss wait` (hive-agent), woken by `park!` the moment mail lands
     - an explicit `inbox read`

   Delivery guarantee: the broker keeps a message unacked until the listener
   has stored it here (consume! acks after the handler returns), so mail sent
   before the session existed, or while it was unbound, arrives on bind. From
   the mailbox to the model it is AT-MOST-ONCE per hand-off: `take!` marks a
   message delivered as it is put in a tool result. A result the client drops
   does not lose the mail silently: the last `delivered-cap` delivered
   messages stay readable (`recent`, `inbox read recent=true`), each flagged
   delivered with the reader that took it.

   Strata (CPPB):
     Value objects  Mail, Binding, Reach
     Pure           inbox-of-caller, mail->wire, block-text, reach
     Ports          :consume (fn [inbox handler opts] -> stop-fn),
                    :now-ms (fn [] -> ms); `with-ports` swaps them in tests
     Boundary       bind!, unbind!, take!, park!, status, render-block,
                    install!"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.channel.blocks :as blocks]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.nats.inbox :as inbox]
            [hive-mcp.spi.session :as session]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; =============================================================================
;; Value objects
;; =============================================================================

(def Mail
  "One inbox message as the mailbox keeps it (hive-mcp.nats.inbox/Delivered)."
  [:map [:seq :int] [:id {:optional true} [:maybe :string]]
   [:from {:optional true} [:maybe :string]] [:body :any]
   [:meta {:optional true} [:maybe :map]] [:ts {:optional true} [:maybe :int]]])

(def Reach
  "What a sender can expect: :parked (a wait was woken now), :live (bound;
   the next tool call carries it), :stored-only (no listener in this host)."
  [:enum :parked :live :stored-only])

(def Caller
  "A caller id as the host passes it (`coordinator:<s>`, a ling id), or nil."
  [:maybe :string])

(def InboxId
  "A HIVE_INBOX id (`coordinator-<s>`)."
  :string)

(def Reader
  "Which reader took a message."
  [:enum :piggyback :wait :read])

(def DeliveredMail
  "A message `take!` handed over, kept readable by `recent`."
  (into Mail [[:delivered-by Reader] [:delivered-at :int]]))

(def WireMail
  "A message as the JSON a reader is handed (`mail->wire`)."
  [:map ["seq" :int] ["id" [:maybe :string]] ["from" [:maybe :string]]
   ["time" [:maybe :int]] ["body" :any] ["meta" {:optional true} :map]])

(def CallerMail
  "A wire message handed to a caller (`take-for-caller!`): it also names
   its inbox and how to reply."
  (into WireMail [["reply" :string] ["inbox" InboxId]]))

(def Taken
  "What one `take!` handed over and how many stay pending."
  [:map [:mail [:vector Mail]] [:remaining [:int {:min 0}]]])

(def Binding
  "The answer of `bind!`: bound (and whether this call created the
   listener), or not bound and why."
  [:or
   [:map [:bound? [:= true]] [:inbox InboxId] [:created? :boolean]]
   [:map [:bound? [:= false]] [:inbox {:optional true} InboxId]
    [:reason [:enum :not-a-coordinator-session :listener-failed]]
    [:error {:optional true} [:maybe :string]]]])

(def Release
  "The answer of `unbind!`: the caller's inbox (nil for no inbox) and
   whether a bound listener was released."
  [:map [:inbox [:maybe InboxId]] [:released? :boolean]])

(def Status
  "The binding of one inbox as `status` reports it."
  [:map [:bound? :boolean] [:pending [:int {:min 0}]]
   [:delivered-kept [:int {:min 0}]] [:parked [:int {:min 0}]]
   [:bound-since {:optional true} :int]
   [:listener {:optional true} :keyword]
   [:caller {:optional true} :string]])

(def Ports
  "The swappable effects: :consume (fn [inbox handler opts] -> stop-fn),
   :now-ms (fn [] -> ms). Either may be absent (the default stays)."
  [:map [:consume {:optional true} ifn?] [:now-ms {:optional true} ifn?]])

(def delivered-cap
  "Delivered messages kept readable per inbox."
  50)

(def block-budget
  "Chars of mail one ---INBOX--- block carries. Under channel.blocks'
   per-body cap, so a block is never truncated by the renderer: mail that
   does not fit stays pending for the next call."
  3600)

;; =============================================================================
;; Pure
;; =============================================================================

(defn inbox-of-caller
  "The inbox id a caller reads: a coordinator lane that names a session
   (`coordinator:<s>`, `coordinator:<s>-<project>`) reads
   `coordinator-<s>`; any other id nil (lings have their own transport)."
  [caller]
  (when-let [s (audience/coordinator-session caller)]
    (inbox/safe-encode-inbox-id (str "coordinator:" s))))

(m/=> inbox-of-caller [:=> [:cat :any] [:maybe InboxId]])

(defn mail->wire
  "A message as the JSON a reader is handed."
  [{:keys [id from body meta ts] :as mail}]
  (cond-> {"seq" (:seq mail) "id" id "from" from "time" ts "body" body}
    (seq meta) (assoc "meta" meta)))

(m/=> mail->wire [:=> [:cat Mail] WireMail])

(defn reply-hint
  "One line telling the reader how to answer `from`."
  [from]
  (if (str/blank? (str from))
    "reply: the sender did not name itself"
    (str "reply: swarm inbox send to=" from " body=...")))

(m/=> reply-hint [:=> [:cat :any] :string])

(defn- mail-text [mail]
  (str (json/write-str (mail->wire mail)) "\n" (reply-hint (:from mail))))

(defn fit-block
  "Pure: split `mails` (oldest first) into [taken rest] where `taken` is the
   longest prefix whose rendered text fits `budget` chars. The first message
   is always taken, so one large message cannot block the mailbox forever."
  [mails budget]
  (loop [[x & more :as todo] mails used 0 taken []]
    (if (nil? x)
      [taken []]
      (let [n (inc (count (mail-text x)))]
        (if (or (empty? taken) (<= (+ used n) budget))
          (recur more (+ used n) (conj taken x))
          [taken (vec todo)])))))

(m/=> fit-block [:=> [:cat [:sequential Mail] :int]
                 [:tuple [:vector Mail] [:vector Mail]]])

(defn block-text
  "Pure: the body of an ---INBOX--- block for `inbox-id` and `mails`, or nil."
  [inbox-id mails remaining]
  (when (seq mails)
    (str (count mails) " inbox message(s) for " inbox-id
         (when (pos? remaining) (str " (" remaining " more on your next call)"))
         ":\n"
         (str/join "\n" (map mail-text mails)))))

(m/=> block-text [:=> [:cat InboxId [:sequential Mail] :int] [:maybe :string]])

(defn reach
  "Pure: what a sender to `inbox-id` can expect from `mailbox` (or nil)."
  [mailbox]
  (cond
    (and (:bound? mailbox) (pos? (or (:parked mailbox) 0))) :parked
    (:bound? mailbox) :live
    :else :stored-only))

(m/=> reach [:=> [:cat [:maybe :map]] Reach])

;; =============================================================================
;; Ports
;; =============================================================================

(defn- default-consume [id handler opts]
  ((requiring-resolve 'hive-mcp.nats.inbox-consumer/consume!) id handler opts))

(def ^:private default-ports
  {:consume default-consume
   :now-ms  #(System/currentTimeMillis)})

(defonce ^:private ports* (atom default-ports))

(defn with-ports
  "Run (f) with `ports` merged over the defaults; restores them after. The
   test seam: :consume (fn [inbox handler opts] -> stop-fn) and :now-ms.
   Answers what (f) answers."
  [ports f]
  (let [old @ports*]
    (reset! ports* (merge default-ports ports))
    (try (f) (finally (reset! ports* old)))))

;; (f) is the caller's thunk; its answer is passed through untouched
(m/=> with-ports [:=> [:cat Ports ifn?] :any])

;; =============================================================================
;; Boundary: state
;; =============================================================================

;; {inbox-id {:inbox :caller :bound? :bound-since :listener :stop!
;;            :pending [Mail] :delivered [Mail+] :seen #{seq} :parked n
;;            :monitor Object}}
(defonce ^:private mailboxes* (atom {}))

(defn reset-all!
  "Stop every listener and forget every mailbox. Test seam."
  []
  (doseq [[_ {:keys [stop!]}] @mailboxes*]
    (when stop! (try (stop!) (catch Throwable _ nil))))
  (reset! mailboxes* {})
  nil)

(m/=> reset-all! [:=> [:cat] :nil])

(defn- ensure-box [m id]
  (if (get m id)
    m
    (assoc m id {:inbox id :pending [] :delivered [] :seen #{} :parked 0
                 :bound? false :monitor (Object.)})))

(defn- notify! [id]
  (when-let [mon (get-in @mailboxes* [id :monitor])]
    (locking mon (.notifyAll ^Object mon))))

(defn- offer!
  "Listener handler body: store `mail` once (a broker redelivery of a seq
   already seen is dropped) and wake any parked reader. Answers :ack."
  [id mail]
  (swap! mailboxes*
         (fn [m]
           (let [m (ensure-box m id)]
             (if (contains? (get-in m [id :seen]) (:seq mail))
               m
               (-> m
                   (update-in [id :pending] conj mail)
                   (update-in [id :seen] conj (:seq mail)))))))
  (notify! id)
  :ack)

(defn bind!
  "Bind `caller` (a coordinator session id) to the listener of its own
   inbox. Idempotent: a bound inbox keeps its listener and its bound-since;
   a reconnect of the same session is a no-op. Mail the broker holds for the
   inbox (sent before the session existed, or while unbound) is delivered by
   the new listener. -> {:bound? bool :inbox id :created? bool} or
   {:bound? false :reason kw}."
  [caller]
  (if-let [id (inbox-of-caller caller)]
    (let [{:keys [consume now-ms]} @ports*
          [old _] (swap-vals! mailboxes*
                              (fn [m]
                                (let [m (ensure-box m id)]
                                  (if (get-in m [id :bound?])
                                    m
                                    (update m id assoc :bound? true :caller caller
                                            :bound-since (now-ms)
                                            :listener :nats-durable-consumer)))))]
      (if (get-in old [id :bound?])
        {:bound? true :inbox id :created? false}
        (try
          (let [stop! (consume id #(offer! id %) {})]
            (swap! mailboxes* assoc-in [id :stop!] stop!)
            (log/info "[session-mailbox] bound" caller "to inbox" id)
            {:bound? true :inbox id :created? true})
          (catch Throwable t
            (swap! mailboxes* update id assoc :bound? false)
            {:bound? false :inbox id :reason :listener-failed :error (.getMessage t)}))))
    {:bound? false :reason :not-a-coordinator-session}))

(m/=> bind! [:=> [:cat Caller] Binding])

(defn unbind!
  "Release `caller`'s listener (session end). Undelivered mail stays in the
   mailbox and is handed over on the next bind. -> {:inbox id :released? bool}."
  [caller]
  (if-let [id (inbox-of-caller caller)]
    (let [[old _] (swap-vals! mailboxes*
                              (fn [m] (if (get m id)
                                        (update m id assoc :bound? false :stop! nil)
                                        m)))
          stop! (get-in old [id :stop!])]
      (when stop! (try (stop!) (catch Throwable _ nil)))
      (notify! id)
      {:inbox id :released? (boolean (get-in old [id :bound?]))})
    {:inbox nil :released? false}))

(m/=> unbind! [:=> [:cat Caller] Release])

(defn take!
  "Hand over undelivered mail of inbox `id`, oldest first, marking it
   delivered by `reader` (a keyword: :piggyback, :wait, :read). With
   `budget` (chars) only the prefix `fit-block` admits is taken. Each message
   is taken by exactly one call. -> {:mail [Mail] :remaining n}."
  ([id reader] (take! id reader nil))
  ([id reader budget]
   (let [now ((:now-ms @ports*))
         out (volatile! nil)]
     (swap! mailboxes*
            (fn [m]
              (let [pending (get-in m [id :pending])]
                (if (empty? pending)
                  (do (vreset! out {:mail [] :remaining 0}) m)
                  (let [[taken rest] (if budget (fit-block pending budget) [(vec pending) []])
                        marked (mapv #(assoc % :delivered-by reader :delivered-at now) taken)]
                    (vreset! out {:mail taken :remaining (count rest)})
                    (-> m
                        (assoc-in [id :pending] rest)
                        (update-in [id :delivered]
                                   #(vec (take-last delivered-cap (into % marked))))))))))
     @out)))

(m/=> take! [:function
             [:=> [:cat InboxId Reader] Taken]
             [:=> [:cat InboxId Reader [:maybe :int]] Taken]])

(defn park!
  "Block up to `ms` until inbox `id` has undelivered mail (or is unbound).
   Returns at once when mail is already pending. Counted as parked while it
   blocks, so a sender's `reach` says :parked. -> true when mail is pending."
  [id ms]
  (swap! mailboxes* ensure-box id)
  (let [mon ^Object (get-in @mailboxes* [id :monitor])
        pending? #(seq (get-in @mailboxes* [id :pending]))]
    (if (or (pending?) (not (pos? ms)))
      (boolean (pending?))
      (do (swap! mailboxes* update-in [id :parked] inc)
          (try
            (locking mon
              (when-not (pending?) (.wait mon (long ms))))
            (finally (swap! mailboxes* update-in [id :parked] dec)))
          (boolean (pending?))))))

(m/=> park! [:=> [:cat InboxId :int] :boolean])

(defn recent
  "The last delivered messages of inbox `id`, flagged with who took them."
  [id]
  (vec (get-in @mailboxes* [id :delivered])))

(m/=> recent [:=> [:cat InboxId] [:vector DeliveredMail]])

(defn status
  "The binding of inbox `id`: bound?, bound-since, listener kind, caller,
   pending, delivered (kept), parked readers. nil when no mailbox."
  [id]
  (when-let [b (get @mailboxes* id)]
    (cond-> {:bound? (:bound? b) :pending (count (:pending b))
             :delivered-kept (count (:delivered b)) :parked (:parked b)}
      (:bound-since b) (assoc :bound-since (:bound-since b))
      (:listener b) (assoc :listener (:listener b))
      (:caller b) (assoc :caller (:caller b)))))

(m/=> status [:=> [:cat InboxId] [:maybe Status]])

(defn reach-of
  "`reach` of inbox `id` now."
  [id]
  (reach (get @mailboxes* id)))

(m/=> reach-of [:=> [:cat InboxId] Reach])

;; =============================================================================
;; Caller-keyed helpers (the hive-agent `ss wait` mail port resolves these)
;; =============================================================================

(defn take-for-caller!
  "Wire-shaped mail for `caller`'s inbox, taken by `reader`; [] when the
   caller has no inbox or no mail."
  ([caller] (take-for-caller! caller :wait))
  ([caller reader]
   (if-let [id (inbox-of-caller caller)]
     (mapv #(assoc (mail->wire %) "reply" (reply-hint (:from %)) "inbox" id)
           (:mail (take! id reader)))
     [])))

(m/=> take-for-caller! [:function
                        [:=> [:cat Caller] [:vector CallerMail]]
                        [:=> [:cat Caller Reader] [:vector CallerMail]]])

(defn park-for-caller!
  "`park!` on `caller`'s inbox; false at once for a caller with none."
  [caller ms]
  (if-let [id (inbox-of-caller caller)]
    (park! id (long ms))
    false))

(m/=> park-for-caller! [:=> [:cat Caller :int] :boolean])

;; =============================================================================
;; Piggyback block
;; =============================================================================

(defn render-block
  "The :block/inbox emitter: the ---INBOX--- body for the calling session,
   taking (and so delivering) what fits `block-budget`; nil when none."
  [{:keys [caller-id]}]
  (when-let [id (inbox-of-caller caller-id)]
    (when (seq (get-in @mailboxes* [id :pending]))
      (let [{:keys [mail remaining]} (take! id :piggyback block-budget)]
        (block-text id mail remaining)))))

;; the ctx every block emitter is handed (only :caller-id is read)
(m/=> render-block [:=> [:cat blocks/BlockCtx] [:maybe :string]])

;; =============================================================================
;; Install: the session-lifecycle hook
;; =============================================================================

(def observer-key ::auto-bind)

(defn install!
  "Hook the mailbox onto the session lifecycle and the piggyback blocks.
   Idempotent. Every coordinator session the host already knows is bound
   now; every later one is bound on its first call (:start), and released on
   `hive-mcp.spi.session/record-session-end!` (:end)."
  []
  (session/add-session-observer! observer-key {:start #(bind! %)
                                               :end   (fn [id _reason] (unbind! id))})
  (ext/register! :block/inbox #'render-block)
  (doseq [id (session/known-sessions)]
    (when (inbox-of-caller id) (bind! id)))
  {:installed? true})

(m/=> install! [:=> [:cat] [:map [:installed? [:= true]]]])

(defn uninstall!
  "Undo `install!` and release every listener. Returns nil."
  []
  (session/remove-session-observer! observer-key)
  (reset-all!)
  nil)

(m/=> uninstall! [:=> [:cat] :nil])
