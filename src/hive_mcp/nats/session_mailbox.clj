(ns hive-mcp.nats.session-mailbox
  "Push delivery of a coordinator session's HIVE_INBOX mail.

   A coordinator session is bound to the listener of its OWN inbox the first
   time the host learns its identity (hive-mcp.spi.session observer :start,
   fired by the first tool call), with no `inbox arm` by the agent. The
   listener (hive-mcp.nats.inbox-consumer/consume!, a port here) moves every
   message into this session's mailbox. The first full hand-off wins across
   three readers, with targeted replay available while the message is kept:
     - the ---INBOX--- piggyback block on the session's next tool call
       (`render-block`, registered as :block/inbox in hive-mcp.channel.blocks)
     - a parked `ss wait` (hive-agent), woken by `park!` the moment mail lands
     - an explicit `inbox read`

   Delivery guarantee: the broker keeps a message unacked until a READER has
   taken it from here. The listener answers :hold (inbox-consumer), keeps the
   message's broker ack handle beside it, and `take!` acks what it hands
   over. Mail sent before the session existed, or while it was unbound,
   arrives on bind; mail this host held undelivered when it died is
   redelivered by the broker (after the durable's ack wait) to the listener
   of the next host. The price: a held message is redelivered once per ack
   wait while it waits (dropped here as a seq already seen, its handle
   refreshed), and the inbox's ack-pending grows with its unread mail.
   Piggyback rendering stages without taking mail. Attaching the whole block
   records the session and time, then acknowledges the whole messages. An
   oversized message gets a notice and remains pending for explicit read.
   These are server hand-offs, not proof of client display. The most recent
   `delivered-cap` full hand-offs stay readable on this host.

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
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Value objects
;; =============================================================================

(def Mail
  "One inbox message as the mailbox keeps it (hive-mcp.nats.inbox/Delivered)."
  [:map [:seq :int] [:id {:optional true} [:maybe :string]]
   [:from {:optional true} [:maybe :string]] [:body :any]
   [:meta {:optional true} [:maybe :map]] [:ts {:optional true} [:maybe :int]]])

(def Reach
  "Listener state at send time: :parked (a wait is registered), :live
   (listener bound), or :stored-only (no listener in this host)."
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
   [:held {:optional true} [:int {:min 0}]]
   [:listener {:optional true} :keyword]
   [:caller {:optional true} :string]])

(def DeliveryStatus
  "What this host knows about one sequence (`delivery-status`), by :state."
  (let [base [:map [:inbox InboxId] [:seq :int] [:id [:maybe :string]]
              [:client-display-confirmed? [:= false]] [:note :string]]]
    [:or
     (into base [[:state [:= "attached-whole"]] [:session :string] [:attached-at :int]])
     (into base [[:state [:= "attached-cut"]] [:session :string] [:attached-at :int]
                 [:reader {:optional true} Reader] [:handed-at {:optional true} :int]])
     (into base [[:state [:= "handed-to-reader"]] [:reader Reader] [:handed-at :int]])
     (into base [[:state [:= "waiting"]]])
     (into base [[:state [:= "unknown"]] [:reason :string]])]))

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
;;            :handles {seq {:ack! f :nak! f}} :monitor Object}}
;; :handles holds the broker handles of every pending message the listener
;; answered :hold for: `take!` acks one once it is handed over, `unbind!`
;; naks every one still pending (the broker hands them to the next reader).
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
                 :handles {} :bound? false :monitor (Object.)})))

(defn- notify! [id]
  (when-let [mon (get-in @mailboxes* [id :monitor])]
    (locking mon (.notifyAll ^Object mon))))

(defn- pending-seq? [box s]
  (boolean (some #(= s (:seq %)) (:pending box))))

(defn- offer!
  "Listener handler body: store `mail` once and wake any parked reader.
   Mail that carries its broker ack (`(:ack! (meta mail))`, set by
   inbox-consumer) is held: its handle is kept for `take!` and the answer
   is :hold, so the broker keeps it until a reader takes it. A redelivery
   of a seq still pending refreshes the handle and is held again; one of a
   seq already delivered is acked (its earlier ack was lost). Mail without
   a handle is acked at once (:ack), as before."
  [id mail]
  (let [s     (:seq mail)
        ack!  (:ack! (meta mail))
        h     (when ack! {:ack! ack! :nak! (:nak! (meta mail))})
        [old] (swap-vals! mailboxes*
                          (fn [m]
                            (let [m   (ensure-box m id)
                                  box (get m id)]
                              (cond
                                (not (contains? (:seen box) s))
                                (cond-> (-> m
                                            (update-in [id :pending] conj (with-meta mail nil))
                                            (update-in [id :seen] conj s))
                                  h (assoc-in [id :handles s] h))

                                (and h (pending-seq? box s))
                                (assoc-in m [id :handles s] h)

                                :else m))))
        box   (get old id)
        held? (and ack! (or (not (contains? (:seen box) s)) (pending-seq? box s)))]
    (notify! id)
    (if held? :hold :ack)))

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

(defn- release-held
  "Pure over one mailbox: drop the pending mail the broker still holds (it
   has a handle), so the broker is its one keeper while nobody listens."
  [box]
  (let [held (set (keys (:handles box)))]
    (-> box
        (update :pending #(vec (remove (comp held :seq) %)))
        (update :seen #(reduce disj % held))
        (assoc :handles {}))))

(defn unbind!
  "Release `caller`'s listener (session end, idle sweep). Held mail (not yet
   taken, still unacked at the broker) is nak'd back to the broker, so the
   next reader (a rebind, or an `inbox read` of the durable) gets it once.
   Mail without a broker handle stays here for the next bind.
   -> {:inbox id :released? bool}."
  [caller]
  (if-let [id (inbox-of-caller caller)]
    (let [[old _] (swap-vals! mailboxes*
                              (fn [m] (if (get m id)
                                        (update m id #(-> (release-held %)
                                                          (assoc :bound? false :stop! nil)))
                                        m)))
          stop! (get-in old [id :stop!])]
      (when stop! (try (stop!) (catch Throwable _ nil)))
      (doseq [{:keys [nak!]} (vals (get-in old [id :handles]))]
        (when nak! (try (nak!) (catch Throwable _ nil))))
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
                        marked (mapv #(assoc % :delivered-by reader :delivered-at now) taken)
                        seqs   (map :seq taken)]
                    (vreset! out {:mail taken :remaining (count rest)
                                  :acks (keep #(get-in m [id :handles % :ack!]) seqs)})
                    (-> m
                        (assoc-in [id :pending] rest)
                        (update-in [id :handles] #(apply dissoc % seqs))
                        (update-in [id :delivered]
                                   #(vec (take-last delivered-cap (into % marked))))))))))
     ;; ack after the swap: the message is handed over, the broker may drop
     ;; it. A failed ack is redelivered later and acked by `offer!`.
     (doseq [ack! (:acks @out)]
       (try (ack!) (catch Throwable t
                     (log/debug "[session-mailbox] ack failed for" id (.getMessage t)))))
     (dissoc @out :acks))))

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
      (seq (:handles b)) (assoc :held (count (:handles b)))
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

(defn- cut-notice [id mail]
  (str "Message body omitted (too large for INBOX): seq=" (:seq mail)
       (when (and (:id mail) (<= (count (:id mail)) 128))
         (str " id=" (pr-str (:id mail))))
       ". Read it whole: swarm inbox read inbox=" id " seq=" (:seq mail)))

(defn- block-plan [id pending answer-budget]
  (let [ceiling (min block-budget blocks/max-body-chars)
        budget (min ceiling answer-budget)
        eligible (into [] (remove :cut-at) pending)
        header (fn [n remaining]
                 (str n " inbox message(s) for " id
                      (when (pos? remaining) (str " (" remaining " more waiting)"))
                      ":\n"))
        render (fn [n lines] (str (header n (- (count eligible) n)) (str/join "\n" lines)))]
    (loop [[mail & more] eligible selected [] lines []]
      (let [n (count selected)
            plan (fn [] (when (pos? n) {:body (render n lines) :selected selected}))]
        (if-not mail
          (plan)
          (let [whole (mail-text mail)
                cut? (> (+ (count (header 1 0)) (count whole)) ceiling)
                line (if cut? (cut-notice id mail) whole)
                next-lines (conj lines line)
                ;; At the boundary, keep a whole message rather than a count hint.
                fits? (<= (count (render (inc n) next-lines)) budget)]
            (cond
              fits? (recur more (conj selected [mail cut?]) next-lines)
              (and (zero? n) (<= (+ (count (header 1 0)) (count line)) budget))
              {:body (str (header 1 0) line) :selected [[mail cut?]]}
              :else (plan))))))))

(defn- attach-mail! [id monitor caller selected]
  (let [now ((:now-ms @ports*))
        planned (into {} (map (fn [[mail cut?]] [(:seq mail) [mail cut?]])) selected)
        whole (into #{} (keep (fn [[mail cut?]] (when-not cut? (:seq mail)))) selected)]
    (loop []
      (let [old @mailboxes*
            box (get old id)
            pending (:pending box)]
        (if (and (identical? monitor (:monitor box))
                 (= (mapv first selected) (filterv #(contains? planned (:seq %)) pending)))
          (let [marked (mapv #(assoc % :delivered-by :piggyback :delivered-at now
                                     :attached-session caller)
                             (filter #(whole (:seq %)) pending))
                retained (into [] (comp (remove #(whole (:seq %)))
                                         (map #(if (contains? planned (:seq %))
                                                 (assoc % :cut-at now :cut-session caller)
                                                 %))) pending)
                next (-> box
                         (assoc :pending retained)
                         (update :handles #(apply dissoc % whole))
                         (update :delivered #(vec (take-last delivered-cap (into % marked)))))]
            (if (compare-and-set! mailboxes* old (assoc old id next))
              (do (doseq [s whole :let [ack! (get-in box [:handles s :ack!])] :when ack!]
                    (try (ack!) (catch Throwable t
                                  (log/debug "[session-mailbox] ack failed for" id (.getMessage t)))))
                  true)
              (recur)))
          false)))))

(defn- find-seq [messages s]
  (some #(when (= s (:seq %)) %) messages))

(defn read-by-seq!
  "Take one pending message, or replay one recent full hand-off. Other mail
   is not drained. A previously attached cut notice stays in the receipt."
  [id s]
  (let [now ((:now-ms @ports*))]
    (loop []
      (let [old @mailboxes*
            {:keys [pending delivered handles] :as box} (get old id)]
        (if-let [mail (find-seq pending s)]
          (let [marked (assoc mail :delivered-by :read :delivered-at now)
                next (assoc box
                            :pending (filterv #(not= s (:seq %)) pending)
                            :delivered (vec (take-last delivered-cap (conj delivered marked)))
                            :handles (dissoc handles s))]
            (if (compare-and-set! mailboxes* old (assoc old id next))
              (do (when-let [ack! (get-in handles [s :ack!])]
                    (try (ack!) (catch Throwable t
                                  (log/debug "[session-mailbox] ack failed for" id (.getMessage t)))))
                  marked)
              (recur)))
          (find-seq delivered s))))))

(m/=> read-by-seq! [:=> [:cat InboxId :int] [:maybe DeliveredMail]])

(defn delivery-status
  "This host's evidence about a sequence. Never infers client display."
  [id s]
  (let [{:keys [pending delivered]} (get @mailboxes* id)
        {:keys [cut-at cut-session delivered-at delivered-by attached-session] :as mail}
        (or (find-seq pending s) (find-seq delivered s))]
    (merge {:inbox id :seq s :id (:id mail)
            :client-display-confirmed? false
            :note "Client display is not confirmed by the server."}
           (cond
             attached-session {:state "attached-whole" :session attached-session :attached-at delivered-at}
             cut-at (cond-> {:state "attached-cut" :session cut-session :attached-at cut-at}
                      delivered-by (assoc :reader delivered-by :handed-at delivered-at))
             delivered-by {:state "handed-to-reader" :reader delivered-by :handed-at delivered-at}
             mail {:state "waiting"}
             :else {:state "unknown" :reason "No receipt for this sequence in this host's mailbox."}))))

(m/=> delivery-status [:=> [:cat InboxId :int] DeliveryStatus])

(defn render-block
  "Stage an intact INBOX block. The selected answer commits its snapshot;
   a concurrent reader or another lane can make that snapshot stale."
  [{:keys [caller-id block-char-budget]}]
  (when-let [id (inbox-of-caller caller-id)]
    (let [{:keys [pending monitor]} (get @mailboxes* id)
          budget (if block-char-budget (- block-char-budget (* 2 (count "INBOX")) 17) block-budget)]
      (when (pos? budget)
        (when-let [{:keys [body selected]} (block-plan id pending budget)]
          {:body body :attach! #(attach-mail! id monitor caller-id selected)})))))

(m/=> render-block [:=> [:cat blocks/BlockCtx] [:maybe [:map [:body :string] [:attach! ifn?]]]])

;; =============================================================================
;; Idle sweep: the per-session end signal
;; =============================================================================

(def idle-ms
  "A coordinator session with no request for this long is ended by the
   sweep, which releases its listener. Its mail is not lost: held mail goes
   back to the broker, and the session's next call binds it again."
  (* 30 60 1000))

(def sweep-every-ms
  "How often the idle sweep runs."
  60000)

(defn sweep-idle!
  "End (`hive-mcp.spi.session/record-session-end!`, reason :idle) every
   coordinator session idle for `idle` ms at `now`, unless a reader is
   parked on its inbox (a running `ss wait` is a live session). The :end
   observer releases its listener. Answers the ids ended."
  [now idle]
  (into #{}
        (filter (fn [sid]
                  (when-let [id (inbox-of-caller sid)]
                    (and (not (pos? (or (get-in @mailboxes* [id :parked]) 0)))
                         (session/record-session-end! sid :idle)))))
        (session/idle-sessions now idle)))

(m/=> sweep-idle! [:=> [:cat session/EpochMs session/IdleMs] [:set session/SessionId]])

(defonce ^:private sweeper* (atom nil))

(defn- start-sweeper! []
  (when-not @sweeper*
    (let [ex (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
              (reify java.util.concurrent.ThreadFactory
                (newThread [_ r]
                  (doto (Thread. ^Runnable r "hive-session-mailbox-idle-sweep")
                    (.setDaemon true)))))]
      (.scheduleWithFixedDelay
       ex
       ^Runnable (fn []
                   (try (let [ended (sweep-idle! (System/currentTimeMillis) idle-ms)]
                          (when (seq ended)
                            (log/info "[session-mailbox] idle sweep ended" ended)))
                        (catch Throwable t
                          (log/warn "[session-mailbox] idle sweep failed:" (.getMessage t)))))
       (long sweep-every-ms) (long sweep-every-ms)
       java.util.concurrent.TimeUnit/MILLISECONDS)
      (reset! sweeper* ex))))

(defn- stop-sweeper! []
  (when-let [^java.util.concurrent.ExecutorService ex @sweeper*]
    (.shutdownNow ex)
    (reset! sweeper* nil)))

;; =============================================================================
;; Install: the session-lifecycle hook
;; =============================================================================

(def observer-key ::auto-bind)

(defn install!
  "Hook the mailbox onto the session lifecycle and the piggyback blocks.
   Idempotent. Every coordinator session the host already knows is bound
   now; every later one is bound on its first call (:start), and released on
   `hive-mcp.spi.session/record-session-end!` (:end): at host shutdown, and
   when the idle sweep (`sweep-idle!`, every `sweep-every-ms`) finds it idle."
  []
  (session/add-session-observer!
   observer-key
   {:start #(bind! %)
    :end (fn [caller _reason]
           (when-let [id (inbox-of-caller caller)]
             ;; A project-suffixed lane can end while another lane still
             ;; uses the same session token and listener.
             (when-not (some #(= id (inbox-of-caller %)) (session/known-sessions))
               (unbind! caller))))})
  (ext/register! :block/inbox #'render-block)
  (start-sweeper!)
  (doseq [id (session/known-sessions)]
    (when (inbox-of-caller id) (bind! id)))
  {:installed? true})

(m/=> install! [:=> [:cat] [:map [:installed? [:= true]]]])

(defn uninstall!
  "Undo `install!` and release every listener. Returns nil."
  []
  (session/remove-session-observer! observer-key)
  (stop-sweeper!)
  (reset-all!)
  nil)

(m/=> uninstall! [:=> [:cat] :nil])
