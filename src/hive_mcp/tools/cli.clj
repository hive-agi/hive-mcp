(ns hive-mcp.tools.cli
  "CLI-style subcommand dispatcher for consolidated tools.

   Supports n-depth nested handler trees via parse-command + resolve-handler.
   Single-word commands remain backward compatible."
  (:require [hive-mcp.tools.core :as core :refer [mcp-error]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.dispatch.handler :as dispatch]
            [hive-mcp.addons.boot-health :as boot-health]
            [hive-mcp.tools.op-outcome :as op-outcome]
            [hive-mcp.dispatch.verbs :as verbs]
            [malli.core :as m]
            [hive-mcp.dispatch.lazy :as lazy]
            [hive-mcp.resilience.swallow :as swallow]))

;; =============================================================================
;; Command Normalization
;; =============================================================================

(defn- normalize-command
  "Normalize command to string. Handles keyword, string, or nil."
  [command]
  (cond
    (keyword? command) (name command)
    (string? command) command
    :else nil))

;; =============================================================================
;; Help Formatting (supports nested trees)
;; =============================================================================

(defn- collect-command-paths
  "Collect all command paths from a handler tree.
   Returns a seq of keyword vectors like [[:status] [:status :list]].
   Skips :_handler entries but includes parent path when :_handler exists.

   Classifies each value through `dispatch/current`, so a var-registered
   handler is LISTED rather than silently dropped. Before that it fell through
   to the `:else acc` arm — help omitted the command and nothing said why,
   which is the quiet half of the cost of registering by var."
  [handlers prefix]
  (reduce-kv
   (fn [acc k v]
     (if (= k :_handler)
       acc
       (let [node (dispatch/current v)]
         (cond
           (dispatch/handler? v)
           (conj acc (conj prefix k))

           (map? node)
           (let [nested (collect-command-paths node (conj prefix k))
                 ;; If subtree has _handler, also list the parent path as valid
                 with-default (if (contains? node :_handler)
                                (into [(conj prefix k)] nested)
                                nested)]
             (into acc with-default))

           :else acc))))
   [] (dispatch/current handlers)))

(defn format-help
  "Format help text listing all available commands.
   Supports nested handler trees - shows full command paths."
  [handlers]
  (let [paths (collect-command-paths handlers [])
        sorted (sort-by #(str/join " " (map name %)) paths)]
    (str "Available commands:\n"
         (str/join "\n" (map #(str "  - " (str/join " " (map name %)))
                             sorted)))))

;; =============================================================================
;; Documented Help (the ::command-docs port)
;;
;; A tree may carry, in its metadata, ::command-docs: a 0-arity fn answering
;; {"<command>" CommandDoc}. hive-mcp.tools.composite fills it from the SAME
;; data the advertised schema is built from (a core tool's inputSchema and
;; each addon contribution's :summary/:description/:params), so help never
;; keeps a second hand-written copy. A tree without the port answers the
;; bare `format-help` listing, exactly as before.
;; =============================================================================

(def ConditionalBound
  "A bound on :param that holds only while every param of :when has the
   given value: any JSON-schema bound key (:minimum, :maximum, :maxLength,
   :maxItems, ...) or :enum, plus an optional :note."
  [:map
   [:param :string]
   [:when [:map-of :string :any]]
   [:note {:optional true} [:maybe :string]]])

(def CommandDoc
  "What help knows about one command. :params are JSON-schema properties
   (name -> spec), :required the param names a call needs, :example a literal
   call that replaces the synthesized one, :source who answers it (\"core\" or
   an addon id), :replaces the source it overrides, :leaf? true when
   `<command> help` is answered here rather than routed to the command (an
   opaque subdomain answers its own help).

   Constraints one param spec cannot state, as data:
     :exclusive    groups of params a call must not send together,
                   e.g. [[\"allowed_domains\" \"blocked_domains\"]]
     :conditional  bounds that hold only while other params have a value,
                   e.g. [{:param \"max_results\" :when {\"scrape_results\" true}
                          :maximum 3}] (any JSON-schema bound key, or :enum)
     :examples     more than one literal call; wins over :example."
  [:map
   [:summary {:optional true} [:maybe :string]]
   [:params {:optional true} [:maybe :map]]
   [:required {:optional true} [:maybe [:sequential :any]]]
   [:example {:optional true} [:maybe :string]]
   [:examples {:optional true} [:maybe [:sequential :string]]]
   [:exclusive {:optional true} [:maybe [:sequential [:sequential :string]]]]
   [:conditional {:optional true} [:maybe [:sequential ConditionalBound]]]
   [:source {:optional true} :any]
   [:replaces {:optional true} :any]
   [:leaf? {:optional true} [:maybe :boolean]]])

(def ^:private full-help-max-commands
  "Root help prints every param of every command up to this many commands;
   past it, one line per command and `<command> help` for the params, so a
   40-verb root does not answer pages."
  12)

(def ^:private bound-keys
  [[:minimum "min "] [:maximum "max "] [:minLength "min length "]
   [:maxLength "max length "] [:minItems "min items "] [:maxItems "max items "]
   [:pattern "pattern "]])

(defn- prop-get
  "K of a JSON-schema SPEC whose keys may be keywords or strings."
  [spec k]
  (if (contains? spec k) (get spec k) (get spec (name k))))

(defn- type-name [t]
  (cond (or (string? t) (keyword? t)) (name t)
        (sequential? t)              (str/join "|" (map name t))
        :else                        nil))

(defn- type-label
  "SPEC's JSON-schema type as one short label: `string`, `array of string`,
   `integer|string` for an anyOf."
  [spec]
  (let [any-of (prop-get spec :anyOf)
        t      (type-name (prop-get spec :type))]
    (cond
      (seq any-of)  (str/join "|" (distinct (map type-label any-of)))
      (= "array" t) (str "array of " (or (some-> (prop-get spec :items) type-label) "any"))
      t             t
      :else         "any")))

(defn- has-default? [spec]
  (or (contains? spec :default) (contains? spec "default")))

(defn- bound-facts
  "Every bound SPEC declares, each as `<label><value>` with PREFIX before it."
  [spec prefix]
  (for [[k label] bound-keys
        :let [v (prop-get spec k)]
        :when (some? v)]
    (str prefix label v)))

(defn- enum-fact [prefix enum]
  (when (seq enum) [(str prefix "one of " (str/join ", " (map str enum)))]))

(defn- item-facts
  "The bounds and enum of an array SPEC's :items, as `item max length 253`
   and `items one of a, b`; nothing when the items declare neither."
  [spec]
  (let [items (prop-get spec :items)]
    (when (map? items)
      (concat (bound-facts items "item ")
              (enum-fact "items " (prop-get items :enum))))))

(defn param-line
  "One help line for param PNAME with JSON-schema SPEC: its type, every bound
   the spec declares (min/max, lengths, items, pattern), the bounds and enum
   of its array items, its enum, its default, whether it is REQUIRED?, then
   its description."
  [pname spec required?]
  (let [enum  (prop-get spec :enum)
        facts (concat [(type-label spec)]
                      (bound-facts spec "")
                      (item-facts spec)
                      (enum-fact "" enum)
                      (when (has-default? spec) [(str "default " (pr-str (prop-get spec :default)))])
                      (when required? ["required"]))
        desc  (some-> (prop-get spec :description) str str/trim not-empty)]
    (str "      " (name pname) " (" (str/join "; " facts) ")"
         (when desc (str ": " desc)))))

(defn- placeholder
  "A value for PNAME in a synthesized example call: its default, its first
   enum value, else a typed placeholder."
  [pname spec]
  (let [t    (type-name (prop-get spec :type))
        enum (prop-get spec :enum)]
    (cond
      (has-default? spec)       (prop-get spec :default)
      (seq enum)                (first enum)
      (#{"integer" "number"} t) (or (prop-get spec :minimum) 1)
      (= "boolean" t)           true
      (= "array" t)             [(str "<" (name pname) ">")]
      :else                     (str "<" (name pname) ">"))))

(defn example-call
  "One example call of CMD on TOOL-NAME: the doc's own :example when it has
   one, else `<tool> {\"command\": CMD, ...}` carrying the :required params,
   or the first declared param when none is marked required."
  [tool-name cmd {:keys [params required example]}]
  (or (not-empty example)
      (let [ks   (or (seq (map name required))
                     (some-> params keys first name vector))
            spec (fn [k] (or (get params k) (get params (keyword k)) {}))
            args (reduce (fn [m k] (assoc m k (placeholder k (spec k))))
                         (array-map "command" cmd)
                         ks)]
        (str (or tool-name "<tool>") " " (json/write-str args)))))

(defn- source-label [source]
  (if (keyword? source) (subs (str source) 1) (str source)))

(defn- command-heading
  [cmd {:keys [summary source replaces]}]
  (str "  - " cmd
       (when-let [s (not-empty summary)] (str ": " s))
       (when (and (some? source) (not= "core" (source-label source)))
         (str " [addon " (source-label source)
              (when replaces (str "; replaces the " (source-label replaces) " " cmd))
              "]"))))

(defn- when-clause
  "`scrape_results=true` for a :when map, its params alphabetical."
  [when-map]
  (str/join ", " (for [[k v] (sort-by (comp name key) when-map)]
                   (str (name k) "=" (if (string? v) v (json/write-str v))))))

(defn- conditional-line
  "One help line for a ConditionalBound: `max_results: max 3 when
   scrape_results=true`, its note appended."
  [{:keys [param note] :as bound}]
  (let [facts (concat (bound-facts bound "") (enum-fact "" (:enum bound)))]
    (str "      " param ": " (str/join "; " facts)
         " when " (when-clause (:when bound))
         (when-let [n (not-empty note)] (str " (" n ")")))))

(defn- constraint-lines
  "The help lines for DOC's :exclusive groups and :conditional bounds."
  [{:keys [exclusive conditional]}]
  (concat
   (for [group exclusive :when (seq group)]
     (str "      not together: " (str/join ", " group)))
   (map conditional-line conditional)))

(defn- example-lines
  "`e.g.` lines: every one of DOC's :examples, else its one `example-call`."
  [tool-name cmd {:keys [examples] :as doc}]
  (for [e (or (seq (remove str/blank? examples)) [(example-call tool-name cmd doc)])]
    (str "      e.g. " e)))

(defn format-command-help
  "Help for ONE command CMD of TOOL-NAME from its DOC: the heading, a line per
   param (`param-line`, required ones first), a line per constraint the
   params cannot state alone (:exclusive groups, :conditional bounds) and
   its example calls (:examples, else one `example-call`)."
  [tool-name cmd {:keys [params required] :as doc}]
  (let [req   (set (map name required))
        order (sort-by (fn [[k _]] (if (contains? req (name k)) 0 1)) (seq params))]
    (str/join "\n"
              (concat [(command-heading cmd doc)]
                      (if (seq order)
                        (for [[k spec] order] (param-line k spec (contains? req (name k))))
                        ["      (no params)"])
                      (constraint-lines doc)
                      (example-lines tool-name cmd doc)))))

(defn format-documented-help
  "Root help for HANDLERS with per-command DOCS ({\"cmd\" CommandDoc}): every
   command the tree routes, each with its one-line purpose and, up to
   `full-help-max-commands` commands, every param and an example call (past
   that, the param names and a pointer to `<command> help`). A command DOCS
   says nothing about is listed bare, as `format-help` lists it."
  [handlers docs tool-name]
  (let [names (sort (map #(str/join " " (map name %)) (collect-command-paths handlers [])))
        full? (<= (count names) full-help-max-commands)]
    (str "Available commands:\n"
         (str/join "\n"
                   (for [cmd names
                         :let [doc (get docs cmd)]]
                     (cond
                       (nil? doc) (str "  - " cmd)
                       full?      (format-command-help tool-name cmd doc)
                       :else      (str (command-heading cmd doc)
                                       (when (seq (:params doc))
                                         (str " (params: "
                                              (str/join ", " (map name (keys (:params doc))))
                                              ")"))))))
         "\n\n"
         (if full?
           "One command alone: command=\"<command> help\"."
           "Params, bounds and an example for one command: command=\"<command> help\"."))))

(defn- command-docs
  "The {\"cmd\" CommandDoc} map HANDLERS' ::command-docs port answers, or nil
   when the tree has no port or the port throws."
  [handlers]
  (let [port (::command-docs (meta handlers))]
    (when (ifn? port)
      (not-empty (swallow/attempt (port))))))

(defn- documented-root-help
  "Root `help` for HANDLERS: `format-documented-help` when the tree documents
   its commands, else the bare `format-help` listing."
  [handlers]
  (if-let [docs (command-docs handlers)]
    (format-documented-help handlers docs (::tool-name (meta handlers)))
    (format-help handlers)))

(defn- leaf-command-help
  "`format-command-help` for command CMD as a help response when the tree
   documents CMD as a leaf (:leaf?); nil otherwise, so an opaque subdomain
   keeps answering its own `<subdomain> help`."
  [handlers cmd]
  (when-let [doc (get (command-docs handlers) cmd)]
    (when (:leaf? doc)
      {:type "text" :text (format-command-help (::tool-name (meta handlers)) cmd doc)})))

;; =============================================================================
;; Command Parsing
;; =============================================================================

(defn parse-command
  "Parse command string into keyword path.
   \"status list\" → [:status :list]
   \"spawn\" → [:spawn]"
  [command]
  (when (and command (not (str/blank? command)))
    (->> (str/split (str/trim command) #"\s+")
         (mapv keyword))))

;; =============================================================================
;; Handler Resolution (n-depth tree walking)
;; =============================================================================

(defn resolve-handler
  "Resolve handler from nested tree given command path.
   Returns {:handler fn :path-used [...] :remaining [...]}

   Supports:
   - Leaf handlers (fn, multimethod, or a VAR holding one)
   - Nested maps with :_handler for defaults
   - Partial matches falling back to :_handler

   Every node is CLASSIFIED through `dispatch/current` and RETURNED unresolved.
   The distinction is the whole point: a var holding a subtree must be seen as
   a map so the walk descends into it, while a var holding a handler must be
   handed on AS THE VAR, because dereferencing it here would re-freeze the
   value one call before invocation and undo the seam
   (20260817195749-0d407e9c)."
  [handlers path]
  (loop [tree handlers
         used []
         remaining path]
    (let [node (dispatch/current tree)]
      (cond
        ;; No more path - check for _handler or return tree
        (empty? remaining)
        (if-let [h (or (when (dispatch/handler? tree) tree)
                       (get node :_handler))]
          {:handler h :path-used used :remaining []}
          {:tree node :path-used used})

        ;; Try next segment
        :else
        (let [seg       (first remaining)
              next-node (or (get node seg)
                            (when (keyword? seg)
                              (get node (name seg)))
                            (when (string? seg)
                              (get node (keyword seg))))]
          (cond
            ;; Leaf handler found
            (dispatch/handler? next-node)
            {:handler next-node :path-used (conj used seg) :remaining (vec (rest remaining))}

            ;; Subtree found - recurse
            (map? (dispatch/current next-node))
            (recur next-node (conj used seg) (rest remaining))

            ;; Not found - check for _handler fallback
            :else
            (if-let [default (get node :_handler)]
              {:handler default :path-used used :remaining (vec remaining)}
              {:error :not-found :path-used used :remaining (vec remaining)})))))))

;; =============================================================================
;; CLI Handler Factory (n-depth dispatch)
;; =============================================================================

(defn- delegating-subdomains
  "Root keys whose subcommands this tree CANNOT enumerate — they hand the REST
   of the command to another dispatcher.

   Two sources, unioned:
     - a node carrying :_handler (core-folded subdomains)
     - a key listed under ::opaque-roots in the tree's metadata (addon
       contributions, marked by hive-mcp.tools.composite)

   A plain leaf fn with no metadata marker is NOT delegating. Returns a vector
   sorted by name. Subtrees are recognised through `dispatch/current` for the
   same reason the walk is: a var holding a map is a map."
  [handlers]
  (let [marked (set (::opaque-roots (meta handlers)))]
    (->> handlers
         (keep (fn [[k v]]
                 (let [node (dispatch/current v)]
                   (when (or (and (map? node) (contains? node :_handler))
                             (contains? marked k))
                     k))))
         (sort-by name)
         vec)))

(defn- verb-set
  "V, a collection of verb names or a 0-arity fn returning one, as a set of
   lower-cased strings; nil when V is absent, empty, or throws."
  [v]
  (let [v (if (fn? v) (swallow/attempt (v)) v)]
    (when (and (coll? v) (seq v))
      (into #{} (map #(str/lower-case (if (keyword? %) (name %) (str %)))) v))))

(m/=> verb-set [:=> [:cat :any] [:maybe [:set :string]]])

(defn declared-verbs
  "The verbs opaque root K of HANDLERS says it routes, as a set of lower-cased
   strings, or nil when it says nothing. Asked in order:
     - ::verbs metadata on K's node, on the value that node holds, or on its
       :_handler (a collection, or a 0-arity fn returning one)
     - the tree's ::verb-oracle port in its metadata, (oracle k) -> a
       collection or nil. hive-mcp.tools.composite fills it from addon
       contribution specs and from the command enum of a registered tool of
       the same name.
   The root's handler is never INVOKED to find out."
  [handlers k]
  (let [node   (get handlers k)
        cur    (dispatch/current node)
        oracle (::verb-oracle (meta handlers))]
    (or (verb-set (::verbs (meta node)))
        (verb-set (::verbs (meta cur)))
        (when (map? cur) (verb-set (::verbs (meta (:_handler cur)))))
        (when (ifn? oracle) (verb-set (swallow/attempt (oracle k)))))))

(defn- qualification-hints
  "Root keys that can own CMD, offered as `<root> CMD`.

   Cascade, the first non-empty stage wins and is named in :stage:
     :exact  roots whose ENUMERABLE subtree registers CMD, plus opaque roots
             that DECLARE CMD (`declared-verbs`)
     :lead   opaque roots whose name is CMD's leading segment under separator
             folding (`carto_definition` -> `carto`)
     :none   nothing owns CMD; :roots is empty
   An opaque root that declares nothing is never offered for a token its name
   does not spell.

   A root CMD already starts with (its first whitespace word) is never
   offered: CMD is already qualified by it, and `ss ss help` names nothing.

   Returns {:roots [kw ...] :stage kw :auto? bool}. :auto? is true when the
   ONE root is nameable without a guess: it enumerates CMD, or its name is
   CMD's leading segment."
  [cmd handlers]
  (let [cmd-low  (str/lower-case cmd)
        head     (first (remove str/blank? (str/split cmd-low #"\s+")))
        own?     #(= head (str/lower-case (name %)))
        opaque   (vec (remove own? (delegating-subdomains handlers)))
        owners   (->> (collect-command-paths handlers [])
                      (filter #(and (> (count %) 1)
                                    (= cmd-low
                                       (str/lower-case
                                        (str/join " " (map name (rest %)))))))
                      (map first)
                      (remove own?)
                      distinct
                      vec)
        declared (filterv #(contains? (or (declared-verbs handlers %) #{}) cmd-low)
                          opaque)
        exact    (vec (sort-by name (distinct (concat owners declared))))
        lead     (first (remove str/blank? (str/split cmd-low #"[-_\s]+")))
        lead?    #(boolean (and lead (not= lead cmd-low)
                                (= lead (str/lower-case (name %)))))
        by-lead  (filterv lead? opaque)]
    (cond
      (seq exact)   {:roots exact :stage :exact
                     :auto? (and (= 1 (count exact))
                                 (or (boolean (some #{(first exact)} owners))
                                     (lead? (first exact))))}
      (seq by-lead) {:roots by-lead :stage :lead :auto? (= 1 (count by-lead))}
      :else         {:roots [] :stage :none :auto? false})))

(defn- auto-qualified-command
  "CMD spelled under the ONE root that can own it, or nil.

   Only a root the tree can name qualifies: an enumerable root that registers
   CMD, or the opaque root CMD's leading segment spells (`carto_callers` ->
   `carto carto_callers`). Several candidates, or an opaque root known only
   by its declared verbs, stay an error that names them."
  [cmd handlers]
  (let [{:keys [roots auto?]} (qualification-hints cmd handlers)]
    (when auto?
      (str (name (first roots)) " " cmd))))

(defn- nearest-commands
  "Command paths in HANDLERS within Levenshtein distance
   `(max 1 (quot (count cmd) 3))` of CMD, closest first, at most 3.
   Returns a vector of space-joined path strings; empty when nothing is close."
  [cmd handlers]
  (letfn [(dist [a b]
            (let [m (count a) n (count b)]
              (loop [i 0 row (vec (range (inc n)))]
                (if (= i m)
                  (peek row)
                  (recur (inc i)
                         (loop [j 0 prev (inc i) acc [(inc i)]]
                           (if (= j n)
                             acc
                             (let [c (min (inc prev)
                                          (inc (nth row (inc j)))
                                          (+ (nth row j)
                                             (if (= (nth a i) (nth b j)) 0 1)))]
                               (recur (inc j) c (conj acc c))))))))))]
    (let [budget  (max 1 (quot (count cmd) 3))
          cmd-low (str/lower-case cmd)]
      (->> (collect-command-paths handlers [])
           (map #(str/join " " (map name %)))
           (map (fn [s] [s (dist cmd-low (str/lower-case s))]))
           (filter #(<= (long (second %)) (long budget)))
           (sort-by second)
           (take 3)
           (mapv first)))))

(defn root-route-hint
  "One line routing CMD to the root tool its first word names, or nil.

   ROOTS is {:names #{tool-name ...} :hidden #{tool-name ...}}: every
   registered root tool, and the ones the visibility gate hides from
   tools/list. TOOL-NAME is the tool CMD was sent to (nil when unknown).

   `memory command=\"cloak help\"` reads as a memory verb, but `cloak` is a root
   of its own; on an install whose [:tool-roots :visible] leaves it out the
   agent cannot even see it listed, so it loops on `memory cloak ...`. The line
   names the route, and the config knob when the root is hidden. The tool CMD
   was sent to is never routed to itself. Pure."
  [cmd tool-name {:keys [names hidden]}]
  (let [words (map name (parse-command cmd))
        head  (some-> (first words) str/lower-case)
        rest-cmd (str/join " " (rest words))]
    (when (and head (contains? (set names) head)
               (not= head (some-> tool-name str/lower-case)))
      (str "`" head "` is a tool of its own, not "
           (if tool-name (str "a `" tool-name "` command") "a command of this tool")
           ": call the `" head "` tool with command=\""
           (if (str/blank? rest-cmd) "help" rest-cmd) "\""
           (when (contains? (set hidden) head)
             (str " (hidden from tools/list on this install; add \"" head
                  "\" to [:tool-roots :visible] in config.edn to list it)"))
           "."))))

(defn- root-route-line
  "`root-route-hint` for CMD from the tree's ::root-oracle port, a 0-arity fn
   answering {:names #{..} :hidden #{..}}, and its ::tool-name. nil when the
   tree carries no port, the port throws, or nothing routes. The port is
   injected (hive-mcp.tools.composite binds it to the live registry), so this
   namespace never requires the registry."
  [cmd handlers]
  (let [{oracle ::root-oracle tool-name ::tool-name} (meta handlers)]
    (when (and cmd (ifn? oracle))
      (swallow/attempt (root-route-hint cmd tool-name (oracle))))))

(defn- unknown-command-error
  "Loud error for a command this tree cannot resolve. When the first word
   names a subdomain whose namespace failed to load (it carries
   hive-mcp.dispatch.lazy/load-error), says that, with the cause, instead of
   `Unknown command`: listing the subdomain as valid while calling its verb
   unknown contradicts itself. Otherwise leads with the root tool the first
   word names when it is not this tool's command at all (`root-route-line`),
   then the roots that own the token (`Did you mean: carto multi?`), then the
   nearest known commands by edit distance, then the valid roots. A root that
   neither enumerates nor declares the token is never offered."
  [command handlers]
  (let [raw       (normalize-command command)
        cmd       (when (and raw (not (str/blank? raw))) (str/trim raw))
        head      (first (parse-command cmd))
        load-err  (when head (lazy/load-error (get handlers head)))]
    (if load-err
      (mcp-error (str "Subdomain '" (name head) "' failed to load: " load-err
                      ". Fix the cause; a later call retries the load (no reload needed)."))
      (let [route     (root-route-line cmd handlers)
            roots     (when cmd (:roots (qualification-hints cmd handlers)))
            qualified (map #(str (name %) " " cmd) roots)
            near      (when cmd (nearest-commands cmd handlers))
            suggest   (distinct (concat qualified near))]
        (mcp-error (str (when route (str route " "))
                        "Unknown command: " command "."
                        (when (seq suggest)
                          (str " Did you mean: " (str/join ", " suggest) "?"))
                        " Valid: " (str/join ", " (sort (map name (keys handlers))))))))))

(defn- subtree-at
  "The node PATH names in HANDLERS, every level resolved through
   `dispatch/current`; nil when PATH leaves the tree."
  [handlers path]
  (reduce (fn [node seg] (when (map? node) (dispatch/current (get node seg))))
          (dispatch/current handlers)
          path))

(defn- subdomain-help-handler
  "The subdomain at PATH's own `help` leaf, called with the qualified
   `<subdomain> help` command; nil when PATH is not a subtree or registers no
   `help`."
  [handlers path]
  (let [node (subtree-at handlers path)
        own  (when (map? node) (get node :help))]
    (when (dispatch/handler? own)
      (fn [params]
        (own (assoc params :command (str (str/join " " (map name path)) " help")))))))

(defn- deprecated-leaf?
  "Is V a deprecated alias: a var whose metadata says :deprecated, or whose
   docstring starts with DEPRECATED? Such a leaf keeps routing but is left out
   of a help listing."
  [v]
  (let [m (when (var? v) (meta v))]
    (boolean (or (:deprecated m)
                 (re-find #"^(?i)\s*deprecated" (str (:doc m)))))))

(defn- subtree-listing-help
  "The generic `<subdomain> help` answer: the commands the enumerable subtree
   at PATH routes, spelled with their full path, as a help response; nil when
   PATH is not a subtree or routes nothing enumerable. The fallback for a
   subdomain that registers no `help` leaf of its own, so `help` on any
   subdomain of any consolidated tool answers its verbs rather than Unknown
   command.

   Deprecated aliases (`deprecated-leaf?`) are not listed. When the subtree
   has a `:_handler`, a last line says what bare `<subdomain>` runs: the
   sibling verb that handler is, when it is one."
  [handlers path]
  (let [node  (when (seq path) (dispatch/current (subtree-at handlers path)))
        paths (when (map? node)
                (remove #(deprecated-leaf? (get-in node %)) (collect-command-paths node [])))
        sub   (str/join " " (map name path))
        dflt  (when (map? node) (:_handler node))
        dverb (when dflt
                (some (fn [[k v]]
                        (when (and (not= k :_handler)
                                   (identical? (dispatch/current v) (dispatch/current dflt)))
                          k))
                      (sort-by (comp str key) node)))]
    (when (seq paths)
      {:type "text"
       :text (str "'" sub "' commands:\n"
                  (str/join "\n" (map #(str "  - " sub " " (str/join " " (map name %)))
                                      (sort-by #(str/join " " (map name %)) paths)))
                  (when dflt
                    (str "\nBare '" sub "' runs "
                         (if dverb (str "'" sub " " (name dverb) "'") "its default handler")
                         ".")))})))

(defn- with-subtree-listing
  "ERR with the commands the subtree at PATH routes appended, when PATH names
   an enumerable subtree; ERR unchanged otherwise."
  [err handlers path]
  (let [node  (when (seq path) (subtree-at handlers path))
        paths (when (map? node) (collect-command-paths node []))]
    (if (seq paths)
      (update err :text str ". '" (str/join " " (map name path)) "' routes: "
              (str/join ", " (sort (map #(str/join " " (map name (concat path %))) paths))))
      err)))

(defn- with-degraded-notice
  "RESPONSE with the degraded-addon-roster notice appended to its :text when
   the boot recorded one. A reduced command set must not pass for the whole
   truth: an agent reading `help` or `Unknown command` on a degraded boot is
   told the roster is short, not that the capability does not exist."
  [response]
  (if (and (map? response) (string? (:text response)))
    (update response :text boot-health/with-notice)
    response))

(defn- tag-tokens
  "The lower-cased words of the leading `[...]` tag of DESC, or nil when DESC
   carries no tag."
  [desc]
  (when-let [[_ tag] (re-find #"^\s*\[([^\]]*)\]" (str desc))]
    (set (remove str/blank? (str/split (str/lower-case tag) #"[\s/|,]+")))))

(defn- params-for-verb
  "{:own {param spec} :shared [param ...]} over the tool PROPS for VERB: :own
   the params whose leading tag names VERB, :shared the untagged ones."
  [props verb]
  (let [verb (str/lower-case (str verb))]
    (reduce-kv (fn [acc k spec]
                 (let [tokens (when (map? spec) (tag-tokens (prop-get spec :description)))]
                   (cond
                     (nil? tokens)           (update acc :shared conj (name k))
                     (contains? tokens verb) (assoc-in acc [:own k] spec)
                     :else                   acc)))
               {:own {} :shared []}
               (if (map? props) props {}))))

(defn- doc-summary
  "The first paragraph of HANDLER's :doc metadata on one line, or nil."
  [handler]
  (some-> (:doc (meta handler)) str str/trim not-empty
          (str/split #"\n\s*\n") first (str/replace #"\s+" " ")))

(defn- command-help-response
  "Help for the command at PATH, whose handler is HANDLER, without calling it:
   its CommandDoc from the ::command-docs port when the tree documents it,
   else its doc and the params of the ::tool-props port tagged with its verb."
  [handlers path handler]
  (let [cmd       (str/join " " (map name path))
        tool-name (::tool-name (meta handlers))
        doc       (get (command-docs handlers) cmd)]
    {:type "text"
     :text (if doc
             (format-command-help tool-name cmd doc)
             (let [port  (::tool-props (meta handlers))
                   props (when (ifn? port) (swallow/attempt (port)))
                   {:keys [own shared]} (params-for-verb props (name (peek (vec path))))]
               (str (format-command-help tool-name cmd {:summary (doc-summary handler) :params own})
                    (when (seq shared)
                      (str "\n    Shared params: " (str/join ", " (sort shared)))))))}))

(defn- delegates-rest?
  "Does the handler RESOLUTION reached route the rest of the command itself: a
   `:_handler` of a subtree that enumerates no verbs, or an opaque root leaf?"
  [handlers {:keys [handler path-used]}]
  (let [node (subtree-at handlers path-used)]
    (boolean
     (and handler
          (if (map? node)
            (empty? (remove #{:_handler :help} (keys node)))
            (and (= 1 (count path-used))
                 (contains? (set (delegating-subdomains handlers)) (first path-used))))))))

(defn- trailing-help
  "The answer to PATH ending in `help` below the root, or nil when the normal
   dispatch answers it: a `help` leaf of the tree, or a handler that routes the
   rest of the command itself. A command PATH names answers its help without
   being called; a PATH whose words before `help` name no command answers an
   error naming the nearest commands."
  [handlers path cmd-str {:keys [handler path-used remaining] :as resolution}]
  (let [prefix     (pop path)
        prefix-str (str/join " " (map name prefix))
        leaf-at?   (fn [{:keys [handler path-used remaining]} p]
                     (and handler (= p path-used) (= [:help] remaining)
                          (not (map? (subtree-at handlers path-used)))))]
    (cond
      (and handler (= :help (peek path-used)) (empty? remaining)) nil
      (and (= prefix path-used) (map? (subtree-at handlers path-used))) nil
      (delegates-rest? handlers resolution) nil
      (leaf-at? resolution prefix) (command-help-response handlers prefix handler)
      :else
      (let [whole (auto-qualified-command (str/trim cmd-str) handlers)
            whole-r (when whole (resolve-handler handlers (parse-command whole)))
            q     (auto-qualified-command prefix-str handlers)
            q-path (when q (conj (parse-command q) :help))
            q-r   (when q (resolve-handler handlers q-path))]
        (cond
          (and whole-r (delegates-rest? handlers whole-r)) nil
          (and q-r (leaf-at? q-r (pop q-path)))
          (command-help-response handlers (pop q-path) (:handler q-r))
          :else
          (with-subtree-listing (unknown-command-error cmd-str handlers)
            handlers (vec (take (count prefix) path-used))))))))

(defn- coercing-runner
  "A fn of [handler params] that calls HANDLER with PARAMS, first coerced by
   COERCE-SCHEMA (`hive-dsl.coerce/coerce-map`) when there is one. A param
   that fails coercion answers `Parameter error: <message>` and the handler
   is not called."
  [coerce-schema]
  (let [coerce-fn (when coerce-schema
                    (requiring-resolve 'hive-dsl.coerce/coerce-map))]
    (fn [handler params]
      (if coerce-fn
        (let [coerced (coerce-fn coerce-schema params)]
          (if (:ok coerced)
            (handler (:ok coerced))
            (mcp-error (str "Parameter error: " (:message coerced)))))
        (handler params)))))

(defn- route-unresolved
  "The answer to a command no handler of the tree resolves: run it under the
   ONE root that can own it (`auto-qualified-command`), with the qualified
   :command, else the unknown-command error with the subtree at PATH-USED
   listed."
  [{:keys [handlers command cmd-str run]} params path-used]
  (let [qualified (auto-qualified-command (str/trim cmd-str) handlers)
        owner     (when qualified
                    (:handler (resolve-handler handlers (parse-command qualified))))]
    (if owner
      (run owner (assoc params :command qualified))
      (with-degraded-notice
        (with-subtree-listing (unknown-command-error command handlers)
          handlers path-used)))))

(defn- help-before-walk
  "The help answer PATH gets before the tree is walked, or nil to walk it:
   root `help`; `help <command>` for a documented leaf on a tree that routes
   no `help` of its own; `<command> help` below the root when `trailing-help`
   answers it."
  [handlers path cmd-str]
  (or (when (= [:help] path)
        (with-degraded-notice {:type "text" :text (documented-root-help handlers)}))
      (when (and (= 2 (count path)) (= :help (first path)) (not (contains? handlers :help)))
        (leaf-command-help handlers (name (second path))))
      (when (and (< 1 (count path)) (= :help (peek path)))
        (some-> (trailing-help handlers path cmd-str (resolve-handler handlers path))
                with-degraded-notice))))

(defn- walk-and-dispatch
  "Walk the tree along PATH (`resolve-handler`) and answer: the subdomain's
   own `help` leaf, else its listing, for a bare subdomain or
   `<subdomain> help`; a root leaf's documented help for `<leaf> help`; the
   resolved handler; else `route-unresolved`."
  [{:keys [handlers run] :as ctx} params path]
  (let [{:keys [handler tree path-used remaining]} (resolve-handler handlers path)
        help?    (and (seq path-used) (= [:help] remaining))
        sub?     (and (seq path-used) (or (and (not handler) tree) help?))
        sub-help (when sub? (subdomain-help-handler handlers path-used))
        listing  (when (and sub? (not sub-help)) (subtree-listing-help handlers path-used))
        cmd-help (when (and help? handler (= 1 (count path-used)))
                   (leaf-command-help handlers (name (first path-used))))]
    (cond
      sub-help (run sub-help params)
      listing  (with-degraded-notice listing)
      cmd-help cmd-help
      handler  (run handler params)
      :else    (route-unresolved ctx params path-used))))

(defn make-cli-handler
  "Create a CLI-style handler that dispatches on :command param.

   handlers: map of keyword -> handler-fn (flat) or nested handler tree, or —
   preferred in this repo — the VAR holding one. The var spelling is what makes
   a consolidated tool's ROOT reload-transparent: the returned closure then
   holds an indirection rather than the map that existed when the consolidated
   namespace last loaded.

   The root is resolved ONCE, inside the returned fn, and every inspector below
   is handed the MAP. That placement is the whole design. Resolving it in the
   outer `let` would re-freeze the root, which is the capture this exists to
   undo (20260817195749-0d407e9c); resolving it per inspector instead would ask
   each of `format-help`, `unknown-command-error`, `qualification-hints`,
   `nearest-commands` and `auto-qualified-command` to know about vars, and the
   one that was forgotten would fail as a missing command rather than as a type
   error. `resolve-handler` derefs nodes further down on its own, because a
   SUBTREE may be behind a var too.

   Supports n-depth command dispatch: \"status list\" walks {:status {:list fn}}.
   Single-word commands remain backward compatible.

   A bare subdomain (`ss`) or `<subdomain> help` its subtree does not route
   itself answers the subtree's own `help` leaf when it registers one
   (`subdomain-help-handler`), else the commands the subtree routes
   (`subtree-listing-help`). `<subdomain> help` reaches that listing even when
   the subtree has a `:_handler` default router, as long as the subtree
   enumerates verbs: the router would only answer Unknown command for `help`.

   Optional coerce-schema: map of {field-key [type-spec]} for MCP boundary coercion.
   When provided, string params are coerced to declared types before dispatch.
   See hive-dsl.coerce/coerce-map for type-spec syntax.

   A command the tree cannot resolve is first re-spelled under the ONE root
   that can own it (`auto-qualified-command`): `carto_callers` dispatches as
   `carto carto_callers`, and the handler sees the qualified :command. When no
   single owner exists the error names the valid roots, the subdomains that
   could own the token, and the nearest known commands by edit distance. Roots
   addons contributed are treated as opaque via the ::opaque-roots key in
   `handlers` metadata (written by hive-mcp.tools.composite).

   Returns: fn that dispatches to appropriate handler"
  ([handlers] (make-cli-handler handlers nil))
  ([handlers coerce-schema]
   (let [run (coercing-runner coerce-schema)]
     (fn [{:keys [command] :as params}]
       (let [handlers (verbs/effective-tree (dispatch/current handlers))
             cmd-str  (normalize-command command)
             path     (parse-command cmd-str)]
         (if (nil? path)
           (with-degraded-notice (unknown-command-error command handlers))
           (or (help-before-walk handlers path cmd-str)
               (walk-and-dispatch {:handlers handlers :command command
                                   :cmd-str cmd-str :run run}
                                  params path))))))))

;; =============================================================================
;; Batch Handler Factory (generic batch middleware)
;; =============================================================================

(def ^:private deprecation-warned (atom #{}))

(defn- warn-deprecation-once
  "Emit a one-shot deprecation warning per handler-map identity. Avoids
   log-flooding when a single make-batch-handler is invoked thousands of
   times. Identity is a hash of `(keys handlers)` since the closure itself
   isn't a stable comparison key."
  [handlers]
  (let [k (hash (sort (map name (keys handlers))))]
    (when-not (contains? @deprecation-warned k)
      (swap! deprecation-warned conj k)
      (taoensso.timbre/warn
       "[deprecated] make-batch-handler iterates per-op (N+1 store calls)."
       "Migrate to an explicit hive-mcp.batch.protocol/Batchable record,"
       "registered via :multi/batchable in IAddon (hooks). See"
       "hive-mcp.multi.batchables/{memory,kg,kanban}-batchable for the pattern."
       {:commands (sort (map name (keys handlers)))}))))

(defn make-batch-handler
  "Higher-order function: takes a handlers map (same as make-cli-handler),
   returns a handler that accepts {:operations [{:command ... :param1 ...}, ...], :parallel bool}.
   Maps each operation through existing dispatch, collects all results (no fail-fast).

   Shared params from the outer call (minus :operations/:parallel/:command) merge
   with per-op params. Per-op params win on conflict.

   Sequential by default, :parallel true uses pmap.

   Returns: {:results [...] :summary {:total N :success M :failed F}}

   ─── DEPRECATED ──────────────────────────────────────────────────────
   Per the multi IAddon-native batch architecture (decision
   20260429230453-7e7627cc, T13 Phase 3+), this iterator path is the
   slow fallback. Migrate to an explicit hive-mcp.batch.protocol/Batchable
   record (see hive-mcp.multi.batchables for canonical examples) and
   register it via :multi/batchable in your IAddon (hooks)."
  [handlers]
  (warn-deprecation-once handlers)
  (fn [{:keys [operations parallel] :as params}]
    (if (or (nil? operations) (empty? operations))
      (mcp-error "operations is required (array of {command, ...} objects)")
      (let [shared-params (dissoc params :operations :parallel :command)
            exec-fn       (if parallel pmap mapv)
            results       (exec-fn
                           (fn [op]
                             (try
                               (let [cmd-str (normalize-command (:command op))
                                     path    (parse-command cmd-str)]
                                 (if (nil? path)
                                   {:success false :command (:command op)
                                    :error "Missing or blank command in operation"}
                                   (let [resolved (resolve-handler handlers path)]
                                     (if-let [handler (:handler resolved)]
                                       (let [merged (merge shared-params (dissoc op :command))
                                             result (handler (assoc merged :command (:command op)))
                                             outcome (op-outcome/op-outcome result)]
                                         (cond-> {:success (not (:failed? outcome))
                                                  :command (:command op)
                                                  :result result}
                                           (:failed? outcome) (assoc :error (:message outcome))))
                                       (if-let [rej (:__rejection__ op)]
                                         {:success false :command (:command op) :error rej}
                                         {:success false :command (:command op)
                                          :error (boot-health/with-notice
                                                  (str "Unknown command: " (:command op)))})))))
                               (catch Exception e
                                 {:success false :command (:command op) :error (ex-message e)})))
                           operations)]
        {:type "text"
         :text (json/write-str
                {:results (vec results)
                 :summary {:total   (count operations)
                           :success (count (filter :success results))
                           :failed  (count (remove :success results))}})}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def HandlerTree
  "A handler tree: a map of command -> handler or subtree, or the VAR holding
   one (the reload-transparent spelling make-cli-handler prefers)."
  [:fn {:gen/elements [{} {:status (fn [_] {:type "text" :text "ok"})}
                       {:a {:_handler (fn [_] {:type "text" :text "a"})}}]
        :error/message "must be a handler map or a var holding one"}
   #(or (map? %) (var? %))])

(def Resolution
  "resolve-handler's verdict: a handler with the path it consumed, the
   subtree an exhausted path stopped at, or :not-found."
  [:or
   [:map [:handler some?] [:path-used vector?] [:remaining vector?]]
   [:map [:tree :any] [:path-used vector?]]
   [:map [:error [:= :not-found]] [:path-used vector?] [:remaining vector?]]])

(m/=> format-help [:=> [:cat HandlerTree] :string])

(m/=> parse-command [:=> [:cat [:maybe :string]] [:maybe [:vector :keyword]]])

(m/=> param-line [:=> [:cat [:or :string :keyword] :map :boolean] :string])

(m/=> example-call [:=> [:cat [:maybe :string] :string CommandDoc] :string])

(m/=> format-command-help [:=> [:cat [:maybe :string] :string CommandDoc] :string])

(m/=> format-documented-help
      [:=> [:cat HandlerTree [:map-of :string CommandDoc] [:maybe :string]] :string])

(m/=> resolve-handler [:=> [:cat HandlerTree [:sequential :any]] Resolution])

(m/=> declared-verbs [:=> [:cat [:maybe :map] :any] [:maybe [:set :string]]])

(def RootNames
  "What the ::root-oracle port answers: every registered root tool name, and
   the ones the visibility gate hides from tools/list."
  [:map [:names [:set :string]] [:hidden [:set :string]]])

(m/=> root-route-hint [:=> [:cat [:maybe :string] [:maybe :string] RootNames]
                       [:maybe :string]])

(m/=> make-cli-handler [:function
                        [:=> [:cat HandlerTree] core/ToolHandler]
                        [:=> [:cat HandlerTree [:maybe :map]] core/ToolHandler]])

;; make-batch-handler reads (keys handlers), so a var is not accepted here.
(m/=> make-batch-handler [:=> [:cat :map] core/ToolHandler])
