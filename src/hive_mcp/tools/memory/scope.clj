(ns hive-mcp.tools.memory.scope
  "Project scope utilities for memory operations with hierarchical resolution."
  (:require [hive-mcp.knowledge-graph.scope :as kg-scope]
            [hive-mcp.project.scope :as project-scope]
            [hive-mcp.memory.domain :as domain]
            [hive-dsl.adt :refer [adt-case]]
            [clojure.set]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn get-current-project-id
  "Get current project ID from directory path, returning 'global' when nil.
   The resolution is kernel code: `hive-mcp.project.scope/get-current-project-id`."
  ([] (project-scope/get-current-project-id))
  ([directory] (project-scope/get-current-project-id directory)))

(defn effective-directory
  "The directory a memory handler resolves its project scope from: the
   caller's :directory when it names one, else :current (the request's
   working directory, `hive-mcp.context.request/current-directory`).
   A blank string counts as absent. Pure; one map in.

   `memory check_duplicate` resolves scope through this so it sees the
   same project `memory add` writes to when :directory is omitted (kanban
   20260728110541-3fa9f5f1): add defaulted to the request directory while
   check_duplicate passed nil through and searched \"global\"."
  [{:keys [directory current]}]
  (if (and (string? directory)
           (not (every? #(Character/isWhitespace (char %)) directory)))
    directory
    current))

(defn inject-project-scope
  "Add project scope tag if not already present."
  [tags project-id]
  (let [has-scope? (some #(str/starts-with? % "scope:") tags)]
    (if has-scope?
      tags
      (if (= project-id "global")
        (conj (vec tags) "scope:global")
        (conj (vec tags) (str "scope:project:" project-id))))))

(defn explicit-project-id
  "The project-id a caller NAMED through a `scope:project:<id>` tag, or nil.

   Resolution rule for `memory add` (kanban 20260519173408-30f0a6a6): a
   caller-explicit scope tag wins over the project inferred from the request
   directory or the agent session. Without it a coordinator anchored in
   project A that wrote `scope:project:B` stored the entry with :project-id A
   while the tag said B, so project-scoped queries missed it.

   Only `scope:project:<id>` tags count; `scope:global` is a visibility tag
   that long-standing callers attach from inside a project, so it never
   overrides the inferred project. The first such tag wins. The id is
   alias-resolved to its canonical form. A blank id yields nil. Pure apart
   from the alias lookup; no regex."
  [tags]
  (let [prefix "scope:project:"]
    (some (fn [tag]
            (when (and (string? tag) (str/starts-with? tag prefix))
              (let [id (str/trim (subs tag (count prefix)))]
                (when-not (str/blank? id)
                  (kg-scope/resolve-project-id id)))))
          tags)))

(defn make-scope-tag
  "Create a scope tag for a project-id."
  [project-id]
  (kg-scope/scope->tag project-id))

(defn retag-scope
  "TAGS with the scope moved from OLD-SCOPE-TAG to NEW-SCOPE-TAG.

   A migration that only REPLACES loses the scope for an entry that never
   carried the old tag: its :project-id moves while it keeps no scope tag, and
   `matches-scope?` reads TAGS, not the field — so the entry becomes invisible
   to every scoped query while appearing migrated.

   The new tag is therefore ENSURED and appears exactly once, whether or not the
   old one was there. Pure."
  [tags old-scope-tag new-scope-tag]
  (-> (into [] (remove #(or (= % old-scope-tag) (= % new-scope-tag))) tags)
      (conj new-scope-tag)))

(defn matches-scope?
  "Check if entry matches the given scope filter with hierarchical support.
   Accepts either a ScopeFilter ADT value or a legacy string/set/nil value."
  [entry scope-filter]
  (let [tags (set (or (:tags entry) []))]
    (if (and (map? scope-filter) (:adt/type scope-filter))
      ;; ADT path — exhaustive dispatch
      (adt-case domain/ScopeFilter scope-filter
        :scope/all     true
        :scope/global  (contains? tags "scope:global")
        :scope/project (let [visible-tags (kg-scope/visible-scope-tags (:project-id scope-filter))]
                         (some tags visible-tags))
        :scope/auto    (let [visible-tags (kg-scope/visible-scope-tags (:project-id scope-filter))]
                         (some tags visible-tags)))
      ;; Legacy path — string/set/nil (for lifecycle.clj, decay.clj callers)
      (cond
        (or (nil? scope-filter) (= scope-filter "all"))
        true

        (= scope-filter "global")
        (contains? tags "scope:global")

        (set? scope-filter)
        (some tags scope-filter)

        :else
        (let [visible-tags (kg-scope/visible-scope-tags (str scope-filter))]
          (some tags visible-tags))))))

(defn derive-scope-filter
  "Derive scope filter from scope parameter and project-id.
   Returns a ScopeFilter ADT value."
  [scope project-id]
  (domain/parse-scope scope project-id))

(defn resolve-scope-chain
  "Walk the parent chain for a project-id, returning ordered vector from self to root."
  [project-id]
  (kg-scope/visible-scopes project-id))

(defn- collect-alias-scope-tags
  "Collect scope tags for aliases of all projects in a scope chain."
  [scope-chain]
  (reduce
   (fn [acc project-id]
     (if (= project-id "global")
       acc
       (let [config (kg-scope/get-project-config project-id)
             aliases (:aliases config)]
         (if (seq aliases)
           (into acc (map #(str "scope:project:" %) aliases))
           acc))))
   #{}
   scope-chain))

(defn expand-scope-tags
  "Expand a project-id into all scope tags it should be able to see, including aliases."
  ([project-id]
   (expand-scope-tags project-id false))
  ([project-id include-descendants?]
   (let [base-tags (if include-descendants?
                     (kg-scope/full-hierarchy-scope-tags project-id)
                     (kg-scope/visible-scope-tags project-id))
         chain (kg-scope/visible-scopes project-id)
         alias-tags (collect-alias-scope-tags chain)]
     (if (seq alias-tags)
       (clojure.set/union base-tags alias-tags)
       base-tags))))

(defn derive-hierarchy-scope-filter
  "Derive hierarchical scope filter including ancestors and aliases.
   Accepts either a ScopeFilter ADT value or a legacy string/nil."
  [scope]
  (if (and (map? scope) (:adt/type scope))
    ;; ADT path
    (adt-case domain/ScopeFilter scope
      :scope/all     nil
      :scope/global  #{"scope:global"}
      :scope/project (let [base-tags (kg-scope/visible-scope-tags (:project-id scope))
                           chain (kg-scope/visible-scopes (:project-id scope))
                           alias-tags (collect-alias-scope-tags chain)]
                       (if (seq alias-tags)
                         (clojure.set/union base-tags alias-tags)
                         base-tags))
      :scope/auto    nil)
    ;; Legacy path
    (cond
      (= scope "all") nil
      (nil? scope) nil
      (= scope "global") #{"scope:global"}
      :else
      (let [base-tags (kg-scope/visible-scope-tags scope)
            chain (kg-scope/visible-scopes scope)
            alias-tags (collect-alias-scope-tags chain)]
        (if (seq alias-tags)
          (clojure.set/union base-tags alias-tags)
          base-tags)))))

(defn matches-hierarchy-scopes?
  "Check if entry matches any of the hierarchical scope filters."
  [entry valid-scopes]
  (if (nil? valid-scopes)
    true
    (let [tags (set (or (:tags entry) []))]
      (some tags valid-scopes))))

(def ProjectId
  "Non-blank project identifier string; \"global\" is the root scope."
  [:and {:gen/elements ["global" "hive-mcp" "proj-a"]}
   :string [:fn (fn [s] (not (str/blank? s)))]])


(m/=> get-current-project-id
      [:function
       [:=> [:cat] ProjectId]
       [:=> [:cat [:maybe :string]] ProjectId]])

(m/=> effective-directory [:=> [:cat ms/DirectoryInput] [:maybe :string]])

(m/=> inject-project-scope
      [:=> [:cat ms/Tags ms/ProjectIdText] [:vector :string]])

(m/=> explicit-project-id [:=> [:cat ms/Tags] [:maybe :string]])

(m/=> make-scope-tag [:=> [:cat [:maybe ms/ProjectIdText]] :string])

(m/=> retag-scope [:=> [:cat ms/Tags ms/ScopeTag ms/ScopeTag] [:vector :string]])

(m/=> matches-scope? [:=> [:cat ms/Entry ms/ScopeFilter] ms/ScopeMatch])

(m/=> derive-scope-filter
      [:=> [:cat [:maybe [:string {:gen/elements ["all" "global" "auto" "hive-mcp" "scope:global"]}]]
            [:maybe ms/ProjectIdText]]

       domain/ScopeFilterMalli])

(m/=> resolve-scope-chain [:=> [:cat [:maybe ms/ProjectIdText]] [:vector :string]])

(m/=> expand-scope-tags
      [:function
       [:=> [:cat [:maybe ms/ProjectIdText]] [:set :string]]
       [:=> [:cat [:maybe ms/ProjectIdText] :any] [:set :string]]])

(m/=> derive-hierarchy-scope-filter
      [:=> [:cat [:or domain/ScopeFilterMalli [:maybe ms/ProjectIdText] [:enum "all"]]]
       [:maybe [:set :string]]])

(m/=> matches-hierarchy-scopes?
      [:=> [:cat ms/Entry [:maybe [:set :string]]] ms/ScopeMatch])
