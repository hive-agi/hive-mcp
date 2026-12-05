(ns hive-mcp.tools.presentation
  "What an MCP client is told about a tool beside its schema: a `:title` and
   the ToolAnnotations hints (`:annotations`).

   A tool map may declare both itself, which is how an addon presents its own
   root. For the roots hive-mcp defines, `core-presentation` holds them in one
   table. `presented` gives a tool its presentation: its own keys win over the
   table, key by key, and anything malformed is dropped, so a client never
   receives a hint that is not a boolean or a title that is not text.

   The hints describe the root as a whole. A root dispatches many commands,
   so a hint is stated only when it holds for every one of them, addon
   contributions included: no root claims readOnlyHint, and destructiveHint
   false is claimed only where no command deletes or overwrites."
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def hint-keys
  "The boolean hints of MCP ToolAnnotations."
  [:readOnlyHint :destructiveHint :idempotentHint :openWorldHint])

(def core-presentation
  "Title and hints of each root hive-mcp defines, by tool name.

   :destructiveHint true  a command can delete or overwrite (a file, a card,
                          a memory, a branch, a running agent, loaded code)
   :openWorldHint true    a command reaches beyond this host (the network, a
                          git remote, an LLM provider)"
  {"code"    {:title "Code intelligence"
              :annotations {:destructiveHint true :openWorldHint false}}
   "swarm"   {:title "Agents and swarm"
              :annotations {:destructiveHint true :openWorldHint true}}
   "project" {:title "Projects, kanban and sessions"
              :annotations {:destructiveHint true :openWorldHint false}}
   "fs"      {:title "Filesystem"
              :annotations {:destructiveHint true :openWorldHint false}}
   "web"     {:title "Web fetch and search"
              :annotations {:destructiveHint false :openWorldHint true}}
   "events"  {:title "Agent events and transports"
              :annotations {:destructiveHint true :openWorldHint false}}
   "multi"   {:title "Any hive operation, or several at once"
              :annotations {:destructiveHint true :openWorldHint true}}
   "hot"     {:title "Hot reload"
              :annotations {:destructiveHint true :openWorldHint false}}
   "memory"  {:title "Memory and knowledge graph"
              :annotations {:destructiveHint true :openWorldHint false}}
   "git"     {:title "Git"
              :annotations {:destructiveHint true :openWorldHint true}}})

(def Presentation
  "The presentation keys a client receives; both optional."
  [:map
   [:title {:optional true} [:string {:min 1}]]
   [:annotations {:optional true}
    [:map
     [:readOnlyHint {:optional true} :boolean]
     [:destructiveHint {:optional true} :boolean]
     [:idempotentHint {:optional true} :boolean]
     [:openWorldHint {:optional true} :boolean]
     [:title {:optional true} [:string {:min 1}]]]]])

(defn- text
  "`v` when it is a non-blank string, else nil."
  [v]
  (when (and (string? v) (not (str/blank? v))) v))

(defn- hints
  "The well-formed part of an annotations value: boolean hints and a text
   title, under keyword keys; nil when nothing is left."
  [annotations]
  (when (map? annotations)
    (not-empty
     (into {}
           (keep (fn [[k v]]
                   (let [k (keyword (name k))]
                     (cond
                       (and (some #{k} hint-keys) (boolean? v)) [k v]
                       (and (= :title k) (text v)) [k v]))))
           annotations))))

(defn presentation
  "The presentation of `tool` under `table` (default `core-presentation`):
   the tool's own :title and :annotations over the table's entry for its
   name, hint by hint. Pure; {} when there is nothing to say."
  ([tool] (presentation core-presentation tool))
  ([table tool]
   (let [known (get table (:name tool))
         title (or (text (:title tool)) (text (:title known)))
         annotations (hints (merge (hints (:annotations known))
                                   (hints (:annotations tool))))]
     (cond-> {}
       title (assoc :title title)
       annotations (assoc :annotations annotations)))))

(m/=> presentation
      [:function
       [:=> [:cat [:maybe :map]] Presentation]
       [:=> [:cat [:map-of :string :map] [:maybe :map]] Presentation]])

(defn presented
  "`tool` carrying exactly its `presentation`: :title and :annotations are
   set to the well-formed values, or removed when there are none. Every
   other key is untouched. Pure."
  ([tool] (presented core-presentation tool))
  ([table tool]
   (merge (dissoc tool :title :annotations) (presentation table tool))))

(m/=> presented
      [:function
       [:=> [:cat :map] :map]
       [:=> [:cat [:map-of :string :map] :map] :map]])
