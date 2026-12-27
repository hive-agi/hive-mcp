(ns hive-mcp.tools.memory.crud.content-path
  "`content_path` on memory add and edit: the entry's content is read from a
   plain file and stored as given, unsealed. `content_file` is the sealing
   addon's param and always seals; this one never does, so a large plain
   entry (a guard rule, a plan) need not be retyped through the model.

   Resolution turns `{:content_path p}` into `{:content <file text>}` before
   the handler runs. It refuses, writing nothing, a relative path, a path that
   is not a regular readable file, a file over `max-bytes`, text that is not
   valid UTF-8, and a call that also carries `content`, `content_file` or
   (on edit) `find`/`replace`."
  (:require [clojure.string :as str]
            [hive-mcp.tools.core :as core :refer [mcp-error]]
            [malli.core :as m])
  (:import (java.nio.charset CodingErrorAction StandardCharsets)
           (java.nio.file Files LinkOption Path Paths)))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def max-bytes
  "Largest file `content_path` reads."
  (* 1024 1024))

(defn read-plain-file
  "The text of the file at absolute `path`, or {:error msg}. Pure over the
   filesystem it is handed; never throws."
  [path]
  (try
    (let [^Path p (Paths/get ^String path (make-array String 0))]
      (cond
        (not (.isAbsolute p))
        {:error (str "content_path must be an absolute path, got " (pr-str path))}

        (not (Files/isRegularFile p (make-array LinkOption 0)))
        {:error (str "content_path is not a regular file: " path)}

        (not (Files/isReadable p))
        {:error (str "content_path is not readable: " path)}

        (> (Files/size p) max-bytes)
        {:error (str "content_path file is over " max-bytes " bytes: " path)}

        :else
        (let [decoder (doto (.newDecoder StandardCharsets/UTF_8)
                        (.onMalformedInput CodingErrorAction/REPORT)
                        (.onUnmappableCharacter CodingErrorAction/REPORT))]
          {:text (str (.decode decoder (java.nio.ByteBuffer/wrap (Files/readAllBytes p))))})))
    (catch java.nio.charset.CharacterCodingException _
      {:error (str "content_path file is not valid UTF-8 text: " path)})
    (catch Throwable t
      {:error (str "content_path could not be read: " path " (" (ex-message t) ")")})))

(defn- present? [params k]
  (let [v (get params k)]
    (and (contains? params k) (some? v) (not (and (string? v) (str/blank? v))))))

(defn resolve-params
  "Pure but for `read-fn` (default `read-plain-file`): {:ok params'} with
   :content_path replaced by :content, {:ok params} unchanged when no
   content_path was given, or {:error msg}."
  ([params] (resolve-params params read-plain-file))
  ([params read-fn]
   (if-not (contains? params :content_path)
     {:ok params}
     (let [path (:content_path params)
           clash (first (filter #(present? params %) [:content :content_file :find :replace]))]
       (cond
         (not (and (string? path) (not (str/blank? path))))
         {:error "content_path must be a non-blank string"}

         clash
         {:error (str "content_path cannot be combined with " (name clash)
                      "; give one source of content")}

         :else
         (let [{:keys [text error]} (read-fn path)]
           (if error
             {:error error}
             {:ok (-> params (dissoc :content_path) (assoc :content text))})))))))

(defn guard
  "Wrap handler `h` (params -> MCP response) so content_path is resolved first;
   a refusal answers an MCP error and `h` never runs."
  [h]
  (fn [params]
    (let [{:keys [ok error]} (resolve-params (or params {}))]
      (if error
        (mcp-error (str "memory: " error ". Nothing was written."))
        (h ok)))))

(m/=> read-plain-file [:=> [:cat :string]
                        [:map
                         [:text {:optional true} :string]
                         [:error {:optional true} :string]]])
(m/=> resolve-params [:function
                      [:=> [:cat :map] :map]
                      [:=> [:cat :map ifn?] :map]])
(m/=> guard [:=> [:cat ifn?] ifn?])
