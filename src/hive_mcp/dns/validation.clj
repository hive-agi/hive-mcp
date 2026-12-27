(ns hive-mcp.dns.validation
  "Input validation for REPL evaluation requests.
   
   validate at system boundaries.
   
   Validates:
   - Code must be non-empty string
   - Mode must be :silent or :explicit (if provided)
   - Port must be valid port number (1-65535) if provided
   - Timeout must be positive integer if provided"
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


(defn validate-code
  "Validate that code is a non-empty string.
   
   Throws ex-info with :validation type on failure."
  [code]
  (when (nil? code)
    (throw (ex-info "Code is required"
                    {:type :validation
                     :field :code
                     :reason :missing})))
  (when-not (string? code)
    (throw (ex-info "Code must be a string"
                    {:type :validation
                     :field :code
                     :reason :invalid-type
                     :received (type code)})))
  (when (str/blank? code)
    (throw (ex-info "Code cannot be empty or blank"
                    {:type :validation
                     :field :code
                     :reason :blank}))))

(m/=> validate-code [:=> [:cat :any] :nil])

(defn validate-mode
  "Validate that mode is :silent or :explicit (if provided).
   
   Throws ex-info with :validation type on failure."
  [mode]
  (when mode
    (when-not (keyword? mode)
      (throw (ex-info "Mode must be a keyword"
                      {:type :validation
                       :field :mode
                       :reason :invalid-type
                       :received (type mode)})))
    (when-not (#{:silent :explicit} mode)
      (throw (ex-info "Invalid mode"
                      {:type :validation
                       :field :mode
                       :reason :invalid-value
                       :valid #{:silent :explicit}
                       :received mode})))))

(m/=> validate-mode [:=> [:cat :any] :nil])

(defn validate-port
  "Validate that port is a valid port number (1-65535) if provided.
   
   Throws ex-info with :validation type on failure."
  [port]
  (when port
    (when-not (integer? port)
      (throw (ex-info "Port must be an integer"
                      {:type :validation
                       :field :port
                       :reason :invalid-type
                       :received (type port)})))
    (when-not (<= 1 port 65535)
      (throw (ex-info "Port must be between 1 and 65535"
                      {:type :validation
                       :field :port
                       :reason :out-of-range
                       :valid-range [1 65535]
                       :received port})))))

(m/=> validate-port [:=> [:cat :any] :nil])

(defn validate-timeout
  "Validate that timeout is a positive integer if provided.
   
   Throws ex-info with :validation type on failure."
  [timeout]
  (when timeout
    (when-not (integer? timeout)
      (throw (ex-info "Timeout must be an integer"
                      {:type :validation
                       :field :timeout
                       :reason :invalid-type
                       :received (type timeout)})))
    (when-not (pos? timeout)
      (throw (ex-info "Timeout must be positive"
                      {:type :validation
                       :field :timeout
                       :reason :invalid-value
                       :received timeout})))))

(m/=> validate-timeout [:=> [:cat :any] :nil])

(defn validate-buffer-name
  "Validate that buffer_name is a non-empty string if provided.
   
   Throws ex-info with :validation type on failure."
  [buffer-name]
  (when buffer-name
    (when-not (string? buffer-name)
      (throw (ex-info "Buffer name must be a string"
                      {:type :validation
                       :field :buffer_name
                       :reason :invalid-type
                       :received (type buffer-name)})))
    (when (str/blank? buffer-name)
      (throw (ex-info "Buffer name cannot be empty or blank"
                      {:type :validation
                       :field :buffer_name
                       :reason :blank})))))

(m/=> validate-buffer-name [:=> [:cat :any] :nil])

(defn validate-line-number
  "Validate that line is a positive integer if provided.
   
   Throws ex-info with :validation type on failure."
  [line]
  (when line
    (when-not (integer? line)
      (throw (ex-info "Line number must be an integer"
                      {:type :validation
                       :field :line
                       :reason :invalid-type
                       :received (type line)})))
    (when-not (pos? line)
      (throw (ex-info "Line number must be positive"
                      {:type :validation
                       :field :line
                       :reason :invalid-value
                       :received line})))))

(m/=> validate-line-number [:=> [:cat :any] :nil])

(defn validate-eval-request
  "Validate a REPL evaluation request.
   
   Validates all fields and throws ex-info with :validation type on first failure.
   
   Required:
   - code: non-empty string
   
   Optional:
   - mode: :silent or :explicit
   - port: integer 1-65535
   - timeout: positive integer
   
   Example:
   (validate-eval-request {:code \"(+ 1 2)\"})
   (validate-eval-request {:code \"(println 1)\" :mode :silent :port 7888 :timeout 5000})
   
   Throws:
   (ex-info \"Code is required\" {:type :validation :field :code :reason :missing})
   (ex-info \"Invalid mode\" {:type :validation :field :mode :reason :invalid-value ...})"
  [{:keys [code mode port timeout]}]
  (validate-code code)
  (validate-mode mode)
  (validate-port port)
  (validate-timeout timeout))

(m/=> validate-eval-request [:=> [:cat [:maybe :map]] :nil])

(defn validate-cider-eval-request
  "Validate a CIDER evaluation request (code only required).
   
   Validates code field and throws ex-info with :validation type on failure.
   
   Example:
   (validate-cider-eval-request {:code \"(+ 1 2)\"})
   
   Throws:
   (ex-info \"Code is required\" {:type :validation :field :code :reason :missing})"
  [{:keys [code]}]
  (validate-code code))

(m/=> validate-cider-eval-request [:=> [:cat [:maybe :map]] :nil])

(defn validate-buffer-request
  "Validate a buffer operation request (buffer_name required).
   
   Validates buffer_name field and throws ex-info with :validation type on failure.
   
   Example:
   (validate-buffer-request {:buffer_name \"*scratch*\"})
   
   Throws:
   (ex-info \"Buffer name cannot be empty\" {:type :validation :field :buffer_name ...})"
  [{:keys [buffer_name]}]
  (validate-buffer-name buffer_name))

(m/=> validate-buffer-request [:=> [:cat [:maybe :map]] :nil])

(defn validate-goto-line-request
  "Validate a goto-line request (line number required).
   
   Validates line field and throws ex-info with :validation type on failure.
   
   Example:
   (validate-goto-line-request {:line 42})
   
   Throws:
   (ex-info \"Line number must be positive\" {:type :validation :field :line ...})"
  [{:keys [line]}]
  (validate-line-number line))

(m/=> validate-goto-line-request [:=> [:cat [:maybe :map]] :nil])

(defn wrap-validation-error
  "Wrap a validation error for MCP response format.

   Converts ex-info validation errors into user-friendly error responses.

   Returns map with :type, :text, and :isError keys suitable for MCP response."
  [e]
  (let [data (ex-data e)]
    {:type "text"
     :text (str "Validation error: " (.getMessage e)
                (when-let [field (:field data)]
                  (str " (field: " (name field) ")"))
                (when-let [valid (:valid data)]
                  (str " (valid values: " valid ")"))
                (when-let [range (:valid-range data)]
                  (str " (valid range: " (first range) "-" (second range) ")")))
     :isError true}))

(m/=> wrap-validation-error [:=> [:cat :any] [:map [:type [:= "text"]] [:text :string] [:isError [:= true]]]])

(defn escape-elisp-string
  "Escape a string for safe inclusion in Elisp code.

   Escapes backslashes and double quotes for Elisp string literals.

   Example:
   (escape-elisp-string \"hello \\\"world\\\"\")
   => \"hello \\\\\\\"world\\\\\\\"\""
  [s]
  (when s
    (-> s
        (str/replace "\\" "\\\\")
        (str/replace "\"" "\\\""))))

(m/=> escape-elisp-string [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn elisp-string
  "Wrap a string as an escaped Elisp string literal with quotes.

   DRY: Replaces the repeated pattern:
     (str \"\\\"\" (escape-elisp-string x) \"\\\"\")

   Example:
     (elisp-string \"hello world\") => \"\\\"hello world\\\"\"
     (elisp-string nil) => nil"
  [s]
  (when s
    (str "\"" (escape-elisp-string s) "\"")))

(m/=> elisp-string [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn elisp-optional
  "Wrap an optional value as an Elisp string or return nil.

   DRY: Replaces conditional elisp string wrapping patterns.
   Returns nil for nil/empty input, elisp-string otherwise.

   Example:
     (elisp-optional \"value\") => \"\\\"value\\\"\"
     (elisp-optional nil) => nil
     (elisp-optional \"\") => nil"
  [s]
  (when (and s (seq s))
    (elisp-string s)))

(m/=> elisp-optional [:=> [:cat [:maybe :string]] [:maybe :string]])

;; ============================================================
;; Case Conversion (snake_case <-> kebab-case)
;; ============================================================
;; MCP SDK asymmetry: OUTPUT converts keys to camelCase, but INPUT
;; does NOT auto-convert. Tool handlers receive snake_case from JSON
;; but Clojure idiom prefers kebab-case.

(defn snake->kebab
  "Convert snake_case string to kebab-case.

   Example:
     (snake->kebab \"some_key\") => \"some-key\"
     (snake->kebab \"multi_word_key\") => \"multi-word-key\""
  [s]
  (when s
    (str/replace s "_" "-")))

(m/=> snake->kebab [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn normalize-key
  "Convert snake_case keyword to kebab-case keyword.

   Example:
     (normalize-key :some_key) => :some-key
     (normalize-key :agent_id) => :agent-id
     (normalize-key :already-kebab) => :already-kebab

   Non-keyword values pass through unchanged."
  [k]
  (if (keyword? k)
    (keyword (namespace k) (snake->kebab (name k)))
    k))

(m/=> normalize-key [:=> [:cat :any] :any])

(defn normalize-params
  "Convert all snake_case keys in a map to kebab-case.

   Handles the MCP SDK asymmetry where JSON input arrives with snake_case
   keys but Clojure idiom prefers kebab-case.

   Example:
     (normalize-params {:some_key 1 :other_value 2})
     => {:some-key 1 :other-value 2}

   Non-keyword keys pass through unchanged.
   Nested maps are NOT recursively normalized (by design - values stay as-is)."
  [m]
  (when m
    (into {} (map (fn [[k v]] [(normalize-key k) v]) m))))

(m/=> normalize-params [:=> [:cat [:maybe :map]] [:maybe :map]])
