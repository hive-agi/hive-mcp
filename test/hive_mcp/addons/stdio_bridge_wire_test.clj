(ns hive-mcp.addons.stdio-bridge-wire-test
  "Wire golden of the stdio bridge: the exact lines it writes to a child MCP
   server (initialize request, initialized notification, tools/list,
   tools/call with and without arguments) and what it makes of the answers
   (tool projection, a result, a JSON-RPC error). The child is a bash script
   that logs every line it reads and answers by method; no MCP server, no
   network, no systemd scope (the child-scope probe is bound to false)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-addon.protocol :as proto]
            [hive-mcp.addons.mcp-bridge :as bridge]
            [hive-mcp.addons.stdio-bridge :as stdio]
            [hive-mcp.system.child-scope :as child-scope]
            [hive-test.golden :refer [deftest-golden-fn]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private fake-server
  (str/join
   "\n"
   ["log=\"$1\""
    "while IFS= read -r line; do"
    "  printf '%s\\n' \"$line\" >> \"$log\""
    "  if [[ $line =~ \\\"id\\\":([0-9]+) ]]; then id=${BASH_REMATCH[1]}; else continue; fi"
    "  case \"$line\" in"
    "    *'\"method\":\"initialize\"'*)"
    "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{\"tools\":{}},\"serverInfo\":{\"name\":\"fake\",\"version\":\"1\"}}}\\n' \"$id\";;"
    "    *'\"method\":\"tools'*'list\"'*)"
    "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"tools\":[{\"name\":\"echo\",\"title\":\"Echo\",\"description\":\"Echo it\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}]}}\\n' \"$id\";;"
    "    *'\"name\":\"fail\"'*)"
    "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"error\":{\"code\":-32602,\"message\":\"Unknown tool: fail\"}}\\n' \"$id\";;"
    "    *'\"name\":\"empty\"'*)"
    "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s}\\n' \"$id\";;"
    "    *)"
    "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"ok\"}]}}\\n' \"$id\";;"
    "  esac"
    "done"
    ""]))

(defn scenario
  "Run one bridge session against the fake server; answer what it wrote and
   what it answered."
  []
  (let [dir    (.toFile (java.nio.file.Files/createTempDirectory
                         "stdio-wire" (make-array java.nio.file.attribute.FileAttribute 0)))
        script (io/file dir "fake-mcp.sh")
        log    (io/file dir "wire.log")
        b      (stdio/->stdio-bridge :bridge/wire)]
    (spit script fake-server)
    (try
      (binding [child-scope/*probe* (constantly false)]
        (let [start  (proto/initialize! b {:command ["bash" (str script) (str log)]})
              tools  (bridge/list-remote-tools b)
              called (bridge/call-tool b "echo" {"text" "hi"})
              bare   (bridge/call-tool b "echo" nil)
              failed (bridge/call-tool b "fail" {})
              empty  (bridge/call-tool b "empty" {})]
          {:start  start
           :tools  tools
           :called called
           :bare   bare
           :failed failed
           :empty  empty
           :wire   (str/split-lines (slurp log))}))
      (finally
        (bridge/stop-bridge! b)
        (run! io/delete-file (reverse (file-seq dir)))))))

(deftest-golden-fn stdio-bridge-wire-golden
  "test/golden/addons/stdio-bridge-wire.edn"
  scenario)

(deftest the-session-wrote-seven-lines
  (let [{:keys [wire tools]} (scenario)]
    (is (= 7 (count wire)))
    (is (= ["echo"] (mapv :name tools)))))
