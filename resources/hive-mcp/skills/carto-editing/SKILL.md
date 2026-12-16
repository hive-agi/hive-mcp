---
name: carto-editing
description: How to read, search and edit Clojure (and other indexed source) through carto instead of text tools, and the edit gotchas that cost time. Use before touching any .clj, .cljc, .cljs or .edn source.
primer: Clojure source - read_form/write_form/insert_form/delete_form/ns_edit/carto_search; never edit, sed or file_write a .clj
memory:
  id: seed-hive-carto-editing
  type: convention
  tags: [carto, clojure, editing, carto-first]
  maps-to: ["20260215204031-61712908", "20261001143231-0dda039a"]
---

# Carto editing

Carto is hive's structural index of source code. It answers by qualified name
(`ns/fn`) instead of by string, keeps forms balanced on write, and reindexes
the file after each edit.

## Read and search

- One form: `carto read-form qn=my.ns/fn` (lings: `read_form`).
- A file or a region: `carto read-file file=<abs path> mode=raw start-line=.. end-line=..`.
- Find a name or phrase: `carto carto_search` (lings: `carto_search`), `carto semantic-grep`, `carto structural-grep`.
- Who calls what: `carto carto_callers`, `carto carto_callees`, `carto carto_refs`, `carto impact`.
- A namespace's surface: `carto ns namespace=my.ns`.
- A cold scope: `carto auto directory=<repo>` indexes it first.

Not shell `cat`/`grep`/`sed` over source: a guard refuses them and names the carto call.

## Edit

- Replace a form: `carto write-form qn=my.ns/fn new-body="(defn fn ...)"` (lings: `write_form`).
- Add a form: `carto insert-form file=.. after=my.ns/other new-body=..` (lings: `insert_form`).
- Remove a form: `carto delete-form qn=..` (lings: `delete_form`).
- Requires and imports: `carto ns-edit op=add-require ns=.. as=..` (lings: `ns_edit`). Never retype a whole `ns` form; that drops specs silently and is refused.
- A new file: `carto create-file path=.. content=..`.
- Pass `verify-load?=true` to reload the changed file in your REPL and see compile errors.

## Gotchas

- Never batch two edits to one file when one is addressed by LINE (raw-splice, start-line/end-line): the first edit shifts the lines of the second. Line edits are sequential, each re-reads the region, and you read `:deleted-text` in the answer. Edits addressed by qn can be batched.
- Every public `defn` in hive-mcp needs an `m/=>` malli contract (the contract coverage gates fail otherwise).
- After an edit, reload in YOUR REPL (`clojure_eval port=<yours>`), then run the namespace's tests there.
