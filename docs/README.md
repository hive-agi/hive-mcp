# docs/

Design notes and decisions about the code in this repository: ADRs (`adr/`),
perf investigations (`perf/`), and one-off write-ups (`launch-config.md`,
`tag-query-perf.md`, `forge-execution-personas.md`).

This is **not** the user documentation site. That lives elsewhere:

| What | Where |
|---|---|
| The documentation source (the wiki) | `github.com/hive-agi/hive-mcp/wiki`, checked out in the fleet as `hive-mcp-wiki-github` |
| The rendered site | https://docs.hive-mcp.com |
| `llms.txt` (llmstxt.org format) | https://docs.hive-mcp.com/llms.txt, **generated** from the wiki |

`llms.txt` is not hand-written here or there: the docs-site renderer emits it
(`k8s-agi/contexts/home-lab/hive-docs/build/build.clj`, run by `./regen.sh` in
that overlay), one entry per wiki page with a link to the rendered page and to
its canonical markdown. Adding a wiki page adds an entry with no edit anywhere.

So to change what an agent reads at `docs.hive-mcp.com/llms.txt`, edit the wiki
page, then regenerate the site (`./regen.sh` in that overlay) and apply it.
