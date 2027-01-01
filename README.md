<img src="doc/art/knowledge-banner.png" width="100%" alt="hive-knowledge: a bee in amber, in the middle of a graph of memories">

# hive-knowledge

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-knowledge.svg)](https://clojars.org/io.github.hive-agi/hive-knowledge)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-knowledge)](https://cljdoc.org/d/io.github.hive-agi/hive-knowledge/CURRENT)
[![CI](https://github.com/hive-agi/hive-knowledge/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-knowledge/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The knowledge layer of [hive-mcp](https://github.com/hive-agi/hive-mcp): it
finds patterns across memory entries, decides which memory to show and when, and
runs the guard that judges the tool calls of agents. It is an addon: hive-mcp
finds it on the classpath and starts it.

## Install

```clojure
io.github.hive-agi/hive-knowledge {:mvn/version "0.8.1"}
```

## What is in it

| namespace | contents |
|---|---|
| `hive-knowledge.graph.*` | emergence, cross-project promotion and quality of the knowledge graph |
| `hive-knowledge.graph-algos.*` | graph algorithms behind ports: centrality, communities, recall, impact |
| `hive-knowledge.crystal.*` | the life cycle of a memory: promotion, decay, recall |
| `hive-knowledge.activation.*` | rules that decide when a memory is shown |
| `hive-knowledge.guard.*` | the `hive.guard` addon over the [hive-guard](https://github.com/hive-agi/hive-guard) engine |
| `modules/working-memory` | a working-memory store on Datalevin, with its own `deps.edn` |

The library never requires hive-mcp. A call into the host is resolved late, and
degrades when the host is absent.

## Extension points

| capability | register with |
|---|---|
| `:guard-projections` | `hive-guard.core.registry/register!` |
| `:activation-rules` | `hive-knowledge.activation.registry/register!` |

## Project permissions for agents

An agent opened in one workspace can request access to a different project for
the rest of its session or for 1–480 minutes. Only the operator's approval
installs the permission. Later calls from that session into the approved project
reuse it, including calls made by a spawned agent whose working directory still
belongs to its original workspace.

Use the session ID printed in the guard's refusal. For example, through the
`multi` tool:

```json
{"operations":[{"tool":"guard","command":"permission","session":"ling-assay","project":"hive-assay","duration":"session","reason":"Implement the assay task from this workspace"}]}
```

For two hours, replace `"duration":"session"` with `"minutes":120`.
`"duration":"timed"` may also be supplied with `minutes`. The approval prompt
names the session, project, duration and reason. Time starts at approval;
subsequent tool use does not extend it. Denial, timeout, an unavailable consent
channel or an invalid request installs nothing.

List active permissions with `{"operations":[{"tool":"guard","command":"permissions"}]}`.
Revoke one with:

```json
{"operations":[{"tool":"guard","command":"revoke-permission","session":"ling-assay","project":"hive-assay"}]}
```

Permissions apply only to the project-scope ask rule. Other sessions, other
projects, `scope=all`, and other guard rules still require their own checks.
For MCP calls without a harness session ID, the guard uses the verified caller
ID, then the transport caller ID. A model-supplied `agent_id` cannot select a
permission. Permissions live in memory and are forgotten on a JVM restart;
they are not permanent edits to the project's rules.

## Test

```
clojure -M:test
```

The JVM needs `--add-modules=jdk.incubator.vector`; the `:test` alias sets it.

<!-- addon-links:start -->
## Connected addons

These addons build on it:

- [hive-agent](https://github.com/hive-agi/hive-agent): The agent loop runtime of hive-mcp: any model provider, headless, with sandboxed tools and per-run transcripts.
- [hive-carto](https://github.com/hive-agi/hive-carto): Code as data for Clojure: an index of a code base as a graph of forms, structural search, and edits one form at a time. An addon of hive-mcp.

The [whole graph](https://github.com/hive-agi/.github/blob/main/skills/hive-addons/references/graph.md) shows how all hive addons connect.
<!-- addon-links:end -->

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
