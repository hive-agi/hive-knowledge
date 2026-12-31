# ADR: hive-knowledge.artisan — Bounded Context for Code-Shaping

**Status:** Proposed (2026-05-28)
**Refines:** an earlier design decision (CPPB + Stratified Design × Hive Foundation Libraries)
**Applies:** an earlier design decision (Refactor façade pattern), an earlier design decision (ISP role-sized ports), feedback `20260508171626-15d897d5` (DIP/ISP backend-neutral schema naming)
**Related:** an earlier design decision (artisan layout), an earlier design decision (shape vs excavate vs map)

## Context

`hive-knowledge` houses three orthogonal concerns that are currently entangled at the top-level directory layer:

1. **Shaping** code — `action_algebra/` (10 files, ~3k LOC) + `carto_editing/` (49 files, 15961 LOC). Source-form mutation, refactoring recipes, reversible verdicts, transactional patches.
2. **Excavating** meaning — `provenance/`, `enrichment/`. Tracking edits over time, complexity, pattern detection.
3. **Mapping** the territory — `cartography/`. Indices, graph, navigation, scan/sync.

The shaping concern is split across two top-level dirs that mutually depend (AA verbs lower into carto recipes; AAMCP-F2 case study confirms every AA verb touch also touches a carto recipe). This produces:

- **Naming drift**: `carto_editing` reads as "an editing aspect of carto", but it is the canonical shape-the-code subdomain — `cartography` is the read-side map.
- **Hot files**: `carto_editing/composites.clj` 1807 LOC, `carto_editing/queries.clj` 1538 LOC. Each mixes three CPPB stages (Promote helpers + Pipeline orchestration + Boundary effects via carto store).
- **Stale stratification scaffolding**: `protocols.clj` already exposes 6 ISP-segregated ports (ISnippetResolver, ICartoIntentResolver, IKgTransactionPlanner, IStructuralPatchCompiler, IIoEffectCompiler, IRefactorVerifier), and `kg_plan/`, `propagation/`, `interceptors/`, `suggest/` subdirs already exist. The stratification is half-built — the layout doesn't yet reflect it.
- **Future extractability blocked**: a `libs/edit-engine` carve-out cannot be mechanical while the shape subdomain straddles two top-level directories of the host project.

## Decision

Introduce a new bounded-context directory `src/hive_knowledge/artisan/` with two children:

```
src/hive_knowledge/artisan/
  action_algebra/   (moved from src/hive_knowledge/action_algebra/)
  carto/            (moved from src/hive_knowledge/carto_editing/)
```

Inside `artisan/carto/`, decompose along CPPB stages and DDD subdomains:

```
artisan/carto/
  read/        ; Collect — KG/snippet/file read paths (queries split)
    resolve.clj definition.clj callers.clj callees.clj implements.clj
    search.clj cut_edges.clj verify_iso.clj edge_helpers.clj
    snippet_cache.clj kondo_cache.clj read_file.clj
  resolve/     ; Promote — intent → indexed model
    protocols.clj bridges.clj errors.clj enrichment.clj
  plan/        ; Pipeline (pure) — KG tx plan + patch ADT
    kg_plan/{common,form,move,projection}.clj
    patch.clj patch_algebra.clj
    ns_form.clj patch_build.clj alias.clj ns_refs.clj resolve_qns.clj
  recipes/     ; Pipeline (pure) — composable transforms (composites split)
    extract_ns.clj rename.clj inline_form.clj prune_requires.clj
    move_forms.clj update_callers.clj path_rewrite.clj
    reverse_compile.clj rewrite.clj try_catch.clj
  verify/      ; Pipeline (pure) — preconditions + behavioral checks
    behavior_iso.clj effect_oracle.clj property_inference.clj
    speculate.clj write_diff.clj
  suggest/     ; Pipeline (advisor) — unchanged (already stratified)
    core.clj graph.clj protocols.clj solver.clj
  apply/       ; Boundary — FS / events / async propagation
    patch_apply.clj events.clj move_forms_tx.clj
    propagation/{common,store}.clj
    interceptors/{chain,errors,registry}.clj
  ;; cross-cutting (root of carto/)
  config.clj response.clj preview.clj preload.clj compression.clj
  recipe.clj   ; recipe registry surface
```

`artisan/action_algebra/` retains its current 10-file flat layout (already CPPB-aligned: store/log/commit/undo are Boundary; action/invert/law/resolve_ctx are Promote; core/verdict_cache are Pipeline).

### Why `artisan`

> *"One trained to manual dexterity in some mechanic art or trade"* (handicraftsman, mechanic).

Captures the subdomain semantics — skilled, reversible, semantics-preserving operations on source forms. Rejected alternatives: `edit/` (grep-noisy), `editing/` (verb-as-noun), `code_edit/` (redundant), `mutate/` (too narrow — excludes read-side query helpers).

### Subdomain orthogonality (DDD)

| Subdomain | Question | Lives in |
|---|---|---|
| **shape** | *How do I operate on this code?* | `artisan/` |
| **excavate** | *What does this code mean?* | `provenance/`, `enrichment/` |
| **map** | *What is the shape of this codebase?* | `cartography/` |

Cross-subdomain coupling is **event-based only**. `artisan/carto/apply/events.clj` emits; `provenance/` and `cartography/` listen. No direct upward calls.

### Façade compatibility

Per refactor-façade an earlier design decision: leave thin facades behind at the old paths during the transition.

```clojure
(ns hive-knowledge.carto-editing.composites)
(require '[hive-knowledge.artisan.carto.recipes.extract-ns :as extract-ns]
         '[hive-knowledge.artisan.carto.recipes.rename     :as rename]
         '[hive-knowledge.artisan.carto.recipes.inline-form :as inline]
         ...)
(def extract-namespace extract-ns/extract-namespace)
(def rename-symbol     rename/rename-symbol)
(def inline-form       inline/inline-form)
...
```

`def`-aliases (not `defn`-wrappers) so `with-redefs` on the façade var still intercepts.

## Consequences

### Positive

- **DDD-honest layout**: directory tree mirrors the actual bounded contexts of the project.
- **Hot-file relief**: composites 1807→~5 files of ~200 LOC each; queries 1538→~9 files of ~150 LOC each. Each leaf belongs to exactly one CPPB stage.
- **ISP-enabled testing**: protocols.clj's 6 ports become first-class — each stage gets test doubles independent of the others.
- **Future carve-out is mechanical**: `libs/edit-engine` = `mv hive-knowledge/src/hive_knowledge/artisan libs/edit-engine/src/edit_engine`, change `:as` aliases, done.
- **Stale stratification scaffolding lights up**: `protocols.clj`, `kg_plan/`, `propagation/`, `interceptors/`, `suggest/` already imply this layout — the move makes them load-bearing.

### Negative

- **Large rename**: 59 source files + tests + memory provenance refs. Touches every requirer of `hive-knowledge.action-algebra.*` and `hive-knowledge.carto-editing.*` namespaces.
- **Memory provenance drift**: hive memory entries tagged `ns:hive-knowledge.carto-editing.*` become stale — accepted; rename lazily as memories are touched.
- **Façade lifetime**: facades are debt. Commit to a removal date (proposed: +3 months, 2026-08-28) at which point all internal callers must use the new paths.

### Neutral

- **action_algebra/ shape unchanged** — only its location moves. The 10-file flat layout is already CPPB-aligned per its own conventions.

## Migration plan

Sequenced to minimize working-tree pain and let lings run independent legs.

1. **Phase 0 — land in-flight work** (prereq). Commit AAMCP-F2b-v2a/v2b (done, `0713a3d`). Commit undo-v2 phase 1 dedup (blocked on GPG). Settle any other AA WIP into discrete commits.
2. **Phase 1 — move `action_algebra/` → `artisan/action_algebra/`**. One atomic commit. Rewrite `(ns hive-knowledge.action-algebra.*)` → `(ns hive-knowledge.artisan.action-algebra.*)` and all requires. Add a façade at `src/hive_knowledge/action_algebra.clj` if there's an existing aggregate, else skip. Run full AA test suite.
3. **Phase 2 — establish `artisan/carto/` skeleton**. Create the empty subdir tree. Move pure leaf files first (low-coupling): `kg_plan/*`, `suggest/*`, `interceptors/*`, `propagation/*`, `recipes/try_catch.clj`. Each is its own commit.
4. **Phase 3 — split composites.clj**. Extract 4 recipes (`extract_ns`, `rename`, `inline_form`, `prune_requires`) into `recipes/`. Extract NS-surgery helpers (`ns_form`, `patch_build`, `alias`, `ns_refs`, `resolve_qns`) into `plan/`. Leave `composites.clj` as a façade. Use `carto extract-namespace` recipe where possible.
5. **Phase 4 — split queries.clj**. Extract 7 read tools (`definition`, `callers`, `callees`, `implements`, `search`, `cut_edges`, `verify_iso`) into `read/`. Shared helpers into `read/resolve.clj` and `read/edge_helpers.clj`.
6. **Phase 5 — relocate the rest**. Apply directory map: read/, resolve/, plan/, recipes/, verify/, apply/, cross-cutting.
7. **Phase 6 — layer-violation sweep**. clj-kondo + manual: assert no upward calls (apply → verify → recipes → plan → resolve → read; or to cross-cutting). Assert no `provenance`/`cartography` direct imports from `artisan/`.
8. **Phase 7 — facade removal milestone**. After all internal callers migrate (+ ~3 months), delete `carto_editing/` and `action_algebra/` façade files.

Lings can run Phases 3, 4, 5 mostly in parallel with claim ownership of disjoint file subsets via the swarm claims system. The composites.clj + queries.clj splits are the high-coupling phases — one ling each to avoid the F2b composites contention we saw in this session.

## References

- Decision: hive-knowledge.artisan layout — an earlier design decision
- Principle: shape vs excavate vs map — an earlier design decision
- CPPB + Stratified Design × Hive — an earlier design decision
- Refactor façade convention — an earlier design decision
- ISP role-sized ports — an earlier design decision
- DIP/ISP backend-neutral schema naming — an earlier design decision
- till-crm CPPB layer mapping (exemplar) — an earlier design decision
- Existing in-tree protocols.clj (6 ports already segregated) — `src/hive_knowledge/carto_editing/protocols.clj`
