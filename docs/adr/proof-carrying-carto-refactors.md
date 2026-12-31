# ADR: Proof-Carrying Carto Refactors (PCCR)

- **Status**: accepted
- **Date**: 2026-07-14
- **Scope**: `hive-knowledge.cartography.verify.*`, `hive-knowledge.carto-editing.certified-recipe`, `hive-knowledge.artisan.carto.algebra.laws`, `proofs/hive_knowledge/proofs/patch_algebra.clj`

## Context

Carto could already rewrite code structurally, and a verify ladder (kondo, malli,
Typed Clojure, generative, ansatz) already existed. But the ladder was an orphan
island: nothing an agent actually calls consulted it, and a recipe's `apply` ran
whether or not any rung had discharged anything. "The tests passed" was the only
witness a refactor carried, and it was carried informally.

Refactors compose. If every composite refactor had to be re-verified end to end,
verification cost would grow with the size of the change and nobody would pay it.

## Decision

A recipe is a morphism `Spec -> (Patch × Certificate)`, and **certification is a
functor from the patch monoid**:

```
certify(concat A B) = compose(certify A, certify B)
```

Prove the atoms, prove the compositionality lemma **once**, and every composite
inherits its witness for free. Concretely:

- **Certificate** = `{:tier :verdict :obligations :anchors :evidence}`.
  - `tier` is a graded ladder: `:none < :structural < :malli < :typed < :generative < :proof`.
  - `verdict` is `:proven | :unknown | :needs-review | :refuted`.
- **`compose`** = meet-tier × combine-verdict × union-obligations × union-anchors
  × merge-evidence. `identity-certificate` is its unit; `:refuted` absorbs.
  The meet is what makes it honest: a composite is only as strong as its weakest
  part, and nothing is ever silently upgraded.
- **Laws are proof obligations.** A recipe DECLARES the algebra law its rewrite
  instantiates (`defrecipe … {:obligations #{:cancellation/add-remove-require}}`).
  A law reaches `:proof` iff a kernel-checked ansatz theorem discharges it.
- **The gate REFUSES.** `certified-recipe/gate` fails the apply when the
  certificate falls short of the requested `:required-tier`, reporting the tier
  achieved and the shortfall. It does not warn-and-apply.

### Why the meet, and why certification is structural

Deriving a composite's tier by pooling its parts' evidence (max over witnesses)
does **not** commute with `compose`'s meet:

```
meet(max(a,c), max(b,d)) ≠ max(meet(a,b), meet(c,d))
```

A patch proven at `:proof` via a law, composed with one at `:malli` via the
ladder, pools to `:none`. So `certify-patch` recurses the patch tree and composes
children — certification is structural, mirroring the patch's own shape.

### Ansatz is the only proof source

Lean **corroborates** (`laws/lean-corroborated?`); it does not certify. Only a
kernel-checked ansatz artifact mints `:proof`. The rung reaches the prover through
`requiring-resolve`, so hive-knowledge loads with ansatz absent — and then the rung
honestly SKIPS, capping the tier. An empty proof index is the honest default state.

### Witnesses name the proof source, not a blob

A certificate's artifact ref is `ansatz:sha256:<digest of patch_algebra.clj>`. It
content-addresses the source the kernel elaborated, so a third party re-running that
exact text gets those exact theorems. We deliberately do NOT name a serialized env
blob: ansatz 0.2.75 exposes no public writer for one, so such a ref could not be
regenerated or checked — and an unverifiable ref is worse than no ref.

## The compositionality lemma

The north star, kernel-verified in ansatz (`scancel_pconcat_nil`):

```
scancel a = [] → scancel b = [] → scancel (a ++ b) = []
```

Stated naively it resists induction: the IH needs `scancel t = []`, which is false
in the cons case. The unlock is that `scancel` is a **right fold of `push`**. Name
that fold `pushes` and the statement becomes the foldr-over-append homomorphism,
which induction discharges directly:

| theorem | statement |
|---|---|
| `scancel_pushes_nil` | `scancel p = pushes p []` |
| `pushes_pconcat` | `pushes (a ++ b) acc = pushes a (pushes b acc)` |
| `scancel_pconcat` | `scancel (a ++ b) = pushes a (scancel b)` |
| `scancel_pconcat_norm` | `scancel (a ++ scancel b) = scancel (a ++ b)` |
| `scancel_pconcat_nil` | **the compositionality lemma** |

18/18 theorems kernel-verify (`patch-algebra/verify!`).

## Consequences

**The model and the implementation are not the same object.** `scancel` cancels the
ADJACENT inverse pair; the Clojure simplifier cancels at a DISTANCE. They agree on
which ops survive but not on their order, so `:composition/simplify-homomorphism`
holds only up to `nf/equiv?` — strict equality on the flattened patch is FALSE, and
property testing found the counterexample. Every law therefore carries a
`:law/lean {:status :kernel-verified | :not-modeled}` field: a Lean theorem is a
claim about the model, and the property test is what ties the model to the code.
Where they diverge, the divergence is written down rather than papered over.

**Verification is capped, never faked.** Without the `:ansatz` alias the proof rung
skips and certificates top out below `:proof`. `-M:test` and `-M:test:ansatz` are
both green, and mean different things — that is the point.

**Cost is paid once.** The kernel run is memoized on the proof source's digest
(`verify-laws!`, ~5.4s → ~1ms on replay); editing the proofs invalidates the memo
because the digest is the key.

**Global proof state is a test hazard.** The proof index is a process-wide atom, so
whether a law reaches `:proof` depends on the classpath AND on test order. Tests
that care about a tier must pin their own evidence (see `with-empty-proof-index`).

## Alternatives rejected

- **Re-verify composites end to end.** Cost grows with change size; the functor law
  exists precisely to avoid this.
- **Confidence scores as tiers.** A 0.9-confidence heuristic rewrite is still
  `:unknown` at `:none`. Confidence is kept as evidence and never promoted to a
  witness.
- **Warn-on-shortfall.** A gate that a caller can ignore is not a gate.

## Open

- Fressian/konserve replay of a proved env (`ansatz.export.storage` is the intended
  vehicle) — would let a cold JVM skip elaboration entirely, not just a warm one.
- `LadderReport :all-ok` counts `:skip` as pass.
- `VerifyReport :target :any` is a generator bomb.
- The ansatz `try` combinator does not roll back on failure: a failed
  `all_goals (try …)` leaves the goal delta-unfolded, which is what made the first
  compositionality attempts fail. Upstream PR candidate.
