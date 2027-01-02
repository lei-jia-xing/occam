# Occam Formal Verification (Lean 4)

Machine-checked Lean 4 proofs over the abstract reduction model (zero `sorry`):

- [`Proofs/DAG.lean`](Proofs/DAG.lean): temporal dependency DAG acyclicity, backward-slice soundness, and closure minimality.
- [`Proofs/EditIntervals.lean`](Proofs/EditIntervals.lean): maximum-weight edit selection and the endpoint rule for adjacent replacements.
- [`Proofs/OrderedWindow.lean`](Proofs/OrderedWindow.lean): ordered retirement equivalence for deterministic verdicts with a shared cache and budget, plus budget impact of speculative starts.
- [`Proofs/Reduction.lean`](Proofs/Reduction.lean): reduction measure monotonicity, well-founded termination, and fixed-point convergence.
- [`Proofs/Minimality.lean`](Proofs/Minimality.lean): audit and closure 1-minimality, plus the lower bound requiring each distinct singleton deletion to be observed from Boolean oracle answers.
- [`Proofs/TraceProjection.lean`](Proofs/TraceProjection.lean): local checker for statement deletions under deterministic read-determined effects, preserving ordered oracle events.
- [`Proofs/QueryBounds.lean`](Proofs/QueryBounds.lean): exponential black-box global-optimality lower bound and QuickXplain query bounds under upward closure.
- [`Proofs/RejectionCertificates.lean`](Proofs/RejectionCertificates.lean): sound audit skips via signed partial-assignment certificates and Benders rejection bounds.
- [`Proofs/ExactSearch.lean`](Proofs/ExactSearch.lean): backend-independent statement-deletion frontier soundness, cost pruning, finite termination, global byte-minimum optimality, and interruption cost bounds.
- [`Proofs/ScopedOracle.lean`](Proofs/ScopedOracle.lean): exact optimization over independent disjoint blocks, local predicate recovery from scoped observations, and the star-graph scalar lower bound.
- [`Proofs/ScopedDecomposition.lean`](Proofs/ScopedDecomposition.lean): separator recurrence optimality/infeasibility and global mask reconstruction from compatible local rows.
- [`Proofs/ScopedBlockSearch.lean`](Proofs/ScopedBlockSearch.lean): cost-ordered mask enumeration, local optimality, synchronized `2^w - 1` round bound for block width `w`, and interruption bounds.
- [`Proofs/ScopedForestSearch.lean`](Proofs/ScopedForestSearch.lean): extremal-completion cost bounds, optimality at an accepted lower-bound candidate, and probe bounds for on-demand forest search.
- [`Proofs/ScopedCovering.lean`](Proofs/ScopedCovering.lean): deterministic conditional-expectation covering rate (`1 / 2^w` per probe) and matching logarithmic upper and lower bounds for covering all pairs.

## Running

```bash
make proof-check
# or directly:
cd proofs && lake build
```

## Model assumptions

The proofs formalize abstract DAGs, search algorithms, and deterministic traces
(see [verification scope](../docs/ARCHITECTURE.md#5-verification-boundaries) for
how the Haskell frontend and DBMS runners are tested).

- **Query and certificate bounds:** fixed edit domain with deterministic
  conclusive verdicts; QuickXplain additionally assumes upward closure, and
  certificate reuse assumes validity across every matching completion.
- **Trace projection:** declared reads determine modeled writes and events, and
  recorded events determine the oracle verdict.
- **Scoped search:** each reported component satisfies locality; full vector
  recovery assumes a complete component vector on rejection, while on-demand
  forest search assumes at least one false local verdict per rejection.
