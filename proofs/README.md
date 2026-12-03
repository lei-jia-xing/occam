# Occam Formal Verification (Lean 4)

Machine-checked Lean 4 proofs for the abstract reduction model (zero `sorry`):

- [`Proofs/DAG.lean`](Proofs/DAG.lean): temporal dependency DAG acyclicity, backward-slice soundness, and closure minimality.
- [`Proofs/EditIntervals.lean`](Proofs/EditIntervals.lean) proves maximum-weight edit selection and the endpoint rule for adjacent replacements.
- [`Proofs/OrderedWindow.lean`](Proofs/OrderedWindow.lean) proves ordered retirement equivalence for one invocation with deterministic verdicts and a shared starting cache and budget. It also shows how speculative starts can change the next invocation's remaining budget.
- [`Proofs/Reduction.lean`](Proofs/Reduction.lean): reduction measure monotonicity, well-founded termination, and fixed-point convergence.
- [`Proofs/Minimality.lean`](Proofs/Minimality.lean) proves audit and closure 1-minimality and the need to observe each distinct single deletion when certifying 1-minimality from Boolean oracle answers alone.
- [`Proofs/TraceProjection.lean`](Proofs/TraceProjection.lean) verifies a local checker for statement deletions. With deterministic effects determined by declared reads, the checker preserves the ordered oracle events and can use an earlier writer of the same value.
- [`Proofs/QueryBounds.lean`](Proofs/QueryBounds.lean) proves the exponential black-box query lower bound and the QuickXplain bounds under upward closure on a fixed edit domain.
- [`Proofs/RejectionCertificates.lean`](Proofs/RejectionCertificates.lean) proves sound audit skips with valid signed certificates and bounds the number of distinct bounded-width certificates in an exact search.
- [`Proofs/ExactSearch.lean`](Proofs/ExactSearch.lean) models the backend-independent statement-deletion frontier. It proves that rejection splits and cost pruning preserve every accepted improvement, that rejected trials decrease a finite measure, and that accepting at the minimum bound or exhausting the frontier proves a global byte minimum. It also proves the cost interval supported by an accepted incumbent and a complete frontier at interruption.
- [`Proofs/ScopedOracle.lean`](Proofs/ScopedOracle.lean) proves exact optimization over independent disjoint blocks, local predicate recovery from complete scoped observations, and the scalar lower bound on a star.
- [`Proofs/ScopedDecomposition.lean`](Proofs/ScopedDecomposition.lean) proves that the separator recurrence finds a feasible minimum or establishes infeasibility. It also proves that unique edit introductions let compatible local rows reconstruct a global mask.
- [`Proofs/ScopedBlockSearch.lean`](Proofs/ScopedBlockSearch.lean) proves complete cost-ordered mask enumeration, local optimality, and the synchronized search bound of `2^w - 1` rounds for maximum block width `w` after preflight. It also proves the lower bound from the next admissible trials and the upper bound from combining confirmed local masks at interruption.
- [`Proofs/ScopedForestSearch.lean`](Proofs/ScopedForestSearch.lean) proves that the two extremal completions of partial local tables give tight cost bounds. It proves optimality at an accepted lower-bound candidate, a probe bound of one per initially unknown rejecting row plus at most one accepting probe, and a lower bound from the number of required rejection rows a probe can report.
- [`Proofs/ScopedCovering.lean`](Proofs/ScopedCovering.lean) proves that deterministic conditional expectation covers at least a `1 / 2^w` fraction of outstanding rows per probe. It proves the resulting logarithmic bound and a matching logarithmic lower bound for covering all pairs.

## Running

```bash
make proof-check
# or directly:
cd proofs && lake build
```

## Scope

The proofs cover abstract DAGs, reduction algorithms, and deterministic traces. Applying the trace result to a runner requires justifying that the declared reads determine every modeled write and event and that the recorded events determine the oracle verdict. The [architecture notes](../docs/ARCHITECTURE.md#5-verification-boundaries) describe the evidence for the Haskell frontend and external DBMS execution.

For the query bounds, the execution contract must establish a fixed edit domain and conclusive deterministic responses. QuickXplain also requires upward closure within that domain. Certificate reuse requires evidence about every completion covered by the certificate. Scoped recovery requires a complete vector even on aggregate rejection and a locality guarantee for each reported component. On-demand forest search uses the same locality guarantee and requires at least one false local verdict per conclusive rejection.
