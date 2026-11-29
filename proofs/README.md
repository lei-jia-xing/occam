# Occam Formal Verification (Lean 4)

Machine-checked Lean 4 proofs for the abstract reduction model (zero `sorry`):

- [`Proofs/DAG.lean`](Proofs/DAG.lean): temporal dependency DAG acyclicity, backward-slice soundness, and closure minimality.
- [`Proofs/EditIntervals.lean`](Proofs/EditIntervals.lean) proves maximum-weight edit selection and the endpoint rule for adjacent replacements.
- [`Proofs/OrderedWindow.lean`](Proofs/OrderedWindow.lean) proves ordered retirement equivalence for one invocation with deterministic verdicts and a shared starting cache and budget. It also shows how speculative starts can change the next invocation's remaining budget.
- [`Proofs/Reduction.lean`](Proofs/Reduction.lean): reduction measure monotonicity, well-founded termination, and fixed-point convergence.
- [`Proofs/Minimality.lean`](Proofs/Minimality.lean) proves audit and closure 1-minimality and the need to observe each distinct single deletion when certifying 1-minimality from Boolean oracle answers alone.
- [`Proofs/TraceProjection.lean`](Proofs/TraceProjection.lean) verifies a local checker for statement deletions. With deterministic effects determined by declared reads, the checker preserves the ordered oracle events and can use an earlier writer of the same value.

## Running

```bash
make proof-check
# or directly:
cd proofs && lake build
```

## Scope

The proofs cover abstract DAGs, reduction algorithms, and deterministic traces. Applying the trace result to a runner requires justifying that the declared reads determine every modeled write and event and that the recorded events determine the oracle verdict. The [architecture notes](../docs/ARCHITECTURE.md#5-verification-boundaries) describe the evidence for the Haskell frontend and external DBMS execution.
