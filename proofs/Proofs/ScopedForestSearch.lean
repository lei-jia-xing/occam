import Proofs.ScopedDecomposition

/-!
Partial observations of a conjunction of local predicates. A row identifies
both a scope and an assignment to that scope. The edit constraints are known.
The optimizer can use the join-forest recurrence in `ScopedDecomposition` on
either completion of the partial tables.
-/

namespace ScopedForestSearch

open ScopedDecomposition (IsMinimum)

abbrev Evidence (Row : Type) := Row → Option Bool

def Completes (evidence : Evidence Row) (verdict : Row → Bool) : Prop :=
  ∀ row answer, evidence row = some answer → verdict row = answer

def complete (evidence : Evidence Row) (unknown : Bool) (row : Row) : Bool :=
  (evidence row).getD unknown

theorem completion_consistent (evidence : Evidence Row) (unknown : Bool) :
    Completes evidence (complete evidence unknown) := by
  intro row answer known
  simp [complete, known]

def Feasible (rows : Candidate → List Row) (admissible : Candidate → Prop)
    (verdict : Row → Bool) (candidate : Candidate) : Prop :=
  admissible candidate ∧ ∀ row ∈ rows candidate, verdict row = true

def PossibleCost (rows : Candidate → List Row) (admissible : Candidate → Prop)
    (cost : Candidate → Nat) (verdict : Row → Bool) (value : Nat) : Prop :=
  ∃ candidate, Feasible rows admissible verdict candidate ∧ cost candidate = value

theorem feasible_between (rows : Candidate → List Row) (admissible : Candidate → Prop)
    {evidence : Evidence Row} {verdict : Row → Bool} (consistent : Completes evidence verdict)
    (candidate : Candidate) :
    (Feasible rows admissible (complete evidence false) candidate →
      Feasible rows admissible verdict candidate) ∧
    (Feasible rows admissible verdict candidate →
      Feasible rows admissible (complete evidence true) candidate) := by
  constructor
  · rintro ⟨valid, accepted⟩
    refine ⟨valid, fun row member => ?_⟩
    have yes := accepted row member
    cases known : evidence row with
    | none => simp [complete, known] at yes
    | some answer => simpa [complete, known, consistent row answer known] using yes
  · rintro ⟨valid, accepted⟩
    refine ⟨valid, fun row member => ?_⟩
    cases known : evidence row with
    | none => simp [complete, known]
    | some answer => simpa [complete, known, ← consistent row answer known] using accepted row member

/-- Each endpoint is attained by a completion. If the pessimistic problem has
no solution, that completion witnesses that an upper bound need not exist. -/
theorem tight_bounds (rows : Candidate → List Row) (admissible : Candidate → Prop)
    (cost : Candidate → Nat) (evidence : Evidence Row) {lower upper : Option Nat}
    (lo : IsMinimum (PossibleCost rows admissible cost (complete evidence true)) lower)
    (hi : IsMinimum (PossibleCost rows admissible cost (complete evidence false)) upper) :
    Completes evidence (complete evidence true) ∧
      Completes evidence (complete evidence false) ∧
      ∀ verdict optimum, Completes evidence verdict →
        IsMinimum (PossibleCost rows admissible cost verdict) optimum →
        (∀ value, optimum = some value → ∃ bound, lower = some bound ∧ bound ≤ value) ∧
        (∀ bound, upper = some bound → ∃ value, optimum = some value ∧ value ≤ bound) := by
  refine ⟨completion_consistent evidence true, completion_consistent evidence false, ?_⟩
  intro verdict optimum consistent optimal
  constructor
  · intro value equal
    subst optimum
    obtain ⟨candidate, feasible, weight⟩ := optimal.1
    have possible : PossibleCost rows admissible cost (complete evidence true) value :=
      ⟨candidate, (feasible_between rows admissible consistent candidate).2 feasible, weight⟩
    cases lower with
    | none => exact (lo value possible).elim
    | some bound => exact ⟨bound, rfl, lo.2 value possible⟩
  · intro bound equal
    subst upper
    obtain ⟨candidate, feasible, weight⟩ := hi.1
    have possible : PossibleCost rows admissible cost verdict bound :=
      ⟨candidate, (feasible_between rows admissible consistent candidate).1 feasible, weight⟩
    cases optimum with
    | none => exact (optimal bound possible).elim
    | some value => exact ⟨value, rfl, optimal.2 bound possible⟩

theorem accepted_at_lower_is_optimal (rows : Candidate → List Row)
    (admissible : Candidate → Prop) (cost : Candidate → Nat) {evidence : Evidence Row}
    {verdict : Row → Bool} (consistent : Completes evidence verdict) (candidate : Candidate)
    (lower : IsMinimum (PossibleCost rows admissible cost (complete evidence true))
      (some (cost candidate))) (accepted : Feasible rows admissible verdict candidate) :
    IsMinimum (PossibleCost rows admissible cost verdict) (some (cost candidate)) := by
  refine ⟨⟨candidate, accepted, rfl⟩, ?_⟩
  rintro value ⟨other, feasible, weight⟩
  exact lower.2 value ⟨other, (feasible_between rows admissible consistent other).2 feasible, weight⟩

def reject [DecidableEq Row] (evidence : Evidence Row) (witness : Row) : Evidence Row :=
  fun row => if row = witness then some false else evidence row

/-- A truthful rejection witness for a candidate the optimistic solver allowed
is a new row. Learning it excludes the candidate and preserves consistency. -/
theorem learn_rejection [DecidableEq Row] (rows : Candidate → List Row)
    (admissible : Candidate → Prop) {evidence : Evidence Row} {verdict : Row → Bool}
    (consistent : Completes evidence verdict) {candidate : Candidate} {witness : Row}
    (optimistic : Feasible rows admissible (complete evidence true) candidate)
    (member : witness ∈ rows candidate) (failure : verdict witness = false) :
    evidence witness = none ∧ Completes (reject evidence witness) verdict ∧
      ¬ Feasible rows admissible (complete (reject evidence witness) true) candidate := by
  have unknown : evidence witness = none := by
    have allowed := optimistic.2 witness member
    cases known : evidence witness with
    | none => rfl
    | some answer =>
      have value := consistent witness answer known
      simp [complete, known, ← value, failure] at allowed
  refine ⟨unknown, ?_, ?_⟩
  · intro row answer known
    by_cases same : row = witness
    · subst row
      simpa [reject, failure] using known
    · exact consistent row answer (by simpa [reject, same] using known)
  · intro allowed
    have yes := allowed.2 witness member
    simp [complete, reject] at yes

def remaining (allRows : List Row) (verdict : Row → Bool) (evidence : Evidence Row) : List Row :=
  allRows.filter fun row => !verdict row && (evidence row).isNone

theorem rejection_decreases_remaining (allRows : List Row)
    {verdict : Row → Bool} {before after : Evidence Row} {witness : Row}
    (member : witness ∈ allRows) (failure : verdict witness = false)
    (unknown : before witness = none) (learned : after witness = some false)
    (preserved : ∀ row answer, before row = some answer → after row = some answer) :
    (remaining allRows verdict after).length < (remaining allRows verdict before).length := by
  have filtered : remaining allRows verdict after =
      (remaining allRows verdict before).filter (fun row => (after row).isNone) := by
    simp only [remaining, List.filter_filter]
    apply List.filter_congr
    intro row _
    cases known : before row with
    | none => simp [Bool.and_comm]
    | some answer => simp [preserved row answer known]
  rw [filtered, List.length_filter_lt_length_iff_exists]
  exact ⟨witness, by simp [remaining, member, failure, unknown], by simp [learned]⟩

/-- A trace records one fresh false witness per rejected probe. Extra rows from
the same observation may be learned as long as they never increase the measure. -/
inductive Rejections (allRows : List Row) (verdict : Row → Bool) : Evidence Row → Nat → Prop where
  | stop (evidence) : Rejections allRows verdict evidence 0
  | step {before after count} :
      (remaining allRows verdict after).length < (remaining allRows verdict before).length →
      Rejections allRows verdict after count → Rejections allRows verdict before (count + 1)

theorem rejection_count_le {allRows : List Row} {verdict : Row → Bool}
    {evidence count} (trace : Rejections allRows verdict evidence count) :
    count ≤ (remaining allRows verdict evidence).length := by
  induction trace with
  | stop => exact Nat.zero_le _
  | step decreases _ bound => omega

theorem conclusive_probe_count_le {allRows : List Row} {verdict : Row → Bool}
    {evidence count} (trace : Rejections allRows verdict evidence count) (accepted : Bool) :
    count + accepted.toNat ≤ (remaining allRows verdict evidence).length + 1 := by
  have bound := rejection_count_le trace
  cases accepted <;> simp [Bool.toNat] <;> omega

/-- A cheap candidate that fails at just one row forces that row to appear in
any optimality certificate. If a probe reports at most `capacity` failures,
the total number of required rows lower-bounds the number of probes. -/
theorem rejection_report_lower_bound [DecidableEq Row] (rows : Candidate → List Row)
    (admissible : Candidate → Prop) (cost : Candidate → Nat) (bound capacity : Nat)
    (required : List Row) (distinct : required.Nodup) (reports : List (List Row))
    {evidence : Evidence Row} {truth : Row → Bool} (consistent : Completes evidence truth)
    (capacityBound : ∀ report ∈ reports, report.length ≤ capacity)
    (reported : ∀ row, evidence row = some false → row ∈ reports.flatten)
    (separates : ∀ row ∈ required, truth row = false ∧ ∃ candidate,
      admissible candidate ∧ cost candidate < bound ∧
        ∀ other ∈ rows candidate, other ≠ row → truth other = true)
    (certified : ∀ verdict, Completes evidence verdict → ∀ candidate,
      Feasible rows admissible verdict candidate → bound ≤ cost candidate) :
    required.length ≤ capacity * reports.length := by
  have included : required ⊆ reports.flatten := by
    intro row member
    by_cases found : row ∈ reports.flatten
    · exact found
    · obtain ⟨failure, candidate, admissibleCandidate, cheaper, agrees⟩ := separates row member
      let alternative (other : Row) := if other = row then true else truth other
      have sameEvidence : Completes evidence alternative := by
        intro other answer known
        by_cases equal : other = row
        · subst other
          have value := consistent row answer known
          cases answer
          · exact (found (reported row known)).elim
          · simp [failure] at value
        · simpa [alternative, equal] using consistent other answer known
      have feasible : Feasible rows admissible alternative candidate := by
        refine ⟨admissibleCandidate, fun other inCandidate => ?_⟩
        by_cases equal : other = row
        · simp [alternative, equal]
        · simpa [alternative, equal] using agrees other inCandidate equal
      exact (Nat.not_le_of_gt cheaper (certified alternative sameEvidence candidate feasible)).elim
  have total : reports.flatten.length ≤ capacity * reports.length := by
    clear reported included
    induction reports with
    | nil => simp
    | cons report rest ih =>
      have first := capacityBound report List.mem_cons_self
      have tailBound := ih (fun next member => capacityBound next (List.mem_cons_of_mem report member))
      rw [List.flatten_cons, List.length_append, List.length_cons, Nat.mul_succ]
      simpa [Nat.add_comm] using Nat.add_le_add first tailBound
  exact Nat.le_trans (distinct.length_le_of_subset included) total

/-- When every edit has its own required keep predicate, certifying the
initial optimum from one rejecting row per probe needs one probe per edit.
A candidate lists its deletions, each of which asks for its local verdict. -/
theorem singleton_witness_lower_bound (n : Nat) (reports : List (List (Fin n)))
    {evidence : Evidence (Fin n)} (consistent : Completes evidence (fun _ => false))
    (capacityBound : ∀ report ∈ reports, report.length ≤ 1)
    (reported : ∀ row, evidence row = some false → row ∈ reports.flatten)
    (certified : ∀ verdict, Completes evidence verdict → ∀ deleted : List (Fin n),
      Feasible id List.Nodup verdict deleted → n ≤ n - deleted.length) :
    n ≤ reports.length := by
  have separates : ∀ row ∈ List.finRange n, (fun _ => false) row = false ∧
      ∃ deleted : List (Fin n), deleted.Nodup ∧ n - deleted.length < n ∧
        ∀ other ∈ deleted, other ≠ row → (fun _ => false) other = true := by
    intro row _
    refine ⟨rfl, [row], by simp, ?_, ?_⟩
    · have within := row.isLt
      simp only [List.length_singleton]
      omega
    · intro other member different
      exact (different (List.mem_singleton.mp member)).elim
  have bound := rejection_report_lower_bound id List.Nodup (fun deleted => n - deleted.length)
    n 1 (List.finRange n) (List.nodup_finRange n) reports consistent capacityBound reported separates certified
  simpa using bound

end ScopedForestSearch
