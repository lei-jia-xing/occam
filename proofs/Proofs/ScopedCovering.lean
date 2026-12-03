import Proofs.MaskUtils

/-!
Deterministic conditional expectation for covering local table rows. A row
requires a bit at some positions and leaves the others unrestricted. The
weights represent conditional probabilities scaled by `2 ^ width`.
-/

namespace ScopedCovering

structure Row where
  requirements : List (Option Bool)
  weight : Nat

def advance (bit : Bool) (row : Row) : Option Row :=
  match row.requirements with
  | [] => some row
  | none :: rest => some ⟨rest, row.weight⟩
  | some required :: rest =>
    if required = bit then some ⟨rest, 2 * row.weight⟩ else none

def next (bit : Bool) (rows : List Row) : List Row := rows.filterMap (advance bit)

def mass (rows : List Row) : Nat := (rows.map Row.weight).sum

theorem next_mass_balance (rows : List Row) :
    mass (next false rows) + mass (next true rows) = 2 * mass rows := by
  induction rows with
  | nil => rfl
  | cons row rows ih =>
    cases requirements : row.requirements with
    | nil =>
      simp [next, mass, advance, requirements] at ih ⊢
      omega
    | cons item rest =>
      cases item with
      | none =>
        simp [next, mass, advance, requirements] at ih ⊢
        omega
      | some required =>
        cases required <;> simp [next, mass, advance, requirements] at ih ⊢ <;> omega

def chooseBit (rows : List Row) : Bool := mass (next false rows) < mass (next true rows)

theorem chooseBit_preserves_mass (rows : List Row) : mass rows ≤ mass (next (chooseBit rows) rows) := by
  have balance := next_mass_balance rows
  by_cases more : mass (next false rows) < mass (next true rows)
  · simp [chooseBit, more]
    omega
  · simp [chooseBit, more]
    omega

def probe (steps : Nat) (rows : List Row) : List Bool × List Row :=
  match steps with
  | 0 => ([], rows)
  | steps + 1 =>
    let bit := chooseBit rows
    let result := probe steps (next bit rows)
    (bit :: result.1, result.2)

theorem probe_preserves_mass (steps : Nat) (rows : List Row) :
    mass rows ≤ mass (probe steps rows).2 := by
  induction steps generalizing rows with
  | zero => exact Nat.le_refl _
  | succ steps ih =>
    exact Nat.le_trans (chooseBit_preserves_mass rows) (ih (next (chooseBit rows) rows))

def demand (requirements : List (Option Bool)) : Nat :=
  (requirements.filter Option.isSome).length

def HasWeight (width : Nat) (row : Row) : Prop :=
  row.weight * 2 ^ demand row.requirements = 2 ^ width

private theorem advance_spec {row updated : Row} {bit : Bool} {steps width : Nat}
    (short : row.requirements.length ≤ steps + 1) (weighted : HasWeight width row)
    (moved : advance bit row = some updated) :
    updated.requirements.length ≤ steps ∧ HasWeight width updated := by
  cases requirements : row.requirements with
  | nil =>
    have equal : row = updated := by simpa [advance, requirements] using moved
    subst updated
    simp [requirements, weighted]
  | cons item rest =>
    have shorter : rest.length ≤ steps := by simpa [requirements] using short
    cases item with
    | none =>
      have equal : (⟨rest, row.weight⟩ : Row) = updated := by simpa [advance, requirements] using moved
      subst updated
      exact ⟨shorter, by simpa [HasWeight, demand, requirements] using weighted⟩
    | some required =>
      by_cases agrees : required = bit
      · have equal : (⟨rest, 2 * row.weight⟩ : Row) = updated := by
          simpa [advance, requirements, agrees] using moved
        subst updated
        refine ⟨shorter, ?_⟩
        simpa [HasWeight, demand, requirements, Nat.pow_succ, Nat.mul_assoc, Nat.mul_left_comm,
          Nat.mul_comm] using weighted
      · simp [advance, requirements, agrees] at moved

private theorem probe_finishes_rows (steps width : Nat) (rows : List Row)
    (valid : ∀ row ∈ rows, row.requirements.length ≤ steps ∧ HasWeight width row) :
    ∀ row ∈ (probe steps rows).2, row.weight = 2 ^ width := by
  induction steps generalizing rows with
  | zero =>
    intro row found
    obtain ⟨empty, weight⟩ := valid row found
    have requirements : row.requirements = [] := List.length_eq_zero_iff.mp (Nat.eq_zero_of_le_zero empty)
    simpa [HasWeight, demand, requirements] using weight
  | succ steps ih =>
    apply ih (next (chooseBit rows) rows)
    intro updated found
    obtain ⟨row, original, moved⟩ := List.mem_filterMap.mp found
    exact advance_spec (valid row original).1 (valid row original).2 moved

private theorem mass_of_uniform (rows : List Row) (weight : Nat)
    (uniform : ∀ row ∈ rows, row.weight = weight) :
    mass rows = weight * rows.length := by
  induction rows with
  | nil => simp [mass]
  | cons row rows ih =>
    have rest := ih (fun other member => uniform other (List.mem_cons_of_mem row member))
    have first := uniform row List.mem_cons_self
    simp [mass, Nat.mul_succ, first, Nat.add_comm, ← rest]

private theorem mass_ge_length (rows : List Row) (positive : ∀ row ∈ rows, 1 ≤ row.weight) :
    rows.length ≤ mass rows := by
  induction rows with
  | nil => decide
  | cons row rows ih =>
    have rest := ih (fun other member => positive other (List.mem_cons_of_mem row member))
    have first := positive row List.mem_cons_self
    simp only [mass, List.length_cons, List.map_cons, List.sum_cons] at *
    omega

/-- The probe keeps at least a `1 / 2 ^ width` fraction of the outstanding
local rows. Those rows are precisely the survivors after fixing all bits. -/
theorem probe_covers_fraction (steps width : Nat) (rows : List Row)
    (valid : ∀ row ∈ rows, row.requirements.length ≤ steps ∧ HasWeight width row) :
    rows.length ≤ 2 ^ width * (probe steps rows).2.length := by
  have positive : ∀ row ∈ rows, 1 ≤ row.weight := by
    intro row member
    have weight := (valid row member).2
    cases value : row.weight with
    | zero =>
      have positivePower : 0 < 2 ^ width := Nat.pow_pos (by decide)
      simp [HasWeight, value] at weight
      omega
    | succ k => omega
  have bound := Nat.le_trans (mass_ge_length rows positive) (probe_preserves_mass steps rows)
  rwa [mass_of_uniform _ _ (probe_finishes_rows steps width rows valid)] at bound

def Matches : List Bool → List (Option Bool) → Prop
  | _, [] => True
  | [], _ :: _ => False
  | bit :: bits, requirement :: rest =>
    (∀ required, requirement = some required → required = bit) ∧ Matches bits rest

def applyAssignment : List Bool → Row → Option Row
  | [], row => some row
  | bit :: rest, row => (advance bit row).bind (applyAssignment rest)

theorem probe_survivors (steps : Nat) (rows : List Row) :
    (probe steps rows).2 = rows.filterMap (applyAssignment (probe steps rows).1) := by
  induction steps generalizing rows with
  | zero => simp [probe, applyAssignment]
  | succ steps ih =>
    simp only [probe, applyAssignment]
    rw [ih, next, List.filterMap_filterMap]

theorem applyAssignment_matches (bits : List Bool) (row : Row)
    (short : row.requirements.length ≤ bits.length) :
    (applyAssignment bits row).isSome ↔ Matches bits row.requirements := by
  induction bits generalizing row with
  | nil =>
    have empty : row.requirements = [] := List.length_eq_zero_iff.mp (Nat.eq_zero_of_le_zero short)
    simp [empty, applyAssignment, Matches]
  | cons bit bits ih =>
    cases requirements : row.requirements with
    | nil => simp [applyAssignment, Matches, advance, requirements, (ih row (by simp [requirements])).2]
    | cons item rest =>
      have shorter : rest.length ≤ bits.length := by simpa [requirements] using short
      cases item with
      | none =>
        simpa [Matches, applyAssignment, advance, requirements] using ih ⟨rest, row.weight⟩ shorter
      | some required =>
        by_cases agrees : required = bit
        · simpa [Matches, applyAssignment, advance, requirements, agrees] using
            ih ⟨rest, 2 * row.weight⟩ shorter
        · simp [Matches, applyAssignment, advance, requirements, agrees]

private theorem half_after_batch (pending : Nat → Nat) {batch : Nat} (positive : 0 < batch)
    (decreasing : ∀ {i j}, i ≤ j → pending j ≤ pending i)
    (covered : ∀ i, pending i ≤ batch * (pending i - pending (i + 1))) :
    2 * pending batch ≤ pending 0 := by
  have sum : ∀ i, i ≤ batch → i * pending batch ≤ batch * (pending 0 - pending i) := by
    intro i
    induction i with
    | zero => simp
    | succ i ih =>
      intro inBatch
      have next : pending (i + 1) ≤ pending i := decreasing (Nat.le_succ i)
      have first : pending i ≤ pending 0 := decreasing (Nat.zero_le i)
      have split : pending 0 - pending (i + 1) =
          (pending 0 - pending i) + (pending i - pending (i + 1)) := by omega
      have step := Nat.le_trans (decreasing (Nat.le_of_succ_le inBatch)) (covered i)
      rw [split, Nat.mul_add, Nat.succ_mul]
      exact Nat.add_le_add (ih (Nat.le_of_succ_le inBatch)) step
  have enough := Nat.le_of_mul_le_mul_left (sum batch (Nat.le_refl _)) positive
  omega

/-- A batch of `2 ^ width` probes halves the number of uncovered rows. After
`k` batches, fewer than `2 ^ k` initial rows guarantee complete coverage. -/
theorem no_uncovered_after_batches (pending : Nat → Nat) {batch k : Nat} (positive : 0 < batch)
    (decreasing : ∀ {i j}, i ≤ j → pending j ≤ pending i)
    (covered : ∀ i, pending i ≤ batch * (pending i - pending (i + 1)))
    (initial : pending 0 < 2 ^ k) : pending (k * batch) = 0 := by
  have progress : ∀ count, 2 ^ count * pending (count * batch) ≤ pending 0 := by
    intro count
    induction count with
    | zero => simp
    | succ count ih =>
      let offset := count * batch
      have half := half_after_batch (fun i => pending (offset + i)) positive
        (fun le => decreasing (Nat.add_le_add_left le offset))
        (fun i => by simpa [Nat.add_assoc] using covered (offset + i))
      have step := Nat.mul_le_mul_left (2 ^ count) half
      simpa [offset, Nat.succ_mul, Nat.pow_succ, Nat.mul_assoc] using Nat.le_trans step ih
  by_cases finished : pending (k * batch) = 0
  · exact finished
  · have left : 1 ≤ pending (k * batch) := by omega
    have bound := Nat.le_trans (Nat.mul_le_mul_left (2 ^ k) left) (progress k)
    simp at bound
    omega

/-- Covering every pair requires distinct columns, so `r` probes can cover
at most `2 ^ r` edits in that family. -/
theorem pair_coverage_lower_bound (edits : List Edit) (probes : List (Edit → Bool))
    (distinct : edits.Nodup)
    (separated : ∀ a ∈ edits, ∀ b ∈ edits, a ≠ b → ∃ probe ∈ probes, probe a ≠ probe b) :
    edits.length ≤ 2 ^ probes.length := by
  let column (edit : Edit) := probes.map (· edit)
  have injective : ∀ a ∈ edits, ∀ b ∈ edits, column a = column b → a = b := by
    intro a inA b inB same
    by_cases equal : a = b
    · exact equal
    · obtain ⟨assignment, present, separates⟩ := separated a inA b inB equal
      obtain ⟨i, bound, isProbe⟩ := List.getElem_of_mem present
      have columnAt := congrArg (·[i]?) same
      simp [column, List.getElem?_eq_getElem bound, isProbe] at columnAt
      exact (separates columnAt).elim
  have unique : (edits.map column).Nodup := by
    apply List.pairwise_map.mpr
    exact List.Pairwise.imp_of_mem (fun inA inB different same => different (injective _ inA _ inB same)) distinct
  have subset : edits.map column ⊆ MaskUtils.allMasks probes.length := by
    intro bits found
    obtain ⟨edit, _, rfl⟩ := List.mem_map.mp found
    exact MaskUtils.mem_allMasks_of_length (by simp [column])
  simpa [MaskUtils.length_allMasks] using unique.length_le_of_subset subset

end ScopedCovering
