import Proofs.MaskUtils
import Proofs.ScopedDecomposition

/-!
Exact synchronized search on disjoint blocks. A probe advances every unfinished
block once and leaves finished blocks fixed. The cost order and round bound
are independent of the Boolean pattern of local oracle acceptances.
-/

namespace ScopedBlockSearch

open MaskUtils ScopedDecomposition

abbrev WeightedMask := Nat × List Bool

private def byCost (a b : WeightedMask) : Bool :=
  decide (a.1 ≤ b.1)

/-- Merge the cost-ordered streams for deleting and retaining the next edit. -/
def orderedMasks : List Nat → List WeightedMask
  | [] => [(0, [])]
  | price :: rest =>
    let rows := orderedMasks rest
    (rows.map fun (c, m) => (c, false :: m)).merge
      (rows.map fun (c, m) => (c + price, true :: m)) byCost

theorem orderedMasks_sorted (weights : List Nat) :
    (orderedMasks weights).Pairwise (fun a b => a.1 ≤ b.1) := by
  induction weights with
  | nil => simp [orderedMasks]
  | cons price rest ih =>
    simp only [orderedMasks]
    apply List.Pairwise.imp (R := fun a b => byCost a b = true)
      (fun h => of_decide_eq_true h)
    apply List.pairwise_merge
    · intro a b c hab hbc
      exact decide_eq_true (Nat.le_trans (of_decide_eq_true hab) (of_decide_eq_true hbc))
    · intro a b
      simp only [Bool.or_eq_true, byCost, decide_eq_true_eq]
      exact Nat.le_total _ _
    · rw [List.pairwise_map]
      exact ih.imp (fun h => decide_eq_true h)
    · rw [List.pairwise_map]
      exact ih.imp (fun h => decide_eq_true (Nat.add_le_add_right h price))

theorem orderedMasks_complete (weights : List Nat) :
    (orderedMasks weights).Perm ((allMasks weights.length).map fun mask => (maskCost weights mask, mask)) := by
  induction weights with
  | nil => simp [orderedMasks, allMasks, maskCost]
  | cons price rest ih =>
    simp only [orderedMasks, List.length_cons, allMasks, List.map_append, List.map_map]
    refine (List.merge_perm_append byCost).trans ?_
    refine ((ih.map _).append (ih.map _)).trans ?_
    simpa [List.map_map, Function.comp_def, maskCost, Nat.add_comm] using
      (List.perm_append_comm
        (l₁ := (allMasks rest.length).map fun mask => (maskCost rest mask, false :: mask))
        (l₂ := (allMasks rest.length).map fun mask => (price + maskCost rest mask, true :: mask)))

theorem firstAccepted_isMinimum {α : Type} (cost : α → Nat) (accept : α → Bool)
    (ordered : List α) (sorted : ordered.Pairwise (fun a b => cost a ≤ cost b)) :
    IsMinimum (fun w => ∃ x ∈ ordered, accept x = true ∧ cost x = w)
      ((ordered.find? accept).map cost) := by
  induction ordered with
  | nil => simp [IsMinimum]
  | cons head tail ih =>
    obtain ⟨noCheaper, tailSorted⟩ := List.pairwise_cons.mp sorted
    rw [List.find?_cons]
    cases hAccept : accept head with
    | false =>
      simpa [List.mem_cons, hAccept, false_or, or_and_right, exists_or, IsMinimum] using ih tailSorted
    | true =>
      change (∃ x ∈ head :: tail, accept x = true ∧ cost x = cost head) ∧ _
      refine ⟨⟨head, by simp, hAccept, rfl⟩, ?_⟩
      rintro _ ⟨other, hOther, _, rfl⟩
      rcases List.mem_cons.mp hOther with rfl | inTail
      · exact Nat.le_refl _
      · exact noCheaper other inTail

theorem firstAdmissible_isMinimum {α : Type} (cost : α → Nat) (accept admissible : α → Bool)
    (rows : List α) (sorted : rows.Pairwise (fun a b => cost a ≤ cost b)) :
    IsMinimum (fun w => ∃ x ∈ rows, admissible x = true ∧ accept x = true ∧ cost x = w)
      (((rows.filter admissible).find? accept).map cost) := by
  simpa only [List.mem_filter, and_assoc] using
    firstAccepted_isMinimum cost accept (rows.filter admissible) (sorted.filter _)

theorem takeWhileCheaper_eq_filter {α : Type} (cost : α → Nat) (limit : Nat) (rows : List α)
    (sorted : rows.Pairwise (fun a b => cost a ≤ cost b)) :
    rows.takeWhile (fun a => decide (cost a < limit)) = rows.filter (fun a => decide (cost a < limit)) := by
  induction rows with
  | nil => rfl
  | cons head tail ih =>
    obtain ⟨headLe, tailSorted⟩ := List.pairwise_cons.mp sorted
    by_cases hHead : cost head < limit
    · simp [hHead, ih tailSorted]
    · have emptyTail : tail.filter (fun a => decide (cost a < limit)) = [] :=
        List.filter_eq_nil_iff.mpr fun a ha h => hHead (Nat.lt_of_le_of_lt (headLe a ha) (of_decide_eq_true h))
      simp [hHead, emptyTail]

/-- A known accepted admissible row makes equal-cost and costlier probes unnecessary. -/
theorem cheaperOrIncumbent_isMinimum {α : Type} (cost : α → Nat) (accept admissible : α → Bool)
    (rows : List α) (incumbent : α)
    (sorted : rows.Pairwise (fun a b => cost a ≤ cost b))
    (incumbentIn : incumbent ∈ rows)
    (incumbentAccepted : accept incumbent = true)
    (incumbentAdmissible : admissible incumbent = true) :
    let cheaper := (rows.takeWhile (fun a => decide (cost a < cost incumbent))).filter admissible
    IsMinimum (fun w => ∃ x ∈ rows, admissible x = true ∧ accept x = true ∧ cost x = w)
      (((cheaper ++ [incumbent]).find? accept).map cost) := by
  dsimp only
  rw [takeWhileCheaper_eq_filter cost (cost incumbent) rows sorted, List.filter_filter]
  let cheaper := rows.filter fun a => admissible a && decide (cost a < cost incumbent)
  let schedule := cheaper ++ [incumbent]
  have scheduleSorted : schedule.Pairwise (fun a b => cost a ≤ cost b) := by
    apply List.pairwise_append.mpr
    refine ⟨sorted.filter _, by simp, ?_⟩
    intro a ha b hb
    have hb' : b = incumbent := by simpa using hb
    subst b
    have hc := (List.mem_filter.mp ha).2
    exact Nat.le_of_lt (of_decide_eq_true (Bool.and_eq_true_iff.mp hc).2)
  have incumbentScheduled : incumbent ∈ schedule := by simp [schedule]
  have exactSchedule := firstAccepted_isMinimum cost accept schedule scheduleSorted
  change IsMinimum _ ((schedule.find? accept).map cost)
  cases hWinner : schedule.find? accept with
  | none => exact False.elim (List.find?_eq_none.mp hWinner incumbent incumbentScheduled incumbentAccepted)
  | some winner =>
    rw [hWinner] at exactSchedule
    obtain ⟨⟨chosen, hChosen, hAccept, hCost⟩, noCheaper⟩ := exactSchedule
    change (∃ x ∈ rows, admissible x = true ∧ accept x = true ∧ cost x = cost winner) ∧ _
    constructor
    · rcases List.mem_append.mp hChosen with inCheaper | inLast
      · obtain ⟨hRows, hFilter⟩ := List.mem_filter.mp inCheaper
        exact ⟨chosen, hRows, (Bool.and_eq_true_iff.mp hFilter).1, hAccept, hCost⟩
      · have h : chosen = incumbent := by simpa using inLast
        subst chosen
        exact ⟨incumbent, incumbentIn, incumbentAdmissible, hAccept, hCost⟩
    · rintro _ ⟨other, hRows, hEligible, otherAccepted, rfl⟩
      by_cases improves : cost other < cost incumbent
      · have hMem : other ∈ cheaper := List.mem_filter.mpr
          ⟨hRows, Bool.and_eq_true_iff.mpr ⟨hEligible, decide_eq_true improves⟩⟩
        exact noCheaper _ ⟨other, List.mem_append_left _ hMem, otherAccepted, rfl⟩
      · exact Nat.le_trans (noCheaper _ ⟨incumbent, incumbentScheduled, incumbentAccepted, rfl⟩)
          (Nat.le_of_not_gt improves)

private theorem remainingHead_lowerBound {α : Type} (cost : α → Nat) (accept : α → Bool)
    (rejected : List α) (next : α) (remaining : List α)
    (sorted : (rejected ++ next :: remaining).Pairwise (fun a b => cost a ≤ cost b))
    (hRejected : ∀ row ∈ rejected, accept row = false)
    (candidate : α) (hCandidate : candidate ∈ rejected ++ next :: remaining)
    (hAccept : accept candidate = true) : cost next ≤ cost candidate := by
  rcases List.mem_append.mp hCandidate with h | h
  · simp [hRejected candidate h] at hAccept
  · rcases List.mem_cons.mp h with rfl | inTail
    · exact Nat.le_refl _
    · have sortedRest := (List.pairwise_append.mp sorted).2.1
      exact (List.pairwise_cons.mp sortedRest).1 candidate inTail

/-- Without an admissible incumbent, the next eligible row bounds every
feasible row, including when the search has yet to confirm any feasible row. -/
theorem interruptedWithoutIncumbent_lowerBound {α : Type} (cost : α → Nat) (accept admissible : α → Bool)
    (rows rejected : List α) (next : α) (remaining : List α)
    (sorted : rows.Pairwise (fun a b => cost a ≤ cost b))
    (frontier : rows.filter admissible = rejected ++ next :: remaining)
    (hRejected : ∀ row ∈ rejected, accept row = false)
    (candidate : α) (inRows : candidate ∈ rows) (eligible : admissible candidate = true)
    (hAccept : accept candidate = true) : cost next ≤ cost candidate := by
  have ordered := sorted.filter admissible
  have hMem : candidate ∈ rows.filter admissible := List.mem_filter.mpr ⟨inRows, eligible⟩
  rw [frontier] at ordered hMem
  exact remainingHead_lowerBound cost accept rejected next remaining ordered hRejected candidate hMem hAccept

/-- When only improvements on an incumbent are probed, omitted costlier rows
are also bounded by the next trial's cost. -/
theorem interruptedWithIncumbent_lowerBound {α : Type} (cost : α → Nat) (accept admissible : α → Bool)
    (rows rejected : List α) (next incumbent : α) (remaining : List α)
    (sorted : rows.Pairwise (fun a b => cost a ≤ cost b))
    (frontier : ((rows.takeWhile fun row => decide (cost row < cost incumbent)).filter admissible) =
      rejected ++ next :: remaining)
    (hRejected : ∀ row ∈ rejected, accept row = false)
    (candidate : α) (inRows : candidate ∈ rows) (eligible : admissible candidate = true)
    (hAccept : accept candidate = true) : cost next ≤ cost candidate := by
  rw [takeWhileCheaper_eq_filter cost (cost incumbent) rows sorted, List.filter_filter] at frontier
  let improves (row : α) := admissible row && decide (cost row < cost incumbent)
  by_cases hBetter : cost candidate < cost incumbent
  · exact interruptedWithoutIncumbent_lowerBound cost accept improves rows rejected next remaining
      sorted frontier hRejected candidate inRows (Bool.and_eq_true_iff.mpr ⟨eligible, decide_eq_true hBetter⟩) hAccept
  · have hNext : next ∈ rows.filter improves := by rw [frontier]; simp
    have cheap := of_decide_eq_true (Bool.and_eq_true_iff.mp (List.mem_filter.mp hNext).2).2
    exact Nat.le_trans (Nat.le_of_lt cheap) (Nat.le_of_not_gt hBetter)

private theorem sum_le_of_local_le {Block : Type} (blocks : List Block) (lower upper : Block → Nat)
    (localLe : ∀ block ∈ blocks, lower block ≤ upper block) :
    (blocks.map lower).sum ≤ (blocks.map upper).sum := by
  induction blocks with
  | nil => exact Nat.le_refl 0
  | cons block rest ih =>
    exact Nat.add_le_add (localLe block (by simp))
      (ih fun b hb => localLe b (List.mem_cons_of_mem _ hb))

/-- For disjoint blocks a global choice is the product of local choices, with
additive cost. Combining the local minima therefore attains the global minimum. -/
theorem independentMinima_isMinimum {Block : Type} (blocks : List Block)
    (possible : Block → Nat → Prop) (minimumCost : Block → Nat)
    (hLocal : ∀ block ∈ blocks, IsMinimum (possible block) (some (minimumCost block))) :
    IsMinimum
      (fun cost => ∃ choice : Block → Nat, (∀ block ∈ blocks, possible block (choice block)) ∧
        cost = (blocks.map choice).sum)
      (some (blocks.map minimumCost).sum) := by
  refine ⟨⟨minimumCost, fun block h => (hLocal block h).1, rfl⟩, ?_⟩
  rintro _ ⟨choice, valid, rfl⟩
  exact sum_le_of_local_le blocks minimumCost choice (fun block h => (hLocal block h).2 _ (valid block h))

/-- Taking the union of local masks preserves every block's accepted
projection. Edits outside the union are deleted. -/
theorem disjointMasks_glue {Block Edit : Type} (blocks : List Block) (inScope : Block → Edit → Prop)
    (keep : Block → Edit → Bool)
    (disjoint : ∀ a ∈ blocks, ∀ b ∈ blocks, ∀ edit, inScope a edit → inScope b edit → a = b)
    (within : ∀ block ∈ blocks, ∀ edit, keep block edit = true → inScope block edit) :
    ∃ globalMask : Edit → Bool,
      (∀ edit, globalMask edit = true ↔ ∃ block ∈ blocks, keep block edit = true) ∧
      ∀ block ∈ blocks, ∀ edit, inScope block edit → globalMask edit = keep block edit := by
  classical
  let globalMask (edit : Edit) : Bool := decide (∃ block ∈ blocks, keep block edit = true)
  refine ⟨globalMask, fun edit => by simp [globalMask], ?_⟩
  intro block hBlock edit hScope
  cases localKeep : keep block edit with
  | true =>
    have witness : ∃ row ∈ blocks, keep row edit = true := ⟨block, hBlock, localKeep⟩
    simp [globalMask, witness]
  | false =>
    have noWitness : ¬ ∃ row ∈ blocks, keep row edit = true := by
      rintro ⟨other, hOther, hKeep⟩
      have hOwner := disjoint block hBlock other hOther edit hScope (within other hOther edit hKeep)
      rw [← hOwner, localKeep] at hKeep
      contradiction
    simp [globalMask, noWitness]

def feasibleTotal {Block Row : Type} (blocks : List Block) (feasible : Block → Row → Prop)
    (cost : Block → Row → Nat) (total : Nat) : Prop :=
  ∃ choice : Block → Row, (∀ block ∈ blocks, feasible block (choice block)) ∧
    total = (blocks.map fun block => cost block (choice block)).sum

theorem sumFrontiers_lowerBound {Block Row : Type} (blocks : List Block) (feasible : Block → Row → Prop)
    (cost : Block → Row → Nat) (frontier : Block → Nat)
    (localBound : ∀ block ∈ blocks, ∀ row, feasible block row → frontier block ≤ cost block row) :
    ∀ total, feasibleTotal blocks feasible cost total → (blocks.map frontier).sum ≤ total := by
  rintro _ ⟨choice, valid, rfl⟩
  exact sum_le_of_local_le blocks frontier (fun block => cost block (choice block))
    (fun block h => localBound block h _ (valid block h))

/-- Each confirmed local choice contributes a feasible global incumbent.
Summed frontiers and the incumbent's summed cost bracket the true optimum. -/
theorem combinedIncumbent_bounds {Block Row : Type} (blocks : List Block) (feasible : Block → Row → Prop)
    (cost : Block → Row → Nat) (frontier : Block → Nat) (incumbents : Block → Row)
    (localBound : ∀ block ∈ blocks, ∀ row, feasible block row → frontier block ≤ cost block row)
    (known : ∀ block ∈ blocks, feasible block (incumbents block)) :
    feasibleTotal blocks feasible cost (blocks.map fun block => cost block (incumbents block)).sum ∧
      (∀ total, feasibleTotal blocks feasible cost total → (blocks.map frontier).sum ≤ total) :=
  ⟨⟨incumbents, known, rfl⟩, sumFrontiers_lowerBound blocks feasible cost frontier localBound⟩

/-- Pending local oracle trials. A successful trial ends that block's search. -/
def probesNeeded : List Bool → Nat
  | [] => 0
  | true :: _ => 1
  | false :: rest => probesNeeded rest + 1

def advance : List Bool → List Bool
  | [] | true :: _ => []
  | false :: rest => rest

def afterRounds : Nat → List Bool → List Bool
  | 0, trials => trials
  | n + 1, trials => advance (afterRounds n trials)

def finishRound (blocks : List (List Bool)) : Nat :=
  (blocks.map probesNeeded).foldr max 0

private theorem probesNeeded_advance (trials : List Bool) :
    probesNeeded (advance trials) = probesNeeded trials - 1 := by
  cases trials with
  | nil => rfl
  | cons first rest => cases first <;> simp [advance, probesNeeded]

theorem remaining_probes (n : Nat) (trials : List Bool) :
    probesNeeded (afterRounds n trials) = probesNeeded trials - n := by
  induction n with
  | zero => simp [afterRounds]
  | succ n ih => simp [afterRounds, probesNeeded_advance, ih, Nat.sub_sub]

private theorem probesNeeded_zero_iff (trials : List Bool) : probesNeeded trials = 0 ↔ trials = [] := by
  cases trials with
  | nil => simp [probesNeeded]
  | cons first rest => cases first <;> simp [probesNeeded]

theorem block_finished_iff (n : Nat) (trials : List Bool) :
    afterRounds n trials = [] ↔ probesNeeded trials ≤ n := by
  rw [← probesNeeded_zero_iff, remaining_probes, Nat.sub_eq_zero_iff_le]

/-- The synchronized schedule finishes exactly at the maximum local trial count.
An implementation can stop earlier if a block exhausts its list without a solution. -/
theorem all_finished_iff (blocks : List (List Bool)) (n : Nat) :
    (∀ block ∈ blocks, afterRounds n block = []) ↔ finishRound blocks ≤ n := by
  induction blocks with
  | nil => simp [finishRound]
  | cons block rest ih =>
    simp only [List.forall_mem_cons, block_finished_iff n block, ih, finishRound,
      List.map_cons, List.foldr_cons, Nat.max_le]

private theorem probesNeeded_le_length (trials : List Bool) : probesNeeded trials ≤ trials.length := by
  induction trials with
  | nil => simp [probesNeeded]
  | cons first rest ih =>
    cases first <;> simp [probesNeeded, Nat.succ_le_succ ih]

theorem finishRound_le (blocks : List (List Bool)) (bound : Nat)
    (h : ∀ block ∈ blocks, block.length ≤ bound) : finishRound blocks ≤ bound := by
  apply (all_finished_iff blocks bound).mp
  intro block inBlocks
  exact (block_finished_iff bound block).mpr (Nat.le_trans (probesNeeded_le_length block) (h block inBlocks))

/-- The original all-kept row has a known verdict, so the local stream uses
at most one fewer trial than the full Boolean table. -/
theorem orderedMasks_trials_le (weights : List Nat) (takeTrial : WeightedMask → Bool)
    (skipKnown : takeTrial (maskCost weights (allKept weights.length), allKept weights.length) = false) :
    ((orderedMasks weights).filter takeTrial).length ≤ 2 ^ weights.length - 1 := by
  rw [((orderedMasks_complete weights).filter takeTrial).length_eq, List.filter_map, List.length_map]
  let trial (mask : List Bool) := takeTrial (maskCost weights mask, mask)
  let isOther (mask : List Bool) := decide (mask ≠ allKept weights.length)
  have hFilter : ((allMasks weights.length).filter isOther).filter trial = (allMasks weights.length).filter trial := by
    rw [List.filter_filter]
    apply List.filter_congr
    intro mask _
    by_cases h : mask = allKept weights.length
    · subst mask
      simp [trial, skipKnown]
    · simp [isOther, h]
  change ((allMasks weights.length).filter trial).length ≤ _
  rw [← hFilter]
  exact Nat.le_trans (List.length_filter_le _ _) (by simpa [isOther, nonFullMasks] using
    (Nat.le_of_eq (length_nonFullMasks weights.length)))

structure BlockTrials where
  weights : List Nat
  takeTrial : WeightedMask → Bool
  verdict : WeightedMask → Bool
  skipsFull : takeTrial (maskCost weights (allKept weights.length), allKept weights.length) = false

def BlockTrials.trials (block : BlockTrials) : List Bool :=
  ((orderedMasks block.weights).filter block.takeTrial).map block.verdict

theorem finishRound_le_width (blocks : List BlockTrials) (width : Nat)
    (widthBound : ∀ block ∈ blocks, block.weights.length ≤ width) :
    finishRound (blocks.map BlockTrials.trials) ≤ 2 ^ width - 1 := by
  apply finishRound_le
  intro trials hTrials
  obtain ⟨block, hBlock, rfl⟩ := List.mem_map.mp hTrials
  simp only [BlockTrials.trials, List.length_map]
  exact Nat.le_trans (orderedMasks_trials_le block.weights block.takeTrial block.skipsFull)
    (Nat.sub_le_sub_right (Nat.pow_le_pow_right (by decide) (widthBound block hBlock)) 1)

end ScopedBlockSearch
