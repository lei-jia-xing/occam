import Std

/-!
Exact minimization on a join forest of local edit predicates. Bags provide their
accepting rows and charge only edits they introduce. A parent and child must
agree on the shared edits. Each child contributes one optimum for that key.
-/

namespace ScopedDecomposition

structure Row where
  kept : List Nat
  cost : Nat

mutual
  inductive JoinTree where
    | bag (rows : List Row) (children : JoinForest) : JoinTree

  inductive JoinForest where
    | nil : JoinForest
    | cons (shared : List Nat) (tree : JoinTree) (rest : JoinForest) : JoinForest
end

def project (shared kept : List Nat) : List Bool :=
  shared.map kept.contains

theorem project_eq_on_shared {shared left right : List Nat} (h : project shared left = project shared right)
    {edit : Nat} (hEdit : edit ∈ shared) : left.contains edit = right.contains edit := by
  induction shared with
  | nil => simp at hEdit
  | cons first rest ih =>
    simp only [project, List.map_cons, List.cons.injEq] at h
    rcases List.mem_cons.mp hEdit with rfl | hTail
    · exact h.1
    · exact ih h.2 hTail

def sumPossible (left right : Nat → Prop) (cost : Nat) : Prop :=
  ∃ a b, left a ∧ right b ∧ cost = a + b

def addCosts (left right : Option Nat) : Option Nat := do
  return (← left) + (← right)

def IsMinimum (possible : Nat → Prop) : Option Nat → Prop
  | none => ∀ cost, ¬ possible cost
  | some cost => possible cost ∧ ∀ other, possible other → cost ≤ other

private theorem minimumOfSum {P Q : Nat → Prop} {left right : Option Nat}
    (hP : IsMinimum P left) (hQ : IsMinimum Q right) :
    IsMinimum (sumPossible P Q) (addCosts left right) := by
  cases left with
  | none =>
    change ∀ cost, ¬ sumPossible P Q cost
    rintro _ ⟨a, _, ha, _, _⟩
    exact hP a ha
  | some a =>
    cases right with
    | none =>
      change ∀ cost, ¬ sumPossible P Q cost
      rintro _ ⟨_, b, _, hb, _⟩
      exact hQ b hb
    | some b =>
      change sumPossible P Q (a + b) ∧ _
      refine ⟨⟨a, b, hP.1, hQ.1, rfl⟩, ?_⟩
      rintro _ ⟨a', b', ha', hb', rfl⟩
      exact Nat.add_le_add (hP.2 a' ha') (hQ.2 b' hb')

private theorem minimumOfRows {α : Type} {rows : List α} {possible : α → Nat → Prop}
    {solve : α → Option Nat} (h : ∀ row ∈ rows, IsMinimum (possible row) (solve row)) :
    IsMinimum (fun cost => ∃ row ∈ rows, possible row cost) ((rows.filterMap solve).min?) := by
  cases hMin : (rows.filterMap solve).min? with
  | none =>
    rintro cost ⟨row, hRow, hCost⟩
    have hRowMin := h row hRow
    cases hSolve : solve row with
    | none =>
      rw [hSolve] at hRowMin
      exact hRowMin cost hCost
    | some localCost =>
      have hMem : localCost ∈ rows.filterMap solve :=
        List.mem_filterMap.mpr ⟨row, hRow, hSolve⟩
      rw [List.min?_eq_none_iff.mp hMin] at hMem
      simp at hMem
  | some best =>
    obtain ⟨hMem, hLeast⟩ := List.min?_eq_some_iff.mp hMin
    constructor
    · obtain ⟨row, hRow, hSolve⟩ := List.mem_filterMap.mp hMem
      have hRowMin := h row hRow
      rw [hSolve] at hRowMin
      exact ⟨row, hRow, hRowMin.1⟩
    · rintro cost ⟨row, hRow, hCost⟩
      have hRowMin := h row hRow
      cases hSolve : solve row with
      | none =>
        rw [hSolve] at hRowMin
        exact False.elim (hRowMin cost hCost)
      | some localCost =>
        rw [hSolve] at hRowMin
        exact Nat.le_trans (hLeast localCost (List.mem_filterMap.mpr ⟨row, hRow, hSolve⟩))
          (hRowMin.2 cost hCost)

mutual
  /-- Feasibility uses arbitrary compatible choices of rows throughout the forest. -/
  def feasibleTree (tree : JoinTree) (shared : List Nat) (key : List Bool) (cost : Nat) : Prop :=
    match tree with
    | .bag rows children =>
      ∃ row ∈ rows, if project shared row.kept = key then
        sumPossible (· = row.cost) (feasibleForest children row.kept) cost
      else False
  termination_by structural tree

  def feasibleForest (forest : JoinForest) (parent : List Nat) (cost : Nat) : Prop :=
    match forest with
    | .nil => cost = 0
    | .cons shared child rest =>
      sumPossible (feasibleTree child shared (project shared parent)) (feasibleForest rest parent) cost
  termination_by structural forest
end

mutual
  /-- Recurrence for one separator key. A table stores these results for its keys. -/
  def solveTree (tree : JoinTree) (shared : List Nat) (key : List Bool) : Option Nat :=
    match tree with
    | .bag rows children =>
      (rows.filterMap fun row =>
        if project shared row.kept = key then
          addCosts (some row.cost) (solveForest children row.kept)
        else none).min?
  termination_by structural tree

  def solveForest (forest : JoinForest) (parent : List Nat) : Option Nat :=
    match forest with
    | .nil => some 0
    | .cons shared child rest =>
      addCosts (solveTree child shared (project shared parent)) (solveForest rest parent)
  termination_by structural forest
end

mutual
  theorem solveTree_isMinimum (tree : JoinTree) (shared : List Nat) (key : List Bool) :
      IsMinimum (feasibleTree tree shared key) (solveTree tree shared key) := by
    cases tree with
    | bag rows children =>
      simp only [feasibleTree, solveTree]
      apply minimumOfRows
      intro row _
      split
      · exact minimumOfSum ⟨rfl, fun _ he => Nat.le_of_eq he.symm⟩ (solveForest_isMinimum children row.kept)
      · exact fun _ h => h
  termination_by structural tree

  theorem solveForest_isMinimum (forest : JoinForest) (parent : List Nat) :
      IsMinimum (feasibleForest forest parent) (solveForest forest parent) := by
    cases forest with
    | nil => exact ⟨rfl, fun _ h => Nat.le_of_eq h.symm⟩
    | cons shared child rest =>
      exact minimumOfSum (solveTree_isMinimum child shared (project shared parent))
        (solveForest_isMinimum rest parent)
  termination_by structural forest
end

/-- A path whose nodes all contain a particular edit. -/
inductive OccurrencePath {Node : Type} (contains : Node → Prop) (edge : Node → Node → Prop) :
    Node → Node → Prop where
  | here (node : Node) : OccurrencePath contains edge node node
  | step {u v w : Node} : contains u → contains v → edge u v →
      OccurrencePath contains edge v w → OccurrencePath contains edge u w

def Introduces {Node Edit : Type} (parent : Node → Option Node) (inScope : Node → Edit → Prop)
    (node : Node) (edit : Edit) : Prop :=
  inScope node edit ∧ ∀ above, parent node = some above → ¬ inScope above edit

/-- Following containing parents reaches the first occurrence along a branch. -/
theorem occurrence_reaches_introduction {Node Edit : Type}
    (parent : Node → Option Node) (inScope : Node → Edit → Prop) (rank : Node → Nat)
    (parentRank : ∀ u v, parent u = some v → rank v < rank u)
    (edit : Edit) (node : Node) (hHere : inScope node edit) :
    ∃ owner, Introduces parent inScope owner edit ∧
      OccurrencePath (fun u => inScope u edit) (fun u v => parent u = some v) node owner := by
  classical
  cases hParent : parent node with
  | none => exact ⟨node, ⟨hHere, by simp [hParent]⟩, .here node⟩
  | some above =>
    by_cases hAbove : inScope above edit
    · obtain ⟨owner, hOwner, hPath⟩ := occurrence_reaches_introduction parent inScope rank
        parentRank edit above hAbove
      exact ⟨owner, hOwner, .step hHere hAbove hParent hPath⟩
    · exact ⟨node, ⟨hHere, by simpa [hParent] using hAbove⟩, .here node⟩
termination_by rank node
decreasing_by exact parentRank _ _ hParent

/-- The uniqueness check used by the solver suffices for reconstruction.
Every occurrence agrees with the unique introducing bag, so the local rows
can be read as a single global mask. Uncovered edits may be deleted. -/
theorem unique_introductions_glue {Node Edit : Type}
    (parent : Node → Option Node) (inScope : Node → Edit → Prop) (rank : Node → Nat)
    (parentRank : ∀ u v, parent u = some v → rank v < rank u)
    (unique : ∀ edit u v, Introduces parent inScope u edit → Introduces parent inScope v edit → u = v)
    (kept : Node → Edit → Bool)
    (compatible : ∀ u v edit, parent u = some v → inScope u edit → inScope v edit → kept u edit = kept v edit) :
    ∃ global : Edit → Bool, ∀ node edit, inScope node edit → global edit = kept node edit := by
  classical
  have alongPath : ∀ edit u v, OccurrencePath (fun node => inScope node edit)
      (fun a b => parent a = some b) u v →
      kept u edit = kept v edit := by
    intro edit u v path
    induction path with
    | here => rfl
    | step hU hV hEdge _ hRest => exact (compatible _ _ edit hEdge hU hV).trans hRest
  let global (edit : Edit) : Bool :=
    if h : ∃ owner, Introduces parent inScope owner edit then kept (Classical.choose h) edit else false
  refine ⟨global, ?_⟩
  intro node edit h
  obtain ⟨owner, hIntro, hPath⟩ := occurrence_reaches_introduction parent inScope rank parentRank edit node h
  have hOwner : ∃ owner, Introduces parent inScope owner edit := ⟨owner, hIntro⟩
  change (if h : ∃ owner, Introduces parent inScope owner edit then kept (Classical.choose h) edit else false) =
    kept node edit
  rw [dite_eq_left hOwner]
  rw [unique edit _ _ (Classical.choose_spec hOwner) hIntro]
  exact (alongPath edit node owner hPath).symm

end ScopedDecomposition
