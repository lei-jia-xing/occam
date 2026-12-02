import Proofs.MaskUtils

/-!
# Exact Reduction with Scoped Oracle Observations

Formalizes the three scoped-oracle theorems from `TODO.org`:
1. Disjoint blocks scalar tight bound `∑_i (2^{b_i} - 1)` beyond `allKept`.
2. Scoped vector oracle & conflict-graph `2^c` covering-array recovery
   (plus `2^b - 1` disjoint-block bound when all blocks have size `≤ b`).
3. Star-graph exponential separation: `2^m` scalar-oracle lower bound vs
   2-color (`2^2 = 4`) scoped vector upper bound.
-/

namespace ScopedOracle

open MaskUtils

/-! ## 1. Tight Scalar-Oracle Bound `∑_i (2^{b_i} - 1)` for Disjoint Blocks -/

/-- Disjoint-block assignment: block `i` has mask `x i` of length `b i`. -/
def ValidBlockAssign {m : Nat} (b : Fin m → Nat) (x : (i : Fin m) → List Bool) : Prop :=
  ∀ i : Fin m, (x i).length = b i

/-- All-kept assignment across all disjoint blocks. -/
def allKeptBlocks {m : Nat} (b : Fin m → Nat) : (i : Fin m) → List Bool :=
  fun i => allKept (b i)

theorem allKeptBlocks_valid {m : Nat} (b : Fin m → Nat) : ValidBlockAssign b (allKeptBlocks b) :=
  fun i => allKept_length (b i)

/-- Additive block-sum cost over disjoint blocks. -/
def totalBlockCost {m : Nat} (w : (i : Fin m) → List Nat) (x : (i : Fin m) → List Bool) : Nat :=
  ((List.finRange m).map (fun i => maskCost (w i) (x i))).sum

/-- Conjunction of independent per-block predicates. -/
def conjBlockPred {m : Nat} (P : (i : Fin m) → List Bool → Bool)
    (x : (i : Fin m) → List Bool) : Bool :=
  (List.finRange m).all (fun i => P i (x i))

theorem conjBlockPred_eq_true_iff {m : Nat} (P : (i : Fin m) → List Bool → Bool)
    (x : (i : Fin m) → List Bool) :
    conjBlockPred P x = true ↔ ∀ i : Fin m, P i (x i) = true := by
  simp only [conjBlockPred, List.all_eq_true]
  constructor
  · intro h i
    exact h i (List.mem_finRange i)
  · intro h i _
    exact h i

/-- Probe assignment replacing only block `i` in `allKeptBlocks b` with `a`. -/
def patchBlock {m : Nat} (b : Fin m → Nat) (i : Fin m) (a : List Bool) : (j : Fin m) → List Bool :=
  fun j => if j = i then a else allKept (b j)

/-- Exact scalar probe count for disjoint blocks holding all other blocks at `allKept`:
    `∑_i (2^{b_i} - 1)`. -/
def scalarBlockProbes {m : Nat} (b : Fin m → Nat) : Nat :=
  ((List.finRange m).map (fun i => 2 ^ b i - 1)).sum

/-- Scalar queries remaining after observing the accepted all-kept assignment. -/
def scalarBlockQueries {m : Nat} (b : Fin m → Nat) : List ((i : Fin m) → List Bool) :=
  (List.finRange m).flatMap (fun i => (nonFullMasks (b i)).map (patchBlock b i))

theorem scalarBlockQueries_length {m : Nat} (b : Fin m → Nat) :
    (scalarBlockQueries b).length = scalarBlockProbes b := by
  simp [scalarBlockQueries, scalarBlockProbes, List.length_flatMap, length_nonFullMasks]

theorem scalarBlockQuery_recovers {m : Nat} (b : Fin m → Nat)
    (P : (i : Fin m) → List Bool → Bool)
    (hAll : ∀ i : Fin m, P i (allKept (b i)) = true) (i : Fin m) (a : List Bool) :
    conjBlockPred P (patchBlock b i a) = P i a := by
  unfold conjBlockPred
  cases ha : P i a
  · apply Bool.eq_false_iff.mpr
    intro h
    have hi := List.all_eq_true.mp h i (List.mem_finRange i)
    simp [patchBlock, ha] at hi
  · apply List.all_eq_true.mpr
    intro j _
    by_cases hj : j = i
    · subst j
      simp [patchBlock, ha]
    · simp [patchBlock, hj, hAll j]

/-- Both scalar lower-bound oracles are conjunctions on the same disjoint blocks.
    The alternative admits one additional mask in one block. -/
theorem disjoint_block_alternative {m : Nat} (b : Fin m → Nat) (i : Fin m) (a : List Bool) :
    ∃ base alt : (j : Fin m) → List Bool → Bool,
      conjBlockPred base (allKeptBlocks b) = true ∧
      conjBlockPred alt (patchBlock b i a) = true ∧
      (∀ q, (∃ j : Fin m, q j ≠ patchBlock b i a j) →
        conjBlockPred alt q = conjBlockPred base q) := by
  let base : (j : Fin m) → List Bool → Bool := fun j q => decide (q = allKept (b j))
  let alt : (j : Fin m) → List Bool → Bool :=
    fun j q => base j q || decide (j = i ∧ q = a)
  refine ⟨base, alt, ?_, ?_, ?_⟩
  · exact (conjBlockPred_eq_true_iff base _).mpr (fun j => by simp [base, allKeptBlocks])
  · apply (conjBlockPred_eq_true_iff alt _).mpr
    intro j
    by_cases hj : j = i
    · subst j
      simp [alt, patchBlock]
    · simp [alt, base, patchBlock, hj]
  · intro q hdiff
    have hiff : conjBlockPred alt q = true ↔ conjBlockPred base q = true := by
      rw [conjBlockPred_eq_true_iff, conjBlockPred_eq_true_iff]
      constructor
      · intro hAlt j
        have hTerms : q j = allKept (b j) ∨ (j = i ∧ q j = a) := by
          simpa [alt, base] using hAlt j
        rcases hTerms with hKept | ⟨rfl, ha⟩
        · simp [base, hKept]
        · obtain ⟨k, hk⟩ := hdiff
          exfalso
          apply hk
          by_cases hki : k = j
          · subst k
            simp [patchBlock, ha]
          · have hOther := hAlt k
            simpa [alt, base, patchBlock, hki] using hOther
      · intro hBase j
        simp [alt, hBase j]
    cases h : conjBlockPred base q
    · cases hAlt : conjBlockPred alt q
      · rfl
      · simp [h, hAlt] at hiff
    · exact hiff.mpr h

/-- Cheapest accepted mask inside single block `i` over `allKept (b i) :: nonFullMasks (b i)`. -/
def bestInBlock (w : List Nat) (P : List Bool → Bool) (len : Nat) : List Bool :=
  (nonFullMasks len).foldl
    (fun cur cand =>
      if P cand && maskCost w cand < maskCost w cur then cand else cur)
    (allKept len)

private theorem bestInBlock_accepts (w : List Nat) (P : List Bool → Bool) (len : Nat)
    (hAll : P (allKept len) = true) :
    P (bestInBlock w P len) = true := by
  unfold bestInBlock
  suffices ∀ (xs : List (List Bool)) (acc : List Bool),
      P acc = true →
      (∀ x ∈ xs, x.length = len) →
      P (xs.foldl (fun cur cand => if P cand && maskCost w cand < maskCost w cur then cand else cur) acc) = true from
    this (nonFullMasks len) (allKept len) hAll (fun x hx => by
      unfold nonFullMasks at hx
      exact mem_allMasks_length (List.mem_filter.mp hx).1)
  intro xs acc hacc hlen
  induction xs generalizing acc with
  | nil => exact hacc
  | cons x rest ih =>
    simp only [List.foldl_cons]
    apply ih
    · split
      · rename_i hcond
        simp only [Bool.and_eq_true] at hcond
        exact hcond.1
      · exact hacc
    · exact fun y hy => hlen y (List.mem_cons_of_mem x hy)

private theorem bestInBlock_length (w : List Nat) (P : List Bool → Bool) (len : Nat) :
    (bestInBlock w P len).length = len := by
  unfold bestInBlock
  suffices ∀ (xs : List (List Bool)) (acc : List Bool),
      acc.length = len →
      (∀ x ∈ xs, x.length = len) →
      (xs.foldl (fun cur cand => if P cand && maskCost w cand < maskCost w cur then cand else cur) acc).length = len from
    this (nonFullMasks len) (allKept len) (allKept_length len) (fun x hx => by
      unfold nonFullMasks at hx
      exact mem_allMasks_length (List.mem_filter.mp hx).1)
  intro xs acc hacc hlen
  induction xs generalizing acc with
  | nil => exact hacc
  | cons x rest ih =>
    simp only [List.foldl_cons]
    apply ih
    · split
      · exact hlen x (List.mem_cons_self ..)
      · exact hacc
    · exact fun y hy => hlen y (List.mem_cons_of_mem x hy)

private theorem bestInBlock_optimal (w : List Nat) (P : List Bool → Bool) (len : Nat)
    (y : List Bool) (hyLen : y.length = len) (hyAcc : P y = true) :
    maskCost w (bestInBlock w P len) ≤ maskCost w y := by
  unfold bestInBlock
  have hInv : ∀ (xs : List (List Bool)) (acc : List Bool),
      (∀ cand ∈ xs, P cand = true →
        maskCost w (xs.foldl (fun cur c => if P c && maskCost w c < maskCost w cur then c else cur) acc) ≤ maskCost w cand) ∧
      maskCost w (xs.foldl (fun cur c => if P c && maskCost w c < maskCost w cur then c else cur) acc) ≤ maskCost w acc := by
    intro xs
    induction xs with
    | nil =>
      intro acc
      exact ⟨fun _ h => absurd h List.not_mem_nil, Nat.le_refl _⟩
    | cons x rest ih =>
      intro acc
      let nextAcc := if P x && maskCost w x < maskCost w acc then x else acc
      have hNextLeAcc : maskCost w nextAcc ≤ maskCost w acc := by
        dsimp [nextAcc]
        split
        · rename_i hc
          simp only [Bool.and_eq_true, decide_eq_true_eq] at hc
          exact Nat.le_of_lt hc.2
        · exact Nat.le_refl _
      have hNextLeX : P x = true → maskCost w nextAcc ≤ maskCost w x := by
        intro hxP
        dsimp [nextAcc]
        split
        · exact Nat.le_refl _
        · rename_i hnc
          simp only [hxP, Bool.true_and, decide_eq_true_eq, Nat.not_lt] at hnc
          exact hnc
      obtain ⟨ihCand, ihAcc⟩ := ih nextAcc
      simp only [List.foldl_cons]
      refine ⟨fun cand hmem hcand => ?_, Nat.le_trans ihAcc hNextLeAcc⟩
      rcases List.mem_cons.mp hmem with rfl | hrest
      · exact Nat.le_trans ihAcc (hNextLeX hcand)
      · exact ihCand cand hrest hcand
  by_cases hyEq : y = allKept len
  · rw [hyEq]
    exact (hInv (nonFullMasks len) (allKept len)).2
  · have hyMem : y ∈ nonFullMasks len :=
      List.mem_filter.mpr ⟨mem_allMasks_of_length hyLen, decide_eq_true hyEq⟩
    exact (hInv (nonFullMasks len) (allKept len)).1 y hyMem hyAcc

/-- Upper bound: probing `∑_i (2^{b_i} - 1)` single-block perturbations of `allKeptBlocks b`
    suffices to construct a globally minimum-cost solution accepted by `conjBlockPred P`. -/
theorem disjoint_blocks_upper_bound {m : Nat} (b : Fin m → Nat)
    (w : (i : Fin m) → List Nat) (P : (i : Fin m) → List Bool → Bool)
    (hAll : ∀ i : Fin m, P i (allKept (b i)) = true) :
    let scalar := conjBlockPred P
    let optAssign : (i : Fin m) → List Bool := fun i =>
      bestInBlock (w i) (fun a => scalar (patchBlock b i a)) (b i)
    ValidBlockAssign b optAssign ∧
    scalar optAssign = true ∧
    (∀ y : (i : Fin m) → List Bool, ValidBlockAssign b y → scalar y = true →
      totalBlockCost w optAssign ≤ totalBlockCost w y) := by
  simp only [scalarBlockQuery_recovers b P hAll]
  let optAssign : (i : Fin m) → List Bool := fun i => bestInBlock (w i) (P i) (b i)
  change ValidBlockAssign b optAssign ∧ conjBlockPred P optAssign = true ∧ _
  refine ⟨fun i => bestInBlock_length (w i) (P i) (b i), ?_, ?_⟩
  · exact (conjBlockPred_eq_true_iff P optAssign).mpr (fun i => bestInBlock_accepts (w i) (P i) (b i) (hAll i))
  · intro y hyValid hyAcc
    have hyBlock : ∀ i, P i (y i) = true := (conjBlockPred_eq_true_iff P y).mp hyAcc
    unfold totalBlockCost
    suffices ∀ (is : List (Fin m)),
        (is.map (fun i => maskCost (w i) (optAssign i))).sum ≤
          (is.map (fun i => maskCost (w i) (y i))).sum from
      this (List.finRange m)
    intro is
    induction is with
    | nil => simp
    | cons j rest ih =>
      simp only [List.map_cons, List.sum_cons]
      have hj := bestInBlock_optimal (w j) (P j) (b j) (y j) (hyValid j) (hyBlock j)
      dsimp only [optAssign] at ih ⊢
      omega

private theorem map_sum_lt_of_patch {m : Nat} (f g : Fin m → Nat)
    (iStar : Fin m) (hlt : f iStar < g iStar) (hle : ∀ j : Fin m, f j ≤ g j) :
    ((List.finRange m).map f).sum < ((List.finRange m).map g).sum := by
  have hiMem : iStar ∈ List.finRange m := List.mem_finRange iStar
  suffices ∀ (is : List (Fin m)),
      (iStar ∈ is → (is.map f).sum < (is.map g).sum) ∧
      (is.map f).sum ≤ (is.map g).sum from
    (this (List.finRange m)).1 hiMem
  intro is
  induction is with
  | nil => simp
  | cons k rest ih =>
    simp only [List.map_cons, List.sum_cons, List.mem_cons]
    have hk := hle k
    constructor
    · intro hmem
      rcases hmem with rfl | hrest
      · have hr := ih.2; omega
      · have hr := ih.1 hrest; omega
    · have hr := ih.2; omega

private theorem nodup_flatMap_sigma {α β γ : Type _}
    (tag : α → β → γ)
    (htag : ∀ a1 a2 b1 b2, tag a1 b1 = tag a2 b2 → a1 = a2 ∧ b1 = b2)
    (xs : List α) (f : α → List β)
    (hxs : xs.Nodup) (hf : ∀ a, (f a).Nodup) :
    (xs.flatMap (fun a => (f a).map (fun b => tag a b))).Nodup := by
  induction xs with
  | nil => simp
  | cons x rest ih =>
    obtain ⟨hxNot, hrestNodup⟩ := List.nodup_cons.mp hxs
    rw [List.flatMap_cons, List.nodup_append]
    refine ⟨?_, ih hrestNodup, ?_⟩
    · apply nodup_map_inj (tag x) (fun _ _ h => (htag _ _ _ _ h).2) (hf x)
    · intro u hu v hv heq
      subst heq
      simp only [List.mem_map] at hu
      simp only [List.mem_flatMap, List.mem_map] at hv
      rcases hu with ⟨b1, _, rfl⟩
      rcases hv with ⟨y, hyMem, b2, _, heq'⟩
      obtain ⟨hxy, _⟩ := htag _ _ _ _ heq'
      exact hxNot (hxy.symm ▸ hyMem)

/-- Disjoint-block scalar lower bound: any scalar transcript making fewer than
    `∑_i (2^{b_i} - 1)` non-`allKept` queries leaves an unqueried single-block alternative
    `(i*, a*)` that distinguishes `patchBlock b i* a*` from `allKeptBlocks b` with
    strictly lower cost under positive weights. -/
theorem disjoint_blocks_scalar_lower_bound {m : Nat} (b : Fin m → Nat)
    (w : (i : Fin m) → List Nat)
    (hwLen : ∀ i : Fin m, (w i).length = b i)
    (hwPos : ∀ (i : Fin m) (x : Nat), x ∈ w i → 0 < x)
    (queries : List ((i : Fin m) → List Bool))
    (hlt : queries.length < scalarBlockProbes b) :
    ∃ (iStar : Fin m) (aStar : List Bool),
      aStar.length = b iStar ∧
      aStar ≠ allKept (b iStar) ∧
      (∀ q ∈ queries, ∃ j : Fin m, q j ≠ patchBlock b iStar aStar j) ∧
      totalBlockCost w (patchBlock b iStar aStar) < totalBlockCost w (allKeptBlocks b) := by
  let altList : List (Sigma (fun i : Fin m => List Bool)) :=
    (List.finRange m).flatMap (fun i => (nonFullMasks (b i)).map (fun a => ⟨i, a⟩))
  have haltLen : altList.length = scalarBlockProbes b := by
    dsimp [altList, scalarBlockProbes]
    rw [List.length_flatMap]
    congr 1
    apply List.map_congr_left
    intro i _
    rw [List.length_map, length_nonFullMasks]
  let decMatch : ((j : Fin m) → List Bool) → Sigma (fun i : Fin m => List Bool) → Bool :=
    fun q p => decide ((List.finRange m).all (fun j => q j == patchBlock b p.1 p.2 j))
  have hnodupAlt : altList.Nodup := by
    apply nodup_flatMap_sigma (fun i a => (⟨i, a⟩ : Sigma (fun _ : Fin m => List Bool)))
    · intro i1 i2 a1 a2 h
      cases h
      exact ⟨rfl, rfl⟩
    · exact List.nodup_finRange m
    · exact fun i => nodup_nonFullMasks (b i)
  have hatmost : ∀ q ∈ queries, (altList.filter (decMatch q)).length ≤ 1 := by
    intro q _
    apply length_filter_le_one_of_eq (decMatch q) altList hnodupAlt
    intro ⟨i1, a1⟩ h1 ⟨i2, a2⟩ h2
    obtain ⟨h1Alt, h1Match⟩ := List.mem_filter.mp h1
    obtain ⟨h2Alt, h2Match⟩ := List.mem_filter.mp h2
    have ha1Ne : a1 ≠ allKept (b i1) := by
      simp only [altList, List.mem_flatMap, List.mem_map] at h1Alt
      rcases h1Alt with ⟨i', _, a', ha', heq⟩
      cases heq
      exact of_decide_eq_true (List.mem_filter.mp ha').2
    have hq1 : ∀ j, q j = patchBlock b i1 a1 j := by
      intro j
      simp only [decMatch, decide_eq_true_eq, List.all_eq_true, beq_iff_eq] at h1Match
      exact h1Match j (List.mem_finRange j)
    have hq2 : ∀ j, q j = patchBlock b i2 a2 j := by
      intro j
      simp only [decMatch, decide_eq_true_eq, List.all_eq_true, beq_iff_eq] at h2Match
      exact h2Match j (List.mem_finRange j)
    by_cases hij : i1 = i2
    · subst hij
      have heqA : patchBlock b i1 a1 i1 = patchBlock b i1 a2 i1 := (hq1 i1).symm.trans (hq2 i1)
      simp only [patchBlock, ↓reduceIte] at heqA
      subst heqA
      rfl
    · exfalso
      have heq1 := (hq1 i1).symm.trans (hq2 i1)
      simp [patchBlock, hij] at heq1
      exact ha1Ne heq1
  have hlt' : queries.length < altList.length := haltLen ▸ hlt
  obtain ⟨⟨iStar, aStar⟩, hMemAlt, hUncov⟩ :=
    exists_uncovered_of_at_most_one decMatch altList queries hatmost hlt'
  have haParts : aStar.length = b iStar ∧ aStar ≠ allKept (b iStar) := by
    simp only [altList, List.mem_flatMap, List.mem_map] at hMemAlt
    rcases hMemAlt with ⟨i', _, a', ha', heq⟩
    cases heq
    obtain ⟨hA, hNe⟩ := List.mem_filter.mp ha'
    exact ⟨mem_allMasks_length hA, of_decide_eq_true hNe⟩
  refine ⟨iStar, aStar, haParts.1, haParts.2, ?_, ?_⟩
  · intro q hq
    have hF := hUncov q hq
    simp only [decMatch, decide_eq_false_iff_not, List.all_eq_true, beq_iff_eq] at hF
    by_cases hall : ∀ j, q j = patchBlock b iStar aStar j
    · exact absurd (fun j _ => hall j) hF
    · exact by
        cases hres : (List.finRange m).find? (fun j => !(q j == patchBlock b iStar aStar j)) with
        | some j =>
          have hj := List.find?_some hres
          simp only [Bool.not_eq_true', beq_eq_false_iff_ne] at hj
          exact ⟨j, hj⟩
        | none =>
          exfalso
          apply hall
          intro j
          have hn := List.find?_eq_none.mp hres j (List.mem_finRange j)
          simp only [Bool.not_eq_true', Bool.not_eq_false] at hn
          exact eq_of_beq hn
  · unfold totalBlockCost
    apply map_sum_lt_of_patch (fun i => maskCost (w i) (patchBlock b iStar aStar i))
      (fun i => maskCost (w i) (allKeptBlocks b i)) iStar
    · simp only [patchBlock, ↓reduceIte, allKeptBlocks]
      rw [← hwLen iStar] at haParts ⊢
      exact maskCost_lt_allKept_of_pos_neq (hwPos iStar) haParts.1 haParts.2
    · intro j
      by_cases hji : j = iStar
      · subst hji
        simp only [patchBlock, ↓reduceIte, allKeptBlocks]
        rw [← hwLen j]
        exact maskCost_le_allKept (w j) aStar
      · simp [patchBlock, hji, allKeptBlocks]

/-! ## 2. Scoped Vector Oracle & Graph Coloring `2^c` Covering Array -/

/-- Valid `c`-coloring of the co-occurrence graph induced by `inScope`:
    any two distinct edits co-occurring in some scope `s` receive distinct colors. -/
def ValidScopeColoring {S n c : Nat} (inScope : Fin S → Fin n → Bool) (col : Fin n → Fin c) : Prop :=
  ∀ (s : Fin S) (u v : Fin n),
    inScope s u = true → inScope s v = true → col u = col v → u = v

/-- Expand a color assignment `m : List Bool` (length `c`) via `col : Fin n → Fin c`
    into a full edit probe over `Fin n`. -/
def probeOfColorMask {n c : Nat} (col : Fin n → Fin c) (m : List Bool) : Fin n → Bool :=
  fun u => m[(col u).1]?.getD true

/-- Witness color mask of length `c` realizing target edit pattern `x` on scope `s`. -/
def witnessColorMask {S n c : Nat} (inScope : Fin S → Fin n → Bool)
    (col : Fin n → Fin c) (s : Fin S) (x : Fin n → Bool) : List Bool :=
  (List.finRange c).map fun k =>
    match (List.finRange n).find? (fun u => inScope s u && decide (col u = k)) with
    | some u => x u
    | none => true

theorem witnessColorMask_mem_allMasks {S n c : Nat} (inScope : Fin S → Fin n → Bool)
    (col : Fin n → Fin c) (s : Fin S) (x : Fin n → Bool) :
    witnessColorMask inScope col s x ∈ allMasks c := by
  apply mem_allMasks_of_length
  simp [witnessColorMask]

theorem witnessColorMask_agrees_on_scope {S n c : Nat}
    (inScope : Fin S → Fin n → Bool) (col : Fin n → Fin c)
    (hvalid : ValidScopeColoring inScope col)
    (s : Fin S) (x : Fin n → Bool) :
    ∀ u : Fin n, inScope s u = true →
      probeOfColorMask col (witnessColorMask inScope col s x) u = x u := by
  intro u huIn
  unfold probeOfColorMask witnessColorMask
  have hget :
      ((List.finRange c).map (fun k =>
        match (List.finRange n).find? (fun v => inScope s v && decide (col v = k)) with
        | some v => x v
        | none => true))[(col u).1]? =
        some (match (List.finRange n).find? (fun v => inScope s v && decide (col v = col u)) with
          | some v => x v
          | none => true) := by
    rw [List.getElem?_map, List.getElem?_eq_getElem (by simp [(col u).2]), List.getElem_finRange]
    rfl
  rw [hget]
  dsimp only [Option.getD]
  cases hfind : (List.finRange n).find? (fun v => inScope s v && decide (col v = col u)) with
  | none =>
    exfalso
    have hnone := List.find?_eq_none.mp hfind u (List.mem_finRange u)
    simp [huIn] at hnone
  | some v =>
    have hsome := List.find?_some hfind
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hsome
    have hvu : v = u := hvalid s v u hsome.1 huIn hsome.2
    subst hvu
    rfl

/-- Exact covering-array recovery theorem:
    evaluating the scoped vector oracle `obsVec` at the `2^c` probes `{probeOfColorMask col m | m ∈ allMasks c}`
    recovers the exact verdict of every local factor `f s x`, and thus solves exact global validity
    for every `x : Fin n → Bool`. -/
theorem scoped_vector_coloring_recovery {S n c : Nat}
    (inScope : Fin S → Fin n → Bool)
    (f : Fin S → (Fin n → Bool) → Bool)
    (hlocal : ∀ (s : Fin S) (x y : Fin n → Bool),
      (∀ u : Fin n, inScope s u = true → x u = y u) → f s x = f s y)
    (col : Fin n → Fin c)
    (hvalid : ValidScopeColoring inScope col) :
    let obsVec := fun x (s : Fin S) => f s x
    (∀ (s : Fin S) (x : Fin n → Bool),
      obsVec (probeOfColorMask col (witnessColorMask inScope col s x)) s = f s x) ∧
    (∀ x : Fin n → Bool,
      (List.finRange S).all (fun s => obsVec (probeOfColorMask col (witnessColorMask inScope col s x)) s) =
        (List.finRange S).all (fun s => f s x)) := by
  intro obsVec
  have hrec : ∀ (s : Fin S) (x : Fin n → Bool),
      obsVec (probeOfColorMask col (witnessColorMask inScope col s x)) s = f s x := by
    intro s x
    exact hlocal s _ x (witnessColorMask_agrees_on_scope inScope col hvalid s x)
  refine ⟨hrec, fun x => ?_⟩
  congr 1
  funext s
  exact hrec s x

/-- Any `allKept c` probe maps every edit unit to `true`. -/
theorem probeOfColorMask_allKept {n c : Nat} (col : Fin n → Fin c) :
    probeOfColorMask col (allKept c) = fun _ => true := by
  funext u
  unfold probeOfColorMask allKept
  have hmem : (col u).1 < c := (col u).2
  simp [hmem]

/-- Explicit `b`-coloring for pairwise disjoint scopes of size at most `b`. -/
def disjointBlockColor {S n b : Nat} (hb : 0 < b)
    (inScope : Fin S → Fin n → Bool) : Fin n → Fin b :=
  fun u =>
    match (List.finRange S).find? (fun s => inScope s u) with
    | some s =>
      let idx := ((List.finRange n).filter (inScope s)).idxOf u
      ⟨idx % b, Nat.mod_lt idx hb⟩
    | none => ⟨0, hb⟩

theorem disjointBlockColor_valid {S n b : Nat} (hb : 0 < b)
    (inScope : Fin S → Fin n → Bool)
    (hdisj : ∀ s1 s2 u, inScope s1 u = true → inScope s2 u = true → s1 = s2)
    (hbound : ∀ s, ((List.finRange n).filter (inScope s)).length ≤ b) :
    ValidScopeColoring inScope (disjointBlockColor hb inScope) := by
  intro s u v hu hv hcol
  have find_eq : ∀ w, inScope s w = true →
      (List.finRange S).find? (fun s' => inScope s' w) = some s := by
    intro w hw
    cases hfind : (List.finRange S).find? (fun s' => inScope s' w) with
    | none =>
      exfalso
      have hnone := List.find?_eq_none.mp hfind s (List.mem_finRange s)
      simp [hw] at hnone
    | some s' =>
      have hs' := List.find?_some hfind
      exact congrArg some (hdisj s' s w hs' hw)
  have hfu := find_eq u hu
  have hfv := find_eq v hv
  simp only [disjointBlockColor, hfu, hfv, Fin.mk.injEq] at hcol
  let blockList := (List.finRange n).filter (inScope s)
  have huBlock : u ∈ blockList := List.mem_filter.mpr ⟨List.mem_finRange u, hu⟩
  have hvBlock : v ∈ blockList := List.mem_filter.mpr ⟨List.mem_finRange v, hv⟩
  have hidxU : blockList.idxOf u < blockList.length := List.idxOf_lt_length_iff.mpr huBlock
  have hidxV : blockList.idxOf v < blockList.length := List.idxOf_lt_length_iff.mpr hvBlock
  have hblen := hbound s
  have hltU : blockList.idxOf u < b := Nat.lt_of_lt_of_le hidxU hblen
  have hltV : blockList.idxOf v < b := Nat.lt_of_lt_of_le hidxV hblen
  have heqIdx : blockList.idxOf u = blockList.idxOf v := by
    dsimp only [blockList] at hltU hltV ⊢
    simpa [Nat.mod_eq_of_lt hltU, Nat.mod_eq_of_lt hltV] using hcol
  have hgetU : blockList[blockList.idxOf u] = u := List.getElem_idxOf hidxU
  have hgetV : blockList[blockList.idxOf v] = v := List.getElem_idxOf hidxV
  have : blockList[blockList.idxOf u] = blockList[blockList.idxOf v] := by simp [heqIdx]
  rw [hgetU, hgetV] at this
  exact this

/-- For pairwise disjoint scopes of size `≤ b`, the `allKept` probe plus
    `2^b - 1` probes (`nonFullMasks b`) recover all scopes together. -/
theorem disjoint_blocks_scoped_vector_bound {S n b : Nat} (hb : 0 < b)
    (inScope : Fin S → Fin n → Bool)
    (hdisj : ∀ s1 s2 u, inScope s1 u = true → inScope s2 u = true → s1 = s2)
    (hbound : ∀ s, ((List.finRange n).filter (inScope s)).length ≤ b) :
    ValidScopeColoring inScope (disjointBlockColor hb inScope) ∧
    (nonFullMasks b).length = 2 ^ b - 1 :=
  ⟨disjointBlockColor_valid hb inScope hdisj hbound, length_nonFullMasks b⟩

/-! ## 3. Star-Graph Exponential Separation (`2^m` Scalar vs `2^2 = 4` Vector) -/

/-- Scope membership of edge `i : Fin m` on star graph with center `0` and leaves `1 .. m`. -/
def starInScope {m : Nat} (e : Fin m) (u : Fin (m + 1)) : Bool :=
  decide (u = 0 ∨ u = e.succ)

/-- Two-coloring of the star graph: center `0` gets color `0`, every leaf gets color `1`. -/
def starColor {m : Nat} (u : Fin (m + 1)) : Fin 2 :=
  if u = 0 then 0 else 1

theorem starColor_valid (m : Nat) :
    ValidScopeColoring (starInScope (m := m)) (starColor (m := m)) := by
  intro e u v hu hv hcol
  simp only [starInScope, decide_eq_true_eq] at hu hv
  rcases hu with rfl | rfl <;> rcases hv with rfl | rfl
  · rfl
  · simp [starColor, Fin.succ_ne_zero] at hcol
  · simp [starColor, Fin.succ_ne_zero] at hcol
  · rfl

/-- Star graph needs at most `2^2 = 4` scoped vector probes (two colors) for any number of leaves `m`. -/
theorem star_two_color_scoped_bound (m : Nat) :
    ValidScopeColoring (starInScope (m := m)) (starColor (m := m)) ∧
    (allMasks 2).length = 4 := by
  exact ⟨starColor_valid m, by simpa using length_allMasks 2⟩

/-- Edge factor `i` of a star graph parameterized by target leaf pattern `target`:
    when center is kept (`true`), accepts iff leaf `i` is kept (`true`);
    when center is deleted (`false`), accepts iff leaf `i` matches `target[i]`. -/
def starEdgeFactor (target : List Bool) (i : Nat) (center : Bool) (leaf : Bool) : Bool :=
  if center then leaf else (leaf == target[i]?.getD false)

/-- Conjunction of the `m` binary star edge factors. -/
def starPred (m : Nat) (target : List Bool) (center : Bool) (leaves : List Bool) : Bool :=
  (List.finRange m).all (fun i => starEdgeFactor target i.1 center (leaves[i.1]?.getD false))

/-- The baseline is also factored on the star. Its unary center check disables
    one branch, and its edges require all leaves on the other branch. -/
def starBaseline (m : Nat) (center : Bool) (leaves : List Bool) : Bool :=
  center && starPred m (allKept m) center leaves

theorem starPred_center_true_iff {m : Nat} (target leaves : List Bool) (hlen : leaves.length = m) :
    starPred m target true leaves = true ↔ leaves = allKept m := by
  unfold starPred starEdgeFactor
  simp only [↓reduceIte, List.all_eq_true]
  constructor
  · intro h
    apply List.ext_getElem (by simpa [allKept] using hlen)
    intro i hi _
    have hi' : i < m := hlen ▸ hi
    have hmem := h ⟨i, hi'⟩ (List.mem_finRange _)
    simpa [allKept, hi] using hmem
  · rintro rfl ⟨i, hi⟩ _
    simp [allKept, hi]

theorem starPred_center_false_iff {m : Nat} (target leaves : List Bool)
    (htLen : target.length = m) (hlLen : leaves.length = m) :
    starPred m target false leaves = true ↔ leaves = target := by
  unfold starPred starEdgeFactor
  simp only [Bool.false_eq_true, ↓reduceIte, List.all_eq_true, beq_iff_eq]
  constructor
  · intro h
    apply List.ext_getElem (hlLen.trans htLen.symm)
    intro i h1 h2
    have hm : i < m := hlLen ▸ h1
    have hmem := h ⟨i, hm⟩ (List.mem_finRange _)
    simpa [h1, h2] using hmem
  · rintro rfl ⟨i, hi⟩ _
    rfl

theorem starBaseline_eq {m : Nat} (center : Bool) (leaves : List Bool)
    (hlen : leaves.length = m) :
    starBaseline m center leaves = (center && decide (leaves = allKept m)) := by
  cases center
  · rfl
  · simp only [starBaseline, Bool.true_and]
    cases h : starPred m (allKept m) true leaves
    · have hne : leaves ≠ allKept m := by
        intro hkept
        have htrue := (starPred_center_true_iff (allKept m) leaves hlen).mpr hkept
        simp [h] at htrue
      simp [hne]
    · simp [(starPred_center_true_iff (allKept m) leaves hlen).mp h]

/-- Scalar-oracle lower bound on a star with `m` leaves:
    any transcript of fewer than `2^m` scalar queries leaves an unqueried leaf
    assignment `L*` such that `starPred m L*` agrees on all transcript queries
    with `starBaseline` (which accepts only `(true, allKept m)`), yet accepts `(false, L*)`
    with strictly cheaper cost whenever center weight `wCenter > 0`. -/
theorem star_scalar_lower_bound (m : Nat)
    (wCenter : Nat) (hwCenter : 0 < wCenter) (wLeaves : List Nat)
    (queries : List (Bool × List Bool))
    (hwell : ∀ q ∈ queries, q.2.length = m)
    (hlt : queries.length < 2 ^ m) :
    ∃ LStar : List Bool,
      LStar.length = m ∧
      (false, LStar) ∉ queries ∧
      starPred m LStar false LStar = true ∧
      (∀ q ∈ queries,
        starPred m LStar q.1 q.2 = starBaseline m q.1 q.2) ∧
      wCenter + maskCost wLeaves (allKept wLeaves.length) > maskCost wLeaves LStar := by
  let altLeaves := allMasks m
  have hlt' : queries.length < altLeaves.length := by
    simpa [altLeaves, length_allMasks] using hlt
  let decQ : (Bool × List Bool) → List Bool → Bool :=
    fun q L => decide (q = (false, L))
  have hatmost : ∀ q ∈ queries, (altLeaves.filter (decQ q)).length ≤ 1 := by
    intro q _
    apply length_filter_le_one_of_eq (decQ q) altLeaves (nodup_allMasks m)
    intro L1 h1 L2 h2
    have hp1 : q = (false, L1) := of_decide_eq_true (List.mem_filter.mp h1).2
    have hp2 : q = (false, L2) := of_decide_eq_true (List.mem_filter.mp h2).2
    have hpair : (false, L1) = (false, L2) := hp1.symm.trans hp2
    exact (Prod.mk.inj hpair).2
  obtain ⟨LStar, hLMem, hLUncov⟩ :=
    exists_uncovered_of_at_most_one decQ altLeaves queries hatmost hlt'
  have hLLen : LStar.length = m := mem_allMasks_length hLMem
  have hNotIn : (false, LStar) ∉ queries := by
    intro hmem
    have hF := hLUncov (false, LStar) hmem
    simp [decQ] at hF
  refine ⟨LStar, hLLen, hNotIn, (starPred_center_false_iff LStar LStar hLLen hLLen).mpr rfl, ?_, ?_⟩
  · intro q hq
    have hqLen : q.2.length = m := hwell q hq
    rw [starBaseline_eq q.1 q.2 hqLen]
    rcases q with ⟨c, ls⟩
    cases c with
    | true =>
      have hiff := starPred_center_true_iff LStar ls hqLen
      cases hsp : starPred m LStar true ls
      · have hne : ls ≠ allKept m := fun heq => by
          have ht : starPred m LStar true ls = true := hiff.mpr heq
          simp [ht] at hsp
        simp [hne]
      · simp [hiff.mp hsp]
    | false =>
      have hne : ls ≠ LStar := fun heq => hNotIn (heq ▸ hq)
      have hiff := starPred_center_false_iff LStar ls hLLen hqLen
      cases hsp : starPred m LStar false ls
      · simp
      · exact absurd (hiff.mp hsp) hne
  · have hle := maskCost_le_allKept wLeaves LStar
    omega

end ScopedOracle
