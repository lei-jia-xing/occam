import Proofs.MaskUtils

/-!
# Query Bounds for Black-Box and Upward-Closed Reduction

Formalizes the core query complexity theorems from `TODO.org`:
1. Black-box global-optimality lower bound (`2^n - 1` queries beyond `allKept`).
2. Certified QuickXplain (`O(k log(n / k) + k)` queries and `≤ 2n` upper bound,
   inclusion-minimality within a declared edit domain).
3. Information-theoretic decision-tree lower bound (`binom n k ≤ 2 ^ h`).
-/

namespace QueryBounds

open MaskUtils

/-! ## 1. Black-Box Global-Optimality Lower Bound (`2^n - 1`) -/

/-- Any transcript of fewer than `2^n - 1` queries distinct from `allKept n`
    leaves an unqueried strictly cheaper mask `m*` such that modifying the
    oracle at `m*` preserves every answer in the transcript while breaking
    global optimality of `allKept n`. -/
theorem blackbox_global_optimality_lower_bound
    (weights : List Nat) (hpos : ∀ w ∈ weights, 0 < w)
    (queries : List (List Bool))
    (hlt : (queries.filter (fun m => decide (m ≠ allKept weights.length))).length <
      2 ^ weights.length - 1) :
    ∃ mStar : List Bool,
      mStar.length = weights.length ∧
      mStar ≠ allKept weights.length ∧
      mStar ∉ queries ∧
      maskCost weights mStar < maskCost weights (allKept weights.length) ∧
      (∀ q ∈ queries,
        (decide (q = allKept weights.length) || decide (q = mStar)) =
          decide (q = allKept weights.length)) := by
  let n := weights.length
  let qs := queries.filter (fun m => decide (m ≠ allKept n))
  have hatmost : ∀ q ∈ qs, ((nonFullMasks n).filter (fun m => decide (q = m))).length ≤ 1 := by
    intro q _
    exact length_filter_eq_le_one (nonFullMasks n) q (nodup_nonFullMasks n)
  have hlt' : qs.length < (nonFullMasks n).length := by
    rw [length_nonFullMasks]
    exact hlt
  obtain ⟨mStar, hmMem, hmUncov⟩ :=
    exists_uncovered_of_at_most_one (fun q m => decide (q = m)) (nonFullMasks n) qs hatmost hlt'
  have hmParts : mStar ∈ allMasks n ∧ mStar ≠ allKept n := by
    unfold nonFullMasks at hmMem
    obtain ⟨h1, h2⟩ := List.mem_filter.mp hmMem
    exact ⟨h1, of_decide_eq_true h2⟩
  have hmLen : mStar.length = n := mem_allMasks_length hmParts.1
  have hmNotIn : mStar ∉ queries := by
    intro hmem
    have hmemQs : mStar ∈ qs :=
      List.mem_filter.mpr ⟨hmem, decide_eq_true hmParts.2⟩
    have hfalse := hmUncov mStar hmemQs
    simp at hfalse
  refine ⟨mStar, hmLen, hmParts.2, hmNotIn, ?_, ?_⟩
  · exact maskCost_lt_allKept_of_pos_neq hpos hmLen hmParts.2
  · intro q hq
    by_cases hqm : q = mStar
    · subst hqm
      exact absurd hq hmNotIn
    · simp [hqm]

/-! ## 2. Scoped QuickXplain (`O(k log(n / k) + k)` Queries & Minimality) -/

/-- Subset containment on lists. -/
def SubListElements {α : Type _} (a b : List α) : Prop :=
  ∀ x ∈ a, x ∈ b

/-- Predicate monotonicity scoped to candidate lists inside a declared edit domain. -/
def UpwardClosedInDomain {α : Type _} (domain : List α) (P : List α → Bool) : Prop :=
  ∀ a b : List α,
    SubListElements a domain →
    SubListElements b domain →
    SubListElements a b →
    P a = true →
    P b = true

/-- Ceiling binary logarithm `⌈log2 n⌉` (with `ceilLog2 0 = 0`, `ceilLog2 1 = 0`). -/
def ceilLog2 : Nat → Nat
  | 0 => 0
  | 1 => 0
  | n + 2 => ceilLog2 ((n + 3) / 2) + 1
termination_by n => n

/-- Floor binary logarithm `⌊log2 n⌋` (with `floorLog2 0 = 0`, `floorLog2 1 = 0`). -/
def floorLog2 : Nat → Nat
  | 0 => 0
  | 1 => 0
  | n + 2 => floorLog2 ((n + 2) / 2) + 1
termination_by n => n

private theorem two_pow_succ (k : Nat) : 2 ^ (k + 1) = 2 * 2 ^ k := by
  rw [Nat.pow_succ, Nat.mul_comm]

theorem two_pow_floorLog2_le {k : Nat} (hk : 1 ≤ k) : 2 ^ floorLog2 k ≤ k := by
  match k with
  | 0 => omega
  | 1 => simp [floorLog2]
  | m + 2 =>
    have hge : 1 ≤ (m + 2) / 2 := by omega
    have ih := two_pow_floorLog2_le hge
    simp only [floorLog2, two_pow_succ]
    omega
termination_by k

theorem lt_two_pow_floorLog2_succ (k : Nat) : k < 2 ^ (floorLog2 k + 1) := by
  match k with
  | 0 => simp [floorLog2]
  | 1 => simp [floorLog2]
  | m + 2 =>
    have ih := lt_two_pow_floorLog2_succ ((m + 2) / 2)
    simp only [floorLog2, two_pow_succ]
    omega
termination_by k

theorem ceilLog2_mono {a b : Nat} (h : a ≤ b) : ceilLog2 a ≤ ceilLog2 b := by
  match b with
  | 0 =>
    have ha : a = 0 := Nat.le_zero.mp h
    subst ha
    exact Nat.le_refl _
  | 1 =>
    match a with
    | 0 => simp [ceilLog2]
    | 1 => simp [ceilLog2]
    | _ + 2 => omega
  | b' + 2 =>
    match a with
    | 0 => simp [ceilLog2]
    | 1 => simp [ceilLog2]
    | a' + 2 =>
      simp only [ceilLog2]
      have hdiv : (a' + 3) / 2 ≤ (b' + 3) / 2 := Nat.div_le_div_right (by omega)
      exact Nat.add_le_add_right (ceilLog2_mono hdiv) 1
termination_by b

theorem ceilLog2_pos_of_ge_two {n : Nat} (h : 2 ≤ n) : 1 ≤ ceilLog2 n := by
  rcases Nat.exists_eq_add_of_le' h with ⟨k, rfl⟩
  simp [ceilLog2]

theorem ceilLog2_half_lt {n : Nat} (h : 2 ≤ n) :
    ceilLog2 (n / 2) ≤ ceilLog2 n - 1 ∧ ceilLog2 (n - n / 2) ≤ ceilLog2 n - 1 := by
  rcases Nat.exists_eq_add_of_le' h with ⟨k, rfl⟩
  simp only [ceilLog2]
  have h1 : (k + 2) / 2 ≤ (k + 3) / 2 := Nat.div_le_div_right (by omega)
  have h2 : (k + 2) - (k + 2) / 2 ≤ (k + 3) / 2 := by omega
  exact ⟨by simpa using ceilLog2_mono h1, by simpa using ceilLog2_mono h2⟩

theorem lt_two_pow_ceilLog2 (n : Nat) : n ≤ 2 ^ ceilLog2 n := by
  match n with
  | 0 => simp [ceilLog2]
  | 1 => simp [ceilLog2]
  | k + 2 =>
    have ih := lt_two_pow_ceilLog2 ((k + 3) / 2)
    simp only [ceilLog2, two_pow_succ]
    omega
termination_by n

theorem ceilLog2_le_of_le_two_pow : ∀ {m n : Nat}, n ≤ 2 ^ m → ceilLog2 n ≤ m
  | 0, n, hn => by
    have h1 : n ≤ 1 := by simpa using hn
    match n with
    | 0 => simp [ceilLog2]
    | 1 => simp [ceilLog2]
    | _ + 2 => omega
  | m + 1, n, hn => by
    match n with
    | 0 => simp [ceilLog2]
    | 1 => simp [ceilLog2]
    | k + 2 =>
      rw [two_pow_succ] at hn
      have hdiv : (k + 3) / 2 ≤ 2 ^ m := by omega
      have ih := ceilLog2_le_of_le_two_pow (m := m) hdiv
      simp only [ceilLog2]
      omega

/-- Recursive core of QuickXplain assuming `P bg = false` and `P (bg ++ cand) = true`.
    Returns `(minimalSubsetOfCand, queriesUsed)`. -/
def qxCore {α : Type _} (P : List α → Bool) (bg cand : List α) : List α × Nat :=
  if _h : cand.length ≤ 1 then
    (cand, 0)
  else
    let left := cand.take (cand.length / 2)
    let right := cand.drop (cand.length / 2)
    if P (bg ++ left) then
      let (d1, q1) := qxCore P bg left
      (d1, 1 + q1)
    else
      let (d2, q2) := qxCore P (bg ++ left) right
      if P (bg ++ d2) then
        (d2, 2 + q2)
      else
        let (d1, q1) := qxCore P (bg ++ d2) left
        (d1 ++ d2, 2 + q2 + q1)
termination_by cand.length
decreasing_by
  all_goals (simp only [List.length_take, List.length_drop]; omega)

private theorem qxCore_base {α : Type _} (P : List α → Bool) (bg cand : List α)
    (h : cand.length ≤ 1) : qxCore P bg cand = (cand, 0) := by
  rw [qxCore]
  simp [h]

private theorem qxCore_unfold_step {α : Type _} (P : List α → Bool) (bg cand : List α)
    (h : ¬ cand.length ≤ 1) :
    qxCore P bg cand =
      (let left := cand.take (cand.length / 2)
       let right := cand.drop (cand.length / 2)
       if P (bg ++ left) then
         ((qxCore P bg left).1, 1 + (qxCore P bg left).2)
       else
         let d2 := qxCore P (bg ++ left) right
         if P (bg ++ d2.1) then (d2.1, 2 + d2.2)
         else
           let d1 := qxCore P (bg ++ d2.1) left
           (d1.1 ++ d2.1, 2 + d2.2 + d1.2)) := by
  rw [qxCore]
  simp [h]

private theorem qxCore_step_left {α : Type _} (P : List α → Bool) (bg cand : List α)
    (h : ¬ cand.length ≤ 1) (hL : P (bg ++ cand.take (cand.length / 2)) = true) :
    qxCore P bg cand =
      ( (qxCore P bg (cand.take (cand.length / 2))).1
      , 1 + (qxCore P bg (cand.take (cand.length / 2))).2 ) := by
  rw [qxCore_unfold_step P bg cand h]
  simp [hL]

private theorem qxCore_step_right_only {α : Type _} (P : List α → Bool) (bg cand : List α)
    (h : ¬ cand.length ≤ 1) (hL : P (bg ++ cand.take (cand.length / 2)) = false)
    (hD2 : P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = true) :
    qxCore P bg cand =
      ( (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1
      , 2 + (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).2 ) := by
  rw [qxCore_unfold_step P bg cand h]
  simp [hL, hD2]

private theorem qxCore_step_both {α : Type _} (P : List α → Bool) (bg cand : List α)
    (h : ¬ cand.length ≤ 1) (hL : P (bg ++ cand.take (cand.length / 2)) = false)
    (hD2 : P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = false) :
    let left := cand.take (cand.length / 2)
    let right := cand.drop (cand.length / 2)
    let d2 := qxCore P (bg ++ left) right
    let d1 := qxCore P (bg ++ d2.1) left
    qxCore P bg cand = (d1.1 ++ d2.1, 2 + d2.2 + d1.2) := by
  rw [qxCore_unfold_step P bg cand h]
  simp [hL, hD2]

/-- Top-level certified QuickXplain on candidate list `cand`. -/
def quickXplain {α : Type _} (P : List α → Bool) (cand : List α) : List α × Nat :=
  if P [] then ([], 1) else let (res, q) := qxCore P [] cand; (res, 1 + q)

private theorem subList_refl {α : Type _} (a : List α) : SubListElements a a :=
  fun _ h => h

private theorem subList_trans {α : Type _} {a b c : List α}
    (hab : SubListElements a b) (hbc : SubListElements b c) : SubListElements a c :=
  fun x hx => hbc x (hab x hx)

private theorem subList_append_dom {α : Type _} {a b dom : List α}
    (ha : SubListElements a dom) (hb : SubListElements b dom) :
    SubListElements (a ++ b) dom := by
  intro x hx
  rcases List.mem_append.mp hx with hx | hx
  · exact ha x hx
  · exact hb x hx

private theorem take_subList {α : Type _} (n : Nat) (l : List α) :
    SubListElements (l.take n) l :=
  fun _ hx => List.mem_of_mem_take hx

private theorem drop_subList {α : Type _} (n : Nat) (l : List α) :
    SubListElements (l.drop n) l :=
  fun _ hx => List.mem_of_mem_drop hx

private theorem length_take_lt {α : Type _} (cand : List α) (h : ¬ cand.length ≤ 1) :
    (cand.take (cand.length / 2)).length < cand.length := by
  simp only [List.length_take]; omega

private theorem length_drop_lt {α : Type _} (cand : List α) (h : ¬ cand.length ≤ 1) :
    (cand.drop (cand.length / 2)).length < cand.length := by
  simp only [List.length_drop]; omega

/-- Returned elements are always a subset of `cand`. -/
theorem qxCore_subList {α : Type _} (P : List α → Bool) (bg cand : List α) :
    SubListElements (qxCore P bg cand).1 cand := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    exact subList_refl cand
  · have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have ihL := qxCore_subList P bg (cand.take (cand.length / 2))
    have ihR := qxCore_subList P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))
    have ihL2 := qxCore_subList P
      (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1)
      (cand.take (cand.length / 2))
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      exact subList_trans ihL (take_subList _ _)
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      by_cases hD2 :
          P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2]
        exact subList_trans ihR (drop_subList _ _)
      · have hD2F :
            P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = false :=
          Bool.eq_false_iff.mpr hD2
        rw [qxCore_step_both P bg cand hbase hLeftF hD2F]
        exact subList_append_dom (subList_trans ihL2 (take_subList _ _)) (subList_trans ihR (drop_subList _ _))
termination_by cand.length

/-- Acceptance preservation of `qxCore` under domain-scoped monotonicity. -/
theorem qxCore_accepts {α : Type _}
    (domain : List α) (P : List α → Bool) (hmono : UpwardClosedInDomain domain P)
    (bg cand : List α)
    (hbgDom : SubListElements bg domain)
    (hcandDom : SubListElements cand domain)
    (hbgFalse : P bg = false)
    (hbothTrue : P (bg ++ cand) = true) :
    P (bg ++ (qxCore P bg cand).1) = true := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    exact hbothTrue
  · have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have hsplit : cand.take (cand.length / 2) ++ cand.drop (cand.length / 2) = cand :=
      List.take_append_drop _ _
    have hleftDom : SubListElements (cand.take (cand.length / 2)) domain :=
      subList_trans (take_subList _ _) hcandDom
    have hrightDom : SubListElements (cand.drop (cand.length / 2)) domain :=
      subList_trans (drop_subList _ _) hcandDom
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      exact qxCore_accepts domain P hmono bg (cand.take (cand.length / 2)) hbgDom hleftDom hbgFalse hLeft
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      have hbgLeftDom : SubListElements (bg ++ cand.take (cand.length / 2)) domain :=
        subList_append_dom hbgDom hleftDom
      have hbothR : P ((bg ++ cand.take (cand.length / 2)) ++ cand.drop (cand.length / 2)) = true := by
        rw [List.append_assoc, hsplit]
        exact hbothTrue
      have ihR :=
        qxCore_accepts domain P hmono (bg ++ cand.take (cand.length / 2))
          (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR
      let d2 := (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1
      have hd2Dom : SubListElements d2 domain :=
        subList_trans (qxCore_subList P _ _) hrightDom
      have hbgd2Dom : SubListElements (bg ++ d2) domain := subList_append_dom hbgDom hd2Dom
      by_cases hD2 : P (bg ++ d2) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2]
        exact hD2
      · have hD2F : P (bg ++ d2) = false := Bool.eq_false_iff.mpr hD2
        have hbothL2 : P ((bg ++ d2) ++ cand.take (cand.length / 2)) = true := by
          have hdom1 : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2) domain :=
            subList_append_dom hbgLeftDom hd2Dom
          have hdom2 : SubListElements ((bg ++ d2) ++ cand.take (cand.length / 2)) domain :=
            subList_append_dom hbgd2Dom hleftDom
          have hsub : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2)
              ((bg ++ d2) ++ cand.take (cand.length / 2)) := by
            intro x hx
            simp only [List.mem_append] at hx ⊢
            rcases hx with (hb | hl) | hd2
            · exact Or.inl (Or.inl hb)
            · exact Or.inr hl
            · exact Or.inl (Or.inr hd2)
          exact hmono _ _ hdom1 hdom2 hsub ihR
        have ihL2 := qxCore_accepts domain P hmono (bg ++ d2) (cand.take (cand.length / 2))
          hbgd2Dom hleftDom hD2F hbothL2
        let d1 := (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1
        have hd1Dom : SubListElements d1 domain := subList_trans (qxCore_subList P _ _) hleftDom
        have hdom1 : SubListElements ((bg ++ d2) ++ d1) domain := subList_append_dom hbgd2Dom hd1Dom
        have hdom2 : SubListElements (bg ++ (d1 ++ d2)) domain :=
          subList_append_dom hbgDom (subList_append_dom hd1Dom hd2Dom)
        have hsub : SubListElements ((bg ++ d2) ++ d1) (bg ++ (d1 ++ d2)) := by
          intro x hx
          simp only [List.mem_append] at hx ⊢
          rcases hx with (hb | hd2) | hd1
          · exact Or.inl hb
          · exact Or.inr (Or.inr hd2)
          · exact Or.inr (Or.inl hd1)
        rw [qxCore_step_both P bg cand hbase hLeftF hD2F]
        exact hmono _ _ hdom1 hdom2 hsub ihL2
termination_by cand.length

/-- Inclusion-minimality and soundness of `qxCore` under scoped upward closure. -/
theorem qxCore_sound_minimal {α : Type _} [DecidableEq α]
    (domain : List α) (P : List α → Bool) (hmono : UpwardClosedInDomain domain P)
    (bg cand : List α)
    (hbgDom : SubListElements bg domain)
    (hcandDom : SubListElements cand domain)
    (hnodup : cand.Nodup)
    (hbgFalse : P bg = false)
    (hbothTrue : P (bg ++ cand) = true) :
    let res := (qxCore P bg cand).1
    SubListElements res cand ∧
    res.Nodup ∧
    P (bg ++ res) = true ∧
    (∀ x ∈ res, P (bg ++ res.filter (· ≠ x)) = false) := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    cases cand with
    | nil =>
      simp [List.append_nil] at hbothTrue
      exact absurd hbothTrue (by simp [hbgFalse])
    | cons x xs =>
      cases xs with
      | nil =>
        refine ⟨subList_refl [x], hnodup, hbothTrue, ?_⟩
        intro y hy
        simp only [List.mem_singleton] at hy
        subst hy
        simpa [List.append_nil] using hbgFalse
      | cons _ _ =>
        simp at hbase
  · have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have hsplit : cand.take (cand.length / 2) ++ cand.drop (cand.length / 2) = cand :=
      List.take_append_drop _ _
    have hleftDom : SubListElements (cand.take (cand.length / 2)) domain :=
      subList_trans (take_subList _ _) hcandDom
    have hrightDom : SubListElements (cand.drop (cand.length / 2)) domain :=
      subList_trans (drop_subList _ _) hcandDom
    have hnodupLR : (cand.take (cand.length / 2) ++ cand.drop (cand.length / 2)).Nodup :=
      hsplit.symm ▸ hnodup
    have hnodupBoth :
        (cand.take (cand.length / 2)).Nodup ∧ (cand.drop (cand.length / 2)).Nodup := by
      rw [List.nodup_append] at hnodupLR
      exact ⟨hnodupLR.1, hnodupLR.2.1⟩
    have hdisjLR : ∀ x ∈ cand.take (cand.length / 2), x ∉ cand.drop (cand.length / 2) := by
      rw [List.nodup_append] at hnodupLR
      exact fun x hx hy => hnodupLR.2.2 x hx x hy rfl
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      have ih :=
        qxCore_sound_minimal domain P hmono bg (cand.take (cand.length / 2))
          hbgDom hleftDom hnodupBoth.1 hbgFalse hLeft
      exact ⟨subList_trans ih.1 (take_subList _ _), ih.2.1, ih.2.2.1, ih.2.2.2⟩
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      have hbgLeftDom : SubListElements (bg ++ cand.take (cand.length / 2)) domain :=
        subList_append_dom hbgDom hleftDom
      have hbothR : P ((bg ++ cand.take (cand.length / 2)) ++ cand.drop (cand.length / 2)) = true := by
        rw [List.append_assoc, hsplit]
        exact hbothTrue
      have ih2 :=
        qxCore_sound_minimal domain P hmono (bg ++ cand.take (cand.length / 2))
          (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hnodupBoth.2 hLeftF hbothR
      let d2 := (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1
      have hd2Dom : SubListElements d2 domain := subList_trans ih2.1 hrightDom
      have hbgd2Dom : SubListElements (bg ++ d2) domain := subList_append_dom hbgDom hd2Dom
      have hbgd2LeftTrue : P ((bg ++ d2) ++ cand.take (cand.length / 2)) = true := by
        have hdom1 : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2) domain :=
          subList_append_dom hbgLeftDom hd2Dom
        have hdom2 : SubListElements ((bg ++ d2) ++ cand.take (cand.length / 2)) domain :=
          subList_append_dom hbgd2Dom hleftDom
        have hsub : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2)
            ((bg ++ d2) ++ cand.take (cand.length / 2)) := by
          intro x hx
          simp only [List.mem_append] at hx ⊢
          rcases hx with (hb | hl) | hd2
          · exact Or.inl (Or.inl hb)
          · exact Or.inr hl
          · exact Or.inl (Or.inr hd2)
        exact hmono _ _ hdom1 hdom2 hsub ih2.2.2.1
      by_cases hD2Only : P (bg ++ d2) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2Only]
        refine ⟨subList_trans ih2.1 (drop_subList _ _), ih2.2.1, hD2Only, ?_⟩
        intro x hx
        have hMin2 := ih2.2.2.2 x hx
        cases hTry : P (bg ++ d2.filter (· ≠ x)) with
        | false => rfl
        | true =>
          exfalso
          have hsubD2x : SubListElements (d2.filter (· ≠ x)) domain :=
            fun y hy => hd2Dom y (List.mem_filter.mp hy).1
          have hdomA : SubListElements (bg ++ d2.filter (· ≠ x)) domain :=
            subList_append_dom hbgDom hsubD2x
          have hdomB : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2.filter (· ≠ x)) domain :=
            subList_append_dom hbgLeftDom hsubD2x
          have hsubAB : SubListElements (bg ++ d2.filter (· ≠ x))
              ((bg ++ cand.take (cand.length / 2)) ++ d2.filter (· ≠ x)) := by
            intro y hy
            simp only [List.mem_append] at hy ⊢
            rcases hy with hb | hd
            · exact Or.inl (Or.inl hb)
            · exact Or.inr hd
          have hcontra := hmono _ _ hdomA hdomB hsubAB hTry
          rw [hcontra] at hMin2
          simp at hMin2
      · have hD2False : P (bg ++ d2) = false := Bool.eq_false_iff.mpr hD2Only
        rw [qxCore_step_both P bg cand hbase hLeftF hD2False]
        have ih1 :=
          qxCore_sound_minimal domain P hmono (bg ++ d2) (cand.take (cand.length / 2))
            hbgd2Dom hleftDom hnodupBoth.1 hD2False hbgd2LeftTrue
        let d1 := (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1
        have hdisjD12 : ∀ x ∈ d1, x ∉ d2 :=
          fun x hx1 hx2 => hdisjLR x (ih1.1 x hx1) (ih2.1 x hx2)
        have hd1Dom : SubListElements d1 domain := subList_trans ih1.1 hleftDom
        refine ⟨?_, ?_, ?_, ?_⟩
        · exact subList_append_dom (subList_trans ih1.1 (take_subList _ _)) (subList_trans ih2.1 (drop_subList _ _))
        · exact List.nodup_append.mpr ⟨ih1.2.1, ih2.2.1, fun x hx1 y hx2 heq => hdisjD12 x hx1 (heq ▸ hx2)⟩
        · have hdom1 : SubListElements ((bg ++ d2) ++ d1) domain := subList_append_dom hbgd2Dom hd1Dom
          have hdom2 : SubListElements (bg ++ (d1 ++ d2)) domain :=
            subList_append_dom hbgDom (subList_append_dom hd1Dom hd2Dom)
          have hsub : SubListElements ((bg ++ d2) ++ d1) (bg ++ (d1 ++ d2)) := by
            intro x hx
            simp only [List.mem_append] at hx ⊢
            rcases hx with (hb | hd2) | hd1
            · exact Or.inl hb
            · exact Or.inr (Or.inr hd2)
            · exact Or.inr (Or.inl hd1)
          exact hmono _ _ hdom1 hdom2 hsub ih1.2.2.1
        · intro x hx
          rcases List.mem_append.mp hx with hx1 | hx2
          · have hxNot2 : x ∉ d2 := hdisjD12 x hx1
            have hd2Filt : d2.filter (· ≠ x) = d2 :=
              List.filter_eq_self.mpr (fun y hy => decide_eq_true (fun h => hxNot2 (h ▸ hy)))
            have hMin1 := ih1.2.2.2 x hx1
            cases hTry : P (bg ++ (d1 ++ d2).filter (· ≠ x)) with
            | false => rfl
            | true =>
              exfalso
              have hfiltEq : (d1 ++ d2).filter (· ≠ x) = d1.filter (· ≠ x) ++ d2 := by
                rw [List.filter_append, hd2Filt]
              have hd1xDom : SubListElements (d1.filter (· ≠ x)) domain :=
                fun y hy => hd1Dom y (List.mem_filter.mp hy).1
              have hdomA : SubListElements (bg ++ (d1 ++ d2).filter (· ≠ x)) domain :=
                subList_append_dom hbgDom (fun y hy => by
                  rw [hfiltEq] at hy
                  rcases List.mem_append.mp hy with h | h
                  · exact hd1xDom y h
                  · exact hd2Dom y h)
              have hdomB : SubListElements ((bg ++ d2) ++ d1.filter (· ≠ x)) domain :=
                subList_append_dom hbgd2Dom hd1xDom
              have hsub : SubListElements (bg ++ (d1 ++ d2).filter (· ≠ x))
                  ((bg ++ d2) ++ d1.filter (· ≠ x)) := by
                intro y hy
                rw [hfiltEq] at hy
                simp only [List.mem_append] at hy ⊢
                rcases hy with hb | hd1 | hd2
                · exact Or.inl (Or.inl hb)
                · exact Or.inr hd1
                · exact Or.inl (Or.inr hd2)
              have hcontra := hmono _ _ hdomA hdomB hsub hTry
              rw [hcontra] at hMin1
              simp at hMin1
          · have hxNot1 : x ∉ d1 := fun h => hdisjD12 x h hx2
            have hd1Filt : d1.filter (· ≠ x) = d1 :=
              List.filter_eq_self.mpr (fun y hy => decide_eq_true (fun h => hxNot1 (h ▸ hy)))
            have hMin2 := ih2.2.2.2 x hx2
            cases hTry : P (bg ++ (d1 ++ d2).filter (· ≠ x)) with
            | false => rfl
            | true =>
              exfalso
              have hfiltEq : (d1 ++ d2).filter (· ≠ x) = d1 ++ d2.filter (· ≠ x) := by
                rw [List.filter_append, hd1Filt]
              have hd2xDom : SubListElements (d2.filter (· ≠ x)) domain :=
                fun y hy => hd2Dom y (List.mem_filter.mp hy).1
              have hdomA : SubListElements (bg ++ (d1 ++ d2).filter (· ≠ x)) domain :=
                subList_append_dom hbgDom (fun y hy => by
                  rw [hfiltEq] at hy
                  rcases List.mem_append.mp hy with h | h
                  · exact hd1Dom y h
                  · exact hd2xDom y h)
              have hdomB : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2.filter (· ≠ x)) domain :=
                subList_append_dom hbgLeftDom hd2xDom
              have hsub : SubListElements (bg ++ (d1 ++ d2).filter (· ≠ x))
                  ((bg ++ cand.take (cand.length / 2)) ++ d2.filter (· ≠ x)) := by
                intro y hy
                rw [hfiltEq] at hy
                simp only [List.mem_append] at hy ⊢
                rcases hy with hb | hd1 | hd2
                · exact Or.inl (Or.inl hb)
                · exact Or.inl (Or.inr (ih1.1 y hd1))
                · exact Or.inr hd2
              have hcontra := hmono _ _ hdomA hdomB hsub hTry
              rw [hcontra] at hMin2
              simp at hMin2
termination_by cand.length

/-- QuickXplain returns an accepted subset with no accepted proper subset. -/
theorem quickXplain_inclusion_minimal {α : Type _} [DecidableEq α]
    (domain : List α) (P : List α → Bool) (hmono : UpwardClosedInDomain domain P)
    (cand : List α) (hcand : SubListElements cand domain) (hnodup : cand.Nodup)
    (haccepted : P cand = true) :
    let res := (quickXplain P cand).1
    SubListElements res cand ∧ P res = true ∧
    ∀ a : List α, SubListElements a res → (∃ x ∈ res, x ∉ a) → P a = false := by
  cases hEmpty : P []
  · simp only [quickXplain, hEmpty, Bool.false_eq_true, ↓reduceIte]
    let res := (qxCore P [] cand).1
    obtain ⟨hsub, _, hacc, hsingle⟩ :=
      qxCore_sound_minimal domain P hmono [] cand (by simp [SubListElements]) hcand hnodup
        hEmpty (by simpa using haccepted)
    refine ⟨hsub, by simpa using hacc, ?_⟩
    intro a ha ⟨x, hx, hmissing⟩
    apply Bool.eq_false_iff.mpr
    intro haccA
    have hafilter : SubListElements a (res.filter (· ≠ x)) := by
      intro y hy
      exact List.mem_filter.mpr ⟨ha y hy, decide_eq_true (fun heq => hmissing (heq ▸ hy))⟩
    have hfilter : SubListElements (res.filter (· ≠ x)) res :=
      fun y hy => (List.mem_filter.mp hy).1
    have hres : SubListElements res domain := subList_trans hsub hcand
    have htrue := hmono _ _ (subList_trans ha hres) (subList_trans hfilter hres) hafilter haccA
    have hfalse : P (res.filter (· ≠ x)) = false := by
      simpa only [List.nil_append] using hsingle x hx
    simp only [htrue, Bool.true_eq_false] at hfalse
  · simp [quickXplain, hEmpty, SubListElements]

/-- Non-empty conflict subset whenever background fails and `bg ++ cand` succeeds. -/
theorem qxCore_res_pos {α : Type _} (P : List α → Bool) (bg cand : List α)
    (hbgFalse : P bg = false) (hbothTrue : P (bg ++ cand) = true) :
    1 ≤ (qxCore P bg cand).1.length := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    cases cand with
    | nil =>
      simp [List.append_nil] at hbothTrue
      exact absurd hbothTrue (by simp [hbgFalse])
    | cons _ _ => simp
  · have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have hsplit : cand.take (cand.length / 2) ++ cand.drop (cand.length / 2) = cand :=
      List.take_append_drop _ _
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      exact qxCore_res_pos P bg (cand.take (cand.length / 2)) hbgFalse hLeft
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      have hbothR : P ((bg ++ cand.take (cand.length / 2)) ++ cand.drop (cand.length / 2)) = true := by
        rw [List.append_assoc, hsplit]
        exact hbothTrue
      have hrPos :=
        qxCore_res_pos P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2)) hLeftF hbothR
      by_cases hD2 :
          P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2]
        exact hrPos
      · have hD2F :
            P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = false :=
          Bool.eq_false_iff.mpr hD2
        rw [qxCore_step_both P bg cand hbase hLeftF hD2F, List.length_append]
        omega
termination_by cand.length

/-- Linear worst-case bound `≤ 2 * cand.length - 2` (so top-level is `≤ 2n - 1`). -/
theorem qxCore_queries_le_two_len {α : Type _} (P : List α → Bool) (bg cand : List α) :
    (qxCore P bg cand).2 ≤ 2 * cand.length - 2 := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    simp
  · have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have hleftPos : 1 ≤ (cand.take (cand.length / 2)).length := by simp [List.length_take]; omega
    have hrightPos : 1 ≤ (cand.drop (cand.length / 2)).length := by simp [List.length_drop]; omega
    have hsum : (cand.take (cand.length / 2)).length + (cand.drop (cand.length / 2)).length = cand.length := by
      simp [List.length_take, List.length_drop]
      omega
    have ihL := qxCore_queries_le_two_len P bg (cand.take (cand.length / 2))
    have ihR := qxCore_queries_le_two_len P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))
    have ihL2 := qxCore_queries_le_two_len P
      (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1)
      (cand.take (cand.length / 2))
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      omega
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      by_cases hD2 :
          P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2]
        omega
      · have hD2F :
            P (bg ++ (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1) = false :=
          Bool.eq_false_iff.mpr hD2
        rw [qxCore_step_both P bg cand hbase hLeftF hD2F]
        omega
termination_by cand.length

private theorem mul_add_two_left (a b c : Nat) :
    2 * a * c + 2 * b * c = 2 * (a + b) * c := by
  rw [Nat.mul_add 2 a b, Nat.add_mul]

private theorem two_mul_succ_right (a b : Nat) (hb : 1 ≤ b) :
    2 * a * b = 2 * a * (b - 1) + 2 * a := by
  obtain ⟨m, rfl⟩ := Nat.exists_eq_add_of_le' hb
  simp only [Nat.mul_add, Nat.mul_one, Nat.add_sub_cancel]

/-- Level-parameterized query bound for `qxCore`:
    `(qxCore P bg cand).2 ≤ 2 * (2 ^ L - 1) + 2 * k * (ceilLog2 n - L)` for any `L`. -/
theorem qxCore_queries_level_bound {α : Type _}
    (domain : List α) (P : List α → Bool) (hmono : UpwardClosedInDomain domain P)
    (bg cand : List α)
    (hbgDom : SubListElements bg domain)
    (hcandDom : SubListElements cand domain)
    (hbgFalse : P bg = false) (hbothTrue : P (bg ++ cand) = true) (L : Nat) :
    (qxCore P bg cand).2 ≤
      2 * (2 ^ L - 1) + 2 * (qxCore P bg cand).1.length * (ceilLog2 cand.length - L) := by
  by_cases hbase : cand.length ≤ 1
  · rw [qxCore_base P bg cand hbase]
    simp
  · have hge2 : 2 ≤ cand.length := by omega
    have hltL := length_take_lt cand hbase
    have hltR := length_drop_lt cand hbase
    have hsplit : cand.take (cand.length / 2) ++ cand.drop (cand.length / 2) = cand :=
      List.take_append_drop _ _
    have hlogHalf := ceilLog2_half_lt hge2
    have hleftLog : ceilLog2 (cand.take (cand.length / 2)).length ≤ ceilLog2 cand.length - 1 := by
      have : (cand.take (cand.length / 2)).length = cand.length / 2 := by
        simp only [List.length_take]; omega
      simpa [this] using hlogHalf.1
    have hrightLog : ceilLog2 (cand.drop (cand.length / 2)).length ≤ ceilLog2 cand.length - 1 := by
      have : (cand.drop (cand.length / 2)).length = cand.length - cand.length / 2 := by
        simp only [List.length_drop]
      simpa [this] using hlogHalf.2
    have hleftDom : SubListElements (cand.take (cand.length / 2)) domain :=
      subList_trans (take_subList _ _) hcandDom
    have hrightDom : SubListElements (cand.drop (cand.length / 2)) domain :=
      subList_trans (drop_subList _ _) hcandDom
    by_cases hLeft : P (bg ++ cand.take (cand.length / 2)) = true
    · rw [qxCore_step_left P bg cand hbase hLeft]
      dsimp only
      have hk1 : 1 ≤ (qxCore P bg (cand.take (cand.length / 2))).1.length :=
        qxCore_res_pos P bg _ hbgFalse hLeft
      cases L with
      | zero =>
        have ih := qxCore_queries_level_bound domain P hmono bg (cand.take (cand.length / 2))
          hbgDom hleftDom hbgFalse hLeft 0
        have hposLog : 1 ≤ ceilLog2 cand.length := ceilLog2_pos_of_ge_two hge2
        have hm := Nat.mul_le_mul_left (2 * (qxCore P bg (cand.take (cand.length / 2))).1.length) hleftLog
        have hexp := two_mul_succ_right (qxCore P bg (cand.take (cand.length / 2))).1.length
          (ceilLog2 cand.length) hposLog
        simp only [Nat.pow_zero, Nat.sub_self, Nat.mul_zero, Nat.zero_add, Nat.sub_zero] at ih ⊢
        omega
      | succ L' =>
        have ih := qxCore_queries_level_bound domain P hmono bg (cand.take (cand.length / 2))
          hbgDom hleftDom hbgFalse hLeft L'
        have hsub : ceilLog2 (cand.take (cand.length / 2)).length - L' ≤ ceilLog2 cand.length - (L' + 1) := by
          omega
        have hm := Nat.mul_le_mul_left (2 * (qxCore P bg (cand.take (cand.length / 2))).1.length) hsub
        have hpow : 1 ≤ 2 ^ L' := Nat.one_le_two_pow
        have hpowS := two_pow_succ L'
        omega
    · have hLeftF : P (bg ++ cand.take (cand.length / 2)) = false := Bool.eq_false_iff.mpr hLeft
      have hbgLeftDom : SubListElements (bg ++ cand.take (cand.length / 2)) domain :=
        subList_append_dom hbgDom hleftDom
      have hbothR : P ((bg ++ cand.take (cand.length / 2)) ++ cand.drop (cand.length / 2)) = true := by
        rw [List.append_assoc, hsplit]
        exact hbothTrue
      let d2 := (qxCore P (bg ++ cand.take (cand.length / 2)) (cand.drop (cand.length / 2))).1
      have hk2 : 1 ≤ d2.length := qxCore_res_pos P (bg ++ cand.take (cand.length / 2)) _ hLeftF hbothR
      by_cases hD2 : P (bg ++ d2) = true
      · rw [qxCore_step_right_only P bg cand hbase hLeftF hD2]
        dsimp only
        cases L with
        | zero =>
          have ih := qxCore_queries_level_bound domain P hmono (bg ++ cand.take (cand.length / 2))
            (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR 0
          have hposLog : 1 ≤ ceilLog2 cand.length := ceilLog2_pos_of_ge_two hge2
          have hm := Nat.mul_le_mul_left (2 * d2.length) hrightLog
          have hexp := two_mul_succ_right d2.length (ceilLog2 cand.length) hposLog
          dsimp only [d2] at hm hexp hk2
          simp only [Nat.pow_zero, Nat.sub_self, Nat.mul_zero, Nat.zero_add, Nat.sub_zero] at ih ⊢
          omega
        | succ L' =>
          have ih := qxCore_queries_level_bound domain P hmono (bg ++ cand.take (cand.length / 2))
            (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR L'
          have hsub : ceilLog2 (cand.drop (cand.length / 2)).length - L' ≤ ceilLog2 cand.length - (L' + 1) := by
            omega
          have hm := Nat.mul_le_mul_left (2 * d2.length) hsub
          have hpow : 1 ≤ 2 ^ L' := Nat.one_le_two_pow
          have hpowS := two_pow_succ L'
          dsimp only [d2] at hm hk2
          omega
      · have hD2F : P (bg ++ d2) = false := Bool.eq_false_iff.mpr hD2
        have hd2Dom : SubListElements d2 domain := subList_trans (qxCore_subList P _ _) hrightDom
        have hbgd2Dom : SubListElements (bg ++ d2) domain := subList_append_dom hbgDom hd2Dom
        have ihR_acc := qxCore_accepts domain P hmono (bg ++ cand.take (cand.length / 2))
          (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR
        have hbothL2 : P ((bg ++ d2) ++ cand.take (cand.length / 2)) = true := by
          have hdom1 : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2) domain :=
            subList_append_dom hbgLeftDom hd2Dom
          have hdom2 : SubListElements ((bg ++ d2) ++ cand.take (cand.length / 2)) domain :=
            subList_append_dom hbgd2Dom hleftDom
          have hsub : SubListElements ((bg ++ cand.take (cand.length / 2)) ++ d2)
              ((bg ++ d2) ++ cand.take (cand.length / 2)) := by
            intro x hx
            simp only [List.mem_append] at hx ⊢
            rcases hx with (hb | hl) | hd2
            · exact Or.inl (Or.inl hb)
            · exact Or.inr hl
            · exact Or.inl (Or.inr hd2)
          exact hmono _ _ hdom1 hdom2 hsub ihR_acc
        rw [qxCore_step_both P bg cand hbase hLeftF hD2F]
        dsimp only
        rw [List.length_append]
        cases L with
        | zero =>
          have ihR := qxCore_queries_level_bound domain P hmono (bg ++ cand.take (cand.length / 2))
            (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR 0
          have ihL := qxCore_queries_level_bound domain P hmono (bg ++ d2)
            (cand.take (cand.length / 2)) hbgd2Dom hleftDom hD2F hbothL2 0
          have hposLog : 1 ≤ ceilLog2 cand.length := ceilLog2_pos_of_ge_two hge2
          have hmR := Nat.mul_le_mul_left (2 * d2.length) hrightLog
          have hmL := Nat.mul_le_mul_left (2 * (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1.length) hleftLog
          have hDist := mul_add_two_left
            (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1.length
            d2.length (ceilLog2 cand.length - 1)
          have hexp := two_mul_succ_right
            ((qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1.length + d2.length)
            (ceilLog2 cand.length) hposLog
          dsimp only [d2] at hk2 ihL hmR hmL hDist hexp
          simp only [Nat.pow_zero, Nat.sub_self, Nat.mul_zero, Nat.zero_add, Nat.sub_zero] at ihR ihL ⊢
          omega
        | succ L' =>
          have ihR := qxCore_queries_level_bound domain P hmono (bg ++ cand.take (cand.length / 2))
            (cand.drop (cand.length / 2)) hbgLeftDom hrightDom hLeftF hbothR L'
          have ihL := qxCore_queries_level_bound domain P hmono (bg ++ d2)
            (cand.take (cand.length / 2)) hbgd2Dom hleftDom hD2F hbothL2 L'
          have hsubL : ceilLog2 (cand.take (cand.length / 2)).length - L' ≤ ceilLog2 cand.length - (L' + 1) := by
            omega
          have hsubR : ceilLog2 (cand.drop (cand.length / 2)).length - L' ≤ ceilLog2 cand.length - (L' + 1) := by
            omega
          have hmL := Nat.mul_le_mul_left (2 * (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1.length) hsubL
          have hmR := Nat.mul_le_mul_left (2 * d2.length) hsubR
          have hpow : 1 ≤ 2 ^ L' := Nat.one_le_two_pow
          have hpowS := two_pow_succ L'
          have hDist := mul_add_two_left
            (qxCore P (bg ++ d2) (cand.take (cand.length / 2))).1.length
            d2.length (ceilLog2 cand.length - (L' + 1))
          dsimp only [d2] at hk2 ihL hmL hmR hDist
          omega
termination_by cand.length

/-- Explicit `O(k log(n / k) + k)` query bound for top-level `quickXplain`:
    assuming `P [] = false`, `P cand = true`, and upward closure on `domain ⊇ cand`,
    the returned `res` satisfies `k = res.length ≥ 1` and
    `queries ≤ 2 * k * ceilLog2 (n / k + 1) + 4 * k + 1` (as well as `≤ 2 * n - 1` for `n ≥ 1`). -/
theorem quickXplain_k_log_n_div_k {α : Type _}
    (domain : List α) (P : List α → Bool) (hmono : UpwardClosedInDomain domain P)
    (cand : List α)
    (hcandDom : SubListElements cand domain)
    (hEmpty : P [] = false) (hCand : P cand = true) :
    let (res, q) := quickXplain P cand
    let n := cand.length
    let k := res.length
    1 ≤ k ∧
    q ≤ 2 * k * ceilLog2 (n / k + 1) + 4 * k + 1 ∧
    q ≤ 2 * n - 1 := by
  have hResPos : 1 ≤ (qxCore P [] cand).1.length :=
    qxCore_res_pos P [] cand hEmpty hCand
  let k := (qxCore P [] cand).1.length
  let n := cand.length
  let L := floorLog2 k
  have hLevel :=
    qxCore_queries_level_bound domain P hmono [] cand (fun _ h => by simp at h) hcandDom hEmpty hCand L
  have hTwo : 2 ^ L ≤ k := two_pow_floorLog2_le hResPos
  have hkBound : k < 2 ^ (L + 1) := lt_two_pow_floorLog2_succ k
  have hDivMod : n = k * (n / k) + n % k := (Nat.div_add_mod n k).symm
  have hModLt : n % k < k := Nat.mod_lt n hResPos
  have hnLeMul : n ≤ k * (n / k + 1) := by
    rw [Nat.mul_add, Nat.mul_one]
    omega
  have hnPow : n ≤ 2 ^ (ceilLog2 (n / k + 1) + (L + 1)) := by
    have ha := lt_two_pow_ceilLog2 (n / k + 1)
    have hmul := Nat.mul_le_mul (Nat.le_of_lt hkBound) ha
    have hpowMul : 2 ^ (L + 1) * 2 ^ ceilLog2 (n / k + 1) = 2 ^ (ceilLog2 (n / k + 1) + (L + 1)) := by
      rw [Nat.mul_comm, ← Nat.pow_add]
    exact Nat.le_trans hnLeMul (by simpa [hpowMul] using hmul)
  have hLogLe : ceilLog2 n ≤ ceilLog2 (n / k + 1) + L + 1 := by
    have h := ceilLog2_le_of_le_two_pow hnPow
    omega
  have hSubLe : ceilLog2 n - L ≤ ceilLog2 (n / k + 1) + 1 := by omega
  have hMulSub := Nat.mul_le_mul_left (2 * k) hSubLe
  have hDist : 2 * k * (ceilLog2 (n / k + 1) + 1) = 2 * k * ceilLog2 (n / k + 1) + 2 * k := by
    rw [Nat.mul_add, Nat.mul_one]
  have hLin := qxCore_queries_le_two_len P [] cand
  have hCandNe : 1 ≤ n := by
    cases cand with
    | nil => simp [hEmpty] at hCand
    | cons _ _ => simp [n]
  have hQxEq : quickXplain P cand = ((qxCore P [] cand).1, 1 + (qxCore P [] cand).2) := by
    simp [quickXplain, hEmpty]
  rw [hQxEq]
  dsimp only
  dsimp only [k, n] at hLevel hTwo hMulSub hDist hLin hCandNe
  refine ⟨hResPos, by omega, by omega⟩

/-! ## 3. Information-Theoretic Decision-Tree Lower Bound (`binom n k ≤ 2 ^ h`) -/

/-- Binary decision tree issuing candidate queries of type `q` and producing result `r`. -/
inductive DTree (q r : Type _) where
  | leaf : r → DTree q r
  | branch : q → DTree q r → DTree q r → DTree q r

def DTree.height {q r : Type _} : DTree q r → Nat
  | .leaf _ => 0
  | .branch _ l r => max l.height r.height + 1

def DTree.eval {q r : Type _} : DTree q r → (q → Bool) → r
  | .leaf out, _ => out
  | .branch query tTrue tFalse, oracle =>
    if oracle query then tTrue.eval oracle else tFalse.eval oracle

/-- If a decision tree `t` distinguishes every oracle in a duplicate-free list `L`,
    then `L.length ≤ 2 ^ t.height`. -/
theorem dtree_nodup_distinguished_le_two_pow {q r α : Type _}
    (t : DTree q r) (toOracle : α → q → Bool) (xs : List α)
    (hnodup : xs.Nodup)
    (hinj : ∀ a ∈ xs, ∀ b ∈ xs, t.eval (toOracle a) = t.eval (toOracle b) → a = b) :
    xs.length ≤ 2 ^ t.height := by
  induction t generalizing xs with
  | leaf out =>
    cases xs with
    | nil => simp [DTree.height]
    | cons a rest =>
      cases rest with
      | nil => simp [DTree.height]
      | cons b _ =>
        exfalso
        have hab := hinj a (List.mem_cons_self ..) b (List.mem_cons_of_mem _ (List.mem_cons_self ..)) rfl
        subst hab
        obtain ⟨hnot, _⟩ := List.nodup_cons.mp hnodup
        exact hnot (List.mem_cons_self ..)
  | branch query tTrue tFalse ihT ihF =>
    let xsT := xs.filter (fun a => toOracle a query)
    let xsF := xs.filter (fun a => !toOracle a query)
    have hsplit : xsT.length + xsF.length = xs.length :=
      length_filter_add_not (fun a => toOracle a query) xs
    have hnodupT : xsT.Nodup := hnodup.filter _
    have hnodupF : xsF.Nodup := hnodup.filter _
    have hinjT : ∀ a ∈ xsT, ∀ b ∈ xsT, tTrue.eval (toOracle a) = tTrue.eval (toOracle b) → a = b := by
      intro a ha b hb heq
      have haP := List.mem_filter.mp ha
      have hbP := List.mem_filter.mp hb
      apply hinj a haP.1 b hbP.1
      simp [DTree.eval, haP.2, hbP.2, heq]
    have hinjF : ∀ a ∈ xsF, ∀ b ∈ xsF, tFalse.eval (toOracle a) = tFalse.eval (toOracle b) → a = b := by
      intro a ha b hb heq
      have haP := List.mem_filter.mp ha
      have hbP := List.mem_filter.mp hb
      have ha0 : toOracle a query = false := by revert haP; cases toOracle a query <;> simp
      have hb0 : toOracle b query = false := by revert hbP; cases toOracle b query <;> simp
      apply hinj a haP.1 b hbP.1
      simp [DTree.eval, ha0, hb0, heq]
    have hT := ihT xsT hnodupT hinjT
    have hF := ihF xsF hnodupF hinjF
    have h1 : 2 ^ tTrue.height ≤ 2 ^ max tTrue.height tFalse.height :=
      Nat.pow_le_pow_right (by decide) (Nat.le_max_left _ _)
    have h2 : 2 ^ tFalse.height ≤ 2 ^ max tTrue.height tFalse.height :=
      Nat.pow_le_pow_right (by decide) (Nat.le_max_right _ _)
    simp only [DTree.height, two_pow_succ]
    omega

/-- Hidden required-set predicate on binary masks: accepts `cand` iff every position
    required by `req` (where `req[i] = false` denotes required in `delMasks n k`) is kept. -/
def reqContainsMask : List Bool → List Bool → Bool
  | [], [] => true
  | false :: reqRest, true :: candRest => reqContainsMask reqRest candRest
  | false :: _, false :: _ => false
  | true :: reqRest, _ :: candRest => reqContainsMask reqRest candRest
  | _, _ => false

theorem reqContainsMask_upward_closed :
    ∀ {r a b : List Bool} (hlen : a.length = b.length),
      (∀ i : Fin a.length, a[i] = true → b[i.1]'(hlen ▸ i.2) = true) →
      reqContainsMask r a = true →
      reqContainsMask r b = true
  | [], [], [], _, _, h => h
  | false :: r, true :: a, true :: b, hlen, hsub, hacc =>
    @reqContainsMask_upward_closed r a b (by simpa using hlen)
      (fun i hi => by simpa using hsub ⟨i.1 + 1, Nat.succ_lt_succ i.2⟩ hi) hacc
  | false :: _, true :: _, false :: _, _, hsub, _ =>
    False.elim (by have h := hsub ⟨0, by simp⟩ rfl; simp at h)
  | true :: r, _ :: a, _ :: b, hlen, hsub, hacc =>
    @reqContainsMask_upward_closed r a b (by simpa using hlen)
      (fun i hi => by simpa using hsub ⟨i.1 + 1, Nat.succ_lt_succ i.2⟩ hi) hacc
  | _ :: _, [], _ :: _, hlen, _, _ => False.elim (by simp at hlen)
  | _ :: _, _ :: _, [], hlen, _, _ => False.elim (by simp at hlen)

/-- Identifying any hidden `k`-element required subset in `{0, ..., n - 1}`
    via upward-closed membership queries requires decision-tree height `h`
    satisfying `binom n k ≤ 2 ^ h` (i.e. `⌈log2(binom n k)⌉ ≤ h`). -/
theorem quickXplain_information_lower_bound (n k : Nat)
    (t : DTree (List Bool) (List Bool))
    (hsolves : ∀ req ∈ delMasks n k, t.eval (reqContainsMask req) = req) :
    binom n k ≤ 2 ^ t.height ∧ ceilLog2 (binom n k) ≤ t.height := by
  have hle : (delMasks n k).length ≤ 2 ^ t.height := by
    apply dtree_nodup_distinguished_le_two_pow t reqContainsMask (delMasks n k) (nodup_delMasks n k)
    intro a ha b hb heq
    rw [hsolves a ha, hsolves b hb] at heq
    exact heq
  rw [length_delMasks] at hle
  exact ⟨hle, ceilLog2_le_of_le_two_pow hle⟩

end QueryBounds
