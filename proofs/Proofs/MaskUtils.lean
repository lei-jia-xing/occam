/-!
# Finite Mask Combinatorics & Query-Adversary Building Blocks

Self-contained combinatorics on fixed-length `Bool` vectors (candidate
inclusion/deletion masks) over Lean 4 core libraries:
- Exact enumeration of all `2^n` binary masks (`allMasks`)
- Binomial counting of exact-deletion-count masks (`binom`, `delMasks`)
- Positively weighted linear costs (`maskCost`)
- Single-hit adversary pigeonhole (`exists_uncovered_of_at_most_one`)
-/

namespace MaskUtils

/-- Count `false` (deleted) positions in a binary mask. -/
def countFalse : List Bool → Nat
  | [] => 0
  | false :: rest => countFalse rest + 1
  | true :: rest => countFalse rest

/-- All `n`-element mask positions retained. -/
def allKept (n : Nat) : List Bool :=
  List.replicate n true

theorem allKept_length (n : Nat) : (allKept n).length = n := by
  simp [allKept]

theorem countFalse_allKept (n : Nat) : countFalse (allKept n) = 0 := by
  induction n with
  | zero => rfl
  | succ n ih =>
    simpa [allKept, List.replicate_succ, countFalse] using ih

theorem eq_allKept_of_countFalse_zero {m : List Bool} (h : countFalse m = 0) :
    m = allKept m.length := by
  induction m with
  | nil => rfl
  | cons b rest ih =>
    cases b with
    | false => simp [countFalse] at h
    | true =>
      simp only [countFalse] at h
      simpa [allKept, List.length_cons, List.replicate_succ] using congrArg (true :: ·) (ih h)

/-- Standard Pascal binomial coefficient. -/
def binom : Nat → Nat → Nat
  | _, 0 => 1
  | 0, _ + 1 => 0
  | n + 1, k + 1 => binom n k + binom n (k + 1)

theorem binom_eq_zero_of_lt {n k : Nat} (h : n < k) : binom n k = 0 := by
  induction n generalizing k with
  | zero =>
    cases k with
    | zero => exact absurd h (Nat.lt_irrefl 0)
    | succ k' => rfl
  | succ n ih =>
    cases k with
    | zero => exact absurd h (Nat.not_lt_zero _)
    | succ k' =>
      have hk : n < k' := Nat.lt_of_succ_lt_succ h
      simp [binom, ih hk, ih (Nat.lt_trans hk (Nat.lt_succ_self k'))]

theorem binom_self (n : Nat) : binom n n = 1 := by
  induction n with
  | zero => rfl
  | succ n ih => simp [binom, ih, binom_eq_zero_of_lt (Nat.lt_succ_self n)]

/-- Enumerate all `2^n` masks of length `n`. -/
def allMasks : Nat → List (List Bool)
  | 0 => [[]]
  | n + 1 => (allMasks n).map (true :: ·) ++ (allMasks n).map (false :: ·)

theorem length_allMasks (n : Nat) : (allMasks n).length = 2 ^ n := by
  induction n with
  | zero => rfl
  | succ n ih =>
    simp [allMasks, List.length_append, List.length_map, ih, Nat.pow_succ, Nat.mul_two]

theorem mem_allMasks_length {n : Nat} {m : List Bool} (hm : m ∈ allMasks n) : m.length = n := by
  induction n generalizing m with
  | zero =>
    simp [allMasks] at hm
    subst hm
    rfl
  | succ n ih =>
    simp only [allMasks, List.mem_append, List.mem_map] at hm
    rcases hm with ⟨r, hr, rfl⟩ | ⟨r, hr, rfl⟩ <;> simp [ih hr]

theorem mem_allMasks_of_length {n : Nat} {m : List Bool} (hlen : m.length = n) : m ∈ allMasks n := by
  induction n generalizing m with
  | zero =>
    cases m with
    | nil => simp [allMasks]
    | cons _ _ => simp at hlen
  | succ n ih =>
    cases m with
    | nil => simp at hlen
    | cons b rest =>
      simp only [List.length_cons, Nat.succ.injEq] at hlen
      have hrest := ih hlen
      cases b with
      | true => exact List.mem_append_left _ (List.mem_map.mpr ⟨rest, hrest, rfl⟩)
      | false => exact List.mem_append_right _ (List.mem_map.mpr ⟨rest, hrest, rfl⟩)

private theorem nodup_map_cons (b : Bool) {l : List (List Bool)} (h : l.Nodup) :
    (l.map (b :: ·)).Nodup := by
  induction l with
  | nil => simp
  | cons x xs ih =>
    obtain ⟨hx, hxs⟩ := List.nodup_cons.mp h
    rw [List.map_cons, List.nodup_cons]
    refine ⟨?_, ih hxs⟩
    intro hmem
    simp only [List.mem_map] at hmem
    rcases hmem with ⟨y, hy, heq⟩
    have hyx : y = x := (List.cons.inj heq).2
    exact hx (hyx ▸ hy)

theorem nodup_allMasks (n : Nat) : (allMasks n).Nodup := by
  induction n with
  | zero => simp [allMasks]
  | succ n ih =>
    rw [allMasks, List.nodup_append]
    refine ⟨nodup_map_cons true ih, nodup_map_cons false ih, ?_⟩
    intro x hx y hy hxy
    simp only [List.mem_map] at hx hy
    rcases hx with ⟨rx, _, rfl⟩
    rcases hy with ⟨ry, _, rfl⟩
    simp at hxy

/-- Masks of length `n` distinct from `allKept n`. -/
def nonFullMasks (n : Nat) : List (List Bool) :=
  (allMasks n).filter (fun m => decide (m ≠ allKept n))

theorem length_filter_neq_of_nodup_mem {α : Type _} [DecidableEq α]
    (l : List α) (a : α) (hnodup : l.Nodup) (hmem : a ∈ l) :
    (l.filter (fun x => decide (x ≠ a))).length + 1 = l.length := by
  induction l with
  | nil => simp at hmem
  | cons x xs ih =>
    obtain ⟨hx_not_in, hxs_nodup⟩ := List.nodup_cons.mp hnodup
    by_cases hxa : x = a
    · subst hxa
      have hfilt : xs.filter (fun y => decide (y ≠ x)) = xs := by
        apply List.filter_eq_self.mpr
        intro y hy
        exact decide_eq_true (fun h => hx_not_in (h ▸ hy))
      have hdrop : (x :: xs).filter (fun y => decide (y ≠ x)) = xs := by
        rw [List.filter_cons_of_neg (by simp), hfilt]
      rw [hdrop, List.length_cons]
    · simp only [List.mem_cons] at hmem
      rcases hmem with rfl | hmem'
      · exact absurd rfl hxa
      · have hfilt : (x :: xs).filter (fun y => decide (y ≠ a)) =
            x :: xs.filter (fun y => decide (y ≠ a)) := by
          simp [hxa]
        rw [hfilt, List.length_cons, List.length_cons]
        have := ih hxs_nodup hmem'
        omega

theorem length_nonFullMasks (n : Nat) : (nonFullMasks n).length = 2 ^ n - 1 := by
  have hmem : allKept n ∈ allMasks n := mem_allMasks_of_length (allKept_length n)
  have hlen := length_filter_neq_of_nodup_mem (allMasks n) (allKept n) (nodup_allMasks n) hmem
  rw [length_allMasks] at hlen
  unfold nonFullMasks
  omega

theorem nodup_nonFullMasks (n : Nat) : (nonFullMasks n).Nodup :=
  (nodup_allMasks n).filter _

theorem length_filter_eq_le_one {α : Type _} [DecidableEq α]
    (l : List α) (q : α) (hnodup : l.Nodup) :
    (l.filter (fun x => decide (q = x))).length ≤ 1 := by
  induction l with
  | nil => simp
  | cons x xs ih =>
    obtain ⟨hx_not_in, hxs_nodup⟩ := List.nodup_cons.mp hnodup
    by_cases hqx : q = x
    · subst hqx
      have hfilt : xs.filter (fun y => decide (q = y)) = [] := by
        apply List.filter_eq_nil_iff.mpr
        intro y hy heq
        have hyq : q = y := of_decide_eq_true heq
        exact hx_not_in (hyq ▸ hy)
      simp [hfilt]
    · have hfilt : (x :: xs).filter (fun y => decide (q = y)) =
          xs.filter (fun y => decide (q = y)) := by
        rw [List.filter_cons_of_neg (by simp [hqx])]
      rw [hfilt]
      exact ih hxs_nodup

/-- Enumerate all length-`n` masks with exact count `k` of `false` (deleted) positions. -/
def delMasks : Nat → Nat → List (List Bool)
  | n, 0 => [List.replicate n true]
  | 0, _ + 1 => []
  | n + 1, k + 1 =>
    (delMasks n k).map (false :: ·) ++ (delMasks n (k + 1)).map (true :: ·)

theorem length_delMasks (n k : Nat) : (delMasks n k).length = binom n k := by
  induction n generalizing k with
  | zero =>
    cases k <;> simp [delMasks, binom]
  | succ n ih =>
    cases k with
    | zero => simp [delMasks, binom]
    | succ k' =>
      simp [delMasks, binom, List.length_append, List.length_map, ih k', ih (k' + 1)]

theorem mem_delMasks_iff {n k : Nat} {m : List Bool} :
    m ∈ delMasks n k ↔ m.length = n ∧ countFalse m = k := by
  induction n generalizing k m with
  | zero =>
    cases k with
    | zero =>
      simp only [delMasks, List.replicate_zero, List.mem_singleton]
      constructor
      · intro h; subst h; simp [countFalse]
      · rintro ⟨hlen, _⟩; exact List.eq_nil_of_length_eq_zero hlen
    | succ k' =>
      simp only [delMasks, List.not_mem_nil, false_iff, not_and]
      intro hlen hcnt
      have hm := List.eq_nil_of_length_eq_zero hlen
      subst hm
      simp [countFalse] at hcnt
  | succ n ih =>
    cases k with
    | zero =>
      simp only [delMasks, List.mem_singleton]
      constructor
      · intro h; subst h
        exact ⟨List.length_replicate, countFalse_allKept n⟩
      · rintro ⟨hlen, hcnt⟩
        exact hlen ▸ eq_allKept_of_countFalse_zero hcnt
    | succ k' =>
      simp only [delMasks, List.mem_append, List.mem_map]
      constructor
      · rintro (⟨r, hr, rfl⟩ | ⟨r, hr, rfl⟩)
        · obtain ⟨hl, hc⟩ := (ih (k := k') (m := r)).mp hr
          exact ⟨by simp [hl], by simp [countFalse, hc]⟩
        · obtain ⟨hl, hc⟩ := (ih (k := k' + 1) (m := r)).mp hr
          exact ⟨by simp [hl], by simp [countFalse, hc]⟩
      · rintro ⟨hlen, hcnt⟩
        cases m with
        | nil => simp at hlen
        | cons b rest =>
          simp only [List.length_cons, Nat.succ.injEq] at hlen
          cases b with
          | false =>
            simp only [countFalse, Nat.succ.injEq] at hcnt
            exact Or.inl ⟨rest, (ih (k := k') (m := rest)).mpr ⟨hlen, hcnt⟩, rfl⟩
          | true =>
            simp only [countFalse] at hcnt
            exact Or.inr ⟨rest, (ih (k := k' + 1) (m := rest)).mpr ⟨hlen, hcnt⟩, rfl⟩

theorem nodup_delMasks (n k : Nat) : (delMasks n k).Nodup := by
  induction n generalizing k with
  | zero =>
    cases k <;> simp [delMasks]
  | succ n ih =>
    cases k with
    | zero => simp [delMasks]
    | succ k' =>
      rw [delMasks, List.nodup_append]
      refine ⟨nodup_map_cons false (ih k'), nodup_map_cons true (ih (k' + 1)), ?_⟩
      intro x hx y hy hxy
      simp only [List.mem_map] at hx hy
      rcases hx with ⟨rx, _, rfl⟩
      rcases hy with ⟨ry, _, rfl⟩
      simp at hxy

/-- Linear additive cost of kept elements in a binary mask. -/
def maskCost : List Nat → List Bool → Nat
  | w :: ws, true :: bs => w + maskCost ws bs
  | _ :: ws, false :: bs => maskCost ws bs
  | _, _ => 0

theorem maskCost_le_allKept (weights : List Nat) (m : List Bool) :
    maskCost weights m ≤ maskCost weights (allKept weights.length) := by
  induction weights generalizing m with
  | nil => simp [maskCost]
  | cons w ws ih =>
    cases m with
    | nil =>
      simp only [allKept, List.length_cons, List.replicate_succ, maskCost]
      exact Nat.zero_le _
    | cons b bs =>
      have ih' := ih bs
      cases b <;> simp only [allKept, List.length_cons, List.replicate_succ, maskCost]
      · exact Nat.le_trans ih' (Nat.le_add_left _ _)
      · exact Nat.add_le_add_left ih' w

theorem maskCost_lt_allKept_of_pos_neq {weights : List Nat} {m : List Bool}
    (hpos : ∀ w ∈ weights, 0 < w)
    (hlen : m.length = weights.length)
    (hne : m ≠ allKept weights.length) :
    maskCost weights m < maskCost weights (allKept weights.length) := by
  induction weights generalizing m with
  | nil =>
    have hm := List.eq_nil_of_length_eq_zero hlen
    exact absurd hm hne
  | cons w ws ih =>
    cases m with
    | nil => simp at hlen
    | cons b bs =>
      have hw : 0 < w := hpos w (List.mem_cons_self ..)
      have hws : ∀ v ∈ ws, 0 < v := fun v hv => hpos v (List.mem_cons_of_mem w hv)
      simp only [List.length_cons, Nat.succ.injEq] at hlen
      cases b with
      | false =>
        simp only [allKept, List.length_cons, List.replicate_succ, maskCost]
        exact Nat.lt_of_le_of_lt (maskCost_le_allKept ws bs) (Nat.lt_add_of_pos_left hw)
      | true =>
        have hbne : bs ≠ allKept ws.length := by
          intro heq
          apply hne
          simpa [allKept, List.length_cons, List.replicate_succ] using congrArg (true :: ·) heq
        simp only [allKept, List.length_cons, List.replicate_succ, maskCost]
        exact Nat.add_lt_add_left (ih hws hlen hbne) w

theorem length_filter_add_not {α : Type _} (p : α → Bool) (l : List α) :
    (l.filter p).length + (l.filter (fun x => !p x)).length = l.length := by
  induction l with
  | nil => simp
  | cons x xs ih =>
    cases hx : p x <;> simp [hx] <;> omega

theorem filter_filter_comm {α : Type _} (p q : α → Bool) (l : List α) :
    (l.filter p).filter q = (l.filter q).filter p := by
  induction l with
  | nil => rfl
  | cons x xs ih =>
    cases hp : p x <;> cases hq : q x <;> simp [hp, hq, ih]

theorem length_filter_sublist_le {α : Type _} (p q : α → Bool) (l : List α) :
    ((l.filter q).filter p).length ≤ (l.filter p).length := by
  rw [filter_filter_comm]
  exact List.length_filter_le q (l.filter p)

/-- If each item in `cs` matches at most one element of `u`, and `cs.length < u.length`,
    there exists an uncovered element `x ∈ u` such that `dec c x = false` for all `c ∈ cs`. -/
theorem exists_uncovered_of_at_most_one {α γ : Type _}
    (dec : γ → α → Bool) (u : List α) (cs : List γ)
    (hatmost : ∀ c ∈ cs, (u.filter (dec c)).length ≤ 1)
    (hlt : cs.length < u.length) :
    ∃ x ∈ u, ∀ c ∈ cs, dec c x = false := by
  suffices h :
      ∀ (cs' : List γ) (u' : List α),
        (∀ c ∈ cs', (u'.filter (dec c)).length ≤ 1) →
        u'.length ≤ (u'.filter (fun x => !(cs'.any (dec · x)))).length + cs'.length by
    have hbound := h cs u hatmost
    have hpos : 0 < (u.filter (fun x => !(cs.any (dec · x)))).length := by omega
    cases hfilt : u.filter (fun x => !(cs.any (dec · x))) with
    | nil => simp [hfilt] at hpos
    | cons x _ =>
      have hmem : x ∈ u.filter (fun x => !(cs.any (dec · x))) := by simp [hfilt]
      obtain ⟨hx_u, hx_no⟩ := List.mem_filter.mp hmem
      refine ⟨x, hx_u, fun c hc => ?_⟩
      by_cases hdc : dec c x = true
      · exfalso
        have hany : cs.any (dec · x) = true := List.any_eq_true.mpr ⟨c, hc, hdc⟩
        simp [hany] at hx_no
      · cases hval : dec c x
        · rfl
        · exact absurd hval hdc
  intro cs'
  induction cs' with
  | nil =>
    intro u' _
    have hft : u'.filter (fun _ => true) = u' := List.filter_eq_self.mpr (fun _ _ => rfl)
    simp [hft]
  | cons c rest ih =>
    intro u' hu'
    have hc : (u'.filter (dec c)).length ≤ 1 := hu' c (List.mem_cons_self ..)
    let uNext := u'.filter (fun x => !dec c x)
    have hsplit : (u'.filter (dec c)).length + uNext.length = u'.length :=
      length_filter_add_not (dec c) u'
    have hnext : ∀ r ∈ rest, (uNext.filter (dec r)).length ≤ 1 := by
      intro r hr
      have hr0 := hu' r (List.mem_cons_of_mem c hr)
      exact Nat.le_trans (length_filter_sublist_le (dec r) (fun x => !dec c x) u') hr0
    have hih := ih uNext hnext
    have hfilter_eq :
        uNext.filter (fun x => !(rest.any (dec · x))) =
          u'.filter (fun x => !((c :: rest).any (dec · x))) := by
      clear hc hsplit hnext hih hu'
      induction u' with
      | nil => rfl
      | cons y ys ihy =>
        dsimp [uNext]
        cases hcy : dec c y <;> simp [List.filter_cons, hcy, List.any_cons, ihy]
    rw [hfilter_eq] at hih
    simp only [List.length_cons]
    omega

theorem nodup_map_inj {α β : Type _} (f : α → β) (hf : ∀ x y, f x = f y → x = y) :
    ∀ {l : List α}, l.Nodup → (l.map f).Nodup
  | [], _ => by simp
  | x :: xs, h => by
    obtain ⟨hxNot, hxsNodup⟩ := List.nodup_cons.mp h
    rw [List.map_cons, List.nodup_cons]
    refine ⟨?_, nodup_map_inj f hf hxsNodup⟩
    intro hmem
    simp only [List.mem_map] at hmem
    rcases hmem with ⟨y, hy, hxy⟩
    exact hxNot (hf y x hxy ▸ hy)

theorem length_filter_le_one_of_eq {α : Type _} (p : α → Bool) (l : List α)
    (hl : l.Nodup) (hallEq : ∀ x ∈ l.filter p, ∀ y ∈ l.filter p, x = y) :
    (l.filter p).length ≤ 1 := by
  have hfn : (l.filter p).Nodup := hl.filter p
  cases hf : l.filter p with
  | nil => simp
  | cons x xs =>
    cases xs with
    | nil => simp
    | cons y ys =>
      exfalso
      have hxy := hallEq x (by simp [hf]) y (by simp [hf])
      subst hxy
      rw [hf, List.nodup_cons] at hfn
      exact hfn.1 (List.mem_cons_self ..)

end MaskUtils
