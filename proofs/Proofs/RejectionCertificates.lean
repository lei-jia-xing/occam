import Proofs.MaskUtils

/-!
# Verified Signed Partial-Assignment Rejection Certificates & Benders Bounds

Formalizes `TODO.org` items under Query bounds and verified rejection certificates:
1. Signed partial assignment (`mustKeep` / `mustDelete` / `unpinned`), completion check
   (`matchesCert`), width (`certWidth`), fallback exact certificate (`exactCert`),
   and validity (`ValidCert`).
2. Sound reuse in 1-minimal singleton audit (`certAuditPass`).
3. Benders rejection count upper bound (`∑_{i=1}^w (2^i - 1) * binom n i`) and
   exhaustion optimality soundness.
4. Matching worst-case exponent `binom n w` in the one-certificate model via the
   `< w` deletions threshold predicate family.
-/

namespace RejectionCertificates

open MaskUtils

/-- Signed partial assignment on `n` edit positions:
    `some true` = must keep, `some false` = must delete, `none` = unpinned. -/
abbrev SignedCert := List (Option Bool)

/-- Check whether concrete binary mask `m` matches signed certificate `c`. -/
def matchesCert : SignedCert → List Bool → Bool
  | [], [] => true
  | none :: cs, _ :: ms => matchesCert cs ms
  | some b :: cs, m :: ms => (b == m) && matchesCert cs ms
  | _, _ => false

/-- Number of pinned (`some _`) positions in `c`. -/
def certWidth : SignedCert → Nat
  | [] => 0
  | none :: cs => certWidth cs
  | some _ :: cs => certWidth cs + 1

/-- Exact full-width fallback certificate matching only `m` itself. -/
def exactCert : List Bool → SignedCert :=
  List.map some

theorem matchesCert_exactCert_iff :
    ∀ {c m : List Bool}, c.length = m.length →
      (matchesCert (exactCert c) m = true ↔ c = m)
  | [], [], _ => by simp [exactCert, matchesCert]
  | a :: as, b :: bs, hlen => by
    have htl : as.length = bs.length := by simpa using hlen
    have ih := matchesCert_exactCert_iff htl
    dsimp only [exactCert] at ih ⊢
    simp only [List.map_cons, matchesCert, Bool.and_eq_true, beq_iff_eq]
    rw [ih]
    constructor
    · rintro ⟨rfl, rfl⟩; rfl
    · intro h; injection h with h1 h2; exact ⟨h1, h2⟩

theorem certWidth_exactCert (m : List Bool) : certWidth (exactCert m) = m.length := by
  induction m with
  | nil => rfl
  | cons _ xs ih =>
    dsimp only [exactCert] at ih ⊢
    simp [certWidth, ih]

/-- Soundness predicate: every length-`n` completion of `c` is rejected by `P`. -/
def ValidCert (n : Nat) (P : List Bool → Bool) (c : SignedCert) : Prop :=
  c.length = n ∧ ∀ m : List Bool, m.length = n → matchesCert c m = true → P m = false

theorem validCert_exactCert (P : List Bool → Bool) (m : List Bool) (hRej : P m = false) :
    ValidCert m.length P (exactCert m) := by
  refine ⟨by simp [exactCert], fun m' hmLen hMatch => ?_⟩
  have heq : m = m' := (matchesCert_exactCert_iff hmLen.symm).mp hMatch
  simpa [heq] using hRej

/-- The upper mask keeps every position kept by the lower mask. -/
def extendsKept : List Bool → List Bool → Prop
  | [], [] => True
  | a :: as, b :: bs => (a = true → b = true) ∧ extendsKept as bs
  | _, _ => False

/-- If the cheapest completion matches a certificate, any extension that
    escapes it must flip one of its pinned deletions. This justifies the
    optimizer branching only on those pins. -/
theorem escapes_matching_certificate_by_keeping_pin (c : SignedCert) (lower upper : List Bool)
    (hExtends : extendsKept lower upper)
    (hLower : matchesCert c lower = true) (hUpper : matchesCert c upper = false) :
    ∃ i : Nat, c[i]? = some (some false) ∧ lower[i]? = some false ∧ upper[i]? = some true := by
  induction c generalizing lower upper with
  | nil =>
    cases lower <;> cases upper <;> simp [extendsKept, matchesCert] at hExtends hLower hUpper
  | cons pin rest ih =>
    cases lower with
    | nil => simp [matchesCert] at hLower
    | cons a as =>
      cases upper with
      | nil => simp [extendsKept] at hExtends
      | cons b bs =>
        rcases hExtends with ⟨hHead, hTail⟩
        have liftPin (h : ∃ i : Nat, rest[i]? = some (some false) ∧
            as[i]? = some false ∧ bs[i]? = some true) :
            ∃ i : Nat, (pin :: rest)[i]? = some (some false) ∧
              (a :: as)[i]? = some false ∧ (b :: bs)[i]? = some true := by
          obtain ⟨i, hc, ha, hb⟩ := h
          exact ⟨i + 1, by simpa using hc, by simpa using ha, by simpa using hb⟩
        cases pin with
        | none => exact liftPin (ih as bs hTail hLower hUpper)
        | some pinned =>
          simp only [matchesCert, Bool.and_eq_true, beq_iff_eq] at hLower
          rcases hLower with ⟨rfl, hMatched⟩
          by_cases hEq : pinned = b
          · exact liftPin (ih as bs hTail hMatched (by simpa [matchesCert, hEq] using hUpper))
          · have ha : pinned = false := by cases pinned <;> simp_all
            have hb : b = true := by cases b <;> simp_all
            exact ⟨0, by simp [ha], by simp [ha], by simp [hb]⟩

/-! ## 1. Sound Reuse in Singleton Audit -/

/-- Delete unit at position `i` (`false` at `i`), keeping all other bits intact. -/
def delAt : List Bool → Nat → List Bool
  | [], _ => []
  | _ :: xs, 0 => false :: xs
  | x :: xs, i + 1 => x :: delAt xs i

theorem length_delAt (m : List Bool) (i : Nat) : (delAt m i).length = m.length := by
  induction m generalizing i with
  | nil => simp [delAt]
  | cons _ xs ih => cases i <;> simp [delAt, ih]

/-- Any valid certificate matching `delAt kept i` proves `P (delAt kept i) = false`. -/
theorem cert_skip_sound {P : List Bool → Bool} {certs : List SignedCert} {kept : List Bool} {i : Nat}
    (hvalid : ∀ c ∈ certs, ValidCert kept.length P c)
    (hskip : certs.any (fun c => matchesCert c (delAt kept i)) = true) :
    P (delAt kept i) = false := by
  obtain ⟨c, hcMem, hcMatch⟩ := List.any_eq_true.mp hskip
  exact (hvalid c hcMem).2 (delAt kept i) (length_delAt kept i) hcMatch

/-- Audit scan skipping any index ruled out by a stored rejection certificate. -/
def certAuditPassFrom (P : List Bool → Bool) (certs : List SignedCert) (kept : List Bool) :
    Nat → Option Nat
  | 0 => none
  | rem + 1 =>
    let idx := kept.length - (rem + 1)
    let cand := delAt kept idx
    if kept[idx]? == some true then
      if certs.any (fun c => matchesCert c cand) then
        certAuditPassFrom P certs kept rem
      else if P cand then
        some idx
      else
        certAuditPassFrom P certs kept rem
    else
      certAuditPassFrom P certs kept rem

/-- If certificate-pruned audit finds no accepted single deletion, every kept position
    fails oracle `P` (1-minimal). -/
theorem certAuditPassFrom_complete
    (P : List Bool → Bool) (certs : List SignedCert) (kept : List Bool)
    (hvalid : ∀ c ∈ certs, ValidCert kept.length P c)
    (rem : Nat) (hrem : rem ≤ kept.length)
    (hnone : certAuditPassFrom P certs kept rem = none) :
    ∀ idx : Nat, kept.length - rem ≤ idx → idx < kept.length →
      kept[idx]? = some true → P (delAt kept idx) = false := by
  induction rem with
  | zero =>
    intro idx hlo hhi _
    omega
  | succ r ih =>
    intro idx hlo hhi hkept
    let cur := kept.length - (r + 1)
    by_cases heq : idx = cur
    · dsimp only [cur] at heq hkept
      subst heq
      have hunfold :
          certAuditPassFrom P certs kept (r + 1) =
            (if certs.any (fun c => matchesCert c (delAt kept (kept.length - (r + 1)))) then
              certAuditPassFrom P certs kept r
            else if P (delAt kept (kept.length - (r + 1))) then
              some (kept.length - (r + 1))
            else
              certAuditPassFrom P certs kept r) := by
        rw [certAuditPassFrom]
        simp [beq_iff_eq.mpr hkept]
      rw [hunfold] at hnone
      by_cases hskip : certs.any (fun c => matchesCert c (delAt kept (kept.length - (r + 1)))) = true
      · exact cert_skip_sound hvalid hskip
      · simp [hskip] at hnone
        cases hP : P (delAt kept (kept.length - (r + 1))) with
        | false => rfl
        | true => simp [hP] at hnone
    · have hge : kept.length - r ≤ idx := by omega
      have hnext : certAuditPassFrom P certs kept r = none := by
        rw [certAuditPassFrom] at hnone
        split at hnone
        · split at hnone
          · exact hnone
          · split at hnone
            · simp at hnone
            · exact hnone
        · exact hnone
      exact ih (by omega) hnext idx hge hhi hkept

/-! ## 2. Benders Certificate Enumeration & Exact Upper Bound -/

/-- All width-`k` signed partial assignments over `n` positions. -/
def allCertsOfWidth : Nat → Nat → List SignedCert
  | n, 0 => [List.replicate n none]
  | 0, _ + 1 => []
  | n + 1, k + 1 =>
    (allCertsOfWidth n k).map (some true :: ·) ++
    (allCertsOfWidth n k).map (some false :: ·) ++
    (allCertsOfWidth n (k + 1)).map (none :: ·)

/-- Width-`k` certificates incompatible with a known accepted incumbent `best`. -/
def nonMatchingCerts : List Bool → Nat → List SignedCert
  | _, 0 => []
  | [], _ + 1 => []
  | b :: bs, k + 1 =>
    (allCertsOfWidth bs.length k).map (some (!b) :: ·) ++
    (nonMatchingCerts bs k).map (some b :: ·) ++
    (nonMatchingCerts bs (k + 1)).map (none :: ·)

theorem length_allCertsOfWidth (n k : Nat) :
    (allCertsOfWidth n k).length = 2 ^ k * binom n k := by
  induction n generalizing k with
  | zero =>
    cases k <;> simp [allCertsOfWidth, binom]
  | succ n ih =>
    cases k with
    | zero => simp [allCertsOfWidth, binom]
    | succ k' =>
      have hp : 2 ^ (k' + 1) = 2 * 2 ^ k' := by rw [Nat.pow_succ, Nat.mul_comm]
      simp only [allCertsOfWidth, binom, List.length_append, List.length_map,
        ih k', ih (k' + 1), hp, Nat.mul_add, Nat.two_mul, Nat.add_mul]

private theorem mem_allCerts_len_width {n k : Nat} {c : SignedCert}
    (hc : c ∈ allCertsOfWidth n k) : c.length = n ∧ certWidth c = k := by
  induction n generalizing k c with
  | zero =>
    cases k with
    | zero =>
      simp only [allCertsOfWidth, List.replicate_zero, List.mem_singleton] at hc
      subst hc
      simp [certWidth]
    | succ _ => simp [allCertsOfWidth] at hc
  | succ n ih =>
    cases k with
    | zero =>
      simp only [allCertsOfWidth, List.mem_singleton] at hc
      subst hc
      have hcw : ∀ m, certWidth (List.replicate m none) = 0 := by
        intro m; induction m with
        | zero => rfl
        | succ m ihm => simpa [List.replicate_succ, certWidth] using ihm
      exact ⟨List.length_replicate, hcw _⟩
    | succ k' =>
      simp only [allCertsOfWidth, List.mem_append, List.mem_map] at hc
      rcases hc with (⟨r, hr, rfl⟩ | ⟨r, hr, rfl⟩) | ⟨r, hr, rfl⟩
      · obtain ⟨hl, hw⟩ := ih hr; exact ⟨by simp [hl], by simp [certWidth, hw]⟩
      · obtain ⟨hl, hw⟩ := ih hr; exact ⟨by simp [hl], by simp [certWidth, hw]⟩
      · obtain ⟨hl, hw⟩ := ih hr; exact ⟨by simp [hl], by simp [certWidth, hw]⟩

private theorem mem_allCerts_of_len_width {n k : Nat} {c : SignedCert}
    (hlen : c.length = n) (hw : certWidth c = k) : c ∈ allCertsOfWidth n k := by
  induction n generalizing k c with
  | zero =>
    have hc := List.eq_nil_of_length_eq_zero hlen
    subst hc
    simp only [certWidth] at hw
    subst hw
    simp [allCertsOfWidth]
  | succ n ih =>
    cases c with
    | nil => simp at hlen
    | cons opt cs =>
      have htl : cs.length = n := by simpa using hlen
      cases k with
      | zero =>
        cases opt with
        | none =>
          simp only [certWidth] at hw
          have hmem := ih htl hw
          simp only [allCertsOfWidth, List.mem_singleton] at hmem ⊢
          simpa [List.replicate_succ] using congrArg (none :: ·) hmem
        | some _ => simp [certWidth] at hw
      | succ k' =>
        cases opt with
        | none =>
          simp only [certWidth] at hw
          exact List.mem_append_right _ (List.mem_map.mpr ⟨cs, ih htl hw, rfl⟩)
        | some b =>
          simp only [certWidth, Nat.succ.injEq] at hw
          cases b with
          | true =>
            exact List.mem_append_left _ (List.mem_append_left _ (List.mem_map.mpr ⟨cs, ih htl hw, rfl⟩))
          | false =>
            exact List.mem_append_left _ (List.mem_append_right _ (List.mem_map.mpr ⟨cs, ih htl hw, rfl⟩))

private theorem nodup_map_opt_cons (x : Option Bool) {l : List SignedCert} (h : l.Nodup) :
    (l.map (x :: ·)).Nodup := by
  induction l with
  | nil => simp
  | cons y ys ih =>
    obtain ⟨hy, hys⟩ := List.nodup_cons.mp h
    rw [List.map_cons, List.nodup_cons]
    refine ⟨?_, ih hys⟩
    intro hmem
    simp only [List.mem_map] at hmem
    rcases hmem with ⟨z, hz, heq⟩
    have hzy : z = y := (List.cons.inj heq).2
    exact hy (hzy ▸ hz)

theorem length_nonMatchingCerts (best : List Bool) (k : Nat) :
    (nonMatchingCerts best k).length = (2 ^ k - 1) * binom best.length k := by
  induction best generalizing k with
  | nil =>
    cases k <;> simp [nonMatchingCerts, binom]
  | cons b bs ih =>
    cases k with
    | zero => simp [nonMatchingCerts, binom]
    | succ k' =>
      simp only [nonMatchingCerts, List.length_append, List.length_map, List.length_cons,
        binom, length_allCertsOfWidth, ih k', ih (k' + 1)]
      have hpowOne : 1 ≤ 2 ^ k' := Nat.one_le_two_pow
      have hp : 2 ^ (k' + 1) = 2 * 2 ^ k' := by rw [Nat.pow_succ, Nat.mul_comm]
      rw [hp, Nat.mul_add (2 * 2 ^ k' - 1) (binom bs.length k') (binom bs.length (k' + 1)),
        Nat.sub_mul, Nat.sub_mul, Nat.sub_mul]
      have h1 : binom bs.length k' ≤ 2 ^ k' * binom bs.length k' := by
        simpa using Nat.mul_le_mul_right (binom bs.length k') hpowOne
      have h2 : binom bs.length (k' + 1) ≤ 2 * 2 ^ k' * binom bs.length (k' + 1) := by
        simpa using Nat.mul_le_mul_right (binom bs.length (k' + 1)) (by omega : 1 ≤ 2 * 2 ^ k')
      have h3 : binom bs.length k' ≤ 2 * 2 ^ k' * binom bs.length k' := by
        simpa using Nat.mul_le_mul_right (binom bs.length k') (by omega : 1 ≤ 2 * 2 ^ k')
      have hAssoc : 2 * 2 ^ k' * binom bs.length k' = 2 * (2 ^ k' * binom bs.length k') := by
        rw [Nat.mul_assoc]
      have hAssoc2 : 2 * 2 ^ k' * binom bs.length (k' + 1) = 2 * (2 ^ k' * binom bs.length (k' + 1)) := by
        rw [Nat.mul_assoc]
      omega

theorem mem_nonMatchingCerts_iff :
    ∀ {best : List Bool} {k : Nat} {c : SignedCert},
      c ∈ nonMatchingCerts best k ↔
        c.length = best.length ∧ certWidth c = k ∧ matchesCert c best = false
  | [], 0, c => by
    simp only [nonMatchingCerts, List.not_mem_nil, false_iff, not_and]
    intro hlen hw
    have hc := List.eq_nil_of_length_eq_zero hlen
    subst hc
    simp [matchesCert]
  | [], _ + 1, c => by
    simp only [nonMatchingCerts, List.not_mem_nil, false_iff, not_and]
    intro hlen hw
    have hc := List.eq_nil_of_length_eq_zero hlen
    subst hc
    simp [certWidth] at hw
  | b :: bs, 0, c => by
    simp only [nonMatchingCerts, List.not_mem_nil, false_iff, not_and]
    intro hlen hw
    have hnone : ∀ {cs : SignedCert} {ms : List Bool},
        cs.length = ms.length → certWidth cs = 0 → matchesCert cs ms = true := by
      intro cs ms hl hcw
      induction cs generalizing ms with
      | nil =>
        have hms := List.eq_nil_of_length_eq_zero hl.symm
        subst hms
        rfl
      | cons opt rest ihc =>
        cases ms with
        | nil => simp at hl
        | cons _ mtl =>
          cases opt with
          | none =>
            simp only [certWidth] at hcw
            exact ihc (by simpa using hl) hcw
          | some _ => simp [certWidth] at hcw
    exact fun hF => by simp [hnone hlen hw] at hF
  | b :: bs, k' + 1, c => by
    simp only [nonMatchingCerts, List.mem_append, List.mem_map]
    constructor
    · rintro ((⟨r, hr, rfl⟩ | ⟨r, hr, rfl⟩) | ⟨r, hr, rfl⟩)
      · obtain ⟨hl, hw⟩ := mem_allCerts_len_width hr
        refine ⟨by simp [hl], by simp [certWidth, hw], ?_⟩
        cases b <;> simp [matchesCert]
      · obtain ⟨hl, hw, hm⟩ := mem_nonMatchingCerts_iff.mp hr
        refine ⟨by simp [hl], by simp [certWidth, hw], ?_⟩
        cases b <;> simp [matchesCert, hm]
      · obtain ⟨hl, hw, hm⟩ := mem_nonMatchingCerts_iff.mp hr
        refine ⟨by simp [hl], by simp [certWidth, hw], ?_⟩
        simp [matchesCert, hm]
    · rintro ⟨hlen, hw, hm⟩
      cases c with
      | nil => simp at hlen
      | cons opt rest =>
        have htl : rest.length = bs.length := by simpa using hlen
        cases opt with
        | none =>
          simp only [certWidth] at hw
          simp only [matchesCert] at hm
          exact Or.inr ⟨rest, mem_nonMatchingCerts_iff.mpr ⟨htl, hw, hm⟩, rfl⟩
        | some v =>
          simp only [certWidth, Nat.succ.injEq] at hw
          by_cases hvb : v = b
          · subst hvb
            simp only [matchesCert, beq_self_eq_true, Bool.true_and] at hm
            exact Or.inl (Or.inr ⟨rest, mem_nonMatchingCerts_iff.mpr ⟨htl, hw, hm⟩, rfl⟩)
          · have hnot : v = !b := by revert hvb; cases v <;> cases b <;> decide
            subst hnot
            exact Or.inl (Or.inl ⟨rest, mem_allCerts_of_len_width htl hw, rfl⟩)

theorem nodup_nonMatchingCerts (best : List Bool) (k : Nat) :
    (nonMatchingCerts best k).Nodup := by
  induction best generalizing k with
  | nil => cases k <;> simp [nonMatchingCerts]
  | cons b bs ih =>
    cases k with
    | zero => simp [nonMatchingCerts]
    | succ k' =>
      have hallNodup : ∀ n m, (allCertsOfWidth n m).Nodup := by
        intro n m
        induction n generalizing m with
        | zero => cases m <;> simp [allCertsOfWidth]
        | succ n' ihn =>
          cases m with
          | zero => simp [allCertsOfWidth]
          | succ m' =>
            rw [allCertsOfWidth, List.nodup_append, List.nodup_append]
            refine ⟨⟨nodup_map_opt_cons _ (ihn m'), nodup_map_opt_cons _ (ihn m'), ?_⟩,
              nodup_map_opt_cons _ (ihn (m' + 1)), ?_⟩
            · intro x hx y hy hxy
              simp only [List.mem_map] at hx hy
              rcases hx with ⟨_, _, rfl⟩
              rcases hy with ⟨_, _, rfl⟩
              simp at hxy
            · intro x hx y hy hxy
              simp only [List.mem_append, List.mem_map] at hx hy
              rcases hx with (⟨_, _, rfl⟩ | ⟨_, _, rfl⟩) <;> rcases hy with ⟨_, _, rfl⟩ <;> simp at hxy
      rw [nonMatchingCerts, List.nodup_append, List.nodup_append]
      refine ⟨⟨nodup_map_opt_cons _ (hallNodup bs.length k'), nodup_map_opt_cons _ (ih k'), ?_⟩,
        nodup_map_opt_cons _ (ih (k' + 1)), ?_⟩
      · intro x hx y hy hxy
        simp only [List.mem_map] at hx hy
        rcases hx with ⟨_, _, rfl⟩
        rcases hy with ⟨_, _, rfl⟩
        simp only [List.cons.injEq, Option.some.injEq] at hxy
        cases b <;> simp at hxy
      · intro x hx y hy hxy
        simp only [List.mem_append, List.mem_map] at hx hy
        rcases hx with (⟨_, _, rfl⟩ | ⟨_, _, rfl⟩) <;> rcases hy with ⟨_, _, rfl⟩ <;> simp at hxy

/-- Sum of `(2^i - 1) * binom n i` for `i = 1 .. w`. -/
def bendersUpperBound (n : Nat) : Nat → Nat
  | 0 => 0
  | w + 1 => bendersUpperBound n w + (2 ^ (w + 1) - 1) * binom n (w + 1)

/-- Pool of all width `1 .. w` certificates that forbid at least one pattern absent from `best`. -/
def bendersCertPool (best : List Bool) : Nat → List SignedCert
  | 0 => []
  | w + 1 => bendersCertPool best w ++ nonMatchingCerts best (w + 1)

theorem length_bendersCertPool (best : List Bool) (w : Nat) :
    (bendersCertPool best w).length = bendersUpperBound best.length w := by
  induction w with
  | zero => rfl
  | succ w ih =>
    simp [bendersCertPool, bendersUpperBound, List.length_append, ih, length_nonMatchingCerts]

private theorem nodup_length_le_of_subset {α : Type _} [DecidableEq α] :
    ∀ {l u : List α}, l.Nodup → (∀ x ∈ l, x ∈ u) → l.length ≤ u.length
  | [], _, _, _ => Nat.zero_le _
  | x :: xs, u, hnodup, hsub => by
    obtain ⟨hxNotIn, hxsNodup⟩ := List.nodup_cons.mp hnodup
    have hxu : x ∈ u := hsub x (List.mem_cons_self ..)
    have hsubErase : ∀ y ∈ xs, y ∈ u.erase x := by
      intro y hy
      have hne : y ≠ x := fun heq => hxNotIn (heq ▸ hy)
      exact List.mem_erase_of_ne hne |>.mpr (hsub y (List.mem_cons_of_mem x hy))
    have ih := nodup_length_le_of_subset hxsNodup hsubErase
    have hEraseLen : (u.erase x).length = u.length - 1 :=
      List.length_erase_of_mem hxu
    have hPos : 0 < u.length := List.length_pos_of_mem hxu
    simp only [List.length_cons]
    omega

/-- In Benders search with an accepted incumbent `best`, bounded width `≤ w`,
    and distinct learned certificates (each ruling out at least its own failed probe),
    the total number of rejections is at most `∑_{i=1}^w (2^i - 1) * binom n i`. -/
theorem benders_rejection_upper_bound
    (P : List Bool → Bool) (best : List Bool) (hBest : P best = true)
    (w : Nat) (learned : List SignedCert)
    (hnodup : learned.Nodup)
    (hcerts : ∀ c ∈ learned,
      ValidCert best.length P c ∧ 1 ≤ certWidth c ∧ certWidth c ≤ w) :
    learned.length ≤ bendersUpperBound best.length w := by
  rw [← length_bendersCertPool best w]
  apply nodup_length_le_of_subset hnodup
  intro c hc
  obtain ⟨hval, hposW, hleW⟩ := hcerts c hc
  have hmFalse : matchesCert c best = false := by
    cases hm : matchesCert c best
    · rfl
    · have hcontra := hval.2 best rfl hm
      rw [hBest] at hcontra
      simp at hcontra
  have hmemPool : ∀ m, 1 ≤ certWidth c → certWidth c ≤ m → c ∈ bendersCertPool best m := by
    intro m hw1 hwm
    induction m with
    | zero => omega
    | succ m' ih =>
      by_cases heq : certWidth c = m' + 1
      · exact List.mem_append_right _ (mem_nonMatchingCerts_iff.mpr ⟨hval.1, heq, hmFalse⟩)
      · exact List.mem_append_left _ (ih (by omega))
  exact hmemPool w hposW hleW

/-- A certificate covering a probe chosen outside the learned exclusions is fresh. -/
theorem benders_fresh_certificate {learned : List SignedCert} {probe : List Bool} {cert : SignedCert}
    (hunexcluded : learned.any (fun c => matchesCert c probe) = false)
    (hmatch : matchesCert cert probe = true) : cert ∉ learned := by
  intro hmem
  have hcovered : learned.any (fun c => matchesCert c probe) = true :=
    List.any_eq_true.mpr ⟨cert, hmem, hmatch⟩
  simp [hunexcluded] at hcovered

/-- If the cheapest unexcluded improving candidate is accepted, no cheaper
    accepted candidate exists in the fixed edit domain. -/
theorem benders_cheapest_accepted_optimal
    (P : List Bool → Bool) (weights : List Nat) (incumbent candidate : List Bool)
    (learned : List SignedCert)
    (hvalid : ∀ c ∈ learned, ValidCert weights.length P c)
    (hlen : candidate.length = weights.length) (haccepted : P candidate = true)
    (himproves : maskCost weights candidate < maskCost weights incumbent)
    (hcheapest : ∀ m : List Bool, m.length = weights.length →
      learned.any (fun c => matchesCert c m) = false → maskCost weights m < maskCost weights incumbent →
      maskCost weights candidate ≤ maskCost weights m) :
    candidate.length = weights.length ∧ P candidate = true ∧
      ∀ m : List Bool, m.length = weights.length → P m = true →
        maskCost weights candidate ≤ maskCost weights m := by
  refine ⟨hlen, haccepted, ?_⟩
  intro m hmLen hmAcc
  by_cases himproving : maskCost weights m < maskCost weights incumbent
  · refine hcheapest m hmLen ?_ himproving
    cases hcovered : learned.any (fun c => matchesCert c m)
    · rfl
    · obtain ⟨c, hc, hmatch⟩ := List.any_eq_true.mp hcovered
      have hrejected := (hvalid c hc).2 m hmLen hmatch
      simp [hmAcc] at hrejected
  · omega

/-- If `learned` contains only valid certificates and no valid unexcluded candidate
    exists strictly below `maskCost weights best`, `best` is globally optimal. -/
theorem benders_exhaustion_optimal
    (P : List Bool → Bool) (weights : List Nat) (best : List Bool)
    (learned : List SignedCert)
    (hvalid : ∀ c ∈ learned, ValidCert weights.length P c)
    (_hbestLen : best.length = weights.length)
    (_hbestAcc : P best = true)
    (hexhausted : ∀ m : List Bool, m.length = weights.length →
      maskCost weights m < maskCost weights best →
      learned.any (fun c => matchesCert c m) = true) :
    ∀ m : List Bool, m.length = weights.length → P m = true →
      maskCost weights best ≤ maskCost weights m := by
  intro m hmLen hmAcc
  by_cases hlt : maskCost weights m < maskCost weights best
  · obtain ⟨c, hcMem, hcMatch⟩ := List.any_eq_true.mp (hexhausted m hmLen hlt)
    have hcontra := (hvalid c hcMem).2 m hmLen hcMatch
    rw [hmAcc] at hcontra
    simp at hcontra
  · exact Nat.le_of_not_lt hlt

/-! ## 3. Matching Worst-Case Exponent `binom n w` -/

/-- Predicate accepting exactly when strictly fewer than `w` units are deleted. -/
def ltWDeleted (w : Nat) (m : List Bool) : Bool :=
  decide (countFalse m < w)

/-- Width-`w` `mustDelete` certificates: only `some false` or `none` entries. -/
def isDelOnlyCert : SignedCert → Bool
  | [] => true
  | some false :: cs => isDelOnlyCert cs
  | some true :: _ => false
  | none :: cs => isDelOnlyCert cs

private def delCertMask : SignedCert → List Bool
  | [] => []
  | some false :: cs => false :: delCertMask cs
  | _ :: cs => true :: delCertMask cs

private theorem delOnlyCert_le_countFalse :
    ∀ {s : SignedCert} {m : List Bool},
      s.length = m.length →
      isDelOnlyCert s = true →
      matchesCert s m = true →
      certWidth s ≤ countFalse m
  | [], [], _, _, _ => Nat.zero_le 0
  | opt :: opts, b :: ms, hlen, hdel, hmatch => by
    have htl : opts.length = ms.length := by simpa using hlen
    cases opt with
    | none =>
      simp only [isDelOnlyCert] at hdel
      simp only [certWidth]
      simp only [matchesCert] at hmatch
      have ih := delOnlyCert_le_countFalse htl hdel hmatch
      cases b <;> simp only [countFalse] <;> omega
    | some v =>
      cases v with
      | true => simp [isDelOnlyCert] at hdel
      | false =>
        simp only [isDelOnlyCert] at hdel
        simp only [certWidth]
        simp only [matchesCert, Bool.and_eq_true, beq_iff_eq] at hmatch
        obtain ⟨hb, hm⟩ := hmatch
        subst hb
        have ih := delOnlyCert_le_countFalse htl hdel hm
        simp only [countFalse]
        omega
  | _ :: _, [], hlen, _, _ => False.elim (by simp at hlen)
  | [], _ :: _, hlen, _, _ => False.elim (by simp at hlen)

private theorem delOnlyCert_eq_delCertMask :
    ∀ {s : SignedCert} {m : List Bool},
      s.length = m.length →
      isDelOnlyCert s = true →
      matchesCert s m = true →
      countFalse m = certWidth s →
      m = delCertMask s
  | [], [], _, _, _, _ => rfl
  | opt :: opts, b :: ms, hlen, hdel, hmatch, hcnt => by
    have htl : opts.length = ms.length := by simpa using hlen
    cases opt with
    | none =>
      simp only [isDelOnlyCert] at hdel
      simp only [certWidth] at hcnt
      simp only [matchesCert] at hmatch
      have hle := delOnlyCert_le_countFalse htl hdel hmatch
      cases b with
      | false =>
        simp only [countFalse] at hcnt
        omega
      | true =>
        simp only [countFalse] at hcnt
        have ih := delOnlyCert_eq_delCertMask htl hdel hmatch hcnt
        simpa [delCertMask] using congrArg (true :: ·) ih
    | some v =>
      cases v with
      | true => simp [isDelOnlyCert] at hdel
      | false =>
        simp only [isDelOnlyCert] at hdel
        simp only [certWidth] at hcnt
        simp only [matchesCert, Bool.and_eq_true, beq_iff_eq] at hmatch
        obtain ⟨hb, hm⟩ := hmatch
        subst hb
        simp only [countFalse, Nat.succ.injEq] at hcnt
        have ih := delOnlyCert_eq_delCertMask htl hdel hm hcnt
        simpa [delCertMask] using congrArg (false :: ·) ih
  | _ :: _, [], hlen, _, _, _ => False.elim (by simp at hlen)
  | [], _ :: _, hlen, _, _, _ => False.elim (by simp at hlen)

private theorem delOnlyCert_matches_at_most_one_boundary (n w : Nat) (c : SignedCert)
    (hlen : c.length = n) (hdel : isDelOnlyCert c = true) (hw : certWidth c = w) :
    ((delMasks n w).filter (matchesCert c)).length ≤ 1 := by
  have hallEq : ∀ m ∈ (delMasks n w).filter (matchesCert c), m = delCertMask c := by
    intro m hm
    obtain ⟨hmDel, hmMatch⟩ := List.mem_filter.mp hm
    obtain ⟨hmLen, hmCnt⟩ := mem_delMasks_iff.mp hmDel
    exact delOnlyCert_eq_delCertMask (hlen.trans hmLen.symm) hdel hmMatch (hmCnt.trans hw.symm)
  have hnodup : ((delMasks n w).filter (matchesCert c)).Nodup :=
    (nodup_delMasks n w).filter _
  cases hfilt : (delMasks n w).filter (matchesCert c) with
  | nil => simp
  | cons x xs =>
    cases xs with
    | nil => simp
    | cons y ys =>
      exfalso
      have hx : x = delCertMask c := hallEq x (by simp [hfilt])
      have hy : y = delCertMask c := hallEq y (by simp [hfilt])
      have hxy : x = y := hx.trans hy.symm
      subst hxy
      rw [hfilt, List.nodup_cons] at hnodup
      exact hnodup.1 (List.mem_cons_self ..)

theorem maskCost_ones_add_countFalse :
    ∀ (m : List Bool), maskCost (List.replicate m.length 1) m + countFalse m = m.length
  | [] => rfl
  | true :: xs => by
    have ih := maskCost_ones_add_countFalse xs
    simp only [List.length_cons, List.replicate_succ, maskCost, countFalse]
    omega
  | false :: xs => by
    have ih := maskCost_ones_add_countFalse xs
    simp only [List.length_cons, List.replicate_succ, maskCost, countFalse]
    omega

/-- Matching worst-case exponent `binom n w` in the one-certificate model:
    for `ltWDeleted w`, any transcript emitting fewer than `binom n w` width-`w`
    `mustDelete`-only certificates leaves a boundary candidate `m*` (`countFalse m* = w`)
    unruled-out and unqueried, so an alternate predicate `P'` accepting `m*` agrees on
    every certificate validity and every covered query while strictly beating all `< w` deletions. -/
theorem one_cert_worst_case_exponent_lower_bound
    (n w : Nat) (learned : List SignedCert) (queries : List (List Bool))
    (hcerts : ∀ c ∈ learned,
      c.length = n ∧ isDelOnlyCert c = true ∧ certWidth c = w)
    (hcovered : ∀ q ∈ queries, ltWDeleted w q = false →
      ∃ c ∈ learned, matchesCert c q = true)
    (hlt : learned.length < binom n w) :
    ∃ mStar : List Bool,
      mStar.length = n ∧
      countFalse mStar = w ∧
      mStar ∉ queries ∧
      (∀ c ∈ learned, matchesCert c mStar = false) ∧
      (let P' := fun m => ltWDeleted w m || decide (m = mStar)
       (∀ c ∈ learned, ValidCert n P' c) ∧
       (∀ q ∈ queries, P' q = ltWDeleted w q) ∧
       P' mStar = true ∧
       (∀ m : List Bool, m.length = n → ltWDeleted w m = true →
         maskCost (List.replicate n 1) mStar < maskCost (List.replicate n 1) m)) := by
  have hatmost : ∀ c ∈ learned, ((delMasks n w).filter (matchesCert c)).length ≤ 1 := by
    intro c hc
    obtain ⟨hlen, hdel, hw⟩ := hcerts c hc
    exact delOnlyCert_matches_at_most_one_boundary n w c hlen hdel hw
  have hlt' : learned.length < (delMasks n w).length := by
    rw [length_delMasks]
    exact hlt
  obtain ⟨mStar, hmMem, hmUncov⟩ :=
    exists_uncovered_of_at_most_one matchesCert (delMasks n w) learned hatmost hlt'
  obtain ⟨hmLen, hmCnt⟩ := mem_delMasks_iff.mp hmMem
  have hmRej : ltWDeleted w mStar = false := by
    simp [ltWDeleted, hmCnt]
  have hmNotQueried : mStar ∉ queries := by
    intro hqMem
    obtain ⟨c, hcMem, hcMatch⟩ := hcovered mStar hqMem hmRej
    have hF := hmUncov c hcMem
    rw [hcMatch] at hF
    simp at hF
  refine ⟨mStar, hmLen, hmCnt, hmNotQueried, hmUncov, ?_⟩
  dsimp only
  refine ⟨?_, ?_, by simp, ?_⟩
  · intro c hc
    obtain ⟨hclen, hcdel, hcw⟩ := hcerts c hc
    refine ⟨hclen, fun m hmLen' hmMatch => ?_⟩
    have hmNotStar : m ≠ mStar := by
      intro heq
      subst heq
      have hF := hmUncov c hc
      rw [hmMatch] at hF
      simp at hF
    have hwLe : w ≤ countFalse m := by
      rw [← hcw]
      exact delOnlyCert_le_countFalse (hclen.trans hmLen'.symm) hcdel hmMatch
    have hmRejBase : ltWDeleted w m = false := by
      simp only [ltWDeleted, decide_eq_false_iff_not]
      omega
    simp [hmRejBase, hmNotStar]
  · intro q hq
    have hne : q ≠ mStar := fun heq => hmNotQueried (heq ▸ hq)
    simp [hne]
  · intro m hmLen' hmAcc
    simp only [ltWDeleted, decide_eq_true_eq] at hmAcc
    have hStarSum := maskCost_ones_add_countFalse mStar
    have hmSum := maskCost_ones_add_countFalse m
    rw [hmLen] at hStarSum
    rw [hmLen'] at hmSum
    omega

end RejectionCertificates
