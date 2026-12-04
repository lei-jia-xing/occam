import Proofs.RejectionCertificates

/-!
# Exact statement-deletion search

A region pins retained and deleted statements and leaves the other statements
undecided. This models the ordered frontier in `Occam.Reducer.Exact` using the
same fixed-length masks and additive costs as the oracle lower bound.
-/

namespace ExactSearch

open MaskUtils RejectionCertificates

abbrev Region := List (Option Bool)

def cheapest : Region → List Bool
  | [] => []
  | pin :: rest => pin.getD false :: cheapest rest

@[simp] theorem cheapest_length (region : Region) : (cheapest region).length = region.length := by
  induction region with
  | nil => rfl
  | cons pin rest ih => simp [cheapest, ih]

def regionCost (weights : List Nat) (region : Region) : Nat :=
  maskCost weights (cheapest region)

def covers (frontier : List Region) (mask : List Bool) : Prop :=
  ∃ region ∈ frontier, matchesCert region mask = true

/-- Partition by the first undecided deletion pin of the certificate that the
completion keeps. Earlier such pins are forced deleted in later branches. -/
def split : Region → SignedCert → List Region
  | none :: region, some false :: cert =>
      (some true :: region) :: (split region cert).map (some false :: ·)
  | pin :: region, _ :: cert => (split region cert).map (pin :: ·)
  | _, _ => []

theorem cheapest_matches (region : Region) :
    matchesCert region (cheapest region) = true := by
  induction region with
  | nil => rfl
  | cons pin rest ih => cases pin <;> simp [cheapest, matchesCert, ih]

private theorem retains_cheapest {region : Region} {mask : List Bool}
    (matched : matchesCert region mask = true) : extendsKept (cheapest region) mask := by
  induction region generalizing mask with
  | nil => cases mask <;> simp_all [matchesCert, cheapest, extendsKept]
  | cons pin rest ih =>
      cases mask with
      | nil => simp [matchesCert] at matched
      | cons bit tail =>
          cases pin with
          | none => simpa [cheapest, extendsKept] using ih matched
          | some fixed =>
              simp only [matchesCert, Bool.and_eq_true, beq_iff_eq] at matched
              exact ⟨by simp [matched.1], ih matched.2⟩

private theorem cost_monotone (weights : List Nat) {a b : List Bool}
    (extended : extendsKept a b) : maskCost weights a ≤ maskCost weights b := by
  induction weights generalizing a b with
  | nil => simp [maskCost]
  | cons weight rest ih =>
      cases a with
      | nil => exact Nat.zero_le _
      | cons first left =>
          cases b with
          | nil => simp [extendsKept] at extended
          | cons second right =>
              obtain ⟨head, tailExtends⟩ := extended
              have tail := ih tailExtends
              cases first <;> cases second
              · exact tail
              · exact Nat.le_trans tail (Nat.le_add_left _ _)
              · simp at head
              · exact Nat.add_le_add_left tail weight

/-- The cheapest completion is attainable and bounds the cost of every
completion, regardless of the oracle's behavior. -/
theorem region_bound (weights : List Nat) {region : Region} {mask : List Bool}
    (matched : matchesCert region mask = true) : regionCost weights region ≤ maskCost weights mask :=
  cost_monotone weights (retains_cheapest matched)

/-- Original extents are disjoint byte slices. A retained slice contributes
its full length, and the preamble makes the same contribution to every mask. -/
def retainedBytes {Byte : Type} : List (List Byte) → List Bool → List Byte
  | bytes :: rest, true :: mask => bytes ++ retainedBytes rest mask
  | _ :: rest, false :: mask => retainedBytes rest mask
  | _, _ => []

theorem deletion_byte_cost {Byte : Type} (preamble : List Byte) (extents : List (List Byte))
    (mask : List Bool) :
    (preamble ++ retainedBytes extents mask).length =
      preamble.length + maskCost (extents.map List.length) mask := by
  suffices cost : (retainedBytes extents mask).length = maskCost (extents.map List.length) mask by
    simp [cost]
  induction extents generalizing mask with
  | nil => rfl
  | cons bytes rest ih =>
      cases mask with
      | nil => rfl
      | cons keep tail => cases keep <;> simp [retainedBytes, maskCost, ih]

def selectedExtents {α : Type} : List α → List Bool → List α
  | extent :: rest, true :: mask => extent :: selectedExtents rest mask
  | _ :: rest, false :: mask => selectedExtents rest mask
  | _, _ => []

private theorem selected_sublist (source : List α) (mask : List Bool) :
    (selectedExtents source mask).Sublist source := by
  induction source generalizing mask with
  | nil => simp [selectedExtents]
  | cons extent source ih =>
      cases mask with
      | nil => simp [selectedExtents]
      | cons keep rest =>
          cases keep with
          | false => exact (ih rest).cons extent
          | true => exact (ih rest).cons_cons extent

/-- Select the earliest occurrence of the next desired extent after each
selection. The chosen mask depends only on the sequence of retained extents. -/
def earliestExtentMask [DecidableEq α] : List α → List α → List Bool
  | [], _ => []
  | _ :: source, [] => false :: earliestExtentMask source []
  | extent :: source, desired :: rest =>
      if extent = desired then true :: earliestExtentMask source rest
      else false :: earliestExtentMask source (desired :: rest)

@[simp] theorem earliestExtentMask_length [DecidableEq α] (source target : List α) :
    (earliestExtentMask source target).length = source.length := by
  induction source generalizing target with
  | nil => rfl
  | cons extent source ih =>
      cases target with
      | nil => simp [earliestExtentMask, ih]
      | cons desired rest =>
          by_cases same : extent = desired <;> simp [earliestExtentMask, same, ih]

private theorem earliest_recovers [DecidableEq α] (source target : List α)
    (possible : target.Sublist source) :
    selectedExtents source (earliestExtentMask source target) = target := by
  induction source generalizing target with
  | nil => cases List.sublist_nil.mp possible; rfl
  | cons head source ih =>
      cases target with
      | nil => simp [earliestExtentMask, selectedExtents, ih [] (List.nil_sublist _)]
      | cons desired rest =>
          by_cases same : head = desired
          · subst desired
            simp [earliestExtentMask, selectedExtents, ih rest (List.Sublist.of_cons_cons possible)]
          · have next : (desired :: rest).Sublist source := by
              rcases List.sublist_cons_iff.mp possible with skipped | ⟨_, eq, _⟩
              · exact skipped
              · exact (same (List.cons.inj eq).1.symm).elim
            simp [earliestExtentMask, selectedExtents, same, ih _ next]

private theorem retained_flatten (extents : List (List Byte)) (mask : List Bool) :
    retainedBytes extents mask = (selectedExtents extents mask).flatten := by
  induction extents generalizing mask with
  | nil => rfl
  | cons extent extents ih =>
      cases mask with
      | nil => rfl
      | cons keep rest => cases keep <;> simp [retainedBytes, selectedExtents, ih]

/-- Earlier copies may be used even across deleted separators. This keeps the
rendered bytes, and thus the byte cost and deterministic oracle verdict. -/
theorem earliestExtentMask_preserves_bytes [DecidableEq Byte] (extents : List (List Byte))
    (mask : List Bool) :
    retainedBytes extents (earliestExtentMask extents (selectedExtents extents mask)) =
      retainedBytes extents mask := by
  simp only [retained_flatten, earliest_recovers _ _ (selected_sublist extents mask)]

private theorem retained_append (before after : List (List Byte)) (left right : List Bool)
    (aligned : before.length = left.length) :
    retainedBytes (before ++ after) (left ++ right) =
      retainedBytes before left ++ retainedBytes after right := by
  induction before generalizing left with
  | nil => cases left <;> simp_all [retainedBytes]
  | cons extent rest ih =>
      cases left with
      | nil => simp at aligned
      | cons keep mask => cases keep <;> simp_all [retainedBytes, List.append_assoc]

private theorem retained_identical (extent : List Byte) (mask : List Bool) :
    retainedBytes (List.replicate mask.length extent) mask =
      (List.replicate (mask.count true) extent).flatten := by
  induction mask with
  | nil => rfl
  | cons keep rest ih => cases keep <;> simp [retainedBytes, List.replicate_succ, ih]

def leftmostCopies (mask : List Bool) : List Bool :=
  List.replicate (mask.count true) true ++ List.replicate (mask.length - mask.count true) false

@[simp] theorem leftmostCopies_length (mask : List Bool) : (leftmostCopies mask).length = mask.length := by
  simpa [leftmostCopies] using Nat.add_sub_of_le (List.count_le_length (a := true) (l := mask))

@[simp] theorem leftmostCopies_count (mask : List Bool) : (leftmostCopies mask).count true = mask.count true := by
  have countFalse (n : Nat) : (List.replicate n false).count true = 0 := by
    induction n with
    | zero => rfl
    | succ n ih => simpa [List.replicate_succ] using ih
  simp [leftmostCopies, countFalse]

/-- Within a run, keeping a pin raises the minimum retained count, and
deleting it lowers the maximum. -/
theorem leftmostCopies_keeps (mask : List Bool) (ordinal : Nat) :
    (leftmostCopies mask)[ordinal]? = some true ↔ ordinal < mask.count true := by
  by_cases within : ordinal < mask.count true
  · simp [leftmostCopies, List.getElem?_append, within]
  · simp [leftmostCopies, List.getElem?_append, List.getElem?_replicate, within]

/-- In context, choosing the first kept-count copies of a byte-identical run
does not change the oracle input or the objective, including any trivia. -/
theorem leftmostCopies_preserve_bytes (before after : List (List Byte)) (extent : List Byte)
    (left run right : List Bool) (aligned : before.length = left.length) :
    retainedBytes (before ++ List.replicate run.length extent ++ after) (left ++ leftmostCopies run ++ right) =
      retainedBytes (before ++ List.replicate run.length extent ++ after) (left ++ run ++ right) := by
  simp only [List.append_assoc]
  rw [retained_append _ _ _ _ aligned, retained_append _ _ _ _ aligned]
  have length' : (List.replicate run.length extent).length = (leftmostCopies run).length := by simp
  rw [retained_append _ _ _ _ length', retained_append _ _ _ _ (List.length_replicate ..)]
  have same : retainedBytes (List.replicate run.length extent) (leftmostCopies run) =
      retainedBytes (List.replicate run.length extent) run := calc
    _ = retainedBytes (List.replicate (leftmostCopies run).length extent) (leftmostCopies run) := by simp
    _ = _ := by simp only [retained_identical, leftmostCopies_count]
  rw [same]

private theorem covers_cons_pin (pin : Option Bool) (regions : List Region)
    (bit : Bool) (mask : List Bool) :
    covers (regions.map (pin :: ·)) (bit :: mask) ↔
      pin.getD bit = bit ∧ covers regions mask := by
  simp only [covers, List.mem_map]
  cases pin with
  | none =>
      constructor
      · rintro ⟨_, ⟨region, mem, rfl⟩, matched⟩
        exact ⟨rfl, region, mem, matched⟩
      · rintro ⟨_, region, mem, matched⟩
        exact ⟨none :: region, ⟨region, mem, rfl⟩, matched⟩
  | some fixed =>
      constructor
      · rintro ⟨_, ⟨region, mem, rfl⟩, matched⟩
        simp only [matchesCert, Bool.and_eq_true, beq_iff_eq] at matched
        exact ⟨matched.1, region, mem, matched.2⟩
      · rintro ⟨h, region, mem, matched⟩
        have same : fixed = bit := h
        exact ⟨some fixed :: region, ⟨region, mem, rfl⟩, by simp [matchesCert, same, matched]⟩

@[simp] private theorem covers_cons_pin_empty (pin : Option Bool) (regions : List Region) :
    ¬ covers (regions.map (pin :: ·)) [] := by
  rintro ⟨_, mem, matched⟩
  obtain ⟨_, _, rfl⟩ := List.mem_map.mp mem
  cases pin <;> simp [matchesCert] at matched

private theorem covers_push (region : Region) (regions : List Region) (mask : List Bool) :
    covers (region :: regions) mask ↔ matchesCert region mask = true ∨ covers regions mask := by
  simp only [covers, List.mem_cons]
  constructor
  · rintro ⟨r, rfl | h, matched⟩
    · exact Or.inl matched
    · exact Or.inr ⟨r, h, matched⟩
  · rintro (matched | ⟨r, h, matched⟩)
    · exact ⟨region, Or.inl rfl, matched⟩
    · exact ⟨r, Or.inr h, matched⟩

/-- When a rejection certificate matches the cheapest completion, the
split covers exactly the original completions outside that certificate. -/
theorem split_covers (region : Region) (cert : SignedCert) (mask : List Bool)
    (atCheapest : matchesCert cert (cheapest region) = true) :
    covers (split region cert) mask ↔
      matchesCert region mask = true ∧ matchesCert cert mask = false := by
  induction region generalizing cert mask with
  | nil => cases cert <;> cases mask <;> simp_all [cheapest, split, covers, matchesCert]
  | cons pin region ih =>
      cases cert with
      | nil => simp [cheapest, matchesCert] at atCheapest
      | cons signed cert =>
          cases mask with
          | nil =>
              cases pin with
              | none =>
                  cases signed with
                  | none => simp [split, matchesCert]
                  | some bit => cases bit <;> simp [split, covers_push, matchesCert]
              | some fixed => cases signed <;> simp [split, matchesCert]
          | cons bit mask =>
              cases pin <;> cases signed <;> cases bit <;>
                simp_all [cheapest, split, matchesCert, covers_push, covers_cons_pin, and_assoc]
              all_goals grind

/-- A frontier represents every accepted result that beats the incumbent. -/
def coversBetter (oracle : List Bool → Bool) (weights : List Nat) (incumbent : List Bool)
    (frontier : List Region) : Prop :=
  ∀ mask, mask.length = weights.length → oracle mask = true →
    maskCost weights mask < maskCost weights incumbent → covers frontier mask

theorem root_covers (oracle : List Bool → Bool) (weights : List Nat) (incumbent : List Bool) :
    coversBetter oracle weights incumbent [List.replicate weights.length none] := by
  intro mask len _ _
  refine ⟨List.replicate weights.length none, by simp, ?_⟩
  have allMatch (m : List Bool) : matchesCert (List.replicate m.length none) m = true := by
    induction m with
    | nil => rfl
    | cons bit rest ih => simpa [List.replicate_succ, matchesCert] using ih
  simpa [len] using allMatch mask

def splitAndPrune (weights : List Nat) (upper : Nat) (region : Region) (cert : SignedCert)
    (rest : List Region) : List Region :=
  ((split region cert).filter (fun next => decide (regionCost weights next < upper))) ++ rest

/-- A sound rejection permits both the certificate split and pruning children
whose lower bound cannot improve the incumbent. -/
theorem rejection_preserves_coverage (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent : List Bool) (region : Region) (rest : List Region) (cert : SignedCert)
    (covered : coversBetter oracle weights incumbent (region :: rest))
    (sound : ValidCert weights.length oracle cert)
    (atCheapest : matchesCert cert (cheapest region) = true) :
    coversBetter oracle weights incumbent
      (splitAndPrune weights (maskCost weights incumbent) region cert rest) := by
  intro mask len accepted better
  rcases (covers_push region rest mask).mp (covered mask len accepted better) with matched | other
  · have escapes : matchesCert cert mask = false := by
      cases h : matchesCert cert mask
      · rfl
      · have rejected := sound.2 mask len h
        simp [accepted] at rejected
    obtain ⟨child, mem, inChild⟩ := (split_covers region cert mask atCheapest).mpr ⟨matched, escapes⟩
    have childBetter : regionCost weights child < maskCost weights incumbent :=
      Nat.lt_of_le_of_lt (region_bound weights inChild) better
    exact ⟨child, List.mem_append_left _ (List.mem_filter.mpr ⟨mem, by simp [childBetter]⟩), inChild⟩
  · obtain ⟨child, mem, inChild⟩ := other
    exact ⟨child, List.mem_append_right _ mem, inChild⟩

/-- A Boolean rejection supplies the exact mask as a certificate. It makes no
claim about any other mask. -/
theorem exact_rejection_preserves_coverage (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent : List Bool) (region : Region) (rest : List Region)
    (covered : coversBetter oracle weights incumbent (region :: rest))
    (lengthMatches : region.length = weights.length) (rejected : oracle (cheapest region) = false) :
    coversBetter oracle weights incumbent
      (splitAndPrune weights (maskCost weights incumbent) region (exactCert (cheapest region)) rest) := by
  have sameLength : (cheapest region).length = weights.length := by simpa [cheapest] using lengthMatches
  have sound := validCert_exactCert oracle (cheapest region) rejected
  exact rejection_preserves_coverage oracle weights incumbent region rest _ covered
    (sameLength ▸ sound) ((matchesCert_exactCert_iff rfl).2 rfl)

/-- Number of Boolean completions of a region. The frontier measure sums
these counts so the termination argument also applies across queue updates. -/
def regionMass : Region → Nat
  | [] => 1
  | none :: rest => regionMass rest + regionMass rest
  | some _ :: rest => regionMass rest

def frontierMass (frontier : List Region) : Nat := (frontier.map regionMass).sum

@[simp] theorem frontierMass_nil : frontierMass [] = 0 := rfl

@[simp] theorem frontierMass_cons (region : Region) (frontier : List Region) :
    frontierMass (region :: frontier) = regionMass region + frontierMass frontier := rfl

@[simp] theorem frontierMass_append (left right : List Region) :
    frontierMass (left ++ right) = frontierMass left + frontierMass right := by
  simp [frontierMass]

private theorem regionMass_pos (region : Region) : 0 < regionMass region := by
  induction region with
  | nil => decide
  | cons pin rest ih => cases pin <;> simp_all [regionMass] <;> omega

private theorem frontierMass_map_pin (pin : Option Bool) (frontier : List Region) :
    frontierMass (frontier.map (pin :: ·)) =
      if pin.isNone then frontierMass frontier + frontierMass frontier else frontierMass frontier := by
  induction frontier with
  | nil => cases pin <;> rfl
  | cons region rest ih =>
      cases pin <;> simp_all [regionMass] <;> omega

theorem split_mass_decreases (region : Region) (cert : SignedCert) :
    frontierMass (split region cert) < regionMass region := by
  induction region generalizing cert with
  | nil => cases cert <;> simp [split, regionMass]
  | cons pin region ih =>
      cases cert with
      | nil => simpa [split] using regionMass_pos (pin :: region)
      | cons signed cert =>
          have smaller := ih cert
          cases pin with
          | some bit => simpa [split, regionMass, frontierMass_map_pin] using smaller
          | none =>
              cases signed with
              | none => simp [split, regionMass, frontierMass_map_pin]; omega
              | some bit => cases bit <;> simp [split, regionMass, frontierMass_map_pin] <;> omega

private theorem frontierMass_filter_le (p : Region → Bool) (frontier : List Region) :
    frontierMass (frontier.filter p) ≤ frontierMass frontier := by
  induction frontier with
  | nil => exact Nat.le_refl _
  | cons region rest ih => cases h : p region <;> simp [h] <;> omega

/-- Every rejected trial strictly decreases the finite frontier measure, even
when it expands into several regions and some are discarded by cost. -/
theorem rejection_step_decreases (weights : List Nat) (upper : Nat) (region : Region)
    (cert : SignedCert) (rest : List Region) :
    frontierMass (splitAndPrune weights upper region cert rest) < frontierMass (region :: rest) := by
  have pruned := frontierMass_filter_le (fun next => decide (regionCost weights next < upper))
    (split region cert)
  simpa [splitAndPrune] using
    Nat.add_lt_add_right (Nat.lt_of_le_of_lt pruned (split_mass_decreases region cert)) (frontierMass rest)

theorem root_mass (n : Nat) : frontierMass [List.replicate n none] = 2 ^ n := by
  simp only [frontierMass_cons, frontierMass_nil, Nat.add_zero]
  induction n with
  | zero => rfl
  | succ n ih => simp [List.replicate_succ, regionMass, ih, Nat.pow_succ, Nat.mul_two]

/-- Reachable queues for the backend-independent search. Priority-queue order
changes only the order of regions. Rejected trials replace one region. -/
inductive SearchFrontier (oracle : List Bool → Bool) (weights : List Nat) (incumbent : List Bool) :
    List Region → Prop where
  | root : SearchFrontier oracle weights incumbent [List.replicate weights.length none]
  | reorder {before after : List Region} : SearchFrontier oracle weights incumbent before →
      before.Perm after → SearchFrontier oracle weights incumbent after
  | reject {region : Region} {rest : List Region} {cert : SignedCert} :
      SearchFrontier oracle weights incumbent (region :: rest) →
      ValidCert weights.length oracle cert → matchesCert cert (cheapest region) = true →
      SearchFrontier oracle weights incumbent
        (splitAndPrune weights (maskCost weights incumbent) region cert rest)

theorem search_frontier_covers {oracle : List Bool → Bool} {weights : List Nat}
    {incumbent : List Bool} {frontier : List Region}
    (path : SearchFrontier oracle weights incumbent frontier) :
    coversBetter oracle weights incumbent frontier := by
  induction path with
  | root => exact root_covers oracle weights incumbent
  | reorder _ perm ih =>
      intro mask len accepted better
      obtain ⟨region, mem, matched⟩ := ih mask len accepted better
      exact ⟨region, perm.mem_iff.mp mem, matched⟩
  | reject _ sound matchesMin ih =>
      exact rejection_preserves_coverage oracle weights incumbent _ _ _ ih sound matchesMin

/-- The minimum of the incumbent's cost and all queued region bounds. -/
def frontierBound (weights : List Nat) (upper : Nat) (frontier : List Region) : Nat :=
  frontier.foldr (fun region bound => min (regionCost weights region) bound) upper

theorem frontier_bound_le_upper (weights : List Nat) (upper : Nat) (frontier : List Region) :
    frontierBound weights upper frontier ≤ upper := by
  induction frontier with
  | nil => exact Nat.le_refl _
  | cons region rest ih =>
      exact Nat.le_trans (Nat.min_le_right _ _) ih

theorem frontier_bound_le_region (weights : List Nat) (upper : Nat) {frontier : List Region}
    {region : Region} (mem : region ∈ frontier) :
    frontierBound weights upper frontier ≤ regionCost weights region := by
  induction frontier with
  | nil => simp at mem
  | cons head rest ih =>
      rcases List.mem_cons.mp mem with rfl | mem
      · exact Nat.min_le_left _ _
      · exact Nat.le_trans (Nat.min_le_right _ _) (ih mem)

theorem le_frontier_bound (weights : List Nat) (upper : Nat) (frontier : List Region) (lower : Nat)
    (incBound : lower ≤ upper) (regionBounds : ∀ r ∈ frontier, lower ≤ regionCost weights r) :
    lower ≤ frontierBound weights upper frontier := by
  induction frontier with
  | nil => exact incBound
  | cons head rest ih =>
      exact Nat.le_min.mpr ⟨regionBounds head (by simp), ih (fun r mem => regionBounds r (by simp [mem]))⟩

theorem frontier_bound_lower (oracle : List Bool → Bool) (weights : List Nat) (incumbent : List Bool)
    (frontier : List Region) (covered : coversBetter oracle weights incumbent frontier)
    {mask : List Bool} (len : mask.length = weights.length) (accepted : oracle mask = true) :
    frontierBound weights (maskCost weights incumbent) frontier ≤ maskCost weights mask := by
  by_cases smaller : maskCost weights mask < maskCost weights incumbent
  · obtain ⟨region, mem, matched⟩ := covered mask len accepted smaller
    exact Nat.le_trans (frontier_bound_le_region weights _ mem) (region_bound weights matched)
  · exact Nat.le_trans (frontier_bound_le_upper weights _ frontier) (Nat.le_of_not_gt smaller)

/-- Every branch of a deferred split keeps its selected pin. Additional forced
edits can raise the branch cost, but the cheapest remaining pin bounds them all. -/
theorem deferred_pin_bound (parent next pin forced : Nat) (ordered : next ≤ pin)
    (keepsPin : pin ≤ forced) : parent + next ≤ parent + forced := by
  omega

/-- One queue entry can stand for several regions under a common lower bound. -/
def groupedFrontierBound (upper : Nat) (groups : List (Nat × List Region)) : Nat :=
  groups.foldr (fun group bound => min group.1 bound) upper

private theorem grouped_bound_le_upper (upper : Nat) (groups : List (Nat × List Region)) :
    groupedFrontierBound upper groups ≤ upper := by
  induction groups with
  | nil => exact Nat.le_refl _
  | cons head rest ih => exact Nat.le_trans (Nat.min_le_right _ _) ih

private theorem grouped_bound_le_group (upper : Nat) (groups : List (Nat × List Region))
    {group : Nat × List Region} (mem : group ∈ groups) :
    groupedFrontierBound upper groups ≤ group.1 := by
  induction groups with
  | nil => simp at mem
  | cons head rest ih =>
      rcases List.mem_cons.mp mem with rfl | mem
      · exact Nat.min_le_left _ _
      · exact Nat.le_trans (Nat.min_le_right _ _) (ih mem)

/-- Keeping a lower bound with each deferred family preserves the certificate
at interruption. An accepted candidate at this bound is globally optimal. -/
theorem grouped_frontier_bound_lower (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent : List Bool) (groups : List (Nat × List Region))
    (covered : coversBetter oracle weights incumbent (groups.flatMap Prod.snd))
    (admissible : ∀ group ∈ groups, ∀ region ∈ group.2, group.1 ≤ regionCost weights region)
    {mask : List Bool} (len : mask.length = weights.length) (accepted : oracle mask = true) :
    groupedFrontierBound (maskCost weights incumbent) groups ≤ maskCost weights mask := by
  by_cases smaller : maskCost weights mask < maskCost weights incumbent
  · obtain ⟨region, mem, matched⟩ := covered mask len accepted smaller
    obtain ⟨group, groupMem, inGroup⟩ := List.mem_flatMap.mp mem
    exact Nat.le_trans (grouped_bound_le_group _ _ groupMem)
      (Nat.le_trans (admissible group groupMem region inGroup) (region_bound weights matched))
  · exact Nat.le_trans (grouped_bound_le_upper _ _) (Nat.le_of_not_gt smaller)

/-- A feasible seed establishes existence of a global minimum on the finite
edit domain, even when oracle verdicts have no monotonicity. -/
theorem optimum_exists (oracle : List Bool → Bool) (weights : List Nat) {seed : List Bool}
    (seedLength : seed.length = weights.length) (seedAccepted : oracle seed = true) :
    ∃ optimal, optimal.length = weights.length ∧ oracle optimal = true ∧
      ∀ mask, mask.length = weights.length → oracle mask = true →
        maskCost weights optimal ≤ maskCost weights mask := by
  let accepted := (allMasks weights.length).filter oracle
  let costs := accepted.map (maskCost weights)
  have seedMem : seed ∈ accepted := List.mem_filter.mpr ⟨mem_allMasks_of_length seedLength, seedAccepted⟩
  have present : maskCost weights seed ∈ costs := List.mem_map.mpr ⟨seed, seedMem, rfl⟩
  cases found : costs.min? with
  | none =>
      rw [List.min?_eq_none_iff.mp found] at present
      simp at present
  | some best =>
      obtain ⟨bestMem, least⟩ := List.min?_eq_some_iff.mp found
      obtain ⟨optimal, optimalMem, rfl⟩ := List.mem_map.mp bestMem
      obtain ⟨inDomain, good⟩ := List.mem_filter.mp optimalMem
      refine ⟨optimal, mem_allMasks_length inDomain, good, ?_⟩
      intro mask len passes
      exact least _ (List.mem_map.mpr ⟨mask, List.mem_filter.mpr ⟨mem_allMasks_of_length len, passes⟩, rfl⟩)

/-- The queue and accepted incumbent certify a cost interval at interruption.
An uncompleted oracle call must leave its region in the frontier. -/
theorem incumbent_interval (oracle : List Bool → Bool) (weights : List Nat) (incumbent : List Bool)
    (frontier : List Region) {optimal : List Bool}
    (covered : coversBetter oracle weights incumbent frontier)
    (incLength : incumbent.length = weights.length) (incAccepted : oracle incumbent = true)
    (optLength : optimal.length = weights.length) (optAccepted : oracle optimal = true)
    (optimality : ∀ mask, mask.length = weights.length → oracle mask = true →
      maskCost weights optimal ≤ maskCost weights mask) :
    frontierBound weights (maskCost weights incumbent) frontier ≤ maskCost weights optimal ∧
      maskCost weights optimal ≤ maskCost weights incumbent :=
  ⟨frontier_bound_lower oracle weights incumbent frontier covered optLength optAccepted,
    optimality incumbent incLength incAccepted⟩

/-- An accepting cheapest completion of a minimum-bound region is globally
optimal, as is the incumbent when all bounds reach its cost. -/
theorem accepted_at_bound_optimal (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent candidate : List Bool) (frontier : List Region)
    (covered : coversBetter oracle weights incumbent frontier)
    (candidateLength : candidate.length = weights.length) (accepted : oracle candidate = true)
    (atBound : maskCost weights candidate = frontierBound weights (maskCost weights incumbent) frontier) :
    candidate.length = weights.length ∧ oracle candidate = true ∧
      ∀ mask, mask.length = weights.length → oracle mask = true →
        maskCost weights candidate ≤ maskCost weights mask := by
  refine ⟨candidateLength, accepted, ?_⟩
  intro mask len keeps
  rw [atBound]
  exact frontier_bound_lower oracle weights incumbent frontier covered len keeps

/-- The priority queue picks a cheapest region. A positive answer on its
cheapest completion proves the global minimum. -/
theorem minimum_region_accepted_optimal (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent : List Bool) (frontier : List Region) (region : Region)
    (covered : coversBetter oracle weights incumbent frontier) (mem : region ∈ frontier)
    (minimal : ∀ r ∈ frontier, regionCost weights region ≤ regionCost weights r)
    (improves : regionCost weights region ≤ maskCost weights incumbent)
    (lengthMatches : region.length = weights.length) (accepted : oracle (cheapest region) = true) :
    (cheapest region).length = weights.length ∧ oracle (cheapest region) = true ∧
      ∀ mask, mask.length = weights.length → oracle mask = true →
        regionCost weights region ≤ maskCost weights mask :=
  accepted_at_bound_optimal oracle weights incumbent (cheapest region) frontier covered
    (by simpa using lengthMatches) accepted
    (Nat.le_antisymm (le_frontier_bound weights _ frontier _ improves minimal)
      (frontier_bound_le_region weights _ mem))

/-- An empty queue, or a queue with no region bound below the incumbent, also
proves global optimality. -/
theorem frontier_exhaustion_optimal (oracle : List Bool → Bool) (weights : List Nat)
    (incumbent : List Bool) (frontier : List Region)
    (covered : coversBetter oracle weights incumbent frontier)
    (incLength : incumbent.length = weights.length) (incAccepted : oracle incumbent = true)
    (exhausted : ∀ r ∈ frontier, maskCost weights incumbent ≤ regionCost weights r) :
    incumbent.length = weights.length ∧ oracle incumbent = true ∧
      ∀ mask, mask.length = weights.length → oracle mask = true →
        maskCost weights incumbent ≤ maskCost weights mask :=
  accepted_at_bound_optimal oracle weights incumbent incumbent frontier covered incLength incAccepted
    (Nat.le_antisymm (le_frontier_bound weights _ frontier _ (Nat.le_refl _) exhausted)
      (frontier_bound_le_upper weights _ frontier))

/-- Mask optimality minimizes the bytes sent to the same oracle, including
the fixed preamble. Distinct masks may render identical bytes. -/
theorem byte_optimal_of_mask_optimal {Byte : Type} (oracle : List Byte → Bool)
    (preamble : List Byte) (extents : List (List Byte)) (chosen : List Bool)
    (optimal : ∀ mask, mask.length = extents.length →
      oracle (preamble ++ retainedBytes extents mask) = true →
        maskCost (extents.map List.length) chosen ≤ maskCost (extents.map List.length) mask) :
    ∀ mask, mask.length = extents.length → oracle (preamble ++ retainedBytes extents mask) = true →
      (preamble ++ retainedBytes extents chosen).length ≤ (preamble ++ retainedBytes extents mask).length := by
  intro mask len accepted
  simp only [deletion_byte_cost]
  exact Nat.add_le_add_left (optimal mask len accepted) preamble.length

end ExactSearch
