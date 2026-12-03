/-!
# Observation-preserving trace projection

A statement is a deterministic function of its declared reads. Its effect is
an ordered list of writes and oracle events. A final-state observation can be
expressed as a final reading statement. The model starts both executions in
the same state and keeps the original order of retained statements.

The checker uses recorded effects to replay a proposed deletion locally.
It compares values, so a retained read can get the same value from an
earlier writer. Deleted statements must have emitted no oracle events.
-/

namespace TraceProjection

universe u v w

variable {Key : Type u} {Value : Type v} {Event : Type w}

structure Effect (Key : Type u) (Value : Type v) (Event : Type w) where
  writes : List (Key × Value)
  events : List Event

structure Action (Key : Type u) (Value : Type v) (Event : Type w) where
  reads : List Key
  evaluate : List Value → Effect Key Value Event

structure Entry (Key : Type u) (Value : Type v) (Event : Type w) where
  action : Action Key Value Event
  inputs : List Value
  effect : Effect Key Value Event

variable [DecidableEq Key]

def applyWrites (state : Key → Value) (writes : List (Key × Value)) : Key → Value :=
  writes.foldl (fun previous (key, value) k => if k = key then value else previous k) state

/-- Record the ordered inputs and effects of a full execution. -/
def record (state : Key → Value) : List (Action Key Value Event) → List (Entry Key Value Event)
  | [] => []
  | action :: rest =>
    let inputs := action.reads.map state
    let effect := action.evaluate inputs
    ⟨action, inputs, effect⟩ :: record (applyWrites state effect.writes) rest

def observations (trace : List (Entry Key Value Event)) : List Event :=
  trace.flatMap (·.effect.events)

/-- Select one subsequence. `check` enforces one flag per original action. -/
def project {α : Type _} : List Bool → List α → List α
  | true :: flags, item :: items => item :: project flags items
  | false :: flags, _ :: items => project flags items
  | _, _ => []

/-- Check a projection by replaying recorded writes and comparing retained reads. -/
def check [DecidableEq Value] (state : Key → Value) :
    List Bool → List (Entry Key Value Event) → Bool
  | [], [] => true
  | true :: flags, entry :: rest =>
    decide (entry.action.reads.map state = entry.inputs) &&
      check (applyWrites state entry.effect.writes) flags rest
  | false :: flags, entry :: rest =>
    entry.effect.events.isEmpty && check state flags rest
  | _, _ => false

private theorem record_actions (state : Key → Value) (program : List (Action Key Value Event)) :
    (record state program).map Entry.action = program := by
  induction program generalizing state with
  | nil => rfl
  | cons action rest ih => simp [record, ih]

private theorem project_map {α β : Type _} (f : α → β) (flags : List Bool) (items : List α) :
    (project flags items).map f = project flags (items.map f) := by
  induction flags generalizing items with
  | nil => cases items <;> rfl
  | cons keep flags ih => cases items <;> cases keep <;> simp [project, ih]

private theorem record_effects (state : Key → Value) (program : List (Action Key Value Event)) :
    ∀ entry ∈ record state program, entry.action.evaluate entry.inputs = entry.effect := by
  induction program generalizing state with
  | nil => simp [record]
  | cons action rest ih =>
    intro entry hmem
    simp only [record, List.mem_cons] at hmem
    rcases hmem with rfl | hmem
    · rfl
    · exact ih _ entry hmem

private theorem check_preserves_observations [DecidableEq Value]
    (trace : List (Entry Key Value Event))
    (faithful : ∀ entry ∈ trace, entry.action.evaluate entry.inputs = entry.effect)
    (flags : List Bool) (state : Key → Value) (checked : check state flags trace = true) :
    observations (record state ((project flags trace).map Entry.action)) = observations trace := by
  induction trace generalizing flags state with
  | nil =>
    cases flags with
    | nil => rfl
    | cons keep flags => cases keep <;> simp [check] at checked
  | cons entry rest ih =>
    cases flags with
    | nil => simp [check] at checked
    | cons keep flags =>
      have restFaithful : ∀ next ∈ rest, next.action.evaluate next.inputs = next.effect :=
        fun next hmem => faithful next (List.mem_cons_of_mem _ hmem)
      cases keep with
      | false =>
        simp only [check, Bool.and_eq_true, List.isEmpty_iff] at checked
        simpa [project, observations, checked.1] using ih restFaithful flags state checked.2
      | true =>
        simp only [check, Bool.and_eq_true, decide_eq_true_eq] at checked
        have effectMatches := faithful entry (by simp)
        simp only [project, List.map_cons, record, checked.1, effectMatches,
          observations, List.flatMap_cons]
        exact congrArg (entry.effect.events ++ ·)
          (ih restFaithful flags (applyWrites state entry.effect.writes) checked.2)

/-- Keeping every action is always a feasible projection of a recorded run. -/
theorem check_all_kept [DecidableEq Value]
    (state : Key → Value) (program : List (Action Key Value Event)) :
    check state (List.replicate program.length true) (record state program) = true := by
  induction program generalizing state with
  | nil => rfl
  | cons action rest ih => simp [List.replicate_succ, record, check, ih]

/-- A checked projection preserves the full sequence of oracle events. -/
theorem preserves_observations [DecidableEq Value]
    (state : Key → Value) (program : List (Action Key Value Event)) (flags : List Bool)
    (checked : check state flags (record state program) = true) :
    observations (record state (project flags program)) = observations (record state program) := by
  simpa only [project_map, record_actions] using
    check_preserves_observations (record state program) (record_effects state program)
      flags state checked

/-- Any oracle that depends only on the recorded events retains its verdict. -/
theorem preserves_verdict [DecidableEq Value]
    (state : Key → Value) (program : List (Action Key Value Event)) (flags : List Bool)
    (oracle : List Event → Bool) (checked : check state flags (record state program) = true) :
    oracle (observations (record state (project flags program))) =
      oracle (observations (record state program)) :=
  congrArg oracle (preserves_observations state program flags checked)

/-- A local table update can fail, and its input and output are both scoped
    to the table it names. Queries leave this table state unchanged. -/
def runTableWrites (state : Key → Value) :
    List (Key × (Value → Option Value)) → Option (Key → Value)
  | [] => some state
  | (table, write) :: rest =>
    match write (state table) with
    | none => none
    | some value => runTableWrites (fun key => if key = table then value else state key) rest

def runWritesAt (table : Key) (value : Value) :
    List (Key × (Value → Option Value)) → Option Value
  | [] => some value
  | (key, write) :: rest =>
    if key = table then do
      let next ← write value
      runWritesAt table next rest
    else runWritesAt table value rest

/-- In a successful prefix, removing every other table's writes preserves
    the entire state observed by a query of this locally defined table. -/
theorem successful_local_projection (table : Key) (state final : Key → Value)
    (writes : List (Key × (Value → Option Value)))
    (success : runTableWrites state writes = some final) :
    runWritesAt table (state table) writes = some (final table) := by
  induction writes generalizing state with
  | nil =>
      simp only [runTableWrites, Option.some.injEq] at success
      cases success
      rfl
  | cons entry rest ih =>
      obtain ⟨key, write⟩ := entry
      cases written : write (state key) with
      | none => simp [runTableWrites, written] at success
      | some value =>
          let nextState k := if k = key then value else state k
          have restOk : runTableWrites nextState rest = some final := by
            simpa [runTableWrites, written, nextState] using success
          have projected := ih nextState restOk
          by_cases sameTable : key = table
          · subst key
            simpa [runWritesAt, written, nextState] using projected
          · simpa [runWritesAt, sameTable, nextState, Ne.symm sameTable] using projected

private def write (value : Nat) : Action Unit Nat Nat :=
  ⟨[], fun _ => ⟨[((), value)], []⟩⟩

private def read : Action Unit Nat Nat :=
  ⟨[()], fun inputs => ⟨[], inputs⟩⟩

-- Deleting only the last write changes the read. Deleting both later writes
-- restores the earlier value and preserves the trace.
example :
    let trace := record (fun _ => 0) [write 7, write 8, write 7, read]
    check (fun _ => 0) [true, true, false, true] trace = false ∧
    check (fun _ => 0) [true, false, false, true] trace = true ∧
    check (fun _ => 0) [true, true, true, false] trace = false := by
  decide

end TraceProjection
