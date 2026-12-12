/-
  ShapeControl — Lean 4 model of the community-shape post-pass
  (openspec change `community-shape-control`).

  Haskell mirror: `Graphos.Domain.Community.Shape` (`shapeCommunities`,
  `mergeToTarget`, `feasibleCountTarget`, `bestNeighbour`) and the chunk
  fallback `lastResort` / `chunksOf` of `Graphos.Domain.Community`.

  A partition is a list of blocks of node ids. The model proves:

  * §1 the chunk split: it covers the same nodes in the same order and every
    block is at most the cap (`flat_chunks`, `chunks_cap`), lifted to a whole
    partition (`flat_splitAll`, `splitAll_cap`);
  * §2 the merge loop, over a parametric chooser that returns a feasible pair
    (two blocks whose merged size fits the cap) or nothing: partition
    soundness (`mergeLoop_perm`), the cap invariant (`mergeLoop_cap`), the count
    bounds `min C K ≤ count ≤ C` (`mergeLoop_length_le`, `mergeLoop_length_ge`),
    and the best-effort disjunct `count ≤ K ∨ no feasible pair`
    (`mergeLoop_disjunct`), which also shows the fuel `C` always suffices
    (termination of the Haskell loop);
  * §3 the composed post-pass (`shape_*`);
  * §4 the feasibility clamp `K' · cap ≥ N` (`feasible_room`);
  * §5 the canonical tie-break (greatest weight, then lowest id) is
    independent of the order of the candidates (`pick_perm`).

  Lean 4.29.1 core only, no Mathlib. Methodology: `lean-proof-methodology`
  (goal-guided `rw`/`simp only`, no `decide` over non-reducible shapes).
-/

set_option autoImplicit false
set_option linter.unusedSectionVars false

namespace ShapeControl

abbrev Block := List Nat
abbrev Partition := List Block

/-- The nodes of a partition, block after block. -/
def flat : Partition → List Nat
  | [] => []
  | b :: p => b ++ flat p

theorem flat_append (p q : Partition) : flat (p ++ q) = flat p ++ flat q := by
  induction p with
  | nil => rfl
  | cons b p ih => simp only [List.cons_append, flat, ih, List.append_assoc]

/-- Every block of `p` has at most `cap` nodes. -/
def Capped (cap : Nat) (p : Partition) : Prop := ∀ b, b ∈ p → b.length ≤ cap

theorem flat_perm {p q : Partition} (h : List.Perm p q) : List.Perm (flat p) (flat q) := by
  induction h with
  | nil => exact List.Perm.refl _
  | cons x _ ih => exact List.Perm.append_left x ih
  | swap x y l =>
    show List.Perm (y ++ (x ++ flat l)) (x ++ (y ++ flat l))
    rw [← List.append_assoc, ← List.append_assoc]
    exact List.Perm.append_right (flat l) List.perm_append_comm
  | trans _ _ ih1 ih2 => exact List.Perm.trans ih1 ih2

/-! ## §1 Chunk split (Haskell `lastResort` / `chunksOf`) -/

/-- Contiguous chunks of `cap` nodes, with fuel. -/
def chunksF (cap : Nat) : Nat → List Nat → Partition
  | 0, _ => []
  | _ + 1, [] => []
  | f + 1, x :: xs => (x :: xs).take cap :: chunksF cap f ((x :: xs).drop cap)

/-- Contiguous chunks of `cap` nodes; the length of the list is enough fuel. -/
def chunks (cap : Nat) (xs : List Nat) : Partition := chunksF cap xs.length xs

theorem flat_chunksF (cap : Nat) (hcap : 0 < cap) :
    ∀ (f : Nat) (xs : List Nat), xs.length ≤ f → flat (chunksF cap f xs) = xs := by
  intro f
  induction f with
  | zero =>
    intro xs h
    have hxs : xs = [] := List.eq_nil_of_length_eq_zero (Nat.le_zero.mp h)
    subst hxs
    rfl
  | succ f ih =>
    intro xs h
    cases xs with
    | nil => rfl
    | cons x xs =>
      have hd : ((x :: xs).drop cap).length ≤ f := by
        rw [List.length_drop]
        simp only [List.length_cons] at h ⊢
        omega
      simp only [chunksF, flat]
      rw [ih _ hd, List.take_append_drop]

theorem flat_chunks (cap : Nat) (hcap : 0 < cap) (xs : List Nat) :
    flat (chunks cap xs) = xs :=
  flat_chunksF cap hcap xs.length xs (Nat.le_refl _)

theorem chunksF_cap (cap : Nat) :
    ∀ (f : Nat) (xs : List Nat), Capped cap (chunksF cap f xs) := by
  intro f
  induction f with
  | zero => intro xs b hb; simp [chunksF] at hb
  | succ f ih =>
    intro xs b hb
    cases xs with
    | nil => simp [chunksF] at hb
    | cons x xs =>
      simp only [chunksF, List.mem_cons] at hb
      cases hb with
      | inl h =>
        subst h
        rw [List.length_take]
        exact Nat.min_le_left _ _
      | inr h => exact ih _ b h

theorem chunks_cap (cap : Nat) (xs : List Nat) : Capped cap (chunks cap xs) :=
  chunksF_cap cap xs.length xs

/-- The split of the post-pass: a block above the cap is replaced by its chunks.
(In Haskell the chunks are the last resort after recursive Leiden; any split
into blocks of at most the cap satisfies the theorems used below.) -/
def splitAll (cap : Nat) : Partition → Partition
  | [] => []
  | b :: p => (if b.length ≤ cap then [b] else chunks cap b) ++ splitAll cap p

theorem flat_splitAll (cap : Nat) (hcap : 0 < cap) (p : Partition) :
    flat (splitAll cap p) = flat p := by
  induction p with
  | nil => rfl
  | cons b p ih =>
    simp only [splitAll, flat_append, ih, flat]
    by_cases h : b.length ≤ cap
    · rw [if_pos h]
      simp only [flat, List.append_nil]
    · rw [if_neg h, flat_chunks cap hcap b]

theorem splitAll_cap (cap : Nat) (p : Partition) : Capped cap (splitAll cap p) := by
  induction p with
  | nil => intro b hb; simp [splitAll] at hb
  | cons c p ih =>
    intro b hb
    simp only [splitAll, List.mem_append] at hb
    cases hb with
    | inl h =>
      by_cases hc : c.length ≤ cap
      · rw [if_pos hc] at h
        simp only [List.mem_singleton] at h
        subst h
        exact hc
      · rw [if_neg hc] at h
        exact chunks_cap cap c b h
    | inr h => exact ih b h

/-! ## §2 Merge loop -/

section Merge

variable (cap : Nat)
variable (choose : Partition → Option (Block × Block × Partition))

/-- The chooser only returns a decomposition `p ~ a :: b :: r` whose two blocks
fit the cap together. In Haskell it is the smallest queued community and its
best feasible neighbour. -/
def Sound : Prop :=
  ∀ (p : Partition) (a b : Block) (r : Partition),
    choose p = some (a, b, r) → List.Perm p (a :: b :: r) ∧ a.length + b.length ≤ cap

/-- Merge while the count is above `K` and the chooser finds a pair. -/
def mergeLoop (K : Nat) : Nat → Partition → Partition
  | 0, p => p
  | f + 1, p =>
    if p.length ≤ K then p
    else match choose p with
      | none => p
      | some (a, b, r) => mergeLoop K f ((a ++ b) :: r)

variable {cap choose}

theorem flat_merge (a b : Block) (r : Partition) :
    flat ((a ++ b) :: r) = flat (a :: b :: r) := by
  simp only [flat, List.append_assoc]

theorem mergeLoop_perm (hs : Sound cap choose) (K : Nat) :
    ∀ (f : Nat) (p : Partition), List.Perm (flat (mergeLoop choose K f p)) (flat p) := by
  intro f
  induction f with
  | zero => intro p; exact List.Perm.refl _
  | succ f ih =>
    intro p
    simp only [mergeLoop]
    by_cases hk : p.length ≤ K
    · rw [if_pos hk]
    · rw [if_neg hk]
      cases hc : choose p with
      | none => exact List.Perm.refl _
      | some t =>
        obtain ⟨a, b, r⟩ := t
        have hp := (hs p a b r hc).1
        have h1 := ih ((a ++ b) :: r)
        rw [flat_merge] at h1
        exact List.Perm.trans h1 (flat_perm hp.symm)

theorem mergeLoop_cap (hs : Sound cap choose) (K : Nat) :
    ∀ (f : Nat) (p : Partition), Capped cap p → Capped cap (mergeLoop choose K f p) := by
  intro f
  induction f with
  | zero => intro p hp; exact hp
  | succ f ih =>
    intro p hp
    simp only [mergeLoop]
    by_cases hk : p.length ≤ K
    · rw [if_pos hk]; exact hp
    · rw [if_neg hk]
      cases hc : choose p with
      | none => exact hp
      | some t =>
        obtain ⟨a, b, r⟩ := t
        obtain ⟨hperm, hfit⟩ := hs p a b r hc
        apply ih
        intro c hc'
        simp only [List.mem_cons] at hc'
        cases hc' with
        | inl h => subst h; rw [List.length_append]; exact hfit
        | inr h =>
          apply hp c
          apply hperm.symm.subset
          exact List.mem_cons_of_mem a (List.mem_cons_of_mem b h)

theorem merge_length (hs : Sound cap choose) {p : Partition} {a b : Block} {r : Partition}
    (hc : choose p = some (a, b, r)) : ((a ++ b) :: r).length + 1 = p.length := by
  have hl := (hs p a b r hc).1.length_eq
  simp only [List.length_cons] at hl ⊢
  omega

theorem mergeLoop_length_le (hs : Sound cap choose) (K : Nat) :
    ∀ (f : Nat) (p : Partition), (mergeLoop choose K f p).length ≤ p.length := by
  intro f
  induction f with
  | zero => intro p; exact Nat.le_refl _
  | succ f ih =>
    intro p
    simp only [mergeLoop]
    by_cases hk : p.length ≤ K
    · rw [if_pos hk]; exact Nat.le_refl _
    · rw [if_neg hk]
      cases hc : choose p with
      | none => exact Nat.le_refl _
      | some t =>
        obtain ⟨a, b, r⟩ := t
        dsimp only
        have h1 := ih ((a ++ b) :: r)
        have h2 := merge_length hs hc
        omega

theorem mergeLoop_length_ge (hs : Sound cap choose) (K : Nat) :
    ∀ (f : Nat) (p : Partition), min p.length K ≤ (mergeLoop choose K f p).length := by
  intro f
  induction f with
  | zero => intro p; exact Nat.min_le_left _ _
  | succ f ih =>
    intro p
    simp only [mergeLoop]
    by_cases hk : p.length ≤ K
    · rw [if_pos hk]; exact Nat.min_le_left _ _
    · rw [if_neg hk]
      cases hc : choose p with
      | none => exact Nat.min_le_left _ _
      | some t =>
        obtain ⟨a, b, r⟩ := t
        dsimp only
        have h1 := ih ((a ++ b) :: r)
        have h2 := merge_length hs hc
        omega

/-- Best effort: with fuel at least the count, the loop ends at or below the
target or where the chooser finds no feasible pair. -/
theorem mergeLoop_disjunct (hs : Sound cap choose) (K : Nat) :
    ∀ (f : Nat) (p : Partition), p.length ≤ f →
      (mergeLoop choose K f p).length ≤ K ∨ choose (mergeLoop choose K f p) = none := by
  intro f
  induction f with
  | zero =>
    intro p h
    left
    simp only [mergeLoop]
    omega
  | succ f ih =>
    intro p h
    simp only [mergeLoop]
    by_cases hk : p.length ≤ K
    · rw [if_pos hk]; exact Or.inl hk
    · rw [if_neg hk]
      cases hc : choose p with
      | none => exact Or.inr hc
      | some t =>
        obtain ⟨a, b, r⟩ := t
        have h2 := merge_length hs hc
        exact ih ((a ++ b) :: r) (by omega)

end Merge

/-! ## §3 The composed post-pass -/

section Shape

variable {cap : Nat} {choose : Partition → Option (Block × Block × Partition)}

/-- Split above the cap, then merge to `K` with the count as fuel. -/
def shape (cap K : Nat) (choose : Partition → Option (Block × Block × Partition))
    (p : Partition) : Partition :=
  mergeLoop choose K (splitAll cap p).length (splitAll cap p)

theorem shape_perm (hcap : 0 < cap) (hs : Sound cap choose) (K : Nat) (p : Partition) :
    List.Perm (flat (shape cap K choose p)) (flat p) := by
  have h := mergeLoop_perm hs K (splitAll cap p).length (splitAll cap p)
  rw [flat_splitAll cap hcap] at h
  exact h

theorem shape_cap (hs : Sound cap choose) (K : Nat) (p : Partition) :
    Capped cap (shape cap K choose p) :=
  mergeLoop_cap hs K _ _ (splitAll_cap cap p)

theorem shape_count (hs : Sound cap choose) (K : Nat) (p : Partition) :
    min (splitAll cap p).length K ≤ (shape cap K choose p).length ∧
      (shape cap K choose p).length ≤ (splitAll cap p).length :=
  ⟨mergeLoop_length_ge hs K _ _, mergeLoop_length_le hs K _ _⟩

theorem shape_best_effort (hs : Sound cap choose) (K : Nat) (p : Partition) :
    (shape cap K choose p).length ≤ K ∨ choose (shape cap K choose p) = none :=
  mergeLoop_disjunct hs K _ _ (Nat.le_refl _)

end Shape

/-! ## §4 Feasibility clamp (Haskell `feasibleCountTarget`) -/

/-- Raise a positive target to `⌈n / cap⌉`; `0` stays `0`. -/
def feasible (cap n k : Nat) : Nat :=
  if k = 0 then 0 else max k ((n + max 1 cap - 1) / max 1 cap)

theorem feasible_zero (cap n : Nat) : feasible cap n 0 = 0 := by
  simp [feasible]

theorem feasible_ge (cap n k : Nat) (hk : k ≠ 0) : k ≤ feasible cap n k := by
  simp only [feasible, if_neg hk]
  exact Nat.le_max_left _ _

/-- `K'` communities of at most `cap` nodes have room for all `n` nodes. -/
theorem feasible_room (cap n k : Nat) (hk : k ≠ 0) : n ≤ feasible cap n k * max 1 cap := by
  have hc : 0 < max 1 cap := Nat.lt_of_lt_of_le Nat.one_pos (Nat.le_max_left 1 cap)
  have hdm := Nat.div_add_mod (n + max 1 cap - 1) (max 1 cap)
  have hmod := Nat.mod_lt (n + max 1 cap - 1) hc
  have hq : n ≤ (n + max 1 cap - 1) / max 1 cap * max 1 cap := by
    rw [Nat.mul_comm]
    generalize max 1 cap * ((n + max 1 cap - 1) / max 1 cap) = m at hdm ⊢
    generalize (n + max 1 cap - 1) % max 1 cap = r at hdm hmod
    omega
  simp only [feasible, if_neg hk]
  exact Nat.le_trans hq (Nat.mul_le_mul_right _ (Nat.le_max_right _ _))

/-! ## §5 Canonical tie-break (Haskell `bestNeighbour`) -/

/-- Candidate `(id, weight)`: greater weight wins, then the lower id. -/
def better (x y : Nat × Nat) : Bool :=
  y.2 < x.2 || (x.2 == y.2 && x.1 < y.1)

def pick : List (Nat × Nat) → Option (Nat × Nat)
  | [] => none
  | x :: xs =>
    match pick xs with
    | none => some x
    | some y => if better x y then some x else some y

/-- `y` beats or equals every candidate of `l`. -/
def Dominates (l : List (Nat × Nat)) (y : Nat × Nat) : Prop :=
  ∀ x, x ∈ l → x.2 < y.2 ∨ (x.2 = y.2 ∧ y.1 ≤ x.1)

theorem pick_none (l : List (Nat × Nat)) : pick l = none → l = [] := by
  cases l with
  | nil => intro _; rfl
  | cons x xs =>
    intro h
    simp only [pick] at h
    cases hp : pick xs with
    | none => simp only [hp] at h; simp at h
    | some y =>
      simp only [hp] at h
      by_cases hb : better x y = true
      · rw [if_pos hb] at h; simp at h
      · rw [if_neg hb] at h; simp at h

theorem pick_spec : ∀ (l : List (Nat × Nat)) (y : Nat × Nat),
    pick l = some y → y ∈ l ∧ Dominates l y := by
  intro l
  induction l with
  | nil => intro y h; simp [pick] at h
  | cons x xs ih =>
    intro y h
    simp only [pick] at h
    cases hp : pick xs with
    | none =>
      simp only [hp] at h
      have hxs := pick_none xs hp
      subst hxs
      simp only [Option.some.injEq] at h
      subst h
      refine ⟨List.mem_singleton_self _, ?_⟩
      intro z hz
      simp only [List.mem_singleton] at hz
      subst hz
      exact Or.inr ⟨rfl, Nat.le_refl _⟩
    | some w =>
      simp only [hp] at h
      obtain ⟨hw, hdom⟩ := ih w hp
      by_cases hb : better x w = true
      · rw [if_pos hb] at h
        simp only [Option.some.injEq] at h
        subst h
        refine ⟨List.mem_cons_self, ?_⟩
        intro z hz
        simp only [List.mem_cons] at hz
        simp only [better, Bool.or_eq_true, Bool.and_eq_true, decide_eq_true_eq,
          beq_iff_eq] at hb
        cases hz with
        | inl h => subst h; exact Or.inr ⟨rfl, Nat.le_refl _⟩
        | inr h =>
          have := hdom z h
          omega
      · rw [if_neg hb] at h
        simp only [Option.some.injEq] at h
        subst h
        refine ⟨List.mem_cons_of_mem x hw, ?_⟩
        intro z hz
        simp only [List.mem_cons] at hz
        simp only [better, Bool.or_eq_true, Bool.and_eq_true, decide_eq_true_eq,
          beq_iff_eq, not_or, not_and] at hb
        cases hz with
        | inl h =>
          rw [h]
          obtain ⟨h1, h2⟩ := hb
          by_cases he : x.2 = w.2
          · exact Or.inr ⟨he, Nat.le_of_not_lt (h2 he)⟩
          · exact Or.inl (by omega)
        | inr h => exact hdom z h

/-- Two dominating members are the same candidate. -/
theorem dominates_unique {l : List (Nat × Nat)} {y z : Nat × Nat}
    (hy : y ∈ l) (hz : z ∈ l) (dy : Dominates l y) (dz : Dominates l z) : y = z := by
  have h1 := dy z hz
  have h2 := dz y hy
  have hw : y.2 = z.2 := by omega
  have hi : y.1 = z.1 := by omega
  exact Prod.ext hi hw

/-- The pick does not depend on the order of the candidates. -/
theorem pick_perm {l₁ l₂ : List (Nat × Nat)} (h : List.Perm l₁ l₂) : pick l₁ = pick l₂ := by
  cases h1 : pick l₁ with
  | none =>
    have e1 := pick_none l₁ h1
    subst e1
    have e2 : l₂ = [] := (List.Perm.nil_eq h).symm
    rw [e2]; rfl
  | some y =>
    obtain ⟨hy, dy⟩ := pick_spec l₁ y h1
    cases h2 : pick l₂ with
    | none =>
      have e2 := pick_none l₂ h2
      subst e2
      have : l₁ = [] := List.Perm.eq_nil h
      subst this
      simp at hy
    | some z =>
      obtain ⟨hz, dz⟩ := pick_spec l₂ z h2
      have hy' : y ∈ l₂ := h.subset hy
      have dy' : Dominates l₂ y := fun x hx => dy x (h.symm.subset hx)
      rw [dominates_unique hy' hz dy' dz]

/-! ## Kernel-checked fixtures (spec scenarios, Nat-only) -/

-- 130,000 nodes, cap 5 % (6,500): K = 130 needs no clamp.
example : feasible 6500 130000 130 = 130 := by decide
-- cap 0.1 % (130 nodes): K = 130 is raised to 1,000.
example : feasible 130 130000 130 = 1000 := by decide
-- Tie on weight: the lower id wins, in either order.
example : pick [(3, 1), (1, 1)] = some (1, 1) := by decide
example : pick [(1, 1), (3, 1)] = some (1, 1) := by decide
-- A heavier neighbour beats a lower id.
example : pick [(1, 1), (3, 2)] = some (3, 2) := by decide
-- Chunks of 2 over five nodes.
example : chunks 2 [1, 2, 3, 4, 5] = [[1, 2], [3, 4], [5]] := by decide

end ShapeControl
