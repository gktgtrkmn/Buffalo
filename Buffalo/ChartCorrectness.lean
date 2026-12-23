import Buffalo.Chart

namespace Buffalo

/-- Every stored tree has the word count recorded by its chart entry. -/
def Chart.LengthCorrect (chart : Chart (fun sym => List (Tree sym))) : Prop :=
  ∀ entry ∈ chart, ∀ t ∈ entry.value, t.length = entry.node.length

theorem Split.all_length {syms : List Sym} {n : Nat} (split : Split syms)
    (h : split ∈ Split.all syms n) : (split.nodes.map Node.length).sum = n := by
  induction syms generalizing n with
  | nil =>
    cases split
    cases n <;> simp_all [Split.all, Split.nodes]
  | cons sym syms ih =>
    simp only [Split.all, List.mem_flatMap, List.mem_map] at h
    obtain ⟨i, hi, rest, hr, rfl⟩ := h
    simp only [Split.nodes, List.map_cons, List.sum_cons]
    have := ih rest hr
    have := List.mem_range.mp hi
    omega

theorem Split.parts_length {syms : List Sym}
    (look : (node : Node) → List (Tree node.sym))
    (hlook : ∀ node t, t ∈ look node → t.length = node.length)
    (split : Split syms) (parts : Parts syms) (h : parts ∈ split.parts look) :
    parts.length = (split.nodes.map Node.length).sum := by
  induction split with
  | nil =>
    simp only [Split.parts, List.mem_singleton] at h
    subst parts
    rfl
  | cons len rest ih =>
    simp only [Split.parts, List.mem_flatMap, List.mem_map] at h
    obtain ⟨head, hh, tail, ht, rfl⟩ := h
    simp only [Parts.length, Split.nodes, List.map_cons, List.sum_cons]
    rw [hlook _ _ hh, ih _ ht]

theorem Algebra.listing_length
    (look : (node : Node) → List (Tree node.sym))
    (hlook : ∀ node t, t ∈ look node → t.length = node.length)
    (node : Node) (t : Tree node.sym) (h : t ∈ listing.eval look node) :
    t.length = node.length := by
  rcases node with ⟨sym, n⟩
  cases sym with
  | word w =>
    cases n with
    | zero => simp [Algebra.eval, listing, Rule.all] at h
    | succ n =>
      cases n with
      | zero => simp [Algebra.eval, listing] at h; subst t; rfl
      | succ n => simp [Algebra.eval, listing, Rule.all] at h
  | np k | rc | vp | s =>
    simp only [Algebra.eval, listing, List.mem_flatten, List.mem_flatMap,
      List.mem_map] at h
    obtain ⟨_, ⟨⟨syms, rule⟩, _, split, hs, rfl⟩, ht⟩ := h
    obtain ⟨parts, hp, rfl⟩ := List.mem_map.mp ht
    exact (Split.parts_length look hlook split parts hp).trans (Split.all_length split hs)

theorem Chart.lookup_length
    (chart : Chart (fun sym => List (Tree sym)))
    (hchart : chart.LengthCorrect) (node : Node) (t : Tree node.sym)
    (ht : t ∈ chart.lookup listing node) : t.length = node.length := by
  induction chart with
  | nil => simp [Chart.lookup, listing] at ht
  | cons entry rest ih =>
    have he := hchart entry (by simp)
    have hr : Chart.LengthCorrect rest := fun e h => hchart e (by simp [h])
    by_cases h : entry.node = node
    · subst node
      exact he t (by simpa [Chart.lookup] using ht)
    · apply ih hr
      simpa [Chart.lookup, h] using ht

theorem Chart.step_lengthCorrect
    (chart : Chart (fun sym => List (Tree sym)))
    (hchart : chart.LengthCorrect) (node : Node) :
    (chart.step listing node).LengthCorrect := by
  intro entry he t ht
  simp only [Chart.step, List.mem_append, List.mem_singleton] at he
  rcases he with he | rfl
  · exact hchart entry he t ht
  · exact Algebra.listing_length _ (chart.lookup_length hchart) node t ht

theorem Chart.build_lengthCorrect (n : Nat) :
    (Chart.build listing n).LengthCorrect := by
  unfold Chart.build
  have aux : ∀ (ns : List Node) (chart : Chart (fun sym => List (Tree sym))),
      chart.LengthCorrect → (ns.foldl (Chart.step listing) chart).LengthCorrect := by
    intro ns
    induction ns with
    | nil => intro chart h; exact h
    | cons node ns ih =>
      intro chart h
      exact ih _ (chart.step_lengthCorrect h node)
  exact aux _ [] (by simp [Chart.LengthCorrect])

/-- Every generated sentence has exactly the requested number of grammar leaves. -/
theorem sentences_length (n : Nat) (t : Tree .s)
    (h : t ∈ sentences n) : t.length = n := by
  exact Chart.lookup_length _ (Chart.build_lengthCorrect n) ⟨.s, n⟩ t h

end Buffalo
