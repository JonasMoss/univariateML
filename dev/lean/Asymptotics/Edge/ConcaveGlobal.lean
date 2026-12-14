module

public import Asymptotics.Edge.CurvatureSelection
public import Asymptotics.Confine.Restriction

set_option linter.style.header false

/-!
# Global selection from compact interior fits

If each observation gives a strictly concave log likelihood on its
convex feasible set and minus infinity outside, an interior compact fit
beating a finite benchmark wins against every distinct candidate.
This reduces global selection to the interior probability for a
measurable compact fit.

## Deviations

Strict concavity is imposed on the entire feasible region. The compact
fit may lie on the boundary of the compact comparison set on exceptional
samples. All statistical statements concern exact fits with probability
tending to one, without a near-maximum error.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ConcaveGlobal

variable {E X : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  {L : X → E → EReal} {D : X → Set E} {f : X → E → ℝ} {K : Set E} {p : E}

/-- Parameter-dependent open supports are allowed. The benchmark p
ensures the compact fit is feasible. -/
theorem beats {n : ℕ} (hn : 0 < n) (x : ℕ → X)
    (hc : ∀ y, StrictConcaveOn ℝ (D y) (f y))
    (hin : ∀ y q, q ∈ D y → L y q = (f y q : EReal))
    (hout : ∀ y q, q ∉ D y → L y q = ⊥)
    (hp : p ∈ K) (hfeas : ∀ y, p ∈ D y)
    {u : E} (hu : u ∈ interior K)
    (hm : IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, L (x i) q) K u)
    {v : E} (hne : u ≠ v) :
    (∑ i ∈ Finset.range n, L (x i) v) < ∑ i ∈ Finset.range n, L (x i) u := by
  let S := {q | ∀ i ∈ Finset.range n, q ∈ D (x i)}
  let F (q : E) := ∑ i ∈ Finset.range n, f (x i) q
  have hi (q : E) (hq : q ∈ S) :
      (∑ i ∈ Finset.range n, L (x i) q) = (F q : EReal) := by
    refine (Finset.sum_congr rfl fun i h ↦ hin _ _ (hq i h)).trans ?_
    exact (map_sum Real.toERealAddHom (fun i ↦ f (x i) q) (Finset.range n)).symm
  have ho (q : E) (hq : q ∉ S) : (∑ i ∈ Finset.range n, L (x i) q) = ⊥ := by
    simp only [S, mem_ofPred_eq, not_forall] at hq
    obtain ⟨i,hi',h⟩ := hq
    rw [← Finset.add_sum_erase _ _ hi', hout _ _ h, EReal.bot_add]
  have hsu : u ∈ S := by
    by_contra h
    have hl := hm hp
    change (∑ i ∈ Finset.range n, L (x i) p) ≤ ∑ i ∈ Finset.range n, L (x i) u at hl
    rw [ho _ h, hi p (fun i _ ↦ hfeas _)] at hl
    exact (EReal.bot_lt_coe _).not_ge hl
  rw [hi _ hsu]
  by_cases hsv : v ∈ S
  · rw [hi _ hsv, EReal.coe_lt_coe_iff]
    have hconc : StrictConcaveOn ℝ S F := by
      constructor
      · intro a ha b hb r t hr ht hrt i h
        exact (hc (x i)).1 (ha i h) (hb i h) hr ht hrt
      intro a ha b hb hab r t hr ht hrt
      simp only [F, Finset.smul_sum, ← Finset.sum_add_distrib]
      exact Finset.sum_lt_sum_of_nonempty ⟨0, Finset.mem_range.mpr hn⟩
        fun i h ↦ (hc (x i)).2 (ha i h) (hb i h) hab hr ht hrt
    refine OneSidedCurvature.beats_of_local hconc hsu ?_ hsv hne
    have hk : ∀ᶠ q in 𝓝[S] u, q ∈ K :=
      mem_nhdsWithin_of_mem_nhds (mem_interior_iff_mem_nhds.mp hu)
    filter_upwards [hk, self_mem_nhdsWithin] with q hq hs
    exact EReal.coe_le_coe_iff.mp ((hi q hs).symm.le.trans ((hm hq).trans (hi u hsu).le))
  · rw [ho _ hsv]
    exact EReal.bot_lt_coe _

variable [MeasurableSpace E] [MeasurableSpace X] {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} {ν : Measure X}

/-- Joint upper semicontinuity on the compact set gives a measurable
selector. If compact maximizers are interior with high probability,
this yields a global fit and restricts any global fit to the compact set. -/
theorem global [PolishSpace E] [BorelSpace E] [TopologicalSpace X]
    [SecondCountableTopology X] [OpensMeasurableSpace X]
    (s : IIDSample P ν) (hc : ∀ y, StrictConcaveOn ℝ (D y) (f y))
    (hin : ∀ y q, q ∈ D y → L y q = (f y q : EReal))
    (hout : ∀ y q, q ∉ D y → L y q = ⊥)
    (hp : p ∈ K) (hfeas : ∀ y, p ∈ D y) (hK : IsCompact K)
    (hu : ∀ n, UpperSemicontinuousOn
      (fun z : (Fin n → X) × E ↦ ∑ i, L (z.1 i) z.2) (univ ×ˢ K))
    (hint : ∀ m, ExactMaximum P (extendedTotal s L) K m →
      Tendsto (fun n ↦ P {ω | m.estimate n ω ∉ interior K}) atTop (𝓝 0)) :
    (∃ m, ExactMaximum P (extendedTotal s L) univ m) ∧
    ∀ m, ExactMaximum P (extendedTotal s L) univ m →
      ExactMaximum P (extendedTotal s L) K m := by
  obtain ⟨m,hm⟩ := s.exists_extended_compact_fit (L := L) (K := K)
    (fun n ↦ exists_measurable_extended_argmax (F := fun d : Fin n → X ↦
      fun q ↦ ∑ i, L (d i) q) hK ⟨p,hp⟩ (hu n))
  have hm' : ExactMaximum P (extendedTotal s L) K m :=
    tendsto_const_nhds.congr' (Eventually.of_forall fun n ↦
      (show P {ω | ¬ (m.estimate n ω ∈ K ∧
        IsMaxOn (extendedTotal s L n ω) K (m.estimate n ω))} = 0 from hm n).symm)
  let G (n : ℕ) := {ω | m.estimate n ω ∈ interior K ∧
    IsMaxOn (extendedTotal s L n ω) K (m.estimate n ω)}
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (hint m hm') (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono_ae ?_
    filter_upwards [hm n] with ω hω
    exact fun h hi ↦ h ⟨hi,hω.2⟩
  have hb (n : ℕ) (hn : 0 < n) (ω : Ω) (hω : ω ∈ G n) (v : E) (hv : m.estimate n ω ≠ v) :
      extendedTotal s L n ω v < extendedTotal s L n ω (m.estimate n ω) :=
    beats hn (fun i ↦ s.obs i ω) hc hin hout hp hfeas hω.1 hω.2 hv
  constructor
  · refine ⟨m, ?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hg
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0] with n hn
    refine measure_mono fun ω h hω ↦ h ⟨trivial, ?_⟩
    intro v _
    by_cases he : m.estimate n ω = v
    · exact (congrArg (extendedTotal s L n ω) he.symm).le
    exact (hb n hn ω hω v he).le
  intro a ha
  unfold ExactMaximum at ha ⊢
  have hh := hg.add ha
  rw [add_zero] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    hh (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω h
  by_cases hw : ω ∈ G n
  · right
    intro hm''
    have he : m.estimate n ω = a.estimate n ω := by
      by_contra hne
      exact (hb n hn ω hw _ hne).not_ge (hm''.2 (mem_univ _))
    apply h
    rw [← he]
    exact ⟨interior_subset hw.1, hw.2⟩
  · exact Or.inl hw

end Asymptotics.ConcaveGlobal
end
