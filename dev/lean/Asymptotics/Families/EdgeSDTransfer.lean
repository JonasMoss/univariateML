module

public import Asymptotics.Families.EdgeFitRestriction
public import Asymptotics.Families.EdgeSD
public import Asymptotics.Families.EdgeSDRoot
public import Asymptotics.Families.EdgeSDSelection

set_option linter.style.header false

/-! # From the full SD restriction to one local width graph

Keep both quadratic roots in the closed optimization problem.
Near the half law the narrow width is below one and only one
positive broad width is feasible. Consistency makes the maximizing
sets identical with probability tending to one.

## Deviations

The graph outside this neighborhood is an auxiliary extension.
The result for arbitrary width graphs assumes a linear displacement
bound at the origin and a fixed-shape likelihood expansion.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c q v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {S T : ℕ → Set (ℝ × ℝ × ℝ)}

def sdSet (q : ℝ) (n : ℕ) : Set (ℝ × ℝ × ℝ) :=
  {z | SDQuad q (z.2.1 / n) (exp (z.2.2 / sqrt n))}

theorem sdSet_closed (q : ℝ) (n : ℕ) : IsClosed (sdSet q n) := by
  unfold sdSet SDQuad
  exact isClosed_eq (by fun_prop) continuous_const

theorem sdSet_zero (q : ℝ) (n : ℕ) : (0, 0, 0) ∈ sdSet q n := by
  simp [sdSet, SDQuad]

theorem RestrictedFit.sd_graph (fit : RestrictedFit s (L v) φ c (sdSet q) D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c) :
    MomentFit s (L v) φ c (fun n _ x ↦ sdRoot q (x / n)) D A r := by
  let T (n : ℕ) := {z : ℝ × ℝ × ℝ | exp (z.2.2 / sqrt n) = sdRoot q (z.2.1 / n)}
  have hz (n : ℕ) : (0, 0, 0) ∈ T n := by simp [T]
  have hag (n : ℕ) : AgreeNear c 1 n (sdSet q n) (T n) := by
    intro d a t ha _ ha' _
    exact sdRoot_local (div_nonneg ha (Nat.cast_nonneg _)) ha' (exp_pos _)
  have hf := fit.transfer h hd (sdSet_zero q) hz one_pos hag
  exact ⟨hf.meas, hf.exact⟩

theorem width_smallScale {b : ℝ → ℝ}
    (hl : ∃ K > 0, ∃ d > 0, ∀ a : ℝ, 0 ≤ a → a ≤ d → |b a - 1| ≤ K * a) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧ SmallScale (fun n _ A ↦ b (A / n)) e := by
  obtain ⟨K, hK, d, hd, hbound⟩ := hl
  apply smallScale_of_displacement
  intro B hB
  have ht : Tendsto (fun n : ℕ ↦ B / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  refine ⟨K * B, mul_pos hK hB, ?_⟩
  filter_upwards [ht.eventually (gt_mem_nhds hd)] with n hn D A _ ha hA
  have he := div_le_div_of_nonneg_right hA (Nat.cast_nonneg n)
  rw [mul_div_assoc]
  exact (hbound _ (div_nonneg ha (Nat.cast_nonneg _)) (he.trans hn.le)).trans
    (mul_le_mul_of_nonneg_left he hK.le)

theorem MomentFit.width_limit {b : ℝ → ℝ}
    (fit : MomentFit s (L v) φ c (fun n _ A ↦ b (A / n)) D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hm : StrictMonoOn φ (Ici 0)) (hsel : HardSelection s (L v) φ c)
    (hf : ScaleFlat s φ) (hz : b 0 = 1)
    (hl : ∃ K > 0, ∃ d > 0, ∀ a : ℝ, 0 ≤ a → a ≤ d → |b a - 1| ≤ K * a)
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)} (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (fullSample s (L v) φ c D A r) atTop
      (momentResult (L v) a) (fun _ ↦ P) (limitLaw I) := by
  obtain ⟨e, he, hsmall⟩ := width_smallScale hl
  exact fit.full_limit h hd hb hI hs (by simp [hz])
    (width_selection h.peak hm hsel hf hz hl) he hsmall ha hw

end Asymptotics.ThinEdge
