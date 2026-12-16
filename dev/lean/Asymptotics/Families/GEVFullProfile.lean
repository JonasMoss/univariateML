module

public import Asymptotics.Families.GEVFullBounds
public import Asymptotics.Families.GEVFullRecover
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Endpoint.UnitLimit

set_option linter.style.header false

/-!
# Scale recovery at a free GEV endpoint

First bound the depth and the clearance on bounded reference sets.
The resulting endpoint error is small enough to recover the distance
scale from the power mean at the true endpoint.

## Deviations

The conclusion concerns exact global fits almost surely at each
sample size from two onwards, with the inclusive density at contact.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b d e m u : ℝ}

open UnitScale (exponent depth offset)
variable [IsProbabilityMeasure P]

private theorem displacement {C t c z δ : ℝ} (ha : 0 < a) (hn : 0 < n)
    (hC : 0 < C) (hm : |(n : ℝ) * m| ≤ C) (hz : |z| ≤ C)
    (hc : c = n * sqrt n * (m + u) / a)
    (h : Comparison z 0 0 t c 0 δ) (hδ : 0 < δ)
    (hs : δ * (1 + (4 * C + 1)) ≤ 1 / 2) :
    (n : ℝ) * |u| ≤ C + 2*a*(4*C+1) := by
  have ht := h.bound (by linarith [mul_pos hδ (show 0 < 4*C+1 by positivity)]) hz
  have he := h.offset hδ.le ht hs
  have hc' : c ≤ 2 * (4*C+1) := by
    linarith only [ht,(abs_le.mp he).2,
      mul_le_mul_of_nonneg_left hs (show 0 ≤ 2*(4*C+1) by positivity)]
  have hm' : 0 ≤ (n : ℝ) * (m+u) := by
    have hh := h.clearance
    rw [hc] at hh
    have hn' : 0 < sqrt (n : ℝ) := by positivity
    apply nonneg_of_mul_nonneg_right _ hn'
    linarith only [(le_div_iff₀ ha).mp hh]
  have hn' : 1 ≤ sqrt (n : ℝ) := Real.one_le_sqrt.mpr (by exact_mod_cast Nat.succ_le_of_lt hn)
  have hu : (n : ℝ)*(m+u) ≤ 2*a*(4*C+1) := by
    rw [hc] at hc'
    linarith only [(div_le_iff₀ ha).mp hc',mul_le_mul_of_nonneg_left hn' hm']
  rw [← abs_of_nonneg (Nat.cast_nonneg n : 0 ≤ (n : ℝ)), ← abs_mul]
  exact abs_le.mpr ⟨by linarith [(abs_le.mp hm).2], by linarith [(abs_le.mp hm).1]⟩

theorem profile (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e fitDomain s M) :
    Approximates P (step s) (base s) (depth M) (offset e s M) (widthError a M)
      (a * cross a) := by
  intro δ hδ
  refine highProbability_of_bounded (reference_bounded ha s) ?_
  intro C hC
  let L := C + 2*a*(4*C+1)
  have hL : 0 < L := by unfold L; positivity
  let τ := (1/2) / (1+(4*C+1))
  have hτ : 0 < τ := by unfold τ; positivity
  have hτ' : τ * (1 + (4*C+1)) ≤ 1/2 := by
    unfold τ
    rw [div_mul_cancel₀ _ (by positivity)]
  obtain ⟨η,hη,hr⟩ := recover_scale ha hL hδ
  obtain ⟨ρ,hρ,hv⟩ := uniform_moment ha s η hη
  let r := min (min 1 ρ) η
  have hN := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [comparisons ha s M hf hδ, comparisons ha s M hf hτ, hv,
    close_winner ha s M hf (show 0 < r by unfold r; positivity),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hN.eventually (eventually_gt_atTop (L/η)))]
    with nw h h' hv' hwin hn hn'
  intro hbound
  rcases nw with ⟨n,w⟩
  dsimp only [Function.comp_apply] at *
  have hz : |step s n w| ≤ C := (norm_fst_le _).trans ((norm_snd_le _).trans hbound)
  have hm : |(n : ℝ) * Threshold.sampleMin s n w| ≤ C := (norm_fst_le _).trans hbound
  let u := (chart (M.estimate n w)).1 - e
  have hu : (n : ℝ) * |u| ≤ L := displacement ha hn hC hm hz rfl h'.1 hτ hτ'
  have hl : L / sqrt n < η :=
    (div_lt_iff₀ (by positivity : 0 < sqrt (n : ℝ))).mpr
      (by linarith only [(div_lt_iff₀ hη).mp hn'])
  obtain ⟨hb,hb',_,hscale,_⟩ := hwin
  have hsmall : r ≤ min 1 ρ := min_le_left _ _
  have hb₂ : exponent M n w ≤ 2 :=
    by linarith only [hb',hsmall.trans (min_le_left _ _)]
  obtain ⟨v,hv₁,hv₂⟩ := hv' _ hb
    (by linarith only [hb',hsmall.trans (min_le_right _ _)])
  refine ⟨h.1.depth,h.1.clearance,h.1.gain,h.1.balance,?_⟩
  apply hr n _ _ u v _ _ _ hn hb hb₂ (hscale.trans_le (min_le_right _ _)) hv₁ hu hl
    h.2.1 h.2.2
  rw [hv₂, ← base_moment ha s n hn w]
  ring

end Asymptotics.Endpoint.GEV.UnitFull

end
