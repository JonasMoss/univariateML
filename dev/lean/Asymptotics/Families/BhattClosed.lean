module

public import Asymptotics.Families.BhattFreeUniformFace
public import Asymptotics.Basic.ProductArgmax
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # The closed Bhattacharjee likelihood

Zero half-width gives the normal density. At zero noise both interval
endpoints are included, since a small increase in width approximates the
full uniform height even at contacts. The resulting density is jointly
upper semicontinuous in the observation and parameters.

## Deviations

Both half-width and noise scale are free. The centre may be fixed. The
point with both scales zero is excluded.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattClosed
open Bhatt (Param fitDensity fitDomain)

def D : Set Param := {p | 0 ≤ p.1 ∧ 0 ≤ p.2.2 ∧ 0 < p.1 + p.2.2}

def chart (held : Bool) (m : ℝ) : Set Param :=
  {p ∈ D | held = true → p.2.1 = m}

noncomputable def density (x : ℝ) (p : Param) : ℝ :=
  if p.2.2 = 0 then (if |x-p.2.1| ≤ p.1 then 1/(2*p.1) else 0) else fitDensity x p

variable {p : Param}

theorem fit_subset : fitDomain ⊆ D :=
  fun _ hp ↦ ⟨hp.1,hp.2.le,add_pos_of_nonneg_of_pos hp.1 hp.2⟩

theorem density_soft (hs : 0 < p.2.2) (x : ℝ) : density x p = fitDensity x p :=
  ite_eq_right hs.ne'

theorem density_hard (hs : p.2.2 = 0) (x : ℝ) :
    density x p = if |x-p.2.1| ≤ p.1 then 1/(2*p.1) else 0 := ite_eq_left hs

theorem width_pos (hp : p ∈ D) (hs : p.2.2 = 0) : 0 < p.1 := by
  simpa [hs] using hp.2.2

theorem density_nonneg (hp : p ∈ D) (x : ℝ) : 0 ≤ density x p := by
  rcases hp.2.1.eq_or_lt with h | h
  · rw [density_hard h.symm]
    split <;> positivity [hp.1]
  rw [density_soft h]
  exact (Bhatt.fitDensity_pos ⟨hp.1,h⟩ x).le

theorem density_width_bound (hp : p ∈ D) (ha : 0 < p.1) (x : ℝ) :
    density x p ≤ 1/(2*p.1) := by
  rcases hp.2.1.eq_or_lt with h | h
  · rw [density_hard h.symm]
    split <;> first | exact le_rfl | positivity
  rw [density_soft h]
  exact Bhatt.fitDensity_width_bound ⟨hp.1,h⟩ ha x

theorem density_scale_bound (hp : p ∈ D) (hs : 0 < p.2.2) (x : ℝ) :
    density x p ≤ φ 0/p.2.2 := by
  rw [density_soft hs]
  exact Bhatt.fitDensity_scale_bound ⟨hp.1,hs⟩ x

/-- A residual outside the interval forces the density to zero as noise vanishes. -/
theorem density_outside (hp : p ∈ D) {x : ℝ} (hx : p.1 < |x - p.2.1|) :
    density x p * (|x-p.2.1|-p.1)^2 ≤ 2 * φ 0 * p.2.2 := by
  rcases hp.2.1.eq_or_lt with h | h
  · rw [density_hard h.symm, ite_eq_right hx.not_ge, ← h, mul_zero, zero_mul]
  let z := ((|x-p.2.1|-p.1)/p.2.2)^2 / 2
  have hz : z ≤ exp z := by linarith [add_one_le_exp z]
  have ht := Bhatt.fitDensity_tail_bound (p := p) ⟨hp.1,h⟩ x
  rw [max_eq_left (sub_pos.mpr hx).le, neg_div, exp_neg] at ht
  rw [density_soft h]
  apply (mul_le_mul_of_nonneg_right ht (sq_nonneg _)).trans
  calc
    _ = 2 * φ 0 * p.2.2 * (z / exp z) := by
      unfold z
      field_simp
    _ ≤ _ := mul_le_of_le_one_right (by positivity [phi_pos 0])
      ((div_le_one (exp_pos _)).mpr hz)

private theorem soft_continuous {w : ℝ × Param} (hw : w ∈ univ ×ˢ D) (hs : 0 < w.2.2.2) :
    ContinuousWithinAt (Function.uncurry density) (univ ×ˢ D) w := by
  let F (q : ℝ × Param) (z : ℝ) := φ ((q.1-q.2.2.1+q.2.1*z)/q.2.2.2)
  have hI : ContinuousAt (fun q ↦ ∫ z in Ioc (-1:ℝ) 1, F q z) w := by
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ φ 0)
    · exact Eventually.of_forall fun q ↦ (Bhatt.phi_cont.comp (by fun_prop)).aestronglyMeasurable
    · exact Eventually.of_forall fun q ↦ ae_of_all _ fun z ↦ by
        rw [Real.norm_of_nonneg (phi_pos _).le]
        exact Bhatt.gaussian_peak _
    · exact integrable_const _
    · exact ae_of_all _ fun z ↦
        Bhatt.phi_cont.continuousAt.comp (by fun_prop (disch := exact hs.ne'))
  have hc : Continuous (fun q : ℝ × Param ↦ q.2.2.2) := by fun_prop
  have hdiv := (hI.div (hc.const_mul 2).continuousAt (mul_ne_zero two_ne_zero hs.ne'))
  apply hdiv.continuousWithinAt.congr_of_eventuallyEq
  · filter_upwards [self_mem_nhdsWithin,
      (hc.continuousWithinAt (s := univ ×ˢ D) (x := w)).tendsto.eventually
        (lt_mem_nhds hs)] with y hy h
    simp only [Function.uncurry, Pi.div_apply]
    rw [density_soft h, Bhatt.fitDensity_average ⟨hy.2.1,h⟩,
      intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
  · simp only [Function.uncurry, Pi.div_apply]
    rw [density_soft hs]
    rw [Bhatt.fitDensity_average ⟨hw.2.1,hs⟩,
      intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]

theorem density_usc :
    UpperSemicontinuousOn (Function.uncurry density) (univ ×ˢ D) := by
  intro w hw
  rcases hw.2.2.1.eq_or_lt with h | h
  case inr => exact (soft_continuous hw h).upperSemicontinuousWithinAt
  have ha := width_pos hw.2 h.symm
  intro b hb
  change density w.1 w.2 < b at hb
  rw [density_hard h.symm] at hb
  have hc : Continuous (fun q : ℝ × Param ↦ q.2.1) := by fun_prop
  by_cases hin : |w.1-w.2.2.1| ≤ w.2.1
  · rw [ite_eq_left hin] at hb
    have hdiv : ContinuousAt (fun q : ℝ × Param ↦ 1/(2*q.2.1)) w :=
      continuousAt_const.div (hc.const_mul 2).continuousAt (mul_ne_zero two_ne_zero ha.ne')
    filter_upwards [self_mem_nhdsWithin,
      hdiv.continuousWithinAt.tendsto.eventually (gt_mem_nhds hb),
      hc.continuousWithinAt.tendsto.eventually (lt_mem_nhds ha)] with y hy hyb hya
    exact (density_width_bound hy.2 hya y.1).trans_lt hyb
  rw [ite_eq_right hin] at hb
  let g (q : ℝ × Param) := |q.1-q.2.2.1|-q.2.1
  have hg : Continuous g := by unfold g; fun_prop
  have hgw : 0 < g w := sub_pos.mpr (lt_of_not_ge hin)
  have hl : 0 < b * g w ^ 2 - 2 * φ 0 * w.2.2.2 := by rw [← h,mul_zero,sub_zero]; positivity
  have hv : Continuous (fun q : ℝ × Param ↦ b * g q ^ 2 - 2 * φ 0 * q.2.2.2) := by fun_prop
  filter_upwards [self_mem_nhdsWithin, hv.continuousWithinAt.tendsto.eventually (lt_mem_nhds hl),
    hg.continuousWithinAt.tendsto.eventually (lt_mem_nhds hgw)] with y hy hyb hyg
  exact (mul_lt_mul_iff_left₀ (sq_pos_of_pos hyg)).mp
    ((density_outside hy.2 (sub_pos.mp hyg)).trans_lt (sub_pos.mp hyb))

theorem centre_closed (held : Bool) (m : ℝ) :
    IsClosed {p : Param | held = true → p.2.1 = m} := by
  cases held
  · simp
  · simp only [forall_const]
    exact isClosed_eq (by fun_prop) continuous_const

theorem chart_locallyClosed (held : Bool) (m : ℝ) : IsLocallyClosed (chart held m) := by
  have hw : IsClosed {p : Param | 0 ≤ p.1} := isClosed_le continuous_const continuous_fst
  have hs : IsClosed {p : Param | 0 ≤ p.2.2} := isClosed_le continuous_const (by fun_prop)
  have ha : IsOpen {p : Param | 0 < p.1 + p.2.2} := isOpen_lt continuous_const (by fun_prop)
  exact (hw.isLocallyClosed.inter (hs.isLocallyClosed.inter ha.isLocallyClosed)).inter
    (centre_closed held m).isLocallyClosed

theorem chart_nonempty (held : Bool) (m : ℝ) : (chart held m).Nonempty :=
  ⟨(0,m,1), by simp [chart,D]⟩

theorem exists_rule (held : Bool) (m : ℝ) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ x, f x ∈ chart held m ∧
      ((∃ q ∈ chart held m, IsMaxOn (fun p ↦ ∏ i, density (x i) p) (chart held m) q) →
        IsMaxOn (fun p ↦ ∏ i, density (x i) p) (chart held m) (f x)) := by
  let := (chart_locallyClosed held m).locallyCompactSpace
  have hσ : IsSigmaCompact (chart held m) := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_measurable_product_argmax_when_attained hσ (chart_nonempty held m)
    (fun _ hp ↦ density_nonneg hp.1) (density_usc.mono (fun _ h ↦ ⟨h.1,h.2.1⟩)) n

#print axioms density_usc
#print axioms exists_rule

end Asymptotics.BhattClosed
end
