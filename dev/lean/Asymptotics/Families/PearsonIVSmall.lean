module

public import Asymptotics.Families.PearsonIVWald
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV near the lower power endpoint

With scale held and power at most one the modal width stays positive.
With location held the width can vanish, but the displacement of the mode
is at most twice the width. A logarithmic singularity at the held location
is integrable and gives an upper envelope even on that section.

## Deviations

The two sections use the exact fixed location or the exact positive scale.
The unrestricted implemented fit with both coordinates free has a different
lower endpoint and is covered by the lower-bound argument.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p q : V}

def spike (μ x : ℝ) : ℝ :=
  (Icc (-1) 1).indicator (fun y ↦ |log y|) (x - μ)

theorem spike_upper (μ x : ℝ) : -log |x - μ| ≤ spike μ x := by
  by_cases h : x - μ ∈ Icc (-1 : ℝ) 1
  · rw [spike,indicator_of_mem h,log_abs]
    exact neg_le_abs _
  · rw [spike,indicator_of_notMem h]
    exact neg_nonpos.mpr (log_nonneg (le_of_not_ge (fun h' ↦ h (abs_le.mp h'))))

theorem spike_int (p : V) (μ : ℝ) : Integrable (spike μ) (law p) := by
  have hi : IntervalIntegrable log volume (-1) 1 := intervalIntegral.intervalIntegrable_log'
  have hc : Continuous (fun x ↦ exp (L (x + μ) p)) :=
    Real.continuous_exp.comp ((cont_L p).comp (continuous_id.add continuous_const))
  have h := (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num :
    (-1 : ℝ) ≤ 1)).mp (hi.abs.mul_continuousOn hc.continuousOn)
  rw [law,integrable_withDensity_iff (cont_L p).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine ((h.integrable_indicator measurableSet_Icc).comp_sub_right μ).congr (ae_of_all _ fun x ↦ ?_)
  dsimp only
  rw [ENNReal.toReal_ofReal (exp_pos _).le]
  by_cases hx : x - μ ∈ Icc (-1 : ℝ) 1 <;> simp [spike,hx,mul_comm]

theorem at_location (hq : q ∈ proper) (hm : q 2 ≤ 1) {x : ℝ} (hx : x ≠ q 0) :
    L x q ≤ 1 + log 4 + spike (q 0) x := by
  have hw := width_pos hq
  have hb := loc_width hq
  have hq' : |mode q - q 0| ≤ 2 * width q := by
    apply hb.trans
    gcongr
    exact sqrt_le_iff.mpr ⟨by norm_num,by linarith⟩
  have hx' := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hd := spike_upper (q 0) x
  rcases le_total |x - q 0| (4 * width q) with h | h
  · have ht := log_le_log hx' h
    rw [log_mul (by norm_num) hw.ne'] at ht
    linarith [height hq,peak hq x]
  have hg : |x - q 0| ≤ 4 * |x - mode q| := by
    have ha := abs_sub_le x (mode q) (q 0)
    linarith [abs_nonneg (x - mode q)]
  have hy : x ≠ mode q := by
    intro hy
    rw [hy,sub_self,abs_zero,mul_zero] at hg
    exact hx'.not_ge (by rwa [hy])
  have ht := log_le_log hx' hg
  rw [log_mul (by norm_num) (abs_pos.mpr (sub_ne_zero.mpr hy)).ne'] at ht
  linarith [distance hq hy]

theorem at_scale (hq : q ∈ proper) (hm : q 2 ≤ 1) (x : ℝ) :
    L x q ≤ 1 - log (q 1 / 2) := by
  have hs := hq.1
  have hw : q 1 / 2 ≤ width q := by
    apply le_of_sq_le_sq _ (width_pos hq).le
    rw [width_sq hq,Q_eq hq, le_div_iff₀ (by linarith [hq.2])]
    nlinarith [mul_le_mul_of_nonneg_right hm (sq_nonneg (q 1)),sq_nonneg (mode q - q 0)]
  linarith [log_le_log (by positivity) hw,peak hq x,height hq]

theorem small_criteria (hp : p ∈ proper) {D : Set V} (hd : D ⊆ proper)
    (hu : ∃ u : ℝ → ℝ, Integrable u (law p) ∧ ∀ᵐ x ∂law p, ∀ v ∈ D, L x v ≤ u x) :
    Unimodal.Criteria (law p) D p L (fun _ ↦ 1) mode := by
  let _ := probability hp
  refine ⟨fun v _ ↦ (cont_L v).measurable,(cont_L p).measurable,
    fun x ↦ (log_cont (g := fun _ ↦ x) continuousOn_const).mono hd,
    fun _ h ↦ ratio_norm _ (hd h),fun _ h ↦ modal (hd h),?_,
    fun _ _ ↦ le_rfl,continuousOn_const,?_,?_⟩
  · intro u hu' he
    have hev : ∀ᵐ x ∂(volume : Measure ℝ), Tendsto (fun n ↦ L x (u n)) atTop (𝓝 (L x p)) :=
      ae_iff.mpr ((full p) (ae_iff.mp he))
    exact recovery hp (fun n ↦ hd (hu' n)) (Measure.dense_of_ae hev) (fun _ hx ↦ hx)
  · obtain ⟨u,hi,hu'⟩ := hu
    refine ⟨fun x ↦ u x - L x p,hi.sub (entropy hp),?_⟩
    filter_upwards [hu'] with x hx v hv
    rw [Unimodal.contrast,div_one]
    exact sub_le_sub (hx v hv) le_rfl
  · intro F hF a _ _ ht
    obtain ⟨_,h⟩ := (ht.eventually (eventually_gt_atTop 1)).exists
    exact False.elim (lt_irrefl (1 : ℝ) h)

/-- The actual power rule admits each proper held power and exempts a
free power from the bound one when location or scale is fixed. -/
def allowed (p : V) (S : Set V) : Prop :=
  (∀ q ∈ S, 1 ≤ q 2) ∨ (∀ q ∈ S, q 2 = p 2) ∨ (∀ q ∈ S, q 0 = p 0) ∨
  (∀ q ∈ S, q 1 = p 1)

theorem exclude {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ proper) (s : IIDSample P (law p)) {S : Set V} (hs : S ⊆ proper)
    (ha : allowed p S) {ε : ℝ} (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ S, ε ≤ dist q p →
      sampleLogLikelihood s L n ω q < sampleLogLikelihood s L n ω p := by
  let _ := probability hp
  let _ : NullSingletonClass (law p) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  rcases ha with h | h | h
  · exact Unimodal.exclusion (lower_criteria hp (by norm_num : (1 : ℝ)/2 < 1) hs h) s he
  · exact Unimodal.exclusion (lower_criteria hp hp.2 hs (fun q hq ↦ (h q hq).ge)) s he
  let D := {q ∈ S | q 2 ≤ 1}
  have hcrit : Unimodal.Criteria (law p) D p L (fun _ ↦ 1) mode := by
    apply small_criteria (D := D) hp (fun _ hq ↦ hs hq.1)
    rcases h with h | h
    · refine ⟨fun x ↦ 1 + log 4 + spike (p 0) x, (integrable_const _).add
        (spike_int p _),?_⟩
      filter_upwards [show ∀ᵐ x ∂law p, x ≠ p 0 by simp [ae_iff]] with x hx v hv
      rw [← h v hv.1] at hx ⊢
      exact at_location (hs hv.1) hv.2 hx
    · refine ⟨fun _ ↦ 1 - log (p 1 / 2),integrable_const _,ae_of_all _ fun x v hv ↦ ?_⟩
      rw [← h v hv.1]
      exact at_scale (hs hv.1) hv.2 x
  filter_upwards [Unimodal.exclusion hcrit s he,
    lower_exclusion hp s (by norm_num : (1 : ℝ) / 2 < 1) he] with ω ha hb
  filter_upwards [ha,hb] with n hu hv q hq
  rcases le_total (q 2) 1 with hm | hm
  · exact hu q ⟨hq,hm⟩
  · exact hv q (hs hq) hm

end
end Asymptotics.PearsonIV.Mixed
end
