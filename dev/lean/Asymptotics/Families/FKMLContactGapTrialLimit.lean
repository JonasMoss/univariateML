module

public import Asymptotics.Families.FKMLContactGapTrialSupport
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # First-order expansion of the FKML contact scale trial

Issue #142. Pointwise convergence is combined with an integrable bound
that is only required at the observed sample points with high probability.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r u : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))

theorem sample_envelope_limit {f : ℕ → ℝ → ℝ} {g H : ℝ → ℝ}
    (hf : ∀ n, Measurable (f n)) (hg : Measurable g) (hi : Integrable g unitLaw)
    (hm : Measurable H) (hH : Integrable H unitLaw)
    (ht : ∀ᵐ u ∂unitLaw, Tendsto (fun n ↦ f n u) atTop (𝓝 (g u)))
    (hb : ∀ᶠ i in highProbability P, ∀ j < i.1, |f i.1 (s.obs j i.2)| ≤ H (s.obs j i.2)) :
    Tendsto (fun i : ℕ × Ω ↦ empiricalMean s (f i.1) i.1 i.2) (highProbability P)
      (𝓝 (∫ u, g u ∂unitLaw)) := by
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have he : 0 < ε/4 := by positivity
  let A (k : ℕ) := {u | ∀ n ≥ k, |f n u - g u| < ε/4}
  have hA (k : ℕ) : MeasurableSet (A k) := by
    simp only [A,ofPred_forall]
    exact MeasurableSet.iInter fun n ↦ MeasurableSet.iInter fun _ ↦
      measurableSet_lt (((hf n).sub hg).norm) measurable_const
  let B := fun u ↦ H u + |g u|
  have hi' : Integrable B unitLaw := hH.add hi.abs
  have hm' : Measurable B := hm.add hg.norm
  have hl : Tendsto (fun k ↦ ∫ u, (A k)ᶜ.indicator B u ∂unitLaw) atTop (𝓝 0) := by
    rw [← integral_zero ℝ ℝ (μ:=unitLaw)]
    apply tendsto_integral_of_dominated_convergence (fun u ↦ ‖B u‖)
      (fun k ↦ (hi'.indicator (hA k).compl).aestronglyMeasurable) hi'.norm
    · intro k
      exact ae_of_all _ fun u ↦ norm_indicator_le_norm_self _ _
    filter_upwards [ht] with u hu
    obtain ⟨N,hN⟩ := eventually_atTop.1 (hu.eventually (Metric.ball_mem_nhds _ he))
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop N] with k hk
    have h : u ∈ A k := fun n hn ↦ by simpa [Metric.mem_ball,Real.dist_eq] using hN n (hk.trans hn)
    simp [h]
  obtain ⟨k,hk⟩ := (hl.eventually_lt_const he).exists
  let C := (A k)ᶜ.indicator B
  filter_upwards [hb,s.empiricalMean_highProbability hg hi he,
    s.empiricalMean_highProbability (hm'.indicator (hA k).compl) (hi'.indicator (hA k).compl) he,
    highProbability_atTop P (eventually_ge_atTop k),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi₀ h₁ h₂ hn hn'
  have hpoint (j : ℕ) (hj : j ∈ Finset.range i.1) :
      |f i.1 (s.obs j i.2) - g (s.obs j i.2)| ≤ ε/4 + C (s.obs j i.2) := by
    by_cases ha : s.obs j i.2 ∈ A k
    · simp only [C,indicator_of_notMem (notMem_compl_iff.mpr ha),add_zero]
      exact (ha _ hn).le
    rw [show C (s.obs j i.2) = B (s.obs j i.2) from indicator_of_mem (mem_compl ha) _]
    exact (abs_sub _ _).trans ((add_le_add_left (hi₀ j (Finset.mem_range.mp hj)) _).trans
      (le_add_of_nonneg_left he.le))
  have havg : |empiricalMean s (f i.1) i.1 i.2 - empiricalMean s g i.1 i.2| ≤
      ε/4 + empiricalMean s C i.1 i.2 := by
    have hn0 : 0 < (i.1:ℝ) := by exact_mod_cast hn'
    simp only [empiricalMean,smul_eq_mul]
    rw [← mul_sub, ← Finset.sum_sub_distrib, abs_mul, abs_of_pos (inv_pos.mpr hn0)]
    refine (mul_le_mul_of_nonneg_left ((Finset.abs_sum_le_sum_abs _ _).trans
      (Finset.sum_le_sum hpoint)) (inv_pos.mpr hn0).le).trans_eq ?_
    rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    field_simp
  rw [Real.dist_eq]
  apply (abs_sub_le _ (empiricalMean s g i.1 i.2) _).trans_lt
  change |empiricalMean s C i.1 i.2 - ∫ u, C u ∂unitLaw| < _ at h₂
  change (∫ u, C u ∂unitLaw) < _ at hk
  linarith [(abs_lt.mp h₂).2]

def trialDifference (r t R : ℝ) (n : ℕ) (u : ℝ) :=
  √(n:ℝ) * (anchoredTrial r t R n u - anchoredScore r u)

theorem trialDifference_measurable (r t R : ℝ) (n : ℕ) :
    Measurable (trialDifference r t R n) := by
  have hm : Monotone (cdfGap 1 r) := fun _ _ h ↦ measureReal_mono (Iic_subset_Iic.mpr h)
  unfold trialDifference anchoredTrial
  refine measurable_const.mul (((anchored_measurable r).comp (hm.measurable.comp ?_)).sub
    (anchored_measurable r))
  have := measurable_gap 1 r
  fun_prop

theorem trial_increment (t R x : ℝ) {n : ℕ} (hn : 0 < n) (hσ : 0 < 1+t/√(n:ℝ)) :
    √(n:ℝ) * ((x-R/(n:ℝ))/(1+t/√(n:ℝ)) - x) = (-t*x-R/√(n:ℝ))/(1+t/√(n:ℝ)) := by
  rw [eq_div_iff hσ.ne',mul_assoc,sub_mul,div_mul_cancel₀ _ hσ.ne']
  have hsq := Real.sq_sqrt (Nat.cast_nonneg (α:=ℝ) n)
  field_simp
  nlinarith only [congrArg (fun z : ℝ ↦ z*R) hsq]

include hr in
theorem trialDifference_pointwise (hu : u ∈ Ioo (0:ℝ) 1) (t R : ℝ) :
    Tendsto (fun n ↦ trialDifference r t R n u) atTop
      (𝓝 (-t * (gap 1 r u * anchoredSlope r u))) := by
  let x := gap 1 r u
  let y := fun n ↦ trialGap r t R n u
  have hN := tendsto_natCast_atTop_atTop (R:=ℝ)
  have hs := trial_scale t
  have hx : 0 < x := contact_gap_pos hr hu
  have ht := ((tendsto_const_nhds (x:=x)).sub
    ((tendsto_const_nhds (x:=R)).div_atTop hN)).div hs one_ne_zero
  simp only [sub_zero,div_one] at ht
  have hy : Tendsto y atTop (𝓝 x) := by
    simpa [y,trialGap,x,max_eq_right hx.le] using (tendsto_const_nhds (x:=(0:ℝ))).max ht
  have hz : Tendsto (fun n : ℕ ↦ √(n:ℝ) * (y n - x)) atTop (𝓝 (-t*x)) := by
    have h := ((tendsto_const_nhds (x:=-t*x)).sub
      ((tendsto_const_nhds (x:=R)).div_atTop (tendsto_sqrt_atTop.comp hN))).div hs one_ne_zero
    rw [sub_zero,div_one] at h
    apply h.congr'
    filter_upwards [ht.eventually (lt_mem_nhds hx),hs.eventually (lt_mem_nhds zero_lt_one),
      eventually_gt_atTop (0:ℕ)] with n hn hσ hn'
    have hσ' : 0 < 1+t/√(n:ℝ) := hσ
    change (-t*x-R/√(n:ℝ))/(1+t/√(n:ℝ)) =
      √(n:ℝ) * (max 0 ((x-R/(n:ℝ))/(1+t/√(n:ℝ))) - x)
    change 0 < (x-R/(n:ℝ))/(1+t/√(n:ℝ)) at hn
    rw [max_eq_right hn.le]
    exact (trial_increment t R x hn' hσ').symm
  let F := anchoredScore r ∘ cdfGap 1 r
  have hd : HasDerivAt F (anchoredSlope r u) x := anchored_gap_deriv r hu
  have hl := ((continuousAt_dslope_same.mpr hd.differentiableAt).tendsto.comp hy)
  rw [dslope_same,hd.deriv] at hl
  rw [← mul_assoc]
  apply (hz.mul hl).congr
  intro n
  rw [Function.comp_apply,mul_assoc,← smul_eq_mul (y n - x),sub_smul_dslope]
  have he : F x = anchoredScore r u := by
    rw [show x = gap 1 r u from rfl,show F = anchoredScore r ∘ cdfGap 1 r from rfl,
      Function.comp_apply,cdfGap,gap_cdf_eq one_pos r hu]
  rw [he]
  rfl

end Asymptotics.FKMLContact
