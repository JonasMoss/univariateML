module

public import Asymptotics.Families.FKMLRegularCentral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous tail bounds for regular FKML

## Deviations
Issue #114. The empirical envelope bounds are unconditional. Applying them
to the log likelihood requires a deterministic bound on the one-observation
remainder in the stated neighborhood.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional

namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def core (d : ℝ) := Icc d (1 - d)

def outside (d : ℝ) (B : ℝ → ℝ) := (core d)ᶜ.indicator B

theorem outside_small {B : ℝ → ℝ} (hi : Integrable B unitLaw)
    {ε : ℝ} (he : 0 < ε) :
    ∃ d > (0 : ℝ), d < 1 / 2 ∧ (∫ p, outside d B p ∂unitLaw) < ε := by
  obtain ⟨δ, _, hp, ht⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have hl : Tendsto (fun k ↦ ∫ p, outside (δ k) B p ∂unitLaw) atTop (𝓝 0) := by
    rw [← integral_zero ℝ ℝ (μ := unitLaw)]
    apply tendsto_integral_of_dominated_convergence (fun p ↦ ‖B p‖)
      (fun k ↦ (hi.indicator measurableSet_Icc.compl).aestronglyMeasurable) hi.norm
    · intro k
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    · filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
        ae_restrict_mem measurableSet_Ioo] with p h
      apply tendsto_const_nhds.congr'
      filter_upwards [ht.eventually_lt_const h.1,
        ht.eventually_lt_const (sub_pos.mpr h.2)] with k hk hk'
      have hm : p ∈ core (δ k) := ⟨hk.le, by linarith⟩
      change (0 : ℝ) = outside (δ k) B p
      simp [outside, hm]
  obtain ⟨k, h, h'⟩ := ((ht.eventually_lt_const (by norm_num : (0 : ℝ) < 1 / 2)).and
    (hl.eventually_lt_const he)).exists
  exact ⟨δ k, hp k, h, h'⟩

/-- One deterministic cutoff works for every sufficiently large sample,
even if the retained interval is subsequently enlarged using the data. -/
theorem tail_mean (s : IIDSample P unitLaw) {B : ℝ → ℝ}
    (hm : Measurable B) (hi : Integrable B unitLaw) (hn : ∀ p, 0 ≤ B p)
    {ε : ℝ} (he : 0 < ε) :
    ∃ d > (0 : ℝ), d < 1 / 2 ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∀ t ≤ d, empiricalMean s (outside t B) n ω < ε := by
  obtain ⟨d, hd, hd', h⟩ := outside_small hi he
  refine ⟨d, hd, hd', ?_⟩
  have ht := s.empiricalMean_tendsto_ae (show Measurable (outside d B) from
    hm.indicator measurableSet_Icc.compl) (hi.indicator measurableSet_Icc.compl)
  filter_upwards [ht] with ω hw
  filter_upwards [hw.eventually_lt_const h] with n hn' t ht'
  refine lt_of_le_of_lt ?_ hn'
  simp only [empiricalMean, smul_eq_mul]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply Finset.sum_le_sum
  intro i _
  exact indicator_le_indicator_of_subset (compl_subset_compl.mpr
    (Icc_subset_Icc ht' (sub_le_sub_left ht' 1))) hn _

/-- The two support guards, combined to bound simultaneous perturbations. -/
def weight (a b p : ℝ) := |guardSize a p| + |guardSize b (1 - p)|

theorem weight_measurable (a b : ℝ) : Measurable (weight a b) :=
  (guard_measurable a).norm.add ((guard_measurable b).comp reflection.measurable).norm

theorem weight_L2 {a b : ℝ} (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (weight a b) 2 unitLaw :=
  (guard_memLp ha).norm.add ((guard_memLp hb).comp_measurePreserving reflection).norm

/-- Any shrinking cutoff, including one selected after seeing the sample,
has vanishing empirical guard energy almost surely. -/
theorem shrinking_energy (s : IIDSample P unitLaw) {a b : ℝ}
    (ha : a < 1 / 2) (hb : b < 1 / 2) :
    ∀ᵐ ω ∂P, ∀ t : ℕ → ℝ, Tendsto t atTop (𝓝 0) →
      Tendsto (fun n ↦ empiricalMean s (outside (t n) (fun p ↦ weight a b p ^ 2)) n ω)
        atTop (𝓝 0) := by
  obtain ⟨δ, _, hp, ht⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  choose d hd _ hb' using fun k ↦ tail_mean s ((weight_measurable a b).pow_const 2)
    (weight_L2 ha hb).integrable_sq (fun _ ↦ sq_nonneg _) (hp k)
  filter_upwards [ae_all_iff.mpr hb'] with ω hw t h
  apply tendsto_order.2
  constructor
  · intro x hx
    filter_upwards with n
    apply hx.trans_le
    simp only [empiricalMean, smul_eq_mul]
    exact mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦
      indicator_nonneg (fun _ _ ↦ sq_nonneg _) _)
  · intro x hx
    obtain ⟨k, hk⟩ := (ht.eventually_lt_const hx).exists
    filter_upwards [hw k, h.eventually_lt_const (hd k)] with n hn hn'
    exact (hn _ hn'.le).trans hk

variable {q : Chart}

/-- The score is subtracted observation by observation before taking
absolute values. Its uncentered tail sum need not be small. -/
def residual (q : Chart) (h : ScoreSpace) (p : ℝ) :=
  logAt q p h - logAt q p 0 - ⟪scoreVector q.2.1 q.2.2 p, h⟫

/-- A deterministic Taylor bound in a probability-dependent neighborhood.
The weight and the integrable second-order bound can be chosen separately. -/
def TailBound (q : Chart) (w B : ℝ → ℝ) : Prop :=
  ∀ p ∈ Ioo (0 : ℝ) 1, ∀ h : ScoreSpace, ‖h‖ * |w p| < 1 →
    |residual q h p| ≤ ‖h‖ ^ 2 * B p

theorem tail_windows (s : IIDSample P unitLaw) {w B : ℝ → ℝ}
    (hw : Measurable w) (hw' : MemLp w 2 unitLaw)
    (hm : Measurable B) (hi : Integrable B unitLaw) (hn : ∀ p, 0 ≤ B p)
    (bound : TailBound q w B) {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∃ d > (0 : ℝ), d < 1 / 2 ∧ ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ t ≤ d, ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) →
        ∑ i ∈ Finset.range n, |outside t (residual q h) (s.obs i ω)| ≤ ε := by
  obtain ⟨d, hd, hd', hb⟩ := tail_mean s hm hi hn (show 0 < ε / R ^ 2 by positivity)
  refine ⟨d, hd, hd', ?_⟩
  filter_upwards [hb, sample_interior s, maximum_small s hw hw' (inv_pos.mpr hR)]
    with ω hω hu hmax
  filter_upwards [hω, hmax, eventually_gt_atTop (0 : ℕ)] with n hB hm' hn' t ht h hh
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  calc
    _ ≤ ∑ i ∈ Finset.range n, (R / √(n : ℝ)) ^ 2 * outside t B (s.obs i ω) := by
      apply Finset.sum_le_sum
      intro i hi'
      by_cases hp : s.obs i ω ∈ core t
      · simp [outside, hp]
      simp only [outside, indicator_of_mem (mem_compl hp)]
      exact (bound _ (hu i) h (product_small hR hn' hh
        (by rw [abs_abs]; exact hm' i (Finset.mem_range.mp hi')))).trans
          (mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (norm_nonneg _) hh 2) (hn _))
    _ = empiricalMean s (outside t B) n ω * R ^ 2 := by
      rw [← Finset.mul_sum, div_pow, Real.sq_sqrt hn0.le, empiricalMean, smul_eq_mul]
      ring
    _ ≤ ε := (le_div_iff₀ (by positivity : 0 < R ^ 2)).mp (hB t ht).le

def meanHessian (q : Chart) := ∫ p, jointHessian q (0, p) ∂unitLaw

private theorem choose_core (hi : Integrable (fun p ↦ jointHessian q (0, p)) unitLaw)
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ‖centerMean q (core t) - meanHessian q‖ < ε := by
  obtain ⟨δ, _, hp, ht⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have hl : Tendsto (fun k ↦ centerMean q (core (δ k))) atTop (𝓝 (meanHessian q)) := by
    apply tendsto_integral_of_dominated_convergence (fun p ↦ ‖jointHessian q (0, p)‖)
      (fun k ↦ (hi.indicator measurableSet_Icc).aestronglyMeasurable) hi.norm
    · intro k
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    · filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
        ae_restrict_mem measurableSet_Ioo] with p h
      apply tendsto_const_nhds.congr'
      filter_upwards [ht.eventually_lt_const h.1,
        ht.eventually_lt_const (sub_pos.mpr h.2)] with k hk hk'
      exact (indicator_of_mem (show p ∈ core (δ k) from ⟨hk.le, by linarith⟩)
        (fun u ↦ jointHessian q (0, u))).symm
  obtain ⟨k, h, h'⟩ := ((ht.eventually_lt_const hd).and
    (hl.eventually (Metric.ball_mem_nhds _ he))).exists
  exact ⟨δ k, hp k, h.le, by simpa [dist_eq_norm] using h'⟩

private theorem split_sum (s : IIDSample P unitLaw) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (h : ScoreSpace) (t : ℝ) :
    ∑ i ∈ Finset.range n, residual q h (s.obs i ω) =
      (∑ i ∈ Finset.range n, outside t (residual q h) (s.obs i ω)) +
      n * (centralError s q (core t) n ω h + ⟪centerMean q (core t) h, h⟫ / 2) := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [centralError, sub_add_cancel]
  simp only [empiricalMean, smul_eq_mul, real_inner_smul_left, sum_inner,
    ← mul_sub, mul_inv_cancel_left₀ hn'.ne', ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  by_cases hp : s.obs i ω ∈ core t <;> simp [outside, centralLog, hp, residual]

/-- Full quadratic approximation on a fixed root-n window, conditional on
one deterministic residual estimate and integrability of the Hessian.
No stochastic approximation or localization is assumed. -/
theorem full_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2) {w B : ℝ → ℝ}
    (hw : Measurable w) (hw' : MemLp w 2 unitLaw)
    (hm : Measurable B) (hi : Integrable B unitLaw) (hn : ∀ p, 0 ≤ B p)
    (bound : TailBound q w B) (hJ : Integrable (fun p ↦ jointHessian q (0, p)) unitLaw)
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) →
      |(∑ i ∈ Finset.range n, residual q h (s.obs i ω)) -
        n * ⟪meanHessian q h, h⟫ / 2| ≤ ε := by
  have he' : 0 < ε / 4 := by positivity
  obtain ⟨d, hd, _, ht⟩ := tail_windows s hw hw' hm hi hn bound hR he'
  obtain ⟨t, hp, htd, hj⟩ := choose_core hJ hd (show 0 < ε / R ^ 2 by positivity)
  have hsub : core t ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hp.trans_le h.1, h.2.trans_lt (sub_lt_self _ hp)⟩
  filter_upwards [ht, central_windows s hs isCompact_Icc hsub] with ω htail hc
  filter_upwards [htail, hc R hR _ he', eventually_gt_atTop (0 : ℕ)] with n hn' hcen hn0 h hh
  have hn1 : 0 < (n : ℝ) := by exact_mod_cast hn0
  let D := centerMean q (core t) - meanHessian q
  have hc' : |(n : ℝ) * ⟪D h, h⟫| ≤ ε := by
    rw [abs_mul, abs_of_pos hn1]
    calc
      _ ≤ (n : ℝ) * (‖D‖ * ‖h‖ * ‖h‖) := mul_le_mul_of_nonneg_left
        ((abs_real_inner_le_norm _ _).trans
          (mul_le_mul_of_nonneg_right (D.le_opNorm h) (norm_nonneg _))) hn1.le
      _ ≤ (n : ℝ) * (ε / R ^ 2 * (R / √(n : ℝ)) * (R / √(n : ℝ))) := by
        have : ‖D‖ ≤ ε / R ^ 2 := hj.le
        gcongr
      _ = ε := by rw [mul_assoc (ε / R ^ 2), ← sq, div_pow, Real.sq_sqrt hn1.le]; field_simp
  have ha := (Finset.abs_sum_le_sum_abs _ _).trans (hn' t htd h hh)
  have hb := hcen h hh
  rw [split_sum s hn0 ω h t]
  simp only [D, sub_apply, inner_sub_left] at hc'
  rw [abs_le] at ha hb hc' ⊢
  unfold core at hc' ⊢
  constructor <;> linarith only [ha.1, ha.2, hb.1, hb.2, hc'.1, hc'.2]

end Asymptotics.FKMLRegular
