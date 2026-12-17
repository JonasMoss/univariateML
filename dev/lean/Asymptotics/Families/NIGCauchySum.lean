module

public import Asymptotics.Families.NIGCauchyMagnitude
import Asymptotics.Families.LeftEMGEdgeWindow
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Constructions.Polish.StronglyMeasurable
import PaperLib.Probability.Independence.KolmogorovMaximal.OneSeries
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Tactic

set_option linter.style.header false

/-! # The signed Poisson sum in the Cauchy experiment

Conditional on the arrival times, the signs are independent and the
point sizes are square summable. Kolmogorov's one-series theorem gives
almost sure convergence in rank order. The row approximation has
vanishing conditional second moment on the same paths.

## Deviations

Partial sums of the limiting points converge almost surely. For the
coupled row averages we assert convergence in probability. The limit
uses the same arrivals and signs as the observations.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.NIGCauchy
open BhattRace (Path law signs)
open Twopiece4SgedMarkedUniform (signLaw)
open LeftEMGEdgeUnique (good)

noncomputable def signedPrefix (n : ℕ) (p : Path) : ℝ :=
  ∑ i ∈ Finset.range n, sign (p.1 i) * points p.2 i

noncomputable def signedSum (p : Path) : ℝ :=
  limUnder atTop (fun n ↦ signedPrefix n p)

theorem signedPrefix_measurable (n : ℕ) : Measurable (signedPrefix n) := by
  unfold signedPrefix
  refine Finset.measurable_fun_sum _ fun i _ ↦ ?_
  refine (sign_measurable.comp ((measurable_pi_apply i).comp measurable_fst)).mul ?_
  unfold points BhattDepth.arrival
  fun_prop

theorem signedSum_measurable : Measurable signedSum :=
  (StronglyMeasurable.limUnder (fun n ↦
    (signedPrefix_measurable n).stronglyMeasurable)).measurable

private noncomputable def coord : ℝ ≃ₗᵢ[ℝ] EuclideanSpace ℝ (Fin 1) :=
  (OrthonormalBasis.singleton (Fin 1) ℝ).repr

private noncomputable def term (u : ℕ → ℝ) (i : ℕ) (s : ℕ → Bool) :=
  coord (sign (s i) * u i)

private theorem term_norm (u : ℕ → ℝ) (i : ℕ) (s : ℕ → Bool) :
    ‖term u i s‖ = |u i| := by
  simp [term, coord.norm_map, Real.norm_eq_abs]

private theorem term_indep (u : ℕ → ℝ) : iIndepFun (term u) signs :=
  iIndepFun_infinitePi (P := fun _ ↦ signLaw (1 / 2))
    (X := fun i b ↦ coord (sign b * u i)) (fun _ ↦ measurable_of_countable _)

private theorem term_mem (u : ℕ → ℝ) (i : ℕ) : MemLp (term u i) 2 signs :=
  MemLp.of_bound ((measurable_of_countable (fun b ↦ coord (sign b * u i))).comp
    (measurable_pi_apply i)).aestronglyMeasurable |u i|
      (ae_of_all _ fun s ↦ (term_norm u i s).le)

private theorem term_mean (u : ℕ → ℝ) (i : ℕ) : ∫ s, term u i s ∂signs = 0 := by
  let f := fun b ↦ coord (sign b * u i)
  have h := measurePreserving_eval_infinitePi (fun _ ↦ signLaw (1 / 2)) i
  have he := integral_map (μ := Measure.infinitePi (fun _ ↦ signLaw (1 / 2)))
    h.measurable.aemeasurable
    (measurable_of_countable f).aestronglyMeasurable
  rw [h.map_eq] at he
  change (∫ s, f (Function.eval i s) ∂Measure.infinitePi (fun _ ↦ signLaw (1 / 2))) = 0
  rw [← he, signLaw, integral_add_measure
    (Integrable.of_finite.smul_measure ENNReal.ofReal_ne_top)
    (Integrable.of_finite.smul_measure ENNReal.ofReal_ne_top),
    integral_smul_measure, integral_smul_measure, integral_dirac, integral_dirac]
  norm_num [f, sign, ENNReal.toReal_ofReal]

private theorem term_sq (u : ℕ → ℝ) (i : ℕ) :
    ∫ s, ‖term u i s‖ ^ 2 ∂signs = (u i) ^ 2 := by
  simp [term_norm]

private theorem sq_summable {x : ℕ → ℝ} (hx : x ∈ good) :
    Summable (fun i ↦ (points x i) ^ 2) := by
  have h := sizes hx
  apply Summable.of_norm_bounded_eventually_nat h.small
  filter_upwards [h.small.tendsto_atTop_zero.eventually (gt_mem_nhds zero_lt_one)] with i hi
  have hp := h.pos i
  have hu : points x i ≤ 1 := by
    by_contra! h'
    have hs := Real.sqrt_le_sqrt h'.le
    rw [Real.sqrt_one] at hs
    exact hi.not_ge (one_le_mul_of_one_le_of_one_le h'.le hs)
  have hsq : points x i ≤ Real.sqrt (points x i) :=
    (Real.le_sqrt hp.le hp.le).mpr (by nlinarith)
  rw [Real.norm_of_nonneg (sq_nonneg _), sq]
  exact mul_le_mul_of_nonneg_left hsq hp.le

private theorem ordered_convergence {x : ℕ → ℝ} (hx : x ∈ good) :
    ∀ᵐ s ∂signs, Tendsto (fun n ↦ signedPrefix n (s, x)) atTop (𝓝 (signedSum (s, x))) := by
  have hk := ae_exists_tendsto_sum_range_of_summable_norm_sq (term_indep (points x))
    (term_mem _) (term_mean _) (by simpa only [term_sq] using sq_summable hx)
  filter_upwards [hk] with s hs
  obtain ⟨v, hv⟩ := hs
  have hlim : Tendsto (fun n ↦ signedPrefix n (s, x)) atTop (𝓝 (coord.symm v)) := by
    simpa only [Function.comp_def, term, map_sum, LinearIsometryEquiv.symm_apply_apply,
      signedPrefix] using (coord.symm.continuous.tendsto _).comp hv
  rwa [signedSum, hlim.limUnder_eq]

/-- The symmetric ordering is the increasing arrival-time ordering. -/
theorem signedSum_ae : ∀ᵐ p ∂law,
    Tendsto (fun n ↦ ∑ i ∈ Finset.range n, sign (p.1 i) * points p.2 i)
      atTop (𝓝 (signedSum p)) := by
  have hm := measurableSet_tendsto_fun (l := atTop) signedPrefix_measurable signedSum_measurable
  apply (Measure.ae_prod_iff_ae_ae hm).mpr
  apply (Measure.ae_ae_comm (p := fun s x ↦
    Tendsto (fun n ↦ signedPrefix n (s, x)) atTop (𝓝 (signedSum (s, x)))) hm).mpr
  filter_upwards [LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae] with x hx
  exact ordered_convergence hx

private theorem signed_bound (u : ℕ → ℝ) (n : ℕ) {ε : ℝ} (hε : 0 < ε) :
    signs.real {s | ε ≤ |∑ i ∈ Finset.range n, sign (s i) * u i|} ≤
      ε⁻¹ ^ 2 * ∑ i ∈ Finset.range n, (u i) ^ 2 := by
  have h := measureReal_exists_le_norm_sum_range_le (term_indep u) (term_mem u)
    (term_mean u) n hε
  simp only [term_sq] at h
  refine le_trans (measureReal_mono ?_) h
  intro s hs
  refine ⟨n, le_rfl, ?_⟩
  simp only [term, ← map_sum, coord.norm_map, Real.norm_eq_abs]
  exact hs

private theorem error_sq {x : ℕ → ℝ} (hx : x ∈ good) :
    Tendsto (fun n : ℕ ↦ ∑ i ∈ Finset.range n, (mag n i x / n - points x i) ^ 2)
      atTop (𝓝 0) := by
  obtain ⟨C, hc, hb⟩ := magnitude_bound hx
  let f (n i : ℕ) := if i < n then (mag n i x / n - points x i) ^ 2 else 0
  have he (i : ℕ) : Tendsto (fun n ↦ f n i) atTop (𝓝 0) := by
    have h := ((magnitude_limit hx i).sub_const (points x i)).pow 2
    rw [sub_self, zero_pow (by decide : 2 ≠ 0)] at h
    exact h.congr' ((eventually_gt_atTop i).mono fun n hn ↦ (ite_eq_left hn).symm)
  have hd : ∀ᶠ n in atTop, ∀ i, ‖f n i‖ ≤ (C+1) ^ 2 * (points x i) ^ 2 := by
    filter_upwards [hb] with n hn i
    unfold f
    split_ifs with hi
    · rw [Real.norm_of_nonneg (sq_nonneg _), ← mul_pow, ← sq_abs]
      refine pow_le_pow_left₀ (abs_nonneg _) ?_ 2
      have h := abs_sub (mag n i x / n) (points x i)
      rw [abs_of_pos ((sizes hx).pos i)] at h
      linarith [hn i hi]
    · rw [norm_zero]
      positivity
  have ht := tendsto_tsum_of_dominated_convergence
    ((sq_summable hx).mul_left ((C+1)^2)) (g := fun _ ↦ 0) he hd
  rw [tsum_zero] at ht
  apply ht.congr
  intro n
  rw [tsum_eq_sum (s := Finset.range n)]
  · exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)
  · exact fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi)

private noncomputable def error (n : ℕ) (p : Path) :=
  (∑ i, obs n p i) / n - signedPrefix n p

private theorem error_measurable (n : ℕ) : Measurable (error n) :=
  ((Finset.measurable_fun_sum _ fun i ↦ fun _ ↦
    (measurable_pi_apply i).comp (obs_measurable n)).div_const _).sub
      (signedPrefix_measurable n)

private theorem error_limit {x : ℕ → ℝ} (hx : x ∈ good) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ signs {s | ε ≤ |error n (s, x)|}) atTop (𝓝 0) := by
  have he (s : ℕ → Bool) (n : ℕ) :
      error n (s, x) = ∑ i ∈ Finset.range n, sign (s i) * (mag n i x / n - points x i) := by
    unfold error signedPrefix obs
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ sign (s i) * mag n i x), Finset.sum_div,
      ← Finset.sum_sub_distrib]
    exact Finset.sum_congr rfl fun i _ ↦ by ring
  have ht := ENNReal.tendsto_ofReal ((error_sq hx).const_mul (ε⁻¹ ^ 2))
  rw [mul_zero, ENNReal.ofReal_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun n ↦ bot_le) fun n ↦ ?_
  simp_rw [he]
  rw [← ENNReal.ofReal_toReal (measure_ne_top signs _)]
  exact ENNReal.ofReal_le_ofReal (signed_bound _ n hε)

private theorem error_small {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ law {p | ε ≤ |error n p|}) atTop (𝓝 0) := by
  let U (n : ℕ) := {p | ε ≤ |error n p|}
  have hu (n : ℕ) : MeasurableSet (U n) :=
    measurableSet_le measurable_const (continuous_abs.measurable.comp (error_measurable n))
  let F (n : ℕ) (x : ℕ → ℝ) := signs ((fun s ↦ (s, x)) ⁻¹' U n)
  have ht : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ F n x) atTop (𝓝 0) := by
    filter_upwards [LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae] with x hx
    exact error_limit hx hε
  have h := tendsto_lintegral_of_dominated_convergence (F := F) (f := fun _ ↦ 0)
    (fun _ ↦ 1) (fun n ↦ measurable_measure_prodMk_right (hu n))
    (fun n ↦ ae_of_all _ fun _ ↦ prob_le_one) (by simp) ht
  simp only [lintegral_zero] at h
  exact h.congr fun n ↦ (Measure.prod_apply_symm (μ := signs) (ν := stdExpSpace) (hu n)).symm

/-- The coupled sample mean uses exactly the signs in the ordered Poisson sum. -/
theorem mean_limit : TendstoInMeasure law (fun n p ↦ (∑ i, obs n p i) / n) atTop signedSum := by
  have hprefix : TendstoInMeasure law signedPrefix atTop signedSum :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (signedPrefix_measurable n).aestronglyMeasurable)
      signedSum_ae
  rw [tendstoInMeasure_iff_norm] at hprefix ⊢
  intro ε hε
  have hh := (error_small (half_pos hε)).add (hprefix _ (half_pos hε))
  rw [zero_add] at hh
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh
    (fun _ ↦ bot_le) fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro p hp
  apply or_iff_not_imp_left.mpr
  intro hn
  change ε / 2 ≤ ‖signedPrefix n p - signedSum p‖
  have h₁ : ‖(∑ i, obs n p i) / n - signedPrefix n p‖ < ε / 2 := by
    rw [Real.norm_eq_abs]
    exact lt_of_not_ge hn
  change ε ≤ ‖(∑ i, obs n p i) / n - signedSum p‖ at hp
  have hdist := dist_triangle ((∑ i, obs n p i) / n) (signedPrefix n p) (signedSum p)
  simp only [dist_eq_norm] at hdist
  linarith only [hp, h₁, hdist]

end Asymptotics.NIGCauchy
