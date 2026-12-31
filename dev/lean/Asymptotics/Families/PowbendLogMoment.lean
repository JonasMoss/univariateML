module

public import Asymptotics.Families.PowbendCritical
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# Differentiating the power-bend likelihood in the exponent

Every positive-order moment of log rank used below is finite when the
exponent exceeds one. At cutoff zero, the negative derivative of mean
log rank with respect to the exponent is its strictly positive variance.

## Deviations

This calculation differentiates in the exponent while leaving the cutoff
fixed at a nonnegative value. It requires no rank moment.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

def L (k : ℕ) := log (rank k)
def B (s t : ℝ) := ∑' k, weight (s, t) k * L k
def C (s t : ℝ) := ∑' k, weight (s, t) k * L k * L k
def M (s t : ℝ) := B s t / Z (s, t)
def I (s : ℝ) := C s 0 / Z (s, 0) - M s 0 ^ 2

theorem L_nonneg (k : ℕ) : 0 ≤ L k :=
  log_nonneg (by unfold rank; exact_mod_cast Nat.succ_pos k)

theorem wt_le {a : ℝ} (ha : a ≤ s) (ht : 0 ≤ t) (k : ℕ) :
    weight (s, t) k ≤ weight (a, 0) k := by
  rw [weight, weight, exp_le_exp, potential, potential]
  dsimp
  have h := mul_le_mul_of_nonneg_right ha (L_nonneg k)
  unfold L at h
  linarith [mul_nonneg ht (rank_pos k).le]

theorem wt_rpow (s β : ℝ) (k : ℕ) :
    weight (s, 0) k * rank k ^ β = weight (s-β, 0) k := by
  rw [weight, weight, rpow_def_of_pos (rank_pos k), ← exp_add]
  unfold potential
  congr 1
  ring

theorem wt_L {a : ℝ} (ha : a < s) (ht : 0 ≤ t) (k : ℕ) :
    weight (s, t) k * L k ≤ weight (a, 0) k / (s-a) := by
  have hl : L k * (s-a) ≤ rank k ^ (s-a) := by
    rw [rpow_def_of_pos (rank_pos k)]
    exact le_trans (le_add_of_nonneg_right zero_le_one) (add_one_le_exp _)
  rw [le_div_iff₀ (sub_pos.mpr ha), mul_assoc]
  refine (mul_le_mul (wt_le le_rfl ht k) hl
    (mul_nonneg (L_nonneg k) (sub_nonneg.mpr ha.le)) (weight_pos _ _).le).trans_eq ?_
  rw [wt_rpow, sub_sub_cancel]

theorem sum_B (hs : 1 < s) (ht : 0 ≤ t) :
    Summable (fun k ↦ weight (s, t) k * L k) := by
  obtain ⟨a, ha, ha'⟩ := exists_between hs
  refine Summable.of_norm_bounded
    ((summable_weight (Boundary.valid ha le_rfl)).div_const (s-a)) (fun k ↦ ?_)
  rw [Real.norm_of_nonneg (mul_nonneg (weight_pos _ _).le (L_nonneg k))]
  exact wt_L ha' ht k

theorem sum_C (hs : 1 < s) (ht : 0 ≤ t) :
    Summable (fun k ↦ weight (s, t) k * L k * L k) := by
  obtain ⟨a, ha, ha'⟩ := exists_between hs
  refine Summable.of_norm_bounded ((sum_B ha le_rfl).div_const (s-a)) (fun k ↦ ?_)
  rw [Real.norm_of_nonneg (mul_nonneg
    (mul_nonneg (weight_pos _ _).le (L_nonneg k)) (L_nonneg k))]
  exact (mul_le_mul_of_nonneg_right (wt_L ha' ht k) (L_nonneg _)).trans_eq
    (div_mul_eq_mul_div _ _ _)

theorem deriv_atom (s t : ℝ) (k : ℕ) :
    HasDerivAt (fun a ↦ weight (a, t) k) (-(weight (s, t) k * L k)) s := by
  have h := (((hasDerivAt_id' s).neg.mul_const (L k)).sub_const (t * rank k)).exp
  simpa [weight, potential, L] using h

private theorem derivative {f : ℕ → ℝ} (hs : 1 < s) (ht : 0 ≤ t)
    (hf : ∀ k, 0 ≤ f k)
    (h1 : ∀ a, 1 < a → Summable (fun k ↦ weight (a, t) k * f k))
    (h2 : ∀ a, 1 < a → Summable (fun k ↦ weight (a, 0) k * L k * f k)) :
    HasDerivAt (fun a ↦ ∑' k, weight (a, t) k * f k)
      (-(∑' k, weight (s, t) k * L k * f k)) s := by
  obtain ⟨a, ha, ha'⟩ := exists_between hs
  let g (k : ℕ) (r : ℝ) := weight (r, t) k * f k
  let g' (k : ℕ) (r : ℝ) := -(weight (r, t) k * L k * f k)
  have hg (k : ℕ) (r : ℝ) : HasDerivAt (g k) (g' k r) r := by
    simpa [g, g'] using (deriv_atom r t k).mul_const (f k)
  let F (r : ℝ) (k : ℕ) := _root_.slope (g k) s r
  have hbd : ∀ᶠ r in 𝓝[≠] s, ∀ k, ‖F r k‖ ≤ weight (a, 0) k * L k * f k := by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (Ioi_mem_nhds ha')] with r hr hr'
    intro k
    have hh {u v : ℝ} (hu : a < u) (hv : u < v) :
        ‖_root_.slope (g k) u v‖ ≤ weight (a, 0) k * L k * f k := by
      obtain ⟨c, hc, he⟩ := exists_hasDerivAt_eq_slope (g k) (g' k) hv
        (fun x _ ↦ (hg k x).continuousAt.continuousWithinAt) (fun x _ ↦ hg k x)
      rw [slope_def_field, ← he, show g' k c = -(weight (c, t) k * L k * f k) by rfl,
        norm_neg, Real.norm_of_nonneg (mul_nonneg
          (mul_nonneg (weight_pos _ _).le (L_nonneg k)) (hf k))]
      exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
        (wt_le (hu.trans hc.1).le ht k) (L_nonneg k)) (hf k)
    unfold F
    rcases lt_or_gt_of_ne (show r ≠ s from hr) with h|h
    · rw [slope_comm]
      exact hh hr' h
    · exact hh ha' h
  have hlim (k : ℕ) : Tendsto (fun r ↦ F r k) (𝓝[≠] s) (𝓝 (g' k s)) :=
    hasDerivAt_iff_tendsto_slope.mp (hg k s)
  have h := tendsto_tsum_of_dominated_convergence (h2 a ha) hlim hbd
  simp only [g', tsum_neg] at h
  apply hasDerivAt_iff_tendsto_slope.mpr
  refine h.congr' ?_
  filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds hs)] with r hr
  simp only [F, g, slope_def_field, tsum_div_const]
  rw [(h1 r hr).tsum_sub (h1 s hs)]

theorem deriv_Z (hs : 1 < s) (ht : 0 ≤ t) :
    HasDerivAt (fun a ↦ Z (a, t)) (-B s t) s := by
  simpa only [mul_one, Z, B] using derivative (f := fun _ ↦ 1) hs ht (fun _ ↦ zero_le_one)
    (fun _ ha ↦ by simpa using summable_weight (Boundary.valid ha ht))
    (fun _ ha ↦ by simpa using sum_B ha le_rfl)

theorem deriv_M (hs : 1 < s) : HasDerivAt (fun a ↦ M a 0) (-I s) s := by
  have h := derivative (f := L) hs le_rfl L_nonneg
    (fun _ ha ↦ sum_B ha le_rfl) (fun _ ha ↦ sum_C ha le_rfl)
  have hz := (Z_pos (Boundary.valid hs le_rfl)).ne'
  have hb : HasDerivAt (fun a ↦ B a 0) (-C s 0) s := h
  unfold I M
  convert (hb.div (deriv_Z hs le_rfl) hz) using 1
  field_simp
  ring

def total (x : Fin n → ℕ) := ∑ i, L (x i)

theorem deriv_ll (hs : 1 < s) (ht : 0 ≤ t) (x : Fin n → ℕ) :
    HasDerivAt (fun a ↦ logLik x (a, t)) (n * M s t - total x) s := by
  have he : (fun a ↦ logLik x (a, t)) =
      fun a ↦ -a * total x - t * Boundary.total x - n * log (Z (a, t)) := by
    ext a
    simp [logLik, logMass, potential, Finset.sum_sub_distrib, total, L, Boundary.total,
      Finset.mul_sum]
  rw [he]
  have hd := (deriv_Z hs ht).log (Z_pos (Boundary.valid hs ht)).ne'
  convert (((hasDerivAt_id' s).neg.mul_const (total x)).sub_const (t * Boundary.total x)).sub
    (hd.const_mul (n:ℝ)) using 1
  unfold M
  ring

theorem score_zero (hs : 1 < s) (ht : 0 ≤ t) (x : Fin n → ℕ)
    (hm : IsMaxOn (logLik x) domain (s, t)) : n * M s t = total x := by
  have h : IsLocalMax (fun a ↦ logLik x (a, t)) s := by
    filter_upwards [Ioi_mem_nhds hs] with a ha
    exact hm (Boundary.valid ha ht)
  exact sub_eq_zero.mp (h.hasDerivAt_eq_zero (deriv_ll hs ht x))

theorem log_L2 (hs : 1 < s) : MemLp L 2 (law (s, 0)) := by
  let _ := prob (Boundary.valid hs le_rfl)
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [← Measure.sum_smul_dirac (law (s, 0))]
  apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
  have he (k : ℕ) : ((law (s, 0)) {k}).toReal * ‖L k ^ 2‖ =
      weight (s, 0) k * L k * L k / Z (s, 0) := by
    change (law (s, 0)).real {k} * _ = _
    rw [Real.norm_of_nonneg (sq_nonneg _), Boundary.rank_mass hs]
    ring
  simp_rw [he]
  exact (sum_C hs le_rfl).div_const _

theorem log_mean (hs : 1 < s) : (∫ k, L k ∂law (s, 0)) = M s 0 := by
  let _ := prob (Boundary.valid hs le_rfl)
  rw [integral_countable ((log_L2 hs).integrable (by norm_num)), M, B, ← tsum_div_const]
  refine tsum_congr (fun k ↦ ?_)
  rw [smul_eq_mul, Boundary.rank_mass hs, div_mul_eq_mul_div]

theorem log_var (hs : 1 < s) : Var[L; law (s, 0)] = I s := by
  let _ := prob (Boundary.valid hs le_rfl)
  have hi := (memLp_two_iff_integrable_sq
    (log_L2 hs).aestronglyMeasurable).mp (log_L2 hs)
  rw [variance_eq_sub (log_L2 hs), log_mean hs, I]
  congr 1
  change (∫ k, L k ^ 2 ∂law (s, 0)) = _
  rw [integral_countable hi, C, ← tsum_div_const]
  refine tsum_congr fun k ↦ ?_
  rw [smul_eq_mul, Boundary.rank_mass hs]
  ring

theorem I_pos (hs : 1 < s) : 0 < I s := by
  let _ := prob (Boundary.valid hs le_rfl)
  rw [← log_var hs]
  apply lt_of_le_of_ne (variance_nonneg _ _)
  intro hz
  have h := ae_eq_integral_of_variance_eq_zero (log_L2 hs) hz.symm
  have he (k : ℕ) : L k = ∫ i, L i ∂law (s, 0) := by
    by_contra hn
    rw [ae_iff] at h
    have hl : law (s, 0) {k} = 0 := measure_mono_null (singleton_subset_iff.mpr hn) h
    rw [singleton_mass, ENNReal.ofReal_eq_zero] at hl
    exact hl.not_gt (exp_pos _)
  exact (slope_pos 0).ne' (sub_eq_zero.mpr ((he 1).trans (he 0).symm))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def score (sample : IIDSample P (law (s, 0))) (n : ℕ) (ω : Ω) : ℝ :=
  (sqrt (n:ℝ))⁻¹ * (total (data sample n ω) - n * M s 0)

theorem log_clt [IsProbabilityMeasure P] (sample : IIDSample P (law (s, 0))) (hs : 1 < s) :
    TendstoInDistribution (score sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (I s).toNNReal) := by
  let X (i : ℕ) := L ∘ sample.obs i
  have hm : Measurable L := Measurable.of_discrete
  have hind : iIndepFun X P := sample.independent.comp (fun _ ↦ L) (fun _ ↦ hm)
  have hid (i : ℕ) : IdentDistrib (X i) (X 0) P P := (sample.identDistrib i 0).comp hm
  have hbase : IdentDistrib (X 0) L P (law (s, 0)) :=
    ((sample.law 0).identDistrib HasLaw.id).comp hm
  have hvar : Var[X 0; P] = I s := hbase.variance_eq.trans (log_var hs)
  have hm0 : (∫ ω, X 0 ω ∂P) = M s 0 := hbase.integral_eq.trans (log_mean hs)
  have hclt := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (HasLaw.id (μ := gaussianReal 0 Var[X 0; P].toNNReal))
    ((sample.law 0).memLp_comp (log_L2 hs)) hind hid
  rw [hvar, hm0] at hclt
  refine hclt.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) EventuallyEq.rfl
  simp only [score, total, data, X, Function.comp_apply]
  rw [← Fin.sum_univ_eq_sum_range]

end
end Asymptotics.Powbend.Singular

end
