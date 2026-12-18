module

public import Asymptotics.Families.GB2NormalExpansion
public import Asymptotics.Basic.Empirical
public import Asymptotics.Face.BoundProbability
public import Mathlib.Probability.Distributions.Gaussian.Real

set_option linter.style.header false

/-! # Uniform comparison with a polynomial GB2 likelihood

A single Gaussian exponential moment controls all trials in a fixed
neighborhood of the true log mode and curvature scale. This includes
random endpoints of comparisons and arbitrary ratios of the beta shapes.

## Deviations

The observations are standardized logs of excesses. The approximation
is polynomial in the standardized residual and shapes, retaining exact
location and scale. It does not assert localization of the optimizer.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open Face
noncomputable section

def majorant (y : ℝ) := exp 60 * (exp (60*y) + exp (-60*y))

private theorem envelope {M S x h : ℝ} (hM : |M| ≤ 1) (hS : 1 / 2 ≤ S)
    (hh : 0 ≤ h) (hr : x ^ 2 + h ≤ 1) (y : ℝ) :
    env (radius x h) ((y-M)/S) ^ 10 ≤ majorant y := by
  let z := (y-M)/S
  have hS' : 0 < S := by linarith
  have hz : |z| ≤ 2*(1+|y|) := by
    rw [show z = (y-M)/S from rfl,abs_div,abs_of_pos hS',div_le_iff₀ hS']
    have H := mul_le_mul_of_nonneg_left hS (show 0 ≤ 2*(1+|y|) by positivity)
    linarith only [abs_sub y M,hM,H]
  have hR : radius x h ≤ 1 := by
    nlinarith only [radius_sq x hh,hr,sq_nonneg (radius x h - 1)]
  have h1 : env (radius x h) z ≤ exp (6*(1+|y|)) := by
    calc
      _ ≤ exp (2*radius x h*|z|) * exp |z| :=
        mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp |z|]) (exp_pos _).le
      _ ≤ _ := by
        rw [← exp_add,exp_le_exp]
        nlinarith only [hz,mul_le_mul_of_nonneg_right hR (abs_nonneg z)]
  refine (pow_le_pow_left₀ (show 0 ≤ env (radius x h) z by unfold env; positivity) h1 10).trans ?_
  rw [← exp_nat_mul,show (↑(10:ℕ):ℝ)*(6*(1+|y|)) = 60+60*|y| by norm_num; ring,exp_add]
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  rcases le_total 0 y with hy|hy
  · rw [abs_of_nonneg hy]; exact le_add_of_nonneg_right (exp_pos _).le
  rw [abs_of_nonpos hy,mul_neg,← neg_mul]
  exact le_add_of_nonneg_left (exp_pos _).le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

theorem majorant_event (s : IIDSample P N) :
    ∃ K > (0:ℝ), ∀ᶠ i in highProbability P,
      (∑ j ∈ Finset.range i.1, majorant (s.obs j i.2)) ≤ (i.1:ℝ)*K := by
  have hm : Measurable majorant := by unfold majorant; fun_prop
  have hi : Integrable majorant N :=
    ((integrable_exp_mul_gaussianReal 60).add
      (integrable_exp_mul_gaussianReal (-60))).const_mul (exp 60)
  let m := ∫ y, majorant y ∂N
  have hc : TendstoInMeasure P (empiricalMean s majorant) atTop (fun _ ↦ m) := by
    apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae hm hi)
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun j _ ↦ hm.comp_aemeasurable
      (s.law j).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  refine ⟨|m|+1,by positivity,?_⟩
  have he : ∀ᶠ i in highProbability P, |empiricalMean s majorant i.1 i.2-m| < 1 := by
    rw [highProbability_iff]
    simpa only [not_lt,Real.norm_eq_abs] using tendstoInMeasure_iff_norm.mp hc 1 one_pos
  filter_upwards [he, highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i h hi
  have h1 : empiricalMean s majorant i.1 i.2 ≤ |m|+1 := by
    linarith [(abs_lt.mp h).2,le_abs_self m]
  rw [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ (by exact_mod_cast hi : 0 < (i.1:ℝ))] at h1
  exact h1

def approxLog (M S x h y : ℝ) := expansion x h ((y-M)/S) - log S

def totalError {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (w : Ω) (M S x h : ℝ) :=
  ∑ j ∈ Finset.range n,
    (logDensity M S x h (s.obs j w) - approxLog M S x h (s.obs j w))

omit [IsProbabilityMeasure P] in
theorem total_eq {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (w : Ω) (M S x h : ℝ) :
    totalError s n w M S x h =
      ∑ j ∈ Finset.range n, error x h ((s.obs j w-M)/S) := by
  simp [totalError,logDensity,approxLog,error]

private theorem abs_total {n : ℕ} {f g : ℕ → ℝ} {a b K : ℝ} (hb : 0 ≤ b)
    (hg : ∑ j ∈ Finset.range n, g j ≤ (n : ℝ) * K)
    (hf : ∀ j, |f j| ≤ a + b * g j) :
    |∑ j ∈ Finset.range n, f j| ≤ (n : ℝ) * (a + b * K) := by
  refine (Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_le_sum fun i _ ↦ hf i).trans ?_)
  rw [Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  linarith only [mul_le_mul_of_nonneg_left hg hb]

/-- The log likelihood may be replaced by its polynomial in the shapes
both in absolute value and in the comparison to the gamma face at fixed
adjusted log scale. The radius is deterministic and all trials in the
neighborhood are covered on the same event. -/
theorem sample_expansion (s : IIDSample P N) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ M S x h : ℝ,
      |M| ≤ 1 → 1/2 ≤ S → 0 ≤ h → |x|+h < δ →
      let E := totalError s i.1 i.2 M
      |E S x h| ≤ (i.1:ℝ)*ε*(|x|+h)^2 ∧
      |E S x h - E (S*exp (h/2)) x 0| ≤ (i.1:ℝ)*ε*h*(|x|+h) := by
  obtain ⟨K,hK,hE⟩ := majorant_event s
  obtain ⟨C,hC,H⟩ := error_bound
  obtain ⟨δ,hd,D⟩ := adjusted_error (show 0 < ε/2 by positivity)
  let A := C + 37*K
  have hA : 0 < A := by unfold A; positivity
  refine ⟨min 1 (min δ (ε/2/A)),by positivity,?_⟩
  filter_upwards [hE] with i hi
  intro M S x h hm hs hh hr
  let d := |x|+h
  have h0 : 0 ≤ d := by unfold d; positivity
  obtain ⟨h1,hδ,ha⟩ := (show d < 1 ∧ d < δ ∧ d < ε/2/A by simpa [lt_min_iff] using hr)
  have h2 : x^2+h ≤ d := by
    unfold d at *
    nlinarith only [sq_abs x,mul_le_mul_of_nonneg_left
      (show |x| ≤ 1 by linarith only [hh,h1]) (abs_nonneg x)]
  have h3 : d*A ≤ ε/2 := ((lt_div_iff₀ hA).mp ha).le
  have h4 : 36*K*d ≤ ε/2 := by
    unfold A at h3
    nlinarith only [h3,mul_nonneg hC h0,mul_nonneg hK.le h0]
  have h5 := fun y ↦ envelope hm hs hh (h2.trans h1.le) y
  dsimp only
  rw [total_eq,total_eq,← Finset.sum_sub_distrib]
  constructor
  · have hbd (j : ℕ) :
        |error x h ((s.obs j i.2-M)/S)| ≤ C*d^3 + 37*d^3*majorant (s.obs j i.2) := by
      apply (H x h _ hh).trans
      have hy := h5 (s.obs j i.2)
      have hnn : 0 ≤ x^2+h := by positivity
      change _ + 37*d^3*_ ≤ _
      gcongr
    refine (abs_total (by positivity) hi hbd).trans ?_
    rw [show C*d^3+37*d^3*K = d*A*d^2 by unfold A; ring,mul_assoc (i.1:ℝ) ε]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    exact mul_le_mul_of_nonneg_right (by linarith only [he,h3]) (sq_nonneg _)
  have hbd (j : ℕ) :
      |error x h ((s.obs j i.2-M)/S) - error x 0 ((s.obs j i.2-M)/(S*exp (h/2)))| ≤
        h*(ε/2*d) + 36*h*d^2*majorant (s.obs j i.2) := by
    have hz : (s.obs j i.2-M)/(S*exp (h/2)) = exp (-h/2)*((s.obs j i.2-M)/S) := by
      rw [neg_div,exp_neg,div_eq_mul_inv,mul_inv]; ring
    rw [hz]
    apply (D x h _ hh (h2.trans_lt hδ)).trans
    have hy := h5 (s.obs j i.2)
    rw [show h*(ε/2*d)+36*h*d^2*majorant (s.obs j i.2) =
      h*(ε/2*d+36*d^2*majorant (s.obs j i.2)) by ring]
    change h*(_+36*d^2*_) ≤ _
    gcongr
  refine (abs_total (by positivity) hi hbd).trans ?_
  change (i.1:ℝ)*(h*(ε/2*d)+36*h*d^2*K) ≤ (i.1:ℝ)*ε*h*d
  linarith only [mul_le_mul_of_nonneg_left h4 (show 0 ≤ (i.1:ℝ)*h*d by positivity)]

end
end Asymptotics.GB2Normal
end
