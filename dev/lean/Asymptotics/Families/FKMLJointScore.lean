module

public import Asymptotics.Families.FKMLFractionalProbe
public import Asymptotics.Families.FKMLFractionalMean
import all Asymptotics.Families.FKMLFractionalMean
import all Asymptotics.Families.FKMLFractionalProbe
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-endpoint shape scores for fractional FKML

The two shapes vary with both endpoints fixed. Differentiating the
quantile equation gives a probability displacement. Its derivative
in the probability coordinate is the likelihood score. Reflection
interchanges the two shapes.

## Deviations
These assertions concern the score under the true law. They do not
control the likelihood remainder at a random fit.
-/

@[expose] public section
noncomputable section

open Real MeasureTheory Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {t r p : ℝ}

def numerator (t r p : ℝ) :=
  (p^t + (1-p)^r - 1)/(t+r) - p^t * log p

/-- Change of the CDF under an infinitesimal increase in the left shape. -/
def flux (t r p : ℝ) := numerator t r p / jac t r p

def component (t r p : ℝ) :=
  -r/(t*(t+r)) - p^(t-1)/(p^(t-1)+(1-p)^(r-1)) * log p +
    numerator t r p * FKMLFractionalDensity.score t r p

/-- The two shape scores, evaluated at the true quantile. -/
def score (t r p : ℝ) := (component t r p, component r t (1-p))

theorem measurable_score (t r : ℝ) : Measurable (score t r) := by
  unfold score component numerator FKMLFractionalDensity.score
  fun_prop

theorem flux_deriv (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (flux t r) (component t r p) p := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hid := hasDerivAt_id' p
  have hv := hid.const_sub 1
  have hD := (hid.rpow_const (p := t-1) (.inl hx.ne')).add
    (hv.rpow_const (p := r-1) (.inl hy.ne'))
  have h1 := hid.rpow_const (p := t) (.inl hx.ne')
  have h2 := hv.rpow_const (p := r) (.inl hy.ne')
  have hn := (((h1.add h2).sub_const 1).div_const (t+r)).sub (h1.mul (hid.log hx.ne'))
  have hd := hn.div (hD.const_mul t) (jac_pos (r := r) ht hp).ne'
  convert hd using 1
  · rfl
  simp only [component, numerator, FKMLFractionalDensity.score,
    Pi.mul_apply, Pi.add_apply, Pi.sub_apply, one_mul, neg_mul, show t-1-1=t-2 by ring,
    show r-1-1=r-2 by ring, Real.rpow_sub_one hx.ne' t]
  field_simp
  ring

/-- Interior range for shape differentiation on both sides of one half. -/
abbrev ShapeRange := Ioo (1 / 3 : ℝ) 1

theorem inShapeRange {a : ℝ} (h : a ∈ Ioo (1 / 2 : ℝ) 1) : a ∈ ShapeRange :=
  ⟨by linarith [h.1],h.2⟩

private theorem numerator_aux {M : ℝ} (hm : 0 < M) (hsum : 1 ≤ M*(t+r)) (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 ≤ numerator t r p ∧ numerator t r p ≤ (M+|log p|)*p^t ∧
      numerator t r p ≤ (M+2+2*|log p|)*(1-p)^r := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha := self_le_rpow_of_le_one hx.le hp.2.le ht.2.le
  have hb := self_le_rpow_of_le_one hy.le (show 1-p ≤ 1 by linarith) hr.2.le
  have hc := rpow_le_one hx.le hp.2.le ht0.le
  have hd := rpow_le_one hy.le (show 1-p ≤ 1 by linarith) hr0.le
  have hs : 0 ≤ p^t + (1-p)^r - 1 := by linarith
  have he : (p^t + (1-p)^r - 1)/(t+r) ≤ M*(p^t + (1-p)^r - 1) := by
    rw [div_le_iff₀ (by positivity),mul_right_comm]
    exact le_mul_of_one_le_left hs hsum
  have he₁ := mul_le_mul_of_nonneg_left hc hm.le
  have he₂ := mul_le_mul_of_nonneg_left hd hm.le
  have hl := log_nonpos hx.le hp.2.le
  unfold numerator
  rw [abs_of_nonpos hl]
  refine ⟨sub_nonneg.mpr ((mul_nonpos_of_nonneg_of_nonpos (by positivity) hl).trans
    (div_nonneg hs (by positivity))), by linarith, ?_⟩
  have hlog : p^t * (-log p) ≤ (2+2*(-log p))*(1-p)^r := by
    rcases le_total p (1/2) with h | h
    · have h₁ : p^t ≤ 2*(1-p)^r := by linarith
      nlinarith [mul_le_mul_of_nonneg_right h₁ (neg_nonneg.mpr hl)]
    · have h₁ := log_le_sub_one_of_pos (inv_pos.mpr hx)
      rw [log_inv, inv_eq_one_div, le_sub_iff_add_le, le_div_iff₀ hx] at h₁
      have h₂ : -log p ≤ 2*(1-p)^r := by nlinarith
      exact mul_le_mul_of_nonneg_right hc (neg_nonneg.mpr hl) |>.trans
        (by nlinarith [mul_nonpos_of_nonpos_of_nonneg hl (Real.rpow_nonneg hy.le r)])
  linarith

theorem numerator_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 ≤ numerator t r p ∧ numerator t r p ≤ (2+|log p|)*p^t ∧
      numerator t r p ≤ (4+2*|log p|)*(1-p)^r := by
  simpa only [show (2:ℝ)+2=4 by norm_num] using
    numerator_aux (M := 2) (by norm_num) (by linarith [ht.1,hr.1]) ht hr hp

private theorem component_aux {M A B C : ℝ} (hm : 0 < M) (hsum : 1 ≤ M*(t+r))
    (ha' : r ≤ A*(t*(t+r))) (hb' : M+M+2 ≤ B*t) (hc' : 3 ≤ C*t)
    (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |component t r p| ≤ A+B+(C+1)*|log p| := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ht1 := sub_pos.mpr ht.2
  have hr1 := sub_pos.mpr hr.2
  let D := p^(t-1)+(1-p)^(r-1)
  have hd : 0 < D := by unfold D; positivity
  have h₁ : |-r/(t*(t+r))| ≤ A := by
    rw [abs_div,abs_neg,abs_of_pos hr0,abs_of_pos (by positivity),div_le_iff₀ (by positivity)]
    exact ha'
  have h₂ : |p^(t-1)/D * log p| ≤ |log p| := by
    rw [abs_mul,abs_of_pos (by positivity : 0 < p^(t-1)/D)]
    exact mul_le_of_le_one_left (abs_nonneg _) ((div_le_one hd).mpr
      (le_add_of_nonneg_right (by positivity)))
  have ha := term_bound (D := D) ⟨ht0,ht.2⟩ hx (le_add_of_nonneg_right (by positivity))
  have hb := term_bound (D := D) ⟨hr0,hr.2⟩ hy (le_add_of_nonneg_left (by positivity))
  rw [rpow_neg hx.le, ← div_eq_mul_inv] at ha
  rw [rpow_neg hy.le, ← div_eq_mul_inv] at hb
  obtain ⟨hn,hn₁,hn₂⟩ := numerator_aux hm hsum ht hr hp
  have h₃ : |numerator t r p * FKMLFractionalDensity.score t r p| ≤ B+C*|log p| := by
    have h := abs_sub ((1-t)*p^(t-2)) ((1-r)*(1-p)^(r-2))
    rw [abs_of_pos (by positivity : 0 < (1-t)*p^(t-2)),
      abs_of_pos (by positivity : 0 < (1-r)*(1-p)^(r-2))] at h
    unfold FKMLFractionalDensity.score
    rw [abs_mul,abs_of_nonneg hn,abs_div,abs_of_pos (by positivity : 0 < t*D^2),
      ← mul_div_assoc,div_le_iff₀ (by positivity)]
    refine (mul_le_mul_of_nonneg_left (h.trans (add_le_add ha hb)) hn).trans ?_
    rw [mul_add, ← mul_div_assoc, ← mul_div_assoc]
    have aux (x c : ℝ) (hx : 0 < x) (hc : numerator t r p ≤ c*x) :
        numerator t r p * D^2 / x ≤ c * D^2 := by
      rw [div_le_iff₀ hx,mul_right_comm c]
      exact mul_le_mul_of_nonneg_right hc (sq_nonneg _)
    refine (add_le_add (aux _ _ (by positivity) hn₁) (aux _ _ (by positivity) hn₂)).trans ?_
    rw [← add_mul, ← mul_assoc]
    exact mul_le_mul_of_nonneg_right (by linarith [mul_le_mul_of_nonneg_right hc' (abs_nonneg (log p))]) (sq_nonneg _)
  unfold component
  refine (abs_add_le _ _).trans ((add_le_add (abs_sub _ _) le_rfl).trans ?_)
  linarith

theorem component_bound_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : |component t r p| ≤ 10+7*|log p| := by
  have h := component_aux (t := t) (r := r) (M := 1) (A := 2) (B := 8) (C := 6) (by norm_num)
    (by linarith [ht.1,hr.1]) (by nlinarith [ht.1,hr.1,hr.2]) (by linarith [ht.1])
    (by linarith [ht.1]) ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2⟩ hp
  linarith

theorem component_bound_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) : |component t r p| ≤ 21+10*|log p| := by
  have h := component_aux (t := t) (r := r) (M := 2) (A := 3) (B := 18) (C := 9)
    (by norm_num) (by linarith [ht.1,hr.1]) (by nlinarith [ht.1,hr.1])
    (by linarith [ht.1]) (by linarith [ht.1]) ht hr hp
  linarith

private theorem log_memLp : MemLp log 2 unitLaw := by
  have hi : Integrable (fun x : ℝ ↦ x ^ (-(1/2:ℝ))) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by norm_num)
  apply (memLp_two_iff_integrable_sq Real.measurable_log.aestronglyMeasurable).mpr
  refine (hi.const_mul 16).mono' (by fun_prop) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have h := log_le_sub_one_of_pos (rpow_pos_of_pos hp.1 (-(1/4:ℝ)))
  rw [log_rpow hp.1] at h
  have hl := neg_nonneg.mpr (log_nonpos hp.1.le hp.2.le)
  have h' := pow_le_pow_left₀ hl (show -log p ≤ 4*p^(-(1/4:ℝ)) by linarith) 2
  rw [neg_sq,mul_pow,← rpow_mul_natCast hp.1.le] at h'
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  norm_num at h' ⊢
  exact h'

theorem component_memLp_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    MemLp (component t r) 2 unitLaw := by
  apply ((memLp_const (21:ℝ)).add (log_memLp.abs.const_mul 10)).mono'
    (measurable_score t r).fst.aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
  rw [Real.norm_eq_abs]
  exact component_bound_wide ht hr hx

private theorem flip : MeasurePreserving (fun p : ℝ ↦ 1-p) unitLaw unitLaw := by
  have hm := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1-x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1 - x ∧ 1 - x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  rw [he] at hm
  exact hm

theorem score_memLp_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    MemLp (score t r) 2 unitLaw := by
  apply ((component_memLp_wide ht hr).norm.add
    ((component_memLp_wide hr ht).comp_measurePreserving flip).norm).mono'
      (measurable_score t r).aestronglyMeasurable
  filter_upwards with p
  rw [Prod.norm_def]
  exact max_le (le_add_of_nonneg_right (norm_nonneg _)) (le_add_of_nonneg_left (norm_nonneg _))

private theorem flux_zero (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    {F : Filter ℝ} (hf : Ioo (0 : ℝ) 1 ∈ F)
    (hn : Tendsto (numerator t r) F (𝓝 0)) : Tendsto (flux t r) F (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := hn.div_const t
  rw [zero_div] at h
  refine squeeze_zero' ?_ ?_ h
  · filter_upwards [hf] with p hp
    exact div_nonneg (numerator_wide ht hr hp).1 (jac_pos ht0 hp).le
  · filter_upwards [hf] with p hp
    apply div_le_div_of_nonneg_left (numerator_wide ht hr hp).1 ht0
    apply le_mul_of_one_le_right ht0.le
    exact le_add_of_le_of_nonneg
      (one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le (sub_nonpos.mpr ht.2.le))
      (rpow_nonneg (sub_nonneg.mpr hp.2.le) _)

private theorem flux_left (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    Tendsto (flux t r) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h1 := hx.rpow_const (p := t) (.inr ht0.le)
  have h2 := ((tendsto_const_nhds (x := (1:ℝ))).sub hx).rpow_const (p := r) (.inl (by simp))
  have h3 := (((h1.add h2).sub_const 1).div_const (t+r)).sub
    (tendsto_log_mul_rpow_nhdsGT_zero ht0)
  simp only [Real.zero_rpow ht0.ne',sub_zero,Real.one_rpow,zero_add,sub_self,zero_div] at h3
  apply flux_zero ht hr (Ioo_mem_nhdsGT zero_lt_one)
  exact h3.congr (fun x ↦ by unfold numerator; rw [mul_comm (log x)])

private theorem flux_right (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    Tendsto (flux t r) (𝓝[<] 1) (𝓝 0) := by
  have hr0 : 0 < r := by linarith [hr.1]
  have hc : ContinuousAt (numerator t r) 1 := by
    unfold numerator
    fun_prop (disch := first | positivity | exact hr0.le | norm_num)
  apply flux_zero ht hr (Ioo_mem_nhdsLT zero_lt_one)
  simpa [numerator,Real.zero_rpow hr0.ne'] using
    hc.continuousWithinAt (s := Iio (1:ℝ)) |>.tendsto

/-- Accumulated shape score through an interior quantile. -/
def displacement (t r p : ℝ) := (flux t r p, -flux r t (1-p))

theorem displacement_deriv (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (displacement t r) (score t r p) p := by
  have h := flux_deriv hr ht (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
  have h' := (h.comp p ((hasDerivAt_id' p).const_sub 1)).neg
  simp only [mul_neg, mul_one,neg_neg] at h'
  exact (flux_deriv ht hr hp).prodMk h'

theorem score_integral_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioc (0 : ℝ) 1) :
    (∫ u in Ioo 0 p, score t r u) = displacement t r p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hl : Tendsto (displacement t r) (𝓝[>] 0) (𝓝 0) := by
    have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[>] 0) (𝓝[<] 1) := by
      rw [tendsto_nhdsWithin_iff]; constructor
      · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
          (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
      · filter_upwards [self_mem_nhdsWithin] with x hx using sub_lt_self _ hx
    have h := (flux_right hr ht).comp hf
    exact (flux_left ht hr).prodMk_nhds (by simpa using h.neg)
  have hu : Tendsto (displacement t r) (𝓝[<] p) (𝓝 (displacement t r p)) := by
    rcases hp.2.eq_or_lt with he|he
    · subst p
      have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
        rw [tendsto_nhdsWithin_iff]; constructor
        · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
            (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
        · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
      have h := (flux_left hr ht).comp hf
      have hz : displacement t r 1 = 0 := by
        simp [displacement,flux,numerator,Real.zero_rpow hr0.ne']
      rw [hz]
      exact (flux_right ht hr).prodMk_nhds (by simpa using h.neg)
    · exact (displacement_deriv ht0 hr0 ⟨hp.1,he⟩).continuousAt.continuousWithinAt.tendsto
  have hi : IntervalIntegrable (score t r) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (score t r) (Ioo 0 1) volume from
      (score_memLp_wide ht hr).integrable (by norm_num)).mono_set (Ioo_subset_Ioo le_rfl hp.2)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
    (fun u hu ↦ displacement_deriv ht0 hr0 ⟨hu.1,hu.2.trans_le hp.2⟩) hi hl hu
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo,sub_zero] at h

theorem score_mean_wide (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) :
    ∫ u, score t r u ∂unitLaw = 0 := by
  have hr0 : 0 < r := by linarith [hr.1]
  rw [unitLaw,score_integral_wide ht hr ⟨zero_lt_one,le_rfl⟩]
  simp [displacement,flux,numerator,Real.zero_rpow hr0.ne']

theorem component_memLp_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    MemLp (component t r) 2 unitLaw := by
  exact component_memLp_wide ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2⟩

theorem score_memLp_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    MemLp (score t r) 2 unitLaw := by
  exact score_memLp_wide ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2⟩

theorem score_integral_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) 1) :
    (∫ u in Ioo 0 p, score t r u) = displacement t r p := by
  exact score_integral_wide ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2⟩ hp

theorem score_mean_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    ∫ u, score t r u ∂unitLaw = 0 := by
  exact score_mean_wide ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2⟩

private theorem separates (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    {w : ℝ × ℝ} (he : ∀ p ∈ Ioo (0 : ℝ) 1,
      w.1 * flux t r p - w.2 * flux r t (1 - p) = 0) : w = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let B := (w.1/t-w.2/r)/(t+r)
  let D := -(w.1/t)
  let E := w.2/r
  have h := singular (B := B) (D := D)
    (f := fun p : ℝ ↦ B - (1-p)^r * (B + E * log (1-p))) ⟨ht0,ht.2⟩
    (by fun_prop (disch := norm_num))
  have hz : D = 0 ∧ B = 0 := by
    suffices hh : ∀ x ∈ Ioo (0:ℝ) 1,
        B - (1-x)^r * (B + E * log (1-x)) = x^t * (B + D * log x) from
      ⟨(h hh).1,(h hh).2.1⟩
    intro x hx
    have hx0 := hx.1
    have hx1 := sub_pos.mpr hx.2
    have hj := he x hx
    simp only [flux, numerator, jac, sub_sub_cancel, add_comm r t, add_comm ((1-x)^(r-1))] at hj
    unfold B D E
    field_simp at hj ⊢
    linear_combination -hj
  have h1 := (div_eq_zero_iff.mp (neg_eq_zero.mp hz.1)).resolve_right ht0.ne'
  have h2 := (div_eq_zero_iff.mp hz.2).resolve_right (by positivity)
  rw [h1,zero_div,zero_sub,neg_eq_zero] at h2
  exact Prod.ext h1 ((div_eq_zero_iff.mp h2).resolve_right hr0.ne')

theorem projected_memLp_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) (w : ℝ × ℝ) :
    MemLp (fun u ↦ w.1 * (score t r u).1 + w.2 * (score t r u).2) 2 unitLaw :=
  ((component_memLp_closed ht hr).const_mul w.1).add
    (((component_memLp_closed hr ht).comp_measurePreserving flip).const_mul w.2)

theorem information_pos_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    {w : ℝ × ℝ} (hw : w ≠ 0) :
    0 < ∫ u, (w.1 * (score t r u).1 + w.2 * (score t r u).2)^2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (projected_memLp_closed ht hr w).integrable_sq).mp hz
  apply hw
  apply separates ht hr
  intro p hp
  have hi : Integrable (score t r) (volume.restrict (Ioo 0 p)) :=
    (score_memLp_closed ht hr).integrable (by norm_num) |>.mono_measure
      (Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl)
  have hz' : (∫ u in Ioo 0 p, w.1 * (score t r u).1 + w.2 * (score t r u).2) = 0 := by
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 p) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl) he] with u hu
    exact sq_eq_zero_iff.mp hu
  rw [integral_add (hi.fst.const_mul _) (hi.snd.const_mul _), integral_const_mul,
    integral_const_mul, ← fst_integral hi, ← snd_integral hi,
    score_integral_closed ht hr ⟨hp.1,hp.2.le⟩] at hz'
  simpa [displacement,sub_eq_add_neg] using hz'

theorem component_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |component t r p| ≤ 10+7*|log p| :=
  component_bound_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩ hp

theorem component_memLp (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    MemLp (component t r) 2 unitLaw :=
  component_memLp_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

theorem score_memLp (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    MemLp (score t r) 2 unitLaw :=
  score_memLp_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

theorem score_integral (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) 1) :
    (∫ u in Ioo 0 p, score t r u) = displacement t r p :=
  score_integral_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩ hp

theorem score_mean (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∫ u, score t r u ∂unitLaw = 0 :=
  score_mean_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

theorem projected_memLp (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (w : ℝ × ℝ) :
    MemLp (fun u ↦ w.1 * (score t r u).1 + w.2 * (score t r u).2) 2 unitLaw :=
  projected_memLp_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩ w

theorem information_pos (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {w : ℝ × ℝ} (hw : w ≠ 0) :
    0 < ∫ u, (w.1 * (score t r u).1 + w.2 * (score t r u).2)^2 ∂unitLaw :=
  information_pos_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩ hw

end Asymptotics.FKMLJoint
