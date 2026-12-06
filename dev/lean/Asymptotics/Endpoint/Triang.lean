module

public import Asymptotics.Basic.Limit
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

abbrev Param := ℝ × ℝ × ℝ

@[expose] def domain : Set Param :=
  {p | p.1 < p.2.1 ∧ p.1 ≤ p.2.2 ∧ p.2.2 ≤ p.2.1}

@[expose] noncomputable def density (p : Param) (x : ℝ) : ℝ :=
  if x < p.1 ∨ p.2.1 < x then 0 else
  if x = p.2.2 then 2 / (p.2.1-p.1) else
  if x < p.2.2 then 2 / (p.2.1-p.1) * ((x-p.1)/(p.2.2-p.1))
  else 2 / (p.2.1-p.1) * ((p.2.1-x)/(p.2.1-p.2.2))

theorem density_bounds {p : Param} (hp : p ∈ domain) (x : ℝ) :
    0 ≤ density p x ∧ density p x ≤ 2/(p.2.1-p.1) := by
  obtain ⟨hw,ha,hb⟩ := hp
  have hw' : 0 < 2/(p.2.1-p.1) := by positivity
  unfold density
  split
  · exact ⟨le_rfl,hw'.le⟩
  rename_i hx
  push Not at hx
  split
  · exact ⟨hw'.le,le_rfl⟩
  rename_i hc
  split
  · rename_i hl
    have h : 0 < p.2.2-p.1 := by linarith
    exact ⟨mul_nonneg hw'.le (div_nonneg (by linarith) h.le),
      mul_le_of_le_one_right hw'.le ((div_le_one₀ h).mpr (by linarith))⟩
  · rename_i hr
    have hs : p.2.2 < x := lt_of_le_of_ne (le_of_not_gt hr) (Ne.symm hc)
    have h : 0 < p.2.1-p.2.2 := by linarith
    exact ⟨mul_nonneg hw'.le (div_nonneg (by linarith) h.le),
      mul_le_of_le_one_right hw'.le ((div_le_one₀ h).mpr (by linarith))⟩

theorem density_measurable (p : Param) : Measurable (density p) := by
  unfold density
  apply Measurable.ite (measurableSet_lt measurable_id measurable_const |>.union (measurableSet_lt measurable_const measurable_id)) measurable_const
  apply Measurable.ite (measurableSet_eq_fun measurable_id measurable_const) measurable_const
  exact Measurable.ite (measurableSet_lt measurable_id measurable_const) (by fun_prop) (by fun_prop)

@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density p x))

@[expose] noncomputable def likelihood {n : ℕ} (x : Fin n → ℝ) (p : Param) :=
  ∏ i, density p (x i)

theorem likelihood_upper {n : ℕ} (x : Fin n → ℝ) {p : Param} (hp : p ∈ domain) :
    likelihood x p ≤ (2/(p.2.1-p.1))^n := by
  unfold likelihood
  calc
    _ ≤ ∏ _ : Fin n, 2/(p.2.1-p.1) :=
      Finset.prod_le_prod₀ (fun i _ ↦ (density_bounds hp (x i)).1) (fun i _ ↦ (density_bounds hp (x i)).2)
    _ = _ := by simp [div_pow]

theorem feasible_of_positive {n : ℕ} {x : Fin n → ℝ} {p : Param}
    (h : 0 < likelihood x p) (i : Fin n) : p.1 ≤ x i ∧ x i ≤ p.2.1 := by
  by_contra hn
  have hz : density p (x i) = 0 := by
    unfold density
    rw [ite_eq_left (by by_contra hh; push Not at hh; exact hn hh)]
  have hp : likelihood x p = 0 :=
    Finset.prod_eq_zero (Finset.mem_univ i) hz
  linarith

/-- The one-sided mode score signs imply the count bracket. -/
theorem mode_count_bracket {a b c N L R : ℝ}
    (ha : a < c) (hb : c < b) (hn : 0 < N)
    (hl : 0 ≤ -L/(c-a)+(N-L)/(b-c))
    (hr : -R/(c-a)+(N-R)/(b-c) ≤ 0) :
    L/N ≤ (c-a)/(b-a) ∧ (c-a)/(b-a) ≤ R/N := by
  have hca : 0 < c-a := by linarith
  have hbc : 0 < b-c := by linarith
  have hba : 0 < b-a := by linarith
  have h := mul_nonneg hl (mul_nonneg hca.le hbc.le)
  have h' := mul_nonpos_of_nonpos_of_nonneg hr (mul_nonneg hca.le hbc.le)
  field_simp at h h'
  constructor
  · rw [div_le_div_iff₀ hn hba]
    nlinarith
  · rw [div_le_div_iff₀ hba hn]
    nlinarith

theorem mode_cdf_bound {a b c N L R : ℝ}
    (ha : a < c) (hb : c < b) (hn : 0 < N)
    (hl : 0 ≤ -L/(c-a)+(N-L)/(b-c))
    (hr : -R/(c-a)+(N-R)/(b-c) ≤ 0) (hcount : R-L ≤ 1) :
    |R/N-(c-a)/(b-a)| ≤ 1/N := by
  obtain ⟨hL,hR⟩ := mode_count_bracket ha hb hn hl hr
  rw [abs_of_nonneg (sub_nonneg.mpr hR)]
  calc
    _ ≤ R/N-L/N := by linarith
    _ = (R-L)/N := by ring
    _ ≤ _ := div_le_div_of_nonneg_right hcount hn.le

@[expose] noncomputable def leftSlope (p : Param) := 2/((p.2.1-p.1)*(p.2.2-p.1))
@[expose] noncomputable def rightSlope (p : Param) := 2/((p.2.1-p.1)*(p.2.1-p.2.2))

theorem critical_variances {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    2/leftSlope p = (p.2.1-p.1)*(p.2.2-p.1) ∧
    2/rightSlope p = (p.2.1-p.1)*(p.2.1-p.2.2) := by
  have h1 : p.2.1-p.1 ≠ 0 := by linarith
  have h2 : p.2.2-p.1 ≠ 0 := by linarith
  have h3 : p.2.1-p.2.2 ≠ 0 := by linarith
  unfold leftSlope rightSlope
  constructor <;> field_simp

/-- Mode score mean and variance from the two branch probabilities. -/
theorem mode_moments {a b c : ℝ} (ha : a < c) (hb : c < b) :
    ((c-a)/(b-a))*(-1/(c-a)) + ((b-c)/(b-a))*(1/(b-c)) = 0 ∧
    ((c-a)/(b-a))*(-1/(c-a))^2 + ((b-c)/(b-a))*(1/(b-c))^2 =
      1/((c-a)*(b-c)) := by
  have h1 : b-a ≠ 0 := by linarith
  have h2 : c-a ≠ 0 := by linarith
  have h3 : b-c ≠ 0 := by linarith
  constructor <;> field_simp <;> ring

theorem density_left {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 ≤ x) (hc : x ≤ p.2.2) :
    density p x = leftSlope p * (x-p.1) := by
  have h : ¬ (x < p.1 ∨ p.2.1 < x) := by push Not; exact ⟨hx,hc.trans hb.le⟩
  unfold density leftSlope
  rw [ite_eq_right h]
  by_cases he : x = p.2.2
  · rw [ite_eq_left he,he]
    field_simp [show p.2.2-p.1 ≠ 0 by linarith]
  · rw [ite_eq_right he,ite_eq_left (lt_of_le_of_ne hc he)]
    field_simp

theorem density_right {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hc : p.2.2 ≤ x) (hx : x ≤ p.2.1) :
    density p x = rightSlope p * (p.2.1-x) := by
  have h : ¬ (x < p.1 ∨ p.2.1 < x) := by push Not; exact ⟨ha.le.trans hc,hx⟩
  unfold density rightSlope
  rw [ite_eq_right h]
  by_cases he : x = p.2.2
  · rw [ite_eq_left he,he]
    field_simp [show p.2.1-p.2.2 ≠ 0 by linarith]
  · rw [ite_eq_right he,ite_eq_right (not_lt.mpr hc)]
    field_simp

theorem left_mass {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {z : ℝ} (hz : p.1 ≤ z) (hc : z ≤ p.2.2) :
    law p (Ioc p.1 z) = ENNReal.ofReal (leftSlope p * (z-p.1)^2/2) := by
  rw [law,withDensity_apply _ measurableSet_Ioc]
  have hEq : (fun x ↦ ENNReal.ofReal (density p x)) =ᵐ[volume.restrict (Ioc p.1 z)]
      (fun x ↦ ENNReal.ofReal (leftSlope p*(x-p.1))) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc p.1 z))] with x hx
    rw [density_left ha hb hx.1.le (hx.2.trans hc)]
  rw [lintegral_congr_ae hEq]
  have hi : IntervalIntegrable (fun x ↦ leftSlope p*(x-p.1)) volume p.1 z :=
    (by fun_prop : Continuous (fun x ↦ leftSlope p*(x-p.1))).intervalIntegrable _ _
  rw [← ofReal_integral_eq_lintegral_ofReal (hi.1) (by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc p.1 z))] with x hx
    change 0 ≤ leftSlope p*(x-p.1)
    have hs : 0 ≤ leftSlope p := by
      unfold leftSlope
      exact div_nonneg (by norm_num) (mul_nonneg (by linarith) (by linarith))
    exact mul_nonneg hs (sub_nonneg.mpr hx.1.le))]
  rw [← intervalIntegral.integral_of_le hz, intervalIntegral.integral_const_mul,
    intervalIntegral.integral_sub (f := fun x : ℝ ↦ x) (g := fun _ ↦ p.1) (continuous_id.intervalIntegrable _ _) intervalIntegrable_const,
    integral_id, intervalIntegral.integral_const]
  congr 1
  ring

theorem right_mass {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {z : ℝ} (hc : p.2.2 ≤ z) (hz : z ≤ p.2.1) :
    law p (Ioc z p.2.1) = ENNReal.ofReal (rightSlope p * (p.2.1-z)^2/2) := by
  rw [law,withDensity_apply _ measurableSet_Ioc]
  have hEq : (fun x ↦ ENNReal.ofReal (density p x)) =ᵐ[volume.restrict (Ioc z p.2.1)]
      (fun x ↦ ENNReal.ofReal (rightSlope p*(p.2.1-x))) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc z p.2.1))] with x hx
    rw [density_right ha hb (hc.trans hx.1.le) hx.2]
  rw [lintegral_congr_ae hEq]
  have hi : IntervalIntegrable (fun x ↦ rightSlope p*(p.2.1-x)) volume z p.2.1 :=
    (by fun_prop : Continuous (fun x ↦ rightSlope p*(p.2.1-x))).intervalIntegrable _ _
  rw [← ofReal_integral_eq_lintegral_ofReal (hi.1) (by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc z p.2.1))] with x hx
    change 0 ≤ rightSlope p*(p.2.1-x)
    have hs : 0 ≤ rightSlope p := by
      unfold rightSlope
      exact div_nonneg (by norm_num) (mul_nonneg (by linarith) (by linarith))
    exact mul_nonneg hs (sub_nonneg.mpr hx.2))]
  rw [← intervalIntegral.integral_of_le hz, intervalIntegral.integral_const_mul,
    intervalIntegral.integral_sub (f := fun _ ↦ p.2.1) (g := fun x : ℝ ↦ x) intervalIntegrable_const (continuous_id.intervalIntegrable _ _),
    integral_id, intervalIntegral.integral_const]
  congr 1
  ring

theorem law_support {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    ∀ᵐ x ∂law p, x ∈ Ioo p.1 p.2.1 := by
  rw [ae_iff]
  change law p (Ioo p.1 p.2.1)ᶜ = 0
  rw [law,withDensity_apply _ measurableSet_Ioo.compl]
  apply (lintegral_eq_zero_iff (density_measurable p).ennreal_ofReal).2
  filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioo.compl : MeasurableSet (Ioo p.1 p.2.1)ᶜ)] with x hx
  have he : density p x = 0 := by
    by_cases h : x < p.1 ∨ p.2.1 < x
    · simp [density,h]
    · push Not at h
      have he : x = p.1 ∨ x = p.2.1 := by
        by_contra hn
        push Not at hn
        exact hx ⟨lt_of_le_of_ne h.1 (Ne.symm hn.1),lt_of_le_of_ne h.2 hn.2⟩
      rcases he with rfl | rfl
      · rw [density_left ha hb le_rfl ha.le,sub_self,mul_zero]
      · rw [density_right ha hb hb.le le_rfl,sub_self,mul_zero]
  simp [he]

theorem left_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    law p (Ioc p.1 p.2.2) = ENNReal.ofReal ((p.2.2-p.1)/(p.2.1-p.1)) := by
  rw [left_mass ha hb ha.le le_rfl]
  congr 1
  unfold leftSlope
  field_simp [show p.2.2-p.1 ≠ 0 by linarith]

theorem right_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    law p (Ioc p.2.2 p.2.1) = ENNReal.ofReal ((p.2.1-p.2.2)/(p.2.1-p.1)) := by
  rw [right_mass ha hb le_rfl hb.le]
  congr 1
  unfold rightSlope
  field_simp [show p.2.1-p.2.2 ≠ 0 by linarith]

theorem law_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    IsProbabilityMeasure (law p) := by
  constructor
  have hfull : law p univ = law p (Ioc p.1 p.2.1) := by
    apply measure_congr
    filter_upwards [law_support ha hb] with x hx
    simp only [mem_univ,true_iff]
    exact ⟨hx.1,hx.2.le⟩
  rw [hfull, ← Ioc_union_Ioc_eq_Ioc ha.le hb.le, measure_union
    (by exact Ioc_disjoint_Ioc_of_le le_rfl) measurableSet_Ioc,
    left_probability ha hb,right_probability ha hb,
    ← ENNReal.ofReal_add (div_nonneg (by linarith) (by linarith)) (div_nonneg (by linarith) (by linarith))]
  have h : (p.2.2-p.1)/(p.2.1-p.1)+(p.2.1-p.2.2)/(p.2.1-p.1)=1 := by
    field_simp [show p.2.1-p.1 ≠ 0 by linarith]
    <;> ring
  rw [h,ENNReal.ofReal_one]

/-- Local deterministic inversion of the population mode equation.
The bound deliberately allows the whole support, not just a neighborhood. -/
@[expose] noncomputable def cdfFormula (p : Param) (x : ℝ) :=
  if x ≤ p.2.2 then (x-p.1)^2/((p.2.1-p.1)*(p.2.2-p.1))
  else 1-(p.2.1-x)^2/((p.2.1-p.1)*(p.2.1-p.2.2))

theorem population_mode_inversion {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hx : (a+c)/2 ≤ x) (hy : x ≤ (b+c)/2) :
    |x-c| ≤ 2*(b-a)*|cdfFormula (a,b,c) x-(x-a)/(b-a)| := by
  have hw : 0 < b-a := by linarith
  have hl : 0 < c-a := by linarith
  have hr : 0 < b-c := by linarith
  unfold cdfFormula
  by_cases hxc : x ≤ c
  · rw [ite_eq_left hxc]
    have he : (x-a)^2/((b-a)*(c-a))-(x-a)/(b-a) =
        -((c-x)*(x-a)/((b-a)*(c-a))) := by field_simp; ring
    rw [he,abs_neg,abs_of_nonneg (div_nonneg (mul_nonneg (by linarith) (by linarith)) (mul_nonneg hw.le hl.le) : 0 ≤ (c-x)*(x-a)/((b-a)*(c-a))),
      abs_of_nonpos (sub_nonpos.mpr hxc)]
    rw [show 2*(b-a)*((c-x)*(x-a)/((b-a)*(c-a))) =
      2*(c-x)*(x-a)/(c-a) by field_simp]
    rw [le_div_iff₀ hl]
    nlinarith [mul_nonneg (sub_nonneg.mpr hxc) (show 0 ≤ 2*x-a-c by linarith)]
  · have hxc' : c < x := lt_of_not_ge hxc
    rw [ite_eq_right hxc]
    have he : 1-(b-x)^2/((b-a)*(b-c))-(x-a)/(b-a) =
        (x-c)*(b-x)/((b-a)*(b-c)) := by field_simp; ring
    rw [he,abs_of_nonneg (div_nonneg (mul_nonneg (by linarith) (by linarith)) (mul_nonneg hw.le hr.le) : 0 ≤ (x-c)*(b-x)/((b-a)*(b-c))),
      abs_of_nonneg (sub_nonneg.mpr hxc'.le)]
    rw [show 2*(b-a)*((x-c)*(b-x)/((b-a)*(b-c))) =
      2*(x-c)*(b-x)/(b-c) by field_simp]
    rw [le_div_iff₀ hr]
    nlinarith [mul_nonneg (sub_nonneg.mpr hxc'.le) (show 0 ≤ b+c-2*x by linarith)]

theorem cdf_eq_formula {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 ≤ x) (hy : x ≤ p.2.1) :
    (law p).real (Iic x) = cdfFormula p x := by
  let := law_probability ha hb
  unfold cdfFormula
  by_cases hc : x ≤ p.2.2
  · rw [ite_eq_left hc]
    have he : law p (Iic x) = law p (Ioc p.1 x) := by
      apply measure_congr
      filter_upwards [law_support ha hb] with y h
      exact ⟨fun hy ↦ ⟨h.1,hy⟩,fun hy ↦ hy.2⟩
    rw [Measure.real,he,left_mass ha hb hx hc,ENNReal.toReal_ofReal]
    · unfold leftSlope
      ring
    · unfold leftSlope
      exact div_nonneg (mul_nonneg (div_nonneg (by norm_num) (mul_nonneg (by linarith) (by linarith))) (sq_nonneg _)) (by norm_num)
  · rw [ite_eq_right hc]
    have he : law p (Ioi x) = law p (Ioc x p.2.1) := by
      apply measure_congr
      filter_upwards [law_support ha hb] with y h
      exact ⟨fun hy ↦ ⟨hy,h.2.le⟩,fun hy ↦ hy.1⟩
    have hs : (law p).real (Iic x) + (law p).real (Ioi x) = 1 := by
      rw [← measureReal_union (μ := law p) (Iic_disjoint_Ioi (a := x) le_rfl) measurableSet_Ioi,
        Iic_union_Ioi,probReal_univ]
    have hs' : (law p).real (Ioi x) = (p.2.1-x)^2/((p.2.1-p.1)*(p.2.1-p.2.2)) := by
      rw [Measure.real,he,right_mass ha hb (le_of_not_ge hc) hy,ENNReal.toReal_ofReal]
      · unfold rightSlope
        ring
      · unfold rightSlope
        exact div_nonneg (mul_nonneg (div_nonneg (by norm_num) (mul_nonneg (by linarith) (by linarith))) (sq_nonneg _)) (by norm_num)
    linarith

end Asymptotics.Endpoint.Triang
end
