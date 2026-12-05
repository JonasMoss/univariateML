module

public import Asymptotics.Families.BurrParetoEdge
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.RareCount
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.BurrParetoEdge
noncomputable section

local notation "sp" => UnivariateML.BurrHeld.softplus

theorem softplus_le_exp (x : ℝ) : sp x≤exp x := by
  unfold UnivariateML.BurrHeld.softplus
  have h := log_le_sub_one_of_pos (show 0<1+exp x by positivity)
  linarith

/-- Uniform domination of the omitted point-process terms on compact
endpoint and width ranges, also valid as width decreases to zero. -/
theorem tail_point_bound {t v R B V z : ℝ} (ht : t≤B)
    (hv : 0<v) (hvV : v≤V) (hR : B≤R) (hz : R≤z) :
    sp ((t-z)/v)≤exp ((B-z)/V) := by
  apply (softplus_le_exp _).trans
  apply exp_le_exp.mpr
  have hV := hv.trans_le hvV
  apply (div_le_div_iff₀ hv hV).mpr
  have h1 := mul_le_mul_of_nonneg_right (sub_le_sub_right ht z) hV.le
  have h2 := mul_le_mul_of_nonpos_left hvV (show B-z≤0 by linarith)
  linarith

/-- Large positive endpoint excursions are penalized uniformly when the
width is small on the n-scale, even with a free log-tail shape. -/
theorem edge_penalty_first {ι : Type*} [Fintype ι] (z : ι→ℝ) (j : ι)
    {a t v c : ℝ} (ha : 0<a) (hv : 0<v) (hc : 1≤c)
    (hav : a*v≤1/2) (ht : z j≤t) :
    a*t-c*(∑ i,sp ((t-z i)/v))≤a*z j-a*(t-z j) := by
  classical
  have hsum : sp ((t-z j)/v)≤∑ i,sp ((t-z i)/v) :=
    Finset.single_le_sum (f:=fun i ↦ sp ((t-z i)/v))
      (fun i _ ↦ softplus_nonneg _) (Finset.mem_univ j)
  have hsp := softplus_ge ((t-z j)/v)
  have hsum0 : 0≤∑ i,sp ((t-z i)/v) := Finset.sum_nonneg (fun i _ ↦ softplus_nonneg _)
  have hdiv : 2*a*(t-z j)≤(t-z j)/v := by
    apply (le_div_iff₀ hv).mpr
    nlinarith only [mul_nonneg (show 0≤1-2*a*v by linarith)
      (sub_nonneg.mpr ht)]
  have hmul := mul_le_mul_of_nonneg_right hc hsum0
  linarith

/-- Expected exponential envelope of one scaled observation beyond R;
the RHS is independent of the sample size after multiplying by n. -/
theorem tail_envelope_integral {a B V R : ℝ} (ha : 0<a) (hV : 0<V) (hR : 0≤R)
    {n : ℕ} (hn : 0<n) :
    (n:ℝ)*(∫ y in Ioi (R/(n:ℝ)), exp ((B-(n:ℝ)*y)/V) ∂expMeasure a)
      ≤ a*V*exp ((B-R)/V) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let d := a+(n:ℝ)/V
  have hd : 0<d := by dsimp [d]; positivity
  have hmeas : Measurable (fun y : ℝ ↦ exp ((B-(n:ℝ)*y)/V)) := by fun_prop
  have hpdf : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  rw [hpdf,restrict_withDensity measurableSet_Ioi,
    integral_withDensity_eq_integral_toReal_smul]
  · have he : (fun y : ℝ ↦ (exponentialPDF a y).toReal • exp ((B-(n:ℝ)*y)/V))
        =ᵐ[(volume:Measure ℝ).restrict (Ioi (R/(n:ℝ)))]
        (fun y ↦ a*exp (B/V)*exp (-d*y)) := by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
      have hy0 : 0≤y := (div_nonneg hR hnR.le).trans (le_of_lt hy)
      rw [exponentialPDF_of_nonneg hy0,ENNReal.toReal_ofReal (by positivity),smul_eq_mul]
      rw [mul_assoc,← exp_add,mul_assoc,← exp_add]
      congr 2
      unfold d
      ring
    rw [integral_congr_ae he,integral_const_mul,integral_exp_mul_Ioi (neg_neg_iff_pos.mpr hd)]
    have hc : (n:ℝ)/d≤V := by
      apply (div_le_iff₀ hd).mpr
      dsimp [d]
      have he : V*((n:ℝ)/V)=(n:ℝ) := by field_simp
      rw [mul_add,he]
      linarith [mul_pos hV ha]
    have hE : exp (-d*(R/(n:ℝ)))≤exp (-R/V) := by
      apply exp_le_exp.mpr
      dsimp [d]
      have hh : ((n:ℝ)/V)*(R/(n:ℝ))=R/V := by field_simp
      rw [neg_mul,add_mul,hh]
      rw [neg_div]
      linarith [mul_nonneg ha.le (div_nonneg hR hnR.le)]
    rw [show (n:ℝ)*(a*exp (B/V)*(-exp (-d*(R/(n:ℝ)))/(-d))) =
      a*((n:ℝ)/d)*exp (B/V)*exp (-d*(R/(n:ℝ))) by ring]
    rw [sub_div,sub_eq_add_neg,exp_add]
    rw [← mul_assoc (a*V)]
    apply mul_le_mul
    · exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hc ha.le) (exp_pos _).le
    · simpa [neg_div] using hE
    · positivity
    · positivity
  · exact (measurable_exponentialPDFReal a).ennreal_ofReal
  · exact ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top

/-- Rare edge probability at the rescaled exponential sample. -/
theorem edge_probability_limit {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(expMeasure a).real (Iic (R/(n:ℝ))))
      atTop (𝓝 (a*R)) := by
  let := isProbabilityMeasure_expMeasure ha
  let f (n : ℕ) : ℝ := -(a*R)/(n:ℝ)
  have hf : Tendsto f atTop (𝓝 0) := by
    have h := (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (-(a*R))
    simpa [f,div_eq_mul_inv,Function.comp_def] using h
  have hfn : Tendsto f atTop (𝓝[≠] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨hf,?_⟩
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero (neg_ne_zero.mpr (mul_ne_zero ha.ne' hR.ne')) (by exact_mod_cast hn.ne')
  have hs : Tendsto (fun x : ℝ ↦ (exp x-1)/x) (𝓝[≠] 0) (𝓝 1) := by
    simpa [slope_fun_def_field] using (Real.hasDerivAt_exp 0).tendsto_slope
  have h := (hs.comp hfn).const_mul (a*R)
  rw [mul_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  rw [← cdf_eq_real,cdf_expMeasure_eq ha,if_pos (div_nonneg hR.le hn'.le)]
  change a*R*((exp (f n)-1)/f n)=(n:ℝ)*(1-exp (-(a*(R/(n:ℝ)))))
  have he : f n=-(a*(R/(n:ℝ))) := by unfold f; ring
  rw [← he]
  unfold f
  field_simp [ha.ne',hR.ne',hn'.ne']
  ring

open scoped NNReal unitInterval

/-- A finite-window consequence of the Poisson point-process prediction:
the actual number of rescaled observations in the initial window has
Poisson(a R) limit in total variation. This is not yet joint convergence
of the random point configuration and the optimizer. -/
theorem edge_count_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (T : Set ℕ) :
    Tendsto (fun n : ℕ ↦ (P.map (fun w ↦ ∑ i ∈ Finset.range n,
      Lattice.escapeMark (Ioi (R/(n:ℝ))) (s.obs i w))).real T)
      atTop (𝓝 ((poissonMeasure (a*R).toNNReal).real T)) := by
  let := isProbabilityMeasure_expMeasure ha
  let h : ℝ≥0 := (a*R).toNNReal
  let p (n : ℕ) : I := Lattice.leakage (expMeasure a) (Ioi (R/(n:ℝ)))
  have hp (n : ℕ) : (p n:ℝ)=(expMeasure a).real (Iic (R/(n:ℝ))) := by
    simp [p,Lattice.leakage]
  have hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(p n:ℝ)) atTop (𝓝 (h:ℝ)) := by
    simp_rw [hp]
    simpa [h,Real.coe_toNNReal _ (mul_nonneg ha.le hR.le)] using edge_probability_limit ha hR
  have hp0 : Tendsto (fun n : ℕ ↦ (p n:ℝ)) atTop (𝓝 0) := by
    apply (hl.div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    field_simp
  have hsq : Tendsto (fun n : ℕ ↦ (n:ℝ)*(p n:ℝ)^2) atTop (𝓝 0) := by
    simpa only [mul_zero,pow_two,mul_assoc] using hl.mul hp0
  have hb : Tendsto (fun n : ℕ ↦ (n:ℝ)*(p n:ℝ)^2+|(n:ℝ)*(p n:ℝ)-(h:ℝ)|)
      atTop (𝓝 0) := by
    simpa using hsq.add ((hl.sub (tendsto_const_nhds (x:=(h:ℝ)))).abs)
  apply tendsto_iff_dist_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb
    (Eventually.of_forall fun _ ↦ dist_nonneg)
  apply Eventually.of_forall
  intro n
  rw [Real.dist_eq]
  have hh := Lattice.escapeCount_tv s (S:=Ioi (R/(n:ℝ))) measurableSet_Ioi n h
  unfold Lattice.TVBound at hh
  exact hh T

end
end Asymptotics.BurrParetoEdge
end
