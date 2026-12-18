module
public import Asymptotics.Families.DoubleParetoBoundaryContrast
public import Asymptotics.Families.GedUniformExperiment
public import Asymptotics.Threshold.Exponential
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Families.DoubleParetoBoundaryContrast
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.DoubleParetoBoundaryLaplace
open Asymptotics.DoubleParetoBoundary

noncomputable def loss (v t y : ℝ) := 1-exp (-t*max (v-y) 0)
noncomputable def exponent (b v t : ℝ) := b*(∫ y in (0:ℝ)..v,loss v t y)

/-- Exact finite-sample-size change of variables for the exponential
truth, in log observation coordinates. -/
theorem one_point_identity {n : ℕ} (hn : 0<n) {b v t : ℝ}
    (hb : 0<b) (hv : 0≤v) :
    (n:ℝ)*(∫ x,loss v t ((n:ℝ)*x) ∂expMeasure b) =
      ∫ y in (0:ℝ)..v,loss v t y*(b*exp (-b*y/n)) := by
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  unfold expMeasure gammaMeasure gammaPDF
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_gammaPDFReal 1 b).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg zero_lt_one hb _),smul_eq_mul]
  have he : (fun x : ℝ ↦ gammaPDFReal 1 b x * loss v t ((n:ℝ)*x)) =
      (Icc 0 (v/n)).indicator (fun x ↦ loss v t ((n:ℝ)*x)*(b*exp (-b*x))) := by
    funext x
    by_cases hx : 0≤x
    · rw [gammaPDFReal,ite_eq_left hx]
      simp only [rpow_one,Gamma_one,div_one,sub_self,rpow_zero,mul_one,neg_mul_eq_neg_mul]
      by_cases h : x≤v/n
      · rw [indicator_of_mem (show x∈Icc 0 (v/n) from ⟨hx,h⟩)]
        ring
      · rw [indicator_of_notMem (show x∉Icc 0 (v/n) from fun hh ↦ h hh.2)]
        have hx' : v≤(n:ℝ)*x := by
          have := (div_lt_iff₀ hn0).mp (lt_of_not_ge h)
          linarith
        simp [loss,max_eq_right (sub_nonpos.mpr hx')]
    · rw [gammaPDFReal,ite_eq_right hx,zero_mul,indicator_of_notMem (show x∉Icc 0 (v/n) from fun hh ↦ hx hh.1)]
  rw [he,integral_indicator measurableSet_Icc,integral_Icc_eq_integral_Ioc,←intervalIntegral.integral_of_le (div_nonneg hv hn0.le)]
  let f (y : ℝ) := loss v t y*(b*exp (-b*y/n))
  have hf : (fun x : ℝ ↦ loss v t ((n:ℝ)*x)*(b*exp (-b*x))) =
      fun x ↦ f ((n:ℝ)*x) := by
    funext x
    dsimp [f]
    rw [show -b*((n:ℝ)*x)/n=-b*x by field_simp]
  rw [hf,intervalIntegral.integral_comp_mul_left f hn0.ne']
  simp only [mul_zero,smul_eq_mul]
  rw [show (n:ℝ)*(v/n)=v by field_simp]
  rw [←mul_assoc,mul_inv_cancel₀ hn0.ne',one_mul]

theorem one_point_limit {b v t : ℝ} (hb : 0<b) (hv : 0≤v) (ht : 0≤t) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,loss v t ((n:ℝ)*x) ∂expMeasure b))
      atTop (𝓝 (exponent b v t)) := by
  have h : Tendsto (fun n : ℕ ↦ ∫ y in (0:ℝ)..v,loss v t y*(b*exp (-b*y/n)))
      atTop (𝓝 (∫ y in (0:ℝ)..v,loss v t y*b)) := by
    simp only [intervalIntegral.integral_of_le hv]
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ b)
    · exact Eventually.of_forall fun n ↦ (show Continuous (fun y : ℝ ↦ loss v t y*(b*exp (-b*y/n))) by unfold loss; fun_prop).aestronglyMeasurable
    · exact Eventually.of_forall fun n ↦ by
        filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
        have h0 : 0≤loss v t y := sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht) (le_max_right _ _)))
        have h1 : loss v t y≤1 := by unfold loss; linarith [exp_pos (-t*max (v-y) 0)]
        have hE : exp (-b*y/n)≤1 := exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) hy.1.le) (Nat.cast_nonneg _))
        rw [Real.norm_of_nonneg (mul_nonneg h0 (by positivity))]
        exact (mul_le_mul_of_nonneg_right h1 (by positivity)).trans (by simpa using mul_le_mul_of_nonneg_left hE hb.le)
    · exact integrable_const _
    · filter_upwards [] with y
      have hT : Tendsto (fun n : ℕ ↦ -b*y/n) atTop (𝓝 0) := by
        simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (-b*y)
      simpa using (((Real.continuous_exp.continuousAt.tendsto.comp hT).const_mul b).const_mul (loss v t y))
  rw [intervalIntegral.integral_mul_const,mul_comm] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact (one_point_identity hn hb hv).symm

/-- Actual integrated count under Pareto truth has the compound
Poisson Laplace transform at every fixed local threshold. -/
theorem edge_sum_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b v t : ℝ} (hb : 0<b) (hv : 0≤v) (ht : 0≤t)
    (s : IIDSample P (expMeasure b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-t*edgeSum (fun i : Fin n ↦ s.obs i w) v) ∂P)
      atTop (𝓝 (exp (-exponent b v t))) := by
  let := isProbabilityMeasure_expMeasure hb
  let a (n : ℕ) := (n:ℝ)*(∫ x,loss v t ((n:ℝ)*x) ∂expMeasure b)
  have h := Asymptotics.GedUniformExperiment.binomial_limit (a:=a) (one_point_limit hb hv ht)
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-t*max (v-(n:ℝ)*x) 0)
  have hf : Measurable f := by unfold f; fun_prop
  have hfi : Integrable f (expMeasure b) := by
    apply (integrable_const (1:ℝ)).mono' hf.aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht) (le_max_right _ _))
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (s.obs i)) := hf.aestronglyMeasurable
  have hprod := (s.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (s.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (s.obs i w) ∂P)=∫ x,f x ∂expMeasure b :=
    (s.law i).integral_comp hf.aestronglyMeasurable
  simp_rw [he,Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  have hmu : (∫ x,f x ∂expMeasure b)=1-a n/(n:ℝ) := by
    unfold a loss
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) hfi]
    simp
  rw [hmu] at hprod
  rw [←hprod]
  apply integral_congr_ae
  filter_upwards [] with w
  unfold edgeSum
  rw [Finset.mul_sum,exp_sum]

/-- Exponential truth has the linear power edge with coefficient b.
This supplies the actual rare population at the Pareto boundary. -/
theorem exponential_edge {b : ℝ} (hb : 0<b) : Edge.EdgeLaw (expMeasure b) b 1 := by
  let := isProbabilityMeasure_expMeasure hb
  refine ⟨one_pos,hb,?_,?_⟩
  · rw [ae_iff]
    have hz : cdf (expMeasure b) 0=0 := by simp [cdf_expMeasure_eq hb]
    have he := cdf_eq_real (expMeasure b) (0:ℝ)
    rw [hz,measureReal_def,eq_comm,ENNReal.toReal_eq_zero_iff] at he
    have hnull : expMeasure b (Iic 0)=0 := by
      rcases he with h|h
      · exact h
      · exact False.elim (measure_ne_top _ _ h)
    rw [show {a : ℝ | ¬0<a}=Iic 0 by ext x; simp] 
    exact hnull
  · have h := Threshold.exp_cdf_slope hb (g:=id) rfl (hasDerivAt_id 0)
      (show ∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), 0 ≤ id t from
        (show ∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), t ∈ Ioi (0 : ℝ) from self_mem_nhdsWithin).mono fun t ht ↦ (show 0 < t from ht).le)
    simpa [cdf_eq_real,Real.rpow_one] using h

open Classical in
/-- Joint rare-cell counts on the physical n-scaled log edge. For
disjoint cells the limiting counts are independent Poisson variables
with rates b times their cell lengths. -/
theorem exponential_box_counts {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b : ℝ} (hb : 0<b) (s : IIDSample P (expMeasure b))
    {J : Type*} [Fintype J] (a d : J→ℝ) (ha : ∀ j,0≤a j) (had : ∀ j,a j≤d j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (d j)) (Ioc (a k) (d k))))
    (k : J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈Ioc (a j/n) (d j/n))).card=k j})
      atTop (𝓝 (∏ j : J,(poissonMeasure (b*(d j-a j)).toNNReal).real {k j})) := by
  let := isProbabilityMeasure_expMeasure hb
  let B (n : ℕ) (j : J) := Ioc (a j/(n:ℝ)) (d j/(n:ℝ))
  have hB (n : ℕ) (j : J) : MeasurableSet (B n j) := measurableSet_Ioc
  have hD (n : ℕ) : Pairwise (fun j k ↦ Disjoint (B n j) (B n k)) := by
    intro j k hne
    by_cases hn : n=0
    · simp [B,hn]
    · have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
      apply disjoint_left.mpr
      intro x hx hy
      exact disjoint_left.mp (hdis hne)
        (show x*n∈Ioc (a j) (d j) from ⟨(div_lt_iff₀ hn0).mp hx.1,(le_div_iff₀ hn0).mp hx.2⟩)
        (show x*n∈Ioc (a k) (d k) from ⟨(div_lt_iff₀ hn0).mp hy.1,(le_div_iff₀ hn0).mp hy.2⟩)
  have hmass (j : J) : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(expMeasure b).real (B n j)) atTop
      (𝓝 (((b*(d j-a j)).toNNReal:ℝ≥0):ℝ)) := by
    rw [Real.coe_toNNReal _ (mul_nonneg hb.le (sub_nonneg.mpr (had j)))]
    have h := Edge.scaled_box (exponential_edge hb)
      (mul_nonneg hb.le (ha j)) (mul_le_mul_of_nonneg_left (had j) hb.le)
    simp only [Real.rpow_one] at h
    rw [show b*d j-b*a j=b*(d j-a j) by ring] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    unfold B Edge.scale
    simp only [inv_one,Real.rpow_one]
    rw [show b*a j/(b*(n:ℝ))=a j/n by field_simp,
      show b*d j/(b*(n:ℝ))=d j/n by field_simp]
  simpa only [B] using Asymptotics.Endpoint.rare_box_counts_limit s B hB hD (fun j ↦ (b*(d j-a j)).toNNReal) k hmass

#print axioms one_point_identity
#print axioms one_point_limit
#print axioms edge_sum_laplace
#print axioms exponential_edge
#print axioms exponential_box_counts

end Asymptotics.DoubleParetoBoundaryLaplace
end
