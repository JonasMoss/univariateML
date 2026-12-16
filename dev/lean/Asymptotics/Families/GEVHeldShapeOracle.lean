module

public import Asymptotics.Endpoint.GEVHeld
public import Asymptotics.Endpoint.GEVCriticalMixed
public import Asymptotics.Reparam.Delta
import Asymptotics.Inference.Variance
import all Asymptotics.Threshold.Exponential
import all Asymptotics.Threshold.Extreme

set_option linter.style.header false

/-!
# GEV oracle with held shape

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Known endpoint and fixed shape: raising the distance to the shape
power gives the exponential family with rate a^(-alpha). -/
theorem power_distance_law {a α : ℝ} (ha : 0<a) (hα : 0<α) :
    (distanceLaw a α).map (fun d ↦ d^α) = expMeasure (coefficient a α) := by
  have hc : 0<coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) _
  unfold distanceLaw Threshold.weibullExtremeLaw
  rw [Measure.map_map (by fun_prop) (by fun_prop)]
  calc
    _ = (expMeasure (coefficient a α)).map id := by
      apply Measure.map_congr
      have hpos : ∀ᵐ x ∂expMeasure (coefficient a α), 0 ≤ x := by
        let := isProbabilityMeasure_expMeasure hc
        have hz : cdf (expMeasure (coefficient a α)) 0=0 := by simp [cdf_expMeasure_eq hc]
        rw [cdf_eq_real,measureReal_def,ENNReal.toReal_eq_zero_iff] at hz
        rw [ae_iff,show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp]
        exact measure_mono_null Iio_subset_Iic_self (hz.resolve_right (measure_ne_top _ _))
      filter_upwards [hpos] with x hx
      simp only [Function.comp_apply,id_eq,max_eq_left hx]
      rw [← Real.rpow_mul hx,inv_mul_cancel₀ hα.ne',Real.rpow_one]
    _ = _ := Measure.map_id

noncomputable def powerSample {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) : IIDSample P (expMeasure (coefficient a α)) where
  obs i := fun ω ↦ (s.obs i ω)^α
  independent := s.independent.comp (fun _ d ↦ d^α) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun d : ℝ ↦ d^α) (expMeasure (coefficient a α)) (distanceLaw a α) from
    ⟨by fun_prop,power_distance_law ha hα⟩).comp (s.law i)

theorem powerMean_aemeasurable {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) (n : ℕ) :
    AEMeasurable (empiricalMean (powerSample ha hα s) id n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (powerSample ha hα s |>.law i).aemeasurable).const_mul _

/-- A measurable version of the exact complete-data power mean. -/
noncomputable def powerMeanEstimator {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) : EstimatorSequence Ω ℝ where
  estimate n := (powerMean_aemeasurable ha hα s n).mk _
  measurable_estimate n := (powerMean_aemeasurable ha hα s n).measurable_mk

theorem powerMeanEstimator_ae {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) (n : ℕ) :
    (powerMeanEstimator ha hα s).estimate n =ᵐ[P] empiricalMean (powerSample ha hα s) id n :=
  (powerMean_aemeasurable ha hα s n).ae_eq_mk.symm

noncomputable def heldShapeLogOracle {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) : EstimatorSequence Ω ℝ where
  estimate n ω := Real.log ((powerMeanEstimator ha hα s).estimate n ω)/α
  measurable_estimate n := ((powerMeanEstimator ha hα s).measurable_estimate n).log.div_const _

theorem powerMean_truth {a α : ℝ} (ha : 0<a) :
    (coefficient a α)⁻¹ = a^α := by
  unfold coefficient
  rw [Real.inv_rpow ha.le,inv_inv]

theorem powerMean_limit {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) :
    TendstoInDistribution (rootNError (powerMeanEstimator ha hα s).estimate (a^α))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((coefficient a α)^2)⁻¹.toNNReal) := by
  have h := Threshold.exponential_mean_limit
    (Real.rpow_pos_of_pos (inv_pos.mpr ha) α) (powerSample ha hα s)
  change TendstoInDistribution (rootNError (empiricalMean (powerSample ha hα s) id) (coefficient a α)⁻¹) atTop id (fun _ ↦ P) (gaussianReal 0 (((coefficient a α)^2)⁻¹ : ℝ).toNNReal) at h
  rw [powerMean_truth ha] at h
  exact h.congr (fun n ↦ (powerMeanEstimator_ae ha hα s n).mono fun ω hw ↦ by
    simp only [rootNError,hw]) (ae_of_all _ fun _ ↦ rfl)

theorem heldShapeLogOracle_tight {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) :
    BoundedInProbability P (rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a)) := by
  let f := fun x : ℝ ↦ Real.log x/α
  have h := ((Real.hasDerivAt_log (Real.rpow_pos_of_pos ha α).ne').div_const α).hasFDerivAt
  have H := Reparam.delta_method h (show Measurable f by unfold f; fun_prop)
    (powerMean_limit ha hα s)
  have hf : f (a^α)=Real.log a := by
    unfold f
    rw [Real.log_rpow ha]
    field_simp
  change TendstoInDistribution (rootNError (fun n ↦ f ∘ (powerMeanEstimator ha hα s).estimate n) (f (a^α))) _ _ _ _ at H
  rw [hf] at H
  exact boundedInProbability_of_limit H

/-- Exact score stationarity on the only free nuisance direction. -/
theorem heldShapeLogOracle_stationary {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, ∀ y : ℝ, (∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω)
      (0,(heldShapeLogOracle ha hα s).estimate n ω,α) y 0)=0 := by
  have hs : ∀ᵐ ω ∂P, ∀ i, 0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun d ↦ 0<d) (by fun_prop)).mpr (edgeLaw ha hα).distance_pos
  filter_upwards [hs,powerMeanEstimator_ae ha hα s n] with ω hw hmean
  intro y
  let T := ∑ i ∈ Finset.range n,(s.obs i ω)^α
  have hT : 0<T := Finset.sum_pos (fun i _ ↦ Real.rpow_pos_of_pos (hw i) α)
    ⟨0,Finset.mem_range.mpr hn⟩
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have he : (powerMeanEstimator ha hα s).estimate n ω=T/(n:ℝ) := by
    rw [hmean]
    unfold empiricalMean powerSample T
    simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
  have hB : 0<T/(n:ℝ) := div_pos hT hn'
  have hterm (i : ℕ) : Real.exp (α*(Real.log (s.obs i ω)-
      (heldShapeLogOracle ha hα s).estimate n ω)) = (s.obs i ω)^α/(T/(n:ℝ)) := by
    unfold heldShapeLogOracle
    simp only
    rw [he,show α*(Real.log (s.obs i ω)-Real.log (T/(n:ℝ))/α)=
      α*Real.log (s.obs i ω)-Real.log (T/(n:ℝ)) by field_simp,
      Real.exp_sub,Real.exp_log hB,mul_comm α,Real.exp_mul,Real.exp_log (hw i)]
  simp only [nuisanceScoreLog,zero_add,zero_div,zero_mul,add_zero]
  simp_rw [hterm]
  rw [show (∑ i ∈ Finset.range n,((1-(s.obs i ω)^α/(T/(n:ℝ)))*(-α*y))) =
    (-α*y)*(∑ i ∈ Finset.range n,(1-(s.obs i ω)^α/(T/(n:ℝ)))) by
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro j hj
      ring]
  simp only [Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,← Finset.sum_div]
  change (-α*y)*((n:ℝ)-T/(T/(n:ℝ)))=0
  field_simp
  ring


theorem heldShape_residual_bound {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+d i)
    (hS : ∀ q ∈ K,
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
        |Real.log (q.1+d i)-q.2.1|) ≤ C*(n:ℝ))
    (b w0 β0 wv βv : ℝ) (hb : (b,w0,β0) ∈ K) (hv : (0,wv,βv) ∈ K)
    (hh : (b,wv,βv) ∈ K)
    (hV0 : ∑ i ∈ Finset.range n,(d i)⁻¹ ≤ C0*(n:ℝ))
    (hE : ∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,w0,β0) = 0)
    (p : Param)
    (hN : ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) p.2.1 p.2.2 = 0) :
    |∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0| ≤
      (C0+3*C/γ+13*C)*(n:ℝ)*
      (|p.1| *(|wv-w0|+|βv-β0|)+|b| *(|p.2.1|+|p.2.2|)) := by
  let L := C0+3*C/γ+13*C
  have hL : 0 ≤ L := by dsimp [L]; positivity
  have hVb := reciprocal_sum_at_stationary_below_three d (b,w0,β0) hγ (hfeas _ hb).1.1 (hfeas _ hb).1.2 hC
    (hfeas _ hb).2 (hS _ hb).1 hE
  have hbfeas : ∀ i < n, 0 < b+d i := (hfeas _ hb).2
  have h0feas : ∀ i < n, 0 < d i := fun i hi ↦ by simpa using (hfeas _ hv).2 i hi
  have hV (e : ℝ) (he : min 0 b ≤ e) :
      ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ (C0+3*C/γ)*(n:ℝ) := by
    have he' : 0 ≤ e ∨ b ≤ e := by
      rcases min_cases (0:ℝ) b with h|h
      · left; linarith only [he,h.1]
      · right; linarith only [he,h.1]
    rcases he' with he'|he'
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := h0feas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (add_pos_of_nonneg_of_pos he' hd) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg (show 0 ≤ 3*C/γ by positivity) (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hV0,hx]
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(b+d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := hbfeas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (by linarith only [he',hd]) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg hC0 (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hVb,hx]
  have hcross (q : Param) (hq : q ∈ K) (he : min 0 b ≤ q.1) (y z : ℝ) :
      |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ L*(n:ℝ)*(|y|+|z|) := by
    have hh := crossScore_sum_bound_below_three d q (by linarith [(hfeas q hq).1.1]) (hfeas q hq).1.2 (hfeas q hq).2 y z
    dsimp only at hh
    refine hh.trans (mul_le_mul_of_nonneg_right ?_ (by positivity))
    have hV := hV q.1 he
    have hS := hS q hq
    dsimp [L]
    linarith only [hV,hS.1,hS.2]
  have hpath1 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (b,w0+t*(wv-w0),β0+t*(βv-β0)) ∈ K := by
    have he : (b,w0+t*(wv-w0),β0+t*(βv-β0)) = (1-t) • (b,w0,β0)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hb hh (by linarith [ht.2]) ht.1 (by ring)
  have hpath2 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (t*b,wv,βv) ∈ K := by
    have he : (t*b,wv,βv) = (1-t) • (0,wv,βv)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hv hh (by linarith [ht.2]) ht.1 (by ring)
  have hE' := endpointScore_diff_bound d (b,w0,β0) (wv-w0) (βv-β0)
    (L*(n:ℝ)*(|wv-w0|+|βv-β0|)) hbfeas
    (fun t ht ↦ hcross _ (hpath1 t ht) (min_le_right _ _) _ _)
  simp only [add_sub_cancel, add_sub_cancel_left, hE, sub_zero] at hE'
  have hE'' : |∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)| ≤ L*(n:ℝ)*(|wv-w0|+|βv-β0|) := by
    have hew : w0+(wv-w0)=wv := by ring
    have heb : β0+(βv-β0)=βv := by ring
    simpa only [hew,heb,hE,sub_zero] using hE'
  have hN' := nuisanceScore_diff_bound d (0,wv,βv) b p.2.1 p.2.2
    (L*(n:ℝ)*(|p.2.1|+|p.2.2|))
    (fun t ht i hi ↦ by simpa only [zero_add] using (hfeas _ (hpath2 t ht)).2 i hi)
    (fun t ht ↦ by
      have he : min 0 b ≤ t*b := by
        by_cases hb' : 0 ≤ b
        · rw [min_eq_left hb']; exact mul_nonneg ht.1 hb'
        · rw [min_eq_right (le_of_not_ge hb')]
          have hh := mul_le_mul_of_nonpos_right ht.2 (le_of_not_ge hb')
          linarith only [hh]
      simpa only [zero_add] using hcross _ (hpath2 t ht) he p.2.1 p.2.2)
  simp only [zero_add,hN,sub_zero] at hN'
  rw [show (∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0) =
      p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv))+
      ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2 by
      simp only [lineScore_zero,Finset.sum_add_distrib,← Finset.mul_sum]]
  calc
    _ ≤ |p.1| *|∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)|+
        |∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2| := by
      simpa only [abs_mul] using abs_add_le
        (p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)))
        (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2)
    _ ≤ |p.1| *(L*(n:ℝ)*(|wv-w0|+|βv-β0|))+|b| *(L*(n:ℝ)*(|p.2.1|+|p.2.2|)) :=
      add_le_add (mul_le_mul_of_nonneg_left hE'' (abs_nonneg _)) hN'
    _ = _ := by unfold L; ring


theorem heldShape_fractional_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hmin : ∃ j < n, r*(h.1+d j) ≤ R)
    (hfixed : η0.2.2 = h.2.2)
    (hscore : ∀ p : Param, p.2.2=0 → |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 ((R+ε)^2))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hpzero : p.2.2=0 := by
    change t*(η0.2.2-h.2.2)=0
    rw [hfixed,sub_self,mul_zero]
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  let L := max 1 ((R+ε)^2)
  have hL : 0 < L := zero_lt_one.trans_le (le_max_left _ _)
  have hL1 : 1 ≤ L := le_max_left _ _
  have hLE : (R+ε)^2 ≤ L := le_max_right _ _
  let κ := c*ε^2/L
  obtain ⟨j,hj,hjR⟩ := hmin
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hjpos : 0 < q.1+d j := (hfeas q hq).2 j hj
    have hgap : r*(q.1+d j) ≤ R+ε := by
      have hu' : u*p.1 ≤ |p.1| := by
        calc
          _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
          _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
      have hmul := mul_le_mul_of_nonneg_left hu' hr.le
      change r*(h.1+u*p.1+d j) ≤ _
      nlinarith only [hjR,hcoords.1,hmul]
    have hInv : r/(R+ε) ≤ (q.1+d j)⁻¹ := by
      rw [← one_div]
      exact (div_le_div_iff₀ (by positivity : 0 < R+ε) hjpos).mpr (by simpa using hgap)
    have hQ : r^2/L ≤ Q := by
      have hQj : ((q.1+d j)⁻¹)^2 ≤ Q :=
        Finset.single_le_sum (f:=fun i ↦ ((q.1+d i)⁻¹)^2) (fun i _ ↦ sq_nonneg _) (Finset.mem_range.mpr hj)
      have hh := pow_le_pow_left₀ (show 0 ≤ r/(R+ε) by positivity) hInv 2
      rw [div_pow] at hh
      exact (div_le_div_of_nonneg_left (sq_nonneg r) (by positivity) hLE).trans (hh.trans hQj)
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore p hpzero
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']


theorem heldShape_critical_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η k : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hk : 0 < k)
    (hhR : r*|h.1| ≤ R)
    (hclear : ∀ i < n, (R+ε)/r ≤ d i)
    (hcrit : k*r^2/2 ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hfixed : η0.2.2 = h.2.2)
    (hscore : ∀ p : Param, p.2.2=0 → |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 (8/k))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hpzero : p.2.2=0 := by
    change t*(η0.2.2-h.2.2)=0
    rw [hfixed,sub_self,mul_zero]
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  let L := max 1 (8/k)
  have hL : 0 < L := zero_lt_one.trans_le (le_max_left _ _)
  have hL1 : 1 ≤ L := le_max_left _ _
  have hLE : 8/k ≤ L := le_max_right _ _
  let κ := c*ε^2/L
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hQ : r^2/L ≤ Q := by
      have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤ 4*Q := by
        rw [Finset.mul_sum]
        apply Finset.sum_le_sum
        intro i hi
        have hi' := Finset.mem_range.mp hi
        have hd : 0<d i := (div_pos (by positivity : 0<R+ε) hr).trans_le (hclear i hi')
        have hqpos := (hfeas q hq).2 i hi'
        have hp' : u*p.1 ≤ |p.1| := by
          calc
            _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
            _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
        have hgap : q.1≤d i := by
          have h₁ := mul_le_mul_of_nonneg_left (le_abs_self h.1) hr.le
          have h₂ := mul_le_mul_of_nonneg_left hp' hr.le
          have h₃ := (div_le_iff₀ hr).mp (hclear i hi')
          apply le_of_mul_le_mul_left (a:=r) _ hr
          change r*(h.1+u*p.1)≤r*d i
          nlinarith only [h₁,h₂,h₃,hhR,hcoords.1]
        have hinv := (inv_le_inv₀ (show 0<2*d i by positivity) hqpos).mpr (by linarith only [hgap])
        have hs := pow_le_pow_left₀ (inv_nonneg.mpr (show 0≤2*d i by positivity)) hinv 2
        have he : 4*((2*d i)⁻¹)^2=(d i)⁻¹^2 := by field_simp [hd.ne']; ring
        rw [← he]
        exact mul_le_mul_of_nonneg_left hs (by norm_num)
      have hQ' : k*r^2/8≤Q := by linarith only [hcrit,hsum]
      have hh' : 1/L≤k/8 := by
        have h := (div_le_iff₀ hk).mp hLE
        apply (div_le_iff₀ hL).mpr
        nlinarith only [h]
      have hh := mul_le_mul_of_nonneg_right hh' (sq_nonneg r)
      calc
        _ = (1/L)*r^2 := by ring
        _ ≤ _ := by nlinarith only [hh,hQ']
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore p hpzero
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']


/-- Restriction in the reported GEV shape coefficient. -/
def heldShapeDomain (α : ℝ) : Set Param := {p | p∈fitDomain ∧ p.2.2=-1/α}

def HeldShapeFits {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω∈heldShapeDomain α ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) (heldShapeDomain α) (m.estimate n ω)

theorem heldShape_consistency {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop
      (fun _ ↦ (0,Real.log a,α)) := by
  have hc := held_consistency ha hα s m (heldShapeDomain α) (fun _ h ↦ h.1)
    ⟨truth_mem ha hα,rfl⟩ hm
  have h := consistent_map hc (logChart_continuousAt_truth ha hα)
  rwa [logChart_truth ha hα] at h

theorem heldShape_chart_shape {α : ℝ} (hα : 1<α) {p : Param} (hp : p∈heldShapeDomain α) :
    (logChart p).2.2=α := by
  change -1/p.2.2=α
  rw [hp.2]
  field_simp
  <;> ring

theorem heldShape_logUnchart_mem {α : ℝ} (hα : 1<α) {q : Param} (hq : q.2.2=α) :
    logUnchart q∈heldShapeDomain α := by
  refine ⟨logUnchart_mem (by rwa [hq]),?_⟩
  change -1/q.2.2=-1/α
  rw [hq]

theorem heldShape_oracles_tight {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ) (r : ℕ→ℝ)
    (he : BoundedInProbability P (fun n ω ↦ r n*b.estimate n ω)) :
    BoundedInProbability P (fun n ω ↦ (r n*b.estimate n ω,
      rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a) n ω)) := by
  have hn := heldShapeLogOracle_tight ha hα s
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨Re,hRe,he'⟩ := he (η/2) hhalf
  obtain ⟨Rn,hRn,hn'⟩ := hn (η/2) hhalf
  refine ⟨max Re Rn,le_max_left _ _ |>.trans' hRe,?_⟩
  filter_upwards [he',hn'] with n he hn
  apply (measure_mono (t := {ω | Re<‖r n*b.estimate n ω‖}∪
    {ω | Rn<‖rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a) n ω‖}) ?_).trans_lt
  · apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add he hn
  · intro ω hw
    change max Re Rn<‖(r n*b.estimate n ω,
      rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a) n ω)‖ at hw
    rw [Prod.norm_def,lt_max_iff] at hw
    rcases hw with h|h
    · exact Or.inl ((le_max_left _ _).trans_lt h)
    · exact Or.inr ((le_max_right _ _).trans_lt h)

theorem heldShape_fit_feasible {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (d : ℕ → ℝ) (hd : ∀ i < n, 0 < d i) (p : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβ : 1 < (logChart p).2.2)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) (heldShapeDomain α) p) :
    ∀ i < n, 0 < (logChart p).1+d i := by
  have htruth : 0 < fitLikelihood (fun i : Fin n ↦ d i) (unchart (0,a,α)) := by
    refine Finset.prod_pos fun i _ ↦ ?_
    rw [density_chart ha hα (by simpa using hd i i.isLt),zero_add,distanceDensity,ite_eq_left (hd i i.isLt)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith)) (Real.rpow_pos_of_pos (hd i i.isLt) _)) (Real.exp_pos _)
  have hpos := htruth.trans_le (hm ⟨truth_mem ha hα,rfl⟩)
  intro i hi
  by_contra! hf
  have hzero : density (d i) p = 0 := by
    rw [← logUnchart_logChart hp.1 hξ,logUnchart_density hβ,distanceDensity,ite_eq_right (not_lt.mpr hf)]
  exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ (⟨i,hi⟩ : Fin n)) hzero)

/-- Log likelihood comparison with every feasible interior-chart point. -/
theorem heldShape_fit_log_compare {α : ℝ} {n : ℕ} (d : ℕ → ℝ) (p q : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβp : 1 < (logChart p).2.2)
    (hfp : ∀ i < n, 0 < (logChart p).1+d i)
    (hβq : 1 < q.2.2) (hα : 1<α) (hq : q.2.2=α) (hfq : ∀ i < n, 0 < q.1+d i)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) (heldShapeDomain α) p) :
    (∑ i ∈ Finset.range n,localLog (d i) q) ≤ ∑ i ∈ Finset.range n,localLog (d i) (logChart p) := by
  have he : logUnchart (logChart p) = p := logUnchart_logChart hp.1 hξ
  have hp' (i : Fin n) : 0 < density (d i) p := he ▸ local_density_pos hβp (hfp i i.isLt)
  have hq' (i : Fin n) : 0 < density (d i) (logUnchart q) := local_density_pos hβq (hfq i i.isLt)
  have h := Real.strictMonoOn_log.monotoneOn (Finset.prod_pos fun i _ ↦ hq' i)
    (Finset.prod_pos fun i _ ↦ hp' i) (hm (heldShape_logUnchart_mem hα hq))
  unfold fitLikelihood at h
  rw [Real.log_prod (fun i _ ↦ (hq' i).ne'),Real.log_prod (fun i _ ↦ (hp' i).ne')] at h
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  simp_rw [localLog_eq_log_density hβq (hfq _ (Fin.isLt _)),localLog_eq_log_density hβp (hfp _ (Fin.isLt _)),he]
  exact h



theorem heldShape_fractional_log_transfer {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (Edge.scale (coefficient a α) α n) (Real.sqrt n)
      (logChart (m.estimate n ω)-(b.estimate n ω,(heldShapeLogOracle ha (by linarith) s).estimate n ω,α))) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=α) ha
  let := poissonLaw_probability α
  let t : Param := (0,Real.log a,α)
  let r := Edge.scale (coefficient a α) α
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let v := heldShapeLogOracle ha (show 0<α by linarith) s
  let H (n : ℕ) (ω : Ω) : Param := (b.estimate n ω,v.estimate n ω,α)
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let O (n : ℕ) (ω : Ω) := (r n*b.estimate n ω,rootNError v.estimate (Real.log a) n ω)
  let T (n : ℕ) (ω : Ω) := r n*Threshold.sampleMin s n ω
  have hα : 0 < α := by linarith
  have hrInf : Tendsto r atTop atTop := Edge.scale_tendsto (edgeLaw ha hα)
  have hNInf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := sqrt_div_edge_scale ha h1 h2
  have hO : BoundedInProbability P O := heldShape_oracles_tight ha hα s b r
    (boundedInProbability_of_limit (endpoint_oracle_limit ha h1 h2 s b hb))
  have hT : BoundedInProbability P T := minimum_scaled_tight ha h1 s
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := heldShape_consistency ha h1 s m hm
  obtain ⟨δ1,hδ1,hδ1',c,hc,hcurv⟩ := uniform_lineCurvature_mixed ha h1 h2 s
  obtain ⟨δ2,hδ2,C,hC,hsmooth⟩ := uniform_smooth_cross ha h1 h2 s
  let γ := (α-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let δ := min δ1 (min δ2 (min γ ((2-α)/2)))
  have hδ : 0 < δ := lt_min hδ1 (lt_min hδ2 (lt_min hγ (by linarith)))
  have hδa : δ ≤ δ1 := min_le_left _ _
  have hδb : δ ≤ δ2 := (min_le_right _ _).trans (min_le_left _ _)
  have hδc : δ ≤ γ := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδd : δ ≤ (2-α)/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  have hshape (q : Param) (hq : dist q t < δ) : 1+γ ≤ q.2.2 ∧ q.2.2 ≤ 2 := by
    have hh := (abs_lt.mp (logChart_coord_bound hq).2.2)
    have hγeq : γ = (α-1)/2 := rfl
    constructor <;> linarith only [hh.1,hh.2,hδc,hδd,hγeq,h2]
  let C0 := |∫ d,d⁻¹ ∂distanceLaw a α|+1
  have hC0 : 0 < C0 := by dsimp [C0]; positivity
  have hV0 : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∑ i ∈ Finset.range n,(s.obs i ω)⁻¹ ≤ C0*(n:ℝ) := by
    have hh := s.empiricalMean_tendsto_ae (measurable_id.inv) (inverse_distance_integrable ha h1)
    filter_upwards [hh] with ω hw
    have hi : (∫ d,d⁻¹ ∂distanceLaw a α) < C0 := by dsimp [C0]; linarith [le_abs_self (∫ d,d⁻¹ ∂distanceLaw a α)]
    filter_upwards [hw.eventually (Iio_mem_nhds hi),eventually_gt_atTop (0:ℕ)] with n hn hn0
    change empiricalMean s (fun d ↦ d⁻¹) n ω < C0 at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul] at hn
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hn).le
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha hα).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hmaxall : ∀ᵐ ω ∂P, ∀ n > 1,
      (m.estimate n ω ∈ heldShapeDomain α ∧ IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) (heldShapeDomain α) (m.estimate n ω)) ∧
      IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a α (e+s.obs i ω)) univ (b.estimate n ω) ∧
      (∀ y : ℝ, (∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,v.estimate n ω,α) y 0)=0) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 1 < n
    · filter_upwards [hm n (by omega),hb n (by omega),heldShapeLogOracle_stationary ha hα s (show 0<n by omega)] with ω h1 h2 h3
      exact fun _ ↦ ⟨h1,h2,h3⟩
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hquarter : 0 < η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  obtain ⟨RO,hRO,hOt⟩ := hO (η/2/2) hquarter
  obtain ⟨RT,hRT,hTt⟩ := hT (η/2/2) hquarter
  let R := RO+RT+1
  have hR : 0 < R := by dsimp [R]; linarith
  have hRO' : RO ≤ R := by dsimp [R]; linarith
  have hRT' : RT ≤ R := by dsimp [R]; linarith
  let K := (1+2/a)*R
  have hK : 0 < K := by dsimp [K]; positivity
  have hKR : R ≤ K := by dsimp [K]; nlinarith only [mul_nonneg (show 0 ≤ 2/a by positivity) hR.le]
  have hKlog : (2/a)*R ≤ K := by dsimp [K]; linarith
  let L := C0+3*C/γ+13*C
  have hL : 0 < L := by dsimp [L]; positivity
  have hs : Tendsto (fun n ↦ (4*L*K*(N n/r n))*ε) atTop (𝓝 0) := by
    simpa only [mul_zero,zero_mul] using (hratio.const_mul (4*L*K)).mul_const ε
  have hs' : 0 < c*ε^2/(2*max 1 ((2*R+ε)^2)) := by positivity
  let A (n : ℕ) : Set Ω := {ω | δ ≤ dist (X n ω) t}
  let B (n : ℕ) : Set Ω := {ω | R < ‖O n ω‖}
  let D (n : ℕ) : Set Ω := {ω | R < ‖T n ω‖}
  let F (n : ℕ) : Set Ω := {ω | ε ≤ ‖Y n ω‖}
  let J (n : ℕ) : Set Ω := F n \ (A n ∪ B n ∪ D n)
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hX) δ hδ
  have hB (n : ℕ) : MeasurableSet (B n) := by
    have hb := b.measurable_estimate n
    have hv := v.measurable_estimate n
    unfold B O rootNError
    exact measurableSet_lt measurable_const (by fun_prop)
  have hD (n : ℕ) : NullMeasurableSet (D n) P := by
    have hh := ((Threshold.aemeasurable_sampleMin s n).const_mul (r n)).norm
    exact hh.nullMeasurableSet_preimage measurableSet_Ioi
  have hAmeas (n : ℕ) : MeasurableSet (A n) := by
    have hm := m.measurable_estimate n
    unfold A X logChart chart
    exact measurableSet_le measurable_const (by fun_prop)
  have hFmeas (n : ℕ) : MeasurableSet (F n) := by
    have hm := m.measurable_estimate n
    have hb := b.measurable_estimate n
    have hv := v.measurable_estimate n
    unfold F Y X H logChart chart mixedNorm
    exact measurableSet_le measurable_const (by fun_prop)
  have hJ (n : ℕ) : NullMeasurableSet (J n) P :=
    (hFmeas n).nullMeasurableSet.diff (((hAmeas n).nullMeasurableSet.union (hB n).nullMeasurableSet).union (hD n))
  have hJev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∉ J n := by
    filter_upwards [hcurv,hsmooth,hV0,hsupp,hmaxall] with ω hwcurv hwsmooth hwV0 hwd hwmax
    filter_upwards [hwcurv,hwsmooth,hwV0,eventually_gt_atTop (1:ℕ),
      hrInf.eventually (eventually_gt_atTop (R/δ)),
      hNInf.eventually (eventually_gt_atTop (max (2*R/a) (K/δ))),
      hs.eventually (Iio_mem_nhds hs')] with n hcur hsm hV hn hrlarge hNlarge hsmall
    intro hbad
    have hF : ε ≤ ‖Y n ω‖ := hbad.1
    have hnear : dist (X n ω) t < δ := lt_of_not_ge (fun h ↦ hbad.2 (Or.inl (Or.inl h)))
    have hOb : ‖O n ω‖ ≤ R := le_of_not_gt (fun h ↦ hbad.2 (Or.inl (Or.inr h)))
    have hTb : ‖T n ω‖ ≤ R := le_of_not_gt (fun h ↦ hbad.2 (Or.inr h))
    have hn0 : 0 < n := by omega
    have hr : 0 < r n := by
      dsimp [r]; rw [scale_eq ha hα]; exact div_pos (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn0) _) ha
    have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    let e := b.estimate n ω
    let w := v.estimate n ω
    let β := α
    have heR : r n*|e|≤R := by
      have hh : ‖(O n ω).1‖≤‖O n ω‖ := by rw [Prod.norm_def]; exact le_max_left _ _
      exact (by simpa only [O,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh : r n*|e|≤‖O n ω‖).trans hOb
    have hwR : N n*|w-Real.log a|≤K := by
      have hh : ‖(O n ω).2‖≤‖O n ω‖ := by rw [Prod.norm_def]; exact le_max_right _ _
      have h' : N n*|w-Real.log a|≤‖O n ω‖ := by
        simpa only [O,rootNError,smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg n)] using hh
      exact (h'.trans hOb).trans hKR
    have heδ : |e| < δ := by
      have h := (div_lt_iff₀ hδ).mp hrlarge
      apply (lt_of_mul_lt_mul_left ?_ hr.le)
      nlinarith only [heR,h]
    have hβK : N n*|β-α|≤K := by simp [β,hK.le]
    have hwδ : |w-Real.log a| < δ := by
      have h := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hNlarge)
      exact lt_of_mul_lt_mul_left (by nlinarith only [hwR,h]) hN.le
    have hβδ : |β-α| < δ := by
      have h := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hNlarge)
      exact lt_of_mul_lt_mul_left (by nlinarith only [hβK,h]) hN.le
    have hfit := (hwmax n hn).1
    have hefit := (hwmax n hn).2.1
    have hvfit := (hwmax n hn).2.2
    have hβm : 1 < (X n ω).2.2 := by linarith only [(hshape _ hnear).1,hγ]
    have hξm : (m.estimate n ω).2.2 < 0 := by
      by_contra! h
      have hh : -1/(m.estimate n ω).2.2 ≤ 0 := div_nonpos_of_nonpos_of_nonneg (by norm_num) h
      change 1 < -1/(m.estimate n ω).2.2 at hβm
      linarith only [hh,hβm]
    have hfm := heldShape_fit_feasible ha h1 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i)
      (m.estimate n ω) hfit.1.1 hξm hβm hfit.2
    obtain ⟨hfe,hE⟩ := endpoint_oracle_stationary ha h1 hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hefit
    let Kbox : Set Param := Metric.ball t δ ∩ {q : Param | ∀ i < n,0 < q.1+s.obs i ω}
    have hKbox : Convex ℝ Kbox := feasibleBox_convex (fun i ↦ s.obs i ω) n t δ
    have hKb : (e,Real.log a,α) ∈ Kbox := ⟨logChart_dist_of_coords heδ (by simpa using hδ) (by simpa using hδ),hfe⟩
    have hKv : (0,w,β) ∈ Kbox := ⟨logChart_dist_of_coords (by simpa using hδ) hwδ hβδ,fun i _ ↦ by simpa using hwd i⟩
    have hKh : (e,w,β) ∈ Kbox := ⟨logChart_dist_of_coords heδ hwδ hβδ,hfe⟩
    have hKm : X n ω ∈ Kbox := ⟨hnear,hfm⟩
    have hβv : 1 < β := by linarith only [(hshape _ hKv.1).1,hγ]
    have hNzero : ∀ y : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) y 0 = 0 := hvfit
    have hKfeas (q : Param) (hq : q ∈ Kbox) : (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+s.obs i ω :=
      ⟨⟨(hshape _ hq.1).1,(hshape _ hq.1).2.trans (by norm_num)⟩,hq.2⟩
    have hS (q : Param) (hq : q ∈ Kbox) :=
      hsm q ((show dist q t < δ from hq.1).le.trans hδb) hq.2
    have hscore (p : Param) (hp : p.2.2=0) : |∑ i ∈ Finset.range n,lineScore (s.obs i ω) (e,w,β) p 0| ≤
        (4*L*K*(N n/r n))*mixedNorm (r n) (N n) p := by
      have hh := heldShape_residual_bound (fun i ↦ s.obs i ω) Kbox hKbox hγ hC.le hC0.le hKfeas hS
        e (Real.log a) α w β hKb hKv hKh hV hE p (by rw [hp]; exact hNzero _)
      exact hh.trans (scaled_hybrid_bound hn0 hr hL.le hK.le e (w-Real.log a) (β-α) p
        (heR.trans hKR) hwR hβK)
    have hmin : ∃ j < n, r n*(e+s.obs j ω) ≤ 2*R := by
      have hmin_eq := Threshold.sampleMin_eq_fin s hn0 ω
      letI : Nonempty (Fin n) := ⟨⟨0,hn0⟩⟩
      have hmem := Finset.min'_mem (Finset.univ.image (fun i : Fin n ↦ s.obs i ω))
        (Finset.univ_nonempty.image _)
      obtain ⟨j,_,hj⟩ := Finset.mem_image.mp hmem
      have hj' : s.obs j ω = Threshold.sampleMin s n ω := hj.trans hmin_eq.symm
      have hT' : r n*|Threshold.sampleMin s n ω| ≤ R := by
        simpa only [T,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hTb
      rw [← hj'] at hT'
      refine ⟨j,j.isLt,?_⟩
      have he' := mul_le_mul_of_nonneg_left (le_abs_self e) hr.le
      have hd' := mul_le_mul_of_nonneg_left (le_abs_self (s.obs j ω)) hr.le
      nlinarith only [heR,hT',he',hd']
    have hfitComp := heldShape_fit_log_compare (fun i ↦ s.obs i ω) (m.estimate n ω) (e,w,β)
      hfit.1.1 hξm hβm hfm hβv h1 rfl hfe hfit.2
    have hloc := heldShape_fractional_localization hn0 (fun i ↦ s.obs i ω) Kbox hKbox
      (fun q hq ↦ ⟨by linarith only [(hKfeas q hq).1.1,hγ],hq.2⟩)
      hr hc (show 0 < 2*R by positivity) hε (e,w,β) (X n ω) hKh hKm hfitComp
      (fun q hq p ↦ (hcur.2 q p ((show dist q t < δ from hq.1).le.trans hδa) hq.2).2)
      hmin (heldShape_chart_shape h1 hfit.1) hscore hsmall
    have hY0 : 0 ≤ Y n ω := by
      unfold Y mixedNorm
      exact (mul_nonneg hr.le (abs_nonneg _)).trans (le_max_left _ _)
    rw [Real.norm_of_nonneg hY0] at hF
    exact (not_lt_of_ge hF) hloc
  have hJlim : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := GPDJoint.failure_tendsto_of_ae_eventually (G:=fun n ↦ (J n)ᶜ)
      (fun n ↦ (hJ n).compl) hJev
    simpa only [compl_compl] using h
  filter_upwards [hA.eventually (Iio_mem_nhds hquarter),hOt,hTt,hJlim.eventually (Iio_mem_nhds hquarter)] with n hAt hOt' hTt' hJt
  have hBt : P (B n) < η/2/2 := (measure_mono (fun ω h ↦ hRO'.trans_lt h)).trans_lt hOt'
  have hDt : P (D n) < η/2/2 := (measure_mono (fun ω h ↦ hRT'.trans_lt h)).trans_lt hTt'
  have hsub : F n ⊆ (J n ∪ A n) ∪ (B n ∪ D n) := by
    intro ω hF
    by_cases hA : ω ∈ A n
    · exact Or.inl (Or.inr hA)
    by_cases hB : ω ∈ B n
    · exact Or.inr (Or.inl hB)
    by_cases hD : ω ∈ D n
    · exact Or.inr (Or.inr hD)
    exact Or.inl (Or.inl ⟨hF,fun h ↦ h.elim (fun h ↦ h.elim hA hB) hD⟩)
  have h1 : P (J n ∪ A n) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hJt hAt)
  have h2 : P (B n ∪ D n) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hBt hDt)
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add h1 h2))

theorem heldShape_critical_log_transfer {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (criticalRate n) (Real.sqrt n)
      (logChart (m.estimate n ω)-(b.estimate n ω,(heldShapeLogOracle ha (by linarith) s).estimate n ω,2))) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=2) ha
  let t : Param := (0,Real.log a,2)
  let r := criticalRate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let v := heldShapeLogOracle ha (show 0<2 by norm_num) s
  let H (n : ℕ) (ω : Ω) : Param := (b.estimate n ω,v.estimate n ω,2)
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let O (n : ℕ) (ω : Ω) := (r n*b.estimate n ω,rootNError v.estimate (Real.log a) n ω)
  have hα : (0:ℝ) < 2 := by norm_num
  have h1 : (1:ℝ)<2 := by norm_num
  have hrInf : Tendsto r atTop atTop := criticalRate_atTop
  have hNInf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := GPDJoint.critical_sqrt_ratio
  have hO : BoundedInProbability P O := heldShape_oracles_tight ha hα s b r
    (boundedInProbability_of_limit (critical_endpoint_oracle_limit ha s b hb))
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := heldShape_consistency ha h1 s m hm
  obtain ⟨δ1,hδ1,hδ1',c,hc,hcurv⟩ := critical_uniform_lineCurvature_mixed ha s
  obtain ⟨δ2,hδ2,C,hC,hsmooth⟩ := critical_uniform_smooth_cross ha s
  let γ := ((2:ℝ)-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let δ := min δ1 (min δ2 (min γ ((1/2:ℝ))))
  have hδ : 0 < δ := lt_min hδ1 (lt_min hδ2 (lt_min hγ (by linarith)))
  have hδa : δ ≤ δ1 := min_le_left _ _
  have hδb : δ ≤ δ2 := (min_le_right _ _).trans (min_le_left _ _)
  have hδc : δ ≤ γ := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδd : δ ≤ (1/2:ℝ) := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  have hshape (q : Param) (hq : dist q t < δ) : 1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3 := by
    have hh := (abs_lt.mp (logChart_coord_bound hq).2.2)
    have hγeq : γ = (1/2:ℝ) := by norm_num [γ]
    rw [hγeq] at hδc ⊢
    constructor <;> linarith only [hh.1,hh.2,hδc,hδd]
  let C0 := |∫ d,d⁻¹ ∂distanceLaw a 2|+1
  have hC0 : 0 < C0 := by dsimp [C0]; positivity
  have hV0 : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∑ i ∈ Finset.range n,(s.obs i ω)⁻¹ ≤ C0*(n:ℝ) := by
    have hh := s.empiricalMean_tendsto_ae (measurable_id.inv) (inverse_distance_integrable ha h1)
    filter_upwards [hh] with ω hw
    have hi : (∫ d,d⁻¹ ∂distanceLaw a 2) < C0 := by dsimp [C0]; linarith [le_abs_self (∫ d,d⁻¹ ∂distanceLaw a 2)]
    filter_upwards [hw.eventually (Iio_mem_nhds hi),eventually_gt_atTop (0:ℕ)] with n hn hn0
    change empiricalMean s (fun d ↦ d⁻¹) n ω < C0 at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul] at hn
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hn).le
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha hα).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hmaxall : ∀ᵐ ω ∂P, ∀ n > 1,
      (m.estimate n ω ∈ heldShapeDomain 2 ∧ IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) (heldShapeDomain 2) (m.estimate n ω)) ∧
      IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a 2 (e+s.obs i ω)) univ (b.estimate n ω) ∧
      (∀ y : ℝ, (∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,v.estimate n ω,2) y 0)=0) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 1 < n
    · filter_upwards [hm n (by omega),hb n (by omega),heldShapeLogOracle_stationary ha hα s (show 0<n by omega)] with ω h1 h2 h3
      exact fun _ ↦ ⟨h1,h2,h3⟩
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hquarter : 0 < η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  obtain ⟨RO,hRO,hOt⟩ := hO (η/2/2) hquarter
  let R := RO+1
  have hR : 0 < R := by dsimp [R]; linarith
  have hRO' : RO ≤ R := by dsimp [R]; linarith
  let K := (1+2/a)*R
  have hK : 0 < K := by dsimp [K]; positivity
  have hKR : R ≤ K := by dsimp [K]; nlinarith only [mul_nonneg (show 0 ≤ 2/a by positivity) hR.le]
  have hKlog : (2/a)*R ≤ K := by dsimp [K]; linarith
  let L := C0+3*C/γ+13*C
  have hL : 0 < L := by dsimp [L]; positivity
  have hs : Tendsto (fun n ↦ (4*L*K*(N n/r n))*ε) atTop (𝓝 0) := by
    simpa only [mul_zero,zero_mul] using (hratio.const_mul (4*L*K)).mul_const ε
  let k := coefficient a 2
  have hk : 0<k := (edgeLaw ha hα).coefficient_pos
  have hs' : 0 < c*ε^2/(2*max 1 (8/k)) := by positivity
  let A (n : ℕ) : Set Ω := {ω | δ ≤ dist (X n ω) t}
  let B (n : ℕ) : Set Ω := {ω | R < ‖O n ω‖}
  let Clear (n : ℕ) : Set Ω := {ω | ∃ i : Fin n, s.obs i ω≤(R+ε)/r n}
  let Qbad (n : ℕ) : Set Ω := {ω | (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2<k/2}
  let D (n : ℕ) : Set Ω := Clear n ∪ Qbad n
  have hClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) := by
    have h := Edge.Gaussian.critical_clearance (edgeLaw ha hα) s (R+ε) (by positivity)
    have hh := ENNReal.tendsto_ofReal h
    rw [ENNReal.ofReal_zero] at hh
    exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)
  have hQbad : Tendsto (fun n ↦ P (Qbad n)) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln (edgeLaw ha hα)
      (edgeDensity ha h1) s) (k/2) (by positivity)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2<k/2 at hw
    change k/2≤‖(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2-k‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  have hDlim : Tendsto (fun n ↦ P (D n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [zero_add] using hClear.add hQbad) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)
  let F (n : ℕ) : Set Ω := {ω | ε ≤ ‖Y n ω‖}
  let J (n : ℕ) : Set Ω := F n \ (A n ∪ B n ∪ D n)
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hX) δ hδ
  have hB (n : ℕ) : MeasurableSet (B n) := by
    have hb := b.measurable_estimate n
    have hv := v.measurable_estimate n
    unfold B O rootNError
    exact measurableSet_lt measurable_const (by fun_prop)
  have hD (n : ℕ) : NullMeasurableSet (D n) P := by
    apply NullMeasurableSet.union
    · have he : Clear n = ⋃ i : Fin n, {ω | s.obs i ω≤(R+ε)/r n} := by ext ω; simp [Clear]
      rw [he]
      exact NullMeasurableSet.iUnion fun i ↦ nullMeasurableSet_le (s.law i).aemeasurable aemeasurable_const
    · apply nullMeasurableSet_lt _ aemeasurable_const
      exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (s.law i).aemeasurable.inv.pow_const 2)).div_const _
  have hAmeas (n : ℕ) : MeasurableSet (A n) := by
    have hm := m.measurable_estimate n
    unfold A X logChart chart
    exact measurableSet_le measurable_const (by fun_prop)
  have hFmeas (n : ℕ) : MeasurableSet (F n) := by
    have hm := m.measurable_estimate n
    have hb := b.measurable_estimate n
    have hv := v.measurable_estimate n
    unfold F Y X H logChart chart mixedNorm
    exact measurableSet_le measurable_const (by fun_prop)
  have hJ (n : ℕ) : NullMeasurableSet (J n) P :=
    (hFmeas n).nullMeasurableSet.diff (((hAmeas n).nullMeasurableSet.union (hB n).nullMeasurableSet).union (hD n))
  have hJev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∉ J n := by
    filter_upwards [hcurv,hsmooth,hV0,hsupp,hmaxall] with ω hwcurv hwsmooth hwV0 hwd hwmax
    filter_upwards [hwcurv,hwsmooth,hwV0,eventually_gt_atTop (1:ℕ),
      hrInf.eventually (eventually_gt_atTop (R/δ)),
      hNInf.eventually (eventually_gt_atTop (max (2*R/a) (K/δ))),
      hs.eventually (Iio_mem_nhds hs')] with n hcur hsm hV hn hrlarge hNlarge hsmall
    intro hbad
    have hF : ε ≤ ‖Y n ω‖ := hbad.1
    have hnear : dist (X n ω) t < δ := lt_of_not_ge (fun h ↦ hbad.2 (Or.inl (Or.inl h)))
    have hOb : ‖O n ω‖ ≤ R := le_of_not_gt (fun h ↦ hbad.2 (Or.inl (Or.inr h)))
    have hclear0 : ω∉Clear n := fun h ↦ hbad.2 (Or.inr (Or.inl h))
    have hQ0 : ω∉Qbad n := fun h ↦ hbad.2 (Or.inr (Or.inr h))
    have hn0 : 0 < n := by omega
    have hr : 0 < r n := Real.sqrt_pos.mpr (mul_pos (Nat.cast_pos.mpr hn0) (Real.log_pos (by exact_mod_cast hn)))
    have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    let e := b.estimate n ω
    let w := v.estimate n ω
    let β : ℝ := 2
    have heR : r n*|e|≤R := by
      have hh : ‖(O n ω).1‖≤‖O n ω‖ := by rw [Prod.norm_def]; exact le_max_left _ _
      exact (by simpa only [O,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh : r n*|e|≤‖O n ω‖).trans hOb
    have hwR : N n*|w-Real.log a|≤K := by
      have hh : ‖(O n ω).2‖≤‖O n ω‖ := by rw [Prod.norm_def]; exact le_max_right _ _
      have h' : N n*|w-Real.log a|≤‖O n ω‖ := by
        simpa only [O,rootNError,smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg n)] using hh
      exact (h'.trans hOb).trans hKR
    have heδ : |e| < δ := by
      have h := (div_lt_iff₀ hδ).mp hrlarge
      apply (lt_of_mul_lt_mul_left ?_ hr.le)
      nlinarith only [heR,h]
    have hβK : N n*|β-2|≤K := by simp [β,hK.le]
    have hwδ : |w-Real.log a| < δ := by
      have h := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hNlarge)
      exact lt_of_mul_lt_mul_left (by nlinarith only [hwR,h]) hN.le
    have hβδ : |β-2| < δ := by
      have h := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hNlarge)
      exact lt_of_mul_lt_mul_left (by nlinarith only [hβK,h]) hN.le
    have hfit := (hwmax n hn).1
    have hefit := (hwmax n hn).2.1
    have hvfit := (hwmax n hn).2.2
    have hβm : 1 < (X n ω).2.2 := by linarith only [(hshape _ hnear).1,hγ]
    have hξm : (m.estimate n ω).2.2 < 0 := by
      by_contra! h
      have hh : -1/(m.estimate n ω).2.2 ≤ 0 := div_nonpos_of_nonpos_of_nonneg (by norm_num) h
      change 1 < -1/(m.estimate n ω).2.2 at hβm
      linarith only [hh,hβm]
    have hfm := heldShape_fit_feasible ha h1 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i)
      (m.estimate n ω) hfit.1.1 hξm hβm hfit.2
    obtain ⟨hfe,hE⟩ := endpoint_oracle_stationary ha h1 hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hefit
    let Kbox : Set Param := Metric.ball t δ ∩ {q : Param | ∀ i < n,0 < q.1+s.obs i ω}
    have hKbox : Convex ℝ Kbox := feasibleBox_convex (fun i ↦ s.obs i ω) n t δ
    have hKb : (e,Real.log a,2) ∈ Kbox := ⟨logChart_dist_of_coords heδ (by simpa using hδ) (by simpa using hδ),hfe⟩
    have hKv : (0,w,β) ∈ Kbox := ⟨logChart_dist_of_coords (by simpa using hδ) hwδ hβδ,fun i _ ↦ by simpa using hwd i⟩
    have hKh : (e,w,β) ∈ Kbox := ⟨logChart_dist_of_coords heδ hwδ hβδ,hfe⟩
    have hKm : X n ω ∈ Kbox := ⟨hnear,hfm⟩
    have hβv : 1 < β := by linarith only [(hshape _ hKv.1).1,hγ]
    have hNzero : ∀ y : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) y 0 = 0 := hvfit
    have hKfeas (q : Param) (hq : q ∈ Kbox) : (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+s.obs i ω :=
      ⟨hshape _ hq.1,hq.2⟩
    have hS (q : Param) (hq : q ∈ Kbox) :=
      hsm q ((show dist q t < δ from hq.1).le.trans hδb) hq.2
    have hscore (p : Param) (hp : p.2.2=0) : |∑ i ∈ Finset.range n,lineScore (s.obs i ω) (e,w,β) p 0| ≤
        (4*L*K*(N n/r n))*mixedNorm (r n) (N n) p := by
      have hh := heldShape_residual_bound (fun i ↦ s.obs i ω) Kbox hKbox hγ hC.le hC0.le hKfeas hS
        e (Real.log a) 2 w β hKb hKv hKh hV hE p (by rw [hp]; exact hNzero _)
      exact hh.trans (scaled_hybrid_bound hn0 hr hL.le hK.le e (w-Real.log a) (β-2) p
        (heR.trans hKR) hwR hβK)
    have hclear : ∀ i<n,(R+ε)/r n≤s.obs i ω := fun i hi ↦
      (lt_of_not_ge (fun h ↦ hclear0 ⟨⟨i,hi⟩,h⟩)).le
    have hQcrit : k*(r n)^2/2 ≤ ∑ i∈Finset.range n,(s.obs i ω)⁻¹^2 := by
      have hh := (le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hQ0)
      nlinarith only [hh]
    have hfitComp := heldShape_fit_log_compare (fun i ↦ s.obs i ω) (m.estimate n ω) (e,w,β)
      hfit.1.1 hξm hβm hfm hβv h1 rfl hfe hfit.2
    have hloc := heldShape_critical_localization hn0 (fun i ↦ s.obs i ω) Kbox hKbox
      (fun q hq ↦ ⟨by linarith only [(hKfeas q hq).1.1,hγ],hq.2⟩)
      hr hc hR hε (e,w,β) (X n ω) hKh hKm hfitComp
      (fun q hq p ↦ (hcur.2 q p ((show dist q t < δ from hq.1).le.trans hδa) hq.2).2)
      hk heR hclear hQcrit (heldShape_chart_shape h1 hfit.1) hscore hsmall
    have hY0 : 0 ≤ Y n ω := by
      unfold Y mixedNorm
      exact (mul_nonneg hr.le (abs_nonneg _)).trans (le_max_left _ _)
    rw [Real.norm_of_nonneg hY0] at hF
    exact (not_lt_of_ge hF) hloc
  have hJlim : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := GPDJoint.failure_tendsto_of_ae_eventually (G:=fun n ↦ (J n)ᶜ)
      (fun n ↦ (hJ n).compl) hJev
    simpa only [compl_compl] using h
  filter_upwards [hA.eventually (Iio_mem_nhds hquarter),hOt,hDlim.eventually (Iio_mem_nhds hquarter),hJlim.eventually (Iio_mem_nhds hquarter)] with n hAt hOt' hDt hJt
  have hBt : P (B n) < η/2/2 := (measure_mono (fun ω h ↦ hRO'.trans_lt h)).trans_lt hOt'
  have hsub : F n ⊆ (J n ∪ A n) ∪ (B n ∪ D n) := by
    intro ω hF
    by_cases hA : ω ∈ A n
    · exact Or.inl (Or.inr hA)
    by_cases hB : ω ∈ B n
    · exact Or.inr (Or.inl hB)
    by_cases hD : ω ∈ D n
    · exact Or.inr (Or.inr hD)
    exact Or.inl (Or.inl ⟨hF,fun h ↦ h.elim (fun h ↦ h.elim hA hB) hD⟩)
  have h1 : P (J n ∪ A n) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hJt hAt)
  have h2 : P (B n ∪ D n) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hBt hDt)
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add h1 h2))




/-- The known-shape log-scale influence is the first score divided by the
one-dimensional information, expressed in the full inverse-score chart. -/
noncomputable def heldShapeInfluence (a α : ℝ) (z : Nuisance) : ℝ :=
  (a/α^2)*(Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α) z) 0

theorem heldShapeInfluence_continuous (a α : ℝ) : Continuous (heldShapeInfluence a α) := by
  unfold heldShapeInfluence
  fun_prop

theorem heldShapeInfluence_cancel {a α : ℝ} (ha : 0<a) (h1 : 1<α) (z : Nuisance) :
    heldShapeInfluence a α (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹ z) =
      (a/α^2)*z 0 := by
  unfold heldShapeInfluence
  have hi := (nuisance_score_moments ha h1).posDef.isUnit
  rw [← mul_apply_eq_comp,← map_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hi),map_one]
  rfl

theorem heldShapeLogOracle_linearization {a α : ℝ} (ha : 0<a) (h1 : 1<α)
    (s : IIDSample P (distanceLaw a α)) :
    TendstoInMeasure P (fun n ω ↦ rootNError (heldShapeLogOracle ha (by linarith) s).estimate
      (Real.log a) n ω -
      heldShapeInfluence a α (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))) atTop (fun _ ↦ 0) := by
  let hα : 0<α := by linarith
  let f := fun x : ℝ ↦ Real.log x/α
  have hd := ((Real.hasDerivAt_log (Real.rpow_pos_of_pos ha α).ne').div_const α).hasFDerivAt
  have H := Reparam.delta_remainder hd (powerMean_limit ha hα s)
  have hf : Real.log (a^α)/α=Real.log a := by rw [Real.log_rpow ha]; field_simp
  rw [hf] at H
  apply H.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hs : ∀ᵐ ω ∂P, ∀ i, 0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun d ↦ 0<d) (by fun_prop)).mpr (edgeLaw ha hα).distance_pos
  filter_upwards [powerMeanEstimator_ae ha hα s n,hs] with ω hw hobs
  rw [heldShapeInfluence_cancel ha h1]
  have he (i : ℕ) : nuisanceScore a α (s.obs i ω) 0 =
      α/a*((s.obs i ω)^α/a^α-1) := by
    change α/a*((s.obs i ω/a)^α-1)=_
    rw [Real.div_rpow (hobs i).le ha.le]
  have hpos : 0<a^α := Real.rpow_pos_of_pos ha α
  have hn0 : n=0 ∨ 0<n := Nat.eq_zero_or_pos n
  rcases hn0 with rfl|hn
  · simp [rootNError,normalizedScore]
  have hN : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hsq := Real.sq_sqrt (Nat.cast_nonneg n : 0≤(n:ℝ))
  congr 1
  rw [ContinuousLinearMap.toSpanSingleton_apply,smul_eq_mul,mul_comm]
  change (((a^α)⁻¹/α) * (Real.sqrt n * ((powerMeanEstimator ha hα s).estimate n ω-a^α))) =
    (a/α^2)*normalizedScore s (nuisanceScore a α) n ω 0
  rw [hw]
  unfold normalizedScore empiricalMean powerSample
  simp only [PiLp.smul_apply,WithLp.ofLp_sum,Finset.sum_apply,smul_eq_mul,id_eq,he,Finset.sum_sub_distrib,
    ← Finset.mul_sum,← Finset.sum_div,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
  field_simp [hpos.ne',ha.ne',hα.ne',hN.ne',show (n:ℝ)≠0 from Nat.cast_ne_zero.mpr hn.ne']
  rw [hsq]
  <;> ring

theorem heldShapeLogOracle_limit {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) :
    TendstoInDistribution (rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/α^2).toNNReal) := by
  let f := fun x : ℝ ↦ Real.log x/α
  let c := (a^α)⁻¹/α
  have h := ((Real.hasDerivAt_log (Real.rpow_pos_of_pos ha α).ne').div_const α).hasFDerivAt
  have H := Reparam.delta_method h (show Measurable f by unfold f; fun_prop)
    (powerMean_limit ha hα s)
  have hf : Real.log (a^α)/α=Real.log a := by rw [Real.log_rpow ha]; field_simp
  rw [hf] at H
  have hm : (gaussianReal 0 (((coefficient a α)^2)⁻¹ : ℝ).toNNReal).map
      (fun x ↦ c*x)=gaussianReal 0 (1/α^2).toNNReal := by
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_mul,Real.coe_toNNReal',NNReal.coe_mk]
    rw [max_eq_left (by positivity : (0:ℝ)≤((coefficient a α)^2)⁻¹),
      max_eq_left (by positivity : (0:ℝ)≤1/α^2)]
    rw [← inv_pow,powerMean_truth ha]
    dsimp [c]
    field_simp [show a^α≠0 from (Real.rpow_pos_of_pos ha α).ne']
    <;> ring
  refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := H.tendsto
  have eq : (⟨_,inferInstance⟩ : ProbabilityMeasure ℝ)=
      ⟨gaussianReal 0 (1/α^2).toNNReal,inferInstance⟩ :=
    Subtype.ext (show (gaussianReal 0 (((coefficient a α)^2)⁻¹ : ℝ).toNNReal).map
      ((ContinuousLinearMap.toSpanSingleton ℝ c) ∘ id)=_ from by
      have he : ((ContinuousLinearMap.toSpanSingleton ℝ c) ∘ id) = (fun x ↦ c*x) := by
        funext x; simp [ContinuousLinearMap.toSpanSingleton_apply,smul_eq_mul,mul_comm]
      rw [he,hm])
  rw [eq] at hh
  simp only [Measure.map_id]
  exact hh

theorem heldShapeInfluence_law {a α : ℝ} (ha : 0<a) (h1 : 1<α)
    (s : IIDSample P (distanceLaw a α)) :
    (multivariateGaussian 0 (information a α)⁻¹).map (heldShapeInfluence a α) =
      gaussianReal 0 (1/α^2).toNNReal := by
  let f := heldShapeInfluence a α
  let Q := (multivariateGaussian 0 (information a α)⁻¹).map f
  let : IsProbabilityMeasure Q := (Measure.isProbabilityMeasure_map_iff
    (heldShapeInfluence_continuous a α).measurable.aemeasurable).mpr inferInstance
  have h := (nuisance_score_clt ha h1 s).continuous_comp (heldShapeInfluence_continuous a α)
  have h' : TendstoInDistribution (fun n ω ↦ f
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))) atTop id (fun _ ↦ P) Q := by
    refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have hh := h.tendsto
    have eq : (⟨Q.map id,inferInstance⟩ : ProbabilityMeasure ℝ)=
        ⟨(multivariateGaussian 0 (information a α)⁻¹).map (heldShapeInfluence a α ∘ id),inferInstance⟩ :=
      Subtype.ext (by simp only [Measure.map_id,Function.comp_id,Q,f])
    rw [eq]
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext rfl
  have H := limit_of_sub_tendstoInMeasure h'
    (fun n ↦ (((heldShapeLogOracle ha (by linarith) s).measurable_estimate n).sub_const _).const_mul _ |>.aemeasurable)
    (heldShapeLogOracle_linearization ha h1 s)
  have H' := heldShapeLogOracle_limit ha (show 0<α by linarith) s
  have he := tendsto_nhds_unique H.tendsto H'.tendsto
  have he' := congrArg (fun p : ProbabilityMeasure ℝ ↦ (p : Measure ℝ)) he
  change Q.map id=(gaussianReal 0 (1/α^2).toNNReal).map id at he'
  rw [Measure.map_id,Measure.map_id] at he'
  exact he'

/-- Joint weak convergence of the edge oracle and the restricted log-scale
score, obtained by applying the actual one-dimensional information
projection to the existing joint two-dimensional score law. -/
theorem heldShape_project_joint {a α : ℝ} (ha : 0<a) (h1 : 1<α)
    (s : IIDSample P (distanceLaw a α))
    {R : Measure ℝ} [IsProbabilityMeasure R] {Y : ℕ→Ω→ℝ}
    (h : TendstoInDistribution (fun n ω ↦ (Y n ω,
      Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))) atTop id (fun _ ↦ P)
        (R.prod (multivariateGaussian 0 (information a α)⁻¹))) :
    TendstoInDistribution (fun n ω ↦ (Y n ω,rootNError
      (heldShapeLogOracle ha (by linarith) s).estimate (Real.log a) n ω))
      atTop id (fun _ ↦ P) (R.prod (gaussianReal 0 (1/α^2).toNNReal)) := by
  let f := heldShapeInfluence a α
  let g : ℝ×Nuisance→ℝ×ℝ := Prod.map id f
  have hg : Continuous g := continuous_id.prodMap (heldShapeInfluence_continuous a α)
  have H := h.continuous_comp hg
  have hmap : (R.prod (multivariateGaussian 0 (information a α)⁻¹)).map g =
      R.prod (gaussianReal 0 (1/α^2).toNNReal) := by
    unfold g
    rw [← Measure.map_prod_map _ _ measurable_id (heldShapeInfluence_continuous a α).measurable,
      Measure.map_id,heldShapeInfluence_law ha h1 s]
  have ho : TendstoInDistribution (fun n ω ↦ (Y n ω,f
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)))) atTop id (fun _ ↦ P)
      (R.prod (gaussianReal 0 (1/α^2).toNNReal)) := by
    refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have hh := H.tendsto
    have eq : (⟨(R.prod (multivariateGaussian 0 (information a α)⁻¹)).map (g ∘ id),
        inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=
        ⟨R.prod (gaussianReal 0 (1/α^2).toNNReal),inferInstance⟩ :=
      Subtype.ext (by simpa only [Function.comp_id] using hmap)
    rw [eq] at hh
    simp only [Measure.map_id]
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext rfl
  apply limit_of_sub_tendstoInMeasure ho
  · intro n
    exact ((h.forall_aemeasurable n).fst).prodMk
      ((((heldShapeLogOracle ha (by linarith) s).measurable_estimate n).sub_const _).const_mul _).aemeasurable
  · have he := heldShapeLogOracle_linearization ha h1 s
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    apply (he ε hε).congr
    intro n
    congr 1
    ext ω
    simp only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,le_max_iff,
      Set.mem_setOf_eq,not_le.mpr hε,false_or,f]

/-- The endpoint and free log-scale in the physical reported parameters. -/
noncomputable def heldShapeError (a : ℝ) (r : ℕ→ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ×ℝ :=
  (r n*(logChart (m.estimate n ω)).1,
    Real.sqrt n*((logChart (m.estimate n ω)).2.1-Real.log a))

theorem heldShape_error_measurable (a : ℝ) (r : ℕ→ℝ) (m : EstimatorSequence Ω Param) (n : ℕ) :
    Measurable (heldShapeError a r m n) := by
  unfold heldShapeError logChart chart
  have := m.measurable_estimate n
  fun_prop

theorem heldShape_error_transfer {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (b : EstimatorSequence Ω ℝ) (r : ℕ→ℝ) (hr : ∀ᶠ n in atTop,0≤r n)
    (h : TendstoInMeasure P (fun n ω ↦ mixedNorm (r n) (Real.sqrt n)
      (logChart (m.estimate n ω)-(b.estimate n ω,
        (heldShapeLogOracle ha hα s).estimate n ω,α))) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ heldShapeError a r m n ω-(r n*b.estimate n ω,
      rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a) n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h ε hε)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hr] with n hn
  apply measure_mono
  intro ω hw
  change ε≤‖heldShapeError a r m n ω-(r n*b.estimate n ω,
    rootNError (heldShapeLogOracle ha hα s).estimate (Real.log a) n ω)-0‖ at hw
  let q := logChart (m.estimate n ω)
  let w := (heldShapeLogOracle ha hα s).estimate n ω
  change ε≤‖mixedNorm (r n) (Real.sqrt n) (q-(b.estimate n ω,w,α))-0‖
  rw [sub_zero]
  let M := mixedNorm (r n) (Real.sqrt n) (q-(b.estimate n ω,w,α))
  have hcoords := mixedNorm_coords (r:=r n) (N:=Real.sqrt n) (q-(b.estimate n ω,w,α))
  have hM : 0≤M := (mul_nonneg hn (abs_nonneg _)).trans hcoords.1
  rw [Real.norm_of_nonneg hM]
  apply hw.trans
  unfold heldShapeError rootNError
  rw [sub_zero,Prod.mk_sub_mk,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
  change max |r n*q.1-r n*b.estimate n ω|
      |Real.sqrt n*(q.2.1-Real.log a)-Real.sqrt n*(w-Real.log a)|≤M
  rw [show r n*q.1-r n*b.estimate n ω=r n*(q.1-b.estimate n ω) by ring,
    show Real.sqrt n*(q.2.1-Real.log a)-Real.sqrt n*(w-Real.log a)=
      Real.sqrt n*(q.2.1-w) by ring,abs_mul,abs_mul,abs_of_nonneg hn,
      abs_of_nonneg (Real.sqrt_nonneg n)]
  exact max_le hcoords.1 hcoords.2.1

/-- Fractional held-shape GEV MLE, with independent Poisson endpoint and
Gaussian log-scale coordinates. -/
theorem heldShape_fractional_joint_limit {a α : ℝ} (ha : 0<a) (h1 : 1<α) (h2 : α<2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (heldShapeError a (Edge.scale (coefficient a α) α) m)
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod (gaussianReal 0 (1/α^2).toNNReal)) := by
  let := poissonLaw_probability α
  obtain ⟨b,hb⟩ := endpointOracle_exists ha h1 s
  have hj := heldShape_project_joint ha h1 s (endpoint_score_joint ha h1 h2 s b hb)
  have ht := heldShape_error_transfer ha (show 0<α by linarith) s m b _
    ((Edge.scale_tendsto (edgeLaw ha (show 0<α by linarith))).eventually (eventually_ge_atTop 0))
    (heldShape_fractional_log_transfer ha h1 h2 s m hm b hb)
  exact limit_of_sub_tendstoInMeasure hj (fun n ↦ (heldShape_error_measurable a _ m n).aemeasurable) ht

/-- Critical held-shape GEV MLE at sqrt(n log n), jointly with the
regular log-scale coordinate. -/
theorem heldShape_critical_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : HeldShapeFits s m) :
    TendstoInDistribution (heldShapeError a criticalRate m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (gaussianReal 0 (1/2^2:ℝ).toNNReal)) := by
  obtain ⟨b,hb⟩ := endpointOracle_exists ha (by norm_num : (1:ℝ)<2) s
  have hp := heldShape_project_joint ha (by norm_num : (1:ℝ)<2) s (critical_inverse_score_joint ha s)
  have hj : TendstoInDistribution (fun n ω ↦ (criticalRate n*b.estimate n ω,
      rootNError (heldShapeLogOracle ha (by norm_num : (0:ℝ)<2) s).estimate (Real.log a) n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod
        (gaussianReal 0 (1/2^2:ℝ).toNNReal)) := by
    apply limit_of_sub_tendstoInMeasure hp
    · intro n
      exact ((b.measurable_estimate n).const_mul _).aemeasurable.prodMk (hp.forall_aemeasurable n).snd
    · have he := critical_endpoint_oracle_linearization ha s b hb
      rw [tendstoInMeasure_iff_norm] at he ⊢
      intro ε hε
      apply (he ε hε).congr
      intro n
      congr 1
      ext ω
      simp only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,le_max_iff,
        Set.mem_ofPred_eq,not_le.mpr hε,or_false]
  have ht := heldShape_error_transfer ha (show (0:ℝ)<2 by norm_num) s m b criticalRate
    (Eventually.of_forall fun n ↦ Real.sqrt_nonneg _) (heldShape_critical_log_transfer ha s m hm b hb)
  exact limit_of_sub_tendstoInMeasure hj (fun n ↦ (heldShape_error_measurable a _ m n).aemeasurable) ht

end Asymptotics.Endpoint.GEV
end
