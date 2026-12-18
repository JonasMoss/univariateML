module

public import Asymptotics.Families.NSBetaPairContact
public import Asymptotics.Families.NSBetaFullLaw
public import Asymptotics.Families.NSBetaConditionalTwoBelowTwoStatistics
public import Asymptotics.Families.GPDHeldShapeJointSupport
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Families.GPDHeldShapeShift
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-!
# Joint beta endpoint laws at contact

Beta(1,b) is the held-shape generalized Pareto model with threshold L,
shape -1/b and scale (U-L)/b. Fit the full likelihood, then transfer the
width limit to the physical endpoint using the faster contact rate.

## Deviations

The true interval is (0,1). Shapes are fixed. Contact errors point
inward and come first, and a noncontact error points outward.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaPairContact
open Endpoint Endpoint.GPDJoint

variable {b : ℝ} {n : ℕ}

private theorem chart (hb : 1 < b) {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : feasible x 1 b p) :
    fitLikelihood (fun i ↦ x i-p.1) (unchart (p.2-p.1) b) =
      exp (UnivariateML.NonstandardBeta.logLik x p.1 p.2 (1,b) +
        (n:ℝ) * (log b + UnivariateML.Beta.logBeta (1,b))) := by
  have hu := hp.2.2.2.resolve_left hb.ne'
  have hw := sub_pos.mpr hp.1
  rw [fitLikelihood_chart _ hw hb (fun i ↦ sub_nonneg.mpr (hp.2.1 i).1)
    (fun i ↦ sub_lt_sub_right (hu i) _)]
  congr 1
  have hd (i : Fin n) := log_div (sub_pos.mpr (hu i)).ne' hw.ne'
  simp only [jointLog,Endpoint.logLik,UnivariateML.NonstandardBeta.logLik,
    sub_self,zero_mul,zero_add,sub_sub_sub_cancel_right,hd,Finset.sum_sub_distrib,
    ← Finset.mul_sum,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

theorem Winner.gpd (hb : 1 < b) {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : Winner x 1 b p) (t w : ℝ) (hw : 0 < w) :
    fitLikelihood (fun i ↦ x i-t) (unchart w b) ≤
      fitLikelihood (fun i ↦ x i-p.1) (unchart (p.2-p.1) b) := by
  rw [chart hb hp.1]
  by_cases h : ∀ i, t ≤ x i ∧ x i < t+w
  · have hq : feasible x 1 b (t,t+w) :=
      ⟨lt_add_of_pos_right _ hw,fun i ↦ ⟨(h i).1,(h i).2.le⟩,Or.inl rfl,Or.inr fun i ↦ (h i).2⟩
    have he := chart hb hq
    simp only [add_sub_cancel_left] at he
    rw [he,exp_le_exp]
    apply add_le_add_left
    by_cases e : (t,t+w) = p
    · subst p; exact le_rfl
    exact (hp.2 _ hq e).le
  push Not at h
  obtain ⟨i,hi⟩ := h
  have hz : fitLikelihood (fun i ↦ x i-t) (unchart w b) = 0 := by
    refine Finset.prod_eq_zero (Finset.mem_univ i) ?_
    change density (x i-t) (w/b) (-1/b) = 0
    by_cases hl : t ≤ x i
    · exact density_zero_of_contact hw hb (sub_nonneg.mpr hl) (by linarith [hi hl])
    unfold density
    exact ite_eq_right fun H ↦ hl (sub_nonneg.mp H.2.1)
  rw [hz]
  exact (exp_pos _).le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ}

noncomputable def lower (m : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩

noncomputable def width (m : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ (m.estimate n w).2 - (m.estimate n w).1,
    fun n ↦ (m.measurable_estimate n).snd.sub (m.measurable_estimate n).fst⟩

omit [IsProbabilityMeasure P] in
theorem Exact.gpd (hb : 1 < b) {s : IIDSample P (powerBetaLaw b)}
    {m : EstimatorSequence Ω (ℝ × ℝ)} (hm : Exact s 1 b m) :
    FreeThresholdHeldShapeFits s (lower m) (width m) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ zero_le) fun n ↦ measure_mono ?_
  intro w hw h
  exact hw ⟨sub_pos.mpr h.1.1,h.gpd hb⟩

private theorem power_eq (hb : 0 < b) : betaMeasure 1 b = powerBetaLaw b := by
  rw [← NSBetaJoint.betaMeasure_reflect hb one_pos,NSBetaEdge.beta_unit_law hb]
  rfl

noncomputable def rate (b : ℝ) : ℕ → ℝ :=
  if b < 2 then endpointScale b else if b = 2 then criticalRate else regularRate

noncomputable def marginal (b : ℝ) : ProbabilityMeasure ℝ :=
  if b < 2 then
    let := poissonLaw_probability b
    ⟨(poissonLaw b).map (poissonRoot b),
      (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot b).aemeasurable).mpr
        inferInstance⟩
  else if b = 2 then ⟨gaussianReal 0 1,inferInstance⟩
  else ⟨gaussianReal 0 ((b-2)/b).toNNReal,inferInstance⟩

private theorem sublinear (hb : 1 < b) :
    Tendsto (fun n : ℕ ↦ rate b n/(n:ℝ)) atTop (𝓝 0) := by
  unfold rate
  split
  · exact fractional_rate_sublinear hb
  split
  · exact critical_rate_sublinear
  apply regularRate_atTop.inv_tendsto_atTop.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnp : 0 < (n:ℝ) := by exact_mod_cast hn
  change (Real.sqrt (n:ℝ))⁻¹ = Real.sqrt (n:ℝ)/(n:ℝ)
  field_simp [Real.sqrt_pos.mpr hnp |>.ne']
  nlinarith [Real.sq_sqrt hnp.le]

/-- A sublinear width normalization makes the opposite endpoint
insensitive to the n-rate threshold error. -/
theorem endpoint_of_width {r : ℕ → ℝ} (h0 : r 0 = 0)
    (hr : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q] (m : EstimatorSequence Ω (ℝ × ℝ))
    (h : TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(lower m).estimate n w,
      r n*((width m).estimate n w-1))) atTop id (fun _ ↦ P) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(m.estimate n w).1,
      r n*((m.estimate n w).2-1))) atTop id (fun _ ↦ P) Q := by
  have ht : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ r n/(n:ℝ)) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (Eventually.of_forall fun _ ↦ hr)
  have H := h.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := fun z : (ℝ × ℝ) × ℝ ↦ (z.1.1,z.1.2 + z.2*z.1.1))
    (by fun_prop) ht (fun _ ↦ aemeasurable_const)
  refine H.congr (fun n ↦ Eventually.of_forall fun w ↦ ?_)
    (Eventually.of_forall fun z ↦ by simp)
  simp only [lower,width]
  by_cases hn : n = 0
  · simp [hn,h0]
  have hne : (n:ℝ) ≠ 0 := by exact_mod_cast hn
  rw [← mul_assoc,div_mul_cancel₀ _ hne]
  congr 1
  ring

private theorem lower_limit (hb : 1 < b) (s : IIDSample P ν) (he : ν = powerBetaLaw b)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : Exact s 1 b m) :
    let := isProbabilityMeasure_expMeasure (zero_lt_one.trans hb)
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(m.estimate n w).1,
      rate b n*((m.estimate n w).2-1))) atTop id (fun _ ↦ P)
        ((expMeasure b).prod (marginal b : Measure ℝ)) := by
  subst ν
  intro
  have h0 : rate b 0 = 0 := by
    have : 0 < b := zero_lt_one.trans hb
    unfold rate
    split_ifs <;> simp [endpointScale,criticalRate,regularRate,this.ne']
  apply endpoint_of_width h0 (sublinear hb)
  have hf := hm.gpd hb
  rcases lt_trichotomy b 2 with h|rfl|h
  · simp only [rate,marginal,h,ite_true]
    exact held_shape_fractional_joint_limit hb h s _ _ hf
  · simp only [rate,marginal,lt_self_iff_false,ite_true,ite_false]
    exact held_shape_critical_joint_limit s _ _ hf
  · simp only [rate,marginal,h.not_gt,h.ne',ite_false]
    exact held_shape_regular_negative_joint_limit h s _ _ hf

private theorem uniform_eq : betaMeasure 1 1 = Threshold.uniformLaw 0 1 := by
  have h : betaPDF 1 1 = (Ioo (0:ℝ) 1).indicator 1 := by
    ext x
    simp [betaPDF,betaPDFReal,beta,Gamma_add_one,indicator,apply_ite ENNReal.ofReal]
  simp [betaMeasure,h,withDensity_indicator_one measurableSet_Ioo,Threshold.uniformLaw]

/-- Lower contact and upper outward error have independent limits. -/
theorem lower_global (hb : 1 < b) (s : IIDSample P (betaMeasure 1 b)) :
    let := isProbabilityMeasure_expMeasure (zero_lt_one.trans hb)
    (∃ m, Attains s 1 b m) ∧ ∀ m, Exact s 1 b m →
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(m.estimate n w).1,
        rate b n*((m.estimate n w).2-1))) atTop id (fun _ ↦ P)
          ((expMeasure b).prod (marginal b : Measure ℝ)) := by
  let : NullSingletonClass (betaMeasure 1 b) := by unfold betaMeasure; infer_instance
  exact ⟨exists_lower hb.le s,lower_limit hb s (power_eq (zero_lt_one.trans hb))⟩

open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)

/-- Upper contact and lower outward error, in that order. -/
theorem upper_global (hb : 1 < b) (s : IIDSample P (betaMeasure b 1)) :
    let := isProbabilityMeasure_expMeasure (zero_lt_one.trans hb)
    (∃ m, Attains s b 1 m) ∧ ∀ m, Exact s b 1 m →
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(m.estimate n w).2),
        rate b n*(-(m.estimate n w).1))) atTop id (fun _ ↦ P)
          ((expMeasure b).prod (marginal b : Measure ℝ)) := by
  have hb0 := zero_lt_one.trans hb
  let t := reflect hb0 one_pos s
  have ht : ∀ i w, t.obs i w = 1 - s.obs i w := reflect_obs hb0 one_pos s
  have hs (i : ℕ) (w : Ω) : s.obs i w = 1 - t.obs i w := by rw [ht,sub_sub_cancel]
  obtain ⟨⟨m,hm⟩,H⟩ := lower_global hb t
  refine ⟨⟨mirror m,fun n hn ↦ ?_⟩,fun u hu ↦ ?_⟩
  · filter_upwards [hm n hn] with w hw
    exact hw.reflect one_pos hb0 (fun i ↦ hs i w)
  have he : Exact t 1 b (mirror u) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu
      (fun _ ↦ bot_le) fun n ↦ measure_mono ?_
    intro w hw h
    exact hw (h.reflect hb0 one_pos (fun i ↦ ht i w))
  simpa [mirror,flip] using H _ he

private theorem range_limit [NullSingletonClass ν] (s : IIDSample P ν)
    (he : ν = Threshold.uniformLaw 0 1) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : Exact s 1 1 m) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0:ℝ) < 1)
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(m.estimate n w).1,
      (n:ℝ)*(1-(m.estimate n w).2))) atTop id (fun _ ↦ P)
        ((expMeasure 1).prod (expMeasure 1)) := by
  subst ν
  intro
  have hl : TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*Threshold.sampleMin s n w,
      (n:ℝ)*(1-Threshold.sampleMax s n w))) atTop id (fun _ ↦ P)
        ((expMeasure 1).prod (expMeasure 1)) := by
    simpa using Threshold.uniform_joint_limit (show (0:ℝ) < 1 from one_pos) s
  apply limit_of_sub_tendstoInMeasure hl
  · intro n
    have := m.measurable_estimate n
    exact Measurable.aemeasurable (by fun_prop)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_ge_atTop 2] with n hn
  have hn' : 0 < n := by omega
  apply measure_mono_ae
  filter_upwards [Threshold.ae_nonconstant s hn] with w hw
  intro hbad hwin
  have h : m.estimate n w = (Threshold.sampleMin s n w,Threshold.sampleMax s n w) := by
    rw [Threshold.sampleMin_eq_fin s hn',Threshold.sampleMax_eq_fin s hn']
    exact hwin.unique (uniform_winner hn' _ hw)
  simp [h,hε.not_ge] at hbad

/-- Two contacts give the range and two independent unit exponentials. -/
theorem uniform_global (s : IIDSample P (betaMeasure 1 1)) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0:ℝ) < 1)
    (∃ m, Attains s 1 1 m) ∧ ∀ m, Exact s 1 1 m →
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(m.estimate n w).1,
        (n:ℝ)*(1-(m.estimate n w).2))) atTop id (fun _ ↦ P)
          ((expMeasure 1).prod (expMeasure 1)) := by
  let : NullSingletonClass (betaMeasure 1 1) := by unfold betaMeasure; infer_instance
  exact ⟨exists_lower le_rfl s,range_limit s uniform_eq⟩

end Asymptotics.NSBetaPairContact
end
