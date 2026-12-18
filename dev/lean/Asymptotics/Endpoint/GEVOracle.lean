module

public import Asymptotics.Endpoint.GEVScore

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Known nuisance endpoint oracle, in shifted distance coordinates. -/
@[expose] def EndpointOracle {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (b : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, IsMaxOn
    (fun e ↦ ∏ i : Fin n, distanceDensity a α (e+s.obs i ω)) univ (b.estimate n ω)

theorem distanceDensity_continuous {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    Continuous (distanceDensity a α) := by
  have he : distanceDensity a α = fun d ↦ coefficient a α*α*(max d 0)^(α-1)*
      Real.exp (-(a⁻¹*max d 0)^α) := by
    funext d
    by_cases hd : 0 < d
    · simp [distanceDensity,hd,max_eq_left hd.le]
    · simp [distanceDensity,hd,max_eq_right (le_of_not_gt hd),Real.zero_rpow (show α-1 ≠ 0 by linarith)]
  rw [he]
  fun_prop (disch := first | exact Or.inr (by linarith) | positivity)

theorem distanceDensity_atTop {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    Tendsto (distanceDensity a α) atTop (𝓝 0) := by
  have ht : Tendsto (fun d : ℝ ↦ (a⁻¹*d)^α) atTop atTop :=
    (tendsto_rpow_atTop (show 0 < α by linarith)).comp
      (Tendsto.const_mul_atTop (inv_pos.mpr ha) tendsto_id)
  have hh := ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero ((α-1)/α) 1 one_pos).comp ht).const_mul (α/a)
  rw [mul_zero] at hh
  refine hh.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℝ)] with d hd
  change α/a*(((a⁻¹*d)^α)^((α-1)/α)*Real.exp (-1*(a⁻¹*d)^α)) = _
  rw [← Real.rpow_mul (mul_nonneg (inv_nonneg.mpr ha.le) hd.le),
    show α*((α-1)/α)=α-1 by field_simp,neg_one_mul,
    Real.mul_rpow (inv_nonneg.mpr ha.le) hd.le,distanceDensity,ite_eq_left hd]
  have hp : (a⁻¹)^(α-1)*a⁻¹ = (a⁻¹)^α := by
    calc
      _ = (a⁻¹)^(α-1)*(a⁻¹)^(1:ℝ) := by rw [Real.rpow_one]
      _ = _ := by rw [← Real.rpow_add (inv_pos.mpr ha)]; congr 1; ring
  unfold coefficient
  rw [div_eq_mul_inv, ← hp]
  ring

/-- A finite nonempty sample with positive distances has an attained endpoint oracle. -/
theorem endpointOracle_attained {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) (hd : ∀ i, 0 < d i) :
    ∃ b, IsMaxOn (fun e ↦ ∏ i, distanceDensity a α (e+d i)) univ b := by
  let F (e : ℝ) := ∏ i, distanceDensity a α (e+d i)
  have hf (i : Fin n) : Continuous (fun e : ℝ ↦ distanceDensity a α (e+d i)) :=
    (distanceDensity_continuous ha hα).comp (continuous_id.add continuous_const)
  have hF : Continuous F := by
    unfold F
    fun_prop
  have h0 : 0 < F 0 := by
    apply Finset.prod_pos
    intro i _
    simp only [zero_add,distanceDensity,ite_eq_left (hd i),coefficient]
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith))
      (Real.rpow_pos_of_pos (hd i) _)) (Real.exp_pos _)
  have htop : Tendsto F atTop (𝓝 0) := by
    have h (I : Finset (Fin n)) : Tendsto (fun e : ℝ ↦ ∏ i ∈ I, distanceDensity a α (e+d i)) atTop
        (𝓝 (∏ _i ∈ I, (0:ℝ))) := by
      classical
      induction I using Finset.induction_on with
      | empty => simp
      | insert i I hi ih =>
        simp only [Finset.prod_insert hi]
        exact ((distanceDensity_atTop ha hα).comp
          (tendsto_atTop_add_const_right _ (d i) tendsto_id)).mul ih
    simpa [F,Finset.prod_const,Finset.card_univ,Fintype.card_fin,zero_pow hn.ne'] using h Finset.univ
  obtain ⟨B,hB⟩ := eventually_atTop.mp (htop.eventually (Iio_mem_nhds h0))
  let l := min 0 (-d ⟨0,hn⟩)
  let u := max 0 B
  have hmem : (0:ℝ) ∈ Icc l u := ⟨min_le_left _ _,le_max_left _ _⟩
  obtain ⟨b,hb,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨0,hmem⟩ hF.continuousOn
  refine ⟨b,?_⟩
  intro e _
  change F e ≤ F b
  by_cases he : e ∈ Icc l u
  · exact hm he
  · have he' : e < l ∨ u < e := by
      by_contra! h
      exact he ⟨h.1,h.2⟩
    rcases he' with he' | he'
    · have hz : distanceDensity a α (e+d ⟨0,hn⟩) = 0 := by
        have hh := he'.le.trans (min_le_right 0 (-d ⟨0,hn⟩))
        simp [distanceDensity,not_lt.mpr (by linarith : e+d ⟨0,hn⟩ ≤ 0)]
      have hzero : F e = 0 := Finset.prod_eq_zero (Finset.mem_univ ⟨0,hn⟩) hz
      rw [hzero]
      exact h0.le.trans (hm hmem)
    · exact (hB e ((le_max_right 0 B).trans he'.le)).le.trans (hm hmem)

@[expose] noncomputable def endpointFit {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (d : Fin n → ℝ) : ℝ :=
  if h : 0 < n ∧ ∀ i, 0 < d i then (endpointOracle_attained ha hα h.1 d h.2).choose else 0

theorem endpointFit_max {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) (hd : ∀ i, 0 < d i) :
    IsMaxOn (fun e ↦ ∏ i, distanceDensity a α (e+d i)) univ (endpointFit ha hα d) := by
  unfold endpointFit
  rw [dite_eq_left ⟨hn,hd⟩]
  exact (endpointOracle_attained ha hα hn d hd).choose_spec

theorem measurable_endpointFit {a α : ℝ} (ha : 0 < a) (hα : 1 < α) (n : ℕ) :
    Measurable (endpointFit (n := n) ha hα) := by
  classical
  by_cases hn : 0 < n
  · apply measurable_of_Ioi
    intro v
    let G : Set (Fin n → ℝ) := {d | ∀ i, 0 < d i}
    let E : Set (Fin n → ℝ) := {d | (¬ ∀ i, 0 < v+d i) ∨
      0 < ∑ i, ((α-1)/(v+d i)-powerScore a α (v+d i))}
    have hG : MeasurableSet G := by
      rw [show G = ⋂ i : Fin n,(fun d : Fin n → ℝ ↦ d i) ⁻¹' Ioi 0 by ext d; simp [G]]
      exact MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Ioi
    have hE : MeasurableSet E := by
      rw [show E = (⋂ i : Fin n,(fun d : Fin n → ℝ ↦ v+d i) ⁻¹' Ioi 0)ᶜ ∪
          (fun d : Fin n → ℝ ↦ ∑ i, ((α-1)/(v+d i)-powerScore a α (v+d i))) ⁻¹' Ioi 0 by
        ext d; simp [E]]
      apply MeasurableSet.union
      · exact (MeasurableSet.iInter fun i ↦ (measurable_const.add (measurable_pi_apply i)) measurableSet_Ioi).compl
      · apply (show Measurable (fun d : Fin n → ℝ ↦ ∑ i, ((α-1)/(v+d i)-powerScore a α (v+d i))) from ?_) measurableSet_Ioi
        unfold powerScore
        fun_prop
    have he : endpointFit (n := n) ha hα ⁻¹' Ioi v = (G ∩ E) ∪ (Gᶜ ∩ {d | v < 0}) := by
      ext d
      by_cases hd : ∀ i, 0 < d i
      · simpa [G,E,hd] using endpointOracle_root_tail ha hα hn d hd (endpointFit_max ha hα hn d hd) v
      · simp [endpointFit,G,hd]
    rw [he]
    exact (hG.inter hE).union (hG.compl.inter (by by_cases hv : v < 0 <;> simp [hv]))
  · have he : endpointFit (n := n) ha hα = fun _ ↦ 0 := by
      funext d
      unfold endpointFit
      rw [dite_eq_right (fun h ↦ hn h.1)]
    rw [he]
    exact measurable_const

theorem endpointOracle_exists {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ b, EndpointOracle s b := by
  classical
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let b : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ endpointFit ha hα (fun i : Fin n ↦ obs i ω),
      fun n ↦ (measurable_endpointFit ha hα n).comp (Measurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable.measurable_mk)⟩
  refine ⟨b,?_⟩
  intro n hn
  have hs : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [hs,he] with ω hw he
  have hh := endpointFit_max ha hα hn (fun i : Fin n ↦ obs i ω) (fun i ↦ by rw [← he i]; exact hw i)
  simpa [b,← he] using hh

/-- Endpoint oracle marginal, reduced to the mean and smooth score remainder. -/
theorem endpoint_oracle_limit {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ Edge.scale (coefficient a α) α n * b.estimate n ω)
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  let r := Edge.scale (coefficient a α) α
  let Q := (poissonLaw α).map (poissonRoot α)
  let : IsProbabilityMeasure Q :=
    (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance
  let E (n : ℕ) (v : ℝ) : Set Ω := {ω |
    ¬ Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∨
    0 < (∑ i ∈ Finset.range n,
      ((α-1)/(s.obs i ω+v/r n)-powerScore a α (s.obs i ω+v/r n)))/r n}
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hr : ∀ᶠ n in atTop, 0 < r n := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact Edge.scale_pos (edgeLaw ha (by linarith)) hn
  have htail (v : ℝ) : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ E n v ↔ 0+v/r n < b.estimate n ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ),hr] with n hn hrn
    filter_upwards [hb n hn,hsupport] with ω hm hd
    have hh := endpointOracle_root_tail ha h1 hn (fun i : Fin n ↦ s.obs i ω)
      (fun i ↦ hd i) hm (v/r n)
    have he : Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ↔
        ∀ i : Fin n, 0 < v/r n + s.obs i ω := by
      unfold Edge.feasible
      constructor
      · intro h i
        have hi := h i i.isLt
        have heq : (v/r n+s.obs i ω)*r n = r n*s.obs i ω+v := by
          field_simp; ring
        exact (pos_of_mul_pos_left (by rwa [heq]) hrn.le)
      · intro h i hi
        have hh := h ⟨i,hi⟩
        have heq : (v/r n+s.obs i ω)*r n = r n*s.obs i ω+v := by
          field_simp; ring
        rw [← heq]
        exact mul_pos hh hrn
    change (_ ∨ _) ↔ _
    rw [he, zero_add, hh, div_pos_iff_of_pos_right hrn,
      ← Fin.sum_univ_eq_sum_range]
    simp only [add_comm]
  have hc (v : ℝ) : Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v))) := by
    have hQ : Q.real (Ioi v) = (poissonLaw α).real (poissonThresholdCrossing α v 0) := by
      unfold Q
      rw [measureReal_def, Measure.map_apply (measurable_poissonRoot α) measurableSet_Ioi,
        ← measureReal_def]
      apply congrArg ENNReal.toReal
      apply measure_congr
      filter_upwards [poisson_path_limit h1 h2] with ω hw
      exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1
    rw [hQ]
    let L := (poissonLaw α).real (poissonThresholdCrossing α v 0)
    let A (n : ℕ) (t : ℝ) : Set Ω := {ω |
      ¬ Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∨
        t < Edge.score (distanceLaw a α) α (r n) n (fun i ↦ s.obs i ω) v}
    let R (n : ℕ) (ω : Ω) : ℝ :=
      ((∑ i ∈ Finset.range n, powerScore a α (s.obs i ω+v/r n))-
        (n:ℝ)*(∫ d, powerScore a α d ∂distanceLaw a α))/r n
    have hR := power_remainder ha h1 h2 s v
    have hA (t : ℝ) := fractional_crossing ha h1 h2 s v t
    rw [Metric.tendsto_nhds]
    intro η hη
    let δ := η/4
    have hδ : 0 < δ := by dsimp [δ]; positivity
    let ε (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
    have he : Tendsto ε atTop (𝓝 0) := by
      have hh := (tendsto_natCast_atTop_atTop (R := ℝ)).comp (tendsto_add_atTop_nat 1)
      have hh' := hh.inv_tendsto_atTop
      change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
      simpa only [ε,one_div] using hh'
    have hplus := poissonThresholdCrossing_zero_continuous h1 h2 v he
    have hminus := poissonThresholdCrossing_zero_continuous h1 h2 v
      (show Tendsto (fun k ↦ -ε k) atTop (𝓝 0) by simpa using he.neg)
    obtain ⟨k,hk₁,hk₂⟩ := ((hplus.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
      (hminus.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
    have hε : 0 < ε k := by dsimp [ε]; positivity
    have hL : L-δ < (poissonLaw α).real (poissonThresholdCrossing α v (ε k)) := hk₁
    have hU : (poissonLaw α).real (poissonThresholdCrossing α v (-ε k)) < L+δ := hk₂
    let bad (n : ℕ) := {ω | ε k ≤ |R n ω|}
    have hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0) := by
      have h := tendstoInMeasure_iff_dist.mp hR (ε k) hε
      simpa [bad,R,r,Real.dist_eq,measureReal_def,Function.comp_def,abs_div] using
        (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp h
    filter_upwards [
      (hA (ε k)).eventually (Ioi_mem_nhds (show L-2*δ < (poissonLaw α).real
        (poissonThresholdCrossing α v (ε k)) by linarith)),
      (hA (-ε k)).eventually (Iio_mem_nhds (show (poissonLaw α).real
        (poissonThresholdCrossing α v (-ε k)) < L+2*δ by linarith)),
      hr, hbad.eventually (Iio_mem_nhds hδ)] with n hlo hhi hrn hbn
    have hlo' : L-2*δ < P.real (A n (ε k)) := hlo
    have hhi' : P.real (A n (-ε k)) < L+2*δ := hhi
    have hbn' : P.real (bad n) < δ := hbn
    have hsub₁ : A n (ε k) ⊆ E n v ∪ bad n := by
      intro ω hw
      by_cases h : ω ∈ bad n
      · exact Or.inr h
      · left
        have h' : |R n ω| < ε k := lt_of_not_ge h
        change (_ ∨ _) at hw ⊢
        rw [endpointScore_decomposition s n ω v hrn (endpoint_mean ha h1)]
        rcases hw with hw | hw
        · exact Or.inl hw
        · right
          change ε k < Edge.score _ _ _ _ _ _ at hw
          have hh : R n ω < ε k := (abs_lt.mp h').2
          change 0 < Edge.score _ _ _ _ _ _ - R n ω
          linarith
    have hsub₂ : E n v ⊆ A n (-ε k) ∪ bad n := by
      intro ω hw
      by_cases h : ω ∈ bad n
      · exact Or.inr h
      · left
        have h' : |R n ω| < ε k := lt_of_not_ge h
        change (_ ∨ _) at hw ⊢
        rw [endpointScore_decomposition s n ω v hrn (endpoint_mean ha h1)] at hw
        rcases hw with hw | hw
        · exact Or.inl hw
        · right
          have hh : -ε k < R n ω := (abs_lt.mp h').1
          change 0 < Edge.score _ _ _ _ _ _ - R n ω at hw
          change -ε k < Edge.score _ _ _ _ _ _
          linarith
    have H₁ := (measureReal_mono (μ := P) hsub₁).trans (measureReal_union_le _ _)
    have H₂ := (measureReal_mono (μ := P) hsub₂).trans (measureReal_union_le _ _)
    rw [Real.dist_eq, abs_lt]
    constructor <;> dsimp [δ] at * <;> linarith
  have hh := Monotone.limit_of_crossings (Q := Q) b.estimate 0 r
    (fun n ↦ (b.measurable_estimate n).aemeasurable) hr E univ dense_univ
    (fun v _ ↦ htail v) (fun v _ ↦ hc v)
  refine ⟨?_,(measurable_poissonRoot α).aemeasurable,?_⟩
  · simpa using hh.forall_aemeasurable
  · have he : Q.map id = (poissonLaw α).map (poissonRoot α) := by simp [Q,Measure.map_id]
    simpa [sub_zero,he] using hh.tendsto

theorem poissonRoot_tail_null {α : ℝ} (h1 : 1 < α) (h2 : α < 2) (v : ℝ) :
    ((poissonLaw α).map (poissonRoot α)) {v} = 0 := by
  rw [Measure.map_apply (measurable_poissonRoot α) (measurableSet_singleton v)]
  apply measure_mono_null_ae (t := {z | poissonFeasible α z v ∧ poissonScoreLimit α z v = 0})
  · filter_upwards [poisson_path_limit h1 h2] with z hz hz'
    have he : poissonRoot α z = v := hz'
    exact ⟨he ▸ hz.1,he ▸ hz.2.1⟩
  · exact poisson_score_no_atom h1 h2 v

theorem endpoint_oracle_tail {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) (v : ℝ) :
    Tendsto (fun n ↦ P.real {ω | v < Edge.scale (coefficient a α) α n*b.estimate n ω})
      atTop (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v 0))) := by
  let := poissonLaw_probability α
  have h := endpoint_oracle_limit ha h1 h2 s b hb
  have hnull : (poissonLaw α).map (poissonRoot α) (frontier (Ioi v))=0 := by
    rw [frontier_Ioi]
    exact poissonRoot_tail_null h1 h2 v
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  have ht' := (ENNReal.tendsto_toReal (measure_ne_top ((poissonLaw α).map (poissonRoot α)) (Ioi v))).comp ht
  have he : ((poissonLaw α).map (poissonRoot α)).real (Ioi v) =
      (poissonLaw α).real (poissonThresholdCrossing α v 0) := by
    rw [measureReal_def,Measure.map_apply (measurable_poissonRoot α) measurableSet_Ioi,← measureReal_def]
    apply congrArg ENNReal.toReal
    apply measure_congr
    filter_upwards [poisson_path_limit h1 h2] with z hz
    exact poisson_root_tail hz.2.2.1 hz.1 hz.2.1
  rw [← he]
  refine ht'.congr fun n ↦ ?_
  change ((P.map (fun ω ↦ Edge.scale (coefficient a α) α n*b.estimate n ω)) (Ioi v)).toReal = _
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ioi]
  rfl

/-- A finite edge-window crossing is a threshold of a sum of bounded
marks. This connects generic count convergence with generic mixed CLT. -/
theorem cut_as_mark_sum {a α : ℝ} (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (n M : ℕ) (v t C : ℝ)
    (hH : 0 < (α*(M:ℝ)^(α-1)+t)/(α-1))
    (hC : (α*(M:ℝ)^(α-1)+t)/(α-1) < C) :
    Edge.Window.sampleCutCrossing (c := coefficient a α) (α := α) s n M v t =
      {ω | (α*(M:ℝ)^(α-1)+t)/(α-1) <
        ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
          (Edge.scale (coefficient a α) α n*s.obs i ω)} := by
  classical
  ext ω
  let A := (Finset.range n).filter (fun i ↦ Edge.Window.sampleDistance
    (coefficient a α) α s n i ω ∈ Ioc (0:ℝ) (M:ℝ))
  let y := fun i ↦ Edge.Window.sampleDistance (coefficient a α) α s n i ω
  have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) =
      Edge.Window.sampleWindowSum (c := coefficient a α) (α := α) s n M f ω := by
    unfold A
    rw [Finset.sum_filter]
    unfold Edge.Window.sampleWindowSum
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
    · rw [ite_eq_left hi,indicator_of_mem hi]
    · rw [ite_eq_right hi,indicator_of_notMem hi]
  have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v≤0) ↔
      (∃ i ∈ A,y i+v≤0) := by simp [A,y,and_assoc]
  change ((∃ i < n,y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v≤0) ∨
    t < (α-1)*Edge.Window.sampleWindowSum (c := coefficient a α) (α := α)
      s n M (fun y ↦ (y+v)⁻¹) ω-α*(M:ℝ)^(α-1)) ↔
    (α*(M:ℝ)^(α-1)+t)/(α-1) <
      Edge.Window.sampleWindowSum (c := coefficient a α) (α := α) s n M (cappedInverse C v) ω
  rw [hbad,← he,← he]
  have hh : t < (α-1)*(∑ i ∈ A,(y i+v)⁻¹)-α*(M:ℝ)^(α-1) ↔
      (α*(M:ℝ)^(α-1)+t)/(α-1)<∑ i ∈ A,(y i+v)⁻¹ := by
    rw [div_lt_iff₀ (sub_pos.mpr hα)]
    constructor <;> intro h <;> linarith
  rw [hh]
  exact cappedInverse_crossing A y hH hC

theorem fixed_window_mixed {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (M : ℕ) (hM : 0 < M) (v t u : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) (S : ℝ → ℝ) (hs : Measurable S)
    (h2 : MemLp S 2 (distanceLaw a α)) {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q) :
    Tendsto (fun n ↦ ∫ ω in Edge.Window.sampleCutCrossing (c := coefficient a α) (α := α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) := by
  let := distanceLaw_probability (α := α) ha
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_gt H
  let w (n : ℕ) (d : ℝ) := (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
    (Edge.scale (coefficient a α) α n*d)
  have hw (n : ℕ) : Measurable (w n) :=
    ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp (by fun_prop)
  have hcross (n : ℕ) := cut_as_mark_sum hα s n M v t C hH hC
  -- The window support property is required at every n, including n=0,
  -- when the scale is zero and the mark vanishes.
  have hzero (n : ℕ) (d : ℝ) (hd : d ∉ Iic ((M:ℝ)/Edge.scale (coefficient a α) α n)) :
      w n d = 0 := by
    unfold w
    apply indicator_of_notMem
    intro h
    by_cases hn : n=0
    · subst n
      simp [Edge.scale,Real.zero_rpow (inv_ne_zero (show α ≠ 0 by linarith))] at h
    · have hr : 0 < Edge.scale (coefficient a α) α n := Edge.scale_pos (edgeLaw ha (by linarith)) (Nat.pos_of_ne_zero hn)
      exact hd ((le_div_iff₀ hr).mpr (by rw [mul_comm]; exact h.2))
  have hprob := Edge.Window.fixed_window_crossing_limit (edgeLaw ha (by linarith))
    (edgeDensity ha hα) hα s M v t ht
  simp_rw [hcross] at hprob
  have hh := window_mixed ha (by linarith) s (M:ℝ) (by exact_mod_cast hM)
    w hw hzero (fun _ ↦ H) S hs h2 hclt ((poissonLaw α).real (poissonCutCrossing α M v t)) hprob u
  simp_rw [hcross]
  exact hh

/-- Endpoint oracle threshold, in terms of its actual normalized score. -/
theorem endpoint_oracle_crossing_ae {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) {n : ℕ} (hn : 0 < n) (v : ℝ) :
    ∀ᵐ ω ∂P, v < Edge.scale (coefficient a α) α n*b.estimate n ω ↔
      ¬ Edge.feasible (Edge.scale (coefficient a α) α n) n (fun i ↦ s.obs i ω) v ∨
      0 < (∑ i ∈ Finset.range n,
        ((α-1)/(s.obs i ω+v/Edge.scale (coefficient a α) α n)-
          powerScore a α (s.obs i ω+v/Edge.scale (coefficient a α) α n)))/
          Edge.scale (coefficient a α) α n := by
  let r := Edge.scale (coefficient a α) α n
  have hr : 0 < r := Edge.scale_pos (edgeLaw ha (by linarith)) hn
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  filter_upwards [hb n hn,hsupport] with ω hm hd
  have hh := endpointOracle_root_tail ha h1 hn (fun i : Fin n ↦ s.obs i ω)
    (fun i ↦ hd i) hm (v/r)
  have he : Edge.feasible r n (fun i ↦ s.obs i ω) v ↔
      ∀ i : Fin n, 0 < v/r+s.obs i ω := by
    unfold Edge.feasible
    constructor
    · intro h i
      have hi := h i i.isLt
      have heq : (v/r+s.obs i ω)*r = r*s.obs i ω+v := by field_simp <;> ring
      exact pos_of_mul_pos_left (by rwa [heq]) hr.le
    · intro h i hi
      have hh := h ⟨i,hi⟩
      have heq : (v/r+s.obs i ω)*r = r*s.obs i ω+v := by field_simp <;> ring
      rw [← heq]
      exact mul_pos hh hr
  change v < r*b.estimate n ω ↔ _
  rw [← div_lt_iff₀' hr,hh,he,div_pos_iff_of_pos_right hr,← Fin.sum_univ_eq_sum_range]
  simp only [add_comm,r]

/-- Mixed characteristic functions for the actual GEV endpoint oracle
and any square-integrable scalar bulk score with a given CLT. -/
theorem endpoint_oracle_mixed_char {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) (v u : ℝ) (S : ℝ → ℝ) (hs : Measurable S)
    (hS : MemLp S 2 (distanceLaw a α)) {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q) :
    Tendsto (fun n ↦ ∫ ω in {ω | v < Edge.scale (coefficient a α) α n*b.estimate n ω},
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonThresholdCrossing α v 0):ℂ)*charFun Q u)) := by
  let := distanceLaw_probability (α := α) ha
  let r := Edge.scale (coefficient a α) α
  let L := (poissonLaw α).real (poissonThresholdCrossing α v 0)
  let F (n : ℕ) := {ω | v < r n*b.estimate n ω}
  let g (n : ℕ) (ω : Ω) := Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I)
  let z := (L:ℂ)*charFun Q u
  have hF := endpoint_oracle_tail ha h1 h2 s b hb v
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : ℝ ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  obtain ⟨C,hC,hbound⟩ := Edge.inverse_tail_bound (edgeLaw ha (by linarith))
    (edgeDensity ha h1) h1 h2
  have hbound' (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      Edge.Window.tailSecond (distanceLaw a α) (r n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0:ℕ)] with n hn hn0
    rwa [Edge.Window.tailSecond_eq (Edge.scale_pos (edgeLaw ha (by linarith)) hn0)]
  change Tendsto (fun n ↦ ∫ ω in F n,g n ω ∂P) atTop (𝓝 z)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/16
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa [e,one_div] using hh'
  have hthr := poissonThresholdCrossing_zero_continuous h1 h2 v he
  obtain ⟨k,hk⟩ := ((Metric.tendsto_nhds.mp hthr) δ hδ).exists
  let ε := e k/2
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hθ : |(poissonLaw α).real (poissonThresholdCrossing α v (2*ε))-L| < δ := by
    have heq : 2*ε=e k := by dsimp [ε]; ring
    rw [heq]
    simpa only [Real.dist_eq,L] using hk
  have hcut := poissonCutCrossing_limit h1 h2 v (2*ε)
  have herror := Edge.Window.errorBound_dyadic h2 C v ε
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  obtain ⟨j,hj₁,hj₂,hj₃⟩ := (((Metric.tendsto_nhds.mp hcut) δ hδ).and
    ((herror.eventually (Iio_mem_nhds hδ)).and
      (hp.eventually (eventually_gt_atTop (2*|v|+1))))).exists
  let M : ℕ := 2^j
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by change 2*|v|+1 < (M:ℝ) at hj₃; linarith
  have hMp : 0 < α*(M:ℝ)^(α-1)+2*ε := by positivity
  let Lc := (poissonLaw α).real (poissonCutCrossing α M v (2*ε))
  have hLc : |Lc-L| < 2*δ := by
    have hh : |Lc-(poissonLaw α).real (poissonThresholdCrossing α v (2*ε))| < δ := by
      simpa only [Real.dist_eq,Lc,M] using hj₁
    rw [show Lc-L = (Lc-(poissonLaw α).real (poissonThresholdCrossing α v (2*ε)))+
      ((poissonLaw α).real (poissonThresholdCrossing α v (2*ε))-L) by ring]
    exact (abs_add_le _ _).trans_lt (by linarith)
  have hErr : Edge.Window.errorBound C α M v ε < δ := hj₂
  let E (n : ℕ) := Edge.Window.sampleCutCrossing (c := coefficient a α) (α := α) s n M v (2*ε)
  let H₀ (n : ℕ) := Edge.Window.cutError (c := coefficient a α) (α := α) s n M v ε
  let R (n : ℕ) (ω : Ω) := ((∑ i ∈ Finset.range n,powerScore a α (s.obs i ω+v/r n))-
      (n:ℝ)*(∫ d,powerScore a α d ∂distanceLaw a α))/r n
  let H₁ (n : ℕ) := {ω | ε ≤ |R n ω|}
  let H (n : ℕ) := H₀ n ∪ H₁ n
  have hR := power_remainder ha h1 h2 s v
  have hH₁ : Tendsto (fun n ↦ P.real (H₁ n)) atTop (𝓝 0) := by
    have hh := tendstoInMeasure_iff_dist.mp hR ε hε
    simpa [H₁,R,r,Real.dist_eq,measureReal_def,Function.comp_def,abs_div] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp hh
  let zc := (Lc:ℂ)*charFun Q u
  have hE := Edge.Window.fixed_window_crossing_limit (edgeLaw ha (by linarith))
    (edgeDensity ha h1) h1 s M v (2*ε) hMp
  have hEmix := fixed_window_mixed ha h1 s M hM v (2*ε) u hMp S hs hS hclt
  have hzc : ‖zc-z‖ < 2*δ := by
    change ‖(Lc:ℂ)*charFun Q u-(L:ℂ)*charFun Q u‖ < _
    rw [← sub_mul,← Complex.ofReal_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs]
    exact (mul_le_mul_of_nonneg_left (norm_charFun_le_one u) (abs_nonneg (Lc-L))).trans_lt
      (by simpa using hLc)
  have hErrn := Edge.Window.cutError_bound (edgeLaw ha (by linarith)) (edgeDensity ha h1) h1
    s hC hbound' M hM hMv hε
  filter_upwards [(Metric.tendsto_nhds.mp hF) δ hδ,
    (Metric.tendsto_nhds.mp hE) δ hδ,(Metric.tendsto_nhds.mp hEmix) δ hδ,
    hErrn,hH₁.eventually (Iio_mem_nhds hδ),eventually_gt_atTop (0:ℕ)] with n hnF hnE hnMix hnErr hnR hn
  have hr : 0 < r n := Edge.scale_pos (edgeLaw ha (by linarith)) hn
  have hfsub : E n ≤ᵐ[P] F n ∪ H n := by
    filter_upwards [endpoint_oracle_crossing_ae ha h1 s b hb hn v] with ω hw hω
    by_cases hbad : ω ∈ H n
    · exact Or.inr hbad
    · left
      apply hw.mpr
      change (_ ∨ _) at hω
      rcases hω with hbad' | hscore
      · left
        intro hf
        obtain ⟨i,hi,_,hh⟩ := hbad'
        exact (not_lt_of_ge hh) (hf i hi)
      · right
        rw [endpointScore_decomposition s n ω v hr (endpoint_mean ha h1)]
        have hcut : |Edge.score (distanceLaw a α) α (r n) n (fun i ↦ s.obs i ω) v-
            Edge.Window.sampleCutScore (c := coefficient a α) (α := α) s n M v ω| < ε :=
          lt_of_not_ge (fun h ↦ hbad (Or.inl h))
        have hrem : |R n ω| < ε := lt_of_not_ge (fun h ↦ hbad (Or.inr h))
        change 0 < Edge.score _ _ _ _ _ _ - R n ω
        linarith [(abs_lt.mp hcut).1,(abs_lt.mp hrem).2]
  have hFmeas : NullMeasurableSet (F n) P :=
    ((b.measurable_estimate n).const_mul _ measurableSet_Ioi).nullMeasurableSet
  have hEmeas : NullMeasurableSet (E n) P := by
    let Ht := (α*(M:ℝ)^(α-1)+2*ε)/(α-1)
    obtain ⟨D,hD⟩ := exists_gt Ht
    rw [show E n = _ from cut_as_mark_sum h1 s n M v (2*ε) D (div_pos hMp (by linarith)) hD]
    apply nullMeasurableSet_lt aemeasurable_const
    apply Finset.aemeasurable_fun_sum
    intro i _
    exact (((measurable_cappedInverse D v).indicator measurableSet_Ioc).comp
      (by fun_prop : Measurable (fun x : ℝ ↦ r n*x))).comp_aemeasurable (s.law i).aemeasurable
  have hdiff := GPDJoint.mixed_integral_diff_bound hEmeas hFmeas (hg n) (hg1 n) hfsub
  have hnF' : |P.real (F n)-L| < δ := by simpa only [Real.dist_eq,F,L,r] using hnF
  have hnE' : |P.real (E n)-Lc| < δ := by simpa only [Real.dist_eq,E,Lc] using hnE
  have hnMix' : ‖(∫ ω in E n,g n ω ∂P)-zc‖ < δ := by simpa only [dist_eq_norm,E,g,zc,Lc] using hnMix
  have herr : P.real (H n) < 2*δ := by
    have h0 : P.real (H₀ n) < δ := hnErr.trans_lt hErr
    have h1' : P.real (H₁ n) < δ := hnR
    exact (measureReal_union_le _ _).trans_lt (by linarith)
  have hdiff' : ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖ < 8*δ := by
    linarith [(abs_lt.mp hnF').2,(abs_lt.mp hnE').1,(abs_lt.mp hLc).1]
  rw [dist_eq_norm]
  calc
    _ ≤ ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖+
        ‖(∫ ω in E n,g n ω ∂P)-zc‖+‖zc-z‖ := by
      rw [show (∫ ω in F n,g n ω ∂P)-z =
        ((∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P))+((∫ ω in E n,g n ω ∂P)-zc)+(zc-z) by ring]
      exact (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ < η := by dsimp [δ] at *; linarith

theorem vector_joint_of_mixed_char_any_tail {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → Nuisance}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure ℝ} [IsProbabilityMeasure F] {Q : Measure Nuisance} [IsProbabilityMeasure Q]
    (hmix : ∀ (t : ℝ) (u : Nuisance), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi t) : ℂ)*charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q) := by
  have hrect (t : ℝ) (B : Set Nuisance) (hB : MeasurableSet B) (hnull : Q (frontier B)=0) :
      Tendsto (fun n ↦ P.real ((X n ⁻¹' Ioi t) ∩ (Y n ⁻¹' B)))
        atTop (𝓝 (F.real (Ioi t)*Q.real B)) := by
    by_cases hp : 0 < F.real (Ioi t)
    · exact Threshold.mixed_char_rectangle hX hY t _ hp (hmix t) B hB hnull
    · have hz : F.real (Ioi t)=0 := le_antisymm (le_of_not_gt hp) measureReal_nonneg
      have ht := Complex.continuous_re.continuousAt.tendsto.comp (hmix t 0)
      rw [hz,Complex.ofReal_zero,zero_mul] at ht
      have htail : Tendsto (fun n ↦ P.real (X n ⁻¹' Ioi t)) atTop (𝓝 0) := by
        refine ht.congr ?_
        intro n
        simp only [Function.comp_apply,inner_zero_right,Complex.ofReal_zero,zero_mul,
          Complex.exp_zero,setIntegral_const,Complex.real_smul,mul_one,
          Complex.ofReal_re,Complex.zero_re]
      rw [hz,zero_mul]
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds htail
      · exact fun _ ↦ measureReal_nonneg
      · exact fun _ ↦ measureReal_mono inter_subset_left
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  let T := {s : Set Nuisance | MeasurableSet s ∧ Q (frontier s) = 0}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  have hT : IsPiSystem T := by
    intro a ha b hb _
    refine ⟨ha.1.inter hb.1, measure_mono_null (frontier_inter_subset a b) ?_⟩
    exact measure_union_null (measure_mono_null inter_subset_left ha.2)
      (measure_mono_null inter_subset_right hb.2)
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × Nuisance) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × Nuisance) := ⟨F.prod Q, inferInstance⟩
  have hq : (⟨(F.prod Q).map id, inferInstance⟩ : ProbabilityMeasure (ℝ × Nuisance)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  apply (hS.prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨a,b,_,rfl⟩, _, ⟨hB,_⟩, rfl⟩
    exact measurableSet_Ioc.prod hB
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨⟨a,b⟩,hab,hvsub⟩ := (nhds_basis_Ioo x.1).mem_iff.mp hv
    obtain ⟨d,hxd,hdb⟩ := exists_between hab.2
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hnull⟩ := exists_null_frontier_thickening Q {x.2} hr
    rw [Metric.thickening_singleton] at hnull
    refine ⟨Ioc a d ×ˢ Metric.ball x.2 r',
      ⟨_, ⟨a,d,hab.1.trans hxd,rfl⟩, _, ⟨Metric.isOpen_ball.measurableSet,hnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,mem_of_superset (Ioo_mem_nhds hab.1 hxd) Ioo_subset_Ioc_self,
        _,Metric.ball_mem_nhds _ hr'.1,subset_rfl⟩, ?_⟩
    have hleft : Ioc a d ⊆ v := fun y hy ↦ hvsub ⟨hy.1,hy.2.trans_lt hdb⟩
    exact (prod_mono hleft ((Metric.ball_subset_ball hr'.2.le).trans hrsub)).trans hsub
  · rintro _ ⟨_, ⟨a,b,hab,rfl⟩, B, ⟨hB,hnull⟩, rfl⟩
    have hh (t : ℝ) : Tendsto (fun n ↦ (μ n : Measure (ℝ × Nuisance)).real (Ioi t ×ˢ B))
        atTop (𝓝 (F.real (Ioi t) * Q.real B)) := by
      refine (hrect t B hB hnull).congr fun n ↦ ?_
      exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hXY n)
          (measurableSet_Ioi.prod hB))).symm
    have he (M : Measure (ℝ × Nuisance)) [IsProbabilityMeasure M] :
        M.real (Ioc a b ×ˢ B) = M.real (Ioi a ×ˢ B) - M.real (Ioi b ×ˢ B) := by
      rw [← Ioi_sdiff_Ioi]
      have hset : (Ioi a \ Ioi b) ×ˢ B = (Ioi a ×ˢ B) \ (Ioi b ×ˢ B) := by
        rw [prod_sdiff_prod, sdiff_self, prod_empty, empty_union]
      rw [hset, measureReal_sdiff (prod_mono_left (Ioi_subset_Ioi hab.le))
        (measurableSet_Ioi.prod hB)]
    have htarget : (F.prod Q).real (Ioc a b ×ˢ B) =
        F.real (Ioi a)*Q.real B-F.real (Ioi b)*Q.real B := by
      rw [he, measureReal_prod_prod, measureReal_prod_prod]
    have ht : Tendsto (fun n ↦ (μ n : Measure (ℝ × Nuisance)).real (Ioc a b ×ˢ B))
        atTop (𝓝 ((q : Measure (ℝ × Nuisance)).real (Ioc a b ×ˢ B))) := by
      change Tendsto _ _ (𝓝 ((F.prod Q).real (Ioc a b ×ˢ B)))
      rw [htarget]
      exact ((hh a).sub (hh b)).congr fun n ↦ (he (μ n)).symm
    have hc := tendsto_real_toNNReal ht
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using hc


/-- The edge oracle and the inverse-information nuisance score have the
full independent mixed limit, not just independent projections. -/
theorem endpoint_score_joint {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ (Edge.scale (coefficient a α) α n*b.estimate n ω,
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)))
      atTop id (fun _ ↦ P) ((poissonLaw α).map (poissonRoot α) |>.prod
        (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  let F := (poissonLaw α).map (poissonRoot α)
  let : IsProbabilityMeasure F :=
    (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance
  let J := Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
  let Q := multivariateGaussian (0:Nuisance) (information a α)⁻¹
  let Y (n : ℕ) (ω : Ω) := J (normalizedScore s (nuisanceScore a α) n ω)
  have hclt := nuisance_score_clt ha h1 s
  apply vector_joint_of_mixed_char_any_tail
    (fun n ↦ (b.measurable_estimate n).aemeasurable.const_mul _) hclt.forall_aemeasurable
  intro v u
  let S (d : ℝ) : ℝ := ⟪J (nuisanceScore a α d),u⟫
  let ψ (y : Nuisance) : ℝ := ⟪y,u⟫
  let R := Q.map ψ
  have hψ : Continuous ψ := by unfold ψ; fun_prop
  let : IsProbabilityMeasure R := (Measure.isProbabilityMeasure_map_iff hψ.measurable.aemeasurable).mpr inferInstance
  have hm := nuisance_score_moments ha h1
  have hs : Measurable S := (J.continuous.measurable.comp hm.measurable_score).inner measurable_const
  have hS : MemLp S 2 (distanceLaw a α) := by
    have hh : S = fun d ↦ ⟪nuisanceScore a α d,J u⟫ := by
      funext d
      exact information_inner_comm (Matrix.posDef_inv_iff.mpr hm.posDef).isHermitian _ _
    rw [hh]
    exact hm.square_integrable _
  have hEq (n : ℕ) (ω : Ω) : normalizedScore s S n ω = ψ (Y n ω) := by
    unfold S ψ Y normalizedScore
    rw [map_smul, map_sum,inner_smul_left,sum_inner]
    simp [smul_eq_mul]
  have hproj := hclt.continuous_comp (g := ψ) hψ
  have hproj' : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) R := by
    refine ⟨fun n ↦ (hproj.forall_aemeasurable n).congr (ae_of_all _ fun ω ↦ (hEq n ω).symm),
      measurable_id.aemeasurable,?_⟩
    have he : (⟨R.map id,inferInstance⟩ : ProbabilityMeasure ℝ) = ⟨Q.map ψ,inferInstance⟩ :=
      Subtype.ext (by simp [R,Measure.map_id])
    rw [he]
    refine hproj.tendsto.congr fun n ↦ ?_
    apply Subtype.ext
    apply Measure.map_congr
    exact ae_of_all _ fun ω ↦ (hEq n ω).symm
  have hmix := endpoint_oracle_mixed_char ha h1 h2 s b hb v 1 S hs hS hproj'
  have hchar : charFun R 1 = charFun Q u := by
    rw [charFun_apply,charFun_apply,integral_map hψ.measurable.aemeasurable (by fun_prop)]
    simp [ψ,real_inner_comm]
  have htail : F.real (Ioi v) = (poissonLaw α).real (poissonThresholdCrossing α v 0) := by
    unfold F
    rw [measureReal_def,Measure.map_apply (measurable_poissonRoot α) measurableSet_Ioi,← measureReal_def]
    apply congrArg ENNReal.toReal
    apply measure_congr
    filter_upwards [poisson_path_limit h1 h2] with z hz
    exact poisson_root_tail hz.2.2.1 hz.1 hz.2.1
  change Tendsto _ atTop (𝓝 ((F.real (Ioi v):ℂ)*charFun Q u))
  rw [htail,← hchar]
  refine hmix.congr fun n ↦ ?_
  apply setIntegral_congr_fun₀ (((b.measurable_estimate n).const_mul _ measurableSet_Ioi).nullMeasurableSet)
  intro ω _
  dsimp only
  rw [hEq]
  simp [ψ,Y,J,real_inner_comm]


end Asymptotics.Endpoint.GEV

end
