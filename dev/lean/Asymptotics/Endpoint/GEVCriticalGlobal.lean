module

public import Asymptotics.Endpoint.GEVCritical
public import Asymptotics.Endpoint.GEVCriticalCurvature
public import Asymptotics.Endpoint.GEVCriticalCompare
public import Asymptotics.Endpoint.GPDCritical
import all Asymptotics.Endpoint.GPDJoint
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Asymptotics.Inference.Variance

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def criticalOracleError (a : ℝ) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (criticalRate n*b.estimate n ω,
    Real.sqrt (n:ℝ) • (nuisance (0,v.estimate n ω)-nuisance (0,a,2)))

theorem critical_nuisance_oracle_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) •
      (nuisance (0,v.estimate n ω)-nuisance (0,a,2)))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information a 2)⁻¹) := by
  apply limit_of_sub_tendstoInMeasure (nuisance_score_clt ha (by norm_num : (1:ℝ)<2) s)
  · intro n
    have h := v.measurable_estimate n
    unfold nuisance
    fun_prop
  · exact nuisance_oracle_linearization ha (by norm_num : (1:ℝ)<2) s v hv

theorem critical_oracles_tight {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    BoundedInProbability P (criticalOracleError a b v) := by
  have he := boundedInProbability_of_limit (critical_endpoint_oracle_limit ha s b hb)
  have hn := boundedInProbability_of_limit (critical_nuisance_oracle_limit ha s v hv)
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨Re,hRe,he'⟩ := he (η/2) hhalf
  obtain ⟨Rn,hRn,hn'⟩ := hn (η/2) hhalf
  refine ⟨max Re Rn,le_max_left _ _ |>.trans' hRe,?_⟩
  filter_upwards [he',hn'] with n h1 h2
  apply (measure_mono (t := {ω | Re<‖criticalRate n*b.estimate n ω‖}∪
    {ω | Rn<‖Real.sqrt (n:ℝ) • (nuisance (0,v.estimate n ω)-nuisance (0,a,2))‖}) ?_).trans_lt
  · apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add h1 h2
  · intro ω hw
    change max Re Rn<‖criticalOracleError a b v n ω‖ at hw
    rw [criticalOracleError,Prod.norm_def,lt_max_iff] at hw
    rcases hw with h|h
    · exact Or.inl ((le_max_left _ _).trans_lt h)
    · exact Or.inr ((le_max_right _ _).trans_lt h)

theorem critical_oracle_coord_bounds {a : ℝ}
    (b : EstimatorSequence Ω ℝ) (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) :
    let r := criticalRate n
    let N := Real.sqrt (n:ℝ)
    r*|b.estimate n ω| ≤ ‖criticalOracleError a b v n ω‖ ∧
    N*|(v.estimate n ω).1-a| ≤ ‖criticalOracleError a b v n ω‖ ∧
    N*|(v.estimate n ω).2-2| ≤ ‖criticalOracleError a b v n ω‖ := by
  let E := criticalOracleError a b v n ω
  have hr : 0≤criticalRate n := Real.sqrt_nonneg _
  have h1' : ‖E.1‖ ≤ ‖E‖ := by rw [Prod.norm_def]; exact le_max_left _ _
  have h2' : ‖E.2‖ ≤ ‖E‖ := by rw [Prod.norm_def]; exact le_max_right _ _
  have h10 := (PiLp.norm_apply_le E.2 (0:Fin 2)).trans h2'
  have h11 := (PiLp.norm_apply_le E.2 (1:Fin 2)).trans h2'
  refine ⟨?_,?_,?_⟩
  · simpa [E,criticalOracleError,Real.norm_eq_abs,abs_mul,abs_of_nonneg hr] using h1'
  · simpa [E,criticalOracleError,nuisance,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg _)] using h10
  · simpa [E,criticalOracleError,nuisance,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg _)] using h11

/-- Mixed-rate oracle equivalence in the logscale chart at the critical shape.
This parallels `log_oracle_transfer` but is kept separate: the endpoint rate
(`criticalRate` against `Edge.scale`), the oracle error, the oracle tightness
input and the localization event all differ. Here the event is clearance
plus the critical square law of large numbers at a fixed radius; there it is
a tight scaled sample minimum, whose radius depends on the probability level.
A shared statement would need all of these as hypotheses. The two proofs share the curvature, cross, residual and
localization lemmas. -/
theorem critical_log_oracle_transfer {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (criticalRate n) (Real.sqrt n)
      (logChart (m.estimate n ω)-hybridChart b v n ω)) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=2) ha
  let t : Param := (0,Real.log a,2)
  let r := criticalRate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let H := hybridChart b v
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let O := criticalOracleError a b v
  have hα : (0:ℝ) < 2 := by norm_num
  have h1 : (1:ℝ)<2 := by norm_num
  have hrInf : Tendsto r atTop atTop := criticalRate_atTop
  have hNInf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := GPDJoint.critical_sqrt_ratio
  have hO : BoundedInProbability P O := critical_oracles_tight ha s b v hb hv
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := logChart_consistency ha h1 s m hm
  obtain ⟨δ1,hδ1,hδ1',c,hc,hcurv⟩ := critical_uniform_lineCurvature_mixed ha s
  obtain ⟨δ2,hδ2,C,hC,hsmooth⟩ := uniform_smooth_cross ha (by norm_num) (by norm_num) s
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
      (m.estimate n ω ∈ fitDomain ∧ IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)) ∧
      IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a 2 (e+s.obs i ω)) univ (b.estimate n ω) ∧
      (v.estimate n ω ∈ {p : ℝ × ℝ | 0 < p.1 ∧ 1 ≤ p.2} ∧
        IsMaxOn (fun p : ℝ × ℝ ↦ ∏ i : Fin n,distanceDensity p.1 p.2 (s.obs i ω))
          {p | 0 < p.1 ∧ 1 ≤ p.2} (v.estimate n ω)) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 1 < n
    · filter_upwards [hm n (by omega),hb n (by omega),hv n hn] with ω h1 h2 h3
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
    unfold B O criticalOracleError nuisance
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
    unfold F Y X H hybridChart logChart chart mixedNorm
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
    let v0 := v.estimate n ω
    let w := Real.log v0.1
    let β := v0.2
    have hcoord := critical_oracle_coord_bounds (a:=a) b v n ω
    change r n*|e| ≤ ‖O n ω‖ ∧ N n*|v0.1-a| ≤ ‖O n ω‖ ∧ N n*|β-2| ≤ ‖O n ω‖ at hcoord
    have heR := hcoord.1.trans hOb
    have hvR := hcoord.2.1.trans hOb
    have hβR := hcoord.2.2.trans hOb
    have heδ : |e| < δ := by
      have h := (div_lt_iff₀ hδ).mp hrlarge
      apply (lt_of_mul_lt_mul_left ?_ hr.le)
      nlinarith only [heR,h]
    have hvnear : |v0.1-a| ≤ a/2 := by
      have h := (div_lt_iff₀ ha).mp ((le_max_left _ _).trans_lt hNlarge)
      have hh : N n*|v0.1-a| < N n*(a/2) := by nlinarith only [hvR,h]
      exact (lt_of_mul_lt_mul_left hh hN.le).le
    have hwR : N n*|w-Real.log a| ≤ K := by
      have hh := mul_le_mul_of_nonneg_left (log_lipschitz_near ha hvnear) hN.le
      have hh' := mul_le_mul_of_nonneg_left hvR (show 0 ≤ 2/a by positivity)
      dsimp [w]
      nlinarith only [hh,hh',hKlog]
    have hβK := hβR.trans hKR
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
    have hfm := global_fit_feasible ha h1 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i)
      (m.estimate n ω) hfit.1 hξm hβm hfit.2
    obtain ⟨hfe,hE⟩ := endpoint_oracle_stationary ha h1 hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hefit
    let Kbox : Set Param := Metric.ball t δ ∩ {q : Param | ∀ i < n,0 < q.1+s.obs i ω}
    have hKbox : Convex ℝ Kbox := feasibleBox_convex (fun i ↦ s.obs i ω) n t δ
    have hKb : (e,Real.log a,2) ∈ Kbox := ⟨logChart_dist_of_coords heδ (by simpa using hδ) (by simpa using hδ),hfe⟩
    have hKv : (0,w,β) ∈ Kbox := ⟨logChart_dist_of_coords (by simpa using hδ) hwδ hβδ,fun i _ ↦ by simpa using hwd i⟩
    have hKh : (e,w,β) ∈ Kbox := ⟨logChart_dist_of_coords heδ hwδ hβδ,hfe⟩
    have hKm : X n ω ∈ Kbox := ⟨hnear,hfm⟩
    have hβv : 1 < β := by linarith only [(hshape _ hKv.1).1,hγ]
    have hNzero : ∀ y z : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) y z = 0 :=
      nuisance_oracle_stationary (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hvfit.1.1 hβv hvfit.2
    have hKfeas (q : Param) (hq : q ∈ Kbox) : (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+s.obs i ω :=
      ⟨hshape _ hq.1,hq.2⟩
    have hS (q : Param) (hq : q ∈ Kbox) :=
      hsm q ((show dist q t < δ from hq.1).le.trans hδb) hq.2
    have hscore (p : Param) : |∑ i ∈ Finset.range n,lineScore (s.obs i ω) (e,w,β) p 0| ≤
        (4*L*K*(N n/r n))*mixedNorm (r n) (N n) p := by
      have hh := hybrid_residual_bound (fun i ↦ s.obs i ω) Kbox hKbox hγ hC.le hC0.le hKfeas hS
        e (Real.log a) 2 w β hKb hKv hKh hV hE hNzero p
      exact hh.trans (scaled_hybrid_bound hn0 hr hL.le hK.le e (w-Real.log a) (β-2) p
        (heR.trans hKR) hwR hβK)
    have hclear : ∀ i<n,(R+ε)/r n≤s.obs i ω := fun i hi ↦
      (lt_of_not_ge (fun h ↦ hclear0 ⟨⟨i,hi⟩,h⟩)).le
    have hQcrit : k*(r n)^2/2 ≤ ∑ i∈Finset.range n,(s.obs i ω)⁻¹^2 := by
      have hh := (le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hQ0)
      nlinarith only [hh]
    have hfitComp := global_fit_log_compare (fun i ↦ s.obs i ω) (m.estimate n ω) (e,w,β)
      hfit.1 hξm hβm hfm hβv hfe hfit.2
    have hloc := critical_hybrid_localization hn0 (fun i ↦ s.obs i ω) Kbox hKbox
      (fun q hq ↦ ⟨by linarith only [(hKfeas q hq).1.1,hγ],hq.2⟩)
      hr hc hR hε (e,w,β) (X n ω) hKh hKm hfitComp
      (fun q hq p ↦ (hcur.2 q p ((show dist q t < δ from hq.1).le.trans hδa) hq.2).2)
      hk heR hclear hQcrit hscore hsmall
    have hY0 : 0 ≤ Y n ω := by
      unfold Y mixedNorm
      exact (mul_nonneg hr.le (abs_nonneg _)).trans (le_max_left _ _)
    rw [Real.norm_of_nonneg hY0] at hF
    exact (not_lt_of_ge hF) hloc
  have hJlim : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := nullEvent_failure (G:=fun n ↦ (J n)ᶜ)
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



@[expose] noncomputable def criticalMixedError (a : ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (criticalRate n*(chart (m.estimate n ω)).1,
    Real.sqrt (n:ℝ) • (nuisance (chart (m.estimate n ω))-nuisance (0,a,2)))

theorem critical_oracle_transfer {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ criticalMixedError a m n ω -
      criticalOracleError a b v n ω) atTop (fun _ ↦ 0) := by
  let r := criticalRate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let H := hybridChart b v
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let t : Param := (0,Real.log a,2)
  have hY : TendstoInMeasure P Y atTop (fun _ ↦ 0) := critical_log_oracle_transfer ha s m hm b v hb hv
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := logChart_consistency ha (by norm_num) s m hm
  let δ := min 1 (1/2:ℝ)
  have hδ : 0 < δ := lt_min one_pos (by linarith)
  let W := Real.log a+2
  let C := Real.exp W+1
  have hC : 0 < C := by dsimp [C]; positivity
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  let ρ := min 1 (ε/(2*C))
  have hρ : 0 < ρ := lt_min one_pos (by positivity)
  have hρ1 : ρ ≤ 1 := min_le_left _ _
  have hρε : C*ρ < ε := by
    have hh := mul_le_mul_of_nonneg_left (min_le_right 1 (ε/(2*C))) hC.le
    have he : C*(ε/(2*C)) = ε/2 := by field_simp [hC.ne']
    rw [he] at hh
    change C*ρ < ε
    linarith
  let A (n : ℕ) : Set Ω := {ω | δ ≤ dist (X n ω) t}
  let B (n : ℕ) : Set Ω := {ω | ρ ≤ ‖Y n ω‖}
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := (tendstoInMeasure_iff_dist.mp hX) δ hδ
  have hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp hY) ρ hρ
    simpa only [sub_zero] using h
  have hsum : Tendsto (fun n ↦ P (A n)+P (B n)) atTop (𝓝 0) := by simpa using hA.add hB
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  refine (measure_mono_ae ?_).trans (measure_union_le _ _)
  filter_upwards [hm n (by omega),hv n hn] with ω hfit hvfit
  intro herr
  by_contra! hbad
  have hnear : dist (X n ω) t < δ := lt_of_not_ge (fun h ↦ hbad (Or.inl h))
  have hYnear : ‖Y n ω‖ < ρ := lt_of_not_ge (fun h ↦ hbad (Or.inr h))
  have hr : 0 ≤ r n := Real.sqrt_nonneg _
  have hN : 1 ≤ N n := by
    dsimp [N]
    have hh : (1:ℝ) ≤ n := by exact_mod_cast (show 1 ≤ n by omega)
    simpa using Real.sqrt_le_sqrt hh
  have hY0 : 0 ≤ Y n ω := by
    unfold Y mixedNorm
    exact (mul_nonneg hr (abs_nonneg _)).trans (le_max_left _ _)
  rw [Real.norm_of_nonneg hY0] at hYnear
  let p := m.estimate n ω
  let v0 := v.estimate n ω
  have hcoord := logChart_coord_bound hnear
  have hβ : 1 < (X n ω).2.2 := by
    have hh := (abs_lt.mp hcoord.2.2).1
    have hδ' : δ ≤ (1/2:ℝ) := min_le_right _ _
    linarith only [hh,hδ',hδ]
  have hξ : p.2.2 < 0 := by
    by_contra! h
    have hh : -1/p.2.2 ≤ 0 := div_nonpos_of_nonpos_of_nonneg (by norm_num) h
    change 1 < -1/p.2.2 at hβ
    linarith only [hh,hβ]
  have hscale : 0 < (chart p).2.1 := div_pos_of_neg_of_neg (neg_neg_of_pos hfit.1.1) hξ
  have hδ1 : δ ≤ 1 := min_le_left _ _
  have hw : (logChart p).2.1 ≤ Real.log a+1 := by
    have hh := (abs_lt.mp hcoord.2.1).2
    change (logChart p).2.1-Real.log a < δ at hh
    linarith only [hh,hδ1]
  have hdiff := (mixedNorm_coords (r:=r n) (N:=N n) (X n ω-H n ω)).2.1
  change N n*|(logChart p).2.1-Real.log v0.1| ≤ Y n ω at hdiff
  have hdiff' : |(logChart p).2.1-Real.log v0.1| ≤ 1 := by
    have hh := mul_le_mul_of_nonneg_right hN (abs_nonneg ((logChart p).2.1-Real.log v0.1))
    nlinarith only [hh,hdiff,hYnear,hρ1]
  have hwv : Real.log v0.1 ≤ W := by
    dsimp [W]
    linarith only [(abs_le.mp hdiff').1,hw]
  have hw' : (logChart p).2.1 ≤ W := by dsimp [W]; linarith only [hw]
  have hbd := physical_mixed_norm_bound p v0 (b.estimate n ω) (r n) (N n) W
    hr (by linarith only [hN]) hscale hvfit.1.1 hw' hwv
  have heq : criticalMixedError a m n ω-criticalOracleError a b v n ω =
      (r n*((chart p).1-b.estimate n ω),N n • (nuisance (chart p)-nuisance (0,v0))) := by
    unfold criticalMixedError criticalOracleError r N p v0
    ext <;> simp [smul_sub] <;> ring
  rw [heq] at herr
  have hbd' : ‖(r n*((chart p).1-b.estimate n ω),N n • (nuisance (chart p)-nuisance (0,v0)))‖ ≤ C*Y n ω := hbd
  have hlt := mul_lt_mul_of_pos_left hYnear hC
  exact (not_lt_of_ge herr) (hbd'.trans_lt (hlt.trans hρε))

end Asymptotics.Endpoint.GEV
end
