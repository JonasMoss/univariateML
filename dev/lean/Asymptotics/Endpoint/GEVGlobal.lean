module

public import Asymptotics.Endpoint.GEVRates
public import Asymptotics.Endpoint.GEVLocalization
public import Asymptotics.Endpoint.GEVLocalProb
import Asymptotics.Endpoint.GPDJoint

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

/-- Hybrid oracle in the logscale chart. -/
@[expose] noncomputable def hybridChart (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) : Param :=
  (b.estimate n ω,Real.log (v.estimate n ω).1,(v.estimate n ω).2)

/-- Mixed-rate oracle equivalence in the logscale chart, for every exact
global fit. Uniform empirical events need not themselves be measurable:
the measurable intersection of the error, tightness and consistency
events is almost surely eventually empty. -/
theorem log_oracle_transfer {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (Edge.scale (coefficient a α) α n) (Real.sqrt n)
      (logChart (m.estimate n ω)-hybridChart b v n ω)) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=α) ha
  let := poissonLaw_probability α
  let t : Param := (0,Real.log a,α)
  let r := Edge.scale (coefficient a α) α
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let H := hybridChart b v
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let O := oracleError (a:=a) (α:=α) b v
  let T (n : ℕ) (ω : Ω) := r n*Threshold.sampleMin s n ω
  have hα : 0 < α := by linarith
  have hrInf : Tendsto r atTop atTop := Edge.scale_tendsto (edgeLaw ha hα)
  have hNInf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := sqrt_div_edge_scale ha h1 h2
  have hO : BoundedInProbability P O := boundedInProbability_of_limit (oracle_joint ha h1 h2 s b v hb hv)
  have hT : BoundedInProbability P T := minimum_scaled_tight ha h1 s
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := logChart_consistency ha h1 h2 s m hm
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
      (m.estimate n ω ∈ fitDomain ∧ IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)) ∧
      IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a α (e+s.obs i ω)) univ (b.estimate n ω) ∧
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
  obtain ⟨RT,hRT,hTt⟩ := hT (η/2/2) hquarter
  let R := RO+RT+1
  have hR : 0 < R := by dsimp [R]; linarith
  have hRO' : RO ≤ R := by dsimp [R]; linarith
  have hRT' : RT ≤ R := by dsimp [R]; linarith
  let K := (1+2/a)*R
  have hK : 0 < K := by dsimp [K]; positivity
  have hKR : R ≤ K := by dsimp [K]; nlinarith only [mul_nonneg (show 0 ≤ 2/a by positivity) hR.le]
  have hKlog : (2/a)*R ≤ K := by dsimp [K]; linarith
  let L := C0+2*C/γ+7*C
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
    unfold B O oracleError nuisance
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
    have hTb : ‖T n ω‖ ≤ R := le_of_not_gt (fun h ↦ hbad.2 (Or.inr h))
    have hn0 : 0 < n := by omega
    have hr : 0 < r n := by
      dsimp [r]; rw [scale_eq ha hα]; exact div_pos (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn0) _) ha
    have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    let e := b.estimate n ω
    let v0 := v.estimate n ω
    let w := Real.log v0.1
    let β := v0.2
    have hcoord := oracleError_coord_bounds ha h1 b v n ω
    change r n*|e| ≤ ‖O n ω‖ ∧ N n*|v0.1-a| ≤ ‖O n ω‖ ∧ N n*|β-α| ≤ ‖O n ω‖ at hcoord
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
    have hfm := global_fit_feasible ha h1 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i)
      (m.estimate n ω) hfit.1 hξm hβm hfit.2
    obtain ⟨hfe,hE⟩ := endpoint_oracle_stationary ha h1 hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hefit
    let Kbox : Set Param := Metric.ball t δ ∩ {q : Param | ∀ i < n,0 < q.1+s.obs i ω}
    have hKbox : Convex ℝ Kbox := feasibleBox_convex (fun i ↦ s.obs i ω) n t δ
    have hKb : (e,Real.log a,α) ∈ Kbox := ⟨logChart_dist_of_coords heδ (by simpa using hδ) (by simpa using hδ),hfe⟩
    have hKv : (0,w,β) ∈ Kbox := ⟨logChart_dist_of_coords (by simpa using hδ) hwδ hβδ,fun i _ ↦ by simpa using hwd i⟩
    have hKh : (e,w,β) ∈ Kbox := ⟨logChart_dist_of_coords heδ hwδ hβδ,hfe⟩
    have hKm : X n ω ∈ Kbox := ⟨hnear,hfm⟩
    have hβv : 1 < β := by linarith only [(hshape _ hKv.1).1,hγ]
    have hNzero : ∀ y z : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) y z = 0 :=
      nuisance_oracle_stationary (fun i ↦ s.obs i ω) (fun i _ ↦ hwd i) hvfit.1.1 hβv hvfit.2
    have hKfeas (q : Param) (hq : q ∈ Kbox) : (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 2) ∧ ∀ i < n, 0 < q.1+s.obs i ω :=
      ⟨hshape _ hq.1,hq.2⟩
    have hS (q : Param) (hq : q ∈ Kbox) :=
      hsm q ((show dist q t < δ from hq.1).le.trans hδb) hq.2
    have hscore (p : Param) : |∑ i ∈ Finset.range n,lineScore (s.obs i ω) (e,w,β) p 0| ≤
        (4*L*K*(N n/r n))*mixedNorm (r n) (N n) p := by
      have hh := hybrid_residual_bound (fun i ↦ s.obs i ω) Kbox hKbox hγ hC.le hC0.le hKfeas hS
        e (Real.log a) α w β hKb hKv hKh hV hE hNzero p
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
    have hfitComp := global_fit_log_compare (fun i ↦ s.obs i ω) (m.estimate n ω) (e,w,β)
      hfit.1 hξm hβm hfm hβv hfe hfit.2
    have hloc := hybrid_localization hn0 (fun i ↦ s.obs i ω) Kbox hKbox
      (fun q hq ↦ ⟨by linarith only [(hKfeas q hq).1.1,hγ],hq.2⟩)
      hr hc (show 0 < 2*R by positivity) hε (e,w,β) (X n ω) hKh hKm hfitComp
      (fun q hq p ↦ (hcur.2 q p ((show dist q t < δ from hq.1).le.trans hδa) hq.2).2)
      hmin hscore hsmall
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


end Asymptotics.Endpoint.GEV

end
