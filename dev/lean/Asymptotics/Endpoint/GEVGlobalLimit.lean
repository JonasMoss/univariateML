module

public import Asymptotics.Endpoint.GEVGlobal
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

/-!
# Global GEV limits at a general endpoint

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses.
-/


public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_diff_norm (q : Param) (v : ℝ × ℝ) :
    ‖nuisance q-nuisance (0,v)‖ ≤ |q.2.1-v.1|+|q.2.2-v.2| := by
  rw [EuclideanSpace.norm_eq,Fin.sum_univ_two]
  simp only [nuisance,PiLp.sub_apply,Matrix.cons_val_zero, Matrix.cons_val_one,
    Matrix.cons_val_fin_one,Real.norm_eq_abs]
  have h : |q.2.1-v.1|^2+|q.2.2-v.2|^2 ≤ (|q.2.1-v.1|+|q.2.2-v.2|)^2 := by
    nlinarith only [mul_nonneg (abs_nonneg (q.2.1-v.1)) (abs_nonneg (q.2.2-v.2))]
  calc
    _ ≤ Real.sqrt ((|q.2.1-v.1|+|q.2.2-v.2|)^2) := Real.sqrt_le_sqrt h
    _ = _ := by rw [Real.sqrt_sq_eq_abs,abs_of_nonneg (by positivity)]

/-- Deterministic log-to-physical mixed-rate comparison on an upper-bounded
logscale region. The endpoint and shape coordinates are unchanged. -/
theorem physical_mixed_norm_bound (p : Param) (v : ℝ × ℝ) (b r N W : ℝ)
    (hr : 0 ≤ r) (hN : 0 ≤ N) (hscale : 0 < (chart p).2.1)
    (hv : 0 < v.1) (hw : (logChart p).2.1 ≤ W) (hwv : Real.log v.1 ≤ W) :
    ‖(r*((chart p).1-b),N • (nuisance (chart p)-nuisance (0,v)))‖ ≤
      (Real.exp W+1)*mixedNorm r N (logChart p-(b,Real.log v.1,v.2)) := by
  let D := logChart p-(b,Real.log v.1,v.2)
  let M := mixedNorm r N D
  have hcoords := mixedNorm_coords (r:=r) (N:=N) D
  have hM : 0 ≤ M := (mul_nonneg hr (abs_nonneg _)).trans hcoords.1
  have hE : 1 ≤ Real.exp W+1 := by linarith [Real.exp_pos W]
  have hExp := exp_lipschitz_upper hw hwv
  change |Real.exp (Real.log (chart p).2.1)-Real.exp (Real.log v.1)| ≤ _ at hExp
  rw [Real.exp_log hscale,Real.exp_log hv] at hExp
  change |(chart p).2.1-v.1| ≤ Real.exp W*|Real.log (chart p).2.1-Real.log v.1| at hExp
  have hx : r*|(chart p).1-b| ≤ M := hcoords.1
  have hy : N*|Real.log (chart p).2.1-Real.log v.1| ≤ M := hcoords.2.1
  have hz : N*|(chart p).2.2-v.2| ≤ M := hcoords.2.2
  rw [Prod.norm_def]
  apply max_le
  · rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg hr]
    exact hx.trans (by nlinarith only [mul_le_mul_of_nonneg_right hE hM])
  · rw [norm_smul,Real.norm_of_nonneg hN]
    have h := mul_le_mul_of_nonneg_left (nuisance_diff_norm (chart p) v) hN
    have hh := mul_le_mul_of_nonneg_left hExp hN
    have hh' := mul_le_mul_of_nonneg_left hy (Real.exp_pos W).le
    change N*‖nuisance (chart p)-nuisance (0,v)‖ ≤ (Real.exp W+1)*M
    nlinarith only [h,hh,hh',hz]

/-- The full physical-chart mixed-rate oracle difference vanishes in probability. -/
theorem oracle_transfer {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedError (a := a) (α := α) m n ω -
      oracleError (a := a) (α := α) b v n ω) atTop (fun _ ↦ 0) := by
  let r := Edge.scale (coefficient a α) α
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X (n : ℕ) (ω : Ω) := logChart (m.estimate n ω)
  let H := hybridChart b v
  let Y (n : ℕ) (ω : Ω) := mixedNorm (r n) (N n) (X n ω-H n ω)
  let t : Param := (0,Real.log a,α)
  have hY : TendstoInMeasure P Y atTop (fun _ ↦ 0) := log_oracle_transfer ha h1 h2 s m hm b v hb hv
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := logChart_consistency ha h1 h2 s m hm
  let δ := min 1 ((α-1)/2)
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
  have hr : 0 ≤ r n := by
    dsimp [r]; rw [scale_eq ha (by linarith : 0 < α)]
    exact div_nonneg (Real.rpow_nonneg (Nat.cast_nonneg _) _) ha.le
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
    have hδ' : δ ≤ (α-1)/2 := min_le_right _ _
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
  have heq : mixedError (a:=a) (α:=α) m n ω-oracleError (a:=a) (α:=α) b v n ω =
      (r n*((chart p).1-b.estimate n ω),N n • (nuisance (chart p)-nuisance (0,v0))) := by
    unfold mixedError oracleError r N p v0
    ext <;> simp [smul_sub] <;> ring
  rw [heq] at herr
  have hbd' : ‖(r n*((chart p).1-b.estimate n ω),N n • (nuisance (chart p)-nuisance (0,v0)))‖ ≤ C*Y n ω := hbd
  have hlt := mul_lt_mul_of_pos_left hYnear hC
  exact (not_lt_of_ge herr) (hbd'.trans_lt (hlt.trans hρε))

/-- Full joint limit for every measurable exact global selection over the library
fit domain, in the endpoint chart and at arbitrary positive true physical scale. -/
theorem global_joint_limit {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (mixedError (a := a) (α := α) m)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  obtain ⟨b,v,hb,hv⟩ := oracle_exists ha h1 h2 s
  apply limit_of_sub_tendstoInMeasure (oracle_joint ha h1 h2 s b v hb hv)
  · intro n
    unfold mixedError chart nuisance
    have hm' := m.measurable_estimate n
    exact (by fun_prop : Measurable _).aemeasurable
  · exact oracle_transfer ha h1 h2 s m hm b v hb hv

/-- Translation of the fitted location to a zero true upper endpoint. -/
@[expose] def shiftLocation (e0 : ℝ) (p : Param) : Param := (p.1-e0,p.2)

theorem shiftLocation_mem (e0 : ℝ) (p : Param) : shiftLocation e0 p ∈ fitDomain ↔ p ∈ fitDomain := Iff.rfl

theorem density_shift (e0 d : ℝ) (p : Param) :
    density d (shiftLocation e0 p) = density (d-e0) p := by
  have he : (-d-(p.1-e0))/p.2.1 = (-(d-e0)-p.1)/p.2.1 := by ring
  unfold density shiftLocation
  dsimp only
  rw [he]

theorem chart_shift (e0 : ℝ) (p : Param) :
    chart (shiftLocation e0 p) = ((chart p).1-e0,(chart p).2) := by
  unfold chart shiftLocation
  dsimp only
  congr 1
  ring

/-- Exact global fits on the original observations x=e0-d, where d has the
distance law. This includes the complete library shape domain. -/
@[expose] def GlobalFitsAt {a α : ℝ} (e0 : ℝ) (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω-e0)) fitDomain (m.estimate n ω)

@[expose] noncomputable def shiftedEstimator (e0 : ℝ) (m : EstimatorSequence Ω Param) :
    EstimatorSequence Ω Param where
  estimate n ω := shiftLocation e0 (m.estimate n ω)
  measurable_estimate n := by
    have hm := m.measurable_estimate n
    unfold shiftLocation
    fun_prop

theorem shifted_globalFits {a α : ℝ} (e0 : ℝ) (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) (hm : GlobalFitsAt e0 s m) :
    GlobalFits s (shiftedEstimator e0 m) := by
  intro n hn
  filter_upwards [hm n hn] with ω hw
  refine ⟨hw.1,?_⟩
  intro p hp
  let q : Param := shiftLocation (-e0) p
  have hq : q ∈ fitDomain := hp
  have he : shiftLocation e0 q = p := by
    apply Prod.ext
    · change p.1-(-e0)-e0 = p.1
      ring
    · rfl
  have hh := hw.2 hq
  have hprod (p : Param) :
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (shiftLocation e0 p) =
        fitLikelihood (fun i : Fin n ↦ s.obs i ω-e0) p := by
    unfold fitLikelihood
    exact Finset.prod_congr rfl fun i _ ↦ density_shift e0 (s.obs i ω) p
  change fitLikelihood (fun i : Fin n ↦ s.obs i ω) p ≤
    fitLikelihood (fun i : Fin n ↦ s.obs i ω) (shiftLocation e0 (m.estimate n ω))
  rw [← he,hprod q,hprod (m.estimate n ω)]
  exact hh

/-- Mixed-rate error in the physical endpoint chart at a general true
endpoint e0. The truth scale remains arbitrary. -/
@[expose] noncomputable def mixedErrorAt {a α : ℝ} (e0 : ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (Edge.scale (coefficient a α) α n*((chart (m.estimate n ω)).1-e0),
    Real.sqrt (n:ℝ) • (nuisance (chart (m.estimate n ω))-nuisance (e0,a,α)))

/-- Full global-fit joint limit with arbitrary true endpoint and scale. -/
theorem global_joint_limit_at {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (mixedErrorAt (a:=a) (α:=α) e0 m)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  have h := global_joint_limit ha h1 h2 s (shiftedEstimator e0 m) (shifted_globalFits e0 s m hm)
  have he : mixedError (a:=a) (α:=α) (shiftedEstimator e0 m) = mixedErrorAt (a:=a) (α:=α) e0 m := by
    funext n ω
    unfold mixedError mixedErrorAt shiftedEstimator
    dsimp only
    rw [chart_shift]
    rfl
  rw [he] at h
  exact h



end Asymptotics.Endpoint.GEV

end
