module

public import Asymptotics.Families.BNBinomOrdered
public import Asymptotics.Held.CoordinateGeneral
import all Asymptotics.Families.Gamma
public import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix InnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators
open Asymptotics.YuleSimonRegular (harm harm_nonneg)
namespace Asymptotics.BNBinomLocal

abbrev Parameter := EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def chart (p : Parameter) : BNBinomOrdered.Parameter := (p 0,p 1,p 2)
def domain : Set Parameter := chart ⁻¹' BNBinomOrdered.domain
def regular : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1 ∧ p 0 < p 2}
theorem regular_domain {p : Parameter} (hp : p ∈ regular) : p ∈ domain :=
  ⟨hp.1,hp.2.1,hp.2.2.le⟩
theorem regular_open : IsOpen regular := by
  exact (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter
      (isOpen_lt (pr 0).continuous (pr 2).continuous))
def interior (p : Parameter) (hp : p ∈ regular) : InteriorPoint Parameter :=
  ⟨regular,regular_open,p,hp⟩
noncomputable def law (p : Parameter) : Measure ℕ := BNBinomOrdered.law (chart p)
noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by unfold law; infer_instance
noncomputable def logDensity (k : ℕ) (p : Parameter) : ℝ := BNBinomOrdered.logDensity k (chart p)
noncomputable def mass (p : Parameter) (k : ℕ) : ℝ := Real.exp (logDensity k p)
theorem mass_eq {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    mass p k = BNBinomOrdered.mass (chart p) k := BNBinomOrdered.exp_logDensity hp k

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1 := by
  rw [show mass p = BNBinomOrdered.mass (chart p) from funext (mass_eq hp)]
  exact BNBinomOrdered.mass_normalized hp

theorem exp_positive (p : Parameter) (k : ℕ) : 0 < mass p k := Real.exp_pos _

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) : (law p).real {k} = mass p k := by
  rw [mass_eq hp]
  exact BNBinomOrdered.singleton hp k

theorem law_eq {p : Parameter} (hp : p ∈ domain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by
  unfold law
  rw [BNBinomOrdered.law_eq hp]
  simp_rw [mass_eq hp]

theorem harm_memLp {p : Parameter} (hp : p ∈ domain) : MemLp harm 2 (law p) :=
  BNBinomOrdered.harm_memLp hp

theorem chart_continuous : Continuous chart := by unfold chart; fun_prop

def unchart (p : BNBinomOrdered.Parameter) : Parameter := WithLp.toLp 2 ![p.1,p.2.1,p.2.2]
theorem unchart_chart (p : Parameter) : unchart (chart p) = p := by ext i; fin_cases i <;> rfl
theorem unchart_continuous : Continuous unchart := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [unchart] <;> fun_prop

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := Metric.continuousAt_iff.mp (unchart_continuous.continuousAt (x := chart p)) ε hε
  obtain ⟨δ,hδ,G,hG,hE⟩ := BNBinomOrdered.excludes_away hp sample d hd
  refine ⟨δ,hδ,G,hG,fun n ω hω q hq ↦ ?_⟩
  have hdist : d ≤ dist (chart q) (chart p) := by
    by_contra! hn
    have hh := h hn
    rw [unchart_chart,unchart_chart] at hh
    exact (not_lt_of_ge hq.2) hh
  exact hE n ω hω (chart q) ⟨hq.1,hdist⟩

noncomputable def zeroLog (p : Parameter) : ℝ :=
  Real.log (Real.Gamma (p 1+p 0)) + Real.log (Real.Gamma (p 1+p 2)) -
     Real.log (Real.Gamma (p 1)) - Real.log (Real.Gamma (p 1+p 0+p 2))

theorem zeroLog_eq {p : Parameter} (hp : p ∈ domain) : logDensity 0 p = zeroLog p := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans_le hp.2.2
  unfold logDensity BNBinomOrdered.logDensity BNBinomOrdered.mass UnivariateML.Base8bBNBinom.gammaMass zeroLog
  simp only [Finset.range_zero,Finset.prod_empty,mul_one,chart]
  have hG {z : ℝ} (hz : 0 < z) : Real.Gamma z ≠ 0 := (Real.Gamma_pos_of_pos hz).ne'
  rw [Real.log_div (by exact mul_ne_zero (hG (by positivity)) (hG (by positivity)))
    (by exact mul_ne_zero (hG ha) (hG (by positivity))),
    Real.log_mul (hG (by positivity)) (hG (by positivity)),Real.log_mul (hG ha) (hG (by positivity))]
  ring

theorem zeroLog_analytic {p : Parameter} (hp : p ∈ regular) : AnalyticAt ℝ zeroLog p := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans hp.2.2
  have h (i : Fin 3) : AnalyticAt ℝ (fun q : Parameter ↦ q i) p := (pr i).analyticAt p
  unfold zeroLog
  have h10 : AnalyticAt ℝ (fun q : Parameter ↦ q 1+q 0) p := (h 1).add (h 0)
  have h12 : AnalyticAt ℝ (fun q : Parameter ↦ q 1+q 2) p := (h 1).add (h 2)
  have h102 : AnalyticAt ℝ (fun q : Parameter ↦ q 1+q 0+q 2) p := h10.add (h 2)
  have H10 := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < p 1+p 0 by positivity)).comp (f := fun q : Parameter ↦ q 1+q 0) (x := p) h10
  have H12 := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < p 1+p 2 by positivity)).comp (f := fun q : Parameter ↦ q 1+q 2) (x := p) h12
  have H1 := (Asymptotics.Gamma.analyticAt_logGamma ha).comp (f := fun q : Parameter ↦ q 1) (x := p) (h 1)
  have H102 := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < p 1+p 0+p 2 by positivity)).comp (f := fun q : Parameter ↦ q 1+q 0+q 2) (x := p) h102
  exact ((H10.add H12).sub H1).sub H102

noncomputable def zeroScore : Parameter → Parameter := gradient zeroLog
noncomputable def zeroHessian : Parameter → Parameter →L[ℝ] Parameter := fderiv ℝ zeroScore

theorem zeroLog_deriv {p : Parameter} (hp : p ∈ regular) :
    HasFDerivAt zeroLog (innerSL ℝ (zeroScore p)) p := by
  have h := (zeroLog_analytic hp).differentiableAt.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ Parameter ((toDual ℝ Parameter).symm (fderiv ℝ zeroLog p)) v = _
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem zeroScore_analytic {p : Parameter} (hp : p ∈ regular) : AnalyticAt ℝ zeroScore p :=
  ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.analyticAt _).comp (zeroLog_analytic hp).fderiv

theorem zeroScore_deriv {p : Parameter} (hp : p ∈ regular) :
    HasFDerivAt zeroScore (zeroHessian p) p := (zeroScore_analytic hp).differentiableAt.hasFDerivAt

theorem zeroHessian_continuousAt {p : Parameter} (hp : p ∈ regular) :
    ContinuousAt zeroHessian p := (zeroScore_analytic hp).fderiv.continuousAt


def axis (i : Fin 3) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)
def allAxis : Parameter := WithLp.toLp 2 (fun _ : Fin 3 ↦ 1)
theorem inner_axis (v : Parameter) (i : Fin 3) : ⟪v,axis i⟫_ℝ = v i := by
  fin_cases i <;> simp [PiLp.inner_apply,axis,Fin.sum_univ_three]
theorem axis_inner (v : Parameter) (i : Fin 3) : ⟪axis i,v⟫_ℝ = v i := by rw [real_inner_comm,inner_axis]
theorem allAxis_inner (v : Parameter) : ⟪allAxis,v⟫_ℝ = v 1+v 0+v 2 := by
  simp [PiLp.inner_apply,allAxis,Fin.sum_univ_three]; ring

noncomputable def stepScore (j : ℕ) (p : Parameter) : Parameter :=
  (p 0+j)⁻¹ • axis 0 + (p 2+j)⁻¹ • axis 2 -
    (p 1+p 0+p 2+j)⁻¹ • allAxis

noncomputable def stepHessian (j : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  -(p 0+j)⁻¹^2 • (pr 0).smulRight (axis 0) -
    (p 2+j)⁻¹^2 • (pr 2).smulRight (axis 2) +
    (p 1+p 0+p 2+j)⁻¹^2 • ((pr 1+pr 0+pr 2).smulRight allAxis)

theorem logStep_deriv {p : Parameter} (hp : p ∈ regular) (j : ℕ) :
    HasFDerivAt (fun q ↦ BNBinomOrdered.logStep (chart q) j)
       (innerSL ℝ (stepScore j p)) p := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans hp.2.2
  have h0 := ((pr 0).hasFDerivAt (x := p)).add_const (j:ℝ)
  have h2 := ((pr 2).hasFDerivAt (x := p)).add_const (j:ℝ)
  have ht := (((pr 1).hasFDerivAt (x := p)).add (pr 0).hasFDerivAt |>.add (pr 2).hasFDerivAt).add_const (j:ℝ)
  have h := ((h0.log (show p 0+(j:ℝ) ≠ 0 by positivity)).sub_const (Real.log ((j:ℝ)+1))).add
    ((h2.log (show p 2+(j:ℝ) ≠ 0 by positivity)).sub (ht.log (show p 1+p 0+p 2+(j:ℝ) ≠ 0 by positivity)))
  apply h.congr_fderiv
  ext v
  simp [stepScore,smul_apply,sub_apply,axis_inner,allAxis_inner]
  ring

theorem stepScore_deriv {p : Parameter} (hp : p ∈ regular) (j : ℕ) :
    HasFDerivAt (stepScore j) (stepHessian j p) p := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans hp.2.2
  have h0 := (hasDerivAt_inv (show p 0+j ≠ 0 by positivity)).comp_hasFDerivAt p
    (((pr 0).hasFDerivAt (x := p)).add_const (j:ℝ))
  have h2 := (hasDerivAt_inv (show p 2+j ≠ 0 by positivity)).comp_hasFDerivAt p
    (((pr 2).hasFDerivAt (x := p)).add_const (j:ℝ))
  have ht := (hasDerivAt_inv (show p 1+p 0+p 2+j ≠ 0 by positivity)).comp_hasFDerivAt p
    ((((pr 1).hasFDerivAt (x := p)).add (pr 0).hasFDerivAt |>.add (pr 2).hasFDerivAt).add_const (j:ℝ))
  have h := ((h0.smul_const (axis 0)).add (h2.smul_const (axis 2))).sub (ht.smul_const allAxis)
  apply h.congr_fderiv
  ext v i
  simp [stepHessian,smul_apply,sub_apply,_root_.zpow_neg,inv_pow]
  ring

noncomputable def score (k : ℕ) (p : Parameter) : Parameter :=
  zeroScore p + ∑ j ∈ Finset.range k, stepScore j p

noncomputable def hessian (k : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  zeroHessian p + ∑ j ∈ Finset.range k, stepHessian j p

theorem logDensity_deriv {p : Parameter} (hp : p ∈ regular) (k : ℕ) :
    HasFDerivAt (logDensity k) (innerSL ℝ (score k p)) p := by
  have h := (zeroLog_deriv hp).add (HasFDerivAt.fun_sum (u := Finset.range k) fun j _ ↦ logStep_deriv hp j)
  have he : (fun q ↦ zeroLog q+∑ j ∈ Finset.range k, BNBinomOrdered.logStep (chart q) j) =ᶠ[𝓝 p]
      logDensity k := by
    filter_upwards [regular_open.mem_nhds hp] with q hq
    have hd := regular_domain hq
    rw [← zeroLog_eq hd]
    exact (BNBinomOrdered.logDensity_formula hd k).symm
  apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
  simp [score]

theorem score_deriv {p : Parameter} (hp : p ∈ regular) (k : ℕ) :
    HasFDerivAt (score k) (hessian k p) p :=
  (zeroScore_deriv hp).add (HasFDerivAt.fun_sum (u := Finset.range k) fun j _ ↦ stepScore_deriv hp j)

theorem step_continuousAt {p : Parameter} (hp : p ∈ regular) (j : ℕ) :
    ContinuousAt (stepHessian j) p := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans hp.2.2
  unfold stepHessian
  fun_prop (disch := positivity)

theorem hessian_continuousOn (k : ℕ) : ContinuousOn (hessian k) regular := by
  intro p hp
  have h (k : ℕ) : ContinuousAt (fun q : Parameter ↦ ∑ j ∈ Finset.range k, stepHessian j q) p := by
    induction k with
    | zero => simpa using continuousAt_const
    | succ k ih => simp only [Finset.sum_range_succ]; exact ih.add (step_continuousAt hp k)
  exact ((zeroHessian_continuousAt hp).add (h k)).continuousWithinAt


noncomputable def ref (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![p 0+p 1/16,p 1/2,p 2+p 1/16]

theorem ref_mem {p : Parameter} (hp : p ∈ regular) : ref p ∈ regular := by
  have hr := hp.1
  have ha := hp.2.1
  have hb := hp.2.2
  change 0 < p 0+p 1/16 ∧ 0 < p 1/2 ∧ p 0+p 1/16 < p 2+p 1/16
  exact ⟨by linarith,by linarith,by linarith⟩

noncomputable def minCoord (p : Parameter) := min 1 (min (p 0/2) (p 1/2))

theorem minCoord_pos {p : Parameter} (hp : p ∈ regular) : 0 < minCoord p :=
  lt_min zero_lt_one (lt_min (half_pos hp.1) (half_pos hp.2.1))

theorem logDensity_formula {p : Parameter} (hp : p ∈ regular) (k : ℕ) :
    logDensity k p = zeroLog p + ∑ j ∈ Finset.range k, BNBinomOrdered.logStep (chart p) j := by
  have hd := regular_domain hp
  rw [← zeroLog_eq hd]
  exact BNBinomOrdered.logDensity_formula hd k

structure Neighborhood (p : Parameter) where
  radius : ℝ
  radius_pos : 0 < radius
  C : ℝ
  C_pos : 0 < C
  mem : ∀ q ∈ Metric.closedBall p radius, q ∈ regular
  lower : ∀ q ∈ Metric.closedBall p radius, minCoord p ≤ q 0 ∧ minCoord p ≤ q 1
  compare : ∀ q ∈ Metric.closedBall p radius, q 0 ≤ ref p 0 ∧ q 2 ≤ ref p 2 ∧
      ref p 1+ref p 0+ref p 2 ≤ q 1+q 0+q 2
  zeroBound : ∀ q ∈ Metric.closedBall p radius,
    ‖zeroLog q‖ ≤ C ∧ ‖zeroScore q‖ ≤ C ∧ ‖zeroHessian q‖ ≤ C

theorem neighborhood_exists {p : Parameter} (hp : p ∈ regular) : Nonempty (Neighborhood p) := by
  let C := ‖zeroLog p‖+‖zeroScore p‖+‖zeroHessian p‖+1
  have hC : 0 < C := by dsimp [C]; positivity
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hmin0 : minCoord p < p 0 :=
    (min_le_right _ _ |>.trans (min_le_left _ _)).trans_lt (by linarith)
  have hmin1 : minCoord p < p 1 :=
    (min_le_right _ _ |>.trans (min_le_right _ _)).trans_lt (by linarith)
  have h0 : ∀ᶠ q in 𝓝 p, minCoord p < q 0 := (pr 0).continuous.continuousAt (Ioi_mem_nhds hmin0)
  have h1 : ∀ᶠ q in 𝓝 p, minCoord p < q 1 := (pr 1).continuous.continuousAt (Ioi_mem_nhds hmin1)
  have h2 : ∀ᶠ q in 𝓝 p, q 0 < ref p 0 := (pr 0).continuous.continuousAt
    (Iio_mem_nhds (show p 0 < ref p 0 by change p 0 < p 0+p 1/16; linarith))
  have h3 : ∀ᶠ q in 𝓝 p, q 2 < ref p 2 := (pr 2).continuous.continuousAt
    (Iio_mem_nhds (show p 2 < ref p 2 by change p 2 < p 2+p 1/16; linarith))
  have h4 : ∀ᶠ q in 𝓝 p, ref p 1+ref p 0+ref p 2 < q 1+q 0+q 2 :=
    (((pr 1).continuous.add (pr 0).continuous).add (pr 2).continuous).continuousAt
      (Ioi_mem_nhds (show ref p 1+ref p 0+ref p 2 < p 1+p 0+p 2 by
        change p 1/2+(p 0+p 1/16)+(p 2+p 1/16) < p 1+p 0+p 2; linarith))
  have hz0 : ‖zeroLog p‖ < C := by dsimp [C]; linarith [norm_nonneg (zeroScore p),norm_nonneg (zeroHessian p)]
  have hz1 : ‖zeroScore p‖ < C := by dsimp [C]; linarith [abs_nonneg (zeroLog p),norm_nonneg (zeroHessian p)]
  have hz2 : ‖zeroHessian p‖ < C := by dsimp [C]; linarith [abs_nonneg (zeroLog p),norm_nonneg (zeroScore p)]
  have h5 := (zeroLog_analytic hp).continuousAt.norm (Iio_mem_nhds hz0)
  have h6 := (zeroScore_analytic hp).continuousAt.norm (Iio_mem_nhds hz1)
  have h7 := (zeroHessian_continuousAt hp).norm (Iio_mem_nhds hz2)
  have hall : ∀ᶠ q in 𝓝 p, q ∈ regular ∧ (minCoord p ≤ q 0 ∧ minCoord p ≤ q 1) ∧
      (q 0 ≤ ref p 0 ∧ q 2 ≤ ref p 2 ∧ ref p 1+ref p 0+ref p 2 ≤ q 1+q 0+q 2) ∧
      ‖zeroLog q‖ ≤ C ∧ ‖zeroScore q‖ ≤ C ∧ ‖zeroHessian q‖ ≤ C := by
    filter_upwards [regular_open.mem_nhds hp,h0,h1,h2,h3,h4,h5,h6,h7] with q hq h0 h1 h2 h3 h4 h5 h6 h7
    exact ⟨hq,⟨h0.le,h1.le⟩,⟨h2.le,h3.le,h4.le⟩,h5.le,h6.le,h7.le⟩
  obtain ⟨R,hR,h⟩ := Metric.nhds_basis_closedBall.mem_iff.mp hall
  exact ⟨⟨R,hR,C,hC,fun q hq ↦ (h hq).1,fun q hq ↦ (h hq).2.1,
    fun q hq ↦ (h hq).2.2.1,fun q hq ↦ (h hq).2.2.2⟩⟩

noncomputable def neighborhood {p : Parameter} (hp : p ∈ regular) : Neighborhood p :=
  Classical.choice (neighborhood_exists hp)

theorem pr_norm_le (i : Fin 3) : ‖pr i‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro v
  simpa using PiLp.norm_apply_le v i

theorem inv_bound {p q : Parameter} (hp : p ∈ regular) (N : Neighborhood p)
    (hq : q ∈ Metric.closedBall p N.radius) {u : ℝ} (hu : minCoord p ≤ u) (j : ℕ) :
    (u+j)⁻¹ ≤ (minCoord p)⁻¹*((j:ℝ)+1)⁻¹ := by
  have hmin := minCoord_pos hp
  have hm1 : minCoord p ≤ 1 := min_le_left _ _
  have h : minCoord p*((j:ℝ)+1) ≤ u+j := by
    nlinarith [mul_le_mul_of_nonneg_right hm1 (Nat.cast_nonneg (α := ℝ) j)]
  have hu0 : 0 < u := hmin.trans_le hu
  rw [← mul_inv]
  exact (inv_le_inv₀ (by positivity) (by positivity)).mpr h

noncomputable def B (p : Parameter) (N : Neighborhood p) (k : ℕ) : ℝ :=
  N.C + ((‖axis 0‖+‖axis 2‖+‖allAxis‖)/(minCoord p))*harm k

noncomputable def D (p : Parameter) (N : Neighborhood p) (k : ℕ) : ℝ :=
  N.C + ((‖(pr 0).smulRight (axis 0)‖+‖(pr 2).smulRight (axis 2)‖+
    ‖(pr 1+pr 0+pr 2).smulRight allAxis‖)/(minCoord p)^2)*harm k

theorem B_nonneg {p : Parameter} (hp : p ∈ regular) (N : Neighborhood p) (k : ℕ) : 0 ≤ B p N k := by
  have h := N.C_pos
  have hm := minCoord_pos hp
  have hh := harm_nonneg k
  unfold B
  positivity

theorem D_nonneg {p : Parameter} (hp : p ∈ regular) (N : Neighborhood p) (k : ℕ) : 0 ≤ D p N k := by
  have h := N.C_pos
  have hm := minCoord_pos hp
  have hh := harm_nonneg k
  unfold D
  positivity

theorem B_memLp {p u : Parameter} (N : Neighborhood p) (hu : u ∈ regular) :
    MemLp (B p N) 2 (law u) :=
  (memLp_const _).add ((harm_memLp (regular_domain hu)).const_mul _)

theorem D_integrable {p u : Parameter} (N : Neighborhood p) (hu : u ∈ regular) :
    Integrable (D p N) (law u) :=
  (integrable_const _).add (((harm_memLp (regular_domain hu)).integrable (by norm_num)).const_mul _)

theorem norm_score_bound {p q : Parameter} (hp : p ∈ regular) (N : Neighborhood p)
    (hq : q ∈ Metric.closedBall p N.radius) (k : ℕ) : ‖score k q‖ ≤ B p N k := by
  have hreg := N.mem q hq
  have hm := N.lower q hq
  have hmin := minCoord_pos hp
  have hr : 0 < q 0 := hreg.1
  have ha : 0 < q 1 := hreg.2.1
  have hb : 0 < q 2 := hr.trans hreg.2.2
  have hb' : minCoord p ≤ q 2 := hm.1.trans hreg.2.2.le
  have ht : minCoord p ≤ q 1+q 0+q 2 := by linarith [hm.2]
  unfold score B
  refine (norm_add_le _ _).trans (add_le_add (N.zeroBound q hq).2.1 ?_)
  refine (norm_sum_le _ _).trans ?_
  unfold harm
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j _
  unfold stepScore
  have h0 := mul_le_mul_of_nonneg_right (inv_bound hp N hq hm.1 j) (norm_nonneg (axis 0))
  have h2 := mul_le_mul_of_nonneg_right (inv_bound hp N hq hb' j) (norm_nonneg (axis 2))
  have hT := mul_le_mul_of_nonneg_right (inv_bound hp N hq ht j) (norm_nonneg allAxis)
  calc
    _ ≤ ‖(q 0+j)⁻¹ • axis 0‖+‖(q 2+j)⁻¹ • axis 2‖+
        ‖(q 1+q 0+q 2+j)⁻¹ • allAxis‖ := (norm_sub_le _ _).trans
          (add_le_add_left (norm_add_le _ _) _)
    _ ≤ _ := by
      rw [norm_smul,norm_smul,norm_smul,Real.norm_of_nonneg (by positivity),
        Real.norm_of_nonneg (by positivity),Real.norm_of_nonneg (by positivity)]
      rw [div_eq_mul_inv]
      linarith only [h0,h2,hT]

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ regular) (N : Neighborhood p)
    (hq : q ∈ Metric.closedBall p N.radius) (k : ℕ) : ‖hessian k q‖ ≤ D p N k := by
  have hreg := N.mem q hq
  have hm := N.lower q hq
  have hmin := minCoord_pos hp
  have hr : 0 < q 0 := hreg.1
  have ha : 0 < q 1 := hreg.2.1
  have hb : 0 < q 2 := hr.trans hreg.2.2
  have hb' : minCoord p ≤ q 2 := hm.1.trans hreg.2.2.le
  have ht : minCoord p ≤ q 1+q 0+q 2 := by linarith [hm.2]
  unfold hessian D
  refine (norm_add_le _ _).trans (add_le_add (N.zeroBound q hq).2.2 ?_)
  refine (norm_sum_le _ _).trans ?_
  unfold harm
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j _
  have hi : ((j:ℝ)+1)⁻¹ ≤ 1 := (inv_le_one₀ (by positivity)).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
  have hi0 : 0 ≤ ((j:ℝ)+1)⁻¹ := by positivity
  have hsq {u : ℝ} (hu : minCoord p ≤ u) : (u+j)⁻¹^2 ≤ (minCoord p)⁻¹^2*((j:ℝ)+1)⁻¹ := by
    have h := pow_le_pow_left₀ (inv_nonneg.mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])) (inv_bound hp N hq hu j) 2
    rw [mul_pow] at h
    exact h.trans (mul_le_mul_of_nonneg_left (by nlinarith [mul_nonneg hi0 (sub_nonneg.mpr hi)]) (sq_nonneg _))
  have h0 := mul_le_mul_of_nonneg_right (hsq hm.1) (norm_nonneg ((pr 0).smulRight (axis 0)))
  have h2 := mul_le_mul_of_nonneg_right (hsq hb') (norm_nonneg ((pr 2).smulRight (axis 2)))
  have hT := mul_le_mul_of_nonneg_right (hsq ht) (norm_nonneg ((pr 1+pr 0+pr 2).smulRight allAxis))
  unfold stepHessian
  calc
    _ ≤ ‖-(q 0+j)⁻¹^2 • (pr 0).smulRight (axis 0)‖+
        ‖(q 2+j)⁻¹^2 • (pr 2).smulRight (axis 2)‖+
        ‖(q 1+q 0+q 2+j)⁻¹^2 • (pr 1+pr 0+pr 2).smulRight allAxis‖ :=
      (norm_add_le _ _).trans (add_le_add_left (norm_sub_le _ _) _)
    _ ≤ _ := by
      rw [norm_smul,norm_smul,norm_smul,norm_neg,Real.norm_of_nonneg (sq_nonneg _),
        Real.norm_of_nonneg (sq_nonneg _),Real.norm_of_nonneg (sq_nonneg _)]
      rw [div_eq_mul_inv,← inv_pow]
      linarith only [h0,h2,hT]

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ regular) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  let N := neighborhood hp
  ⟨N.radius,N.radius_pos,N.mem,fun k q hq ↦ logDensity_deriv (N.mem q hq) k,
    fun k q hq ↦ score_deriv (N.mem q hq) k,
    fun k ↦ (hessian_continuousOn k).mono N.mem,
    fun _ _ ↦ Measurable.of_discrete,D p N,D_integrable N hp,
    fun k q hq ↦ norm_hessian_bound hp N hq k⟩


noncomputable def LR (u w : Parameter) (k : ℕ) := Real.exp (logDensity k w-logDensity k u)
noncomputable def Rconst (p : Parameter) (N : Neighborhood p) := Real.exp (N.C-zeroLog (ref p))

theorem ratio_bound {p q : Parameter} (hp : p ∈ regular) (N : Neighborhood p)
    (hq : q ∈ Metric.closedBall p N.radius) (k : ℕ) : LR (ref p) q k ≤ Rconst p N := by
  have hu := ref_mem hp
  have hw := N.mem q hq
  have hc := N.compare q hq
  have hr : 0 < q 0 := hw.1
  have ha : 0 < q 1 := hw.2.1
  have hb : 0 < q 2 := hr.trans hw.2.2
  have hru : 0 < ref p 0 := hu.1
  have hau : 0 < ref p 1 := hu.2.1
  have hbu : 0 < ref p 2 := hru.trans hu.2.2
  have hstep (j : ℕ) : BNBinomOrdered.logStep (chart q) j ≤ BNBinomOrdered.logStep (chart (ref p)) j := by
    unfold BNBinomOrdered.logStep chart
    dsimp only
    have h0 := Real.log_le_log (show 0 < q 0+(j:ℝ) by positivity)
      (show q 0+(j:ℝ) ≤ ref p 0+j by linarith [hc.1])
    have h2 := Real.log_le_log (show 0 < q 2+(j:ℝ) by positivity)
      (show q 2+(j:ℝ) ≤ ref p 2+j by linarith [hc.2.1])
    have hT := Real.log_le_log (show 0 < ref p 1+ref p 0+ref p 2+(j:ℝ) by positivity)
      (show ref p 1+ref p 0+ref p 2+(j:ℝ) ≤ q 1+q 0+q 2+j by linarith [hc.2.2])
    linarith
  have hsum := Finset.sum_le_sum (s := Finset.range k) fun j _ ↦ hstep j
  have hz := (le_abs_self (zeroLog q)).trans (N.zeroBound q hq).1
  unfold LR Rconst
  rw [logDensity_formula hw,logDensity_formula hu]
  exact Real.exp_le_exp.mpr (by linarith)

theorem Rconst_nonneg (p : Parameter) (N : Neighborhood p) : 0 ≤ Rconst p N := (Real.exp_pos _).le

theorem score_bound {p q : Parameter} (hp : p ∈ regular) (N : Neighborhood p)
    (hq : q ∈ Metric.closedBall p N.radius) (k : ℕ) (i : Fin 3) : ‖score k q i‖ ≤ B p N k :=
  (PiLp.norm_apply_le _ _).trans (norm_score_bound hp N hq k)

theorem law_ratio {u w : Parameter} (hu : u ∈ regular) (hw : w ∈ regular) :
    law w = (law u).withDensity (fun k ↦ ENNReal.ofReal (LR u w k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_eq (regular_domain hw),law_eq (regular_domain hu),withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,Measure.sum_smul_dirac_singleton,Measure.sum_smul_dirac_singleton,
    ← ENNReal.ofReal_mul (show 0 ≤ LR u w k from (Real.exp_pos _).le)]
  unfold LR mass
  rw [← Real.exp_add]
  congr 2
  ring

theorem integral_ratio {u w : Parameter} (hu : u ∈ regular) (hw : w ∈ regular) (f : ℕ → ℝ) :
    (∫ k, f k ∂law w) = ∫ k, LR u w k * f k ∂law u := by
  rw [law_ratio hu hw,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ LR u w k from (Real.exp_pos _).le),smul_eq_mul]

theorem ratio_integral_one {u w : Parameter} (hu : u ∈ regular) (hw : w ∈ regular) :
    (∫ k, LR u w k ∂law u) = 1 := by
  have h := integral_ratio hu hw (fun _ ↦ (1:ℝ))
  simpa using h.symm

noncomputable def ratioDeriv (u w : Parameter) (k : ℕ) : Parameter →L[ℝ] ℝ :=
  LR u w k • innerSL ℝ (score k w)

theorem ratio_deriv {u w : Parameter} (hw : w ∈ regular) (k : ℕ) :
    HasFDerivAt (fun q ↦ LR u q k) (ratioDeriv u w k) w :=
  ((logDensity_deriv hw k).sub_const (logDensity k u)).exp

noncomputable def weightedDeriv (u w : Parameter) (k : ℕ) (i : Fin 3) : Parameter →L[ℝ] ℝ :=
  LR u w k • (score k w i • innerSL ℝ (score k w) + (pr i).comp (hessian k w))

theorem weighted_deriv {u w : Parameter} (hw : w ∈ regular) (k : ℕ) (i : Fin 3) :
    HasFDerivAt (fun q ↦ LR u q k * score k q i) (weightedDeriv u w k i) w := by
  have h := (ratio_deriv (u := u) hw k).mul ((pr i).hasFDerivAt.comp w (score_deriv hw k))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [ratioDeriv,weightedDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem ratioDeriv_bound {p q : Parameter} (hp : p ∈ regular)
    (hq : q ∈ Metric.closedBall p ((neighborhood hp).radius)) (k : ℕ) :
    ‖ratioDeriv (ref p) q k‖ ≤ Rconst p (neighborhood hp) * (B p (neighborhood hp) k) := by
  unfold ratioDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le),innerSL_apply_norm]
  exact mul_le_mul (ratio_bound hp (neighborhood hp) hq k) (norm_score_bound hp (neighborhood hp) hq k) (norm_nonneg _) (Rconst_nonneg p (neighborhood hp))

theorem weightedDeriv_bound {p q : Parameter} (hp : p ∈ regular)
    (hq : q ∈ Metric.closedBall p ((neighborhood hp).radius)) (k : ℕ) (i : Fin 3) :
    ‖weightedDeriv (ref p) q k i‖ ≤ Rconst p (neighborhood hp)*((B p (neighborhood hp) k)^2+D p (neighborhood hp) k) := by
  have hS := score_bound hp (neighborhood hp) hq k i
  change ‖score k q i‖ ≤ B p (neighborhood hp) k at hS
  have hN := norm_score_bound hp (neighborhood hp) hq k
  have hH := norm_hessian_bound hp (neighborhood hp) hq k
  have hprod := mul_le_mul hS hN (norm_nonneg _) (B_nonneg hp (neighborhood hp) k)
  have hproj : ‖pr i‖ ≤ 1 := by
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro v
    simpa using PiLp.norm_apply_le v i
  have hc : ‖(pr i).comp (hessian k q)‖ ≤ D p (neighborhood hp) k :=
    (ContinuousLinearMap.opNorm_comp_le _ _).trans (by
      simpa using mul_le_mul hproj hH (norm_nonneg _) zero_le_one)
  have hsum : ‖score k q i • innerSL ℝ (score k q) + (pr i).comp (hessian k q)‖ ≤
      (B p (neighborhood hp) k)^2+D p (neighborhood hp) k := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    nlinarith only [hprod,hc]
  unfold weightedDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le)]
  exact mul_le_mul (ratio_bound hp (neighborhood hp) hq k) hsum (norm_nonneg _) (Rconst_nonneg p (neighborhood hp))

theorem ratioDeriv_integrable {p : Parameter} (hp : p ∈ regular) :
    Integrable (ratioDeriv (ref p) p) (law (ref p)) := by
  have h := (((B_memLp (neighborhood hp) (ref_mem hp)).integrable (by norm_num))).const_mul (Rconst p (neighborhood hp))
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ ratioDeriv_bound hp (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k)

theorem weightedDeriv_integrable {p : Parameter} (hp : p ∈ regular) (i : Fin 3) :
    Integrable (fun k ↦ weightedDeriv (ref p) p k i) (law (ref p)) := by
  have h := (((B_memLp (neighborhood hp) (ref_mem hp)).integrable_sq).add
    (D_integrable (neighborhood hp) (ref_mem hp))).const_mul (Rconst p (neighborhood hp))
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ weightedDeriv_bound hp (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k i)

theorem ratioDeriv_integral_zero {p : Parameter} (hp : p ∈ regular) :
    (∫ k, ratioDeriv (ref p) p k ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p ((neighborhood hp).radius)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ ((neighborhood hp).radius_pos)
  have hi : Integrable (LR (ref p) p) (law (ref p)) := by
    apply (integrable_const (Rconst p (neighborhood hp))).mono' Measurable.of_discrete.aestronglyMeasurable
    exact ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
      exact ratio_bound hp (neighborhood hp) (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k) (F' := fun q k ↦ ratioDeriv (ref p) q k)
    (bound := fun k ↦ Rconst p (neighborhood hp)*(B p (neighborhood hp) k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ ratioDeriv_bound hp hq k)
    ((((B_memLp (neighborhood hp) (ref_mem hp)).integrable (by norm_num))).const_mul _)
    (ae_of_all _ fun k q hq ↦ ratio_deriv ((neighborhood hp).mem q hq) k)
  have he : (fun q ↦ ∫ k, LR (ref p) q k ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with q hq
    exact ratio_integral_one (ref_mem hp) ((neighborhood hp).mem q hq)
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

theorem score_mean_coord {p : Parameter} (hp : p ∈ regular) (i : Fin 3) :
    (∫ k, score k p i ∂law p) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (ratioDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (ratioDeriv_integrable hp)] at h
  have he : (∫ k, score k p i ∂law p) = ∫ k, LR (ref p) p k * score k p i ∂law (ref p) :=
    integral_ratio (ref_mem hp) hp _
  rw [he]
  simpa [ratioDeriv,smul_apply,inner_axis] using h

theorem weightedDeriv_integral_zero {p : Parameter} (hp : p ∈ regular) (i : Fin 3) :
    (∫ k, weightedDeriv (ref p) p k i ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p ((neighborhood hp).radius)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ ((neighborhood hp).radius_pos)
  have hi : Integrable (fun k ↦ LR (ref p) p k * score k p i) (law (ref p)) := by
    have h := ((B_memLp (neighborhood hp) (ref_mem hp)).integrable (by norm_num)).const_mul (Rconst p (neighborhood hp))
    apply h.mono' Measurable.of_discrete.aestronglyMeasurable
    refine ae_of_all _ fun k ↦ ?_
    rw [norm_mul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
    exact mul_le_mul (ratio_bound hp (neighborhood hp) (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k)
      (score_bound hp (neighborhood hp) (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k i)
      (norm_nonneg _) (Rconst_nonneg p (neighborhood hp))
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k * score k q i)
    (F' := fun q k ↦ weightedDeriv (ref p) q k i)
    (bound := fun k ↦ Rconst p (neighborhood hp)*((B p (neighborhood hp) k)^2+D p (neighborhood hp) k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ weightedDeriv_bound hp hq k i)
    ((((B_memLp (neighborhood hp) (ref_mem hp)).integrable_sq).add
        (D_integrable (neighborhood hp) (ref_mem hp))).const_mul _)
    (ae_of_all _ fun k q hq ↦ weighted_deriv ((neighborhood hp).mem q hq) k i)
  have he : (fun q ↦ ∫ k, LR (ref p) q k * score k q i ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hS] with q hq
    rw [← integral_ratio (ref_mem hp) ((neighborhood hp).mem q hq),score_mean_coord ((neighborhood hp).mem q hq) i]
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem score_memLp {p : Parameter} (hp : p ∈ regular) (i : Fin 3) :
    MemLp (fun k ↦ score k p i) 2 (law p) :=
  (B_memLp (neighborhood hp) hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ score_bound hp (neighborhood hp) (Metric.mem_closedBall_self ((neighborhood hp).radius_pos).le) k i)

theorem score_projection_memLp {p : Parameter} (hp : p ∈ regular) (v : Parameter) :
    MemLp (fun k ↦ ⟪score k p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun k ↦ score k p i,fun k ↦ score k p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ regular) (v : Parameter) :
    Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring



theorem score_projection_constant {p : Parameter} (hp : p ∈ regular)
    {v : Parameter} {c : ℝ} (h : ∀ k : ℕ, ⟪score k p,v⟫_ℝ = c) : v = 0 := by
  have hr : 0 < p 0 := hp.1
  have ha : 0 < p 1 := hp.2.1
  have hb : 0 < p 2 := hr.trans hp.2.2
  let T := p 1+p 0+p 2
  let S := v 1+v 0+v 2
  have hT : 0 < T := by dsimp [T]; positivity
  have hstep (j : ℕ) : v 0/(p 0+j)+v 2/(p 2+j)-S/(T+j)=0 := by
    have he := h (j+1)
    rw [score,Finset.sum_range_succ,← add_assoc,← score,inner_add_left,h j] at he
    have he' : ⟪stepScore j p,v⟫_ℝ = 0 := by linarith
    simp only [stepScore,inner_sub_left,inner_add_left,real_inner_smul_left,axis_inner,allAxis_inner] at he'
    dsimp [T,S]
    simp only [div_eq_mul_inv]
    linarith only [he']
  have hpoly (j : ℕ) :
      v 0*(p 2+j)*(T+j)+v 2*(p 0+j)*(T+j)-S*(p 0+j)*(p 2+j)=0 := by
    have hj := hstep j
    field_simp (disch := positivity) at hj
    linear_combination hj
  let A := v 0+v 2-S
  let B := v 0*(p 2+T)+v 2*(p 0+T)-S*(p 0+p 2)
  let C := v 0*p 2*T+v 2*p 0*T-S*p 0*p 2
  have hquad (j : ℕ) : A*(j:ℝ)^2+B*j+C=0 := by
    dsimp [A,B,C]
    linear_combination hpoly j
  have h0 := hquad 0
  have h1 := hquad 1
  have h2 := hquad 2
  norm_num at h0 h1 h2
  have hA : A = 0 := by linarith
  have hB : B = 0 := by linarith
  have hC : C = 0 := h0
  have hpoly' (x : ℝ) : v 0*(p 2+x)*(T+x)+v 2*(p 0+x)*(T+x)-
      S*(p 0+x)*(p 2+x)=0 := by
    linear_combination (x^2)*hA+x*hB+hC
  have hv0 : v 0 = 0 := by
    have h := hpoly' (-p 0)
    have h' : v 0*(p 2-p 0)*(T-p 0)=0 := by convert h using 1 <;> ring
    have hn : 0 < p 2-p 0 := sub_pos.mpr hp.2.2
    have ht : 0 < T-p 0 := by dsimp [T]; linarith
    exact ((mul_eq_zero.mp h').resolve_right ht.ne' |> mul_eq_zero.mp).resolve_right hn.ne'
  have hv2 : v 2 = 0 := by
    have h := hpoly' (-p 2)
    have h' : v 2*(p 0-p 2)*(T-p 2)=0 := by convert h using 1 <;> ring
    have hn : p 0-p 2 ≠ 0 := sub_ne_zero.mpr hp.2.2.ne
    have ht : 0 < T-p 2 := by dsimp [T]; linarith
    exact ((mul_eq_zero.mp h').resolve_right ht.ne' |> mul_eq_zero.mp).resolve_right hn
  have hv1 : v 1 = 0 := by dsimp [A,S] at hA; linarith
  ext i
  fin_cases i <;> assumption

theorem information_posDef {p : Parameter} (hp : p ∈ regular) : (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score k p,v⟫_ℝ = ∫ x, ⟪score x p,v⟫_ℝ ∂law p := by
    apply he
    intro hz
    have hh := singleton (regular_domain hp) k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (exp_positive p k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp h))

theorem score_mean {p : Parameter} (hp : p ∈ regular) (v : Parameter) :
    (∫ k, ⟪score k p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three]
  rw [integral_add,integral_add,integral_mul_const,integral_mul_const,integral_mul_const,
    score_mean_coord hp 0,score_mean_coord hp 1,score_mean_coord hp 2]
  · ring
  all_goals first | exact ((score_memLp hp _).integrable (by norm_num)).mul_const _ |
    exact (((score_memLp hp _).integrable (by norm_num)).mul_const _).add
      (((score_memLp hp _).integrable (by norm_num)).mul_const _)

theorem scoreMoments {p : Parameter} (hp : p ∈ regular) :
    ScoreMoments (law p) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,score_projection_memLp hp,score_mean hp,score_variance hp⟩

theorem hessian_integrable {p : Parameter} (hp : p ∈ regular) :
    Integrable (fun k ↦ hessian k p) (law p) :=
  (D_integrable (neighborhood hp) hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ norm_hessian_bound hp (neighborhood hp)
      (Metric.mem_closedBall_self (neighborhood hp).radius_pos.le) k)

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ regular) (i j : Fin 3) :
    Integrable (fun k ↦ hessian k p (axis j) i) (law p) := by
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter (axis j))
  exact ev.integrable_comp (hessian_integrable hp)

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ regular) (i j : Fin 3) :
    (∫ k, hessian k p (axis j) i ∂law p) = -(information p i j) := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedDeriv_integrable hp i)] at h
  have he (k : ℕ) : weightedDeriv (ref p) p k i (axis j) =
      LR (ref p) p k*(score k p i*score k p j+hessian k p (axis j) i) := by
    change LR (ref p) p k * (score k p i * ⟪score k p,axis j⟫_ℝ +
      hessian k p (axis j) i) = _
    rw [inner_axis]
  simp_rw [he] at h
  have he' := integral_ratio (ref_mem hp) hp (fun k ↦ score k p i*score k p j+hessian k p (axis j) i)
  rw [← he'] at h
  have hc := covariance_eq_sub (score_memLp hp i) (score_memLp hp j)
  rw [score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero] at hc
  change information p i j = (∫ k, score k p i * score k p j ∂law p) at hc
  have hsum : (∫ k, score k p i * score k p j + hessian k p (axis j) i ∂law p) =
      (∫ k, score k p i * score k p j ∂law p) + ∫ k, hessian k p (axis j) i ∂law p :=
    integral_add ((score_memLp hp i).integrable_mul (score_memLp hp j))
      (hessian_entry_integrable hp i j)
  rw [hsum,← hc] at h
  change information p i j + (∫ k, hessian k p (axis j) i ∂law p) = 0 at h
  linarith

theorem axis_expansion (v : Parameter) : v = ∑ j : Fin 3, v j • axis j := by
  ext i
  fin_cases i <;> simp [axis,Fin.sum_univ_three]

theorem mean_hessian {p : Parameter} (hp : p ∈ regular) :
    (∫ k, hessian k p ∂law p) = -op (information p) := by
  have hi := hessian_integrable hp
  apply ContinuousLinearMap.ext
  intro v
  conv_lhs => rw [axis_expansion v]
  conv_rhs => rw [axis_expansion v]
  simp only [map_sum,map_smul]
  congr 1
  funext j
  congr 1
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter (axis j))
  change ev (∫ k, hessian k p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ k, hessian k p (axis j) i ∂law p) = _
  rw [hessian_entry_mean hp]
  rw [show ((-op (information p)) (axis j)) i = -((op (information p)) (axis j)) i by rfl]
  rw [show ((op (information p)) (axis j)) i = ((information p)*ᵥ(WithLp.ofLp (axis j))) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,axis]


theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p)) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p (neighborhood hp).radius) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away (regular_domain hp) sample (neighborhood hp).radius (neighborhood hp).radius_pos
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩) le_rfl⟩

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p (neighborhood hp).radius ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away (regular_domain hp) sample ε hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨regular_domain ((neighborhood hp).mem q hq.1),hq.2⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := Metric.closedBall p (neighborhood hp).radius)
    (slack := fun _ _ ↦ 0) (confined hp sample) (compact_separation hp sample)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 (regular_domain hp)) (by positivity))

/-- Ordered physical chart, allowing the diagonal as a candidate but not
as a regular truth. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent hp sample m hm
  have hs := scoreMoments hp
  have hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (sampleLogLikelihood sample logDensity n ω) regular (m.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      hm.tendsto_failure_isMaxOn (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun ω h h' ↦ h (h'.on_subset (fun q hq ↦ regular_domain hq))
  have h := (localLikelihood hp).efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc hmax
  exact ⟨hc,h.2⟩

theorem restrict_maximizers {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    {f : EuclideanSpace ℝ (Fin k) → Parameter} {t : EuclideanSpace ℝ (Fin k)}
    (hf : Isometry f) (hft : f t = p) {fitDomain : Set Parameter}
    (hset : regular ⊆ fitDomain)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hc : Consistent P m.estimate t)
    (hm : MaximizesInProbability sample (fun x z ↦ logDensity x (f z)) (f ⁻¹' fitDomain) m) :
    MaximizesInProbability sample (fun x z ↦ logDensity x (f z)) (f ⁻¹' regular) m := by
  let R := (neighborhood hp).radius
  have hR := (neighborhood hp).radius_pos
  have hc' := (tendstoInMeasure_iff_dist.mp hc) R hR
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hc') (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fitDomain ∧
      IsMaxOn (sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n ω)
        (f ⁻¹' fitDomain) (m.estimate n ω))} ∪ {ω | R ≤ dist (m.estimate n ω) t}) ?_).trans
    (measure_union_le _ _)
  intro ω hbad
  by_contra hgood
  simp only [mem_union,mem_setOf_eq,not_or,not_not,not_le] at hgood
  apply hbad
  have hb : f (m.estimate n ω) ∈ Metric.closedBall p R := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hgood.2.le
  exact ⟨(neighborhood hp).mem _ hb,hgood.1.2.on_subset (preimage_mono hset)⟩

theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.includeCoordinates_isometry e) p t
  have hft : f t = p := by simp [f,Held.chart]
  have ht : f t ∈ domain := by rw [hft]; exact regular_domain hp
  have hc : Consistent P m.estimate t := by
    apply Held.consistent_of_excludes sample hf ht
      (K := Metric.closedBall p (neighborhood hp).radius) ?_ ?_ m hm
    · rw [hft]
      exact confined hp sample
    · rw [hft]
      exact compact_separation hp sample
  have hmax := restrict_maximizers hp sample hf hft (fun _ h ↦ regular_domain h) m hc hm
  have h := Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    A (Held.includeCoordinates_isometry e) t m hc hmax
  simpa [A,Held.includeCoordinates_information] using h

end Asymptotics.BNBinomLocal
