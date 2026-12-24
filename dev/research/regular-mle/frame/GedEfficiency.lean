import frame.Power
import Mathlib.MeasureTheory.Measure.SeparableMeasure
import Asymptotics.Families.GedCuspCoordinates
import Asymptotics.Intrinsic.Crossing
import Asymptotics.Intrinsic.ScoreChart
import Asymptotics.Intrinsic.Efficiency

/-! # GED location with fixed width and shape

## Deviations
Imports the scalar coordinates and moments independently of the production limits.
The new proof retains the original consistency argument.
-/
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit
open Intrinsic
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 1)
private noncomputable def trial (p : Parameter) (t : ℝ) := density (t,p.2.1,p.2.2)

private theorem location_vc {p : Parameter} (hp : p ∈ domain) {ι : Type*} (t : ι → ℝ) :
    VCSubgraph (fun i x ↦ √(trial p (t i) x)) 2 := by
  apply AlternationBound.vc
  have closer {x a b : ℝ} (h : √(trial p a x) < √(trial p b x)) :
      (x-b)^2 < (x-a)^2 := by
    apply sq_lt_sq.mpr
    by_contra! he
    apply h.not_ge
    apply Real.sqrt_le_sqrt
    apply Real.exp_le_exp.mpr
    exact sub_le_sub_left (Real.rpow_le_rpow (div_nonneg (abs_nonneg _) hp.1.le)
      (div_le_div_of_nonneg_right he hp.1.le) hp.2.le) _
  intro a b n x hx hh
  by_contra! hn
  let i : Fin n := ⟨0,by omega⟩
  let j : Fin n := ⟨1,by omega⟩
  let k : Fin n := ⟨2,by omega⟩
  have h₀ := closer (x := x i) (a := t b) (b := t a) (by simpa [i] using hh i)
  have h₁ := closer (x := x j) (a := t a) (b := t b) (by simpa [j] using hh j)
  have h₂ := closer (x := x k) (a := t b) (b := t a) (by simpa [k] using hh k)
  rcases le_total (t a) (t b) with h|h
  · nlinarith [mul_nonneg (sub_nonneg.mpr (hx (show j < k by exact Nat.lt_succ_self 1)).le)
      (sub_nonneg.mpr h)]
  · nlinarith [mul_nonneg (sub_nonneg.mpr (hx (show i < j by exact Nat.lt_succ_self 0)).le)
      (sub_nonneg.mpr h)]

private noncomputable def shift (p : Parameter) (h : U) := trial p (p.1+h 0)

private theorem at_truth (p : Parameter) : shift p 0 = density p := by
  simp [shift,trial]

private theorem patch {p : Parameter} (hp : p ∈ domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    RootPatch volume (density p) (range (trial p)) (shift p) := by
  obtain ⟨W,hw,he⟩ := Ged.location_root_envelope hp.1 hv hv1 one_pos p.1
  refine ⟨1,W,one_pos,hw,fun _ _ ↦ ⟨_,rfl⟩,ae_of_all _ fun x ↦ ?_,?_⟩
  · have hc : Continuous (fun h : U ↦ |x-(p.1+h 0)|/p.2.1) :=
      (continuous_const.sub (continuous_const.add (PiLp.continuous_apply 2 _ 0))).abs.div_const _
    change ContinuousOn (fun h : U ↦ exp (-log (2*p.2.1*Gamma (1+1/p.2.2))-
      (|x-(p.1+h 0)|/p.2.1)^p.2.2)) _
    exact (continuous_exp.comp (continuous_const.sub ((continuous_rpow_const hp.2.le).comp hc))).continuousOn
  intro h hh
  rw [norm_coord] at hh ⊢
  exact he (h 0) hh

private theorem deriv_shift {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ x ∂(volume : Measure ℝ), HasFDerivAt
      (fun h ↦ 2*(√(shift p h x)-√(density p x)))
      (√(density p x) • (locationScore p x • (EuclideanSpace.proj 0 : U →L[ℝ] ℝ))) 0 := by
  filter_upwards [(volume : Measure ℝ).ae_ne p.1] with x hx
  let g := fun h : U ↦ p.1+h 0
  have hg : HasFDerivAt g (EuclideanSpace.proj 0 : U →L[ℝ] ℝ) 0 :=
    (EuclideanSpace.proj 0 : U →L[ℝ] ℝ).hasFDerivAt.const_add p.1
  have hl : HasDerivAt (fun t ↦ logDensity x (t,p.2.1,p.2.2)) (locationScore p x) (g 0) := by
    simpa [g] using location_score_derivative hp hx
  have hd := (hl.comp_hasFDerivAt 0 hg).exp
  have hh := (doubledRootScore (g := fun h ↦ shift p h x) (y := 0)
    (s := locationScore p x • (EuclideanSpace.proj 0 : U →L[ℝ] ℝ)) (exp_pos _) hd).1.sub_const (2*√(density p x))
  simpa only [at_truth,mul_sub] using hh

private theorem gram {p : Parameter} (hp : p ∈ domain) (hv : 1/2<p.2.2) (u v : U) :
    ⟪op (info p) u,v⟫ =
      ∫ x, pointDerivative (density p) (shift p) x u *
        pointDerivative (density p) (shift p) x v := by
  calc
    _ = (∫ x, locationScore p x ^ 2 ∂law p) * (u 0 * v 0) := by
      rw [location_information hp hv,real_inner_comm,Matrix.inner_toEuclideanCLM]
      simp [info,Matrix.mulVec,dotProduct,locationInformation]
      ring
    _ = _ := by
      unfold law Ged.law
      rw [integral_withDensity_eq_integral_toReal_smul
        (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
        ← integral_mul_const]
      apply integral_congr_ae
      filter_upwards [deriv_shift hp] with x hx
      have hd : 0 < density p x := exp_pos _
      change (ENNReal.ofReal (density p x)).toReal • _ * _ = _
      rw [ENNReal.toReal_ofReal hd.le,pointDerivative,hx.fderiv]
      change density p x * locationScore p x ^ 2 * (u 0 * v 0) =
        (√(density p x) * (locationScore p x * u 0)) * (√(density p x) * (locationScore p x * v 0))
      linear_combination -(locationScore p x ^ 2 * u 0 * v 0) * Real.sq_sqrt hd.le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 400000 in
theorem intrinsic_location_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion p) univ m) :
    Consistent P m.estimate (Held.scalar p.1) ∧
      Efficient P m.estimate (Held.scalar p.1) (info p) := by
  let := law_isProbabilityMeasure hp
  let ms : EstimatorSequence Ω ℝ := ⟨fun n w ↦ m.estimate n w 0,
    fun n ↦ (PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)⟩
  have hms : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ ms := by
    unfold MaximizesInProbability at hm ⊢
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have h := hgood.2 (show Held.scalar t∈univ from mem_univ _)
    change sampleLogLikelihood sample (criterion p) n w (Held.scalar t) ≤
      sampleLogLikelihood sample (criterion p) n w (m.estimate n w) at h
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w t ≤
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (ms.estimate n w)
    exact h
  have hc0 := location_consistent hp sample ms hms
  have hc : Consistent P m.estimate (Held.scalar p.1) := by
    rw [Consistent,tendstoInMeasure_iff_dist] at hc0 ⊢
    intro ε hε
    refine (hc0 ε hε).congr ?_
    intro n
    apply congrArg P
    ext w
    simp only [dist_eq_norm,norm_coord]
    rfl
  let : Fact ((2 : ENNReal) ≠ ⊤) := ⟨by norm_num⟩
  refine ⟨hc,(patch hp hv hv1).efficient (m := m.estimate) (θ := Held.scalar p.1)
    (ν := law p) (P := P) (I := info p) (at_truth p)
    ((deriv_shift hp).mono fun _ h ↦ h.differentiableAt) ?_ (gram hp hv) rfl ?_ sample
    ⟨1,one_pos,2,location_vc hp (fun h : Metric.closedBall (0 : U) 1 ↦ p.1+h.val 0)⟩ hc ?_
    (fun n ↦ (m.measurable_estimate n).aemeasurable)⟩
  · intro v h
    have he := gram hp hv v v
    have hz : (∫ x, pointDerivative (density p) (shift p) x v *
        pointDerivative (density p) (shift p) x v) = 0 :=
      integral_eq_zero_of_ae (h.mono fun x hx ↦ by simp [hx])
    rw [hz,real_inner_comm,
      Matrix.inner_toEuclideanCLM] at he
    have hi := (locationInformation_pos hp hv).ne'
    simp [info,Matrix.mulVec,dotProduct,hi] at he
    exact norm_eq_zero.mp (by rw [norm_coord,he,abs_zero])
  · rintro _ ⟨t,rfl⟩
    have h := integral_density (p := (t,p.2.1,p.2.2)) hp
    exact ⟨measurable_density _,Integrable.of_integral_ne_zero (h.trans_ne one_ne_zero),
      fun _ ↦ (exp_pos _).le,h⟩
  intro a η ha hη
  unfold MaximizesInProbability at hm
  have hprob := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp hm
  rw [ENNReal.toReal_zero] at hprob
  filter_upwards [hprob.eventually (gt_mem_nhds hη)] with n hn
  refine lt_of_le_of_lt (measureReal_mono ?_) hn
  intro w hbad hgood
  apply hbad
  have ht : p.1+(m.estimate n w-Held.scalar p.1) 0 = m.estimate n w 0 := by
    simp [Held.scalar]
  unfold shift
  rw [ht]
  refine ⟨⟨_,rfl⟩,fun _ _ ↦ ⟨exp_pos _,exp_pos _⟩,?_⟩
  rintro _ ⟨t,rfl⟩ _
  have he := hgood.2 (show Held.scalar t ∈ univ from mem_univ _)
  apply le_add_of_le_of_nonneg _ ha.le
  simp only [gain,trial,density,Ged.density,Real.log_exp,Finset.sum_sub_distrib]
  exact sub_le_sub he (le_refl _)
#print axioms intrinsic_location_mle_limit
end Asymptotics.GedSubunit
