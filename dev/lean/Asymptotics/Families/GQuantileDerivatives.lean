module

public import Asymptotics.Families.GQuantileTransport
public import Asymptotics.Basic.DominatedScore
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ContDiff.Operations
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

/-!
# Scores for Gaussian-quantile location-scale models

The standardized log density determines both score coordinates. Degeneracy
of a linear combination of the two would imply an impossible identity for
the derivative of the standardized log density.

## Deviations

A deterministic envelope on a neighborhood of the truth is needed by the
score identity and local likelihood theorems.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real Matrix RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GQuantileTransport
open scoped Matrix

namespace Asymptotics.GQuantileDerivatives

noncomputable section

def y (x : ℝ) (p : V) := (x - p 0) / p 1

def gradient (f : ℝ → ℝ) (x : ℝ) (p : V) : V :=
  !₂[-deriv f (y x p) / p 1, -(1 + y x p * deriv f (y x p)) / p 1]

def curvature (f : ℝ → ℝ) (x : ℝ) (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  let z := y x p
  let a := deriv f z
  let b := deriv (deriv f) z
  let r := (p 1) ^ 2
  !![b / r, (a + z*b) / r; (a + z*b) / r, (1 + 2*z*a + z^2*b) / r]

def H (f : ℝ → ℝ) (x : ℝ) (p : V) : V →L[ℝ] V :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (curvature f x p)

private abbrev pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

private theorem H_apply (f : ℝ → ℝ) (x : ℝ) (p v : V) (i : Fin 2) :
    H f x p v i = curvature f x p i 0 * v 0 + curvature f x p i 1 * v 1 := by
  rw [H, show (toEuclideanCLM (𝕜 := ℝ) (curvature f x p) v) i =
    (curvature f x p *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two]

variable {s : UnivariateML.GQuantile.Shape} {k : ℝ} {f : ℝ → ℝ} {p : V}

theorem deriv_log (hf : Differentiable ℝ f) (x : ℝ) (hp : p ∈ D) :
    HasFDerivAt (L f x) (innerSL ℝ (gradient f x p)) p := by
  have hs : 0 < p 1 := hp
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have hi := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p h1
  have hy := ((hasFDerivAt_const x p).sub h0).mul hi
  have hd := ((hf (y x p)).hasDerivAt.comp_hasFDerivAt p hy).sub (h1.log hs.ne')
  refine hd.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [gradient, y, PiLp.inner_apply, Fin.sum_univ_two]
  field_simp
  ring

theorem deriv_gradient (hd : Differentiable ℝ (deriv f))
    (x : ℝ) (hp : p ∈ D) :
    HasFDerivAt (gradient f x) (H f x p) p := by
  have hs : 0 < p 1 := hp
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have hi := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p h1
  have hy := ((hasFDerivAt_const x p).sub h0).mul hi
  have ha := (hd (y x p)).hasDerivAt.comp_hasFDerivAt p hy
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (ha.neg.mul hi).congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = H f x p v 0
    simp [H_apply, curvature, y]
    field_simp
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (((hy.mul ha).const_add 1).neg.mul hi).congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = H f x p v 1
    simp [H_apply, curvature, y]
    field_simp
    ring

theorem smooth (h : Transport s k)
    (hB : ContDiff ℝ 2 s.B) (hL : ContDiff ℝ 2 s.L)
    (hD : ContDiff ℝ 2 s.D) (hP : ContDiff ℝ 2 s.P) :
    ContDiff ℝ 2 (base s k) := by
  have hi := UnivariateML.GQuantile.strict h.reg h.derivB h.derivL 0 zero_lt_one h.nonneg
  let e := (hi.orderIsoOfSurjective _ h.onto).toHomeomorph
  have hf : ContDiff ℝ 2 (e : ℝ → ℝ) := by
    change ContDiff ℝ 2 (UnivariateML.GQuantile.forward s 0 1 k)
    unfold UnivariateML.GQuantile.forward
    fun_prop
  have hs := e.contDiff_symm_deriv
    (fun z ↦ (h.reg.positive zero_lt_one h.nonneg z).ne')
    (fun z ↦ UnivariateML.GQuantile.derivative 0 1 k z (h.derivB z) (h.derivL z)) hf
  have hj : ContDiff ℝ 2 (UnivariateML.GQuantile.jac s 1 k) := by
    unfold UnivariateML.GQuantile.jac
    fun_prop
  have hg : ContDiff ℝ 2 (UnivariateML.GQuantile.score s 1 k) :=
    (show ContDiff ℝ 2 (fun z : ℝ ↦ -(z^2)/2) by fun_prop).sub
      (hj.log (fun z ↦ (h.reg.positive zero_lt_one h.nonneg z).ne'))
  have he : base s k = UnivariateML.GQuantile.score s 1 k ∘ e.symm := by
    funext x
    obtain ⟨z,rfl⟩ := h.onto x
    change base s k _ = UnivariateML.GQuantile.score s 1 k (e.symm (e z))
    rw [h.base_eq, e.symm_apply_apply]
  rw [he]
  exact hg.comp hs

theorem gradient_cont (hd : Continuous (deriv f)) (p : V) :
    Continuous (fun x ↦ gradient f x p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · change Continuous (fun x ↦ -deriv f (y x p) / p 1)
    unfold y
    fun_prop
  · change Continuous (fun x ↦ -(1 + y x p * deriv f (y x p)) / p 1)
    unfold y
    fun_prop

theorem H_cont (hd : Continuous (deriv f)) (hd' : Continuous (deriv (deriv f))) :
    ContinuousOn (fun z : ℝ × V ↦ H f z.1 z.2) (univ ×ˢ D) := by
  have hOp : Continuous (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2) :
      Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (k : Fin 2) : Continuous (fun z : ℝ × V ↦ z.2 k) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) k).comp continuous_snd
  have hn (z : ℝ × V) (hz : z ∈ univ ×ˢ D) : z.2 1 ≠ 0 :=
    (show 0 < z.2 1 from hz.2).ne'
  have hy : ContinuousOn (fun z : ℝ × V ↦ y z.1 z.2) (univ ×ˢ D) :=
    (continuous_fst.sub (hc 0)).continuousOn.div (hc 1).continuousOn hn
  have h1 := hd.comp_continuousOn hy
  have h2 := hd'.comp_continuousOn hy
  have hs := ((hc 1).pow 2).continuousOn (s := univ ×ˢ D)
  have hs' (z : ℝ × V) (hz : z ∈ univ ×ˢ D) := pow_ne_zero 2 (hn z hz)
  have h00 := h2.div hs hs'
  have h01 := (h1.add (hy.mul h2)).div hs hs'
  have h11 := (((continuousOn_const (c := (1 : ℝ))).add (((hy.const_mul 2).mul h1))).add
    ((hy.pow 2).mul h2)).div hs hs'
  fin_cases i <;> fin_cases j
  · exact h00
  · exact h01
  · exact h01
  · exact h11

def FullSupport (ν : Measure ℝ) : Prop :=
  ∀ g : ℝ → ℝ, Continuous g → (∀ᵐ x ∂ν, g x = 0) → g = (fun _ ↦ 0)

theorem full_support (ht : Transport s k) (hp : p ∈ D) : FullSupport (law s k p) := by
  intro g hg hz
  have he : (fun z ↦ g (tform s k p z)) =ᵐ[volume] (fun _ ↦ 0) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq
      (ae_of_ae_map (ht.cont p).measurable.aemeasurable hz)
  have hal := Measure.eq_of_ae_eq he (hg.comp (ht.cont p)) continuous_const
  funext x
  obtain ⟨z,rfl⟩ := ht.surj hp x
  exact congrFun hal z

variable {ν : Measure ℝ}

theorem gradient_rank {C r : ℝ} (hsup : FullSupport ν)
    (hb : Tail f C r) (hf : Differentiable ℝ f) (hd : Continuous (deriv f))
    (hp : p ∈ D) (v : V)
    (hz : ∀ᵐ x ∂ν, ⟪gradient f x p, v⟫ = 0) : v = 0 := by
  have hs : 0 < p 1 := hp
  have hal := hsup (fun x ↦ ⟪gradient f x p, v⟫)
    ((gradient_cont hd p).inner continuous_const) hz
  have hr (u : ℝ) : (v 0 + u * v 1) * deriv f u + v 1 = 0 := by
    have he := congrFun hal (p 0 + u*p 1)
    have hy : y (p 0 + u*p 1) p = u := by unfold y; field_simp; ring
    simp [gradient, hy, PiLp.inner_apply, Fin.sum_univ_two] at he
    field_simp at he
    linarith
  have hv : v 1 = 0 := by
    by_contra hne
    have h := hr (-(v 0) / v 1)
    rw [div_mul_cancel₀ _ hne, add_neg_cancel, zero_mul, zero_add] at h
    exact hne h
  have hu : v 0 = 0 := by
    by_contra hne
    have hder (u : ℝ) : deriv f u = 0 := by
      have h := hr u
      rw [hv, mul_zero, add_zero, add_zero] at h
      exact (mul_eq_zero.mp h).resolve_left hne
    let z := exp ((C - f 0 + 1) / r)
    have hx := hb.decay z (exp_pos _).ne'
    have hr0 := zero_lt_one.trans hb.order
    rw [abs_of_pos (exp_pos _), is_const_of_deriv_eq_zero hf hder z 0] at hx
    rw [log_exp, mul_div_cancel₀ _ hr0.ne'] at hx
    linarith
  ext i
  fin_cases i
  · exact hu
  · exact hv

def information (f : ℝ → ℝ) (ν : Measure ℝ) (p : V) :=
  scoreCovariance ν (fun x ↦ gradient f x p)

theorem moments {C r : ℝ} (hsup : FullSupport ν)
    (hb : Tail f C r) (hf : Differentiable ℝ f) (hd : Continuous (deriv f))
    (hp : p ∈ D) [IsProbabilityMeasure ν]
    (hi : ScoreIdentities ν (fun x ↦ gradient f x p) (fun x ↦ H f x p)) :
    ScoreMoments ν (fun x ↦ gradient f x p) (information f ν p) ∧
      (∫ x, H f x p ∂ν) =
        -Matrix.toEuclideanCLM (𝕜 := ℝ) (information f ν p) := by
  have hi' (i : Fin 2) : MemLp (fun x ↦ gradient f x p i) 2 ν :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp
      (gradient_cont hd p)).aestronglyMeasurable)).mpr (hi.coord_sq i)
  have hm (i : Fin 2) : (∫ x, gradient f x p i ∂ν) = 0 := by
    have h := congrArg (fun v : V ↦ v i) hi.centered
    change pr i (∫ x, gradient f x p ∂ν) = 0 at h
    rw [← (pr i).integral_comp_comm hi.integrable] at h
    exact h
  constructor
  · apply ScoreMoments.of_projections (gradient_cont hd p).measurable
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      exact memLp_finsetSum _ fun i _ ↦ (hi' i).mul_const (v i)
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      rw [integral_finsetSum _ (fun i _ ↦ ((hi' i).integrable (by norm_num)).mul_const (v i))]
      simp [MeasureTheory.integral_mul_const,hm]
    · exact gradient_rank hsup hb hf hd hp
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [information, scoreCovariance, covariance_eq_sub (hi' i) (hi' j),
      hm i, zero_mul, sub_zero]
    rfl

/-- A deterministic scalar bound for the local likelihood derivatives.
The two terms are the Hessian norm and the likelihood ratio times the
integrand used to justify differentiation of the normalizing integral. -/
def Dominated (ν : Measure ℝ) (f : ℝ → ℝ) (p : V) : Prop :=
  ∃ ρ > 0, Metric.closedBall p ρ ⊆ D ∧
    ∃ W : ℝ → ℝ, Integrable W ν ∧
      ∀ x q, q ∈ Metric.closedBall p ρ →
        ‖H f x q‖ + exp (L f x q - L f x p) *
          (1 + ‖gradient f x q‖ ^ 2 + ‖H f x q‖) ≤ W x

def interior (p : V) (hp : p ∈ D) : InteriorPoint V :=
  ⟨D, isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1), p, hp⟩

theorem local_data [IsProbabilityMeasure ν] {C r : ℝ}
    (hsup : FullSupport ν) (hp : p ∈ D) (hl : Law f p ν) (hf : ContDiff ℝ 2 f)
    (hd : Tail f C r) (he : Dominated ν f p) :
    Nonempty (LocalLikelihood (ν := ν) (interior p hp) (L f) (gradient f) (H f)) ∧
    ScoreMoments ν (fun x ↦ gradient f x p) (information f ν p) ∧
    (∫ x, H f x p ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (information f ν p) := by
  have hratio := hl.normalized
  have h1 := hf.differentiable (by norm_num)
  have hf' : ContDiff ℝ 1 (deriv f) := hf.deriv'
  have h2 := hf'.differentiable (by norm_num)
  have hf'' : ContDiff ℝ 0 (deriv (deriv f)) := hf'.deriv'
  have hH (q : V) (hq : q ∈ D) : Measurable (fun x ↦ H f x q) := by
    have h := (H_cont hf'.continuous hf''.continuous).comp
      (f := fun x : ℝ ↦ (x,q)) (s := univ) (by fun_prop)
      (fun _ _ ↦ ⟨mem_univ _, hq⟩)
    exact (continuousOn_univ.mp h).measurable
  obtain ⟨ρ,hρ,hsub,W,hW,hw⟩ := he
  have hid : ScoreIdentities ν (fun x ↦ gradient f x p) (fun x ↦ H f x p) := by
    refine dominatedScore (fun x q ↦ exp (L f x q - L f x p)) (gradient f) (H f)
      (Metric.closedBall_mem_nhds p hρ) ?_ ?_ (fun q _ ↦
        (gradient_cont hf'.continuous q).measurable)
      (hH p hp) (fun q hq ↦ hratio _ (hsub hq)) (fun _ _ _ ↦ (exp_pos _).le)
      ?_ (fun x _ hq ↦ deriv_gradient h2 x (hsub hq)) hW ?_
    · simp
    · exact fun q _ ↦ ((hd.meas q).sub (hd.meas p)).exp
    · intro x q hq
      exact ((deriv_log h1 x (hsub hq)).sub_const (L f x p)).exp
    · exact fun x q hq ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans (hw x q hq)
  obtain ⟨mom,mean⟩ := moments hsup hd h1 hf'.continuous hp hid
  let loc : LocalLikelihood (ν := ν) (interior p hp) (L f) (gradient f) (H f) := by
    refine ⟨ρ,hρ,hsub,fun x _ h ↦ deriv_log h1 x (hsub h),
      fun x _ h ↦ deriv_gradient h2 x (hsub h),?_,fun q h ↦ hH q (hsub h),W,hW,?_⟩
    · intro x
      exact (H_cont hf'.continuous hf''.continuous).comp
        (f := fun q : V ↦ (x,q)) (by fun_prop) (fun _ hq ↦ ⟨mem_univ _, hsub hq⟩)
    · exact fun x q hq ↦ (le_add_of_nonneg_right (by positivity)).trans (hw x q hq)
  exact ⟨⟨loc⟩,mom,mean⟩

/-- Under a local domination bound, the Gaussian limit has covariance
equal to the inverse of the actual score covariance at the truth. -/
theorem efficient {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B C r : ℝ} (ht : Transport s k)
    (hb : ∀ z, |UnivariateML.GQuantile.score s 1 k z| ≤ A + B * z ^ 2)
    (hF : f = base s k) (hf : ContDiff ℝ 2 f) (hd : Tail f C r)
    (hp : p ∈ D) (he : Dominated (law s k p) f p)
    (sample : IIDSample P (law s k p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L f) D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information f (law s k p) p) := by
  let := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hc : Consistent P m.estimate p := by
    subst f
    exact ht.consistent hp hb hd sample m hm
  subst f
  have hl := ht.calibrated hp hb hd
  obtain ⟨⟨loc⟩,mom,mean⟩ := local_data (full_support ht hp) hp hl hf hd he
  exact ⟨hc,(loc.efficient (sample := sample) m mom.posDef mean mom.measurable_score
    mom.square_integrable mom.centered mom.variance hc hm.tendsto_failure_isMaxOn).2⟩

end
end Asymptotics.GQuantileDerivatives
end
