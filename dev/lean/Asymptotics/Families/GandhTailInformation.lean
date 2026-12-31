module

public import Asymptotics.Families.GandhTailRank

/-!
# Information identity for the Tukey model with fixed skew

Use the likelihood ratio to the true density as the normalized density
relative to the true law. The derivative envelopes justify differentiation
of its integral twice. Full rank gives positive definite information in
median, scale and tail coordinates.

## Deviations

The information calculation uses a positive true tail. Joint
location-scale-tail fit over the entire parameter space remains unbounded.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : E} {g z : ℝ}

theorem normalized (hp : p ∈ O) (hq : q ∈ O) (g : ℝ) :
    (∫ x, exp (ell g x q - ell g x p) ∂μ g (pack p)) = 1 := by
  have pp := pack_mem hp
  have pq := pack_mem hq
  rw [change g pp (fun x ↦ exp (ell g x q - ell g x p))
      (((cont_x pq g).measurable.log.sub (cont_x pp g).measurable.log).exp),
    ← normal g pq]
  refine integral_congr_ae (ae_of_all _ fun x ↦ ?_)
  simp only [density,exp_sub,exp_ell hp,exp_ell hq]
  have h := (pos_iff _ _ _).mpr (in_range hp g x)
  field_simp

def information (g : ℝ) (p : E) :=
  scoreCovariance (μ g (pack p)) (fun x ↦ grad g x p)

theorem moments (hp : p ∈ O) (g : ℝ)
    [IsProbabilityMeasure (μ g (pack p))]
    (hd : Continuous (fun x ↦ grad g x p))
    (hi : ScoreIdentities (μ g (pack p)) (fun x ↦ grad g x p) (fun x ↦ H g x p)) :
    ScoreMoments (μ g (pack p)) (fun x ↦ grad g x p) (information g p) ∧
      (∫ x, H g x p ∂μ g (pack p)) =
        -Matrix.toEuclideanCLM (𝕜 := ℝ) (information g p) := by
  have hi' (i : Fin 3) : MemLp (fun x ↦ grad g x p i) 2 (μ g (pack p)) :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp
      hd).aestronglyMeasurable)).mpr (hi.coord_sq i)
  have hm (i : Fin 3) : (∫ x, grad g x p i ∂μ g (pack p)) = 0 := by
    have h := congrArg (fun v : E ↦ v i) hi.centered
    change pr i (∫ x, grad g x p ∂μ g (pack p)) = 0 at h
    rw [← (pr i).integral_comp_comm hi.integrable] at h
    exact h
  constructor
  · apply ScoreMoments.of_projections hd.measurable
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      exact memLp_finsetSum _ fun i _ ↦ (hi' i).mul_const (v i)
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      rw [integral_finsetSum _ (fun i _ ↦ ((hi' i).integrable (by norm_num)).mul_const (v i))]
      simp [MeasureTheory.integral_mul_const,hm]
    · exact rank hp g
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [information, scoreCovariance, covariance_eq_sub (hi' i) (hi' j),
      hm i, zero_mul, sub_zero]
    rfl

def interiorPoint (p : E) (hp : p ∈ O) : InteriorPoint E := ⟨O,open_O,p,hp⟩

theorem local_data (hp : p ∈ O) (g : ℝ) [IsProbabilityMeasure (μ g (pack p))] :
    Nonempty (LocalLikelihood (ν := μ g (pack p)) (interiorPoint p hp) (ell g) (grad g) (H g)) ∧
    ScoreMoments (μ g (pack p)) (fun x ↦ grad g x p) (information g p) ∧
    (∫ x, H g x p ∂μ g (pack p)) =
      -Matrix.toEuclideanCLM (𝕜 := ℝ) (information g p) := by
  obtain ⟨ρ,hρ,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_O.mem_nhds hp)
  have hc := isCompact_closedBall p ρ
  have h0 := Metric.mem_closedBall_self (x := p) hρ.le
  have hs := smooth_gradient hc hsub g
  obtain ⟨W,hW,hw⟩ := domination hc hsub h0 g
  have hm (q) (hq : q ∈ Metric.closedBall p ρ) : Measurable (fun x ↦ ell g x q) :=
    (cont_x (pack_mem (hsub hq)) g).measurable.log
  have hid : ScoreIdentities (μ g (pack p)) (fun x ↦ grad g x p) (fun x ↦ H g x p) := by
    refine dominatedScore (fun x q ↦ exp (ell g x q - ell g x p)) (grad g) (H g)
      (Metric.closedBall_mem_nhds p hρ) ?_ ?_ (fun _ h ↦ (hs.toMild.cont_x h).measurable)
      (hs.der.cont_x h0).measurable (fun _ h ↦ normalized hp (hsub h) g)
      (fun _ _ _ ↦ (exp_pos _).le) ?_ (fun x q h ↦ (hs.diff x q h).hasFDerivAt) hW ?_
    · simp
    · exact fun q h ↦ ((hm q h).sub (hm p h0)).exp
    · exact fun x _ h ↦ ((deriv_ell (hsub h) g x).sub_const (ell g x p)).exp
    · exact fun x q h ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans (hw x q h)
  refine ⟨⟨⟨ρ,hρ,hsub,fun x _ h ↦ deriv_ell (hsub h) g x,
    fun x q h ↦ (hs.diff x q h).hasFDerivAt,?_,fun _ h ↦ (hs.der.cont_x h).measurable,
    W,hW,?_⟩⟩,moments hp g (hs.toMild.cont_x h0) hid⟩
  · intro x
    exact hs.der.cont.comp (f := fun q : E ↦ (x,q)) (by fun_prop) (fun _ h ↦ ⟨trivial,h⟩)
  · exact fun x q h ↦ (le_add_of_nonneg_right (by positivity)).trans (hw x q h)

end
end Asymptotics.GandhTail
end
