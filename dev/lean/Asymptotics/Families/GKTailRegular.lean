module

public import Asymptotics.Families.GKTailRank
public import Asymptotics.Local.OneBound

set_option linter.style.header false

/-!
# Regular and projected limits for affine g-and-k fits

The density envelope justifies both differentiations of the normalizer.
The CDF rank argument gives positive definite score covariance. At zero
tail the single active constraint projects the same Gaussian score.

## Deviations

The local results take consistency as input. The applications to the
three fitted hold patterns obtain it from global likelihood separation.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}


local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ)

def information (C : Chart d) (g : ℝ) (q : V) :=
  scoreCovariance (μ g (par C q)) (fun x ↦ grad C g x q)

private theorem moments (hr : Independent C) (hq : q ∈ fit C)
    (hK : K ∈ 𝓝 q) (hc : IsCompact K) (hs : K ⊆ dom C)
    {H : ℝ → V →L[ℝ] V}
    (hi : ScoreIdentities (μ g (par C q)) (fun x ↦ grad C g x q) H) :
    ScoreMoments (μ g (par C q)) (fun x ↦ grad C g x q) (information C g q) ∧
      (∫ x, H x ∂μ g (par C q)) = -op (information C g q) := by
  let _ := prob hq g
  have hg := (smooth_grad hc hs g).data q (mem_of_mem_nhds hK)
  have hi' (i : Fin d) : MemLp (fun x ↦ grad C g x q i) 2 (μ g (par C q)) :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp hg).aestronglyMeasurable)).mpr
      (hi.coord_sq i)
  have hm (i : Fin d) : (∫ x, grad C g x q i ∂μ g (par C q)) = 0 := by
    have h := congrArg (fun v : V ↦ v i) hi.centered
    change pr i (∫ x, grad C g x q ∂μ g (par C q)) = 0 at h
    rw [← (pr i).integral_comp_comm hi.integrable] at h
    exact h
  constructor
  · apply ScoreMoments.of_projections hg.measurable
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      exact memLp_finsetSum _ fun i _ ↦ (hi' i).mul_const (v i)
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      rw [integral_finsetSum _ (fun i _ ↦ ((hi' i).integrable (by norm_num)).mul_const (v i))]
      simp [MeasureTheory.integral_mul_const, hm]
    · exact rank hr hq hK hc hs g
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [information, scoreCovariance, covariance_eq_sub (hi' i) (hi' j), hm i, zero_mul, sub_zero]
    rfl

theorem local_data (hr : Independent C) (g : ℝ) (p : InteriorPoint V)
    (hs : p.domain ⊆ dom C) (hq : p.truth ∈ fit C) :
    ∃ H : ℝ → V → V →L[ℝ] V,
      Nonempty (LocalLikelihood (ν := μ g (par C p.truth)) p (ell C g) (grad C g) H) ∧
      ScoreMoments (μ g (par C p.truth)) (fun x ↦ grad C g x p.truth)
        (information C g p.truth) ∧
      (∫ x, H x p.truth ∂μ g (par C p.truth)) = -op (information C g p.truth) := by
  let q := p.truth
  obtain ⟨r, hr', hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (p.isOpen_domain.mem_nhds p.truth_mem)
  let K := Metric.closedBall q r
  have hK : K ∈ 𝓝 q := Metric.closedBall_mem_nhds _ hr'
  have hq' := mem_of_mem_nhds hK
  have hc : IsCompact K := isCompact_closedBall q r
  have hs' : K ⊆ dom C := hsub.trans hs
  have hg := smooth_grad hc hs' g
  obtain ⟨H, hH, hdata, hpar, hd⟩ := hg.deriv
  obtain ⟨n, hn⟩ := (((Grow.const (1:ℝ)).add (hg.grow.norm.pow 2)).add hH.norm)
  obtain ⟨W, hw, hb⟩ := envelope hc hs' g hq hq' n
  have hbound (x a) (ha : a ∈ K) : 1 + ‖grad C g x a‖ ^ 2 + ‖H x a‖ ≤ R x ^ n :=
    (le_abs_self _).trans (hn x a ha)
  have hid : ScoreIdentities (μ g (par C q)) (fun x ↦ grad C g x q) (fun x ↦ H x q) := by
    refine dominatedScore (fun x w ↦ exp (ell C g x w - ell C g x q)) (grad C g) H hK
      ?_ ?_ (fun a ha ↦ (hg.data a ha).measurable) (hdata q hq').measurable
      (fun a ha ↦ ratio_total hq (hs' ha) g) (fun _ _ _ ↦ (exp_pos _).le)
      ?_ hd hw ?_
    · simp [q]
    · exact fun a ha ↦ ((log_data (hs' ha) g).measurable.sub
        (log_data (hs' hq') g).measurable).exp
    · exact fun x a ha ↦ ((deriv_ell g x (hs' ha)).sub_const (ell C g x q)).exp
    · exact fun x a ha ↦ (mul_le_mul_of_nonneg_left (hbound x a ha) (exp_pos _).le).trans
        (hb x a ha)
  refine ⟨H, ⟨⟨r, hr', hsub, fun x _ ha ↦ deriv_ell g x (hs' ha), hd, hpar,
    fun a ha ↦ (hdata a ha).measurable, W, hw, ?_⟩⟩, moments hr hq hK hc hs' hid⟩
  intro x a ha
  have hh := hb x q hq'
  rw [sub_self, exp_zero, one_mul] at hh
  exact (le_add_of_nonneg_left (by positivity)).trans ((hbound x a ha).trans hh)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The first-order law in the free coordinates. At a zero exponent,
the law includes the joint exact-contact indicator and its frequency. -/
def Limit (P : Measure Ω) [IsProbabilityMeasure P] (C : Chart d) (g : ℝ)
    (q : V) (estimate : ℕ → Ω → V) :=
  Consistent P estimate q ∧
    (information C g q).PosDef ∧
    (0 < (par C q).2 → Efficient P estimate q (information C g q)) ∧
    ((par C q).2 = 0 → OneBoundLimit P estimate q C.c (information C g q))

theorem limit (hr : Independent C) (hv : C.c ≠ 0) (hq : q ∈ fit C)
    (s : IIDSample P (μ g (par C q))) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate q) (hm : MaximizesInProbability s (ell C g) (fit C) m) :
    Limit P C g q m.estimate := by
  let _ := prob hq g
  let p : InteriorPoint V := ⟨dom C, dom_open C, q, extend hq⟩
  obtain ⟨H, ⟨loc⟩, mom, mean⟩ := local_data hr g p (subset_refl _) hq
  refine ⟨hc, mom.posDef, ?_, ?_⟩
  · intro hk
    let U := dom C ∩ {w | 0 < (par C w).2}
    have hu : U ⊆ fit C := fun w h ↦ ⟨(show par C w ∈ Ext from h.1).1, h.2.le⟩
    let t : InteriorPoint V :=
      ⟨U, (dom_open C).inter (isOpen_lt continuous_const (par_cont C).snd), q, extend hq, hk⟩
    obtain ⟨H', ⟨ht⟩, mom', mean'⟩ := local_data hr g t (inter_subset_left) hq
    refine (ht.efficient (sample := s) m mom'.posDef mean' mom'.measurable_score
      mom'.square_integrable mom'.centered mom'.variance hc ?_).2
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm.tendsto_failure_isMaxOn
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_mono fun _ hbad hmax ↦
        hbad (fun _ hu' ↦ hmax (hu hu')))
  · intro hk
    refine loc.bound_limit mom mean s C.c hv ?_ m hc hm
    filter_upwards [(dom_open C).mem_nhds (extend hq : q ∈ dom C)] with w hw
    have hs := (show par C w ∈ Ext from hw).1
    change 0 < (par C w).1.2 ∧ 0 ≤ (par C w).2 ↔ 0 ≤ ⟪C.c, w - q⟫
    rw [and_iff_right hs, inner_sub_right, show ⟪C.c, q⟫ = 0 from hk, sub_zero]
    rfl

end
end Asymptotics.GKTail.Regular
end
