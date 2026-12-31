module

public import Asymptotics.Families.GKSkewRank
public import Asymptotics.Local.OneBound

set_option linter.style.header false

/-!
# Pointwise laws for a free g-and-k skew

A held zero tail leaves an open parameter domain in the fitted coordinates.
A fitted zero tail gives one active inequality. Positive fitted tails
give the ordinary inverse-information Gaussian limit.

## Deviations

The local theorem assumes consistency. The applications below use
global consistency on the seven admissible slices.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

def law (C : Chart d) (q : V) := μ (skew C q) (par C q)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ)

def information (C : Chart d) (q : V) :=
  scoreCovariance (law C q) (fun x ↦ grad C x q)

private theorem moments (hr : Independent C) (hq : q ∈ fit C)
    (hK : K ∈ 𝓝 q) (hc : IsCompact K) (hs : K ⊆ dom C)
    {H : ℝ → V →L[ℝ] V}
    (hi : ScoreIdentities (law C q) (fun x ↦ grad C x q) H) :
    ScoreMoments (law C q) (fun x ↦ grad C x q) (information C q) ∧
      (∫ x, H x ∂law C q) = -op (information C q) := by
  let _ : IsProbabilityMeasure (law C q) := prob hq (skew C q)
  have hg := (smooth_grad hc hs).data q (mem_of_mem_nhds hK)
  have hi' (i : Fin d) : MemLp (fun x ↦ grad C x q i) 2 (law C q) :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp hg).aestronglyMeasurable)).mpr
      (hi.coord_sq i)
  have hm (i : Fin d) : (∫ x, grad C x q i ∂law C q) = 0 := by
    have h := congrArg (fun v : V ↦ v i) hi.centered
    change pr i (∫ x, grad C x q ∂law C q) = 0 at h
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
    · exact rank hr hq hK hc hs
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [information, scoreCovariance, covariance_eq_sub (hi' i) (hi' j), hm i, zero_mul, sub_zero]
    rfl

theorem local_data (hr : Independent C) (p : InteriorPoint V)
    (hs : p.domain ⊆ dom C) (hq : p.truth ∈ fit C) :
    ∃ H : ℝ → V → V →L[ℝ] V,
      Nonempty (LocalLikelihood (ν := law C p.truth) p (ell C) (grad C) H) ∧
      ScoreMoments (law C p.truth) (fun x ↦ grad C x p.truth)
        (information C p.truth) ∧
      (∫ x, H x p.truth ∂law C p.truth) = -op (information C p.truth) := by
  let q := p.truth
  obtain ⟨r, hr', hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (p.isOpen_domain.mem_nhds p.truth_mem)
  let K := Metric.closedBall q r
  have hK : K ∈ 𝓝 q := Metric.closedBall_mem_nhds _ hr'
  have hq' := mem_of_mem_nhds hK
  have hc : IsCompact K := isCompact_closedBall q r
  have hs' : K ⊆ dom C := hsub.trans hs
  have hg := smooth_grad hc hs'
  obtain ⟨H, hH, hdata, hpar, hd⟩ := hg.deriv
  obtain ⟨n, hn⟩ := (((Grow.const (1:ℝ)).add (hg.grow.norm.pow 2)).add hH.norm)
  obtain ⟨W, hw, hb⟩ := envelope hc hs' hq hq' n
  have hbound (x a) (ha : a ∈ K) : 1 + ‖grad C x a‖ ^ 2 + ‖H x a‖ ≤ R x ^ n :=
    (le_abs_self _).trans (hn x a ha)
  have hid : ScoreIdentities (law C q) (fun x ↦ grad C x q) (fun x ↦ H x q) := by
    refine dominatedScore (fun x w ↦ exp (ell C x w - ell C x q)) (grad C) H hK
      ?_ ?_ (fun a ha ↦ (hg.data a ha).measurable) (hdata q hq').measurable
      (fun a ha ↦ ratio_total hq (hs' ha)) (fun _ _ _ ↦ (exp_pos _).le)
      ?_ hd hw ?_
    · simp [q, law]
    · exact fun a ha ↦ ((log_data (hs' ha) (skew C a)).measurable.sub
        (log_data (hs' hq') (skew C q)).measurable).exp
    · exact fun x a ha ↦ ((deriv_ell x (hs' ha)).sub_const (ell C x q)).exp
    · exact fun x a ha ↦ (mul_le_mul_of_nonneg_left (hbound x a ha) (exp_pos _).le).trans
        (hb x a ha)
  refine ⟨H, ⟨⟨r, hr', hsub, fun x _ ha ↦ deriv_ell x (hs' ha), hd, hpar,
    fun a ha ↦ (hdata a ha).measurable, W, hw, ?_⟩⟩, moments hr hq hK hc hs' hid⟩
  intro x a ha
  have hh := hb x q hq'
  rw [sub_self, exp_zero, one_mul] at hh
  exact (le_add_of_nonneg_left (by positivity)).trans ((hbound x a ha).trans hh)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The first-order law in the free coordinates. At a fitted zero exponent,
the law includes the joint exact-contact indicator and its frequency. -/
def Limit (P : Measure Ω) [IsProbabilityMeasure P] (C : Chart d)
    (q : V) (estimate : ℕ → Ω → V) :=
  Consistent P estimate q ∧
    (information C q).PosDef ∧
    (C.c = 0 ∨ 0 < (par C q).2 → Efficient P estimate q (information C q)) ∧
    (C.c ≠ 0 → (par C q).2 = 0 → OneBoundLimit P estimate q C.c (information C q))

theorem limit (hr : Independent C) (hq : q ∈ fit C)
    (s : IIDSample P (law C q)) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate q) (hm : MaximizesInProbability s (ell C) (fit C) m) :
    Limit P C q m.estimate := by
  let _ : IsProbabilityMeasure (law C q) := prob hq (skew C q)
  let p : InteriorPoint V := ⟨dom C, dom_open C, q, extend hq⟩
  obtain ⟨H, ⟨loc⟩, mom, mean⟩ := local_data hr p (subset_refl _) hq
  refine ⟨hc, mom.posDef, ?_, ?_⟩
  · intro hk
    let W := {w | C.c = 0 ∨ 0 < (par C w).2}
    have ho : IsOpen W := by
      by_cases h : C.c = 0
      · simp [W, h]
      · simpa only [W, h, false_or] using isOpen_lt
          (continuous_const (y := (0:ℝ))) (par_cont C).snd
    have hu : dom C ∩ W ⊆ fit C := by
      rintro w ⟨hw, hh⟩
      refine ⟨(show par C w ∈ Ext from hw).1, ?_⟩
      rcases hh with he|he
      · have ht := (show par C q ∈ D from hq).2
        simpa only [par, he, inner_zero_left] using ht
      · exact he.le
    let t : InteriorPoint V := ⟨dom C ∩ W, (dom_open C).inter ho, q, extend hq, hk⟩
    obtain ⟨H', ⟨ht⟩, mom', mean'⟩ := local_data hr t (inter_subset_left) hq
    refine (ht.efficient (sample := s) m mom'.posDef mean' mom'.measurable_score
      mom'.square_integrable mom'.centered mom'.variance hc ?_).2
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm.tendsto_failure_isMaxOn
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_mono fun _ hbad hmax ↦
        hbad (fun _ hu' ↦ hmax (hu hu')))
  · intro hv hk
    refine loc.bound_limit mom mean s C.c hv ?_ m hc hm
    filter_upwards [(dom_open C).mem_nhds (extend hq : q ∈ dom C)] with w hw
    have hs := (show par C w ∈ Ext from hw).1
    change 0 < (par C w).1.2 ∧ 0 ≤ (par C w).2 ↔ 0 ≤ ⟪C.c, w - q⟫
    rw [and_iff_right hs, inner_sub_right]
    change 0 ≤ C.k + ⟪C.c, w⟫ ↔ _
    change C.k + ⟪C.c, q⟫ = 0 at hk
    constructor <;> intro h <;> linarith

end
end Asymptotics.GKSkew.Regular
end
