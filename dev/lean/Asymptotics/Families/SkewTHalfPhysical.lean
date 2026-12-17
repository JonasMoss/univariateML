module

public import Asymptotics.Families.SkewTHalfProjected
import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky

set_option linter.style.header false

/-! # The skew-t estimates in inward physical coordinates

The transition width is multiplied by a consistent factor to recover
reciprocal slant. The formula in compact slant coordinates assigns zero
at a hard fit. The join is measured from the true endpoint.

## Deviations

For zero slant the reciprocal uses the zero fallback. This case has
vanishing probability. Scale is reported on the logarithmic scale and
degrees of freedom through their reciprocal.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfPhysical
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (truth)
open SkewTHalfAgreement (Report)
open SkewTHalfApprox (scaled)
open SkewTHalfQuantile (c c_pos)
open SkewTHalfLaw (Vec limitLaw)
open SkewTHalfProjected (output)
open SkewTHalfReported
open SkewTHalfUnique (winner)
open SkewTHalfCone (proj)

local notation "E" => (Report × Vec) × ℝ × ℝ
local notation "F" => (ℝ × ℝ) × ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def estimates (b t : ℝ) (n : ℕ) (q : V) : F :=
  ((n * q 0, n * ((1 - |q 2|) / q 2)), scaled b t n q)

noncomputable def result (b : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) (z : (ℕ → ℝ) × Vec) : F :=
  (((z.1 0 + (winner ht z.1).1) / c b t,
    (winner ht z.1).2 * sqrt (1 + t) / (c b t * b)), proj t z.2)

noncomputable def recover (b t : ℝ) (p : E × V) : F :=
  ((p.1.1.1.2.1.1 / c b t, p.1.1.1.2.1.2 * sqrt (1 + p.2 3) /
    (c b t * max (b / 2) (p.2 1))), p.1.2)

theorem continuous_recover (hb : 0 < b) (t : ℝ) : Continuous (recover b t) := by
  have h (z : E × V) : c b t * max (b / 2) (z.2 1) ≠ 0 :=
    (mul_pos (c_pos hb t) ((half_pos hb).trans_le (le_max_left _ _))).ne'
  unfold recover
  fun_prop (disch := exact h _)

private theorem recover_eq (hb : 0 < b) (s : IIDSample P (Q b t))
    (m r : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) (h1 : b / 2 < m.estimate n ω 1)
    (h2 : 0 < m.estimate n ω 2) (h3 : 0 < 1 + m.estimate n ω 3) :
    recover b t (output s m r n ω, m.estimate n ω) = estimates b t n (m.estimate n ω) := by
  let q := m.estimate n ω
  let y := SkewTHalfLocalization.low n (SkewTHalfWin.data s n ω)
  have hc := c_pos hb t
  have hr : 0 < q 1 := (half_pos hb).trans h1
  have hs := sqrt_pos.mpr h3
  refine Prod.ext (Prod.ext ?_ ?_) rfl
  · change (n * c b t * y + n * c b t * (q 0 - y)) / c b t = n * q 0
    field_simp
    ring
  · change n * c b t * SkewTHalfProfile.width q * sqrt (1 + q 3) /
      (c b t * max (b / 2) (q 1)) = n * ((1 - |q 2|) / q 2)
    change 0 < q 2 at h2
    change 0 < sqrt (1 + q 3) at hs
    rw [max_eq_right (show b / 2 ≤ q 1 from h1.le), abs_of_pos h2, SkewTHalfProfile.width]
    field_simp

theorem translated_law [IsProbabilityMeasure P] (right : Bool) (e : ℝ)
    (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ estimates b t n (inwardParam right e (m.estimate n ω)))
      atTop (result b ht) (fun _ ↦ P) (limitLaw b t) := by
  let a := inwardEstimator right e m
  let u := inwardSample right e s
  obtain ⟨r,_,h,_⟩ := SkewTHalfProjected.translated_law right e hb ht s m hf
  have hc := translated_consistent right e hb ht s m hf
  unfold Consistent at hc
  have hd := h.continuous_comp_prodMk_of_tendstoInMeasure_const (continuous_recover hb t)
    hc (fun n ↦ (a.measurable_estimate n).aemeasurable)
  have he : (fun z ↦ recover b t (SkewTHalfProjected.result ht z, truth b t)) =
      result b ht := by
    funext z
    simp only [recover, SkewTHalfProjected.result, SkewTHalfGlobal.result, result,
      show truth b t 1 = b from rfl, show truth b t 3 = t from rfl,
      max_eq_right (half_lt_self hb).le]
  rw [he] at hd
  have hm (n : ℕ) : Measurable (estimates b t n) := by unfold estimates scaled; fun_prop
  refine tendstoInDistribution_of_tendsto_measure_dist_ge' hd
    (fun n ↦ ((hm n).comp (a.measurable_estimate n)).aemeasurable) ?_
  intro ε hε
  have hcoord (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hg : ∀ᶠ q in 𝓝 (truth b t), b / 2 < q 1 ∧ 0 < q 2 ∧ 0 < 1 + q 3 :=
    ((hcoord 1).continuousAt.eventually (lt_mem_nhds (half_lt_self hb))).and
      (((hcoord 2).continuousAt.eventually (lt_mem_nhds zero_lt_one)).and
        ((continuous_const.add (hcoord 3)).continuousAt.eventually
          (lt_mem_nhds (add_pos_of_pos_of_nonneg one_pos ht.1))))
  obtain ⟨d,hd',hball⟩ := Metric.mem_nhds_iff.mp hg
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (tendstoInMeasure_iff_dist.mp hc d hd') (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hbad
  by_contra hnear
  have hdist : dist (a.estimate n ω) (truth b t) < d := not_le.mp hnear
  obtain ⟨h1,h2,h3⟩ := hball (Metric.mem_ball.mpr hdist)
  exact hε.not_ge ((dist_eq_zero.mpr (recover_eq hb u a r n ω h1 h2 h3).symm) ▸ hbad : ε ≤ 0)

end Asymptotics.SkewTHalfPhysical
end
