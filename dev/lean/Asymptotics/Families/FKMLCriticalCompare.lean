module

public import Asymptotics.Families.FKMLCriticalJoint
public import Asymptotics.Families.FKMLMixedOptimizer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint comparison for the regular–critical FKML experiment

## Deviations
Issue #142. The relative comparison is an explicit hypothesis. The
finite criterion combines the exact compensated pole with a quadratic
central block. The actual likelihood must still supply this comparison
in the chosen coordinates. A fixed endpoint uses a different comparison.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1 : ℝ) (1/2)) (b : Free)

def project :=
  Face.argmax (cone_closed (1/2) r b) (cone_zero (1/2) r b)
    (matrixInformation (moments_closed (by constructor <;> norm_num :
      (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef)

theorem project_continuous : Continuous (project hr b) :=
  (argmax_lipschitz (cone_closed _ _ b) (cone_convex _ _ b) (cone_zero _ _ b)
    (matrixInformation (moments_closed (by constructor <;> norm_num :
      (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef)).continuous

def cost (r : ℝ) := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info (1/2) r))

theorem project_growth_bound :
    ∃ c > (0:ℝ), ∀ z x : V, x ∈ cone (1/2) r b →
      c * ‖x - project hr b z‖ ^ 2 ≤ cost r z x - cost r z (project hr b z) := by
  let H := matrixInformation (moments_closed (by constructor <;> norm_num :
    (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef
  refine ⟨H.curvature / 2, half_pos H.positive, ?_⟩
  intro z x hx
  obtain ⟨hy, hm⟩ := argmax_spec (cone_closed _ _ b) (cone_zero _ _ b) H z
  exact growth (cone_convex _ _ b) H hy hx hm

/-- Both fitted coordinates may be unbounded before comparison. -/
def Comparison (z : ℕ → Ω → ℝ) (X : ℕ → Ω → V) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
    let g := reference (leftGaps s (1/2) r) i.1 i.2
    let Z := normalizedScore s (score (1/2) r) i.1 i.2
    let y := project hr b Z
    let x := X i.1 i.2
    let t := z i.1 i.2
    allowed (leftGaps s (1/2) r) i.1 i.2 t ∧ x ∈ cone (1/2) r b ∧
      g ^ 2 / 2 - gain (leftGaps s (1/2) r) i.1 i.2 t + (cost r Z x - cost r Z y)
        ≤ ε * (1 + |t - g| + ‖x - y‖ ^ 2)

private theorem absorb {δ c : ℝ} (hδ : 0 < δ) (hc : 0 < c) :
    ∃ ε > (0:ℝ), ∀ d a L B : ℝ, 0 ≤ a → c * a ^ 2 ≤ B →
      L + B ≤ ε * (1 + d + a ^ 2) →
      (δ ≤ d → δ / 4 * d - ε ≤ L) → (d < δ → -ε ≤ L) →
      d < δ ∧ a < δ := by
  let ε := min (c/2) (min (δ/8) (min (δ^2/32) (c*δ^2/(4+2*δ))))
  have he : 0 < ε := by unfold ε; positivity
  have hec : ε ≤ c/2 := min_le_left _ _
  have h1 : ε ≤ δ/8 := (min_le_right _ _).trans (min_le_left _ _)
  have h2 : ε ≤ δ^2/32 := (min_le_right _ _).trans
    ((min_le_right _ _).trans (min_le_left _ _))
  have h3 : ε * (4+2*δ) ≤ c*δ^2 := (le_div_iff₀ (by positivity)).mp
    ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _)))
  refine ⟨ε, he, ?_⟩
  intro d a L B _ha hb hu hfar hnear
  have h4 := mul_le_mul_of_nonneg_right hec (sq_nonneg a)
  have hd : d < δ := by
    by_contra! h
    linarith only [hfar h, hu, hb, h2, h4, mul_nonneg hc.le (sq_nonneg a),
      mul_le_mul_of_nonneg_right h1 (hδ.le.trans h), mul_le_mul_of_nonneg_left h hδ.le,
      sq_pos_of_pos hδ]
  refine ⟨hd, ?_⟩
  by_contra! h
  linarith only [hnear hd, hu, hb, h3, h4, mul_lt_mul_of_pos_left hd he,
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hδ.le h 2) hc.le]

/-- One comparison gives both rates and the joint projected limit. -/
theorem comparison_limit {z : ℕ → Ω → ℝ} {X : ℕ → Ω → V}
    (hz : ∀ n, AEMeasurable (z n) P) (hX : ∀ n, AEMeasurable (X n) P)
    (h : Comparison s hr b z X) :
    TendstoInDistribution (fun n w ↦ (z n w, X n w))
      atTop (fun p : ℝ × V ↦ (p.1, project hr b p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) r))) := by
  have hj := (joint_score s hr).continuous_comp
    (continuous_fst.prodMk ((project_continuous hr b).comp continuous_snd))
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦ (hz n).prodMk (hX n)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  let S := leftGaps s (1/2) r
  let Z := normalizedScore s (score (1/2) r)
  suffices ∀ᶠ i in highProbability P,
      |z i.1 i.2 - reference S i.1 i.2| < δ ∧
      ‖X i.1 i.2 - project hr b (Z i.1 i.2)‖ < δ by
    simpa only [S, Z, Function.comp_apply, sub_zero, Prod.norm_def, Prod.fst_sub,
      Prod.snd_sub, norm_eq_abs, ← max_lt_iff, not_lt] using highProbability_iff.mp this
  obtain ⟨c, hc, hcost⟩ := project_growth_bound hr b
  obtain ⟨ε, hε, ha⟩ := absorb hδ hc
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit S hr'))
  intro R hR
  filter_upwards [h ε hε, global_loss S hr' hδ hε,
    window S hr' (show 0 < R + δ by positivity) hε] with i hi hl hw hg
  let g := reference S i.1 i.2
  let t := z i.1 i.2
  change |g| ≤ R at hg
  refine ha _ _ (g ^ 2 / 2 - gain S i.1 i.2 t) _ (norm_nonneg _)
    (hcost (Z i.1 i.2) _ hi.2.1) hi.2.2 ?_ ?_
  · intro hd
    linarith only [hl.2.2 t hi.1 hd, (abs_lt.mp hl.2.1).2]
  intro hd
  have hb : |t| ≤ R + δ := by
    have h' := abs_add_le (t - g) g
    rw [sub_add_cancel] at h'
    linarith
  linarith only [(abs_lt.mp (hw t hb).2).2, sq_nonneg (t - g)]

/-- For the separated experiment the maximizer satisfies the comparison
directly. Here the critical displacement is freely movable. -/
theorem oracle_comparison :
    Comparison s hr b (oracle (leftGaps s (1/2) r) ⟨hr.1, by linarith [hr.2]⟩)
      (fun n w ↦ project hr b (normalizedScore s (score (1/2) r) n w)) := by
  intro ε hε
  let S := leftGaps s (1/2) r
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  filter_upwards [oracle_max S hr', global_loss S hr' one_pos hε] with i hi hg
  let g := reference S i.1 i.2
  let Z := normalizedScore s (score (1/2) r) i.1 i.2
  let t := oracle S hr' i.1 i.2
  have hle : gain S i.1 i.2 g ≤ gain S i.1 i.2 t := hi.2 hg.1
  have hy : project hr b Z ∈ cone (1/2) r b :=
    (argmax_spec (cone_closed _ _ b) (cone_zero _ _ b)
      (matrixInformation (moments_closed (by constructor <;> norm_num :
        (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef) Z).1
  refine ⟨hi.1, hy, ?_⟩
  simp only [sub_self, norm_zero, ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true,
    zero_pow, add_zero]
  linarith only [hle, (abs_lt.mp hg.2.1).1, mul_nonneg hε.le (abs_nonneg (t - g))]

theorem separated_limit (hm : ∀ i, Measurable (s.obs i)) :
    TendstoInDistribution (fun n w ↦
      (oracle (leftGaps s (1/2) r) ⟨hr.1, by linarith [hr.2]⟩ n w,
        project hr b (normalizedScore s (score (1/2) r) n w)))
      atTop (fun p : ℝ × V ↦ (p.1, project hr b p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) r))) := by
  refine comparison_limit s hr b ?_ ?_ (oracle_comparison s hr b)
  · intro n
    have h : ∀ i, Measurable ((leftGaps s (1/2) r).obs i) :=
      fun i ↦ (measurable_gap _ _).comp (measurable_inside.comp (hm i))
    exact (measurable_const.mul (measurable_poleFit half_mem _ _ h n)).aemeasurable
  · intro n
    exact (project_continuous hr b).measurable.comp_aemeasurable
      ((joint_score s hr).forall_aemeasurable n).snd

end Asymptotics.FKMLCritical
