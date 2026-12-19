module

public import Asymptotics.Families.SkewTSymSelectionStep
public import Asymptotics.Families.SkewTSymFit
public import Asymptotics.Families.SkewTSymMeanChart
public import Asymptotics.Families.SkewTFaceCurvature
public import Asymptotics.Families.SkewTFaceTieRules
public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-! # Exact selection at symmetric skew-normal truth

The physical reciprocal-df step leaves the three skew-normal coordinates
unchanged. In efficient coordinates it adds the same amount to reciprocal
df and to the orthogonalized scale. The oblique chord argument recovers
the exact selection event from the sign of the fourth Hermite score.

## Deviations

Standard normal truth. The relative likelihood expansion is the only
local stochastic assumption beyond the sample and maximization rule.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped NNReal
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (V)
open Singular.SkewNormal (truth direct_truth_mem)
open Supp3STSymmetric (information efficientScore scoreMoments)
open Supp3STDirectLip (axis)
open SkewNormalInterior (law)
open SkewTFace (Choice Wins nullSet)
open SkewTHalfAttainment (finiteChart)
open Face Face.ExactSelection
noncomputable section

local notation "e₄" => EuclideanSpace.basisFun (Fin 4) ℝ 3
local notation "e₂" => EuclideanSpace.basisFun (Fin 4) ℝ 1
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information

theorem tail_normal (q : V) : ⟪J e₄, q⟫ = (3 / 2 : ℝ) * q 3 := by
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [information, Matrix.mulVec, dotProduct, Fin.sum_univ_four]
  ring

theorem phys_step (q : V) (a : ℝ) :
    phys (q + a • (e₄ + e₂)) = phys q + a • axis := by
  have hc : ctr (q + a • (e₄ + e₂)) = ctr q := by
    ext j
    fin_cases j <;> simp [ctr]
    ring
  rw [phys, phys, hc, Supp3STSymmetric.directPoint, Supp3STSymmetric.directPoint]
  simp only [PiLp.add_apply, PiLp.smul_apply]
  simp [add_smul, add_assoc]

theorem centered_chord :
    ∃ R > 0, ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B (law truth) ∧
      Chord obj space 0 (J e₄) (e₄ + e₂) R B := by
  obtain ⟨δ, hδ, B, hm, hi, h⟩ :=
    SkewTFace.directional_curvature direct_truth_mem axis e₄
  obtain ⟨r, hr, H⟩ := Metric.continuousAt_iff.mp phys_continuousAt_zero δ hδ
  rw [phys_zero] at H
  refine ⟨min r δ, lt_min hr hδ, B, hm, hi, ?_⟩
  intro q hq hd hv a ha b hb hin hout x
  have hi' := phys_mem hin
  have ho' := phys_mem hout
  rw [phys_step] at hi'
  rw [sub_eq_add_neg, ← neg_smul, phys_step, neg_smul, ← sub_eq_add_neg] at ho'
  have hx : 0 < ⟪e₄, phys q - Twopiece3NormalDirect.truth truth⟫ := by
    rw [sub_zero, tail_normal] at hv
    rw [EuclideanSpace.basisFun_inner, PiLp.sub_apply, phys_last]
    change 0 < q 3 - 0
    linarith
  unfold obj
  rw [phys_step, sub_eq_add_neg q, ← neg_smul, phys_step, neg_smul, ← sub_eq_add_neg]
  exact h _ (phys_mem hq) (H (hd.trans_le (min_le_left _ _))) hx a
    ⟨ha.1, ha.2.trans (min_le_right _ _)⟩ b hb hi' ho' x

theorem centered_steps {R : ℝ} (hR : 0 < R) :
    ∃ ρ ∈ Ioc (0 : ℝ) R, Steps space 0 (J e₄) (e₄ + e₂) ρ ∧
      ∀ q ∈ space, dist q 0 < ρ → ∀ a ∈ Ioc (0 : ℝ) ρ,
        q + a • e₄ ∈ space ∧ q + a • e₂ ∈ space := by
  obtain ⟨r, hr, h⟩ := halfball
  let ρ := min R (r / 3)
  have hρ : 0 < ρ := lt_min hR (by positivity)
  have h₃ : ρ ≤ r / 3 := min_le_right _ _
  have h₁ : ‖e₄‖ ≤ 2 := by simp
  have h₂ : ‖e₂‖ ≤ 2 := by simp
  have h₄ : ‖e₄ + e₂‖ ≤ 2 := (norm_add_le _ _).trans (by simp; norm_num)
  have hf {q : V} (hd : dist q 0 < ρ) (d : V) (hD : ‖d‖ ≤ 2) {a : ℝ} (ha : |a| ≤ ρ) :
      q + a • d ∈ Metric.closedBall (0 : V) r := by
    rw [Metric.mem_closedBall, dist_zero_right]
    rw [dist_zero_right] at hd
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul, Real.norm_eq_abs]
    linarith [mul_le_mul ha hD (norm_nonneg d) hρ.le]
  refine ⟨ρ, ⟨hρ, min_le_left _ _⟩, ?_, ?_⟩
  · intro q hq hd
    rw [sub_zero, tail_normal]
    refine ⟨mul_nonneg (by norm_num) hq.2.1, fun a ha ↦ ?_⟩
    have ha' : |a| ≤ ρ := by rw [abs_of_pos ha.1]; exact ha.2
    refine ⟨h _ (hf hd _ h₄ ha') ?_, fun hv ↦ ?_⟩
    · simpa using add_nonneg hq.2.1 ha.1.le
    let b := min a (q 3)
    have hb : 0 < b := lt_min ha.1 (by linarith)
    refine ⟨b, ⟨hb, min_le_left _ _⟩, ?_⟩
    rw [sub_eq_add_neg, ← neg_smul]
    refine h _ (hf hd _ h₄ (by rw [abs_neg, abs_of_pos hb]; exact
      (min_le_left a (q 3)).trans ha.2)) ?_
    simp [← sub_eq_add_neg, b]
  intro q hq hd a ha
  have ha' : |a| ≤ ρ := by rw [abs_of_pos ha.1]; exact ha.2
  exact ⟨h _ (hf hd _ h₁ ha') (by simpa using add_nonneg hq.2.1 ha.1.le),
    h _ (hf hd _ h₂ ha') (by simpa using hq.2.1)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : IIDSample P (law truth)} {m : EstimatorSequence Ω V}

def decidingScore (s : IIDSample P (law truth)) (n : ℕ) (ω : Ω) :=
  ⟪normalizedScore s efficientScore n ω, e₄⟫

theorem tail_score_limit (s : IIDSample P (law truth)) :
    ∃ σ : ℝ≥0, σ ≠ 0 ∧ TendstoInDistribution (decidingScore s) atTop id
      (fun _ ↦ P) (gaussianReal 0 σ) := by
  have hm : ScoreMoments (law truth) efficientScore information := by
    rw [law_truth]
    exact scoreMoments
  have hn := gaussian_information_coordinate hm.posDef.posSemidef e₄
  have ht := (hm.clt s).continuous_comp (show Continuous (fun z : V ↦ ⟪z, e₄⟫) by fun_prop)
  have hj : 0 < ⟪e₄, J e₄⟫ := by
    rw [real_inner_comm, tail_normal]
    norm_num
  refine ⟨⟪e₄, J e₄⟫.toNNReal, (Real.toNNReal_pos.mpr hj).ne', ht.forall_aemeasurable,
    aemeasurable_id, ?_⟩
  rw [show (fun z : V ↦ ⟪e₄, z⟫) = fun z ↦ ⟪z, e₄⟫ from
    funext fun _ ↦ real_inner_comm _ _] at hn
  simpa only [Function.comp_def, id_eq, hn.map_eq, Measure.map_id] using! ht.tendsto

omit [IsProbabilityMeasure P] in
theorem decidingScore_last (s : IIDSample P (law truth)) (n : ℕ) (ω : Ω) :
    decidingScore s n ω = normalizedScore s efficientScore n ω 3 := by
  rw [decidingScore, real_inner_comm, EuclideanSpace.basisFun_inner]

theorem exact_selection
    (he : RelativePeeling P (localDomain space 0) (contrast s obj 0) J
      (normalizedScore s efficientScore))
    (hm : Choice univ s m) :
    (∀ᶠ i in highProbability P, m.estimate i.1 i.2 3 = 0 ↔ decidingScore s i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 3 = 0}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨R, hR, B, hmB, hiB, hc⟩ := centered_chord
  obtain ⟨ρ, hr, hstep, hside⟩ := centered_steps hR
  obtain ⟨σ, hσ, hs⟩ := tail_score_limit s
  let _ := nullSingletonClass_gaussianReal (μ := 0) hσ
  have hch : Chord obj space 0 (J e₄) (e₄ + e₂) ρ B :=
    fun q hq hd hv a ha ↦ hc q hq (hd.trans_le hr.2) hv a ⟨ha.1, ha.2.trans hr.2⟩
  have hj : 0 < ⟪J e₄, e₄⟫ := by rw [tail_normal]; norm_num
  have ho : ⟪J e₄, e₂⟫ = 0 := by rw [tail_normal]; norm_num
  have hM : ScoreMoments (law truth) efficientScore information := law_truth.symm ▸ scoreMoments
  let H := Chaining.faceInformation scoreMoments.posDef
  have hfit := full_max hm
  have hcons := consistent (mem_univ _) hm
  have hb := bounded_of_peeling zero_mem H (boundedInProbability_of_limit (hM.clt s)) he
    (centered m) hfit hcons
  have h := oblique_chord_bridge H rfl hj (uniform_of_peeling he) hb hfit hcons hs
    (measure_singleton _) hr.1 hstep ho hside hmB hiB hch
  have hh : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 3 = 0 ↔ decidingScore s i.1 i.2 ≤ 0 := by
    filter_upwards [h] with i hh
    simpa only [sub_zero, tail_normal, centered_last, mul_eq_zero,
      decidingScore, show (3 / 2 : ℝ) ≠ 0 by norm_num,
      false_or] using hh
  exact ⟨hh, gaussian_probability hσ hs (B := fun n ↦ {ω | m.estimate n ω 3 = 0})
    (highProbability_iff.mp hh)⟩

theorem all_branches
    (he : RelativePeeling P (localDomain space 0) (contrast s obj 0) J
      (normalizedScore s efficientScore)) :
    ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ decidingScore s i.1 i.2 ≤ 0) ∧
      (q ∈ finiteChart ↔ 0 < decidingScore s i.1 i.2) :=
  SkewTFace.all_branches_of_sign direct_truth_mem (Z := decidingScore s)
    (fun _ hm ↦ (exact_selection he hm).1)

theorem branch_probabilities
    (he : RelativePeeling P (localDomain space 0) (contrast s obj 0) J
      (normalizedScore s efficientScore)) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ nullSet, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {ω | ∃ q ∈ finiteChart, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨σ, hσ, hs⟩ := tail_score_limit s
  exact SkewTFace.branch_probabilities_of_sign direct_truth_mem hσ hs (all_branches he)

end
end Asymptotics.SkewTSym
end
