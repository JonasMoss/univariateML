module

public import Asymptotics.Edge.PoissonContrastCrossing
public import Asymptotics.Families.TukeyFractionalLocationError
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Tukey location with a fractional endpoint exponent

Increasing location moves the left endpoint inward and the right endpoint
outward. Thus the limiting log likelihood is the sum of two independent
Poisson log contrasts evaluated at opposite displacements.

## Deviations

Truth is standardized to support (0,2). Shape and scale are held fixed,
and the estimator is any measurable global likelihood maximizer.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge.PoissonPair

namespace Asymptotics.TukeyLambdaRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The scaled global translation MLE converges to the unique maximizer
of the opposite-displacement Poisson likelihood. -/
theorem fractionalLocation_fit_limit {l : ℝ} (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalLocationFits s m) :
    let := poissonLaw_probability (1/l)
    TendstoInDistribution (fun n ω ↦ Edge.scale 1 (1/l) n * m.estimate n ω)
      atTop (root (1/l) (1/l) (-1)) (fun _ ↦ P) ((poissonLaw (1/l)).prod (poissonLaw (1/l))) := by
  let hL : 0 < l := by linarith
  let a := 1/l
  let W := (poissonLaw a).prod (poissonLaw a)
  let Q := W.map (root a a (-1))
  let r := Edge.scale 1 a
  let := poissonLaw_probability a
  let : IsProbabilityMeasure Q := (Measure.isProbabilityMeasure_map_iff
    (measurable_root a a (-1)).aemeasurable).mpr inferInstance
  have ha : 1 < a := (one_lt_div hL).mpr h1
  have ha2 : a < 2 := (div_lt_iff₀ hL).mpr (by linarith)
  let := boundedCap_probability h1 (subuniformParam_cap hL h1)
  have h := subuniform_edge_law hL h1
  have hr : ∀ᶠ n in atTop, 0 < r n :=
    (Edge.scale_tendsto h.1).eventually (eventually_gt_atTop 0)
  let U (v : ℝ) (n : ℕ) (ω : Ω) :=
    (∑ i ∈ Finset.range n, fractionalLocScore l hL (s.obs i ω-v/r n))/r n
  let E (n : ℕ) (v : ℝ) := {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) (-v) ∧
    (¬Edge.feasible (r n) n (fun i ↦ 2-s.obs i ω) v ∨ 0 < U v n ω)}
  have htail (v : ℝ) : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ E n v ↔ 0 + v/r n < m.estimate n ω := by
    filter_upwards [hr,eventually_gt_atTop (0:ℕ)] with n hn hn0
    filter_upwards [fractionalLocation_root_crossing hL h1 s m hm hn0 (v/r n),
      fractionalLocation_fit_root hL h1 s m hm hn0] with ω hw hfit
    have hf : Edge.feasible (r n) n (fun i ↦ s.obs i ω) (-v) ↔
        ∀ i : Fin n, v/r n < s.obs i ω := by
      constructor
      · intro hf i
        apply (div_lt_iff₀' hn).mpr
        linarith [hf i i.isLt]
      · intro hf i hi
        linarith [(div_lt_iff₀' hn).mp (hf ⟨i,hi⟩)]
    have hg : Edge.feasible (r n) n (fun i ↦ 2-s.obs i ω) v ↔
        ∀ i : Fin n, s.obs i ω < 2+v/r n := by
      constructor
      · intro hg i
        have : s.obs i ω-2 < v/r n := (lt_div_iff₀' hn).mpr (by linarith [hg i i.isLt])
        linarith
      · intro hg i hi
        have hh : s.obs i ω-2 < v/r n := by linarith [hg ⟨i,hi⟩]
        linarith [(lt_div_iff₀' hn).mp hh]
    have hboth : (∀ i : Fin n, s.obs i ω ∈ Ioo (v/r n) (2+v/r n)) ↔
        (∀ i : Fin n, v/r n < s.obs i ω) ∧ (∀ i : Fin n, s.obs i ω < 2+v/r n) :=
      forall_and
    have hs : (∃ i : Fin n, 2+v/r n ≤ s.obs i ω) → ∀ i : Fin n, v/r n < s.obs i ω := by
      intro hbad i
      have hm' := hw.mpr (Or.inl hbad)
      by_contra! hle
      have ht := (hfit.1 i).1
      linarith
    change (_ ∧ (¬_ ∨ 0 < U v n ω)) ↔ _
    rw [zero_add,hw,hf,hg,hboth]
    unfold U
    rw [div_pos_iff_of_pos_right hn, ← Fin.sum_univ_eq_sum_range
      (fun i : ℕ ↦ fractionalLocScore l hL (s.obs i ω-v/r n)) n]
    rw [not_forall]
    simp only [not_lt]
    by_cases hbad : ∃ i : Fin n, 2+v/r n ≤ s.obs i ω
    · simp [hbad,hs hbad]
    · have hgood : ∀ i : Fin n, s.obs i ω < 2+v/r n := fun i ↦
        lt_of_not_ge (fun hi ↦ hbad ⟨i,hi⟩)
      simp [hbad,hgood]
  have hc (v : ℝ) : Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v))) := by
    unfold Q
    rw [measureReal_def,Measure.map_apply (measurable_root a a (-1)) measurableSet_Ioi,
      ←measureReal_def]
    exact fractional_location_crossing s s (subuniformReflectedSample hL h1 s)
      (d:=id) (e:=fun x : ℝ ↦ 2-x) measurable_id (by fun_prop) (fun _ _ ↦ rfl)
      (fun _ _ ↦ rfl) (w:=2) (by norm_num) (fun x ↦ by simp)
      h.1 h.2 ha ha2 h.1 h.2 ha ha2 v (U v) (fractionalLocation_score_error hl h1 s v)
  have hh := Monotone.limit_of_crossings (Q:=Q) m.estimate 0 r
    (fun n ↦ (m.measurable_estimate n).aemeasurable) hr E univ dense_univ
    (fun v _ ↦ htail v) (fun v _ ↦ hc v)
  simp only [sub_zero] at hh
  refine ⟨hh.forall_aemeasurable,(measurable_root a a (-1)).aemeasurable,?_⟩
  simpa only [Q,Measure.map_id] using hh.tendsto

end Asymptotics.TukeyLambdaRegular

end
