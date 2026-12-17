module

public import Asymptotics.Families.EMGNormalJointRule
public import Asymptotics.Families.NormalFaceLimitPhysical

set_option linter.style.header false

/-! # Joint physical EMG limits at arbitrary normal truth

The reported physical coordinates are the exponential scale, Gaussian
location and Gaussian SD, followed by the root-n Gaussian SD correction.
They are in true normal SD units. The chart report includes the exact
normal indicator and twice the actual gain over the best normal.

## Deviations

At a normal fit the exponential scale is zero. The reciprocal rate
coordinate is used so that the report remains real on this branch.
The result allows any measurable choice with global optimality holding
with probability tending to one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalJoint
open NormalFaceFit EMGNormalSample
open Face (highProbability highProbability_atTop)
open LeftEMGEdgeFull (Model likelihood)
open EMGNormalMoments (law)

variable {n : ℕ} {x : Fin n → ℝ} {p : Point} {m s : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def physical (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal))
    (hs : 0 < s) (e : EstimatorSequence Ω Point) (n : ℕ) (ω : Ω) :=
  emgOutput (stats (sampleStd hs a) (estimatorStd m s e) n ω)
    (normalize m s (e.estimate n ω)) n

theorem affine (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal))
    (e : EstimatorSequence Ω Point) (he : Successful a e) :
    TendstoInDistribution (physical a hs e) atTop (emgResult ∘ result false 2 (1 / 3))
      (fun _ ↦ P) law := by
  have h := standardized hs a e he
  exact emg_physical (stats (sampleStd hs a) (estimatorStd m s e))
    (estimatorStd m s e).estimate (joint _ _ h) (fun _ _ ↦ ⟨rfl,rfl,rfl⟩)
    (fun n ↦ ((estimatorStd m s e).measurable_estimate n).aemeasurable)
    (h.mono fun _ hq ↦ ⟨hq.1.2.1,hq.1.2.2.le⟩)

theorem exists_physical (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal)) :
    ∃ e : EstimatorSequence Ω Point,
      (∀ n, ∀ᵐ ω ∂P, e.estimate n ω = chooseFit (fun i : Fin n ↦ a.obs i ω)) ∧
      Successful a e ∧ TendstoInDistribution (physical a hs e) atTop
        (emgResult ∘ result false 2 (1 / 3)) (fun _ ↦ P) law := by
  obtain ⟨e,h,he⟩ := raw_exists hs a
  exact ⟨e,h,he,affine hs a e he⟩

private theorem fitted_affine (m : ℝ) (hs : 0 < s) (hn : 0 < n) (x : Fin n → ℝ) :
    let y := fun i ↦ m+s*x i
    first y = m+s*first x ∧ scale y (first y) = s*scale x (first x) := by
  intro y
  have h1 : first y = m+s*first x := by
    change avg (fun i ↦ m+s*x i) = m+s*avg x
    rw [avg_add,avg_const hn,avg_mul]
  have h2 : second y = m^2 + 2*m*s*first x + s^2*second x := by
    have he : (fun i ↦ y i ^ 2) = fun i ↦ m^2 + 2*m*s*x i + s^2*(x i)^2 := by
      funext i
      unfold y
      ring
    change avg (fun i ↦ y i ^ 2) = m^2 + 2*m*s*avg x + s^2*avg (fun i ↦ x i ^ 2)
    rw [he,avg_add,avg_add,avg_const hn,avg_mul,avg_mul]
  refine ⟨h1,?_⟩
  unfold scale
  rw [h1,h2,show m^2 + 2*m*s*first x + s^2*second x - (m+s*first x)^2 =
    s^2*(second x - first x^2) by ring, sqrt_mul (sq_nonneg _),sqrt_sq hs.le]

theorem raw_gain (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal))
    (e : EstimatorSequence Ω Point) (he : Successful a e) :
    ∀ᶠ w in highProbability P, let y := fun i : Fin w.1 ↦ a.obs i w.2;
      (physical a hs e w.1 w.2).1.2.2.2.2 =
        2 * (likelihood y (decode (e.estimate w.1 w.2)) -
          likelihood y (.gaussian (first y) (scale y (first y)))) := by
  filter_upwards [standardized hs a e he,regular (sampleStd hs a),
    highProbability_atTop P (eventually_gt_atTop 0)] with w hg hr hn
  intro y
  let x := data (sampleStd hs a) w.1 w.2
  let q := normalize m s (e.estimate w.1 w.2)
  have hy : (fun i ↦ m+s*x i) = y := by
    funext i
    change m+s*((a.obs i w.2-m)/s) = a.obs i w.2
    field_simp
    ring
  have hq : move m s q = e.estimate w.1 w.2 := by
    apply Prod.ext
    · dsimp [move,q,normalize]
      field_simp
      ring
    · exact Prod.ext (mul_div_cancel₀ _ hs.ne') rfl
  have hm := translate_likelihood m hs hn _ (feasible_decode hn x (p := q) hg.1)
  rw [hy,← translated_decode m hs,hq] at hm
  have hf := translate_likelihood m hs hn (.gaussian (first x) (scale x (first x)))
    (x := x) hr.1
  obtain ⟨h1,h2⟩ := fitted_affine m hs hn x
  rw [hy] at h1 h2
  rw [hy,translate,← h1,← h2] at hf
  change (summarize x q).2.2.2.2 = _
  rw [gain_eq (x := x) (p := q) hr hg,hm,hf]
  ring

end Asymptotics.EMGNormalJoint
