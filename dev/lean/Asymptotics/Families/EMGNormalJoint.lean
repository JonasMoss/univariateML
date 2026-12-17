module

public import Asymptotics.Families.EMGNormalJointOptimal
public import Asymptotics.Families.NormalFaceApprox
public import Asymptotics.Families.NormalFaceLimit

set_option linter.style.header false

/-! # EMG global estimator law at a normal truth

The report combines the total mean, total standard deviation, cubic
width coordinate, exact normal decision and twice the log likelihood
gain over the best normal. The same joint law holds for every measurable
choice that attains the full optimum with probability tending to one.
A data-only choice with this property exists.

## Deviations

Use standardized data. The estimator is expressed in chart coordinates.
The translated exponential is absent from the chart and is excluded with
probability tending to one. The result makes no claim of uniqueness.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalJoint
open Face NormalFaceFit EMGNormalChart EMGNormalSample EMGNormalDecision EMGRegular
open LeftEMGEdgeFull (Model feasible likelihood)
open EMGNormalMoments (cubic_clt law)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {n : ℕ} {x : Fin n → ℝ} {p : Point}
local notation "N" => gaussianReal 0 1

noncomputable def encode : Model → Point
  | .gaussian m v => (m,v,0)
  | .smooth q => (total q, scaleOf q, fraction q)
  | .hard _ _ => (0,1,0)

/-- With probability tending to one, every global winner is represented
in the chart, including the exact normal face. -/
theorem complete (s : IIDSample P N) :
    ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      ∀ hn : 0 < w.1, ∀ z ∈ feasible hn x, IsMaxOn (likelihood x) (feasible hn x) z →
        decode (encode z) = z ∧ Global x (encode z) := by
  obtain ⟨G,hG,hg⟩ := EMGNormalExponential.excluded s
  have hu : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := hG
  filter_upwards [hu] with w hw
  intro x hn z hz hmax
  have h : Valid (encode z) ∧ decode (encode z) = z := by
    cases z with
    | gaussian m v =>
      exact ⟨⟨hz, le_rfl, one_pos⟩,by simp [encode,decode]⟩
    | smooth q =>
      have hq : q ∈ domain := hz
      obtain ⟨hs,ht,ht1,he⟩ := recover hq
      refine ⟨⟨hs,ht.le,ht1⟩,?_⟩
      unfold decode
      rw [ite_eq_right (show (encode (.smooth q)).2.2 ≠ 0 from ht.ne')]
      exact congrArg Model.smooth he.symm
    | hard e c =>
      exact False.elim ((hg _ _ hw hn e c hz.1 hz.2).not_ge
        (hmax (show Model.gaussian 0 1 ∈ feasible hn x from (one_pos : (0:ℝ)<1))))
  exact ⟨h.2,h.1,hn,by rw [h.2]; exact hmax⟩

/-- The reported gain equals the actual change in log likelihood. -/
theorem gain_eq (hr : Regular x) (hp : Global x p) :
    (summarize x p).2.2.2.2 =
      2 * (likelihood x (decode p) -
        likelihood x (.gaussian (first x) (scale x (first x)))) := by
  obtain ⟨⟨hs,ht,ht1⟩,hn,hmax⟩ := hp
  have he : adjusted x (.gaussian (first x) (scale x (first x))) =
      best x (first x) := gaussian hn x _ hr.1
  have hid : (if p.2.2 = 0 then 0 else
      excess x (first x) (gain x) p.1 p.2.1 p.2.2) =
      adjusted x (decode p) - adjusted x (.gaussian (first x) (scale x (first x))) := by
    rw [he,decode]
    by_cases hz : p.2.2 = 0
    · have hb := (order hn x (.gaussian (first x) (scale x (first x))) _).mpr
        (hmax hr.1)
      rw [he,decode,ite_eq_left hz,gaussian hn x _ hs] at hb
      rw [ite_eq_left hz,ite_eq_left hz,gaussian hn x _ hs,
        le_antisymm (normal_le_best hr _ hs) hb,sub_self]
    · have ht' : 0 < p.2.2 := lt_of_le_of_ne ht (Ne.symm hz)
      rw [ite_eq_right hz,ite_eq_right hz,smooth,identity hn x _ hs ht' ht1]
      unfold best excess
      ring
  simp only [summarize, report, hid, adjusted]
  field_simp
  ring

/-- Joint limit for an arbitrary successful measurable sequence. -/
theorem joint (s : IIDSample P N) (m : EstimatorSequence Ω Point)
    (hm : ∀ᶠ w in highProbability P, Global (data s w.1 w.2) (m.estimate w.1 w.2)) :
    TendstoInDistribution (stats s m) atTop (result false 2 (1 / 3)) (fun _ ↦ P) law := by
  obtain ⟨C,hC,h⟩ := comparison
  apply emg_limit s _ (measurable_stats s m)
  refine approximation s first score gain m.estimate (by decide : 0 < 3) hC
    (by norm_num : 0 < (1/3 : ℝ)) h (boundedInProbability_of_limit (cubic_clt s)) ?_
  intro δ hδ hd
  filter_upwards [optimal s δ hδ hd,hm] with w hopt hmax
  exact hopt _ hmax

/-- Existence and joint law for the measurable sample rule. -/
theorem closed (s : IIDSample P N) :
    ∃ m : EstimatorSequence Ω Point, (∀ n, ∀ᵐ ω ∂P, m.estimate n ω = rule (data s n ω)) ∧
      (∀ᶠ w in highProbability P, Global (data s w.1 w.2) (m.estimate w.1 w.2)) ∧
      TendstoInDistribution (stats s m) atTop (result false 2 (1 / 3)) (fun _ ↦ P) law := by
  obtain ⟨m,he,hm⟩ := exists_global s
  exact ⟨m,he,hm,joint s m hm⟩

end Asymptotics.EMGNormalJoint
