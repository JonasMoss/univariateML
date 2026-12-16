module

public import Asymptotics.Basic.WindowWinner
public import Asymptotics.Families.EdgeBoth
public import Asymptotics.Families.EdgeReport
public import Asymptotics.Families.EdgeHeldFamilies

set_option linter.style.header false

/-! # Transfer of reported coordinates, including the hard decision

We retain the random join in the state of the compact experiment. A
continuous report on the disjoint union then records join, width,
log-scale displacement and the exact indicator of zero width. For a
global fit, a closed-set comparison allows localization failures in
both the sample and the limiting experiment.

## Deviations

The compact result assumes the limiting maximizers agree on the report.
The comparison for global fits instead takes explicit bounds for both
errors. It does not identify the infinite-window law with a finite
Poisson mixture.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set Real
namespace Asymptotics.ThinEdge

local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "V" => ℝ × ℝ × ℝ × ℝ

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c v I : ℝ}

theorem power_both (hv : 0 < v) (q : Trials T (powerScale v))
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    TendstoInDistribution (q.actual (φ := powPhi v) (power_family hv) s
      (continuous_rpow_const hv.le)) atTop (q.limit v) (fun _ ↦ P) (q.law (power_family hv) v) :=
  q.both_limit (power_family hv) s _ (power_broad hv s) (power_moments hv)

theorem student_both (hv : 0 < v) (q : Trials T (studentScale v))
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    TendstoInDistribution (q.actual (φ := stuPhi v) (student_family hv) s
      (by unfold stuPhi; fun_prop (disch := intros; positivity))) atTop
      (q.limit (2 * v / (v + 3))) (fun _ ↦ P) (q.law (student_family hv) (2 * v / (v + 3))) :=
  q.both_limit (student_family hv) s _ (student_broad hv s) (student_moments hv)

namespace Trials

variable (q : Trials T c) (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
  (hφ : Continuous φ)

theorem winner (hb : BroadExpansion s φ f c I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    {a : ℕ → Ω → V} {b : C(T ⊕ U, ℝ) × E → V}
    (ha : ∀ n, AEMeasurable (a n) P) (hm : AEMeasurable b (q.law h I))
    (hmax : ∀ n, ∀ᵐ ω ∂P, ∃ t, IsMaxOn (q.actual h s hφ n ω).2 univ t ∧
      q.report ((q.actual h s hφ n ω).1, t) = a n ω)
    (hu : ∀ᵐ z ∂q.law h I, ∀ t, IsMaxOn (q.limit I z).2 univ t →
      q.report ((q.limit I z).1, t) = b z) :
    TendstoInDistribution a atTop b (fun _ ↦ P) (q.law h I) := by
  apply compact_winner_report q.report_cont (q.both_limit h s hφ hb hs) ha hm _ hu
  simpa only [funext (fun n ↦ ae_iff.mp (hmax n))] using
    (tendsto_const_nhds (x := (0 : ENNReal)) (f := atTop (α := ℕ)))

include hφ in
theorem global_bound (hb : BroadExpansion s φ f c I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hm : StrictMonoOn φ (Ici 0)) {a : ℕ → Ω → V} {b : C(T ⊕ U, ℝ) × E → V}
    {ε : ENNReal}
    (hmax : ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ D A r : ℝ,
      a n ω = (D, A, r, if A = 0 then 1 else 0) ∧
      Admissible (depths s c n ω) D A ∧ q.Covers D A r ∧
      ∀ d a' t, Admissible (depths s c n ω) d a' →
        heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) d a' t ≤
          heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) D A r} ≤ ε)
    (hu : q.law h I {z | ¬ ∀ t, IsMaxOn (q.limit I z).2 univ t →
      q.report ((q.limit I z).1, t) = b z} ≤ ε)
    (F : Set V) (hF : IsClosed F) :
    limsup (fun n ↦ P {ω | a n ω ∈ F}) atTop ≤ q.law h I {z | b z ∈ F} + ε + ε := by
  refine compact_winner_bound q.report_cont (q.both_limit h s hφ hb hs) ?_ hu F hF
  filter_upwards [hmax, eventually_gt_atTop 0] with n hn hn'
  refine le_trans (measure_mono_ae ?_) hn
  filter_upwards [sample_pos s] with ω hx
  intro hno
  rintro ⟨D,A,r,he,hf,hc,hw⟩
  apply hno
  rw [he]
  exact q.max_of_global h s hφ hm hn' hx hf hc hw

end Trials
end Asymptotics.ThinEdge
