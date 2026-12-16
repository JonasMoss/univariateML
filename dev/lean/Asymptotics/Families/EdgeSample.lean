module

public import Asymptotics.Families.EdgeMargin
public import Asymptotics.Families.EdgeSampleCount
public import Asymptotics.Families.Twopiece2PoissonWindows

set_option linter.style.header false

/-! # Finite sample confinement at a half face

For each fixed truth one event controls all local competitors, including
data-dependent choices of parameters. Its failure probability is bounded
by C / B for every positive sample size. On the event, any competitive
fit with a quadratic bulk bound has bounded join, width and squared
regular radius in the scaled coordinates.

## Deviations

The event is a statement about local trials. Localization in the original
coordinates and the bulk expansion are separate tasks. Probability bounds
on arbitrary exceptional sets are outer measure bounds.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {c v : ℝ}

theorem Family.edge (h : Family L c v) : Edge.EdgeLaw (halfLaw (L v) c) c 1 := by
  have he := Twopiece2PoissonWindows.half_density_edge h.density_cont h.density_pos
    (h.density_zero.symm ▸ h.peak : 0 < halfDensity (L v) c 0) (halfLaw (L v) c) rfl
  rwa [h.density_zero] at he

def SampleBound (L : ℝ → ℝ → ℝ) (v c : ℝ) {ν : Measure ℝ} (s : IIDSample P ν) : Prop :=
  ∃ δ > 0, ∃ ε > 0, ∃ C > 0, ∀ {n : ℕ}, 0 < n → ∀ {B : ℝ}, 0 < B →
    P {ω | ¬ Margin L v (depths s c n ω) δ ε (C * (B + 2))} ≤ ENNReal.ofReal (C / B)

theorem sample_bound {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (h : Family L c v) (edge : Edge.EdgeLaw ν c 1) (s : IIDSample P ν) :
    SampleBound L v c s := by
  obtain ⟨b,r,ε,d,hr,hrb,he,hd,hm⟩ := margin_of_counts h
  obtain ⟨a,ha,C,hC,hp⟩ := count_probability edge hr s
  refine ⟨min d a, lt_min hd ha, ε, he, max b C, hC.trans_le (le_max_right _ _), ?_⟩
  intro n hn B hB
  apply le_trans _ (ENNReal.ofReal_le_ofReal
    (div_le_div_of_nonneg_right (le_max_right b C) hB.le))
  refine (measure_mono ?_).trans (hp hn hB)
  intro ω hw hx
  apply hw
  have hg : CountBound (depths s c n ω) r (min d a * n) B := by
    intro z hz
    exact hx z ⟨hz.1, hz.2.trans_le (mul_le_mul_of_nonneg_right
      (min_le_right _ _) (Nat.cast_nonneg _))⟩
  intro u D A w bulk U hu hD hA hw0 hw1 hf hb
  exact (hm (min_le_left _ _) hn _ hB hg u D A w bulk U hu hD hA hw0 hw1 hf hb).trans
    (add_le_add_left (mul_le_mul_of_nonneg_right (le_max_left _ _) (by positivity)) _)

theorem Family.sample (h : Family L c v) (s : IIDSample P (halfLaw (L v) c)) :
    SampleBound L v c s := by
  let _ := h.probability
  exact sample_bound h h.edge s

theorem power_sample (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    SampleBound (power (powerScale v)) v (powerScale v) s :=
  (power_family hv).sample s

theorem student_sample (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    SampleBound (student (studentScale v)) v (studentScale v) s :=
  (student_family hv).sample s

/-- The regular radius t is already multiplied by the square root of n.
The allowance V permits comparison to truth up to an additive error. -/
theorem Margin.competitive {n : ℕ} {x : Fin n → ℝ} {δ ε K : ℝ}
    (h : Margin L v x δ ε K) {u D A w bulk U V a t : ℝ}
    (hu : |u - v| < δ) (hd : D < δ * n) (ha : A ≤ δ * n) (hw : 0 < w) (hw' : w ≤ 1 + δ)
    (hf : Admissible x D A) (hb : bulk ≤ D + ε * |D| + U - a * t ^ 2)
    (hfit : -V ≤ sampleGain (L u) x D A w bulk) :
    ε * (|D| + A) + a * t ^ 2 ≤ K + U + V := by
  have hm := h u D A w bulk (U - a * t ^ 2) hu hd ha hw hw' hf (by linarith)
  linarith only [hm, hfit]

end Asymptotics.ThinEdge
