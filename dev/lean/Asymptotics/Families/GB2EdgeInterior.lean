module

public import Asymptotics.Families.GB2EdgeLogistic
public import Asymptotics.Families.GB2EdgeSpread
public import Asymptotics.Families.GB2EdgeFaces
public import Asymptotics.Families.GB2EdgeTransfer

set_option linter.style.header false

/-! # Positive probability of a finite GB2 fit at a one-sided truth

A single strictly interior competitor on the grid excludes all three
boundary possibilities for every maximizer. The almost sure experiment
and the exact model decisions then give a strictly positive probability
limit, both for existence and for each estimator covered by the edge law.

## Deviations

This does not decide positivity on either individual open axis.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

theorem Grid.interior {E : Path} (hg : Grid E) (h : Arrival E)
    {q : Option Trial} (hw : Wins (limit E) q) :
    axisFlags (report 1 (limit E) q) = (0,0) := by
  have hv := (hg.interior_bound h).trans_le (hw (some logisticTrial))
  cases q with
  | none => norm_num [limit,gapSize] at hv
  | some p =>
    have hu : p.u ≠ 0 := fun h0 ↦ (hg.kink_bound h h0 hw).not_ge hv.le
    have hk : p.k ≠ 0 := fun h0 ↦ hv.not_ge (hg.gamma_bound h h0)
    simp [axisFlags,report,p.pos.ne',hu,hk]

def interiorProbability := stdExpSpace {x | axisFlags (winner x) = (0,0)}

theorem interior_pos : 0 < interiorProbability := by
  by_contra! hn
  have he : ∀ᵐ x ∂stdExpSpace, axisFlags (winner x) ≠ (0,0) := by
    rw [ae_iff]
    simpa only [ne_eq,not_not] using (nonpos_iff_eq_zero.mp hn :
      stdExpSpace {x | axisFlags (winner x) = (0,0)} = 0)
  obtain ⟨y,⟨h,hy⟩,hg⟩ := realize_grid (arrival_ae.and he)
  obtain ⟨q,hw,hq⟩ := winner_spec y h
  exact hy (hq.symm ▸ hg.interior h hw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1))

theorem interior_probability :
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered s n ω ∈ onFace n (0,0)})
      atTop (𝓝 interiorProbability) ∧ 0 < interiorProbability :=
  ⟨face_probability s (0,0),interior_pos⟩

theorem EdgeLaw.interior {f : Reports} (hf : EdgeLaw s f) :
    Tendsto (fun n ↦ P {ω | axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1 = (0,0)})
      atTop (𝓝 interiorProbability) ∧ 0 < interiorProbability :=
  ⟨hf.probability (0,0),interior_pos⟩

end
end Asymptotics.GB2Edge
end
