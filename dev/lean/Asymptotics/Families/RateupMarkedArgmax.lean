module

public import Asymptotics.Families.RateupWindowArgmax
public import Asymptotics.Families.RateupJointFunctional

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.RateupMarkedArgmax

export Argmax (window_transfer)

variable {T : Type*} [MetricSpace T] [CompactSpace T] [MeasurableSpace T] [BorelSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- `Argmax.marked_compact` for exact maximizers. No finite sample
uniqueness or continuity of the selector is assumed. -/
theorem marked_compact_argmax_limit (G : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→ℝ)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)))
    (a : ℕ→Ω→T) (b : C(T,ℝ)→T)
    (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (G n w : T→ℝ) univ (a n w)}) atTop (𝓝 0))
    (hu : ∀ᵐ (f : C(T,ℝ)) ∂(Q : Measure C(T,ℝ)),∀ t : T,IsMaxOn (f:T→ℝ) univ t → t=b f) :
    TendstoInDistribution (fun n w ↦ (a n w,S n w)) atTop
      (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) :=
  Argmax.marked_compact G S Q N hG a b ha hb (Argmax.near_of_exact hm) hu

end Asymptotics.RateupMarkedArgmax
end
