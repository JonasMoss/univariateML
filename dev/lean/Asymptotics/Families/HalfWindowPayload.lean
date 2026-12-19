module
public import Asymptotics.Argmax.Window

set_option linter.style.header false
@[expose] public section

/-! Legacy names: payload argmax limits are `Argmax.marked_winner` with a
vector mark, and `vector_limit_of_windows` is `Argmax.limit_of_windows`. -/

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfWindowPayload

alias vector_limit_of_windows := Argmax.limit_of_windows

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {T E : Type*} [MetricSpace T] [CompactSpace T] [MeasurableSpace T] [BorelSpace T]
  [NormedAddCommGroup E] [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
  {Q : Measure E} [IsProbabilityMeasure Q]

/-- Argmax with a full payload whose limit determines the criterion. -/
theorem exact_payload_limit (F : ℕ→Ω→C(T,ℝ)) (Z : ℕ→Ω→E) (G : E→C(T,ℝ))
    (hF : TendstoInDistribution (fun n w ↦ (F n w,Z n w)) atTop (fun z ↦ (G z,z)) (fun _ ↦ P) Q)
    (a : ℕ→Ω→T) (b : E→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)}) atTop (𝓝 0))
    (hu : ∀ᵐ z ∂Q,∀ t : T,IsMaxOn (G z:T→ℝ) univ t→t=b z) :
    TendstoInDistribution (fun n w ↦ (a n w,Z n w)) atTop (fun z ↦ (b z,z)) (fun _ ↦ P) Q :=
  Argmax.marked_winner (Z := fun z ↦ (z,G z)) (hF.continuous_comp continuous_swap) ha
    hb.aemeasurable (Argmax.near_of_exact hm) hu

/-- Near maximizers of a criterion that is a continuous function of the payload. -/
theorem approx_payload_limit (Z : ℕ→Ω→E) (G : E→C(T,ℝ)) (hG : Continuous G)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (a : ℕ→Ω→T) (b : E→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,G (Z n w) (a n w)+ε<G (Z n w) t}) atTop (𝓝 0))
    (hu : ∀ᵐ z ∂Q,∀ t : T,IsMaxOn (G z:T→ℝ) univ t→t=b z) :
    TendstoInDistribution (fun n w ↦ (a n w,Z n w)) atTop (fun z ↦ (b z,z)) (fun _ ↦ P) Q :=
  Argmax.marked_winner (F := fun n w ↦ G (Z n w)) (Z := fun z ↦ (z,G z))
    (hZ.continuous_comp (continuous_id.prodMk hG)) ha hb.aemeasurable hmax hu

end Asymptotics.HalfWindowPayload
end
