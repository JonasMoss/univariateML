module

public import Asymptotics.Argmax.Window

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.RateupArgmax

variable {T : Type*} [MetricSpace T] [CompactSpace T] [MeasurableSpace T] [BorelSpace T]
    {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

/-- Compact argmax continuous mapping, `Argmax.compact_argmax` for
exact maximizers. The selected finite-sample maximizer may fail to
maximize on an event whose probability vanishes. -/
theorem compact_argmax_limit (F : ℕ → Ω → C(T,ℝ)) (G : Ω' → C(T,ℝ))
    (a : ℕ → Ω → T) (b : Ω' → T)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hF : TendstoInDistribution F atTop G (fun _ ↦ P) Q)
    (hmax : Tendsto (fun n ↦ P {w | ¬ IsMaxOn (F n w) univ (a n w)}) atTop (𝓝 0))
    (huniq : ∀ᵐ w ∂Q, ∀ t : T, IsMaxOn (G w) univ t → t=b w) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q :=
  Argmax.compact_argmax F G a b ha hb hF (Argmax.near_of_exact hmax) huniq

end Asymptotics.RateupArgmax
end
