module

public import Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real Set MeasureTheory Filter Topology ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem critical_window_modulus {θ r : ℝ} (hr : 0<r) (hr1 : r≤1/2) {ℓ : X → ℝ → ℝ} {L : ℝ≥0}
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*Cusp.criticalGauge |s-t|)
    (s t : Metric.closedBall (0:ℝ) 1) :
    (∫ x, (ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)))^2 ∂ν) ≤
      4*(L:ℝ)*Cusp.criticalGauge r*dist s t^(3/2:ℝ) := by
  by_cases hst : s=t
  · simp [hst]
  have hs : |(s:ℝ)|≤1 := by
    have hh : dist (s:ℝ) 0≤1 := s.property
    simpa [Real.dist_eq] using hh
  have ht : |(t:ℝ)|≤1 := by
    have hh : dist (t:ℝ) 0≤1 := t.property
    simpa [Real.dist_eq] using hh
  have hd : |(s:ℝ)-(t:ℝ)|≤2 := (abs_sub _ _).trans (by linarith)
  have hD : |θ+r*(s:ℝ)-(θ+r*(t:ℝ))|=r*|(s:ℝ)-(t:ℝ)| := by
    rw [show θ+r*(s:ℝ)-(θ+r*(t:ℝ))=r*((s:ℝ)-(t:ℝ)) by ring,abs_mul,abs_of_pos hr]
  have hdist : 0 < |(s:ℝ)-(t:ℝ)| := abs_pos.mpr (sub_ne_zero.mpr (Subtype.coe_ne_coe.mpr hst))
  have h := hinc (θ+r*(s:ℝ)) (θ+r*(t:ℝ)) (by rw [hD]; nlinarith [mul_le_mul_of_nonneg_left hd hr.le])
  rw [hD] at h
  refine h.trans ?_
  have hb := Cusp.criticalGauge_shell_bound hr (by linarith) hdist hd
  have hh := mul_le_mul_of_nonneg_left hb L.coe_nonneg
  change _ ≤ 4*(L:ℝ)*Cusp.criticalGauge r*dist (s:ℝ) (t:ℝ)^(3/2:ℝ)
  rw [Real.dist_eq]
  simpa [mul_assoc,mul_comm,mul_left_comm] using hh

/-- The normalized shell bound for the critical cusp increment modulus. -/
theorem critical_window_shell {θ : ℝ}
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*Cusp.criticalGauge |s-t|)
    (hobs : ∀ x, Continuous (ℓ x))
    (hmean : Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, r≤1/2 → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ |empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w|} ≤
          ENNReal.ofReal (B*Cusp.criticalGauge r/a^2) := by
  obtain ⟨C,-,h⟩ := window_shell (q:=3/2) (by norm_num) sample
  refine ⟨C.toReal*(4*L),by positivity,fun r hr hr1 n a ha ↦ ?_⟩
  have H := h ℓ θ r ⟨4*L*Cusp.criticalGauge r,
    mul_nonneg (by positivity) (Cusp.criticalGauge_pos hr (by linarith)).le⟩ hr hm hLp hobs hmean
    (critical_window_modulus hr hr1 hinc) n a ha
  refine H.trans_eq (congrArg ENNReal.ofReal ?_)
  change C.toReal*(4*(L:ℝ)*Cusp.criticalGauge r)/a^2=_
  ring

theorem critical_shell_tail_of_increment {θ : ℝ}
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*Cusp.criticalGauge |s-t|)
    (hobs : ∀ x, Continuous (ℓ x))
    (hmean : Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, r≤1/2 → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*Cusp.criticalGauge r/a^2) := by
  obtain ⟨B,hB,h⟩ := critical_window_shell sample ℓ L hm hLp hinc hobs hmean
  exact ⟨B,hB,fun r hr hr1 n _ ha ↦ raw_shell sample n (h r hr hr1 n) ha⟩

end Asymptotics.Chaining
end
