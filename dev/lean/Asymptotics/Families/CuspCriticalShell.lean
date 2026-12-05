module

public import Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real Set MeasureTheory Filter Topology ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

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
  obtain ⟨C,hC,hbound⟩ := scalar_power_shell_tail (q:=3/2) (by norm_num) sample
  refine ⟨C.toReal*(4*L),by positivity,?_⟩
  intro r hr hr1 n a ha
  by_cases hn : n=0
  · subst n
    simp [ha.not_ge]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  let f : Metric.closedBall (0:ℝ) 1 → X → ℝ :=
    fun t x ↦ ℓ x (θ+r*(t:ℝ))-ℓ x θ
  let M : ℝ≥0 := ⟨4*L*Cusp.criticalGauge r,mul_nonneg (by positivity) (Cusp.criticalGauge_pos hr (by linarith)).le⟩
  have hf (t : Metric.closedBall (0:ℝ) 1) : Measurable (f t) := (hm _).sub (hm _)
  have hF (t : Metric.closedBall (0:ℝ) 1) : MemLp (f t) 2 ν := hLp _
  have hi (s t : Metric.closedBall (0:ℝ) 1) :
      (∫ x, (f s x-f t x)^2 ∂ν) ≤ (M:ℝ)*dist s t^(3/2:ℝ) := by
    by_cases hst : s=t
    · simp [hst]
    have he (x : X) : f s x-f t x=ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)) := by dsimp [f]; ring
    simp_rw [he]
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
  have hcont (n : ℕ) (w : Ω) : Continuous (fun t ↦ empiricalProcess sample f n t w) := by
    unfold empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    let g : Metric.closedBall (0:ℝ) 1 → ℝ := fun t ↦ θ+r*(t:ℝ)
    have hg : Continuous g := continuous_const.add (continuous_subtype_val.const_mul r)
    exact (((hobs (sample.obs i w)).comp hg).sub continuous_const).sub (hmean.comp hg)
  have hz (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by simp [f]
  have ht := hbound f M hf hF hi hcont hz n (a/sqrt (n:ℝ)) (by positivity)
  refine (measure_mono ?_).trans (ht.trans ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    let u : Metric.closedBall (0:ℝ) 1 := ⟨(t-θ)/r,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hr]
      exact (div_le_one hr).mpr htr⟩
    have hu : θ+r*(u:ℝ)=t := by dsimp [u]; field_simp; ring
    intro hbad
    have hh := hbad u
    have he : empiricalProcess sample f n u w =
        (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp [empiricalProcess,normalizedScore,f,hu,smul_eq_mul]
    rw [he] at hh
    have he' := (mul_le_mul_of_nonneg_left hwt (inv_nonneg.mpr (sqrt_nonneg (n:ℝ)))).trans
      (le_abs_self _)
    rw [div_eq_inv_mul] at hh
    exact (not_lt_of_ge he') hh
  · have hM : (M:ℝ≥0∞)=ENNReal.ofReal (4*(L:ℝ)*Cusp.criticalGauge r) := by
      rw [← ENNReal.ofReal_coe_nnreal]
      rfl
    rw [hM,← ENNReal.ofReal_toReal hC.ne,← ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ← ENNReal.ofReal_pow (by positivity : 0≤a/sqrt (n:ℝ)),
      ← ENNReal.ofReal_div_of_pos (by positivity : 0<(a/sqrt (n:ℝ))^2)]
    apply ENNReal.ofReal_le_ofReal
    rw [div_pow,sq_sqrt hn0.le]
    rw [ENNReal.toReal_ofReal ENNReal.toReal_nonneg]
    field_simp [ha.ne',hn0.ne']
    <;> try rfl <;> ring

end Asymptotics.Chaining
end
