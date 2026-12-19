module

public import Asymptotics.Chaining.EnergyPeeling
public import Asymptotics.Families.GB2CubicShiftTail

set_option linter.style.header false

/-! # Peeling the translated smoothing layer

On the ball m² + t³ ≤ U/n, both the join shift and the width fit in
the moving rectangle of radius (U/n)^(1/3). Its fourth moment coefficient
is of order U². This gives a summable bound over dyadic losses U.

## Deviations

The width is nonnegative. The result controls outer probabilities
throughout a fixed neighborhood of the sharp face.
-/

public section
open Real Filter Topology MeasureTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift Chaining

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

private theorem moment_bound (hA : 0 < A) (hB : 0 < B)
    {n : ℕ} {r U : ℝ} (hr : 0 < r) (hr' : r ≤ 1) (hu : 1 ≤ U) (he : n * r ^ 3 = U) :
    moment A B r n ≤ (16 * (lip^2 * varianceBound A B) + 3 * varianceBound A B ^ 2)*U^2 := by
  have hv := vb_nonneg hA hB
  have hh : n * r^5 ≤ U^2 := calc
    _ = n * r^3 * r^2 := by ring
    _ ≤ U * 1 := by rw [he]; gcongr; nlinarith
    _ ≤ U^2 := by nlinarith
  unfold moment
  rw [show 3*(n:ℝ)^2*(r^3*varianceBound A B)^2 = 3*U^2*varianceBound A B^2 by rw [← he]; ring]
  linarith only [mul_le_mul_of_nonneg_right hh (by positivity : 0 ≤ lip^2 * varianceBound A B)]

private theorem layer_tail (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {c : ℝ} (hc : 0 < c) :
    ∃ K : ℝ, 0 ≤ K ∧ ∀ n : ℕ, 0 < n → ∀ U : ℝ, 1 ≤ U → U/n ≤ 1 →
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ U/n ∧
        c*U ≤ |fluctuation s n ω z.1 z.2|} ≤ ENNReal.ofReal (K/U) := by
  obtain ⟨C,hC,h⟩ := moving_tail hA hB s
  let D := Metric.diam rectangle
  have hd : 0 ≤ D := Metric.diam_nonneg
  let V := 16 * (lip^2 * varianceBound A B) + 3 * varianceBound A B ^ 2
  have hv := vb_nonneg hA hB
  have hV : 0 ≤ V := by unfold V; positivity
  refine ⟨D * (V * C.toReal) / c^4,by positivity,?_⟩
  intro n hn U hu hb
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hu' := one_pos.trans_le hu
  let r := (U/n)^((3:ℝ)⁻¹)
  have hr : 0 < r := by unfold r; positivity
  have he : r^3 = U/n := by
    unfold r
    rw [← rpow_mul_natCast (by positivity)]
    norm_num
  have hr' : r ≤ 1 := le_of_not_gt fun h' ↦ (not_lt_of_ge (he.le.trans hb))
    (one_lt_pow₀ h' (by decide))
  have hnr : n * r^3 = U := by rw [he,mul_div_cancel₀ _ hn'.ne']
  refine (measure_mono ?_).trans ((h n r hr D hd _ (mul_pos hc hu')).trans ?_)
  · rintro ω ⟨⟨m,t⟩,hz,he'⟩
    change m^2 + (t:ℝ)^3 ≤ U/n at hz
    have ht : 0 ≤ (t:ℝ) := t.property
    have hm : |m| ≤ r := by
      apply le_of_sq_le_sq _ hr.le
      rw [sq_abs]
      nlinarith only [hz,he,pow_nonneg ht 3,mul_le_mul_of_nonneg_left hr' (sq_nonneg r)]
    have ht' : (t:ℝ) ≤ r := le_of_not_gt fun htt ↦
      (not_lt_of_ge (show (t:ℝ)^3 ≤ r^3 by linarith [sq_nonneg m]))
        (pow_lt_pow_left₀ htt hr.le (by decide))
    obtain ⟨p,_,_,hp,_⟩ := represent s n ω hr ((div_le_one hr).mpr hm) ⟨ht,ht'⟩
    obtain ⟨_,q,_,_,hq⟩ := represent (m := 0) s n ω hr (by simp) ⟨le_rfl,hr.le⟩
    refine ⟨p,q,Metric.dist_le_diam_of_mem compact_rectangle.isBounded p.property q.property,?_⟩
    rw [hp,hq]
    simpa [fluctuation] using he'
  · have hm : moment A B r n ≤ V*U^2 := moment_bound hA hB hr hr' hu hnr
    refine (ENNReal.div_le_div (mul_le_mul' le_rfl (mul_le_mul'
      (ENNReal.ofReal_le_ofReal hm) le_rfl)) le_rfl).trans ?_
    calc
      _ = ENNReal.ofReal (D * (V*U^2 * C.toReal) / (c*U)^4) := by
        rw [ENNReal.ofReal_div_of_pos (by positivity), ENNReal.ofReal_mul hd,
          ENNReal.ofReal_mul (by positivity : 0 ≤ V*U^2), ENNReal.ofReal_toReal hC]
      _ ≤ _ := by
        apply ENNReal.ofReal_le_ofReal
        rw [show D * (V*U^2 * C.toReal) / (c*U)^4 = D * (V*C.toReal) / c^4 / U^2 by field_simp]
        gcongr
        nlinarith

theorem layer_bound (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {c : ℝ} (hc : 0 < c) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ z : ℝ × Ici (0:ℝ), z.1^2 + (z.2:ℝ)^3 ≤ 1/2 ∧
        2*c * max M (n*(z.1^2 + (z.2:ℝ)^3)) ≤ |fluctuation s n ω z.1 z.2|} < η := by
  obtain ⟨K,hK,h⟩ := layer_tail hA hB s hc
  exact energy_peeling (D := fun z : ℝ × Ici (0:ℝ) ↦ z.1^2 + (z.2:ℝ)^3)
    (E := fun n ω z ↦ |fluctuation s n ω z.1 z.2|) one_pos hc hK h hη

end Asymptotics.GB2Cubic
end
