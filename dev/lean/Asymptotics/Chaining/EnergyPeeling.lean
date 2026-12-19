module

public import Asymptotics.Families.TailShell

set_option linter.style.header false

/-! # Peeling by the size of a likelihood loss

If the chance of exceeding a linear threshold on a ball of rescaled
loss U is at most C/U, one additive constant gives a simultaneous
bound throughout a fixed neighborhood. The loss can combine different
powers in different coordinates.

## Deviations

The hypotheses only concern positive sample sizes and balls with
rescaled loss at least one. Events are bounded in outer probability.
-/

public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal
namespace Asymptotics.Chaining

theorem energy_peeling {Ω Z : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : Z → ℝ} {E : ℕ → Ω → Z → ℝ} {b c C : ℝ}
    (hb : 0 < b) (hc : 0 < c) (hC : 0 ≤ C)
    (tail : ∀ n : ℕ, 0 < n → ∀ U : ℝ, 1 ≤ U → U / n ≤ b →
      P {ω | ∃ z, D z ≤ U / n ∧ c * U ≤ E n ω z} ≤ ENNReal.ofReal (C / U))
    {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ z, D z ≤ b / 2 ∧ 2*c * max M (n * D z) ≤ E n ω z} < η := by
  have ht : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (C/M) * 2) atTop (𝓝 0) := by
    have hh := (ENNReal.continuous_mul_const (by norm_num : (2:ℝ≥0∞) ≠ ∞)).tendsto
      (ENNReal.ofReal 0)
    simpa [Function.comp_def] using hh.comp (ENNReal.tendsto_ofReal
      (tendsto_const_nhds.div_atTop tendsto_id : Tendsto (fun x : ℝ ↦ C/x) atTop (𝓝 0)))
  obtain ⟨M,hM,hsmall⟩ := ((eventually_ge_atTop (1:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη))).exists
  have hm : 0 < M := one_pos.trans_le hM
  refine ⟨M,hm,?_⟩
  have hlim : Tendsto (fun n : ℕ ↦ M/n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop 0,hlim.eventually (gt_mem_nhds hb)] with n hn hmn
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  let U (j : ℕ) := M * 2^j
  let Bad (j : ℕ) := {ω | U j / n ≤ b ∧ ∃ z, D z ≤ U j / n ∧ c * U j ≤ E n ω z}
  have hBad (j) : P (Bad j) ≤ ENNReal.ofReal (C/M) * (2⁻¹ : ℝ≥0∞)^j := by
    by_cases hj : U j / n ≤ b
    · have hu : 1 ≤ U j := one_le_mul_of_one_le_of_one_le hM (one_le_pow₀ (by norm_num))
      refine (measure_mono (s := Bad j) (fun _ h ↦ h.2)).trans ((tail n hn _ hu hj).trans_eq ?_)
      rw [show C / U j = C / M * (2⁻¹ : ℝ)^j by unfold U; rw [inv_pow]; field_simp,
        ENNReal.ofReal_mul (by positivity),
        ENNReal.ofReal_pow (by positivity), ENNReal.ofReal_inv_of_pos (by norm_num)]
      norm_num
    · simp [Bad,hj]
  have hu : P (⋃ j, Bad j) < η := calc
    _ ≤ ∑' j, P (Bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ENNReal.ofReal (C/M) * (2⁻¹ : ℝ≥0∞)^j := tsum_le_tsum hBad
    _ = ENNReal.ofReal (C/M) * 2 := by rw [ENNReal.tsum_mul_left, ENNReal.tsum_geometric_two]
    _ < η := hsmall
  refine lt_of_le_of_lt (measure_mono ?_) hu
  rintro ω ⟨z,hz,he⟩
  let x := n * D z
  have hh : ∃ j, U j / n ≤ b ∧ x ≤ U j ∧ U j ≤ 2 * max M x := by
    by_cases hx : x ≤ M
    · exact ⟨0,by simpa [U] using hmn.le,by simpa [U],by simp [U]; linarith [le_max_left M x]⟩
    obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near
      ((one_le_div hm).mpr (le_of_not_ge hx)) (by norm_num : (1:ℝ) < 2)
    have hh : U (j+1) ≤ 2 * x := by
      unfold U
      rw [pow_succ]
      linarith only [(le_div_iff₀ hm).mp hj]
    refine ⟨j+1,(div_le_iff₀ hn').mpr (hh.trans ?_),?_,hh.trans (by gcongr; apply le_max_right)⟩
    · unfold x
      linarith only [mul_le_mul_of_nonneg_left hz hn'.le]
    · exact ((div_lt_iff₀ hm).mp hj').le.trans_eq (mul_comm _ _)
  obtain ⟨j,hj,hx,hy⟩ := hh
  exact mem_iUnion.mpr ⟨j,hj,z,(le_div_iff₀ hn').mpr ((mul_comm _ _).le.trans hx),
    (mul_le_mul_of_nonneg_left hy hc.le).trans ((by ring : c * (2 * max M x) =
      2*c * max M x).le.trans he)⟩

end Asymptotics.Chaining
end
