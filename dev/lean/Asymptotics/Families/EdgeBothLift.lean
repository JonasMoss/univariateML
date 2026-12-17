module

public import Asymptotics.Families.EdgeBothFit

set_option linter.style.header false

/-! # Lifting edge coordinates with both moments held

On each bounded scaled window, the differentiable chart moves by at
most a constant times the physical edge displacement. Thus the regular
coordinates vanish even after multiplication by the square root of n.

## Deviations

The tolerance is uniform on each fixed window for sufficiently large n.
The shape inequality is separate. At the lower bound some graph values
can violate that inequality.
-/

public section

open Real Filter Topology
namespace Asymptotics.ThinEdge

variable {v c : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}

theorem BothChart.lifts (h : BothChart v S G) (hc : 0 < c) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧
      ∀ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B →
        (∃ w : JointParam, S (D / (n * c)) (A / n) (jointTrial v n w) ∧ ‖w‖ ≤ e n) ∧
        ∀ w : JointParam, ‖w‖ ≤ B → S (D / (n * c)) (A / n) (jointTrial v n w) → ‖w‖ ≤ e n := by
  have ht : Tendsto (fun n : ℕ ↦ sqrt (sqrt n)) atTop atTop :=
    tendsto_sqrt_atTop.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have he := ht.inv_tendsto_atTop
  refine ⟨_, he, ?_⟩
  intro B hB
  let M := B / c + B
  obtain ⟨K, hK, hb⟩ := (h.2.1.differentiableAt one_ne_zero).isBigO_sub.exists_pos
  have hp : ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint v).truth),
      ‖G p.1 - (jointPoint v).truth‖ ≤ K * ‖p.1‖ := by
    filter_upwards [(continuous_fst.tendsto ((0, 0), (jointPoint v).truth)).eventually hb.bound]
      with p hp
    simpa only [show G 0 = (jointPoint v).truth from h.1,
      show ((0, 0) : ℝ × ℝ) = 0 from rfl, sub_zero] using hp
  filter_upwards [eventually_gt_atTop 0, line_window hc B (hp.and h.2.2),
    he.eventually (gt_mem_nhds hB), ht.eventually (eventually_ge_atTop (K * M))]
    with n hn hg hsmall hlarge D A hD ha hA
  let x := (D / (n * c), A / n)
  have hn' : 0 < (n : ℝ) := by positivity
  have hs : 0 < sqrt n := by positivity
  have hx : ‖x‖ ≤ M / n := by
    simp only [x, Prod.norm_def, Real.norm_eq_abs, max_le_iff]
    constructor
    · rw [abs_div, abs_of_pos (mul_pos hn' hc), mul_comm (n : ℝ) c, ← div_div]
      exact div_le_div_of_nonneg_right ((div_le_div_of_nonneg_right hD hc.le).trans
        (le_add_of_nonneg_right hB.le)) hn'.le
    · rw [abs_of_nonneg (by positivity : 0 ≤ A / n)]
      exact div_le_div_of_nonneg_right (hA.trans (le_add_of_nonneg_left (by positivity))) hn'.le
  have hlocal := hg D A hD ha hA
  let z := sqrt n • (G x - (jointPoint v).truth)
  have hz : ‖z‖ ≤ (sqrt (sqrt n))⁻¹ := by
    have h₁ := (hlocal 0 (by simpa using hB.le)).1
    unfold z
    rw [norm_smul, Real.norm_eq_abs, abs_of_pos hs]
    apply (mul_le_mul_of_nonneg_left (h₁.trans (mul_le_mul_of_nonneg_left hx hK.le)) hs.le).trans
    calc
      _ = K * M / sqrt n := by field_simp; rw [sq_sqrt hn'.le, mul_comm]
      _ ≤ sqrt (sqrt n) / sqrt n := div_le_div_of_nonneg_right hlarge hs.le
      _ = _ := by
        have hq : 0 < sqrt (sqrt n) := by positivity
        field_simp
        rw [sq_sqrt hs.le]
  have hf (w : JointParam) (hw : ‖w‖ ≤ B) :
      S x.1 x.2 (jointTrial v n w) ↔ jointTrial v n w = G x :=
    (hlocal w hw).2 (div_nonneg ha hn'.le)
  constructor
  · refine ⟨z, (hf z (hz.trans hsmall.le)).mpr ?_, hz⟩
    unfold z
    rw [jointTrial, inv_smul_smul₀ hs.ne', add_sub_cancel]
  · intro w hw hw'
    have hwz : z = w := by
      unfold z
      rw [← (hf w hw).mp hw', jointTrial, add_sub_cancel_left, smul_inv_smul₀ hs.ne']
    exact hwz ▸ hz

end Asymptotics.ThinEdge
