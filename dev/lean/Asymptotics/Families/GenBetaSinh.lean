module

public import Asymptotics.Families.GenBetaGammaFaceChart
public import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Global Taylor bounds for the log of the hyperbolic sinc

The adjusted rate absorbs the linear term of the log kernel. For the
remaining correction the first two nonconstant terms in the power are
quadratic and quartic. Differential inequalities give one-sided bounds
on the whole half-line, so the argument can depend on an unbounded
observation.

## Deviations

Only nonnegative powers and positive log distances are needed. The
bounds are deterministic, before integrating or normalizing the kernel.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaGammaFaceChart

noncomputable section

private theorem nonneg_from_slope {f g : ℝ → ℝ} (h0 : f 0 = 0)
    (hd : ∀ x : ℝ, HasDerivAt f (g x) x)
    (hp : ∀ x : ℝ, 0 ≤ x → 0 ≤ g x) {x : ℝ} (hx : 0 ≤ x) : 0 ≤ f x := by
  have hm : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
    · exact fun y _ ↦ (hd y).continuousAt.continuousWithinAt
    · exact fun y _ ↦ (hd y).differentiableAt.differentiableWithinAt
    intro y hy
    rw [(hd y).deriv]
    exact hp y (interior_subset hy)
  simpa only [h0] using hm (show 0 ∈ Ici (0:ℝ) from le_rfl) hx hx

private def A (t : ℝ) := t * cosh t - sinh t
private def B (t : ℝ) := t ^ 2 / 3 * sinh t - A t
private def C (t : ℝ) := t ^ 4 / 45 * sinh t - B t
private def D (t : ℝ) := t ^ 6 / 405 * sinh t - C t

private theorem deriv_A (t : ℝ) : HasDerivAt A (t * sinh t) t := by
  convert ((hasDerivAt_id' t).mul (hasDerivAt_cosh t)).sub (hasDerivAt_sinh t) using 1
  · rfl
  ring

private theorem deriv_B (t : ℝ) : HasDerivAt B (t / 3 * A t) t := by
  convert ((((hasDerivAt_id' t).pow 2).div_const 3).mul
    (hasDerivAt_sinh t)).sub (deriv_A t) using 1
  · rfl
  unfold A
  simp only [Pi.pow_apply]
  ring

private theorem deriv_C (t : ℝ) :
    HasDerivAt C (t ^ 3 / 45 * A t + t / 3 * B t) t := by
  convert ((((hasDerivAt_id' t).pow 4).div_const 45).mul
    (hasDerivAt_sinh t)).sub (deriv_B t) using 1
  · rfl
  unfold B A
  simp only [Pi.pow_apply]
  ring

private theorem deriv_D (t : ℝ) :
    HasDerivAt D (t ^ 6 / 405 * cosh t + t ^ 3 / 45 * B t + t / 3 * C t) t := by
  convert ((((hasDerivAt_id' t).pow 6).div_const 405).mul
    (hasDerivAt_sinh t)).sub (deriv_C t) using 1
  · rfl
  unfold C B
  simp only [Pi.pow_apply]
  ring

private theorem A_nonneg {t : ℝ} (ht : 0 ≤ t) : 0 ≤ A t :=
  nonneg_from_slope (by simp [A]) deriv_A (fun _ hx ↦ mul_nonneg hx (sinh_nonneg_iff.mpr hx)) ht

private theorem B_nonneg {t : ℝ} (ht : 0 ≤ t) : 0 ≤ B t :=
  nonneg_from_slope (by simp [B, A]) deriv_B
    (fun _ hx ↦ mul_nonneg (by positivity) (A_nonneg hx)) ht

private theorem C_nonneg {t : ℝ} (ht : 0 ≤ t) : 0 ≤ C t :=
  nonneg_from_slope (by simp [C, B, A]) deriv_C
    (fun _ hx ↦ add_nonneg (mul_nonneg (by positivity) (A_nonneg hx))
      (mul_nonneg (by positivity) (B_nonneg hx))) ht

private theorem D_nonneg {t : ℝ} (ht : 0 ≤ t) : 0 ≤ D t :=
  nonneg_from_slope (by simp [D, C, B, A]) deriv_D
    (fun x hx ↦ add_nonneg (add_nonneg (mul_nonneg (by positivity) (cosh_pos x).le)
      (mul_nonneg (by positivity) (B_nonneg hx))) (mul_nonneg (by positivity) (C_nonneg hx))) ht

theorem correction_bounds {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ correction x ∧ correction x ≤ x / 2 := by
  rcases hx.eq_or_lt with h | h
  · simp [← h, correction]
  rw [correction, ite_eq_right h.ne']
  have ht := half_pos h
  have hs : 1 ≤ sinh (x / 2) / (x / 2) :=
    (one_le_div ht).mpr (self_le_sinh_iff.mpr ht.le)
  refine ⟨log_nonneg hs, (log_le_iff_le_exp (zero_lt_one.trans_le hs)).mpr ?_⟩
  rw [div_le_iff₀ ht, ← cosh_add_sinh]
  have ha := A_nonneg ht.le
  unfold A at ha
  nlinarith [mul_nonneg ht.le (sinh_nonneg_iff.mpr ht.le)]

private theorem corr_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt correction (A (x / 2) / (x * sinh (x / 2))) x := by
  have ht := half_pos hx
  have hs := sinh_pos_iff.mpr ht
  have hd := (hasDerivAt_id' x).div_const 2
  have h := ((hd.sinh).div hd ht.ne').log (div_pos hs ht).ne'
  have h' : HasDerivAt (fun t ↦ log (sinh (t/2)/(t/2))) (A (x/2) / (x * sinh (x/2))) x := by
    convert h using 1
    simp only [Pi.div_apply]
    unfold A
    field_simp
  apply h'.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hx] with y hy
  exact ite_eq_right (ne_of_gt hy)

theorem correction_continuousOn : ContinuousOn correction (Ici 0) := by
  intro x hx
  rcases (show 0 ≤ x from hx).eq_or_lt with h | h
  · subst x
    rw [ContinuousWithinAt, show correction 0 = 0 by simp [correction]]
    have ht : Tendsto (fun y : ℝ ↦ y / 2) (𝓝[Ici 0] 0) (𝓝 0) := by
      simpa using ((continuous_id.div_const (2 : ℝ)).continuousWithinAt
        (x := (0 : ℝ)) (s := Ici 0)).tendsto
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (eventually_mem_nhdsWithin.mono fun _ hy ↦ (correction_bounds hy).1)
      (eventually_mem_nhdsWithin.mono fun _ hy ↦ (correction_bounds hy).2)
  exact (corr_deriv h).continuousAt.continuousWithinAt

private theorem nonneg_on_ray {f : ℝ → ℝ} (h0 : f 0 = 0) (hc : ContinuousOn f (Ici 0))
    (hd : ∀ x : ℝ, 0 < x → ∃ v : ℝ, HasDerivAt f v x ∧ 0 ≤ v)
    {x : ℝ} (hx : 0 ≤ x) : 0 ≤ f x := by
  have hm : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _) hc
    · intro y hy
      rw [interior_Ici] at hy
      obtain ⟨_, hv, _⟩ := hd y hy
      exact hv.differentiableAt.differentiableWithinAt
    intro y hy
    rw [interior_Ici] at hy
    obtain ⟨_, hv, hp⟩ := hd y hy
    rwa [hv.deriv]
  simpa only [h0] using hm (show 0 ∈ Ici (0:ℝ) from le_rfl) hx hx

theorem correction_upper {x : ℝ} (hx : 0 ≤ x) :
    correction x ≤ x ^ 2 / 24 := by
  rw [← sub_nonneg]
  refine nonneg_on_ray (f := fun t ↦ t ^ 2 / 24 - correction t) (by simp [correction])
    (ContinuousOn.sub (by fun_prop) correction_continuousOn) ?_ hx
  intro y hy
  refine ⟨_, (((hasDerivAt_id' y).pow 2).div_const 24).sub (corr_deriv hy), ?_⟩
  rw [sub_nonneg, div_le_iff₀ (mul_pos hy (sinh_pos_iff.mpr (half_pos hy)))]
  have hb := B_nonneg (half_pos hy).le
  unfold B at hb
  linarith only [hb]

theorem correction_lower {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ correction x - x ^ 2 / 24 + x ^ 4 / 2880 := by
  refine nonneg_on_ray (f := fun t ↦ correction t - t ^ 2 / 24 + t ^ 4 / 2880)
    (by simp [correction])
    ((correction_continuousOn.sub (by fun_prop)).add (by fun_prop)) ?_ hx
  intro y hy
  refine ⟨_, ((corr_deriv hy).sub (((hasDerivAt_id' y).pow 2).div_const 24)).add
    (((hasDerivAt_id' y).pow 4).div_const 2880), ?_⟩
  rw [sub_add, sub_nonneg, le_div_iff₀ (mul_pos hy (sinh_pos_iff.mpr (half_pos hy)))]
  have hc := C_nonneg (half_pos hy).le
  unfold C B at hc
  linarith only [hc]

theorem correction_upper_six {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ x ^ 6 / 155520 - (correction x - x ^ 2 / 24 + x ^ 4 / 2880) := by
  refine nonneg_on_ray
    (f := fun t ↦ t ^ 6 / 155520 - (correction t - t ^ 2 / 24 + t ^ 4 / 2880))
    (by simp [correction]) (ContinuousOn.sub (by fun_prop)
      ((correction_continuousOn.sub (by fun_prop)).add (by fun_prop))) ?_ hx
  intro y hy
  refine ⟨_, (((hasDerivAt_id' y).pow 6).div_const 155520).sub
    (((corr_deriv hy).sub (((hasDerivAt_id' y).pow 2).div_const 24)).add
     (((hasDerivAt_id' y).pow 4).div_const 2880)), ?_⟩
  rw [sub_nonneg, sub_add, sub_le_iff_le_add,
    div_le_iff₀ (mul_pos hy (sinh_pos_iff.mpr (half_pos hy)))]
  have hd := D_nonneg (half_pos hy).le
  unfold D C B at hd
  linarith only [hd]

theorem correction_quadratic {x : ℝ} (hx : 0 ≤ x) :
    |correction x - x ^ 2 / 24| ≤ x ^ 4 / 2880 := by
  rw [abs_of_nonpos (by linarith only [correction_upper hx])]
  linarith only [correction_lower hx]

theorem correction_quartic {x : ℝ} (hx : 0 ≤ x) :
    |correction x - x ^ 2 / 24 + x ^ 4 / 2880| ≤ x ^ 6 := by
  rw [abs_of_nonneg (correction_lower hx)]
  linarith only [correction_upper_six hx, show 0 ≤ x ^ 6 by positivity]

end
end Asymptotics.GenBetaGammaFaceChart
end
