module

public import Asymptotics.Families.NormalFaceLimit
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # Recovering physical convolution parameters

Alongside the five chart coordinates, record the scaled physical width,
the Gaussian component's location and SD errors, and the root-n SD
error after removing the leading effect of the width. Rationalizing
the scale difference avoids any division by the chart width at zero.

## Deviations

The EMG location error uses the same sixth-root rate as its exponential
scale. The Bhattacharjee location error keeps the root-n rate. Both
observations and parameters are in standard normal units.
-/

@[expose] public section

open Real
namespace Asymptotics.NormalFaceFit
open Supp3BhattVarianceChart (width)

abbrev Physical := Report × ℝ × ℝ × ℝ × ℝ

noncomputable def rate (k n : ℕ) : ℝ := (√(n : ℝ)) ^ (k : ℝ)⁻¹

noncomputable def root (k : ℕ) (y : Report) : ℝ := y.2.2.1 ^ (k : ℝ)⁻¹

noncomputable def emgOutput (y : Report) (p : Point) (n : ℕ) : Physical :=
  let h := p.2.1 * p.2.2
  let σ := p.2.1 * √(1 - p.2.2 ^ 2)
  (y, rate 3 n * h, rate 3 n * (p.1 - h), (rate 3 n)^2 * (σ - 1),
    √(n : ℝ) * (σ - 1 + h^2 / 2))

noncomputable def bhattOutput (y : Report) (p : Point) (n : ℕ) : Physical :=
  let a := p.2.1 * width p.2.2
  let σ := p.2.1 * Supp3BhattVarianceChart.scale p.2.2
  (y, rate 4 n * a, √(n : ℝ) * p.1, (rate 4 n)^2 * (σ - 1),
    √(n : ℝ) * (σ - 1 + a^2 / 6))

noncomputable def emgResult (y : Report) : Physical :=
  (y, root 3 y, -root 3 y, -(root 3 y)^2 / 2, y.2.1)

noncomputable def bhattResult (y : Report) : Physical :=
  (y, root 4 y, y.1, -(root 4 y)^2 / 6, y.2.1 - (root 4 y)^4 / 72)

def Matches (k n : ℕ) (y : Report) (p : Point) : Prop :=
  y.1 = √(n : ℝ) * p.1 ∧ y.2.1 = √(n : ℝ) * (p.2.1 - 1) ∧
    y.2.2.1 = √(n : ℝ) * p.2.2^k

noncomputable def emgMap (q : Report × ℝ) : Physical :=
  let y := q.1
  let r := q.2
  let v := root 3 y
  let s := 1 + r^3 * y.2.1
  let A := -s * v^2 / (1 + √(1 - (r*v)^2))
  let L := r * y.2.1 + A
  (y, s * v, r^2 * y.1 - s * v, L, y.2.1 - r * A * (L + r * y.2.1) / 2)

noncomputable def bhattMap (q : Report × ℝ) : Physical :=
  let y := q.1
  let r := q.2
  let v := root 4 y
  let s := 1 + r^4 * y.2.1
  let d := √(1 + (r*v)^2 / 3)
  let A := -s * v^2 / (3 * d * (1 + d))
  let L := r^2 * y.2.1 + A
  (y, s * v / d, y.1, L, y.2.1 - A * (L + r^2 * y.2.1) / 2)

theorem rate_pow {k : ℕ} (hk : 0 < k) (n : ℕ) : rate k n ^ k = √(n : ℝ) :=
  Real.rpow_inv_natCast_pow (sqrt_nonneg _) hk.ne'

theorem rate_pos (k : ℕ) {n : ℕ} (hn : 0 < n) : 0 < rate k n := by
  unfold rate
  positivity

theorem root_eq {k n : ℕ} (hk : 0 < k) {y : Report} {p : Point}
    (h : Matches k n y p) (ht : 0 ≤ p.2.2) : root k y = rate k n * p.2.2 := by
  rw [root, h.2.2, Real.mul_rpow (sqrt_nonneg _) (by positivity),
    Real.pow_rpow_inv_natCast ht hk.ne']
  rfl

theorem continuous_root (k : ℕ) : Continuous (root k) :=
  continuous_snd.snd.fst.rpow_const (fun _ ↦ Or.inr (by positivity))

theorem continuous_emgMap : Continuous emgMap := by
  have h := continuous_root 3
  unfold emgMap
  dsimp only
  fun_prop (disch := intro; positivity)

theorem continuous_bhattMap : Continuous bhattMap := by
  have h := continuous_root 4
  unfold bhattMap
  dsimp only
  fun_prop (disch := intro; positivity)

theorem emg_zero (y : Report) : emgMap (y,0) = emgResult y := by
  simp [emgMap, emgResult]
  ring

theorem bhatt_zero (y : Report) : bhattMap (y,0) = bhattResult y := by
  simp [bhattMap, bhattResult]
  constructor <;> ring

private theorem emg_diff {t : ℝ} (ht : t ∈ Set.Icc (0 : ℝ) 1) (s r : ℝ) :
    -s * (r*t)^2 / (1 + √(1 - t^2)) = r^2 * (s * √(1 - t^2) - s) := by
  have hp : 0 ≤ 1 - t^2 := by nlinarith [ht.1, ht.2]
  rw [div_eq_iff (by positivity : (1 + √(1-t^2)) ≠ 0)]
  nlinarith only [congrArg (fun u ↦ r^2 * s * u) (sq_sqrt hp)]

private theorem bhatt_diff (t s r : ℝ) :
    let d := √(1 + t^2 / 3);
    -s * (r*t)^2 / (3 * d * (1 + d)) = r^2 * (s * d⁻¹ - s) := by
  dsimp only
  have hp : 0 < 1 + t^2 / 3 := by positivity
  have hd := sqrt_pos.mpr hp
  have he := sq_sqrt hp.le
  generalize √(1 + t^2 / 3) = d at hd he ⊢
  field_simp
  nlinarith only [congrArg (fun u ↦ r^2 * s * u) he]

private theorem emg_variance {t : ℝ} (ht : t ∈ Set.Icc (0 : ℝ) 1) (s : ℝ) :
    (s * √(1 - t^2))^2 + (s * t)^2 = s^2 := by
  have hp : 0 ≤ 1 - t^2 := by nlinarith [ht.1, ht.2]
  rw [mul_pow, sq_sqrt hp]
  ring

private theorem bhatt_variance (t s : ℝ) :
    (s * (√(1 + t^2 / 3))⁻¹)^2 + (s * width t)^2 / 3 = s^2 := by
  have h := congrArg (fun x ↦ s^2 * x) (Supp3BhattVarianceChart.variance_identity t)
  unfold Supp3BhattVarianceChart.scale at h
  nlinarith only [h]

theorem emg_identity {n : ℕ} (hn : 0 < n) {y : Report} {p : Point}
    (h : Matches 3 n y p) (ht : p.2.2 ∈ Set.Icc (0 : ℝ) 1) :
    emgMap (y, (rate 3 n)⁻¹) = emgOutput y p n := by
  have hr := rate_pos 3 hn
  have hs : 1 + (rate 3 n)⁻¹^3 * y.2.1 = p.2.1 := by
    rw [h.2.1, ← rate_pow (by decide : 0 < 3)]
    field_simp
    ring
  dsimp only [emgMap, emgOutput]
  rw [hs, root_eq (by decide : 0 < 3) h ht.1, inv_mul_cancel_left₀ hr.ne', emg_diff ht,
    h.1, h.2.1, ← rate_pow (by decide : 0 < 3)]
  simp only [Prod.mk.injEq, true_and]
  refine ⟨by ring, ?_, ?_, ?_⟩
  · field_simp
  · field_simp
    ring
  · generalize he : √(1 - p.2.2^2) = d
    have hv := emg_variance ht p.2.1
    rw [he] at hv
    field_simp
    nlinarith only [hv]

theorem bhatt_identity {n : ℕ} (hn : 0 < n) {y : Report} {p : Point}
    (h : Matches 4 n y p) (ht : 0 ≤ p.2.2) :
    bhattMap (y, (rate 4 n)⁻¹) = bhattOutput y p n := by
  have hr := rate_pos 4 hn
  have hs : 1 + (rate 4 n)⁻¹^4 * y.2.1 = p.2.1 := by
    rw [h.2.1, ← rate_pow (by decide : 0 < 4)]
    field_simp
    ring
  dsimp only [bhattMap, bhattOutput, Supp3BhattVarianceChart.scale]
  rw [hs, root_eq (by decide : 0 < 4) h ht, inv_mul_cancel_left₀ hr.ne', bhatt_diff,
    h.1, h.2.1, ← rate_pow (by decide : 0 < 4)]
  simp only [Prod.mk.injEq, true_and]
  refine ⟨?_, ?_, ?_⟩
  · unfold width Supp3BhattVarianceChart.scale
    ring
  · generalize (√(1 + p.2.2^2 / 3))⁻¹ = d
    field_simp
    ring
  · generalize he : (√(1 + p.2.2^2 / 3))⁻¹ = d
    have hv := bhatt_variance p.2.2 p.2.1
    rw [he] at hv
    field_simp
    nlinarith only [hv]

end Asymptotics.NormalFaceFit
