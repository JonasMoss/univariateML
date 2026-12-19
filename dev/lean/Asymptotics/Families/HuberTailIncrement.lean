module

public import Asymptotics.Families.HuberTailWidth

set_option linter.style.header false

/-! # Mean square increments in the compactified tail coordinate

## Deviations

Location and scale stay fixed. Width zero denotes the normal face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous radius radius_pos radius_limit near width_near best best_max outcome)

variable {b : ℕ → ℝ} {T u v : ℝ}
variable {a K : ℝ} {n : ℕ}
local notation "N" => gaussianReal 0 1

theorem bump_le {c d : ℝ} (h : c ≤ d) (z : ℝ) : bump d z ≤ bump c z := by
  unfold bump
  gcongr

theorem raw_nonneg (a u z : ℝ) : 0 ≤ raw a u z := by
  unfold raw bump
  split <;> positivity

theorem raw_mono (ha : 0 < a) (huv : u ≤ v) (z : ℝ) : raw a u z ≤ raw a v z := by
  by_cases hu : 0 < u
  · simpa [raw,hu,hu.trans_le huv] using bump_le (cut_mono ha hu huv) z
  simpa [raw,hu] using raw_nonneg a v z

private theorem bump_diff {c d : ℝ} (h : c ≤ d) (z : ℝ) :
    (bump c z - bump d z)^2 ≤ (2 * (d-c)^2) * bump c z := by
  let x := max (|z|-c) 0
  let y := max (|z|-d) 0
  have hy : 0 ≤ y := le_max_right _ _
  have hxy : y ≤ x := max_le_max (by linarith) le_rfl
  have hx : 0 ≤ x := hy.trans hxy
  have hd : x - y ≤ d-c := by
    have := le_max_left (|z|-d) (0:ℝ)
    unfold x y
    rw [sub_le_iff_le_add]
    exact max_le (by linarith) (add_nonneg (sub_nonneg.mpr h) (le_max_right _ _))
  have hh : bump c z - bump d z ≤ (d-c)*x := by
    change x^2/2 - y^2/2 ≤ _
    nlinarith only [mul_le_mul_of_nonneg_right hd hx,sq_nonneg (x-y)]
  refine (pow_le_pow_left₀ (sub_nonneg.mpr (bump_le h z)) hh 2).trans_eq ?_
  change _ = _ * (x^2/2)
  ring

private theorem near_diff (ha : 0 < a) (hu : 0 < u) (h : u ≤ v) (h' : v ≤ 2 * u) :
    cutoff a (shift u) - cutoff a (shift v) ≤ 6*(v-u)/(v*a) := by
  have hv := hu.trans_le h
  have hl := log_le_sub_one_of_pos (div_pos hv hu)
  rw [log_div hv.ne' hu.ne',show v / u - 1 = (v-u)/u by field_simp] at hl
  have hh : (log v-log u)*v ≤ 2*(v-u) := by
    have hp := sub_nonneg.mpr (log_le_log hu h)
    nlinarith [mul_le_mul_of_nonneg_left h' hp, (le_div_iff₀ hu).mp hl]
  unfold cutoff shift
  field_simp
  linarith

theorem ordered_increment (hg : Good a T n K) (hK : 0 < K) (hu : 0 ≤ u)
    (h : u ≤ v) (hvT : v ≤ T) :
    (n:ℝ) * (∫ z, (raw a v z - raw a u z)^2 ∂N) ≤ 72*K*T*(v-u)^2 := by
  rcases (hu.trans h).eq_or_lt with h0|hv
  · have he := le_antisymm h (h0.ge.trans hu)
    simp [he]
  have hi : MemLp (raw a v) 2 N := by
    unfold raw; simpa [hv] using bump_memLp (zero_lt_one.trans_le (hg.cut v hv hvT))
  have hc : 0 ≤ T := hv.le.trans hvT
  rcases le_or_gt (2*u) v with hfar|hnear
  · have hle : (∫ z,(raw a v z - raw a u z)^2 ∂N) ≤ ∫ z,raw a v z ^ 2 ∂N := by
      refine integral_mono_of_nonneg (ae_of_all _ fun z ↦ sq_nonneg _) hi.integrable_sq ?_
      filter_upwards with z
      exact pow_le_pow_left₀ (sub_nonneg.mpr (raw_mono hg.pos h z))
        (sub_le_self _ (raw_nonneg a u z)) _
    refine ((mul_le_mul_of_nonneg_left hle (Nat.cast_nonneg n)).trans
      (hg.two v hv hvT)).trans ?_
    calc
      _ = K * v * v^2 := by ring
      _ ≤ K * T * (2*(v-u))^2 := by gcongr; linarith
      _ ≤ _ := by nlinarith only [show 0 ≤ K*T*(v-u)^2 by positivity]
  have hu' : 0 < u := by linarith
  let d := cutoff a (shift u) - cutoff a (shift v)
  have hd : 0 ≤ d := sub_nonneg.mpr (cut_mono hg.pos hu' h)
  have hle : (∫ z,(raw a v z - raw a u z)^2 ∂N) ≤ ∫ z,2*d^2*raw a v z ∂N := by
    refine integral_mono_of_nonneg (ae_of_all _ fun z ↦ sq_nonneg _)
      ((hi.integrable (by norm_num)).const_mul _) ?_
    filter_upwards with z
    simpa only [raw,ite_eq_left hu',ite_eq_left hv,d] using bump_diff (cut_mono hg.pos hu' h) z
  rw [integral_const_mul] at hle
  refine (mul_le_mul_of_nonneg_left hle (Nat.cast_nonneg n)).trans ?_
  rw [mul_left_comm]
  calc
    _ ≤ 2 * d^2 * (K*v^3*a^2) := mul_le_mul_of_nonneg_left (hg.one v hv hvT) (by positivity)
    _ ≤ 2 * (6*(v-u)/(v*a))^2 * (K*v^3*a^2) := by
      gcongr
      exact near_diff hg.pos hu' h hnear.le
    _ = 72*K*v*(v-u)^2 := by have := hg.pos; field_simp; ring
    _ ≤ _ := by gcongr

end
end Asymptotics.HuberTail
end
