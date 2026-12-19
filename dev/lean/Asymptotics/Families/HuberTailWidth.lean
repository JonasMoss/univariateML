module

public import Asymptotics.Families.HuberTailVector
public import Asymptotics.Families.HuberGaussianWindow

set_option linter.style.header false

/-! # Compactifying the moving normal cutoff

## Deviations

The base cutoff satisfies the scalar tail normalization. On each fixed
width interval, the estimates hold for all sufficiently large sample sizes.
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

def shift (u : ℝ) := -3 * log u

theorem shift_anti (hu : 0 < u) (huv : u ≤ v) : shift v ≤ shift u :=
  mul_le_mul_of_nonpos_left (log_le_log hu huv) (by norm_num)

theorem exp_shift (hu : 0 < u) : exp (-shift u) = u^3 := by
  rw [shift,neg_mul,neg_neg,show (3 : ℝ) = (3:ℕ) by norm_num,exp_nat_mul,exp_log hu]

def raw (a u z : ℝ) := if 0 < u then bump (cutoff a (shift u)) z else 0

def cov (u v : ℝ) :=
  if 0 < u ∧ 0 < v then kernel (shift u) (shift v) else 0

def covariance (T : ℝ) (s t : Window) := cov (width T s) (width T t)

local notation "N" => gaussianReal 0 1

structure Good (a T n K : ℝ) : Prop where
  pos : 0 < a
  cut : ∀ u, 0 < u → u ≤ T → 1 ≤ cutoff a (shift u)
  one : ∀ u, 0 < u → u ≤ T → n * (∫ z, raw a u z ∂N) ≤ K * u^3 * a^2
  two : ∀ u, 0 < u → u ≤ T → n * (∫ z, (raw a u z)^2 ∂N) ≤ K * u^3

theorem cut_mono {a : ℝ} (ha : 0 < a) (hu : 0 < u) (huv : u ≤ v) :
    cutoff a (shift v) ≤ cutoff a (shift u) :=
  add_le_add_right (div_le_div_of_nonneg_right (shift_anti hu huv) ha.le) _

private theorem moments :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ c : ℝ in atTop,
      c^3 * exp (c^2/2) * (∫ z,bump c z ∂N) ≤ M ∧
      c^5 * exp (c^2/2) * (∫ z,bump c z^2 ∂N) ≤ M := by
  obtain ⟨A,hA⟩ := (normal_moment_limit (d:=0) zero_le_one (by norm_num : 0 < 1)).isBoundedUnder_le
  obtain ⟨B,hB⟩ := (normal_moment_limit (d:=0) zero_le_one (by norm_num : 0 < 2)).isBoundedUnder_le
  refine ⟨max 1 (max A B),by positivity,?_⟩
  filter_upwards [hA,hB] with c ha hb
  simp at ha hb
  exact ⟨ha.trans ((le_max_left _ _).trans (le_max_right _ _)),
    hb.trans ((le_max_right _ _).trans (le_max_right _ _))⟩

private theorem domination {a n : ℝ} (ha : 0 < a) (hu : 0 < u)
    (hn : n ≤ 2 * weight a) :
    n ≤ 2 * sqrt (2*π) * a^5 * u^3 * exp ((cutoff a (shift u))^2/2) := by
  apply hn.trans
  rw [← exp_shift hu, mul_assoc _ (exp _), ← exp_add,weight,← mul_assoc,← mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply exp_le_exp.mpr
  unfold cutoff
  nlinarith [sq_nonneg (shift u / a),show a * (shift u / a) = shift u by field_simp]

theorem good_eventually (hb : Base b) (T : ℝ) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ n : ℕ in atTop, Good (b n) T n K := by
  obtain ⟨M,hM,hm⟩ := moments
  obtain ⟨c₀,hc₀⟩ := eventually_atTop.1 hm
  have ht : Tendsto (fun n ↦ shift T / b n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop hb.1
  refine ⟨2 * sqrt (2*π) * 32 * M,by positivity,?_⟩
  filter_upwards [hb.1.eventually (eventually_ge_atTop 2),
    ht.eventually (lt_mem_nhds (by norm_num : (-1:ℝ) < 0)),
    hb.2.eventually (gt_mem_nhds (by norm_num : (1:ℝ) < 2)),
    ((cutoff_limit (shift T)).comp hb.1).eventually (eventually_ge_atTop c₀)]
    with n hn ht' hw hc
  have ha : 0 < b n := by linarith
  have hcut (u) (hu : 0 < u) (huT : u ≤ T) :
      1 ≤ cutoff (b n) (shift u) ∧ b n ≤ 2 * cutoff (b n) (shift u) := by
    have h := cut_mono ha hu huT
    unfold cutoff at *
    constructor <;> linarith
  have hw' := (div_lt_iff₀ (show 0 < weight (b n) by unfold weight; positivity)).mp hw
  have hdom (u) (hu : 0 < u) := domination ha hu hw'.le
  have hm' (u) (hu : 0 < u) (huT : u ≤ T) :=
    hc₀ _ (hc.trans (cut_mono ha hu huT))
  refine ⟨ha,fun u hu h ↦ (hcut u hu h).1,?_,?_⟩
  · intro u hu h
    simp only [raw,ite_eq_left hu]
    let c := cutoff (b n) (shift u)
    have hp : 0 < c := zero_lt_one.trans_le (hcut u hu h).1
    have hi : 0 ≤ ∫ z, bump c z ∂N := integral_nonneg fun _ ↦ by unfold bump; positivity
    have h3 : (b n)^5 ≤ 32 * c^3 * (b n)^2 := by
      have h₃ := pow_le_pow_left₀ ha.le (hcut u hu h).2 3
      change (b n)^3 ≤ (2*c)^3 at h₃
      nlinarith only [mul_le_mul_of_nonneg_right h₃ (sq_nonneg (b n)),
        show 0 ≤ c^3 * (b n)^2 by positivity]
    refine (mul_le_mul_of_nonneg_right (hdom u hu) hi).trans ?_
    calc
      _ ≤ 2 * sqrt (2*π) * (32 * c^3 * (b n)^2) * u^3 * exp (c^2/2) *
          (∫ z,bump c z ∂N) := by gcongr
      _ = 2 * sqrt (2*π) * 32 * (c^3 * exp (c^2/2) * (∫ z,bump c z ∂N)) *
          u^3 * (b n)^2 := by ring
      _ ≤ _ := by gcongr; exact (hm' u hu h).1
  intro u hu h
  simp only [raw,ite_eq_left hu]
  let c := cutoff (b n) (shift u)
  have hi : 0 ≤ ∫ z, bump c z ^ 2 ∂N := integral_nonneg fun _ ↦ sq_nonneg _
  have h5 : (b n)^5 ≤ 32 * c^5 := by
    simpa [mul_pow,show (2:ℝ)^5 = 32 by norm_num] using
      pow_le_pow_left₀ ha.le (show b n ≤ 2*c from (hcut u hu h).2) 5
  refine (mul_le_mul_of_nonneg_right (hdom u hu) hi).trans ?_
  calc
    _ ≤ 2 * sqrt (2*π) * (32 * c^5) * u^3 * exp (c^2/2) *
        (∫ z,bump c z^2 ∂N) := by gcongr
    _ = 2 * sqrt (2*π) * 32 * (c^5 * exp (c^2/2) * (∫ z,bump c z^2 ∂N)) *
        u^3 := by ring
    _ ≤ _ := by gcongr; exact (hm' u hu h).2

end
end Asymptotics.HuberTail
end
