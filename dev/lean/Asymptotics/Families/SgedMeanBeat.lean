module

public import Asymptotics.Families.SgedMean
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup

set_option linter.style.header false

/-! # Finite shape beats the uniform fit with mean held

At the best uniform interval, keep the nearer side hard and soften the
side with slack. The gain in log height is at least quadratic in inverse
shape by log convexity of the shifted gamma function. All observations
are separated from the soft edge, so their total cost is exponentially
small in shape.

## Deviations

The comparison is pathwise for the closed chart with both signs present
and unequal first depths. It does not assert an interior skew fraction.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment Rate2EndpointCriterion Twopiece3SgedUniformChart
open SgedFree (Trial width height score cost covers)
open SgedFreeMoments (out out_zero out_width out_held)

/-- A quantitative lower bound for the log ratio of gamma moments. -/
theorem gamma_gain {r : ℝ} (hr : r ∈ Icc (0 : ℝ) 1) :
    r^2/4 ≤ log (Gamma (1+2*r)) - 2*log (Gamma (1+r)) := by
  have h₁ : 0 < 1+r := by linarith [hr.1]
  have h₂ : 0 < 1+2*r := by linarith [hr.1]
  have hc := convexOn_log_Gamma.2 (show (1:ℝ)+1 ∈ Ioi 0 by norm_num)
    (show 1+2*r+1 ∈ Ioi 0 by change 0 < _; linarith)
    (show (0:ℝ) ≤ 1/2 by norm_num) (show (0:ℝ) ≤ 1/2 by norm_num)
    (by norm_num)
  simp only [smul_eq_mul, Function.comp_apply] at hc
  rw [show 1/2*(1+1)+1/2*(1+2*r+1) = 1+r+1 by ring,
    Gamma_add_one h₁.ne', Gamma_add_one h₂.ne', Gamma_add_one one_ne_zero,
    Gamma_one, one_mul, log_one, log_mul h₁.ne' (Gamma_pos_of_pos h₁).ne',
    log_mul h₂.ne' (Gamma_pos_of_pos h₂).ne'] at hc
  have hd := log_le_sub_one_of_pos (div_pos h₂ (pow_pos h₁ 2))
  rw [log_div h₂.ne' (pow_pos h₁ 2).ne', log_pow, Nat.cast_ofNat] at hd
  calc
    _ ≤ r^2/(1+r)^2 := by
      apply div_le_div_of_nonneg_left (sq_nonneg _) (by positivity)
      nlinarith [hr.1, hr.2]
    _ = 1 - (1+2*r)/(1+r)^2 := by field_simp; ring
    _ ≤ _ := by linarith only [hc, hd]

variable {w : Path} {n : ℕ} {z : ℝ} {x : Trial}

private theorem height_eq (n : ℕ) (x : Trial) :
    height n x = -(n:ℝ)*log (width n x) - n*log (Gamma (1+x.2.2/n)) := by
  simp only [height, drift, sub_zero, neg_div, sub_neg_eq_add,
    Twopiece4GedProfilePath.gammaTerm, width, totalWidth, neg_mul]
  rw [sub_eq_add_neg]

private theorem height_gain (hn : 0 < n) (hW : 0 < totalWidth n z z) (a : ℝ)
    {t : ℝ} (ht : t ∈ Icc (0 : ℝ) n) :
    -(n:ℝ)*log (totalWidth n z z) + n*((t/n)^2/4) ≤
      height n ((out n z z a t, out n z z (1-a) t), a, t) := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hr : t/n ∈ Icc (0:ℝ) 1 :=
    ⟨div_nonneg ht.1 hn'.le, (div_le_one hn').mpr ht.2⟩
  have h₁ := Gamma_pos_of_pos (show 0 < 1+t/n by linarith [hr.1])
  have h₂ := Gamma_pos_of_pos (show 0 < 1+2*(t/n) by linarith [hr.1])
  have he : 2 * halfExt (t/n) = Gamma (1+2*(t/n)) / Gamma (1+t/n) := by
    unfold halfExt
    field_simp
  simp only [height_eq, width, out_width hn, he, log_mul hW.ne' (by positivity :
    (Gamma (1+2*(t/n)) / Gamma (1+t/n))⁻¹ ≠ 0), log_inv, log_div h₂.ne' h₁.ne']
  linarith only [mul_le_mul_of_nonneg_left (gamma_gain hr) hn'.le]

private theorem soft_bound (hw : Good w) {b : Bool}
    (hf : BhattSigns.first w.1 b < n) (hW : 0 < totalWidth n z z)
    (hg : 0 < start false w n b + z) :
    ∃ t ∈ Ioc (0 : ℝ) n, cost w b n 1 (totalWidth n z z * (2 * halfExt (t/n))⁻¹)
      (out n z z 1 t) t < n*((t/n)^2/4) := by
  have hn := (Nat.zero_le _).trans_lt hf
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  let W := totalWidth n z z
  let g := start false w n b + z
  let c := (g/2) / (2*W*n)
  have hc : 0 < c := div_pos (half_pos hg) (by unfold W; positivity)
  have h := tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 2 c hc
  simp only [Real.rpow_two] at h
  have hs := GedMovingGain.scale_deriv.continuousAt.tendsto.comp
    (tendsto_inv_atTop_zero (𝕜 := ℝ))
  rw [GedMovingGain.scale_zero] at hs
  have hd := (((hs.const_mul (n:ℝ)).const_mul W).const_add z).const_add (start false w n b)
  have hq := (hs.add_const 1).const_mul W
  simp only [mul_zero, add_zero, zero_add, mul_one] at hd hq
  obtain ⟨v, hv, he, hd', hq'⟩ := ((eventually_gt_atTop (1:ℝ)).and
    ((h.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/4))).and
    ((hd.eventually (lt_mem_nhds (show g/2 < g from half_lt_self hg))).and
    (hq.eventually (gt_mem_nhds (show W < 2*W by linarith [show 0 < W from hW])))))).exists
  have hv' : 0 < v := zero_lt_one.trans hv
  let t := (n:ℝ)/v
  have ht : 0 < t := div_pos hn' hv'
  have hr : t/n = v⁻¹ := by unfold t; field_simp
  let d := out n z z 1 t
  let a := W * (2 * halfExt (t/n))⁻¹
  have hg' : g/2 < start false w n b + d := by
    simpa only [d, out, hr, one_mul, Function.comp_apply, W] using hd'
  have hq'' : a < 2*W := by
    simpa only [a, hr, Function.comp_apply, GedMovingGain.scaleError, sub_add_cancel] using hq'
  have ha : 0 < a := by
    have hh : 0 < halfExt (t/n) := div_pos (Gamma_pos_of_pos (by positivity))
      (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
    exact mul_pos hW (by positivity)
  refine ⟨t, ⟨ht, (div_le_iff₀ hv').mpr (le_mul_of_one_le_right hn'.le hv.le)⟩, ?_⟩
  rw [cost, one_mul, ite_eq_right ht.ne', one_mul, GedMoving.sample]
  calc
    _ ≤ ∑ _ ∈ Finset.range n, exp (-c*v) := by
      refine Finset.sum_le_sum fun i hi ↦ ?_
      apply (GedMoving.power_le hn ha ht d _).trans
      rw [exp_le_exp, neg_mul, neg_le_neg_iff]
      have hi' := GedMoving.first_le_mark hw b hf (Finset.mem_range.mp hi)
      calc
        c*v = (g/2)/(2*W*t) := by unfold c t; field_simp
        _ ≤ (GedMoving.mark w b n i + d)/(a*t) :=
          (div_le_div_of_nonneg_left (half_pos hg).le (mul_pos ha ht)
            (mul_le_mul_of_nonneg_right hq''.le ht.le)).trans
            (div_le_div_of_nonneg_right (by linarith only [hi',hg']) (mul_pos ha ht).le)
    _ < _ := by
      rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, hr]
      apply mul_lt_mul_of_pos_left _ hn'
      field_simp at he ⊢
      linarith only [he]

/-- Soften just the side with slack. The trial keeps the opposite
endpoint and reported mean fixed. -/
theorem improve (hw : Good w) {b : Bool} (hf : BhattSigns.first w.1 b < n)
    (hW : 0 < totalWidth n z z) (hg : 0 < start false w n b + z)
    (hk : 0 ≤ start false w n (!b) + z) :
    ∃ y ∈ domain w n, 0 < y.2.2 ∧ -(n:ℝ)*log (totalWidth n z z) < score w n y := by
  have hn := (Nat.zero_le _).trans_lt hf
  obtain ⟨t,ht,hc⟩ := soft_bound hw hf hW hg
  let a : ℝ := if b then 1 else 0
  let y : Trial := ((out n z z a t, out n z z (1-a) t), a, t)
  have hy : width n y = totalWidth n z z * (2 * halfExt (t/n))⁻¹ := out_width hn z z a t
  have ht' := ht.1.ne'
  refine ⟨y, ⟨⟨?_, ⟨ht.1.le,ht.2⟩, ?_, ?_, ?_⟩,
    (out_held hn ht.1.le).mpr rfl⟩, ht.1, ?_⟩
  · cases b <;> simp [y,a]
  · rw [hy]
    have ht₀ := ht.1
    have hh : 0 < halfExt (t/n) := div_pos (Gamma_pos_of_pos (by positivity))
      (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
    positivity
  · cases b
    · simpa [y, a, covers, out_zero (zero_mul t)] using hk
    · simp [y, a, covers, ht']
  · cases b
    · simp [y, a, covers, ht']
    · simpa [y, a, covers, out_zero (zero_mul t)] using hk
  · have h := height_gain hn hW a (show t ∈ Icc (0:ℝ) n from ⟨ht.1.le,ht.2⟩)
    rw [score, hy, lt_sub_iff_add_lt]
    apply lt_of_lt_of_le _ h
    apply add_lt_add_right
    cases b <;> simpa [cost,y,a,ht'] using hc

/-- Unequal first depths ensure that every feasible uniform interval
has a side with slack. Thus no uniform fit maximizes the score. -/
theorem positive_temperature (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hdiff : start false w n true ≠ start false w n false) (hx : fits w n x) :
    0 < x.2.2 := by
  have hn := (Nat.zero_le _).trans_lt (hf true)
  refine hx.1.1.2.1.1.lt_of_ne ?_
  intro he
  have hm := hx.1.2
  unfold mean at hm
  rw [← he] at hm
  have eq : x.1.1 = x.1.2 := by
    apply (out_held (w := x.2.1) hn (le_refl (0:ℝ))).mp
    simpa only [out_zero (mul_zero _)] using hm
  have hl := hx.1.1.2.2.2.1 (by rw [← he, mul_zero])
  have hr := hx.1.1.2.2.2.2 (by rw [← he, mul_zero])
  rw [← eq] at hr
  have hW := hx.1.1.2.2.1
  rw [width, ← eq] at hW
  have hscore : score w n x = -(n:ℝ)*log (totalWidth n x.1.1 x.1.1) := by
    simp [score, height_eq, width, ← eq, ← he, cost, Gamma_one]
  obtain ⟨y, hy, _, h⟩ := (show ∃ y ∈ domain w n, 0 < y.2.2 ∧
      -(n:ℝ)*log (totalWidth n x.1.1 x.1.1) < score w n y from by
    rcases hdiff.lt_or_gt with h|h
    · exact improve hw (hf false) hW (by linarith only [hl,h]) hl
    · exact improve hw (hf true) hW (by linarith only [hr,h]) hr)
  rw [← hscore] at h
  exact h.not_ge (hx.2 hy)

theorem eventually_positive (hw : Good w) (hdiff : base false w true ≠ base false w false) :
    ∀ᶠ n in atTop, ∀ x, fits w n x → 0 < x.2.2 := by
  have h := ((start_limit hw false true).sub (start_limit hw false false)).eventually
    (isOpen_ne.mem_nhds (sub_ne_zero.mpr hdiff))
  filter_upwards [h, eventually_gt_atTop (BhattSigns.first w.1 true),
    eventually_gt_atTop (BhattSigns.first w.1 false)] with n hn hl hr x hx
  exact positive_temperature hw (by rintro (_|_) <;> assumption) (sub_ne_zero.mp hn) hx

end Asymptotics.SgedMean
