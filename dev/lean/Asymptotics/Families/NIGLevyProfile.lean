module

public import Asymptotics.Families.NIGBoundaryProfiles
import Mathlib.Tactic

set_option linter.style.header false

/-! # The exact tempering profile through the NIG and Lévy corner

At fixed shape, location and noise, completing a square gives the
unique optimal tempering rate for the oriented data. Both the NIG
likelihood and its IG face have this profile. Scaling the formulas
gives the rate, exponent and doubled gain at the Lévy corner.

## Deviations

The sample consists of signed distances from the fitted threshold,
oriented toward the support. The average must be positive. At zero
noise each distance must be positive as well. The limits use a
converging normalized sum and consistent base parameters. Selection
and convergence of the base parameters are separate questions.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGLevyProfile
open UnivariateML.NIGCollapse UnivariateML.NIGFaces NIGBoundaryProfiles

noncomputable def D (h r w : ℝ) := sqrt (w^2 + h*r)

noncomputable def eta (h r t : ℝ) := sqrt (h * (2*t - r*t^2))

/-- Optimal log likelihood gain per observation relative to zero rate. -/
noncomputable def gain (h r w : ℝ) := h / (D h r w + w)

noncomputable def rate (h r w : ℝ) := gain h r w / D h r w

def domain (r : ℝ) : Set ℝ := {t | 0 ≤ t ∧ r*t ≤ 1}

noncomputable def contrast (h r w t : ℝ) := eta h r t - w*t

variable {h r w t : ℝ}

theorem D_pos (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) : 0 < D h r w := by
  unfold D
  positivity

theorem interior (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) :
    0 < rate h r w ∧ r * rate h r w < 1 := by
  have hd := D_pos hh hr hw
  have hd2 : D h r w ^ 2 = w^2 + h*r := sq_sqrt (by positivity)
  unfold rate gain
  refine ⟨by positivity, ?_⟩
  rw [div_div, ← mul_div_assoc, div_lt_iff₀ (by positivity)]
  nlinarith only [hd2, mul_pos hd hw, sq_pos_of_pos hw]

theorem rate_mem (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) :
    rate h r w ∈ domain r :=
  let hi := interior hh hr hw
  ⟨hi.1.le,hi.2.le⟩

/-- Exact quadratic identity behind both optimality and uniqueness. -/
theorem gap (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) (ht : t ∈ domain r) :
    (gain h r w + w*t)^2 - (eta h r t)^2 = (gain h r w - D h r w*t)^2 := by
  have hd := D_pos hh hr hw
  have hd2 : D h r w ^ 2 = w^2 + h*r := sq_sqrt (by positivity)
  have ha : gain h r w * (D h r w + w) = h := div_mul_cancel₀ _ (by positivity)
  have he : (eta h r t)^2 = h * (2*t - r*t^2) := by
    apply sq_sqrt
    exact mul_nonneg hh.le (by nlinarith only [ht.1,mul_le_mul_of_nonneg_right ht.2 ht.1])
  rw [he]
  linear_combination 2*t*ha - t^2*hd2

theorem optimal (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) (ht : t ∈ domain r) :
    contrast h r w t ≤ gain h r w ∧
      (contrast h r w t = gain h r w ↔ t = rate h r w) := by
  have hd := D_pos hh hr hw
  have ha : 0 < gain h r w := div_pos hh (add_pos hd hw)
  have hs : 0 < gain h r w + w*t := add_pos_of_pos_of_nonneg ha (mul_nonneg hw.le ht.1)
  have he : 0 ≤ eta h r t := sqrt_nonneg _
  have hi := gap hh hr hw ht
  unfold contrast rate
  refine ⟨?_,?_⟩
  · nlinarith only [hs,hi,he,sq_nonneg (gain h r w - D h r w*t)]
  rw [eq_div_iff hd.ne']
  constructor
  · intro ha'
    rw [show eta h r t = gain h r w + w*t by linarith,sub_self] at hi
    exact (mul_comm _ _).trans (sub_eq_zero.mp (sq_eq_zero_iff.mp hi.symm)).symm
  · intro heq
    rw [mul_comm (D h r w),heq,sub_self,zero_pow (by decide : 2 ≠ 0)] at hi
    nlinarith only [hi,hs,he]

theorem rate_spec (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) :
    contrast h r w (rate h r w) = gain h r w ∧
      eta h r (rate h r w) = h / D h r w := by
  have hd := D_pos hh hr hw
  have he := (optimal hh hr hw (rate_mem hh hr hw)).2.mpr rfl
  refine ⟨he,?_⟩
  rw [contrast,sub_eq_iff_eq_add] at he
  rw [he]
  unfold rate gain
  field_simp

theorem maximizer_iff (hh : 0 < h) (hr : 0 ≤ r) (hw : 0 < w) (ht : t ∈ domain r) :
    IsMaxOn (contrast h r w) (domain r) t ↔ t = rate h r w := by
  constructor
  · intro hm
    apply (optimal hh hr hw ht).2.mp
    refine le_antisymm (optimal hh hr hw ht).1 ?_
    rw [← (rate_spec hh hr hw).1]
    exact hm (rate_mem hh hr hw)
  · rintro rfl s hs
    rw [(rate_spec hh hr hw).1]
    exact (optimal hh hr hw hs).1

/-- The oriented noise chart includes both rate-zero boundary laws. -/
noncomputable def logOne (h r t y : ℝ) :=
  if r = 0 then log (igDensity h t y)
  else log (density (1/r) (1/r - t) (sqrt (h*r)) y)

theorem logOne_diff {y : ℝ} (hh : 0 < h) (hr : 0 ≤ r) (ht : t ∈ domain r)
    (hy : r = 0 → 0 < y) :
    logOne h r t y - logOne h r 0 y = contrast h r y t := by
  rcases hr.eq_or_lt with he | he
  · subst r
    simp only [logOne,ite_true,levy_log_ratio hh (hy rfl) ht.1,contrast,eta,zero_mul,sub_zero]
    rw [mul_comm t y,show 2*h*t = h*(2*t) by ring]
  have hle : t ≤ 2*(1/r) := by
    rw [← mul_div_assoc,le_div_iff₀ he]
    linarith [ht.2]
  simp only [logOne,ite_eq_right he.ne',sub_zero]
  rw [skew_log_ratio (by positivity) (by positivity) ht.1 hle,
    ← sqrt_mul (by positivity), contrast, eta, mul_comm t y]
  congr 2
  field_simp

variable {n : ℕ}

noncomputable def average (y : Fin n → ℝ) := (∑ i, y i) / n

noncomputable def logLik (y : Fin n → ℝ) (h r t : ℝ) := ∑ i, logOne h r t (y i)

theorem logLik_diff (hn : 0 < n) (y : Fin n → ℝ) (hh : 0 < h) (hr : 0 ≤ r)
    (ht : t ∈ domain r) (hy : r = 0 → ∀ i, 0 < y i) :
    logLik y h r t - logLik y h r 0 = n * contrast h r (average y) t := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold logLik
  rw [← Finset.sum_sub_distrib]
  simp_rw [logOne_diff hh hr ht (fun he ↦ hy he _),contrast]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_fin,nsmul_eq_mul,← Finset.sum_mul]
  unfold average
  field_simp

/-- Unique global rate for the actual sample likelihood with base fixed. -/
theorem profile (hn : 0 < n) (y : Fin n → ℝ) (hh : 0 < h) (hr : 0 ≤ r)
    (hy : r = 0 → ∀ i, 0 < y i) (hw : 0 < average y) :
    let a := rate h r (average y)
    0 < a ∧ r*a < 1 ∧
      logLik y h r a - logLik y h r 0 = n * gain h r (average y) ∧
      ∀ t ∈ domain r, IsMaxOn (logLik y h r) (domain r) t ↔ t = a := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hi := interior hh hr hw
  refine ⟨hi.1,hi.2,?_,fun t ht ↦ ?_⟩
  · rw [logLik_diff hn y hh hr (rate_mem hh hr hw) hy,(rate_spec hh hr hw).1]
  rw [← maximizer_iff hh hr hw ht,isMaxOn_iff,isMaxOn_iff]
  have he {s : ℝ} (hs : s ∈ domain r) :
      logLik y h r s ≤ logLik y h r t ↔
        contrast h r (average y) s ≤ contrast h r (average y) t := by
    rw [← sub_le_sub_iff_right (logLik y h r 0),logLik_diff hn y hh hr hs hy,
      logLik_diff hn y hh hr ht hy,mul_le_mul_iff_right₀ hn']
  exact ⟨fun h s hs ↦ (he hs).mp (h s hs),fun h s hs ↦ (he hs).mpr (h s hs)⟩

section Limits

variable {ι : Type*} {l : Filter ι} {u : ι → ℕ} {H R W S M : ι → ℝ} {h₀ T m : ℝ}

/-- A consistent shift is negligible in the normalized sum. -/
theorem shifted_average (hu : Tendsto u l atTop)
    (hs : Tendsto (fun j ↦ S j / (u j : ℝ) ^ 2) l (𝓝 T)) (hm : Tendsto M l (𝓝 m)) :
    Tendsto (fun j ↦ (S j / u j - M j) / u j) l (𝓝 T) := by
  have he := hs.sub (hm.div_atTop (tendsto_natCast_atTop_atTop.comp hu))
  simpa only [sub_zero,sub_div,div_div,pow_two,Function.comp_apply] using he

/-- The normalized denominator still tends to the heavy sum if the
noise stays bounded. -/
theorem D_limit {r₀ : ℝ} (hu : Tendsto u l atTop) (hh : Tendsto H l (𝓝 h₀))
    (hr : Tendsto R l (𝓝 r₀)) (hw : Tendsto (fun j ↦ W j / u j) l (𝓝 T))
    (hT : 0 < T) :
    Tendsto (fun j ↦ D (H j) (R j) (W j) / u j) l (𝓝 T) := by
  have hn : Tendsto (fun j ↦ (u j : ℝ)) l atTop := tendsto_natCast_atTop_atTop.comp hu
  have hl := ((hw.pow 2).add ((hh.mul hr).div_atTop
    (hn.atTop_mul_atTop₀ hn))).sqrt
  rw [add_zero,sqrt_sq hT.le] at hl
  apply hl.congr
  intro j
  rw [div_pow,← pow_two,← add_div,Real.sqrt_div' _ (sq_nonneg _),sqrt_sq (Nat.cast_nonneg _)]
  rfl

/-- Joint deterministic scaling of the profiled rate, exponent and
doubled total gain. Here W is the average shifted distance. -/
theorem scaled_limits {r₀ : ℝ} (hu : Tendsto u l atTop) (hh : Tendsto H l (𝓝 h₀))
    (hr : Tendsto R l (𝓝 r₀)) (hw : Tendsto (fun j ↦ W j / u j) l (𝓝 T))
    (hh₀ : 0 < h₀) (hT : 0 < T) (hr' : ∀ᶠ j in l, 0 ≤ R j) :
    Tendsto (fun j ↦
      let a := rate (H j) (R j) (W j)
      ((u j : ℝ)^2 * a, u j * eta (H j) (R j) a, 2 * (u j : ℝ) * gain (H j) (R j) (W j)))
      l (𝓝 (h₀ / (2*T^2), h₀ / T, h₀ / T)) := by
  have hd := D_limit hu hh hr hw hT
  have hg := hh.div (hd.add hw) (add_pos hT hT).ne'
  have hl := (hg.div hd hT.ne').prodMk_nhds
    ((hh.div hd hT.ne').prodMk_nhds (hg.const_mul 2))
  rw [show h₀ / (T+T) / T = h₀ / (2*T^2) by ring,
    show 2 * (h₀ / (T+T)) = h₀ / T by ring] at hl
  apply hl.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0),hh.eventually (lt_mem_nhds hh₀),
    hw.eventually (lt_mem_nhds hT),hr'] with j hn hhj hwj hrj
  have hn' : 0 < (u j : ℝ) := by exact_mod_cast hn
  have hw' : 0 < W j := by simpa only [zero_mul] using (lt_div_iff₀ hn').mp hwj
  have hd' := D_pos hhj hrj hw'
  simp only [Pi.div_apply]
  rw [(rate_spec hhj hrj hw').2,← add_div]
  unfold rate gain
  simp only [Prod.mk.injEq]
  refine ⟨?_,?_,?_⟩ <;> field_simp

/-- For any choice that maximizes over rates at its own fitted base,
the rate is eventually strictly interior. The three limits use the
sample before shifting the fitted threshold. -/
theorem sample_limits (hu : Tendsto u l atTop) (hh : Tendsto H l (𝓝 h₀))
    (hr : Tendsto R l (𝓝 0)) (hm : Tendsto M l (𝓝 0))
    (Y : ∀ j, Fin (u j) → ℝ) (a : ι → ℝ)
    (hs : Tendsto (fun j ↦ (∑ i, Y j i) / (u j : ℝ) ^ 2) l (𝓝 T))
    (hh₀ : 0 < h₀) (hT : 0 < T)
    (hfit : ∀ᶠ j in l, 0 ≤ R j ∧ (R j = 0 → ∀ i, M j < Y j i) ∧
      a j ∈ domain (R j) ∧
      IsMaxOn (logLik (fun i ↦ Y j i - M j) (H j) (R j)) (domain (R j)) (a j)) :
    (∀ᶠ j in l, 0 < a j ∧ R j * a j < 1) ∧
      Tendsto (fun j ↦
        let L := logLik (fun i ↦ Y j i - M j) (H j) (R j)
        ((u j : ℝ)^2 * a j, u j * eta (H j) (R j) (a j), 2 * (L (a j) - L 0)))
        l (𝓝 (h₀ / (2*T^2), h₀ / T, h₀ / T)) := by
  let y (j : ι) (i : Fin (u j)) := Y j i - M j
  let w (j : ι) := average (y j)
  have hw : Tendsto (fun j ↦ w j / u j) l (𝓝 T) := by
    apply (shifted_average (S := fun j ↦ ∑ i, Y j i) hu hs hm).congr'
    filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hn
    have hn' : 0 < (u j : ℝ) := by exact_mod_cast hn
    simp only [w,average,y,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_fin,nsmul_eq_mul]
    rw [sub_div _ (_ * _) _,mul_div_cancel_left₀ _ hn'.ne']
  have he : ∀ᶠ j in l, (0 < a j ∧ R j * a j < 1) ∧
      a j = rate (H j) (R j) (w j) ∧
      logLik (y j) (H j) (R j) (a j) - logLik (y j) (H j) (R j) 0 =
        u j * gain (H j) (R j) (w j) := by
    filter_upwards [hu.eventually (eventually_gt_atTop 0),hh.eventually (lt_mem_nhds hh₀),
      hw.eventually (lt_mem_nhds hT),hfit] with j hn hhj hwj hf
    have hn' : 0 < (u j : ℝ) := by exact_mod_cast hn
    have hw' : 0 < w j := by simpa only [zero_mul] using (lt_div_iff₀ hn').mp hwj
    obtain ⟨hp,hi,hv,hmax⟩ := profile hn (y j) hhj hf.1
      (fun hz i ↦ sub_pos.mpr (hf.2.1 hz i)) hw'
    have ha := (hmax _ hf.2.2.1).mp hf.2.2.2
    rw [ha]
    exact ⟨⟨hp,hi⟩,rfl,hv⟩
  refine ⟨he.mono (fun _ hj ↦ hj.1),?_⟩
  apply (scaled_limits hu hh hr hw hh₀ hT (hfit.mono fun _ h ↦ h.1)).congr'
  filter_upwards [he] with j hj
  dsimp only
  rw [show logLik (fun i ↦ Y j i - M j) (H j) (R j) (a j) - _ = _ from hj.2.2,
    hj.2.1,mul_assoc]

end Limits
end Asymptotics.NIGLevyProfile
