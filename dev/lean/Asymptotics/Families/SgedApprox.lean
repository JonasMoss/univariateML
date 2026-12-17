module

public import Asymptotics.Families.SgedFreeChart

set_option linter.style.header false

/-! # Approximating finite-shape SGED fits by positive side widths

Add the same small length to both side widths at fixed join. This
moves both endpoints out by that length. A previously absent side has
zero penalty throughout the path, including at sample contact.

## Deviations

On the marked unit-uniform coupling we require both signs to have
appeared. The total temperature is positive and fixed.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion

variable {w : Path} {b : Bool} {n : ℕ} {x : Trial}

private theorem side_approx (hw : Good w) (hf : BhattSigns.first w.1 b < n)
    {d r W t : ℝ} (hr : 0 ≤ r) (hW : 0 < W) (ht : 0 < t) (hc : covers w b n r d t) :
    Tendsto (fun s ↦ GedMoving.sample w b n (r*W+s) (d+n*s) t) (𝓝[>] 0)
      (𝓝 (cost w b n r W d t)) := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_le _ |>.trans_lt hf)
  rcases hr.eq_or_lt with h | h
  · subst r
    have hfirst := hc (zero_mul _)
    simp only [cost, zero_mul, zero_add, ite_true]
    apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin] with s hs
    symm
    apply Finset.sum_eq_zero
    intro i hi
    have hm := GedMoving.first_le_mark hw b hf (Finset.mem_range.mp hi)
    have he : 1 - (GedMoving.mark w b n i + (d+n*s)) / (n*s) ≤ 0 := by
      rw [sub_nonpos, le_div_iff₀ (mul_pos hn hs)]
      linarith only [hm,hfirst]
    rw [edgePower, max_eq_right he, Real.zero_rpow (div_pos hn ht).ne']
  · rw [cost, ite_eq_right (mul_pos h ht).ne']
    unfold GedMoving.sample
    apply tendsto_finsetSum
    intro i _
    have hz : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) :=
      tendsto_nhdsWithin_of_tendsto_nhds tendsto_id
    have ha := hz.const_add (r*W)
    have hd := (hz.const_mul (n : ℝ)).const_add d
    rw [add_zero] at ha
    rw [mul_zero,add_zero] at hd
    have hv := (hd.const_add (GedMoving.mark w b n i)).div (ha.const_mul (n : ℝ))
      (mul_pos hn (mul_pos h hW)).ne'
    exact ((hv.const_sub 1).max tendsto_const_nhds).rpow_const (Or.inr (div_pos hn ht).le)

theorem approx (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hx : x ∈ domain w n) (ht : 0 < x.2.2) :
    ∃ y : ℝ → Trial, Tendsto y (𝓝[>] 0) (𝓝 x) ∧
      Tendsto (fun s ↦ score w n (y s)) (𝓝[>] 0) (𝓝 (score w n x)) ∧
      ∀ᶠ s in 𝓝[>] 0, y s ∈ domain w n ∧ (y s).2.1 ∈ Ioo (0 : ℝ) 1 ∧
        (y s).2.2 = x.2.2 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_le _ |>.trans_lt (hf true))
  let W := width n x
  let r := x.2.1
  let y (s : ℝ) : Trial :=
    ((x.1.1+n*s,x.1.2+n*s),(r*W+s)/(W+2*s),x.2.2)
  obtain ⟨hr,htn,hW,hl,hu⟩ := hx
  have hp : 0 < W := hW
  have hq : 0 ≤ 1 - r := sub_nonneg.mpr hr.2
  have hwidth (s : ℝ) : width n (y s) = W + 2*s := by
    simp only [y, W, width, totalWidth]
    field_simp
    ring
  have hfrac (s : ℝ) (hs : 0 < s) : (y s).2.1 ∈ Ioo (0 : ℝ) 1 := by
    have hr' : 0 ≤ r := hr.1
    change (r*W+s)/(W+2*s) ∈ Ioo (0 : ℝ) 1
    refine ⟨by positivity, (div_lt_one (by positivity : 0 < W+2*s)).mpr ?_⟩
    linarith only [hs,mul_nonneg hq hp.le]
  have hz : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := tendsto_nhdsWithin_of_tendsto_nhds tendsto_id
  have hd := hz.const_mul (n : ℝ)
  rw [mul_zero] at hd
  have hw' := (hz.const_mul 2).const_add W
  rw [mul_zero, add_zero] at hw'
  have ha := (hz.const_add (r*W)).div hw' hp.ne'
  rw [add_zero,mul_div_cancel_right₀ _ hp.ne'] at ha
  have hl0 := hd.const_add x.1.1
  have hr0 := hd.const_add x.1.2
  rw [add_zero] at hl0 hr0
  refine ⟨y, (hl0.prodMk_nhds hr0).prodMk_nhds
    (ha.prodMk_nhds tendsto_const_nhds), ?_, ?_⟩
  · have hl' := side_approx hw (hf true) hr.1 hW ht hl
    have hu' := side_approx hw (hf false) hq hW ht hu
    have hh := ((hw'.log hp.ne').const_mul (-(n : ℝ))).add_const
      (Twopiece4GedProfilePath.gammaTerm n x.2.2)
    have hh' : Tendsto (fun s ↦ height n (y s)) (𝓝[>] 0) (𝓝 (height n x)) := by
      simp only [height, drift, sub_zero, neg_div, sub_neg_eq_add]
      have he := fun s ↦ show 1 + ((y s).1.1 + (y s).1.2) / n = W+2*s from hwidth s
      simpa only [he] using! hh
    apply (hh'.sub (hl'.add hu')).congr'
    filter_upwards [self_mem_nhdsWithin] with s hs
    have hs' : 0 < s := hs
    have hsW : 0 < W+2*s := by positivity
    have he : (y s).2.1 * width n (y s) = r * W + s := by
      rw [hwidth]
      exact div_mul_cancel₀ _ hsW.ne'
    have he' : (1 - (y s).2.1) * width n (y s) = (1-r) * W + s := by
      rw [sub_mul, one_mul, he, hwidth]
      ring
    have hm := hfrac s hs'
    have hyt : 0 < (y s).2.2 := ht
    rw [score, cost, cost, ite_eq_right (mul_pos hm.1 hyt).ne',
      ite_eq_right (mul_pos (sub_pos.mpr hm.2) hyt).ne', he, he']
  · filter_upwards [self_mem_nhdsWithin] with s hs
    have hs' : 0 < s := hs
    have hm := hfrac s hs'
    exact ⟨⟨⟨hm.1.le,hm.2.le⟩,htn,by rw [hwidth]; positivity,
      fun h ↦ ((mul_pos hm.1 ht).ne' h).elim,
      fun h ↦ ((mul_pos (sub_pos.mpr hm.2) ht).ne' h).elim⟩,hm,rfl⟩

end Asymptotics.SgedFree
