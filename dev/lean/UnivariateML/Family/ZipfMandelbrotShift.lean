module

public import UnivariateML.Family.ZipfMandelbrotExponent
import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shift-only finite Zipf–Mandelbrot likelihood

With known power, the coordinate t = (v+1)/(v+2) maps the shift onto
the open unit interval. A common rescaling of all weights gives a
continuous likelihood on the closed interval for either sign of the power.

## Deviations

The criterion is a witness comparison against two explicit endpoint
values. It does not presume uniqueness or decide the comparison numerically.
The single-rank likelihood is constant and treated separately.
-/

@[expose] public section

open Real Set Topology Filter

namespace UnivariateML.ZipfMandelbrot.Shift

noncomputable section

variable {r n : ℕ} {s v t : ℝ}

def coord (v : ℝ) := (v + 1) / (v + 2)

theorem coord_mem (hv : -1 < v) : coord v ∈ Ioo (0 : ℝ) 1 :=
  ⟨div_pos (by linarith) (by linarith), (div_lt_one (by linarith)).mpr (by linarith)⟩

theorem coord_onto (ht : t ∈ Ioo (0 : ℝ) 1) : ∃ v, -1 < v ∧ coord v = t := by
  have hp := sub_pos.mpr ht.2
  refine ⟨t / (1-t) - 1, by linarith [div_pos ht.1 hp], ?_⟩
  unfold coord
  have h : 0 < t / (1-t) - 1 + 2 := by linarith [div_pos ht.1 hp]
  rw [div_eq_iff h.ne']
  field_simp
  ring

def base (k : ℕ) (t : ℝ) := t + k * (1 - t)

theorem base_pos {k : ℕ} (hk : 1 ≤ k) (ht : t ∈ Icc (0 : ℝ) 1) : 0 < base k t := by
  have h : (1 : ℝ) ≤ k := by exact_mod_cast hk
  unfold base
  linarith [mul_le_mul_of_nonneg_right h (sub_nonneg.mpr ht.2)]

def scaled (s : ℝ) (k : ℕ) (t : ℝ) :=
  if 0 ≤ s then (if k = 0 then 1 else (t / base k t) ^ s)
  else (base k t) ^ (-s)

theorem scaled_continuous (s : ℝ) (k : ℕ) :
    ContinuousOn (scaled s k) (Icc 0 1) := by
  have hc : Continuous (base k) := by unfold base; fun_prop
  unfold scaled
  by_cases hs : 0 ≤ s
  · simp only [ite_eq_left hs]
    by_cases hk : k = 0
    · simp [hk, continuousOn_const]
    simp only [ite_eq_right hk]
    exact (continuousOn_id.div hc.continuousOn (fun _ ht ↦
      (base_pos (by omega : 1 ≤ k) ht).ne')).rpow_const (fun _ _ ↦ Or.inr hs)
  · simp only [ite_eq_right hs]
    exact hc.continuousOn.rpow_const (fun _ _ ↦ Or.inr (by linarith))

def total (s : ℝ) (r : ℕ) (t : ℝ) := ∑ k ∈ Finset.range (r + 1), scaled s k t

theorem total_pos (hr : 0 < r) (s : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : 0 < total s r t := by
  have hnonneg (i : ℕ) : 0 ≤ scaled s i t := by
    unfold scaled
    split_ifs
    · exact zero_le_one
    · exact rpow_nonneg (div_nonneg ht.1 (base_pos (by omega : 1 ≤ i) ht).le) _
    · have hb : 0 ≤ base i t := add_nonneg ht.1
        (mul_nonneg (Nat.cast_nonneg _) (sub_nonneg.mpr ht.2))
      exact rpow_nonneg hb _
  apply Finset.sum_pos' (fun i _ ↦ hnonneg i)
  by_cases hs : 0 ≤ s
  · exact ⟨0, Finset.mem_range.mpr (Nat.succ_pos _), by simp [scaled, hs]⟩
  · refine ⟨1, Finset.mem_range.mpr (by omega), ?_⟩
    rw [scaled, ite_eq_right hs]
    exact Real.rpow_pos_of_pos (base_pos le_rfl ht) _

def extended (s : ℝ) (x : Fin n → Fin (r + 1)) (t : ℝ) :=
  ∏ i, scaled s (x i).val t / total s r t

theorem extended_continuous (hr : 0 < r) (s : ℝ) (x : Fin n → Fin (r + 1)) :
    ContinuousOn (extended s x) (Icc 0 1) := by
  have hd : ContinuousOn (total s r) (Icc 0 1) :=
    continuousOn_finsetSum _ fun _ _ ↦ scaled_continuous _ _
  exact continuousOn_finsetProd _ fun _ _ ↦
    (scaled_continuous _ _).div hd (fun _ ht ↦ (total_pos hr s ht).ne')

def factor (s v : ℝ) := if 0 ≤ s then (v + 1) ^ s else (v + 2) ^ s

theorem factor_pos (s : ℝ) (hv : -1 < v) : 0 < factor s v := by
  unfold factor
  split <;> exact Real.rpow_pos_of_pos (by linarith) _

theorem scaled_coord (s : ℝ) (k : ℕ) (hv : -1 < v) :
    scaled s k (coord v) = factor s v * weight s v (k + 1) := by
  let w : ℝ := ((k + 1 : ℕ) : ℝ) + v
  have hx : 0 < v + 1 := by linarith
  have hy : 0 < v + 2 := by linarith
  have hw : 0 < w := by unfold w; push_cast; linarith [Nat.cast_nonneg (α := ℝ) k]
  have hb : base k (coord v) = w / (v + 2) := by
    unfold base coord w
    push_cast
    field_simp
    ring
  rw [weight_eq_rpow _ hv (Nat.succ_pos _), scaled, factor, hb]
  change _ = _ * w ^ (-s)
  by_cases hs : 0 ≤ s
  · rw [ite_eq_left hs, ite_eq_left hs, Real.rpow_neg hw.le]
    by_cases hk : k = 0
    · have he : w = v + 1 := by simp [w, hk, add_comm]
      rw [ite_eq_left hk, he, mul_inv_cancel₀ (Real.rpow_pos_of_pos hx s).ne']
    · rw [ite_eq_right hk, coord, div_div_div_cancel_right₀ hy.ne',
        div_rpow hx.le hw.le, div_eq_mul_inv]
  · rw [ite_eq_right hs, ite_eq_right hs, div_rpow hw.le hy.le, Real.rpow_neg hy.le,
      div_inv_eq_mul, mul_comm]

theorem extended_eq (s : ℝ) (x : Fin n → Fin (r + 1)) (hv : -1 < v) :
    extended s x (coord v) = likelihood s v (ranks x) (r + 1) := by
  have h : total s r (coord v) = factor s v * partition s v (r + 1) := by
    simp only [total, partition, scaled_coord s _ hv, Finset.mul_sum]
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  rw [h, scaled_coord s _ hv, mass, ranks, ite_eq_left ⟨Nat.succ_pos _, (x i).isLt⟩,
    mul_div_mul_left _ _ (factor_pos s hv).ne']

private theorem endpoints {f : ℝ → ℝ} (hf : ContinuousOn f (Icc 0 1)) :
    (∃ t ∈ Ioo (0 : ℝ) 1, IsMaxOn f (Ioo 0 1) t) ↔
      ∃ t ∈ Ioo (0 : ℝ) 1, f 0 ≤ f t ∧ f 1 ≤ f t := by
  constructor
  · rintro ⟨t,ht,hm⟩
    have hc : IsMaxOn f (Icc 0 1) t := by
      intro y hy
      have hcl : y ∈ closure (Ioo (0 : ℝ) 1) := by rwa [closure_Ioo zero_ne_one]
      have := mem_closure_iff_nhdsWithin_neBot.mp hcl
      apply le_of_tendsto ((hf y hy).mono Ioo_subset_Icc_self)
      filter_upwards [self_mem_nhdsWithin] with u hu
      exact hm hu
    exact ⟨t,ht,hc (left_mem_Icc.mpr zero_le_one),hc (right_mem_Icc.mpr zero_le_one)⟩
  · rintro ⟨t,ht,h0,h1⟩
    obtain ⟨u,hu,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨t,Ioo_subset_Icc_self ht⟩ hf
    rcases hu.1.eq_or_lt with he | h
    · subst u
      exact ⟨t,ht,fun _ hw ↦ (hm (Ioo_subset_Icc_self hw)).trans h0⟩
    rcases hu.2.eq_or_lt with he | h'
    · subst u
      exact ⟨t,ht,fun _ hw ↦ (hm (Ioo_subset_Icc_self hw)).trans h1⟩
    exact ⟨u,⟨h,h'⟩,fun _ hw ↦ hm (Ioo_subset_Icc_self hw)⟩

theorem attained_iff (hr : 0 < r) (s : ℝ) (x : Fin n → Fin (r + 1)) :
    (∃ v, -1 < v ∧ IsMaxOn (fun u ↦ likelihood s u (ranks x) (r + 1)) (Ioi (-1)) v) ↔
      ∃ v, -1 < v ∧ extended s x 0 ≤ likelihood s v (ranks x) (r + 1) ∧
        extended s x 1 ≤ likelihood s v (ranks x) (r + 1) := by
  have he := endpoints (extended_continuous hr s x)
  constructor
  · rintro ⟨v,hv,hm⟩
    have hm' : IsMaxOn (extended s x) (Ioo 0 1) (coord v) := by
      intro t ht
      obtain ⟨u,hu,rfl⟩ := coord_onto ht
      change extended s x (coord u) ≤ extended s x (coord v)
      rw [extended_eq _ _ hu, extended_eq _ _ hv]
      exact hm hu
    obtain ⟨t,ht,hw⟩ := he.mp ⟨_,coord_mem hv,hm'⟩
    obtain ⟨u,hu,rfl⟩ := coord_onto ht
    rw [extended_eq _ _ hu] at hw
    exact ⟨u,hu,hw⟩
  · rintro ⟨v,hv,hw⟩
    rw [← extended_eq _ _ hv] at hw
    obtain ⟨t,ht,hm⟩ := he.mpr ⟨_,coord_mem hv,hw⟩
    obtain ⟨u,hu,rfl⟩ := coord_onto ht
    refine ⟨u,hu,fun y hy ↦ ?_⟩
    have h : extended s x (coord y) ≤ extended s x (coord u) := hm (coord_mem hy)
    rw [extended_eq _ _ hy, extended_eq _ _ hu] at h
    exact h

theorem uniform_trace (s : ℝ) (x : Fin n → Fin (r + 1)) :
    extended s x 1 = (1 / ((r : ℝ) + 1)) ^ n := by
  have hs (k : ℕ) : scaled s k 1 = 1 := by simp [scaled, base]
  simp [extended, hs, total]

theorem lower_trace (s : ℝ) (k : ℕ) :
    scaled s k 0 =
      if 0 < s then (if k = 0 then 1 else 0)
      else if s = 0 then 1 else (k : ℝ) ^ (-s) := by
  rcases lt_trichotomy 0 s with h | h | h
  · simp [scaled, h.le, h, Real.zero_rpow h.ne']
  · subst s
    simp [scaled]
  · simp [scaled, h.not_ge, h.not_gt, h.ne, base]

end
end UnivariateML.ZipfMandelbrot.Shift
end
