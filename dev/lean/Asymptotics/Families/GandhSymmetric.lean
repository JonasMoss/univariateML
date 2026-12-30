module

public import Asymptotics.Families.GandhHalf
import all Asymptotics.Families.GQuantileAttainment
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Symmetric Tukey tails at the exact polynomial order

The signed remainder after removing the leading power equals a multiple
of log of the absolute latent coordinate, plus a convergent correction.
Its sign distinguishes the two sides of h = 1 in critical samples.

## Deviations

The skew is held at zero and the tail at a positive value.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhSymmetric

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {h t y z : ℝ}


def f (h : ℝ) := base (Gandh.shape 0) h

def r (h : ℝ) := 1 + 1/h

def drift (h y : ℝ) := f h y + r h * log |y|

def w (h z : ℝ) := forward (Gandh.shape 0) 0 1 h z

theorem w_eq (h z : ℝ) : w h z = exp (h * (z^2/2)) * z := by
  simp [w,forward,Gandh.shape,Gandh.base]

theorem formula (hh : 0 < h) (hz : z ≠ 0) :
    drift h (w h z) = (1/h - 1) * log |z| - log (h + (z^2)⁻¹) := by
  have hg : f h (w h z) = score (Gandh.shape 0) 1 h z :=
    (GandhConsistency.transport 0 hh).base_eq _
  have hJ : jac (Gandh.shape 0) 1 h z = exp (h * (z^2/2)) * (1+h*z^2) := by
    simp [jac,Gandh.shape,Gandh.base,sq]
  have he : log (1+h*z^2) = 2 * log |z| + log (h + (z^2)⁻¹) := by
    have he' : 1+h*z^2 = |z|^2 * (h + (z^2)⁻¹) := by rw [sq_abs]; field_simp; ring
    rw [he',log_mul (by positivity) (by positivity),log_pow]
    norm_num
  rw [drift,hg,score,hJ,log_mul (exp_pos _).ne' (by positivity),he,w_eq,
    abs_mul,abs_of_pos (exp_pos _),log_mul (exp_pos _).ne' (abs_pos.mpr hz).ne',log_exp,r]
  field_simp
  ring

theorem diverges {ι : Type*} {l : Filter ι} {u : ι → ℝ} (hh : 0 < h)
    (hu : Tendsto (fun i ↦ |u i|) l atTop) :
    (0 < 1/h - 1 → Tendsto (fun i ↦ drift h (u i)) l atTop) ∧
    (1/h - 1 < 0 → Tendsto (fun i ↦ drift h (u i)) l atBot) := by
  choose v hv using fun i ↦ (GandhConsistency.transport 0 hh).onto (u i)
  have he (i : ι) : w h (v i) = u i := hv i
  have ht : Tendsto (fun i ↦ |v i|) l atTop := by
    refine tendsto_atTop.mpr fun b ↦ ?_
    let B := |b|+1
    filter_upwards [hu.eventually (eventually_gt_atTop (exp (h*(B^2/2))*B))] with i hi
    by_contra! hl
    have hb : |v i| ≤ B := hl.le.trans (by unfold B; linarith [le_abs_self b])
    have hsq : (v i)^2 ≤ B^2 := by rw [← sq_abs]; gcongr
    rw [← he,w_eq,abs_mul,abs_of_pos (exp_pos _)] at hi
    apply hi.not_ge
    gcongr
  have hs : Tendsto (fun i ↦ (v i)^2) l atTop := by
    simpa only [sq_abs] using ht.atTop_pow₀ (show 2 ≠ (0 : ℕ) by decide)
  have hw := ((tendsto_inv_atTop_zero.comp hs).const_add h).log (by simpa using hh.ne')
  have hlog := tendsto_log_atTop.comp ht
  have hf : (fun i ↦ (1/h - 1) * log |v i| - log (h + ((v i)^2)⁻¹)) =ᶠ[l]
      fun i ↦ drift h (u i) := by
    filter_upwards [ht.eventually (eventually_gt_atTop 0)] with i hi
    rw [← he,formula hh (abs_pos.mp hi)]
  rw [add_zero] at hw
  constructor
  · intro h'
    refine tendsto_atTop.mpr fun b ↦ ?_
    have hL := Tendsto.pos_mul_atTop h' tendsto_const_nhds hlog
    filter_upwards [hf,hL.eventually (eventually_ge_atTop (b+log h+1)),
      hw.eventually (gt_mem_nhds (lt_add_one (log h)))] with i hi h₁ h₂
    rw [← hi]
    simp only [Function.comp_apply] at h₁ h₂
    linarith
  · intro h'
    refine tendsto_atBot.mpr fun b ↦ ?_
    have hL := hlog.atTop_mul_neg h' tendsto_const_nhds
    filter_upwards [hf,hL.eventually (eventually_le_atBot (b+log h-1)),
      hw.eventually (lt_mem_nhds (sub_lt_self (log h) one_pos))] with i hi h₁ h₂
    rw [← hi]
    simp only [Function.comp_apply] at h₁ h₂
    linarith

theorem decompose (_hh : 0 < h) {q : V} (hq : q ∈ D) (hy : y ≠ q 0) :
    L (f h) y q = drift h ((y - q 0) / q 1) - r h * log |y - q 0| + (1/h) * log (q 1) := by
  have hs : 0 < q 1 := hq
  rw [L,drift,abs_div,abs_of_pos hs,log_div (abs_pos.mpr (sub_ne_zero.mpr hy)).ne' hs.ne',r]
  ring

def δ (y t h : ℝ) := if y = t then (-1:ℝ) else 1/h

theorem cancellation (hh : 0 < h) (he : atMedian x t * h = n - atMedian x t) :
    (∑ i, δ (x i) t h) = 0 := by
  have hδ (y : ℝ) : δ y t h =
      1/h - (if y = t then (1:ℝ) else 0) * (1+1/h) := by
    unfold δ
    split <;> ring
  simp_rw [hδ]
  rw [Finset.sum_sub_distrib,← Finset.sum_mul,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  unfold atMedian at he
  field_simp
  linarith

theorem unbounded (hn : 0 < n) (hh : 0 < h) (hl : h < 1)
    (he : atMedian x t * h = n - atMedian x t) :
    ¬ BddAbove (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = h ∧ m = t) := by
  rintro ⟨B,hB⟩
  let q (s : ℝ) : V := !₂[t,s]
  have ht : ∃ j, x j ≠ t := by
    by_contra! hu
    have h' : atMedian x t = n := by simp [atMedian,hu]
    rw [h',sub_self] at he
    exact (mul_pos (by positivity : 0 < (n:ℝ)) hh).ne' he
  obtain ⟨j,hj⟩ := ht
  have hf (i : Fin n) : ∀ᶠ s in 𝓝[>] (0:ℝ), (if i = j then B+1 else 0)
      + δ (x i) t h * log s ≤ L (f h) (x i) (q s) := by
    by_cases hi : x i = t
    · have hij : i ≠ j := fun he ↦ hj (he ▸ hi)
      have hz : f h 0 = 0 := by
        have hb := (GandhConsistency.transport 0 hh).base_eq 0
        simpa [f,score,jac,forward,Gandh.shape,Gandh.base] using hb
      filter_upwards with s
      change _ ≤ f h ((x i - t) / s) - log s
      simp [δ,hi,hij,hz]
    have ha : Tendsto (fun s ↦ |(x i - t)/s|) (𝓝[>] (0:ℝ)) atTop := by
      refine (tendsto_inv_nhdsGT_zero.const_mul_atTop (abs_pos.mpr (sub_ne_zero.mpr hi))).congr' ?_
      filter_upwards [self_mem_nhdsWithin] with s hs
      rw [abs_div,abs_of_pos (show 0 < s from hs),div_eq_mul_inv]
    have hd := (diverges hh ha).1 (sub_pos.mpr ((lt_div_iff₀ hh).mpr (by linarith)))
    filter_upwards [self_mem_nhdsWithin,hd.eventually
      (eventually_ge_atTop ((if i = j then B+1 else 0) + r h * log |x i - t|))] with s hs hs'
    rw [decompose hh (q := q s) hs hi,δ,ite_eq_right hi]
    change _ ≤ drift h ((x i - t)/s) - r h * log |x i - t| + (1/h) * log s
    linarith
  obtain ⟨s,hs,hu⟩ := ((show ∀ᶠ s in 𝓝[>] (0:ℝ), 0 < s from self_mem_nhdsWithin).and
    (eventually_all.mpr hf)).exists
  have hi := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hu i
  rw [Finset.sum_add_distrib,← Finset.sum_mul,cancellation hh he,zero_mul,add_zero] at hi
  simp only [Finset.sum_ite_eq',Finset.mem_univ,ite_true] at hi
  have tr := GandhConsistency.transport 0 hh
  choose z hz using fun i ↦ tr.surj (p := q s) hs (x i)
  have hle : (∑ i, L (f h) (x i) (q s)) ≤ B := by
    refine hB ⟨t,s,0,h,z,⟨rfl,rfl,rfl⟩,hs,hh.le,hz,
      fun _ ↦ tr.reg.positive hs hh.le _,Finset.sum_congr rfl ?_⟩
    intro i _
    rw [← hz i]
    exact (tr.score_eq (p := q s) hs (z i)).symm
  linarith

theorem small (hh : 1 < h) {d : ℝ} (hd : 0 < d) (B : ℝ) :
    ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s → d ≤ |y - q 0| →
      L (f h) y q ≤ B + (1/h) * log s := by
  have hp := zero_lt_one.trans hh
  have he : Tendsto (fun z : ℝ ↦ |id z|) (comap abs atTop) atTop := tendsto_comap
  have ht := (diverges hp he).2 (sub_neg.mpr ((div_lt_iff₀ hp).mpr (by linarith)))
  obtain ⟨U,hU,hu⟩ := mem_comap.mp (ht.eventually (eventually_le_atBot (B + r h * log d)))
  have hs : Tendsto (fun s ↦ d/s) (𝓝[>] (0:ℝ)) atTop := by
    simp_rw [div_eq_mul_inv]
    exact tendsto_inv_nhdsGT_zero.const_mul_atTop hd
  obtain ⟨M,hM⟩ := mem_atTop_sets.mp hU
  filter_upwards [self_mem_nhdsWithin,hs.eventually (eventually_ge_atTop M)] with s hs' hs'' q hq hy
  have hs₀ : 0 < s := hs'
  have hd' : 0 < q 1 := hq.symm ▸ hs₀
  have hl : M ≤ |(y - q 0)/q 1| := by
    rw [abs_div,hq,abs_of_pos hs₀]
    exact hs''.trans (div_le_div_of_nonneg_right hy hs₀.le)
  have hf : drift h ((y - q 0)/q 1) ≤ B + r h * log d := hu (hM _ hl)
  rw [decompose hp (q := q) hd' (sub_ne_zero.mp (abs_pos.mp (hd.trans_le hy))),← hq]
  have hr : 0 < r h := by unfold r; positivity
  linarith [mul_le_mul_of_nonneg_left (log_le_log hd hy) hr.le]

end
end Asymptotics.GandhSymmetric
end
