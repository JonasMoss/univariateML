module

public import Asymptotics.Families.ParetoClanUnitJointSelection
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.ParetoClanUnitJointBounds
open ParetoClanUnitJointContrast
local notation "V" => GB2.Parameter

noncomputable def smoothDerivative (q : V) (x : ℝ) :=
  (q 3)^(-(q 0))*(q 0)*x^(q 0-1)/(1+(q 3)^(-(q 0))*x^(q 0))

theorem smooth_hasDerivAt {q : V} (hq : q∈GB2.domain) {x : ℝ} (hx : 0<x) :
    HasDerivAt (smooth q) (smoothDerivative q x) x := by
  have H := ((hasDerivAt_id x).rpow_const (p:=q 0) (Or.inl hx.ne')).const_mul ((q 3)^(-(q 0)))
  have H' := (H.const_add 1).log (show 1+(q 3)^(-(q 0))*x^(q 0)≠0 from
    (add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg (rpow_nonneg hq.2.2.2.le _) (rpow_nonneg hx.le _))).ne')
  convert H' using 1
  · rfl
  · unfold smoothDerivative
    simp
    ring

theorem smoothDerivative_pos {q : V} (hq : q∈GB2.domain) {x : ℝ} (hx : 0<x) :
    0<smoothDerivative q x := by
  unfold smoothDerivative
  exact div_pos (mul_pos (mul_pos (rpow_pos_of_pos hq.2.2.2 _) hq.1) (rpow_pos_of_pos hx _))
    (by positivity [hq.2.2.2])

theorem smoothDerivative_continuousOn {K : Set V} (hK : K⊆GB2.domain)
    {a b : ℝ} (ha : 0<a) :
    ContinuousOn (fun z : V×ℝ ↦ smoothDerivative z.1 z.2) (K×ˢ Icc a b) := by
  intro z hz
  have hq := hK hz.1
  have hx := ha.trans_le hz.2.1
  have hQ (i : Fin 4) : ContinuousAt (fun z : V×ℝ ↦ z.1 i) z :=
    ((PiLp.continuous_apply 2 _ i).comp continuous_fst).continuousAt
  have hS : ContinuousAt (fun z : V×ℝ ↦ (z.1 3)^(-(z.1 0))) z :=
    (Real.continuousAt_rpow _ (Or.inl hq.2.2.2.ne')).comp₂ (hQ 3) (hQ 0).neg
  have hX : ContinuousAt (fun z : V×ℝ ↦ z.2^(z.1 0-1)) z :=
    (Real.continuousAt_rpow _ (Or.inl hx.ne')).comp₂ continuous_snd.continuousAt ((hQ 0).sub continuousAt_const)
  have hX' : ContinuousAt (fun z : V×ℝ ↦ z.2^(z.1 0)) z :=
    (Real.continuousAt_rpow _ (Or.inl hx.ne')).comp₂ continuous_snd.continuousAt (hQ 0)
  exact (((hS.mul (hQ 0)).mul hX).div (continuousAt_const.add (hS.mul hX'))
    (show 1+(z.1 3)^(-(z.1 0))*z.2^(z.1 0)≠0 from
      (add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg (rpow_nonneg hq.2.2.2.le _) (rpow_nonneg hx.le _))).ne')).continuousWithinAt

/-- A deterministic uniform lower bound for the smooth shift loss
on any interior data window. -/
theorem smooth_shift_uniform_lower {K : Set V} (hK : IsCompact K) (hKD : K⊆GB2.domain)
    (hne : K.Nonempty) :
    ∃ c>0,∀ q∈K,∀ x∈Icc (1/2:ℝ) 2,∀ t∈Ioc (0:ℝ) 1,
      c*t≤smooth q (x+t)-smooth q x := by
  obtain ⟨z,hz,hmin⟩ := (hK.prod isCompact_Icc).exists_isMinOn
    (hne.prod (nonempty_Icc.mpr (by norm_num : (1/2:ℝ)≤3)))
    (smoothDerivative_continuousOn hKD (by norm_num))
  let c := smoothDerivative z.1 z.2
  have hc : 0<c := smoothDerivative_pos (hKD hz.1) (by linarith [hz.2.1])
  refine ⟨c,hc,?_⟩
  intro q hq x hx t ht
  have hqD := hKD hq
  have hxt : x<x+t := lt_add_of_pos_right _ ht.1
  have h0 : 0<x := by linarith [hx.1]
  obtain ⟨y,hy,hSlope⟩ := exists_hasDerivAt_eq_slope (f:=smooth q) (f':=smoothDerivative q)
    hxt (fun y hy ↦ (smooth_hasDerivAt hqD (h0.trans_le hy.1)).continuousAt.continuousWithinAt)
    (fun y hy ↦ smooth_hasDerivAt hqD (h0.trans hy.1))
  have hy' : y∈Icc (1/2:ℝ) 3 := ⟨hx.1.trans hy.1.le,by linarith [hy.2,hx.2,ht.2]⟩
  have H : c≤smoothDerivative q y := hmin (show (q,y)∈K×ˢ Icc (1/2:ℝ) 3 from ⟨hq,hy'⟩)
  rw [hSlope,add_sub_cancel_left] at H
  exact (le_div_iff₀ ht.1).mp H

theorem log_shift_bound {x t : ℝ} (hx : 0<x) (ht : 0≤t) :
    log (x+t)-log x≤t/x := by
  have H := log_le_sub_one_of_pos (div_pos (add_pos_of_pos_of_nonneg hx ht) hx)
  rw [log_div (add_pos_of_pos_of_nonneg hx ht).ne' hx.ne',add_div,div_self hx.ne'] at H
  linarith

/-- On the relative-clearance event the tiny inward trial has a vanishing
retained log shift. No first inverse moment is used. -/
theorem tiny_trial_bound {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m W : ℝ}
    (hn : 0<n) (hm : 0<m) (hW : 0<W)
    (hgap : ∀ i,i≠j → m/W≤d i) :
    (∑ i∈Finset.univ.erase j,(log (d i+m/(n:ℝ)^2)-log (d i)))≤W/n := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have h (i : Fin n) (hi : i∈Finset.univ.erase j) :
      log (d i+m/(n:ℝ)^2)-log (d i)≤W/(n:ℝ)^2 := by
    have H := hgap i (Finset.mem_erase.mp hi).1
    have hd : 0<d i := (div_pos hm hW).trans_le H
    apply (log_shift_bound hd (by positivity)).trans
    have hh : m≤d i*W := (div_le_iff₀ hW).mp H
    apply (div_le_iff₀ hd).mpr
    rw [div_mul_eq_mul_div]
    exact div_le_div_of_nonneg_right (by simpa [mul_comm] using hh) (by positivity)
  have H := Finset.sum_le_sum h
  simp only [Finset.sum_const,nsmul_eq_mul] at H
  have hcard : ((Finset.univ.erase j).card:ℝ)≤n := by exact_mod_cast ((Finset.card_le_card (Finset.erase_subset j Finset.univ)).trans_eq (by simp))
  apply H.trans
  calc
    _ ≤ (n:ℝ)*(W/(n:ℝ)^2) := mul_le_mul_of_nonneg_right hcard (by positivity)
    _ = W/n := by field_simp

end Asymptotics.ParetoClanUnitJointBounds
