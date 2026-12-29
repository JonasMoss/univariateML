module

public import Asymptotics.Families.FKMLContactTripleDriftDistance
import all Asymptotics.Families.FKMLContactGapOpposite
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite-shape drift when both scale and location are fitted

Issue #142. Choose the synthetic reciprocal shape to match the far endpoint
and compare the distance-weighted scores through a scale contraction.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {t k : ℝ}

private theorem triple_error {b σ m H a : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    (hb : 0 < b) (hb' : 1/b ≤ 4) (hm : 0 ≤ m)
    (h : 1/a = m+σ*(1+1/b)-1) (he : H = t/a-1) :
    |1/a-σ/b| + |σ-1| ≤ 16*(|H|+m+|b-t|) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' : 1/t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [ht.1])
  have h₁ : |1/a-1/t| ≤ 2*|H| := by
    rw [show 1/a-1/t = (1/t)*H by rw [he]; field_simp,
      abs_mul,abs_of_pos (one_div_pos.mpr ht0)]
    exact mul_le_mul_of_nonneg_right ht' (abs_nonneg _)
  have h₂ : |1/t-1/b| ≤ 8*|b-t| := by
    rw [show 1/t-1/b = (1/t)*(1/b)*(b-t) by field_simp,abs_mul,
      abs_of_pos (by positivity)]
    exact mul_le_mul_of_nonneg_right ((mul_le_mul ht' hb' (by positivity) (by norm_num)).trans
      (by norm_num)) (abs_nonneg _)
  have h₃ : |σ-1| ≤ 2*|H| + 8*|b-t| + m := by
    apply (le_mul_of_one_le_right (abs_nonneg _) (show 1 ≤ 1+1/b by
      exact le_add_of_nonneg_right (by positivity))).trans
    rw [← abs_of_pos (show 0 < 1+1/b by positivity),← abs_mul,
      show (σ-1)*(1+1/b) = (1/a-1/b)-m by rw [h];ring]
    apply (abs_sub _ _).trans
    rw [abs_of_nonneg hm]
    exact add_le_add ((abs_sub_le _ (1/t) _).trans (add_le_add h₁ h₂)) le_rfl
  rw [show 1/a-σ/b = m+(σ-1) by rw [h];ring]
  linarith [abs_add_le m (σ-1),abs_of_nonneg hm,abs_nonneg H]

theorem triple_drift (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ ∃ C > (0:ℝ),
    ∀ᶠ z : ℝ × ℝ × ℝ in 𝓝 (t,1,0),
      let b := z.1
      let σ := z.2.1
      let m := z.2.2
      let H := t*m+t*σ*(1+1/b)-(1+t)
      0 ≤ m → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, gap t 1 p+H=t*σ/b*gap b 1 v →
        |-b*leftScore b 1 v - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1)| ≤
          k*|poleTerm t 1 p H - basePole t 1 p| + |H| *W p + C*(|H|+m+|b-t|)*(gap t 1 p+H)⁻¹ := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht0 := ht'.1
  obtain ⟨W,hWm,hWi,C,hC,hW⟩ := opposite_drift ht hk
  obtain ⟨δ,hδ,hδ'⟩ := exists_between (show (0:ℝ) < 1/t-1 from
    sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2])))
  obtain ⟨K,hK,hcomp⟩ := triple_distance hδ
  refine ⟨W,hWm,hWi,C+16*K,by positivity,?_⟩
  let A (z : ℝ × ℝ × ℝ) := (z.2.2+z.2.1*(1+1/z.1)-1)⁻¹
  let z₀ : ℝ × ℝ × ℝ := (t,1,0)
  have hB : Tendsto (fun z : ℝ × ℝ × ℝ ↦ z.1) (𝓝 z₀) (𝓝 t) := continuous_fst.continuousAt
  have hS : Tendsto (fun z : ℝ × ℝ × ℝ ↦ z.2.1) (𝓝 z₀) (𝓝 1) :=
    (continuous_fst.comp continuous_snd).continuousAt
  have hA : Tendsto A (𝓝 z₀) (𝓝 t) := by
    have ha : ContinuousAt A z₀ := by
      unfold A z₀
      fun_prop (disch := simp [ht0.ne'])
    simpa [A,z₀] using ha.tendsto
  have hY := hA.prodMk_nhds (tendsto_const_nhds (x:=(0:ℝ)))
  have ht4 : 1/t < 4 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have hbox : ∀ᶠ a in 𝓝 t, reciprocalBox δ a := by
    have hr := (tendsto_const_nhds (x:=(1:ℝ))).div (tendsto_id : Tendsto id (𝓝 t) (𝓝 t)) ht0.ne'
    have ho : ∀ᶠ a in 𝓝 t, a ∈ Ioo (0:ℝ) 1 := Ioo_mem_nhds ht0 ht.2
    exact ho.and
      (hr.eventually (Icc_mem_nhds (by linarith : 1+δ < 1/t) ht4))
  have hD := hB.div hS one_ne_zero
  have hM := hA.mul hS
  rw [div_one] at hD
  rw [mul_one] at hM
  filter_upwards [hY.eventually hW,hA.eventually hbox,hB.eventually hbox,
    hD.eventually hbox,hM.eventually hbox,hS.eventually
      (Ioo_mem_nhds (by norm_num : (1/2:ℝ) < 1) (by norm_num : (1:ℝ)<2))]
    with z hw ha hb hc hd₀ hs
  let a := A z
  intro b σ m H hm p hp v hv he
  have hb' : 0 < b := hb.1.1
  have ha' : 0 < a := ha.1.1
  have hs' : 0 < σ := by linarith [show 1/2 < σ from hs.1]
  have ha₁ : 1/a = m+σ*(1+1/b)-1 := by simp [a,A,b,m,σ]
  have hH : t/A z-1 = H := by change t/a-1 = H; unfold H; rw [← mul_one_div t a,ha₁]; ring
  let d := σ*(gap b 1 v/b)
  have hd : 0 < d := by
    unfold d
    rw [contact_distance hb' hv.1]
    have := hv.1
    positivity
  have hd' : gap t 1 p+H=t*d := by rw [he]; unfold d; ring
  obtain ⟨u,hu,hdu,_⟩ := fixed_distance ht' ha' hp hd (by rw [← hH] at hd'; exact hd')
  have he' : gap t 1 p+H=t/a*gap a 1 u := by rw [hd',hdu]; ring
  have hw' := hw (le_refl (0:ℝ)) p hp u ⟨hu.1,hu.2.le⟩ (by simpa only [mul_zero,
    zero_add,hH] using he')
  simp only [mul_zero,zero_add,add_zero,hH] at hw'
  have hc' := hcomp a b σ ha hb hc hd₀ hs u ⟨hu.1,hu.2.le⟩ v hv d hdu rfl
  have hc := hc'.trans (mul_le_mul_of_nonneg_left
    (triple_error ht hb' hb.2.2 hm ha₁ hH.symm) hK.le)
  have h₁ : |-b*leftScore b 1 v - -a*leftScore a 1 u| ≤ K*(16*(|H|+m+|b-t|))*(gap t 1 p+H)⁻¹ := by
    rw [abs_sub_comm,hd',← div_eq_mul_inv,le_div_iff₀ (mul_pos ht0 hd),
      mul_comm, mul_assoc]
    rw [← mul_sub,abs_mul,abs_of_pos hd] at hc
    exact (mul_le_of_le_one_left (mul_nonneg hd.le (abs_nonneg _)) ht.2.le).trans hc
  apply (abs_sub_le _ (-a*leftScore a 1 u) _).trans
  apply (add_le_add h₁ hw').trans
  have hq : 0 ≤ (gap t 1 p+H)⁻¹ := by rw [hd']; positivity
  linarith only [mul_nonneg (mul_nonneg hC.le (add_nonneg hm (abs_nonneg (b-t)))) hq]

end Asymptotics.FKMLContact
