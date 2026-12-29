module

public import Asymptotics.Families.FKMLContactGapScaleDistance
import all Asymptotics.Families.FKMLContactGapOpposite
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite-shape drift with scale fitted at FKML contact

Issue #142. The synthetic reciprocal shape (1-m)/b gives the same
shift H. The distance comparison controls the remaining change after
multiplying the score by the contracted distance.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {t k : ℝ}

theorem scale_opposite_drift (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ ∃ C > (0:ℝ),
    ∀ᶠ z : ℝ × ℝ in 𝓝 (t,0),
      let b := z.1
      let m := z.2
      let H := t*(1-m)/b-1
      0 ≤ m → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, gap t 1 p+H=t/b*(1-m)*gap b 1 v →
        |-b*leftScore b 1 v - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1)| ≤
          k*|poleTerm t 1 p H - basePole t 1 p| + |H| *W p + C*(|H|+m)*(gap t 1 p+H)⁻¹ := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht0 := ht'.1
  obtain ⟨W,hWm,hWi,C,hC,hW⟩ := opposite_drift ht hk
  obtain ⟨δ,hδ,hδ'⟩ := exists_between (show (0:ℝ) < 1/t-1 from
    sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2])))
  obtain ⟨K,hK,hcomp⟩ := scaled_distance_comparison hδ
  refine ⟨W,hWm,hWi,C+K,by positivity,?_⟩
  let A (z : ℝ × ℝ) := ((1-z.2)/z.1)⁻¹
  have hB : Tendsto (fun z : ℝ × ℝ ↦ 1/z.1) (𝓝 (t,0)) (𝓝 (1/t)) :=
    tendsto_const_nhds.div continuous_fst.continuousAt.tendsto ht0.ne'
  have hA : Tendsto A (𝓝 (t,0)) (𝓝 t) := by
    have ha : ContinuousAt A (t,0) := by unfold A; fun_prop (disch := simp [ht0.ne'])
    simpa [A] using ha.tendsto
  have hY := hA.prodMk_nhds (tendsto_const_nhds (x:=(0:ℝ)))
  have hA' := (tendsto_const_nhds (x:=1)).div hA ht0.ne'
  have ht4 : 1/t < 4 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  filter_upwards [hY.eventually hW,hA'.eventually (le_mem_nhds (by linarith : 1+δ < 1/t)),
    hB.eventually (ge_mem_nhds ht4),hA.eventually (lt_mem_nhds ht0),
    continuous_fst.continuousAt.eventually (lt_mem_nhds ht0),
    continuous_snd.continuousAt.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2))]
    with z hw ha₀ hb₀ ha hb hm'
  let a := A z
  intro b m H hm p hp v hv he
  have hb' : 0 < b := hb
  have ha' : 0 < a := ha
  have hs : 0 < 1-m := by linarith [show m < 1/2 from hm']
  have ha₁ : 1/a = (1-m)/b := by simp [a,A,b,m]
  have hH : t/A z-1 = H := by change t/a-1 = H; unfold H; rw [← mul_one_div t a,ha₁]; ring
  let d := (1-m)*(gap b 1 v/b)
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
  have hc := hcomp m ⟨hm,hm'⟩ a b ha' hb' ha₀ hb₀ ha₁ u ⟨hu.1,hu.2.le⟩ v hv d hdu rfl
  have h₁ : |-b*leftScore b 1 v - -a*leftScore a 1 u| ≤ K*m*(gap t 1 p+H)⁻¹ := by
    rw [abs_sub_comm,hd',← div_eq_mul_inv,le_div_iff₀ (mul_pos ht0 hd),
      mul_comm, mul_assoc]
    rw [← mul_sub,abs_mul,abs_of_pos hd] at hc
    exact (mul_le_of_le_one_left (mul_nonneg hd.le (abs_nonneg _)) ht.2.le).trans hc
  apply (abs_sub_le _ (-a*leftScore a 1 u) _).trans
  apply (add_le_add h₁ hw').trans
  have hq : 0 ≤ (gap t 1 p+H)⁻¹ := by rw [hd']; positivity
  linarith only [mul_nonneg (mul_nonneg hK.le (abs_nonneg H)) hq,
    mul_nonneg (mul_nonneg hC.le hm) hq]

end Asymptotics.FKMLContact
