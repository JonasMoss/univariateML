module

public import Asymptotics.Families.FKMLContactTripleDrift
public import Asymptotics.Families.FKMLContactFreeEffective
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite score drift with both FKML shapes free, issue #142

For each observation the effective scale matches its opposite gap.
An additional nonnegative location shift keeps the opposite endpoint fixed.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

theorem effective_drift {t k : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ ∃ C > (0:ℝ),
    ∀ᶠ z : (ℝ × ℝ) × ℝ × ℝ in 𝓝 ((1,t),1,0),
      let a := z.1.1
      let b := z.1.2
      let σ := z.2.1
      let m := z.2.2
      let H := t*m+t*σ*(1/a+1/b)-(1+t)
      0 ≤ m → a ≤ 1 → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioo (0:ℝ) 1, gap t 1 p+H=t*σ/b*gap b a v →
        |-b*leftScore b 1 v - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1)| ≤
          k*|poleTerm t 1 p H - basePole t 1 p| + |H| *W p +
            C*(|H|+m+|b-t|+(1-a))*(gap t 1 p+H)⁻¹ := by
  obtain ⟨W,hWm,hWi,C,hC,hW⟩ := triple_drift ht hk
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp hW
  refine ⟨W,hWm,hWi,4*C,by positivity,?_⟩
  have ht' : 1/3 < t := by linarith [ht.1]
  have ht₁ := sub_pos.mpr ht.2
  have ht₂ := sub_pos.mpr ht'
  filter_upwards [Metric.ball_mem_nhds (((1:ℝ),t),(1:ℝ),(0:ℝ))
      (show 0 < min (δ/8) (min (1/2) (min (t-1/3) (1-t))) by positivity)]
    with z hz a b σ m H hm ha p hp v hv he
  change ((a,b),σ,m) ∈ Metric.ball (((1:ℝ),t),(1:ℝ),(0:ℝ)) _ at hz
  simp only [Metric.mem_ball,Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero] at hz
  simp only [lt_min_iff] at hz
  obtain ⟨⟨ha',hb'⟩,hσ',hm'⟩ := hz
  have ha₀ : a ∈ Icc (1/2:ℝ) 1 := ⟨by linarith [(abs_lt.mp ha'.2.1).1],ha⟩
  have hb₀ : b ∈ Ico (1/3:ℝ) 1 :=
    ⟨by linarith [(abs_lt.mp hb'.2.2.1).1],by linarith [(abs_lt.mp hb'.2.2.2).2]⟩
  have hσ₀ : σ ∈ Icc (1/2:ℝ) 2 := by constructor <;> linarith [(abs_lt.mp hσ'.2.1).1,
    (abs_lt.mp hσ'.2.1).2]
  have ha0 : 0 < a := by linarith [ha₀.1]
  have hb0 : 0 < b := by linarith [hb₀.1]
  have hs0 : 0 < σ := by linarith [hσ₀.1]
  let S := effective a b σ v
  let M := m+σ*(1/a+1/b)-S*(1+1/b)
  obtain ⟨hs,hL,hE,hg⟩ := effective_bounds hb₀ ha₀ hσ₀ hv
  have hM : 0 ≤ M := by unfold M S; linarith
  have hM' : M ≤ m+4*(1-a) := by
    have hi : σ*(1/a-1) ≤ 4*(1-a) := by
      field_simp
      nlinarith [mul_nonneg (show 0 ≤ 4*a-σ by linarith [ha₀.1,hσ₀.2]) (sub_nonneg.mpr ha)]
    unfold M S
    linarith only [hi,mul_le_mul_of_nonneg_right hs (by positivity : 0 ≤ 1+1/b)]
  have hnear : (b,S,M) ∈ Metric.ball ((t,1,0) : ℝ × ℝ × ℝ) δ := by
    simp only [Metric.mem_ball,Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero,abs_of_nonneg hM]
    refine ⟨by linarith [hb'.1],?_,?_⟩
    · apply (abs_sub_le S σ 1).trans_lt
      unfold S
      linarith [hσ'.1,(abs_lt.mp ha'.1).1]
    linarith [(abs_lt.mp hm'.1).2,(abs_lt.mp ha'.1).1]
  have hH : t*M+t*S*(1+1/b)-(1+t) = H := by unfold M H; ring
  have hgap : gap t 1 p+H = t*S/b*gap b 1 v := by
    rw [he,show t*S/b*gap b 1 v = t/b*(S*gap b 1 v) by ring,hg]
    ring
  have hbound := hball hnear hM p hp v ⟨hv.1,hv.2.le⟩ (by rw [hH]; exact hgap)
  dsimp only at hbound
  rw [hH] at hbound
  have hpos : 0 < gap t 1 p+H := by
    have ht0 : 0 < t := by linarith [ht.1]
    have hs' : 0 < S := hs0.trans_le hs
    have hv' := (rpow_pos_of_pos hv.1 b).trans_le
      (power_le_gap hb0 (by constructor <;> norm_num : (1:ℝ) ∈ Icc (-1:ℝ) 1) ⟨hv.1.le,hv.2⟩)
    rw [hgap]
    positivity
  apply hbound.trans
  apply add_le_add_right
  apply mul_le_mul_of_nonneg_right _ (inv_nonneg.mpr hpos.le)
  rw [mul_comm 4 C,mul_assoc]
  apply mul_le_mul_of_nonneg_left _ hC.le
  linarith [abs_nonneg H,abs_nonneg (b-t)]

end Asymptotics.FKMLContact
