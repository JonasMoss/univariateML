module

public import Asymptotics.Families.FKMLContactBothNoise
public import Asymptotics.Families.FKMLContactFreeBothDrift
public import Asymptotics.Families.FKMLContactLeftBothGeometry
public import Asymptotics.Families.FKMLContactLeftOppositeChange
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform opposite score error for two free FKML shapes, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def bothDistance (a σ e H : ℝ) := |H|+|e|+|σ-1|+|a-1|

private theorem change_bound {b a σ t v y : ℝ} (hb : b ∈ Ico (1/3:ℝ) 1)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hs : σ ∈ Icc (1/2:ℝ) 2)
    (hr : t*σ/b ∈ Icc (1/2:ℝ) 2) (hv : v ∈ Ioo (0:ℝ) 1)
    (he : t*σ/b*gap b a v = y) :
    0 < y ∧ |-b*leftScore b a v - -b*leftScore b 1 v| ≤ 1024*(1-a)*y⁻¹ := by
  obtain ⟨h₀,_,h₂,h₃⟩ := effective_bounds hb ha hs hv
  have hb0 : 0 < b := by linarith [hb.1]
  have hs0 : 0 < σ := by linarith [hs.1]
  have hg : 0 < gap b 1 v := by
    rw [opposite_contact_gap]
    have := hv.1
    positivity
  have h₁ : 0 < effective a b σ v := hs0.trans_le h₀
  have hx : 0 < gap b a v := pos_of_mul_pos_right (h₃ ▸ mul_pos h₁ hg :
    0 < σ * gap b a v) hs0.le
  have hy : 0 < y := he ▸ mul_pos (by linarith [hr.1] : 0 < t*σ/b) hx
  have hu : gap b a v ≤ 8*gap b 1 v := by
    linarith only [mul_le_mul_of_nonneg_right hs.1 hx.le,h₃,
      mul_le_mul_of_nonneg_right (show effective a b σ v ≤ 4 by
        linarith [(abs_le.mp h₂).2,ha.1,hs.2]) hg.le]
  have hi : (gap b 1 v)⁻¹ ≤ 16*y⁻¹ := by
    rw [← div_eq_mul_inv,le_div_iff₀ hy,inv_mul_eq_div,div_le_iff₀ hg]
    linarith only [he,mul_le_mul_of_nonneg_right hr.2 hx.le,hu]
  refine ⟨hy,?_⟩
  rw [← mul_sub,abs_mul,abs_neg,abs_of_pos hb0]
  apply (mul_le_of_le_one_left (abs_nonneg _) hb.2.le).trans
  apply (left_opposite_change hb ha hv).trans
  have h := sub_nonneg.mpr ha.2
  linarith only [mul_le_mul_of_nonneg_left hi h,mul_nonneg h (inv_nonneg.mpr hy.le)]

set_option maxHeartbeats 800000 in
theorem both_error {t k : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ V : ℝ → ℝ, Measurable V ∧ Integrable V unitLaw ∧ ∃ δ > (0:ℝ),
      ∀ {a σ e H p v : ℝ}, bothDistance a σ e H ≤ δ → 0 ≤ e → a ≤ 1 →
      p ∈ Ioo (0:ℝ) 1 → v ∈ Ioo (0:ℝ) 1 →
      let b := farShape t e H a σ
      t*σ/b*gap b a v = gap t 1 p+H →
      |-b*leftScore b a v - poleTerm t 1 p H - bothNoise t p| ≤
        V p*bothDistance a σ e H + k*|poleTerm t 1 p H-basePole t 1 p| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht1 : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hk0 := hk.1
  obtain ⟨W,hW,hI,C,hC,hw⟩ := effective_drift ht
    (show k/2 ∈ Ioc (0:ℝ) (1/2) from ⟨half_pos hk.1,by linarith [hk.2]⟩)
  obtain ⟨r,hr,hr'⟩ := Metric.mem_nhds_iff.mp hw
  obtain ⟨u,hu,hu'⟩ := both_geometry ht
  let K := 40*C+1024
  have hK : 0 < K := by unfold K; positivity
  refine ⟨fun p ↦ |W p|+K*(gap t 1 p)⁻¹,hW.norm.add
    (measurable_const.mul (measurable_gap t 1).inv),hI.abs.add
    ((inv_integrable ⟨ht0,ht.2⟩ ⟨by norm_num,le_rfl⟩).const_mul K),
    min u (min (r/64) (k/2*(1/t-1)/K)),by positivity,?_⟩
  intro a σ e H p v hd he ha hp hv b hg
  let d := bothDistance a σ e H
  change d ≤ _ at hd
  simp only [le_min_iff] at hd
  obtain ⟨hb,hs,hb',heq,ha',hσ⟩ := hu' a σ e H hd.1
  have ht' : |b-t| ≤ 32*d := hb'
  have h₀ : |H|+|e|+|σ-1|+|a-1| = d := rfl
  have h₁ := abs_nonneg H
  have h₂ := abs_nonneg e
  have h₃ := abs_nonneg (σ-1)
  have h₄ := abs_nonneg (a-1)
  have hz : ((a,b),σ,e) ∈ Metric.ball (((1:ℝ),t),(1:ℝ),(0:ℝ)) r := by
    simp only [Metric.mem_ball,Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero]
    refine ⟨⟨?_,?_⟩,?_,?_⟩ <;> linarith only [hd.2.1,hr,ht',h₀,h₁,h₂,h₃,h₄]
  have hh := hr' hz
  change 0 ≤ e → a ≤ 1 → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioo (0:ℝ) 1, _ at hh
  specialize hh he ha p hp v hv
  dsimp only at hh
  change H = t*e+t*σ*(1/a+1/b)-(1+t) at heq
  rw [← heq] at hh
  specialize hh hg.symm
  obtain ⟨hy,hc⟩ := change_bound (b:=b) ⟨hb.1.le,hb.2⟩ ⟨ha',ha⟩ hσ hs hv hg
  have hΔ : poleTerm t 1 p H-basePole t 1 p =
      (1/t-1)*((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹) := by
    rw [basePole,poleTerm,poleTerm,add_zero,← mul_sub,sub_sub_sub_cancel_right]
  rw [hΔ,abs_mul,abs_of_pos ht1] at hh ⊢
  have hd0 : 0 ≤ d := by rw [← h₀]; positivity
  have hD : 1-a ≤ d := by linarith only [neg_le_abs (a-1),h₀,h₁,h₂,h₃]
  have hE : |H|+e+|b-t|+(1-a) ≤ 40*d := by
    linarith only [ht',hD,le_abs_self e,h₀,h₁,h₂,h₃,h₄]
  have hF := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hE hC.le) (inv_nonneg.mpr hy.le)
  have hG := mul_le_mul_of_nonneg_right hD (inv_nonneg.mpr hy.le)
  have hU := mul_le_mul_of_nonneg_left
    (le_abs_self ((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹)) (mul_nonneg hK.le hd0)
  have hV := mul_le_mul_of_nonneg_right ((le_div_iff₀ hK).mp hd.2.2)
    (abs_nonneg ((gap t 1 p+H)⁻¹-(gap t 1 p)⁻¹))
  have hT := mul_le_mul_of_nonneg_left (le_abs_self (W p)) h₁
  have hR := mul_le_mul_of_nonneg_right (show |H| ≤ d by linarith only [h₀,h₂,h₃,h₄])
    (abs_nonneg (W p))
  unfold bothNoise
  change _ ≤ (|W p|+K*(gap t 1 p)⁻¹)*d + _
  unfold K at hU hV ⊢
  rw [abs_le] at hc hh ⊢
  constructor <;> linarith only [hc,hh,hF,hG,hU,hV,hT,hR]

end Asymptotics.FKMLContact
