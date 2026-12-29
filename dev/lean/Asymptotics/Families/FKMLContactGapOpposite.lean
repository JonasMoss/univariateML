module

public import Asymptotics.Families.FKMLContactGapOppositeCompare
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML opposite-shape drift with location fitted at contact

Issue #142. A synthetic shape a satisfies 1/a = 1/b + m. The path from
truth to a holds the observation fixed. The step from a to b holds its
distance from the far endpoint fixed.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {a b t k m H d p u v : ℝ}

private theorem chart_physical (ha : 0 < a) (u : ℝ) :
    physical (oppositeChart a) u = (gap a 1 u - 1)/a := by
  rw [← true_gap ha]
  simp only [physical,trueParam,oppositeChart,zero_add,one_mul,add_sub_cancel_left]
  field_simp

private theorem chart_shift (ht : 0 < t) (ha : 0 < a) :
    shift (oppositeChart t) (oppositeChart a) = t/a-1 := by
  simp only [shift,lower,unit,oppositeChart]
  field_simp
  ring

private theorem fixed_distance (ht : t ∈ Ioo (0:ℝ) 1) (ha : 0 < a)
    (hp : p ∈ Ioo (0:ℝ) 1) (hd : 0 < d)
    (he : gap t 1 p + (t/a-1) = t*d) :
    ∃ u ∈ Ioo (0:ℝ) 1, d = gap a 1 u/a ∧
      physical (oppositeChart a) u = physical (oppositeChart t) p := by
  have ht0 := ht.1
  have h₁ := (gap_inside ht0 one_pos hp).2
  have h₂ : d < 1+1/a := by
    apply lt_of_mul_lt_mul_left _ ht0.le
    rw [← he]
    rw [mul_add,mul_one_div]; linarith
  have h₃ : d*a ∈ Ioo (0:ℝ) (1+a/1) := by
    refine ⟨by positivity,(mul_lt_mul_of_pos_right h₂ ha).trans_eq ?_⟩
    field_simp
    ring
  obtain ⟨u,hu,hg⟩ := solve_gap ha one_pos h₃
  refine ⟨u,hu,by rw [hg,mul_div_cancel_right₀ _ ha.ne'],?_⟩
  rw [chart_physical ha,chart_physical ht0,hg]
  field_simp at he ⊢
  linarith

private theorem transfer_algebra {A B J K L : ℝ}
    (ht : t ∈ Ioo (0:ℝ) 1) (hd : 0 < d) (hm : 0 ≤ m) (hK : 0 < K) (hL : 0 < L)
    (he : gap t 1 p+H = t*d) (hJ : |J-1| ≤ L*|H|)
    (ha : |d*A| ≤ K) (hab : |d*A-d*B| ≤ K*m) :
    |B-J*A| ≤ (L+1)*K*(|H|+m)*(gap t 1 p+H)⁻¹ := by
  have h : d*|B-J*A| ≤ (L+1)*K*(|H|+m) := by
    rw [← abs_of_pos hd,← abs_mul,show d*(B-J*A) = (d*B-d*A)-(J-1)*(d*A) by ring]
    apply (abs_sub _ _).trans
    rw [abs_sub_comm (d*B),abs_mul]
    have h₁ := mul_le_mul hJ ha (abs_nonneg _) (by positivity)
    linarith [show 0 ≤ L*K*m by positivity,show 0 ≤ K*|H| by positivity]
  rw [he,← div_eq_mul_inv,le_div_iff₀ (mul_pos ht.1 hd),mul_comm, mul_assoc]
  exact (mul_le_of_le_one_left (mul_nonneg hd.le (abs_nonneg _)) ht.2.le).trans h

theorem opposite_drift (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) (1/2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ ∃ C > (0:ℝ),
    ∀ᶠ z : ℝ × ℝ in 𝓝 (t,0),
      let b := z.1
      let m := z.2
      let H := t*m+t/b-1
      0 ≤ m → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, gap t 1 p+H=t/b*gap b 1 v →
        |-b*leftScore b 1 v - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1)| ≤
          k*|poleTerm t 1 p H - basePole t 1 p| + |H| *W p + C*(|H|+m)*(gap t 1 p+H)⁻¹ := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht0 := ht'.1
  have hq := oppositeChart_mem ht'
  obtain ⟨W,hWm,hWi,hW⟩ := fast_envelope_closed hq ht hq.2.2 k hk
  obtain ⟨L,hL,hc⟩ := opposite_coefficient ht'
  obtain ⟨δ,hδ,hδ'⟩ := exists_between (show (0:ℝ) < 1/t-1 from
    sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2])))
  obtain ⟨K,hK,hcomp⟩ := distance_comparison hδ
  refine ⟨W,hWm,hWi,(L+1)*K,by positivity,?_⟩
  let A (z : ℝ × ℝ) := (1/z.1+z.2)⁻¹
  have hB : Tendsto (fun z : ℝ × ℝ ↦ 1/z.1) (𝓝 (t,0)) (𝓝 (1/t)) :=
    tendsto_const_nhds.div continuous_fst.continuousAt.tendsto ht0.ne'
  have hA : Tendsto A (𝓝 (t,0)) (𝓝 t) := by
    simpa [A] using (hB.add (continuous_snd.continuousAt (x:=(t,(0:ℝ)))).tendsto).inv₀
      (by simp [ht0.ne'])
  have hY := (show Continuous oppositeChart by unfold oppositeChart; fun_prop).continuousAt.tendsto.comp hA
  have hA' := (tendsto_const_nhds (x:=1)).div hA ht0.ne'
  have ht4 : 1/t < 4 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  filter_upwards [hY.eventually hW,hA.eventually hc,
    hB.eventually (le_mem_nhds (by linarith : 1+δ < 1/t)),
    hA'.eventually (ge_mem_nhds ht4),hA.eventually (Ioo_mem_nhds ht0 ht.2),
    continuous_fst.continuousAt.eventually (Ioo_mem_nhds ht0 ht.2)]
    with z hw hJ hb₀ ha₀ ha hb
  let a := A z
  intro b m H hm p hp v hv he
  have hb' : b ∈ Ioo (0:ℝ) 1 := hb
  have ha' : a ∈ Ioo (0:ℝ) 1 := ha
  have ha₁ : 1/a = 1/b+m := by simp [a,A,b,m]
  have hH : t/a-1 = H := by unfold H; rw [← mul_one_div t a,ha₁]; ring
  let d := gap b 1 v/b
  have hd : 0 < d := by
    have h := contact_distance hb'.1 hv.1
    unfold d
    rw [h]
    have := hb'.1
    have := hv.1
    positivity
  have hd' : gap t 1 p+H=t*d := by rw [he]; unfold d; ring
  obtain ⟨u,hu,hdu,hphys⟩ := fixed_distance ht' ha'.1 hp hd (by rwa [hH])
  have hy := oppositeChart_mem ha'
  have h₁ := fast_decompose hq hy ht0 ha' hphys
  have h₂ := hw hy rfl rfl p hp u hu hphys
  have hshift : shift (oppositeChart t) (oppositeChart a) = H :=
    (chart_shift ht0 ha'.1).trans hH
  change |fastDrift (oppositeChart t) (oppositeChart a) p u| ≤
    k*|poleTerm t 1 p (shift (oppositeChart t) (oppositeChart a))-basePole t 1 p| +
    |shift (oppositeChart t) (oppositeChart a)| *W p at h₂
  rw [hshift] at h₁ h₂
  change -coefficient (oppositeChart t) (oppositeChart a)*a*leftScore a 1 u =
    poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1 +
      fastDrift (oppositeChart t) (oppositeChart a) p u at h₁
  have hc' := hcomp a ha' b hb' hb₀ (by rw [ha₁]; exact le_add_of_nonneg_right hm)
    ha₀ u ⟨hu.1,hu.2.le⟩ v hv d hdu rfl
  have hj : |coefficient (oppositeChart t) (oppositeChart a)-1| ≤ L*|H| := by
    rw [← hH]; exact hJ
  have h₃ := transfer_algebra ht' hd hm hK hL hd' hj hc'.1
    (B:=-b*leftScore b 1 v) (by simpa only [ha₁,add_sub_cancel_left] using hc'.2)
  let M := coefficient (oppositeChart t) (oppositeChart a)*(-a*leftScore a 1 u)
  refine (abs_sub_le _ M _).trans ?_
  rw [add_comm (|_ - M|)]
  apply add_le_add _ h₃
  have h₄ : M - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1) =
      fastDrift (oppositeChart t) (oppositeChart a) p u := by unfold M; linarith
  rw [h₄]
  exact h₂

end Asymptotics.FKMLContact
