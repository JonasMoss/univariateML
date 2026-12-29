module

public import Asymptotics.Families.FKMLContactGapOpposite
import all Asymptotics.Families.FKMLContactGapOppositeCompare
import all Asymptotics.Families.FKMLContactRegularOppositeNorm
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing normalized shape scores when scale contracts

Issue #142. A contraction by 1-m changes the physical distance d and the
reciprocal shape c to (1-m)d and (1-m)c. In normalized coordinates
both the score and the term d log d change by at most a constant times m.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {m δ c b x y d : ℝ}

private theorem contraction_log (hm : m ∈ Ico (0:ℝ) (1/2)) : -log (1-m) ≤ 2*m := by
  have hs : 0 < 1-m := by linarith [hm.2]
  have h := log_le_sub_one_of_pos (inv_pos.mpr hs)
  rw [log_inv] at h
  apply h.trans
  rw [sub_le_iff_le_add, inv_le_iff_one_le_mul₀ hs]
  nlinarith [hm.1,hm.2]

private theorem power_contract (hδ : 0 < δ) (hm : m ∈ Ico (0:ℝ) (1/2))
    (hc : 1+δ ≤ c) (hb : b ≤ 4) (h : c = (1-m)*b)
    (hx : x ∈ Ioc (0:ℝ) 1) (hy : y ∈ Ioc (0:ℝ) 1)
    (he : x*(c+x^(c-1)) = (1-m)*(y*(b+y^(b-1)))) :
    |x^(c-1)-y^(b-1)| ≤ (4/δ+6)*m := by
  let z := x^(c-1)
  let w := y^(b-1)
  have hs : 0 < 1-m := by linarith [hm.2]
  have hb1 : 1 ≤ b := by
    by_contra! hh
    linarith [hm.1,mul_le_mul_of_nonneg_left hh.le hs.le]
  have hcb : 0 ≤ b-c := by nlinarith [hm.1]
  have hbc : b-c ≤ 4*m := by nlinarith [hm.1]
  have hz : 0 < z := rpow_pos_of_pos hx.1 _
  have hw : 0 < w := rpow_pos_of_pos hy.1 _
  have hw1 : w ≤ 1 := rpow_le_one hy.1.le hy.2 (by linarith)
  change x*(c+z) = (1-m)*(y*(b+w)) at he
  have aux {a b : ℝ} (ha : 0 < a) (hb : 0 < b) : a-b ≤ (log a-log b)*a := by
    have hh := log_le_sub_one_of_pos (div_pos hb ha)
    rw [log_div hb.ne' ha.ne'] at hh
    have hh' : (a-b)/a ≤ log a-log b := by rw [sub_div,div_self ha.ne']; linarith
    exact (div_le_iff₀ ha).mp hh'
  change |z-w| ≤ _
  rcases le_total w z with hzw|hzw
  · have hxy : x ≤ y := by
      apply le_of_mul_le_mul_right _ (show 0 < c+z by linarith)
      rw [he,mul_left_comm]
      apply mul_le_mul_of_nonneg_left _ hy.1.le
      nlinarith [hm.1]
    have hlog : -(log x)*z ≤ 1/δ := by
      have hlog' := abs_log_mul_self_rpow_lt x (c-1) hx.1 hx.2 (by linarith)
      rw [neg_mul]
      exact (neg_le_abs _).trans (hlog'.le.trans (one_div_le_one_div_of_le hδ (by linarith)))
    have hu : log z-log w ≤ (b-c)*(-log x) := by
      unfold z w
      rw [log_rpow hx.1,log_rpow hy.1]
      nlinarith [mul_le_mul_of_nonneg_left (log_le_log hx.1 hxy) (sub_nonneg.mpr hb1)]
    rw [abs_of_nonneg (sub_nonneg.mpr hzw)]
    refine (aux hz hw).trans ((mul_le_mul_of_nonneg_right hu hz.le).trans ?_)
    rw [mul_assoc]
    apply (mul_le_mul_of_nonneg_left hlog hcb).trans
    apply (mul_le_mul_of_nonneg_right hbc (show 0 ≤ 1/δ by positivity)).trans
    rw [add_mul,show 4*m*(1/δ) = 4/δ*m by ring]
    exact le_add_of_nonneg_right (mul_nonneg (by norm_num) hm.1)
  have hxy : (1-m)*y ≤ x := by
    apply le_of_mul_le_mul_right _ (show 0 < c+z by linarith)
    rw [he,← mul_assoc]
    exact mul_le_mul_of_nonneg_left (by linarith) (mul_nonneg hs.le hy.1.le)
  have hlog := log_le_log (mul_pos hs hy.1) hxy
  rw [log_mul hs.ne' hy.1.ne'] at hlog
  have hu : log w-log z ≤ 6*m := by
    unfold w z
    rw [log_rpow hx.1,log_rpow hy.1]
    have h₁ := mul_nonpos_of_nonneg_of_nonpos hcb (log_nonpos hy.1.le hy.2)
    have h₂ := mul_le_mul_of_nonneg_left (by linarith [contraction_log hm] : log y-log x ≤ 2*m)
      (show 0 ≤ c-1 by linarith)
    nlinarith only [h₁,h₂,mul_le_mul_of_nonneg_right (show c ≤ 4 by linarith) hm.1]
  rw [abs_of_nonpos (sub_nonpos.mpr hzw),neg_sub]
  have hm0 := hm.1
  refine (aux hw hz).trans ((mul_le_mul_of_nonneg_right hu hw.le).trans ?_)
  linarith [mul_le_of_le_one_right (by positivity : 0 ≤ 6*m) hw1,
    show 0 ≤ 4/δ*m by positivity]

private theorem log_contract :
    ∃ B > (0:ℝ), ∀ m ∈ Ico (0:ℝ) (1/2), ∀ d ∈ Ioc (0:ℝ) 5,
      |(1-m)*d*log ((1-m)*d)-d*log d| ≤ B*m := by
  obtain ⟨M,hM⟩ := (isCompact_Icc (a:=(0:ℝ)) (b:=5)).exists_bound_of_continuousOn
    Real.continuous_mul_log.continuousOn
  refine ⟨|M|+10,by positivity,?_⟩
  intro m hm d hd
  have h : |d*log d| ≤ |M| := (show |d*log d| ≤ M from
    hM d ⟨hd.1.le,hd.2⟩).trans (le_abs_self _)
  have hs : 0 < 1-m := by linarith [hm.2]
  have hd' : 0 < (1-m)*d := mul_pos hs hd.1
  have h₁ : (1-m)*d ≤ 5 := (mul_le_of_le_one_left hd.1.le (by linarith [hm.1])).trans hd.2
  have h₂ : |log (1-m)| ≤ 2*m := by
    rw [abs_of_nonpos (log_nonpos hs.le (by linarith [hm.1]))]; exact contraction_log hm
  rw [log_mul hs.ne' hd.1.ne',
    show (1-m)*d*(log (1-m)+log d)-d*log d = (1-m)*d*log (1-m) - m*(d*log d) by ring]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_of_pos hd',abs_mul,abs_of_nonneg hm.1]
  linarith [mul_le_mul h₁ h₂ (abs_nonneg _) (by norm_num),mul_le_mul_of_nonneg_left h hm.1]

private theorem norm_contract (hδ : 0 < δ) :
    ∃ K > (0:ℝ), ∀ m ∈ Ico (0:ℝ) (1/2), ∀ c b : ℝ, 1+δ ≤ c → b ≤ 4 →
      c = (1-m)*b → ∀ x ∈ Ioc (0:ℝ) 1, ∀ y ∈ Ioc (0:ℝ) 1,
      ∀ d, (1-m)*d = x*(c+x^(c-1)) → d = y*(b+y^(b-1)) →
      |normScore c (x^(c-1)) ((1-m)*d) - (1-m)*normScore b (y^(b-1)) d| ≤ K*m := by
  obtain ⟨S,hconv,hcompact,h,hmem⟩ := compact_lift
  obtain ⟨L,hL⟩ := h.exists_lipschitzOnWith one_ne_zero hconv hcompact
  obtain ⟨B,hB,hlog⟩ := log_contract
  obtain ⟨D,hD,hbound⟩ := normScore_bound
  let J := (4/δ+6)+B
  have hJ : 0 < J := by unfold J; positivity
  refine ⟨L*J+D,by positivity,?_⟩
  intro m hm c b hc hb he x hx y hy d h₁ h₂
  have hs : 0 < 1-m := by linarith [hm.2]
  have hb1 : 1 ≤ b := by
    by_contra! hh
    linarith [hm.1,mul_le_mul_of_nonneg_left hh.le hs.le]
  have hcb : 0 ≤ b-c := by nlinarith [hm.1]
  have hbc : b-c ≤ 4*m := by nlinarith [hm.1]
  have hc' : c ∈ Icc (1:ℝ) 4 := ⟨by linarith,by linarith⟩
  have hb' : b ∈ Icc (1:ℝ) 4 := ⟨hb1,hb⟩
  have hz : x^(c-1) ∈ Icc (0:ℝ) 1 :=
    ⟨rpow_nonneg hx.1.le _,rpow_le_one hx.1.le hx.2 (by linarith)⟩
  have hw : y^(b-1) ∈ Icc (0:ℝ) 1 :=
    ⟨rpow_nonneg hy.1.le _,rpow_le_one hy.1.le hy.2 (by linarith)⟩
  have hd : d ∈ Ioc (0:ℝ) 5 := by
    rw [h₂]
    refine ⟨mul_pos hy.1 (by linarith [hw.1]),?_⟩
    exact (mul_le_of_le_one_left (by linarith [hw.1]) hy.2).trans (by linarith [hw.2])
  have hd' : (1-m)*d ∈ Ioc (0:ℝ) 5 :=
    ⟨mul_pos hs hd.1,(mul_le_of_le_one_left hd.1.le (by linarith [hm.1])).trans hd.2⟩
  have hl := hL.dist_le_mul _ (hmem _ hc' _ hz _ hd') _ (hmem _ hb' _ hw _ hd)
  rw [Real.dist_eq,Prod.dist_eq,Prod.dist_eq,Prod.dist_eq,Real.dist_eq,Real.dist_eq,
    Real.dist_eq,Real.dist_eq] at hl
  have hJ' : 5 ≤ J := by unfold J; linarith [show 0 < 4/δ by positivity]
  have h₃ : |normScore c (x^(c-1)) ((1-m)*d) - normScore b (y^(b-1)) d| ≤ (L:ℝ)*J*m := by
    rw [mul_assoc]
    apply hl.trans
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    refine max_le (max_le ?_ ?_) (max_le ?_ ?_)
    · rw [abs_sub_comm,abs_of_nonneg hcb]
      exact hbc.trans (mul_le_mul_of_nonneg_right (by linarith) hm.1)
    · exact (power_contract hδ hm hc hb he hx hy (h₁.symm.trans (by rw [← h₂]))).trans
        (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right hB.le) hm.1)
    · rw [show (1-m)*d-d = -(d*m) by ring,abs_neg,abs_of_nonneg (mul_nonneg hd.1.le hm.1)]
      exact mul_le_mul_of_nonneg_right (hd.2.trans hJ') hm.1
    exact (hlog _ hm _ hd).trans (mul_le_mul_of_nonneg_right
      (le_add_of_nonneg_left (by positivity)) hm.1)
  apply (abs_sub_le _ (normScore b (y^(b-1)) d) _).trans
  rw [add_mul]
  apply add_le_add h₃
  rw [show ∀ z : ℝ, z-(1-m)*z = z*m from fun z ↦ by ring,abs_mul,abs_of_nonneg hm.1]
  exact mul_le_mul_of_nonneg_right (hbound _ hb' _ hw _ hd) hm.1

theorem scaled_distance_comparison (hδ : 0 < δ) :
    ∃ K > (0:ℝ), ∀ m ∈ Ico (0:ℝ) (1/2), ∀ a b : ℝ, 0 < a → 0 < b →
      1+δ ≤ 1/a → 1/b ≤ 4 → 1/a = (1-m)/b →
      ∀ u ∈ Ioc (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1, ∀ d,
      d = gap a 1 u/a → d = (1-m)*(gap b 1 v/b) →
      |d*(-a*leftScore a 1 u) - d*(-b*leftScore b 1 v)| ≤ K*m := by
  obtain ⟨K,hK,h⟩ := norm_contract hδ
  refine ⟨K,hK,?_⟩
  intro m hm a b ha hb ha' hb' he u hu v hv d hd hd'
  have h₁ : u^a ∈ Ioc (0:ℝ) 1 :=
    ⟨rpow_pos_of_pos hu.1 _,rpow_le_one hu.1.le hu.2 ha.le⟩
  have h₂ : v^b ∈ Ioc (0:ℝ) 1 :=
    ⟨rpow_pos_of_pos hv.1 _,rpow_le_one hv.1.le hv.2 hb.le⟩
  rw [distance_norm ha hu hd,hd',mul_assoc,distance_norm hb hv rfl]
  exact h _ hm _ _ ha' hb' (by rw [mul_one_div,he]) _ h₁ _ h₂ _
    (hd'.symm.trans (hd.trans (contact_distance ha hu.1))) (contact_distance hb hv.1)

end Asymptotics.FKMLContact
