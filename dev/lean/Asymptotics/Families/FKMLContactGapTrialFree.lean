module

public import Asymptotics.Families.FKMLContactFreeStationary
public import Asymptotics.Families.FKMLSupport
import all Asymptotics.Families.FKMLContactFreeStationary
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML contact trials indexed by support clearance, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def trial (q : Chart) (m u : ℝ) : Chart := (q.1,q.1.2/(q.1.1-m+u),q.2.2)

variable {q : Chart} {m l x u : ℝ}

theorem trial_domain (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+u) : trial q m u ∈ domain := by
  have h := hs.trans_le hd
  exact ⟨hs,⟨by change -1 ≤ q.1.2/(q.1.1-m+u); linarith [div_pos hs h],
    (div_le_one h).mpr hd⟩,hb.1,hb.2.le⟩

private theorem trial_interior (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+u) (hx : m < x+u) (hr : q.2.2 ≤ 0 ∨ x-q.1.1 < q.1.2/q.2.2) :
    ∃ v ∈ Ioo (0:ℝ) 1, physical (trial q m u) v = x := by
  refine interior_witness (trial_domain hs hb hd) (Or.inr ?_) hr
  change q.1.1 - x < q.1.2/(q.1.2/(q.1.1-m+u))
  rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
  linarith

private theorem trial_log (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+u) {v : ℝ} (hv : v ∈ Ioo (0:ℝ) 1)
    (he : physical (trial q m u) v = x) :
    HasDerivAt (fun y ↦ log (density x (trial q m y)))
      (-(q.1.2/(q.1.1-m+u)^2)*leftScore (trial q m u).2.1 q.2.2 v) u := by
  let a := fun y ↦ q.1.2/(q.1.1-m+y)
  have ha : HasDerivAt (fun y ↦ a y - a u) (-(q.1.2/(q.1.1-m+u)^2)) u := by
    have h := (hasDerivAt_const u q.1.2).div ((hasDerivAt_id' u).const_add (q.1.1-m))
      (hs.trans_le hd).ne'
    simpa [a,neg_div] using h.sub_const (a u)
  have h := (contact_log (trial_domain hs hb hd) hv).2.comp_of_eq u ha (sub_self _).symm
  rw [mul_comm]
  apply h.congr_of_eventuallyEq
  exact Eventually.of_forall fun y ↦ by
    rw [Function.comp_apply,logAt,he]
    simp [move,contactDir,trial,a]

theorem trial_deriv (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+l) (hl : 0 ≤ l) (hx : m ≤ x)
    (hr : q.2.2 ≤ 0 ∨ x-q.1.1 < q.1.2/q.2.2) (hu : l < u) :
    ∃ v ∈ Ioo (0:ℝ) 1, physical (trial q m u) v = x ∧
      HasDerivAt (fun y ↦ log (density x (trial q m y)))
        (-(q.1.2/(q.1.1-m+u)^2)*leftScore (trial q m u).2.1 q.2.2 v) u := by
  have hd' : q.1.2 ≤ q.1.1-m+u := by linarith
  obtain ⟨v,hv,he⟩ := trial_interior hs hb hd' (by linarith : m < x+u) hr
  exact ⟨v,hv,he,trial_log hs hb hd' hv he⟩

private theorem trial_contact (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.1-m = q.1.2) :
    density m (trial q m 0) = (2*q.1.2)⁻¹ := by
  apply contact_eq (trial_domain hs hb (by linarith))
  exact Or.inl ⟨by simp [trial,hd,hs.ne'],by change m = q.1.1-q.1.2;linarith⟩

private theorem trial_boundary (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.1-m = q.1.2) :
    ContinuousWithinAt (fun u ↦ density m (trial q m u)) (Ici 0) 0 := by
  have hr : q.2.2 ≤ 0 ∨ m-q.1.1 < q.1.2/q.2.2 := by
    rcases le_or_gt q.2.2 0 with h|h
    · exact Or.inl h
    exact Or.inr (by linarith [div_pos hs h])
  have hx (u : ℝ) (hu : 0 < u) := trial_interior hs hb
    (by linarith : q.1.2 ≤ q.1.1-m+u) (by linarith : m < m+u) hr
  choose! v hv using hx
  let a := fun u ↦ q.1.2/(q.1.2+u)
  have he (u : ℝ) (hu : 0 < u) :
      u = (q.1.2+u)*(v u)^a u + q.1.2*FKMLWindows.opposite q.2.2 (v u) := by
    have h := (hv u hu).2
    have h' : 0 < a u := div_pos hs (by positivity)
    change q.1.1+q.1.2*(FKMLWindows.opposite q.2.2 (v u) -
      tail (q.1.2/(q.1.1-m+u)) (v u)) = m at h
    rw [hd,show q.1.2/(q.1.2+u) = a u from rfl,tail,ite_eq_right h'.ne'] at h
    rw [show q.1.2 * (FKMLWindows.opposite q.2.2 (v u) - (1-v u^a u)/a u) =
        q.1.2*FKMLWindows.opposite q.2.2 (v u) - (q.1.2+u)*(1-v u^a u) by
      unfold a; field_simp] at h
    linarith
  have h0 : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hl : Tendsto v (𝓝[>] 0) (𝓝 0) := by
    have ht := h0.div_const q.1.2
    rw [zero_div] at ht
    apply squeeze_zero' _ _ ht
    · filter_upwards [self_mem_nhdsWithin] with u hu using (hv u hu).1.1.le
    filter_upwards [self_mem_nhdsWithin] with u hu
    have hu' : 0 < u := hu
    have hv' := (hv u hu').1
    have ho := (FKMLWindows.opposite_bounds hb.1 hb.2.le hv'.1.le hv'.2).1
    rw [le_div_iff₀ hs,mul_comm]
    apply (mul_le_mul_of_nonneg_left ho hs.le).trans
    exact (le_add_of_nonneg_left (mul_nonneg (by positivity)
      (rpow_pos_of_pos hv'.1 (a u)).le)).trans_eq (he u hu').symm
  have hl' : Tendsto v (𝓝[>] 0) (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr
    ⟨hl,by filter_upwards [self_mem_nhdsWithin] with u hu using (hv u hu).1.1⟩
  have hm : Tendsto (fun u ↦ log (v u) * (a u-1)) (𝓝[>] 0) (𝓝 0) := by
    have hs' := ((tendsto_log_mul_rpow_nhdsGT_zero
      (show (0:ℝ)<1/2 by norm_num)).abs.comp hl').const_mul 4
    rw [abs_zero,mul_zero] at hs'
    apply squeeze_zero_norm' _ hs'
    filter_upwards [self_mem_nhdsWithin,h0.eventually_lt_const hs,
      hl.eventually_lt_const (by norm_num : (0:ℝ)<1/2)] with u hu hu' hv'
    have hu0 : 0 < u := hu
    have hv0 := (hv u hu0).1
    have ha : 1/2 ≤ a u := by unfold a; rw [le_div_iff₀ (by positivity)];linarith
    have hp := rpow_le_rpow_of_exponent_ge hv0.1 hv0.2.le ha
    have hp' := self_le_rpow_of_le_one hv0.1.le hv0.2.le (by norm_num : (1:ℝ)/2 ≤ 1)
    have ho := (FKMLWindows.opposite_bounds hb.1 hb.2.le hv0.1.le hv0.2).2
    have ho' : FKMLWindows.opposite q.2.2 (v u) ≤ 2*(v u)^((1:ℝ)/2) := by
      apply ho.trans
      apply le_trans _ (mul_le_mul_of_nonneg_left hp' (by norm_num : (0:ℝ) ≤ 2))
      rw [div_le_iff₀ (sub_pos.mpr hv0.2)]
      nlinarith [hv0.1]
    have hle : |a u-1| ≤ 4*(v u)^((1:ℝ)/2) := by
      rw [show a u-1 = -(u/(q.1.2+u)) by unfold a; field_simp;ring,
        abs_neg,abs_of_pos (by positivity),div_le_iff₀ (by positivity)]
      have h₁ := mul_le_mul_of_nonneg_left hp (by positivity : 0 ≤ q.1.2+u)
      have h₂ := mul_le_mul_of_nonneg_left ho' hs.le
      nlinarith only [he u hu0,h₁,h₂,mul_nonneg hs.le (rpow_pos_of_pos hv0.1 ((1:ℝ)/2)).le,mul_nonneg hu0.le (rpow_pos_of_pos hv0.1 ((1:ℝ)/2)).le]
    simp only [Function.comp_apply,norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hv0.1 ((1:ℝ)/2))]
    exact (mul_le_mul_of_nonneg_left hle (abs_nonneg _)).trans_eq (by ring)
  have ha : Tendsto (fun u ↦ (v u)^(a u-1)) (𝓝[>] 0) (𝓝 1) := by
    conv_rhs => rw [← exp_zero]
    exact ((Real.continuous_exp.tendsto 0).comp hm).congr' (by filter_upwards [self_mem_nhdsWithin] with u hu using
      (rpow_def_of_pos (hv u hu).1.1 _).symm)
  have hb' := (hl.const_sub 1).rpow_const (p:=q.2.2-1) (Or.inl (by norm_num))
  simp only [sub_zero,one_rpow] at hb'
  have hlim := ((ha.add hb').const_mul q.1.2).inv₀ (by positivity)
  rw [← continuousWithinAt_Ioi_iff_Ici,ContinuousWithinAt,trial_contact hs hb hd]
  rw [show (2*q.1.2)⁻¹ = (q.1.2*(1+1))⁻¹ by ring]
  apply hlim.congr'
  filter_upwards [self_mem_nhdsWithin] with u hu
  obtain ⟨hu',he'⟩ := hv u hu
  have hq := trial_domain hs hb (by have : 0 < u := hu;linarith : q.1.2 ≤ q.1.1-m+u)
  have h := density_on hq hu'
  rw [he'] at h
  rw [h]
  simp only [FKMLGlobal.weight,trial,hd,a]

theorem trial_interval (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+l) (hl : 0 ≤ l) (hx : m ≤ x)
    (hr : q.2.2 ≤ 0 ∨ x-q.1.1 < q.1.2/q.2.2) (he : l ≠ 0 ∨ q.1.1-m+l = q.1.2) :
    (∀ u ∈ Ici l, 0 < density x (trial q m u)) ∧
      ContinuousOn (fun u ↦ log (density x (trial q m u))) (Ici l) := by
  suffices ∀ u ∈ Ici l, 0 < density x (trial q m u) ∧
      ContinuousWithinAt (fun y ↦ log (density x (trial q m y))) (Ici l) u from
    ⟨fun u hu ↦ (this u hu).1,fun u hu ↦ (this u hu).2⟩
  intro u hu
  have hu' : l ≤ u := hu
  rcases (show m ≤ x+u by linarith).eq_or_lt with h|h
  · have h₀ : l = 0 := by linarith
    have h₁ : u = 0 := by linarith
    have h₂ : x = m := by linarith
    subst l u x
    have h₃ := he.resolve_left (not_not.mpr rfl)
    rw [add_zero] at h₃
    have hp : 0 < density m (trial q m 0) := by rw [trial_contact hs hb h₃]; positivity
    exact ⟨hp,(trial_boundary hs hb h₃).log hp.ne'⟩
  have hd' : q.1.2 ≤ q.1.1-m+u := by linarith
  obtain ⟨v,hv,hv'⟩ := trial_interior hs hb hd' h hr
  refine ⟨?_,(trial_log hs hb hd' hv hv').continuousAt.continuousWithinAt⟩
  rw [← hv',density_on (trial_domain hs hb hd') hv]
  exact weight_pos (trial_domain hs hb hd') hv

end Asymptotics.FKMLContact
