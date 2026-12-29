module

public import Asymptotics.Families.FKMLContactProfileMove
public import Asymptotics.Families.FKMLContactFreeEnvelope
public import Asymptotics.Families.FKMLContactFreeHessianLog
public import Asymptotics.Families.FKMLContactFastSlope
public import Asymptotics.Families.FKMLContactGapMove
public import Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # The opposite FKML shape score under endpoint movement, issue #142

The derivative in the log probability coordinate is bounded. For large
relative movements of the opposite gap the polynomial floor instead
supplies a logarithmic envelope.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t p H e R : ℝ} {n : ℕ}

theorem far_span_move (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1)
    (hs : |H|+|e| ≤ 1/256) (hn : 1 ≤ n)
    (he : |e| ≤ (n:ℝ)^(-(1:ℝ)/3)) (hh : |H| ≤ (n:ℝ)^(-(1:ℝ)/3))
    (hm : (n:ℝ)^(-2:ℝ) ≤ gap 1 t p-e) (hg : (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-p)+H)
    {C : ℝ} (hC : 0 < C) (hc' : ∀ x ≤ (0:ℝ), |Fast.Jx t x| ≤ C) :
    let v := FKMLJoint.trialProb (1+(1+H)/t-e) (gap 1 t p-e) 1 t
    v ∈ Ioo (0:ℝ) 1 ∧ |FKMLJoint.component t 1 (1-v)-FKMLJoint.component t 1 (1-p)| ≤
      8000*C*(W p*(1+(gap t 1 (1-p))⁻¹)*(|H|+|e|)) := by
  intro v
  let σ := 1+(H-t*e)/(1+t)
  let L := 1+(1+H)/t-e
  let d := |H|+|e|
  have hd : 0 ≤ d := by unfold d; positivity
  have ht0 : 0 < t := by linarith [ht.1]
  have hσ : |σ-1| ≤ d := by
    unfold σ
    rw [add_sub_cancel_left,abs_div,abs_of_pos (by positivity : 0 < 1+t)]
    apply (div_le_self (abs_nonneg _) (by linarith : 1 ≤ 1+t)).trans
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos ht0]
    exact add_le_add le_rfl (mul_le_of_le_one_left (abs_nonneg _) ht.2.le)
  have hσ' : σ ∈ Icc (1/2:ℝ) 2 := by
    change d ≤ 1/256 at hs
    constructor <;> linarith [(abs_le.mp hσ).1,(abs_le.mp hσ).2]
  have hσ0 : 0 < σ := by linarith [hσ'.1]
  have hL : L = (1+1/t)*σ := by unfold L σ; field_simp; ring
  have hL0 : 0 < L := hL.symm ▸ mul_pos (by positivity) hσ0
  have hc (x : ℝ) : t*gap 1 t x + gap t 1 (1-x) = 1+t := by
    simpa only [sub_sub_cancel] using contact_gap_complement ht0 (1-x)
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast hn
  have hn₀ := zero_lt_one.trans_le hn'
  have hpow := rpow_pos_of_pos hn₀ (-2)
  have hy : (n:ℝ)^(-2:ℝ) ≤ L-(gap 1 t p-e) := by
    unfold L
    have hgt := (mul_le_of_le_one_left hpow.le ht.2.le).trans hg
    apply le_of_mul_le_mul_left _ ht0
    linarith only [mul_div_cancel₀ (1+H) ht0.ne',hc p,hgt]
  have hL' : L ≤ 6 := by
    rw [hL]
    have h₁ := one_div_le_one_div_of_le (by norm_num : (0:ℝ)<1/2) ht.1
    exact (mul_le_mul (by linarith : 1+1/t ≤ 3) hσ'.2 hσ0.le (by norm_num)).trans (by norm_num)
  have hu : gap 1 t p-e ∈ Ioo 0 L := ⟨hpow.trans_le hm,sub_pos.mp (hpow.trans_le hy)⟩
  obtain ⟨hv,hv'⟩ := FKMLJoint.trial_eq one_pos ht0 hL0 hu
  change gap 1 t v = (1+1/t)*(gap 1 t p-e)/L at hv'
  change v ∈ Ioo (0:ℝ) 1 at hv
  refine ⟨hv,?_⟩
  have hx : gap 1 t p-e = σ*gap 1 t v := by
    rw [hv',hL]
    field_simp
  have hright : gap t 1 (1-p)+H = σ*gap t 1 (1-v) := by
    have h : σ*(1+t) = 1+t+H-t*e := by unfold σ; field_simp; ring
    linarith only [h,hc p,congrArg (σ * ·) (hc v),congrArg (t * ·) hx]
  have hgap := gap_perturbation ht (le_add_of_nonneg_right (abs_nonneg e)) hs hp hv
    hσ' hσ (by norm_num : (1:ℝ) ∈ Icc (1/2:ℝ) 1) (by linarith) hright
  let η := 21*d/gap t 1 (1-p)
  have hg₀ := hgap.1
  have hη : 0 ≤ η := by unfold η; positivity
  have hw : 1 ≤ FKMLJoint.L p := by
    unfold FKMLJoint.L
    linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
  have hw' : FKMLJoint.L p ≤ W p :=
    le_self_pow₀ hw (by norm_num : (2:ℕ) ≠ 0)
  have hm' : |log (1-v)-log (1-p)| ≤ 342*W p*η := by
    rcases le_total η (1/2) with h|h
    · apply (gap_log_move ht hp hv hη h (by
        unfold η
        rw [div_mul_cancel₀ _ hg₀.ne']
        exact hgap.2.2.2.1)).trans
      exact mul_le_mul_of_nonneg_right (by linarith) hη
    have hL'' : FKMLJoint.L v ≤ 170 * FKMLJoint.L p :=
      (trial_L_bound ht (by norm_num : (1:ℝ) ∈ Ioc (1/3:ℝ) 1)
        ⟨by linarith [ht.1],ht.2⟩ hp hn₀ he hh rfl hL' hm hy).2
    apply (abs_sub _ _).trans
    have hl := mul_le_mul_of_nonneg_left h (by linarith : 0 ≤ W p)
    unfold FKMLJoint.L at hL'' hw'
    linarith [abs_nonneg (log p),abs_nonneg (log v)]
  have hpx : 1-p ∈ Ioc (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_le_self _ hp.1.le⟩
  have hvx : 1-v ∈ Ioc (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_le_self _ hv.1.le⟩
  obtain ⟨x,hx,h₁⟩ := Fast.segment (a:=log (1-p)) (b:=log (1-v)) (fun y _ ↦ Fast.has_Jx ht0 y)
  have hx' := hx.2.trans (max_le (log_nonpos hpx.1.le hpx.2) (log_nonpos hvx.1.le hvx.2))
  rw [Fast.component_eq t hvx,Fast.component_eq t hpx,h₁,abs_mul]
  apply (mul_le_mul (hc' x hx') hm' (abs_nonneg _) hC.le).trans
  have hw₀ : 0 ≤ W p := by linarith
  unfold η
  rw [div_eq_mul_inv]
  change _ ≤ 8000*C*(W p*(1+(gap t 1 (1-p))⁻¹)*d)
  linarith only [show 0 ≤ C*W p*d by positivity,
    show 0 ≤ C*W p*d*(gap t 1 (1-p))⁻¹ by positivity]

end Asymptotics.FKMLContact
