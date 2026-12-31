module

public import Asymptotics.Families.FKMLContactProfileMove
public import Asymptotics.Families.FKMLContactFreeEnvelope
public import Asymptotics.Families.FKMLContactLeftProfileNoise
public import Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Moving both FKML endpoints with the two shapes held fixed

Issue #142. The chart determined by the displaced endpoints has scale
close to one. The same logarithmic bounds used for the profile score
therefore control its fixed-endpoint shape component.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t p H e R : ℝ} {n : ℕ}

theorem left_span_move (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1)
    (hs : |H|+|e| ≤ 1/256) (hn : 1 ≤ n) (hR : 0 < R) (he : |e| ≤ R/n)
    (hm : margin n ≤ gap 1 t p-e) (hg : 0 < gap t 1 (1-p)+H) :
    let v := FKMLJoint.trialProb (1+(1+H)/t-e) (gap 1 t p-e) 1 t
    v ∈ Ioo (0:ℝ) 1 ∧ |J t v-J t p| ≤
      10^9*(200*(1+R))^2*(W p*(1+(gap t 1 (1-p))⁻¹)*(|H|+|e|)+W p/p*|e|) := by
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
  have hu : gap 1 t p-e ∈ Ioo 0 L := by
    refine ⟨(margin_mem hn).1.trans_le hm,?_⟩
    unfold L
    rw [sub_lt_sub_iff_right,← sub_lt_iff_lt_add',lt_div_iff₀ ht0]
    linarith [hc p]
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
  let q : Chart := ((e+σ,σ),1,t)
  have hq : q ∈ domain := ⟨hσ0,⟨by norm_num [q],le_rfl⟩,by change -1 ≤ t; linarith,ht.2.le⟩
  have hEdge : q.1.1-q.1.2/q.2.1 = e := by simp [q]
  have hphys : physical q v = gap 1 t p := by
    rw [contact_gap_eq t v] at hx
    simp only [physical,q,show tail 1 v = 1-v by simp [tail]]
    linarith
  have ha : (1:ℝ) ∈ Icc (1/2:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  have hgap := gap_perturbation ht (le_add_of_nonneg_right (abs_nonneg e)) hs hp hv
    hσ' hσ ha (by linarith) hright
  have hlog := left_log_sample ht hR hn hp hv hq hσ'.2 ha.1 hphys (by rwa [hEdge])
    (by rw [hEdge]; exact hm)
  have hl : |log v| ≤ 200*(1+R)*(1+|log p|+|log (1-p)|) :=
    hlog.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (abs_nonneg _)) (by positivity))
  have hJ := J_gap_move ht hp hv (div_nonneg (show 0 ≤ 21*d by positivity) hgap.1.le)
    (hgap.2.2.2.1.trans (by linarith))
    (by rw [div_mul_cancel₀ _ hgap.1.ne']; exact hgap.2.2.2.1)
  have hmove : |log v-log p| ≤ 9*(5*d*(1+|log v|)+|e|/p*(1+|log v|+|log p|)) := by
    rw [contact_gap_eq t v] at hx
    apply (left_log_move ht ha hσ' hp hv (e:=e) (by simpa using hx)).trans
    gcongr
    linarith
  have h := profile_noise false ht hp hv ha (by linarith : 1-1 ≤ 4*d) hd (abs_nonneg e)
    hgap.1 hl (by linarith) hJ hmove
  simpa only [profiled_false_one ht0,nuisance,Bool.false_eq_true,↓reduceIte,add_sub_cancel_left,W]
    using h

end Asymptotics.FKMLContact
