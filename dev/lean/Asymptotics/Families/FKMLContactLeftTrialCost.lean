module

public import Asymptotics.Families.FKMLContactGapTrialFree
public import Asymptotics.Families.FKMLContactLeftCost
public import Asymptotics.Families.FKMLContactLeftUpper
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood cost of increasing FKML endpoint clearance, issue #142 -/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {q : Chart} {m l x d : ℝ}

theorem trial_cost (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 ≤ q.1.1-m+l) (hl : 0 ≤ l) (hx : m ≤ x)
    (hr : q.2.2 ≤ 0 ∨ x-q.1.1 < q.1.2/q.2.2) (he : l ≠ 0 ∨ q.1.1-m+l = q.1.2)
    (hs₀ : 1/2 ≤ q.1.2) (hs₂ : q.1.2 ≤ 2) (hd' : d ∈ Ioc (0:ℝ) 1)
    (hld : l ≤ d) (ha : q.1.1-m+d ≤ 2*q.1.2) :
    log (density x (trial q m l)) ≤ log (density x (trial q m d)) + 500*d*(2+|log d|) := by
  refine left_cost hl hd' hld ((trial_interval hs hb hd hl hx hr he).2.mono Icc_subset_Ici_self) ?_
  intro u hu
  obtain ⟨v,hv,hv',hD⟩ := trial_deriv hs hb hd hl hx hr hu.1
  refine ⟨_,hD,?_⟩
  have hs' : q.1.2 ≤ q.1.1-m+u := by linarith [hu.1]
  have hp := hs.trans_le hs'
  have hq := trial_domain hs hb hs'
  have ha' : 1/2 ≤ (trial q m u).2.1 := by
    change 1/2 ≤ q.1.2/(q.1.1-m+u)
    rw [le_div_iff₀ hp]
    linarith [hu.2]
  have hc : u ≤ physical (trial q m u) v -
      ((trial q m u).1.1-(trial q m u).1.2/(trial q m u).2.1) := by
    rw [hv']
    change u ≤ x - (q.1.1-q.1.2/(q.1.2/(q.1.1-m+u)))
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
    linarith
  have hlog := left_log_clearance hq hs₂ ha' hv (hl.trans_lt hu.1) hc
  have hscore := left_score_upper ⟨ha',hq.2.1.2⟩ ⟨hb.1,hb.2.le⟩ hv
  have hscale : q.1.2/(q.1.1-m+u)^2 ≤ 2 := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith [pow_le_pow_left₀ hs.le hs' 2]
  rw [neg_mul,neg_le_neg_iff]
  apply (mul_le_mul_of_nonneg_left hscore (by positivity : 0 ≤ q.1.2/(q.1.1-m+u)^2)).trans
  apply (mul_le_mul_of_nonneg_right hscale (by positivity : 0 ≤ 5*|log v|)).trans
  linarith only [hlog]

end Asymptotics.FKMLContact
