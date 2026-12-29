module

public import Asymptotics.Families.FKMLContactProfileGap
public import Asymptotics.Families.FKMLContactFreeLeftMove
public import Asymptotics.Families.FKMLContactGapJ
public import Asymptotics.Families.FKMLContactLeftLogSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # Controlling fitted quantiles on a positive clearance profile -/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t e H p v d R : ℝ} {L : Bool} {n : ℕ}

theorem profile_move (ht : t ∈ Ico (1/2:ℝ) 1) (hc : allowed L t e H)
    (hd : |H|+|e| ≤ d) (hs : d ≤ 1/256)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hx : physical (path L t e H) v = gap 1 t p)
    (hR : 0 < R) (hn : 1 ≤ n) (he : |e| ≤ R/n) (hm : margin n ≤ gap 1 t p-e) :
    |log v| ≤ 200*(1+R)*(1+|log p|+|log (1-p)|) ∧
    |J t v-J t p| ≤ 48000*(1+|log p|+|log (1-p)|+|log v|)*
      (|log v-log p|+21*d/gap t 1 (1-p)) ∧
    |log v-log p| ≤ 9*(5*d*(1+|log v|)+|e|/p*(1+|log v|+|log p|)) := by
  let q := path L t e H
  obtain ⟨hσ,hu,ha,ha',hEdge⟩ := profile_geometry ht hc hd hs
  have ht0 : 0 < t := by linarith [ht.1]
  have hd0 : 0 ≤ d := (abs_nonneg _).trans hu
  have hq : q ∈ domain :=
    (path_holds ⟨ht0,ht.2⟩ (by linarith [neg_le_abs H,abs_nonneg e]) hc).1.1
  have hE : q.1.1-q.1.2/q.2.1 = e := hEdge
  have ha0 : 0 < q.2.1 := by change 1/2 ≤ q.2.1 ∧ q.2.1 ≤ 1 at ha; linarith
  have hg := profile_gap ht hc hd hs hp hv hx
  have hl := left_log_sample ht hR hn hp hv hq hσ.2 ha.1 hx (by rwa [hE]) (by rw [hE]; exact hm)
  refine ⟨hl.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (abs_nonneg _))
    (by positivity)),?_,?_⟩
  · have h := hg.2.2.2.1
    exact J_gap_move ht hp hv (div_nonneg (by positivity) hg.1.le)
      (h.trans (by linarith)) (by rwa [div_mul_cancel₀ _ hg.1.ne'])
  have hx' : gap 1 t p-e = q.1.2*(v^q.2.1/q.2.1+tail t (1-v)) := by
    have hx'' : q.1.1+q.1.2*(tail t (1-v)-tail q.2.1 v) = gap 1 t p := hx
    rw [← hx'',← hE,show tail q.2.1 v = (1-v^q.2.1)/q.2.1 by simp [tail,ha0.ne']]
    ring
  apply (left_log_move ht ha hσ hp hv hx').trans
  gcongr
  linarith

end Asymptotics.FKMLContact
