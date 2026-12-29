module

public import Asymptotics.Families.FKMLContactProfilePath
public import Asymptotics.Families.FKMLContactGapCompare
public import Asymptotics.Families.FKMLContactFractionalIncrement
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gap errors along both one-dimensional contact profiles, issue #142 -/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t e H p v d : ℝ} {L : Bool}

theorem profile_geometry (ht : t ∈ Ico (1/2:ℝ) 1) (hc : allowed L t e H)
    (hd : |H|+|e| ≤ d) (hs : d ≤ 1/256) :
    let q := path L t e H
    q.1.2 ∈ Icc (1/2:ℝ) 2 ∧ |q.1.2-1| ≤ d ∧ q.2.1 ∈ Icc (1/2:ℝ) 1 ∧
    1-q.2.1 ≤ 4*d ∧ edge q = e := by
  intro q
  have ht0 : 0 < t := by linarith [ht.1]
  have h₁ := le_abs_self H
  have h₂ := neg_le_abs H
  have h₃ := le_abs_self e
  have h₄ := neg_le_abs e
  have hu : |q.1.2-1| ≤ d := by
    cases L <;> simp [q,path] <;> linarith [abs_nonneg H,abs_nonneg e]
  have hσ := abs_le.mp hu
  have hh : 0 < q.1.2 := by linarith
  have hq := path_holds ⟨ht0,ht.2⟩ (by linarith) hc
  have hd' : q.1.1-e-q.1.2 ≤ 2*d := by
    cases L with
    | false => change 1-e-(1+H) ≤ 2*d; linarith
    | true =>
      change 1+H/t-e-1 ≤ 2*d
      have h : H/t ≤ 2*|H| := (div_le_iff₀ ht0).mpr (by
        nlinarith [mul_le_mul_of_nonneg_right ht.1 (abs_nonneg H)])
      linarith
  have ha : 0 < q.1.1-e := by
    have h : 0 < q.1.2/(q.1.1-e) := hq.2
    exact lt_of_not_ge fun h' ↦ h.not_ge (div_nonpos_of_nonneg_of_nonpos hh.le h')
  have hle : 1-q.2.1 ≤ 4*d := by
    change 1-q.1.2/(q.1.1-e) ≤ 4*d
    have hu' : q.1.2 ≤ q.1.1-e := (div_le_one ha).mp hq.1.1.2.1.2
    rw [sub_le_comm,le_div_iff₀ ha]
    nlinarith [mul_nonneg (show 0 ≤ d by linarith [abs_nonneg H,abs_nonneg e])
      (show 0 ≤ q.1.1-e-1/2 by linarith)]
  refine ⟨⟨by linarith,by linarith⟩,hu,⟨by linarith,hq.1.1.2.1.2⟩,hle,?_⟩
  change q.1.1-q.1.2/(q.1.2/(q.1.1-e)) = e
  rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hh.ne']
  ring

theorem gap_perturbation {a σ : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    (hd : |H| ≤ d) (hs : d ≤ 1/256) (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hσ : σ ∈ Icc (1/2:ℝ) 2) (hu : |σ-1| ≤ d)
    (ha : a ∈ Icc (1/2:ℝ) 1) (ha' : 1-a ≤ 4*d)
    (he : gap t 1 (1-p)+H = σ * gap t a (1-v)) :
    let g := gap t 1 (1-p)
    let z := gap t 1 (1-v)
    0 < g ∧ 0 < z ∧ 0 < g+H ∧ |z-g| ≤ 21*d ∧ |g+H-z| ≤ 10*d*z := by
  intro g z
  have ht0 : 0 < t := by linarith [ht.1]
  have hg : 0 < g := by unfold g; rw [opposite_contact_gap]; have := sub_pos.mpr hp.2; positivity
  have hz : 0 < z := by unfold z; rw [opposite_contact_gap]; have := sub_pos.mpr hv.2; positivity
  have hz' : z ≤ 2 := by
    unfold z
    rw [opposite_contact_gap]
    have h := Real.rpow_le_one (sub_nonneg.mpr hv.2.le) (sub_le_self _ hv.1.le) ht0.le
    nlinarith [hv.1,ht.2]
  obtain ⟨hl,hr⟩ := opposite_gap_compare ht ha hv
  change g+H = σ * gap t a (1-v) at he
  have hσ' : 0 < σ := by linarith [hσ.1]
  have hpos : 0 < g+H := he.symm ▸ mul_pos hσ' (hz.trans_le hl)
  have hd0 : 0 ≤ d := (abs_nonneg _).trans hu
  have ha'' : |g+H-z| ≤ 10*d*z := by
    have h := abs_le.mp hu
    rw [abs_le,he]
    constructor
    · linarith [mul_nonneg hd0 hz.le,mul_le_mul_of_nonneg_left hl hσ'.le,
        mul_le_mul_of_nonneg_right h.1 hz.le]
    have hle : σ * (1+2*(1-a)) ≤ 1+10*d := by
      nlinarith [mul_le_mul_of_nonneg_left ha' hσ'.le,
        mul_le_mul_of_nonneg_right h.2 hd0,mul_le_mul_of_nonneg_right hs hd0]
    linarith [mul_le_mul_of_nonneg_left hr hσ'.le,mul_le_mul_of_nonneg_right hle hz.le]
  refine ⟨hg,hz,hpos,?_,ha''⟩
  have h := abs_le.mp ha''
  rw [abs_le]
  constructor <;> nlinarith [mul_le_mul_of_nonneg_left hz' hd0,abs_le.mp
    hd]

theorem profile_gap (ht : t ∈ Ico (1/2:ℝ) 1) (hc : allowed L t e H)
    (hd : |H|+|e| ≤ d) (hs : d ≤ 1/256)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hx : physical (path L t e H) v = gap 1 t p) :
    let g := gap t 1 (1-p)
    let z := gap t 1 (1-v)
    0 < g ∧ 0 < z ∧ 0 < g+H ∧ |z-g| ≤ 21*d ∧ |g+H-z| ≤ 10*d*z := by
  have ht0 : 0 < t := by linarith [ht.1]
  let q := path L t e H
  obtain ⟨hσ,hu,ha,ha',_⟩ := profile_geometry ht hc hd hs
  apply gap_perturbation ht (by linarith [abs_nonneg e] : |H| ≤ d) hs hp hv hσ hu ha ha'
  have h := contact_gap_complement ht0 (1-p)
  rw [sub_sub_cancel] at h
  rw [show q.1.2 * gap t q.2.1 (1-v) = _ from path_gap ht0 hx]
  linarith

end Asymptotics.FKMLContact
