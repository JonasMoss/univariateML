module

public import Asymptotics.Families.FKMLContactProfileMove
public import Asymptotics.Families.FKMLContactGapPole
public import Asymptotics.Families.FKMLContactLeftProfileNoise
import Mathlib.Tactic

set_option linter.style.header false

/-! # Pole approximation to a free contact profile derivative, issue #142 -/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def smoothPart (L : Bool) (t p : ℝ) :=
  anchoredScore t p/(1+t) + nuisance L t p - basePole t 1 (1-p)

variable {t k R : ℝ}

theorem profile_error (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) (hR : 0 < R) :
    ∃ D > (0:ℝ), ∀ {L : Bool} {p v e H d : ℝ} {n : ℕ},
      allowed L t e H → |H|+|e| ≤ d → d ≤ 1/256 → d ≤ k/100 →
      p ∈ Ioo (0:ℝ) 1 → v ∈ Ioo (0:ℝ) 1 →
      physical (path L t e H) v = gap 1 t p →
      1 ≤ n → |e| ≤ R/n → margin n ≤ gap 1 t p-e →
      let M := (1+|log p|+|log (1-p)|)^2
      let g := gap t 1 (1-p)
      |profiled L t (path L t e H).2.1 v - poleTerm t 1 (1-p) H - smoothPart L t p| ≤
        D*(M*(1+g⁻¹)*d + M/p*|e|) + k*|poleTerm t 1 (1-p) H-basePole t 1 (1-p)| := by
  obtain ⟨C,hC,hpole⟩ := profile_pole ht hk
  let A := 200*(1+R)
  have hA : 1 ≤ A := by unfold A; linarith
  refine ⟨10^9*A^2+C,by positivity,?_⟩
  intro L p v e H d n hc hd hs hk' hp hv hx hn he hm M g
  have hd0 : 0 ≤ d := (add_nonneg (abs_nonneg _) (abs_nonneg _)).trans hd
  obtain ⟨_,_,ha,ha',_⟩ := profile_geometry ht hc hd hs
  obtain ⟨hg,hz,hpos,hz',herr⟩ := profile_gap ht hc hd hs hp hv hx
  obtain ⟨hl,hJ,hlog⟩ := profile_move ht hc hd hs hp hv hx hR hn he hm
  have h₁ := profile_noise L ht hp hv ha ha' hd0 (abs_nonneg e) hg hl hA hJ hlog
  have h₂ := hpole p hp v hv H d hd0 hk' hg hz hpos hz' herr
  have h₃ : C*(1+g⁻¹)*d ≤ C*(M*(1+g⁻¹)*d + M/p*|e|) := by
    have hM : 1 ≤ M := one_le_pow₀ (by linarith [abs_nonneg (log p),abs_nonneg (log (1-p))])
    have hg' : 0 < g := hg
    have hp' := hp.1
    rw [mul_assoc]
    apply mul_le_mul_of_nonneg_left _ hC.le
    apply le_add_of_le_of_nonneg _ (by positivity)
    exact mul_le_mul_of_nonneg_right (le_mul_of_one_le_left (by positivity) hM) hd0
  have h := (abs_add_le _ _).trans (add_le_add h₁ h₂)
  unfold smoothPart
  dsimp only [M,g,A] at *
  rw [abs_le] at h ⊢
  constructor <;> linarith only [h,h₃]

end Asymptotics.FKMLContact
