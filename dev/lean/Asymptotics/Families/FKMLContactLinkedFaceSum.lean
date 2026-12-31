module

public import Asymptotics.Families.FKMLContactLinkedFacePoint
import all Asymptotics.Families.FKMLContactProfileSum
import all Asymptotics.Families.FKMLContactClearanceMinimum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Summed one-sided profile comparison in the linked FKML pairs

On a positive fitted contact edge the opposite displacement has a
fixed sign. Pole monotonicity absorbs the error term proportional to
the pole increment. A separate comparison near the minimum avoids a
polynomial lower bound on the clearance.

## Deviations
The argument uses the same empirical envelope as the estimator law
and applies to a strictly slack contact.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {a p v H e R d : ℝ} {L : Bool} {n : ℕ}

private theorem pole_order (ht : t ∈ Ico (1/2:ℝ) 1)
    (hc : allowed L t e H) (he : 0 ≤ e) (hp : 0 < gap t 1 p)
    (hg : 0 < gap t 1 p + H) :
    sign L * (poleTerm t 1 p H-basePole t 1 p) =
      -|poleTerm t 1 p H-basePole t 1 p| := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht₁ := sub_nonneg.mpr ((one_lt_div ht₀).mpr ht.2).le
  unfold basePole poleTerm
  rw [add_zero]
  cases L
  · have hh : H ≤ -e := hc
    have hi := inv_anti₀ hg (show gap t 1 p+H ≤ gap t 1 p by linarith)
    rw [abs_of_nonneg (sub_nonneg.mpr (mul_le_mul_of_nonneg_left (sub_le_sub hi le_rfl) ht₁))]
    simp [sign]
  have hh : t*e ≤ H := hc
  have hi := inv_anti₀ hp (show gap t 1 p ≤ gap t 1 p+H by linarith [mul_nonneg ht₀.le he])
  rw [abs_of_nonpos (sub_nonpos.mpr (mul_le_mul_of_nonneg_left (sub_le_sub hi le_rfl) ht₁))]
  simp [sign]

private theorem point (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) :
    ∃ D > (0:ℝ), ∀ {L : Bool} {p v e H : ℝ} {n : ℕ},
      allowed L t e H → |H|+|e| ≤ 1/256 →
      p ∈ Ioo (0:ℝ) 1 → v ∈ Ioo (0:ℝ) 1 →
      physical (path L t e H) v = gap 1 t p →
      1 ≤ n → |e| ≤ R/n → margin n ≤ e → (path L t e H).2.1 < 1 →
      sign L * profiled L t (path L t e H).2.1 v - sign L * profiled L t 1 p ≤
        D*(W p*(1+(gap t 1 (1-p))⁻¹)*(|H|+|e|)+W p/p*|e|) := by
  obtain ⟨D,hD,herr⟩ := profile_error ht (show (1:ℝ) ∈ Ioc (0:ℝ) 1 by simp) hR
  refine ⟨max D 44,by positivity,?_⟩
  intro L p v e H n hc hs hp hv hx hn he hm ha
  have he₀ := (margin_mem hn).1.le.trans hm
  obtain ⟨hg,_,hg',_⟩ := profile_gap ht hc le_rfl hs hp hv hx
  have h₀ : 0 ≤ W p := by unfold W;positivity
  have hp₀ := hp.1
  have h₁ : 0 ≤ W p*(1+(gap t 1 (1-p))⁻¹)*(|H|+|e|) := by positivity
  by_cases hh : margin n ≤ gap 1 t p-e
  · have hu := herr hc le_rfl hs (by linarith) hp hv hx hn he hh
    have hv' := pole_order ht hc he₀ hg hg'
    apply le_trans _ (mul_le_mul_of_nonneg_right (le_max_left D 44) (by positivity))
    rw [truth L ht]
    have hz := (abs_le.mp hu)
    unfold W
    cases L <;> simp only [sign,Bool.false_eq_true,↓reduceIte] at hv' ⊢ <;>
      linarith only [hz,hv']
  have hp' : p ≤ gap 1 t p := by
    simpa using power_le_gap one_pos (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)
      ⟨hp.1.le,hp.2⟩
  obtain ⟨hs',_,ha',_,he'⟩ := profile_geometry ht hc le_rfl hs
  have hv' := Clearance.inverse_bound hs'.1 ⟨ha'.1,ha⟩ ht.2.le hv
  rw [hx,he'] at hv'
  have hz := near_error (e:=e) L ht ha' hp (by linarith [le_abs_self H,abs_nonneg H,le_abs_self e])
    hv (by linarith [abs_nonneg H,le_abs_self e]) (by linarith [le_abs_self e])
  exact hz.trans (mul_le_mul (le_max_right _ _) (le_add_of_nonneg_left h₁)
    (by positivity) (by positivity))

theorem sum_error (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) :
    ∃ D > (0:ℝ), ∀ᶠ i in highProbability P, ∀ e H : ℝ, ∀ v : ℕ → ℝ,
      allowed L t e H → |H|+|e| ≤ 1/256 → |e| ≤ R/i.1 → margin i.1 ≤ e →
      (path L t e H).2.1 < 1 →
      (∀ j < i.1, v j ∈ Ioo (0:ℝ) 1 ∧ physical (path L t e H) (v j) = gap 1 t (s.obs j i.2)) →
      sign L * (∑ j ∈ Finset.range i.1, profiled L t (path L t e H).2.1 (v j)) -
        sign L * (∑ j ∈ Finset.range i.1, profiled L t 1 (s.obs j i.2)) ≤
      D*((i.1:ℝ)*(|H|+|e|)+(i.1:ℝ)^((4:ℝ)/3)*|e|) := by
  obtain ⟨B,hB,hw⟩ := weights s ht
  obtain ⟨C,hC,hc⟩ := point ht hR
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨C*B,by positivity,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_gt_atTop 0)]
    with i hb hu hn e H v ha hs he hm ha' hv
  have hh := Finset.sum_le_sum (s:=Finset.range i.1) fun j hj ↦
    hc ha hs (hu j) (hv j (Finset.mem_range.mp hj)).1
      (hv j (Finset.mem_range.mp hj)).2 hn he hm ha'
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.mul_sum,← Finset.mul_sum,
    Finset.sum_add_distrib,← Finset.sum_mul,← Finset.sum_mul] at hh
  apply hh.trans
  rw [mul_assoc,mul_add B,← mul_assoc B,← mul_assoc B]
  exact mul_le_mul_of_nonneg_left (add_le_add
    (mul_le_mul_of_nonneg_right hb.1 (by positivity))
    (mul_le_mul_of_nonneg_right hb.2 (abs_nonneg _))) hC.le

end LinkedFace
end Asymptotics.FKMLContact
