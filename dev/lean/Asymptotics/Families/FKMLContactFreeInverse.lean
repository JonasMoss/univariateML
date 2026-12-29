module

public import Asymptotics.Families.FKMLContactPin
public import Asymptotics.Families.FKMLRegularWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # A reciprocal sum bound at a separated fitted endpoint

Issue #142. A quarter power of the reciprocal uses the minimum spacing.
The other three quarters admit a fixed integrable envelope on the
original uniform sample.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {ε R : ℝ}

private theorem inverse_interpolate {n m e y p : ℝ} (he : 0 < ε) (hr : 0 < R)
    (hn : 0 < n) (hm : n*m ≤ R) (hd : ε ≤ n*(m-e)) (hy : m ≤ y)
    (hp : 0 < p) (hpy : p ≤ y) :
    (y-e)⁻¹ ≤ (ε⁻¹^((1:ℝ)/4)*(1+R/ε)^((3:ℝ)/4))*n^((1:ℝ)/4)*p^(-(3:ℝ)/4) := by
  have h₁ : ε ≤ n*(y-e) := hd.trans (mul_le_mul_of_nonneg_left (by linarith) hn.le)
  have h₀ : 0 < y-e := pos_of_mul_pos_right (he.trans_le h₁) hn.le
  have he' : e ≤ m := by linarith [pos_of_mul_pos_right (he.trans_le hd) hn.le]
  have h₂ : m ≤ R/ε*(y-e) := by
    apply le_of_mul_le_mul_left _ hn
    rw [mul_left_comm]
    exact hm.trans (by simpa [he.ne'] using (mul_le_mul_of_nonneg_left h₁
      (show 0 ≤ R/ε by positivity)))
  have ha : (y-e)⁻¹ ≤ n*ε⁻¹ := by
    rw [← div_eq_mul_inv,le_div_iff₀ he,inv_mul_eq_div,div_le_iff₀ h₀]
    exact h₁
  have hb : (y-e)⁻¹ ≤ (1+R/ε)*p⁻¹ := by
    rw [← div_eq_mul_inv,le_div_iff₀ hp,inv_mul_eq_div,div_le_iff₀ h₀]
    linarith
  have h := mul_le_mul (rpow_le_rpow (by positivity) ha (by norm_num : (0:ℝ) ≤ 1/4))
    (rpow_le_rpow (by positivity) hb (by norm_num : (0:ℝ) ≤ 3/4)) (by positivity) (by positivity)
  rw [← rpow_add (by positivity),show (1:ℝ)/4+3/4 = 1 by norm_num,rpow_one,
    mul_rpow hn.le (by positivity),mul_rpow (by positivity) (inv_nonneg.mpr hp.le),
    inv_rpow hp.le,← rpow_neg hp.le,← neg_div] at h
  exact h.trans_eq (by ring)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ}

theorem inverse_sum (ht : t ∈ Ico (-1:ℝ) 1) (he : 0 < ε) (hr : 0 < R) :
    ∃ C > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let m := sampleMin (leftGaps s 1 t) n w
      (n:ℝ)*m ≤ R → ∀ e : ℝ, ε ≤ (n:ℝ)*(m-e) →
      ∑ j ∈ Finset.range n, (1+(((leftGaps s 1 t).obs j w) - e)⁻¹) ≤
        C * (n:ℝ)^((5:ℝ)/4) := by
  let f := fun p : ℝ ↦ p^(-(3:ℝ)/4)
  let B := |∫ p, f p ∂unitLaw| + 1
  let A := ε⁻¹^((1:ℝ)/4)*(1+R/ε)^((3:ℝ)/4)
  have hA : 0 < A := by unfold A; positivity
  have hB : 0 < B := by unfold B; positivity
  have hi : Integrable f unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by norm_num)
  have hlim := s.empiricalMean_tendsto_ae (show Measurable f by unfold f;fun_prop) hi
  refine ⟨1+A*B,by positivity,?_⟩
  filter_upwards [hlim,sample_interior s] with w hw hp
  have hlt : (∫ p, f p ∂unitLaw) < B := by unfold B;linarith [le_abs_self (∫ p, f p ∂unitLaw)]
  filter_upwards [hw.eventually_lt_const hlt,eventually_gt_atTop 0] with n hn hn'
  intro m hm e hd
  have hn₀ : 0 < (n:ℝ) := by positivity
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn₀] at hn
  let g := leftGaps s 1 t
  have hne := Finset.nonempty_range_iff.mpr hn'.ne'
  have hmin : m = (Finset.range n).inf' hne (fun j ↦ g.obs j w) := dite_eq_left hne
  have hj (j : ℕ) (hj : j ∈ Finset.range n) :
      (g.obs j w - e)⁻¹ ≤ A*(n:ℝ)^((1:ℝ)/4)*f (s.obs j w) := by
    apply inverse_interpolate he hr hn₀ hm hd _ (hp j).1
    · change s.obs j w ≤ gap 1 t (inside (s.obs j w))
      rw [inside,ite_eq_left (hp j)]
      simpa using power_le_gap one_pos ⟨ht.1,ht.2.le⟩ ⟨(hp j).1.le,(hp j).2⟩
    rw [hmin]
    exact Finset.inf'_le _ hj
  have hsum := Finset.sum_le_sum hj
  rw [← Finset.mul_sum] at hsum
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,add_mul,one_mul]
  refine add_le_add ?_ ((hsum.trans (mul_le_mul_of_nonneg_left hn.le (by positivity))).trans_eq ?_)
  · simpa using rpow_le_rpow_of_exponent_le (show 1 ≤ (n:ℝ) by exact_mod_cast hn')
      (by norm_num : (1:ℝ) ≤ 5/4)
  rw [show (5:ℝ)/4 = 1/4+1 by norm_num,rpow_add hn₀,rpow_one]
  ring

end Asymptotics.FKMLContact
