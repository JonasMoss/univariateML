module

public import Asymptotics.Families.FKMLContactSharpClearance
public import Asymptotics.Families.FKMLUniformPoleSpacing
import all Asymptotics.Families.FKMLUniformPoleSpacing
public import Asymptotics.Families.FKMLGlobalDistinct
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Nonminimum spacings in FKML contact fits

The summable pair kernel for the uniform model also controls the
latent uniform observations at a single contact. Retaining some of
the slack in the power bound absorbs the logarithm in the preliminary
rate for the fitted shape.

## Deviations
Left contact, any fixed opposite shape below one. The bound holds
almost surely eventually on each fixed window for the scaled minimum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

open Asymptotics.FKMLGlobal.Uniform.Cone.Pole

private theorem small_power {M : ℝ} (C : ℝ) :
    ∀ᶠ n : ℕ in atTop, M ^ (9/10:ℝ) / (n:ℝ) ^ (3/20:ℝ) * C ≤
      ((n:ℝ) ^ (-(1/10):ℝ)) ^ (9/10:ℝ) := by
  have hh := (tendsto_rpow_atTop (by norm_num : (0:ℝ) < 3/50)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hh.eventually (eventually_ge_atTop (M^(9/10:ℝ)*C)),
    eventually_gt_atTop (0:ℕ)] with n hn hn'
  have h₀ : 0 < (n:ℝ) := by positivity
  rw [div_mul_eq_mul_div,div_le_iff₀ (by positivity),← rpow_mul h₀.le,
    ← rpow_add h₀,show -(1/10:ℝ)*(9/10)+3/20=3/50 by norm_num]
  exact hn

private theorem latent_bound {ν : Measure ℝ} (y : IIDSample P ν)
    (hy : ν = uniformLaw 0 1) {M : ℝ} (_hM : 0 < M) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ j < n, (n:ℝ) * y.obs j w ≤ M →
      ∑ k ∈ Finset.range n, reciprocal (y.obs j w) (y.obs k w) ≤
        (n:ℝ) * (n:ℝ) ^ (2/5:ℝ) := by
  subst ν
  have hi : ∀ᵐ w ∂P, ∀ i, y.obs i w ∈ Ioo (0:ℝ) 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (p:=fun x ↦ x ∈ Ioo (0:ℝ) 1) (y.law i).aemeasurable
    rw [(y.law i).map_eq]
    simpa only [uniformLaw,sub_zero,ENNReal.ofReal_one,inv_one,one_smul] using
      (ae_restrict_mem (μ:=volume) (measurableSet_Ioo (a:=(0:ℝ)) (b:=1)))
  filter_upwards [pairs y,hi] with w hw hu
  let C := ∑' z : ℕ × ℕ, FKMLGlobal.Uniform.Cone.Pole.weight z.1 *
    FKMLGlobal.Uniform.Cone.Pole.weight z.2 * K (y.obs z.1 w,y.obs z.2 w)
  filter_upwards [small_power (M:=M) C,eventually_gt_atTop (0:ℕ)] with n hC hn j hj hm
  have hh := (sample_bound hu hw hn ⟨j,hj⟩ hm).trans hC
  have h₀ : 0 < (n:ℝ) := by positivity
  have hs := (Real.rpow_le_rpow_iff
    (div_nonneg (Finset.sum_nonneg (fun _ _ ↦ reciprocal_nn _ _)) (by positivity))
    (by positivity) (by norm_num : (0:ℝ) < 9/10)).mp hh
  rw [div_le_iff₀ (by positivity),mul_left_comm,Real.sqrt_eq_rpow,
    ← rpow_add h₀,show -(1/10:ℝ)+1/2=2/5 by norm_num] at hs
  rw [← Fin.sum_univ_eq_sum_range]
  exact hs

theorem latent_spacings {M : ℝ} (hM : 0 < M) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ j < n, (n:ℝ) * s.obs j w ≤ M →
      ∑ k ∈ Finset.range n, reciprocal (s.obs j w) (s.obs k w) ≤
        (n:ℝ) * (n:ℝ) ^ (2/5:ℝ) :=
  latent_bound s (by simp [unitLaw,uniformLaw]) hM

theorem gap_separation (t : ℝ) {p u : ℝ}
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : u ∈ Ioo (0:ℝ) 1) (h : p < u) :
    u-p ≤ gap 1 t u - gap 1 t p := by
  have hd (x) (hx : x ∈ Icc p u) : HasDerivAt (gap 1 t) (jac 1 t x) x :=
    gap_deriv one_pos ⟨hp.1.trans_le hx.1,hx.2.trans_lt hu.2⟩
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope (gap 1 t) (jac 1 t) h
    (fun y hy ↦ (hd y hy).continuousAt.continuousWithinAt)
    (fun y hy ↦ hd y (Ioo_subset_Icc_self hy))
  have h₁ : 1 ≤ jac 1 t x := by
    have h₂ := sub_pos.mpr (hx.2.trans hu.2)
    simp only [jac,sub_self,rpow_zero,one_mul]
    exact le_add_of_nonneg_right (by positivity)
  rw [he,le_div_iff₀ (sub_pos.mpr h),one_mul] at h₁
  exact h₁

def Separated (n : ℕ) (w : Ω) (t : ℝ) (j : ℕ) : Prop :=
  let y := fun k ↦ (leftGaps s 1 t).obs k w
  j < n ∧ y j = sampleMin (leftGaps s 1 t) n w ∧
    (∀ k ∈ (Finset.range n).erase j, y j < y k ∧ ((n:ℝ)^2)⁻¹ ≤ y k - y j) ∧
    ∑ k ∈ (Finset.range n).erase j, (y k-y j)⁻¹ ≤ (n:ℝ)*(n:ℝ)^(2/5:ℝ)

theorem separated (ht : t ∈ Ico (-1 : ℝ) 1) {R : ℝ} (hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, (n:ℝ) * sampleMin (leftGaps s 1 t) n w ≤ R →
      ∃ j, Separated s n w t j := by
  have hu : NullSingletonClass unitLaw := by unfold unitLaw; infer_instance
  filter_upwards [sample_interior s,distinct_of_atomless s,latent_spacings s hR] with w hp hd hs
  filter_upwards [hs,eventually_gt_atTop (0:ℕ)] with n hs hn hm
  let y := fun k ↦ (leftGaps s 1 t).obs k w
  have hy (k) : y k = gap 1 t (s.obs k w) := by
    simp only [y,leftGaps,inside,ite_eq_left (hp k)]
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  obtain ⟨j,hj,hmin⟩ := Finset.exists_mem_eq_inf' hne y
  rw [sampleMin,dite_eq_left hne] at hm
  have hj' : s.obs j w ≤ y j := by
    rw [hy]
    simpa using power_le_gap one_pos ⟨ht.1,ht.2.le⟩ ⟨(hp j).1.le,(hp j).2⟩
  have hjR : (n:ℝ)*s.obs j w ≤ R :=
    (mul_le_mul_of_nonneg_left (hj'.trans_eq hmin.symm) (by positivity)).trans hm
  have hsep (k) (hk : k ∈ (Finset.range n).erase j) :
      y j < y k ∧ (y k-y j)⁻¹ ≤ reciprocal (s.obs j w) (s.obs k w) := by
    obtain ⟨hkj,hk'⟩ := Finset.mem_erase.mp hk
    have hle : y j ≤ y k := hmin.symm.le.trans (Finset.inf'_le _ hk')
    rw [hy,hy] at hle ⊢
    have h : s.obs j w < s.obs k w := lt_of_le_of_ne
      (((gap_strictMonoOn one_pos t).le_iff_le (hp j) (hp k)).mp hle) (hd.ne hkj.symm)
    rw [reciprocal,ite_eq_left h]
    exact ⟨gap_strictMonoOn one_pos t (hp j) (hp k) h,
      inv_anti₀ (sub_pos.mpr h) (gap_separation t (hp j) (hp k) h)⟩
  have hsum : ∑ k ∈ (Finset.range n).erase j, (y k-y j)⁻¹ ≤ (n:ℝ)*(n:ℝ)^(2/5:ℝ) := by
    refine (Finset.sum_le_sum fun k hk ↦ (hsep k hk).2).trans ?_
    exact (Finset.sum_le_sum_of_subset_of_nonneg (Finset.erase_subset _ _)
      (fun k _ _ ↦ reciprocal_nn _ _)).trans (hs j (Finset.mem_range.mp hj) hjR)
  refine ⟨j,Finset.mem_range.mp hj,?_,?_,hsum⟩
  · rw [sampleMin,dite_eq_left hne]
    exact hmin.symm
  intro k hk
  have hpos (l) (hl : l ∈ (Finset.range n).erase j) := sub_pos.mpr (hsep l hl).1
  refine ⟨(hsep k hk).1,?_⟩
  change ((n:ℝ)^2)⁻¹ ≤ y k - y j
  rw [inv_le_comm₀ (by positivity) (hpos k hk)]
  refine (Finset.single_le_sum (f:=fun l ↦ (y l-y j)⁻¹)
    (fun l hl ↦ (inv_pos.mpr (hpos l hl)).le) hk).trans (hsum.trans ?_)
  rw [sq]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact (rpow_le_rpow_of_exponent_le (by exact_mod_cast hn : (1:ℝ) ≤ n)
    (by norm_num : (2/5:ℝ) ≤ 1)).trans_eq (rpow_one _)

end Clearance
end Asymptotics.FKMLContact
