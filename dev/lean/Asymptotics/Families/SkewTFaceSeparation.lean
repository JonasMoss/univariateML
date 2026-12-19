module

public import Asymptotics.Families.SkewTFaceChart
public import Asymptotics.Confine.PositiveTruth
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Uniform separation for skew-t fits at skew-normal truth

Location and scale escape is controlled by a Student bound. On the
remaining compact box we apply square-root separation using a Cauchy
envelope, allowing candidates with zero density.

## Deviations

The parameter restriction is the closed all-free chart with inverse
degrees of freedom between zero and one. The two gaps use different
criteria and are both per observation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

open HalfSkewStudentConfine (project ell ell_measurable ell_upper compact_box
  density_nonneg density_integrable density_integral bounded_density_upper)
open HalfStudentNormalConfine (kernel_bound)
open SkewNormalInterior (probability log_integrable)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem interval_bound (hp : p ∈ directDomain) {C : ℝ}
    (hC : ∀ x, f x p ≤ C) (m d : ℝ) (hd : 0 < d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  have : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (SkewNormalInterior.density_integrable hp).restrict (s := S)
  have hn : 0 ≤ᵐ[volume.restrict S] fun x ↦ f x p := ae_of_all _ fun x ↦ (density_pos x hp).le
  change (law p S).toReal ≤ _
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,hd.le,mul_comm]; ring_nf; simp

theorem nuisance (hp : p ∈ directDomain) (s : IIDSample P (law p)) :
    ∃ C > 0, ∃ M J : ℝ, 0 ≤ M ∧ 0 ≤ J ∧ Excludes P (meanGap s (ell C) (center p))
      (D \ {q | |(project q) 0| ≤ M ∧ |(project q) 1| ≤ J}) 1 := by
  let _ := probability hp
  obtain ⟨C,hC,hK⟩ := kernel_bound
  have hi : Integrable (fun x ↦ ell C x (center p)) (law p) := by
    apply (log_integrable hp hp).congr
    filter_upwards [] with x
    rw [ell,center_density hp,ite_eq_right (density_pos x hp).ne']
    rfl
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := law p) (u := 7/8) (by norm_num)
  obtain ⟨B,c,hB,hc,hKB⟩ := SkewNormalInterior.compact_density_envelope
    (isCompact_singleton (x := p)) (singleton_subset_iff.mpr hp)
  have hpeak : ∀ x, f x p ≤ B := fun x ↦ (hKB x p (mem_singleton _)).trans
    (mul_le_of_le_one_right hB.le (exp_le_one_iff.mpr
      (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hc.le) (sq_nonneg x))))
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hB (interval_bound hp hpeak)
    (u := 7/8) (by norm_num)
  exact ⟨C,hC,StudentNuisance.nuisance_exclusion s (ell C) (center p) D project
    (ell_measurable C (interior_subset (center_mem hp))) hi (a₀ := 1) one_pos
    (fun x q hq ↦ by simpa using ell_upper hC hK hq x)
    (b := 3/4) (e := 1/8) (by norm_num) (by norm_num) (by norm_num) hM hd
    (by norm_num at hbulk ⊢; exact hbulk) (fun m ↦ by norm_num at haway ⊢; exact haway m)⟩

def box (M J : ℝ) := {q : V | |q 0| ≤ M ∧ exp (-J) ≤ q 1 ∧ q 1 ≤ exp J ∧
  q 2 ∈ Icc (-1 : ℝ) 1 ∧ q 3 ∈ Icc (0 : ℝ) 1}

theorem separation (hp : p ∈ directDomain) (s : IIDSample P (law p))
    (M J : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s (PositiveTruth.root density (center p)) (center p))
      (box M J ∩ {q | ε ≤ dist q (center p)}) δ := by
  let _ := probability hp
  let A := box M J ∩ {q | ε ≤ dist q (center p)}
  have hA : IsCompact A := (compact_box M J).inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hd : A ⊆ D := fun _ h ↦ ⟨(exp_pos _).trans_le h.1.2.1,h.1.2.2.2⟩
  have hne : center p ∉ A := fun h ↦ hε.not_ge (by simpa using h.2)
  obtain ⟨C,hC,hK⟩ := kernel_bound
  let K := 2*C/exp (-J)*(1+2*M^2+4*(exp J)^2)
  have hg : Integrable (fun x : ℝ ↦ K*(1+x^2)^(-1:ℝ)) := by
    simpa [StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a := 1) (b := 0) (by norm_num)).const_mul K
  refine PositiveTruth.separate s hA hne ?_ ?_ ?_ ?_
    (SkewTHalfAttainment.density_usc.mono (prod_mono_right hd))
    (fun _ h ↦ density_nonneg (hd h)) (fun _ h ↦ density_integrable (hd h))
    (fun _ h ↦ (density_integral (hd h)).le) ?_ hg ?_
  · intro x
    rw [center_density hp]
    exact density_pos x hp
  · simp_rw [center_density hp]
    exact SkewNormalInterior.density_continuous p
  · intro g
    simp_rw [center_density hp]
    exact SkewNormalInterior.integrable_law_iff hp g
  · intro g
    simp_rw [center_density hp]
    exact SkewNormalInterior.integral_law hp g
  · intro q h he
    simp_rw [center_density hp] at he
    exact hne ((identify hp (hd h) he) ▸ h)
  · intro q h x
    exact bounded_density_upper hC hK (exp_pos _) (exp_pos _) (hd h)
      h.1.2.1 h.1.2.2.1 h.1.1 x

end
end Asymptotics.SkewTFace
end
