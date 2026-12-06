module
public import Asymptotics.Families.LeftGB2ProbeLaw

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2KinkProfile
open LeftGB2KinkLimit Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin

theorem excess_ge_t {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail) {t : ℝ} (ht : 0≤t) :
    t≤excess x t := by
  obtain ⟨J,hJ⟩ := gap_eventually_ge hx hg t
  rw [excess_truncate hJ le_rfl,hinge,sub_zero,max_eq_left ht]
  exact le_add_of_nonneg_right (Finset.sum_nonneg fun i _ ↦ le_max_right _ _)

theorem beta_profile {x : ℕ→ℝ} {t : ℝ} (hS : 0<excess x t) :
    let β := (sqrt (excess x t))⁻¹
    0<β ∧ criterion x β t=t-2*sqrt (excess x t) ∧
      ∀ b>0,criterion x b t≤criterion x β t ∧
        (criterion x b t=criterion x β t → b=β) := by
  dsimp only
  let s := sqrt (excess x t)
  have hs : 0<s := sqrt_pos.mpr hS
  have hsq : s^2=excess x t := sq_sqrt hS.le
  have he : criterion x s⁻¹ t=t-2*s := by
    unfold criterion
    rw [inv_inv,← hsq]
    field_simp [hs.ne']
    <;> ring
  refine ⟨inv_pos.mpr hs,he,?_⟩
  intro b hb
  have h : 0≤(b*s-1)^2/b := div_nonneg (sq_nonneg _) hb.le
  have h' : b⁻¹+b*s^2-2*s=(b*s-1)^2/b := by field_simp [hb.ne']; ring
  constructor
  · rw [he,criterion,← hsq]
    rw [← h'] at h
    linarith
  · intro hh
    rw [he,criterion,← hsq] at hh
    have hh' : (b*s-1)^2/b=0 := by rw [← h']; linarith
    have hzero : b*s-1=0 := by
      have H : (b*s-1)^2=0 := (div_eq_zero_iff.mp hh').resolve_right hb.ne'
      exact (pow_eq_zero_iff (by norm_num : 2≠0)).mp H
    rw [← one_div]
    apply (eq_div_iff hs.ne').mpr
    linarith

theorem first_gap_profile {x : ℕ→ℝ} (hx : ∀ j,0<x j) :
    excess x (gap x 0)=gap x 0 := by
  have he (i : ℕ) : hinge (gap x 0) (gap x i)=0 := by
    unfold hinge
    exact max_eq_right (sub_nonpos.mpr (LeftGammaJointRace.gap_mono hx (Nat.zero_le i)))
  unfold excess
  change hinge (gap x 0) 0 + (∑' i, hinge (gap x 0) (gap x i)) = _
  simp_rw [he]
  simp [hinge, max_eq_left (gap_pos hx 0).le]

theorem positive_kink {x : ℕ→ℝ} (hx : ∀ j,0<x j) (h : 4<gap x 0) :
    ∃ b>0,0<criterion x b (gap x 0) := by
  have hS : 0<excess x (gap x 0) := by rw [first_gap_profile hx]; exact gap_pos hx 0
  obtain ⟨hb,he,_⟩ := beta_profile hS
  refine ⟨_,hb,?_⟩
  rw [he,first_gap_profile hx]
  have hS' : 2<sqrt (gap x 0) := by
    apply (lt_sqrt (by norm_num : 0≤(2:ℝ))).mpr
    norm_num
    exact h
  nlinarith [sq_sqrt (gap_pos hx 0).le]

#print axioms beta_profile
#print axioms positive_kink
end Asymptotics.LeftGB2KinkProfile
