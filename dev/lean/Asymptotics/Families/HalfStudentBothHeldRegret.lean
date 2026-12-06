module
public import Asymptotics.Families.HalfStudentHeldFeasible

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentBothHeldRegret
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate
open HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentNormalHeldGeometry (mean H₀ C meanWidth meanWidth_eq h_pos bothHeldFit)
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)
open HalfStudentHeldTrials (positive_profile_inside_cap)
open HalfStudentHeldFeasible (exact_pair_trial)

def held (b : ℝ) (q : V) : Prop :=
  mean q=b*H₀ ∧ HalfStudentNormalHeldGeometry.variance q=b^2*C 0

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def heldGlobalFit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ held b q ∧ ∀ p∈D,held b p→
    (∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem truth_held (b : ℝ) : held b (truth b) := by
  unfold held mean HalfStudentNormalHeldGeometry.variance
  simp [truth,halfOrdExt_zero,HalfStudentNormalHeldGeometry.C_zero,H₀]
  constructor <;> ring

theorem competitive {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hf : heldGlobalFit s n ω q) : bothHeldFit s n ω q := by
  refine ⟨⟨hf.1,?_⟩,hf.2.1⟩
  have h := hf.2.2 (truth b) (truth_mem hb) (truth_held b)
  simp_rw [truth_density hb (hx _)] at h
  have hp := Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ H_pos hb (s.obs i ω))
  rw [Finset.prod_div_distrib]
  exact (one_le_div hp).mpr h

theorem held_compare_trial {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q p : V} (hf : heldGlobalFit s n ω q) (hp : p∈D) (hh : held b p)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2) (hr' : 0<p 2)
    (hpos : ∀ i∈Finset.range n,0<density (s.obs i ω) p) :
    edgeContrast s n ω p+bulkSum s n ω p≤edgeContrast s n ω q+bulkSum s n ω q := by
  have hqpos := fit_density_pos hb s n ω (competitive hb s n ω hx hf).1
  have horder := log_le_log (Finset.prod_pos hpos) (hf.2.2 p hp hh)
  rw [log_prod (fun i hi ↦ (hpos i hi).ne'),log_prod (fun i hi ↦ (hqpos i hi).ne')] at horder
  have hex (v : V) (hv : v∈D) (hrv : 0<v 2) (hpv : ∀ i∈Finset.range n,0<density (s.obs i ω) v) :
      (∑ i∈Finset.range n,log (density (s.obs i ω) v))-(∑ i∈Finset.range n,log (H b (s.obs i ω)))=
      edgeContrast s n ω v+bulkSum s n ω v := by
    rw [← Finset.sum_sub_distrib,edgeContrast,bulkSum,← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    linarith [contrast_formula hv hrv (hx i) (hpv i hi),bulk_log_eq hb hv hrv (hx i)]
  linarith [hex p hp hr' hpos,hex q hf.1 hr hqpos]

theorem held_no_cross_of_zero {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q : V} (hf : fit s n ω q) (ha : q 1=0) :
    optWidth s n ω ((n:ℝ)*q 0)=0 := by
  have hzero : markSum s n ω ((n:ℝ)*q 0)=0 := by
    apply Finset.sum_eq_zero
    intro i hi
    have hp := fit_density_pos hb s n ω hf i hi
    have hd : q 0≤s.obs i ω := by
      by_contra! h
      simp [density,h,side,ha] at hp
    rw [← mul_sub,max_eq_right (mul_nonpos_of_nonneg_of_nonpos (Nat.cast_nonneg _) (sub_nonpos.mpr hd)),zero_pow (by norm_num)]
  simp [optWidth,hzero,HalfFaceNormalProfile.root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]

theorem held_profile_gap {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q : V} (hf : fit s n ω q) :
    profile s n ω ((n:ℝ)*q 0)-edgeModel s n ω q≥
      ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1)) := by
  by_cases ha : q 1=0
  · rw [held_no_cross_of_zero hb s hn ω hf ha]
    simp [profile,edgeModel,ha,crossSquare]
    rw [held_no_cross_of_zero hb s hn ω hf ha]
    ring_nf
    exact le_rfl
  have hA : 0<(n:ℝ)*q 1 := mul_pos (Nat.cast_pos.mpr hn) (lt_of_le_of_ne hf.1.1 (Ne.symm ha))
  have H := profile_width_gap hb hA (optWidth_nonneg hb s n ω ((n:ℝ)*q 0))
    (optWidth_cube hb s n ω ((n:ℝ)*q 0))
  unfold profile edgeModel
  rw [crossSquare_eq s hn]
  ring_nf at H ⊢
  linarith

/-- Assemble an exact feasible trial at the maximizing edge profile.
Its width is the unconstrained profile width, not the cap width. -/
theorem held_profile_trial {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    ∃ δ>0,∃ K>0,∀ {n : ℕ},0<n→∀ ω d,0<profile s n ω d→d/(n:ℝ)<δ→
      ∃ t∈Icc (0:ℝ) (K*d/n),∃ r>0,
        trial s n ω d r t∈D ∧ held b (trial s n ω d r t) ∧
        edgeModel s n ω (trial s n ω d r t)=profile s n ω d ∧
        ∀ i∈Finset.range n,0<density (s.obs i ω) (trial s n ω d r t) := by
  obtain ⟨δ,hδ,K,hK,htrial⟩ := exact_pair_trial hb
  refine ⟨δ,hδ,K,hK,fun {n} hn ω d hprof hd ↦ ?_⟩
  let A := optWidth s n ω d
  have hA := optWidth_nonneg hb s n ω d
  have hc : 0<HalfStudentNormalComparison.peakSlope b := by
    rw [HalfStudentHeldTrials.peak_slope_eq hb]
    positivity [HalfStudentNormalHeldGeometry.H₀_pos]
  have hpos : 0<d := by
    unfold profile at hprof
    by_contra! hh
    linarith [mul_nonpos_of_nonneg_of_nonpos hc.le hh,div_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤3) hA) (show 0≤2*b by positivity)]
  have hcap : A≤H₀*d := by
    unfold profile at hprof
    rw [HalfStudentHeldTrials.peak_slope_eq hb] at hprof
    change 0<H₀/b*d-3*A/(2*b) at hprof
    have he : 0<b*(H₀/b*d-3*A/(2*b)) := mul_pos hb hprof
    field_simp [hb.ne'] at he
    linarith
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  obtain ⟨t,ht,r,hr,hmem,hm,hv⟩ := htrial (d/(n:ℝ)) (A/(n:ℝ))
    (div_nonneg hpos.le hn'.le) hd (div_nonneg hA hn'.le) (by
      rw [← mul_div_assoc]; exact div_le_div_of_nonneg_right hcap hn'.le)
  have ht' : t∈Icc (0:ℝ) (K*d/n) := by convert ht using 1 <;> ring
  exact ⟨t,ht',r,hr,hmem,⟨hm,hv⟩,trial_edge_eq hb s hn ω d r t,
    trial_density_pos hb s hn ω d hr hmem.2.2.2⟩

/-- Finite sample regret inequality for an actual doubly-held likelihood
maximizer and a feasible profile trial. No unconstrained maximization
premise or tangent-only comparison is used. -/
theorem held_regret {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q : V} (hf : heldGlobalFit s n ω q)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2)
    (d r t : ℝ) (hr' : 0<r) (hp : trial s n ω d r t∈D)
    (hh : held b (trial s n ω d r t)) (ε : ℝ)
    (heq : |edgeContrast s n ω q-edgeModel s n ω q|≤ε)
    (hbq : |bulkSum s n ω q|≤ε)
    (hep : |edgeContrast s n ω (trial s n ω d r t)-edgeModel s n ω (trial s n ω d r t)|≤ε)
    (hbp : |bulkSum s n ω (trial s n ω d r t)|≤ε) :
    profile s n ω d-profile s n ω ((n:ℝ)*q 0)+
      ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))≤4*ε := by
  have ho := held_compare_trial hb s hn ω hf hp hh hx hr hr'
    (trial_density_pos hb s hn ω d hr' hp.2.2.2)
  have hgap := held_profile_gap hb s hn ω (competitive hb s n ω hx hf).1
  have htrial := trial_edge_eq hb s hn ω d r t
  rw [htrial] at hep
  linarith [(abs_le.mp heq).2,(abs_le.mp hbq).2,(abs_le.mp hep).1,(abs_le.mp hbp).1,hgap]

end Sample
#print axioms held_profile_trial
#print axioms held_regret
end Asymptotics.HalfStudentBothHeldRegret
end
