module
public import Asymptotics.Families.HalfStudentNormalApprox
public import Asymptotics.Families.HalfStudentNormalVector
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalComparison
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate HalfStudentNormalEdgeExpansion HalfStudentNormalApprox
open TwoPieceStudentRegular (V)
open HalfFaceNormalProfile (root root_cube root_nonneg root_continuous)
noncomputable def peakSlope (b : ℝ) := HalfNormalProfileRate.m (sqrt 2*b)/b^2
section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def optWidth {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :=
  root (b*markSum s n ω D)
noncomputable def profile {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :=
  peakSlope b*D-3*optWidth s n ω D/(2*b)
noncomputable def edgeModel {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  peakSlope b*((n:ℝ)*q 0)-(n:ℝ)*q 1/b-crossSquare s n ω q/2

theorem mark_nonneg {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :
    0≤markSum s n ω D := Finset.sum_nonneg fun i _ ↦ sq_nonneg _
theorem optWidth_nonneg {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :
    0≤optWidth s n ω D := root_nonneg (mul_nonneg hb.le (mark_nonneg s n ω D))

theorem optWidth_cube {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :
    optWidth s n ω D ^ 3=b*markSum s n ω D :=
  root_cube (mul_nonneg hb.le (mark_nonneg s n ω D))

theorem no_cross_of_opt_zero {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    {D : ℝ} (h : optWidth s n ω D=0) (i : ℕ) (hi : i∈Finset.range n) :
    D≤(n:ℝ)*s.obs i ω := by
  have hS := optWidth_cube hb s n ω D
  rw [h,zero_pow (by norm_num : (3:ℕ)≠0)] at hS
  have hz : markSum s n ω D=0 := by
    rcases mul_eq_zero.mp hS.symm with h'|h'
    · exact (hb.ne' h').elim
    · exact h'
  have hh : (max (D-(n:ℝ)*s.obs i ω) 0)^2≤markSum s n ω D :=
    Finset.single_le_sum (f:=fun j ↦ (max (D-(n:ℝ)*s.obs j ω) 0)^2) (fun _ _ ↦ sq_nonneg _) hi
  rw [hz] at hh
  have hh' : max (D-(n:ℝ)*s.obs i ω) 0=0 := by nlinarith
  linarith [le_max_left (D-(n:ℝ)*s.obs i ω) 0]

theorem no_cross_of_fit_zero {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) {q : V} (hf : globalFit s n ω q) (hx : ∀ i,0<s.obs i ω) (ha : q 1=0) :
    optWidth s n ω ((n:ℝ)*q 0)=0 := by
  have hfit := global_competitive hb s n ω hx hf
  have hzero : markSum s n ω ((n:ℝ)*q 0)=0 := by
    apply Finset.sum_eq_zero
    intro i hi
    have hp := fit_density_pos hb s n ω hfit i hi
    have hd : q 0≤s.obs i ω := by
      by_contra! h
      simp [density,h,side,ha] at hp
    rw [← mul_sub,max_eq_right (mul_nonpos_of_nonneg_of_nonpos (Nat.cast_nonneg _) (sub_nonpos.mpr hd)),zero_pow (by norm_num)]
  simp [optWidth,hzero,root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]

/-- Exact profile upper bound for the fitted edge, and its gap controls
the discarded width even arbitrarily close to the no-crossing endpoint. -/
theorem fit_profile_gap {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) {q : V} (hf : globalFit s n ω q) (hx : ∀ i,0<s.obs i ω) :
    profile s n ω ((n:ℝ)*q 0)-edgeModel s n ω q≥
      ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1)) := by
  by_cases ha : q 1=0
  · rw [no_cross_of_fit_zero hb s hn ω hf hx ha]
    simp [profile,edgeModel,ha,crossSquare]
    rw [no_cross_of_fit_zero hb s hn ω hf hx ha]
    ring_nf
    exact le_rfl
  have hA : 0<(n:ℝ)*q 1 := mul_pos (Nat.cast_pos.mpr hn) (lt_of_le_of_ne hf.1.1 (Ne.symm ha))
  have H := profile_width_gap hb hA (optWidth_nonneg hb s n ω ((n:ℝ)*q 0))
    (optWidth_cube hb s n ω ((n:ℝ)*q 0))
  unfold profile edgeModel
  rw [crossSquare_eq s hn]
  ring_nf at H ⊢
  linarith

noncomputable def trial {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D r t : ℝ) : V :=
  WithLp.toLp 2 ![D/(n:ℝ),optWidth s n ω D/(n:ℝ),r,t]

theorem trial_mem {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d : ℝ) {r t : ℝ} (hr : 0<r) (ht : t∈Icc (0:ℝ) (1/2)) :
    trial s n ω d r t∈D := by
  exact ⟨div_nonneg (optWidth_nonneg hb s n ω d) (Nat.cast_nonneg n),hr.le,
    add_pos_of_nonneg_of_pos (div_nonneg (optWidth_nonneg hb s n ω d) (Nat.cast_nonneg n)) hr,ht⟩

theorem trial_density_pos {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d : ℝ) {r t : ℝ} (hr : 0<r) (ht : t∈Icc (0:ℝ) (1/2))
    (i : ℕ) (hi : i∈Finset.range n) :
    0<density (s.obs i ω) (trial s n ω d r t) := by
  let p := trial s n ω d r t
  have hp := trial_mem hb s hn ω d hr ht
  by_cases h : s.obs i ω<p 0
  · have ha : p 1≠0 := by
      intro hz
      have hz' : optWidth s n ω d=0 := by
        change optWidth s n ω d/(n:ℝ)=0 at hz
        exact (div_eq_zero_iff.mp hz).resolve_right (Nat.cast_ne_zero.mpr hn.ne')
      have hh := no_cross_of_opt_zero hb s n ω hz' i hi
      change s.obs i ω<d/(n:ℝ) at h
      exact (not_lt_of_ge hh) (by simpa [mul_comm] using (lt_div_iff₀ (Nat.cast_pos.mpr hn)).mp h)
    rw [density,ite_eq_left h,side,ite_eq_right ha]
    exact mul_pos (div_pos two_pos hp.2.2.1) (kernel_pos _ _)
  · by_cases h' : p 0<s.obs i ω
    · rw [density,ite_eq_right h,ite_eq_left h',side,ite_eq_right (show p 2≠0 from hr.ne')]
      exact mul_pos (div_pos two_pos hp.2.2.1) (kernel_pos _ _)
    · rw [density,ite_eq_right h,ite_eq_right h']
      exact mul_pos (div_pos two_pos hp.2.2.1) (kernel_pos _ _)
theorem trial_cross {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d r t : ℝ) :
    crossSquare s n ω (trial s n ω d r t)=optWidth s n ω d/b := by
  rw [crossSquare_eq s hn]
  have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  have h0 : (n:ℝ)*trial s n ω d r t 0=d := by change (n:ℝ)*(d/(n:ℝ))=d; field_simp
  have h1 : (n:ℝ)*trial s n ω d r t 1=optWidth s n ω d := by
    change (n:ℝ)*(optWidth s n ω d/(n:ℝ))=_; field_simp
  rw [h0,h1]
  by_cases hz : optWidth s n ω d=0
  · simp [hz]
  · have H := optWidth_cube hb s n ω d
    field_simp [hz,hb.ne']
    nlinarith

theorem trial_edge_eq {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d r t : ℝ) : edgeModel s n ω (trial s n ω d r t)=profile s n ω d := by
  unfold edgeModel profile
  rw [trial_cross hb s hn]
  change peakSlope b*((n:ℝ)*(d/(n:ℝ)))-(n:ℝ)*(optWidth s n ω d/(n:ℝ))/b-
    optWidth s n ω d/b/2=_
  field_simp [Nat.cast_ne_zero.mpr hn.ne',hb.ne']
  <;> ring

theorem fourth_le_square {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :
    crossFourth s n ω q≤(crossSquare s n ω q)^2 := by
  unfold crossFourth crossSquare
  rw [pow_two,Finset.sum_mul]
  apply Finset.sum_le_sum
  intro i hi
  have h := Finset.single_le_sum (f:=fun j ↦ (max (q 0-s.obs j ω) 0/q 1)^2)
    (fun _ _ ↦ sq_nonneg _) hi
  nlinarith [mul_le_mul_of_nonneg_left h (sq_nonneg (max (q 0-s.obs i ω) 0/q 1))]

/-- The actual all-free fit dominates any positive-density trial after
rewriting both log likelihoods in their exact edge/bulk decomposition. -/
theorem compare_trial {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) {q p : V} (hf : globalFit s n ω q) (hp : p∈D)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2) (hr' : 0<p 2)
    (hpos : ∀ i∈Finset.range n,0<density (s.obs i ω) p) :
    edgeContrast s n ω p+(∑ i∈Finset.range n,bulkLog (uCoord b p) (p 3) (s.obs i ω/b))≤
    edgeContrast s n ω q+(∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b)) := by
  have hqpos := fit_density_pos hb s n ω (global_competitive hb s n ω hx hf)
  have horder := log_le_log (Finset.prod_pos hpos) (hf.2 p hp)
  rw [log_prod (fun i hi ↦ (hpos i hi).ne'),log_prod (fun i hi ↦ (hqpos i hi).ne')] at horder
  have hex (v : V) (hv : v∈D) (hrv : 0<v 2) (hpv : ∀ i∈Finset.range n,0<density (s.obs i ω) v) :
      (∑ i∈Finset.range n,log (density (s.obs i ω) v))-(∑ i∈Finset.range n,log (H b (s.obs i ω)))=
      edgeContrast s n ω v+∑ i∈Finset.range n,bulkLog (uCoord b v) (v 3) (s.obs i ω/b) := by
    rw [← Finset.sum_sub_distrib,edgeContrast,← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    linarith [contrast_formula hv hrv (hx i) (hpv i hi),bulk_log_eq hb hv hrv (hx i)]
  have h1 := hex p hp hr' hpos
  have h2 := hex q hf.1 hr hqpos
  linarith

noncomputable def tOpt (X Y : ℝ) := (2/3)*max 0 (Y+2*X)
noncomputable def uOpt (X Y : ℝ) := 2*(X+tOpt X Y)
noncomputable def bulkSum {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  ∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b)
noncomputable def bulkModel {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  quad (X s n ω) (Y s n ω) (sqrt n*uCoord b q) (sqrt n*q 3)

/-- The score-optimal bulk coordinates are exactly realized by a
positive-width trial whenever they lie in the local window. -/
theorem trial_bulk_realize {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) (d U T : ℝ) (hu : 0<1+U/sqrt n) :
    let p := trial s n ω d (b/sqrt (1+U/sqrt n)) (T/sqrt n)
    sqrt n*uCoord b p=U ∧ sqrt n*p 3=T := by
  dsimp only
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hr : 0<sqrt (1+U/sqrt n) := sqrt_pos.mpr hu
  constructor
  · change sqrt n*(b^2/(b/sqrt (1+U/sqrt n))^2-1)=U
    rw [div_pow,div_div_eq_mul_div,sq_sqrt hu.le]
    field_simp [hs.ne',hb.ne']
    <;> ring
  · change sqrt n*(T/sqrt n)=T
    field_simp [hs.ne']

noncomputable def optimalTrial {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (d : ℝ) :=
  trial s n ω d (b/sqrt (1+uOpt (X s n ω) (Y s n ω)/sqrt n))
    (tOpt (X s n ω) (Y s n ω)/sqrt n)

/-- One simultaneous finite-sample comparison with a profile/score
trial bounds all three nonnegative regrets, without profiling the
actual Student likelihood or assuming its maximizer is unique. -/
theorem joint_regret {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q : V} (hf : globalFit s n ω q)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2)
    (d : ℝ) (hd : profile s n ω ((n:ℝ)*q 0)≤profile s n ω d)
    (hu : 0<1+uOpt (X s n ω) (Y s n ω)/sqrt n)
    (ht : tOpt (X s n ω) (Y s n ω)/sqrt n≤1/2)
    (ε : ℝ)
    (heq : |edgeContrast s n ω q-edgeModel s n ω q|≤ε)
    (hbq : |bulkSum s n ω q-bulkModel s n ω q|≤ε)
    (hep : |edgeContrast s n ω (optimalTrial s n ω d)-edgeModel s n ω (optimalTrial s n ω d)|≤ε)
    (hbp : |bulkSum s n ω (optimalTrial s n ω d)-bulkModel s n ω (optimalTrial s n ω d)|≤ε) :
    (profile s n ω d-profile s n ω ((n:ℝ)*q 0))+
      ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))+
      ((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+
        (sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16≤4*ε := by
  let U := uOpt (X s n ω) (Y s n ω)
  let T := tOpt (X s n ω) (Y s n ω)
  let r := b/sqrt (1+U/sqrt n)
  let t := T/sqrt n
  let p := trial s n ω d r t
  have hr' : 0<r := div_pos hb (sqrt_pos.mpr hu)
  have hT : 0≤T := by unfold T tOpt; positivity
  have ht' : t∈Icc (0:ℝ) (1/2) := ⟨div_nonneg hT (sqrt_nonneg _),ht⟩
  have hp := trial_mem hb s hn ω d hr' ht'
  have ho := compare_trial hb s hn ω hf hp hx hr (show 0<p 2 from hr') (trial_density_pos hb s hn ω d hr' ht')
  change edgeContrast s n ω p+bulkSum s n ω p≤edgeContrast s n ω q+bulkSum s n ω q at ho
  have h1 := fit_profile_gap hb s hn ω hf hx
  have h2 := trial_edge_eq hb s hn ω d r t
  obtain ⟨h3,h4⟩ := trial_bulk_realize hb s hn ω d U T hu
  have hbulk : bulkModel s n ω p=quad (X s n ω) (Y s n ω) U T := by
    unfold bulkModel
    rw [show sqrt n*uCoord b p=U from h3,show sqrt n*p 3=T from h4]
  have hgap := cone_argmax (X s n ω) (Y s n ω) (sqrt n*uCoord b q) (sqrt n*q 3)
    (mul_nonneg (sqrt_nonneg _) hf.1.2.2.2.1)
  change quad (X s n ω) (Y s n ω) U T-bulkModel s n ω q≥_ at hgap
  change quad (X s n ω) (Y s n ω) U T-bulkModel s n ω q≥((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+(sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16 at hgap
  change |edgeContrast s n ω p-edgeModel s n ω p|≤ε at hep
  change |bulkSum s n ω p-bulkModel s n ω p|≤ε at hbp
  rw [h2] at hep
  rw [hbulk] at hbp
  linarith [(abs_le.mp heq).2,(abs_le.mp hbq).2,(abs_le.mp hep).1,(abs_le.mp hbp).1,hgap,h1]

end Sample
#print axioms joint_regret
#print axioms compare_trial
#print axioms trial_edge_eq
#print axioms fourth_le_square
#print axioms fit_profile_gap
#print axioms trial_density_pos
end Asymptotics.HalfStudentNormalComparison
end
