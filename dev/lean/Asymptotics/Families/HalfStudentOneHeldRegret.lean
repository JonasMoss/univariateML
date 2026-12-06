module
public import Asymptotics.Families.HalfStudentOneHeldChart

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentOneHeldRegret
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate
open HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentOneHeldChart
open TwoPieceStudentRegular (V)

noncomputable def curvature (κ : ℝ) := κ^2/4-κ+7/4
noncomputable def lineOpt (κ X Y : ℝ) := max 0 (κ*X+Y)/(2*curvature κ)

theorem curvature_lower (κ : ℝ) : 3/4≤curvature κ := by
  unfold curvature
  nlinarith [sq_nonneg (κ-2)]

theorem curvature_pos (κ : ℝ) : 0<curvature κ := (by norm_num : (0:ℝ)<3/4).trans_le (curvature_lower κ)

theorem lineOpt_nonneg (κ X Y : ℝ) : 0≤lineOpt κ X Y :=
  div_nonneg (le_max_left _ _) (by positivity [curvature_pos κ])

theorem lineOpt_bound {κ X Y B : ℝ} (hB : 0≤B) (hX : |X|≤B) (hY : |Y|≤B) :
    lineOpt κ X Y≤(|κ|+1)*B := by
  unfold lineOpt
  apply (div_le_iff₀ (by positivity [curvature_pos κ])).mpr
  have h : κ*X≤|κ| *B := (le_abs_self _).trans (by rw [abs_mul]; exact mul_le_mul_of_nonneg_left hX (abs_nonneg _))
  have h1 : max 0 (κ*X+Y)≤(|κ|+1)*B := max_le (by positivity) (by nlinarith [h,le_abs_self Y])
  have hc : 0≤2*curvature κ-1 := by linarith [curvature_lower κ]
  have hp := mul_nonneg hc (show 0≤(|κ|+1)*B by positivity)
  exact h1.trans (by nlinarith only [hp])

theorem quad_line (κ X Y T : ℝ) :
    quad X Y (κ*T) T=(κ*X+Y)*T-curvature κ*T^2 := by unfold quad curvature; ring

theorem line_gap (κ X Y T : ℝ) (hT : 0≤T) :
    quad X Y (κ*lineOpt κ X Y) (lineOpt κ X Y)-quad X Y (κ*T) T≥
      (3/4)*(T-lineOpt κ X Y)^2 := by
  rw [quad_line,quad_line]
  let z := κ*X+Y
  let k := curvature κ
  let t := lineOpt κ X Y
  have hk := curvature_lower κ
  have hk0 := curvature_pos κ
  have hg : z*t-k*t^2-(z*T-k*T^2)≥k*(T-t)^2 := by
    by_cases hz : 0≤z
    · have ht : 2*k*t=z := by
        unfold t lineOpt k z at *
        rw [max_eq_right hz]
        field_simp [hk0.ne']
      nlinarith [show (2*k*t-z)*(T-t)=0 by rw [ht]; ring]
    · have ht : t=0 := by unfold t lineOpt; rw [max_eq_left (le_of_not_ge hz),zero_div]
      rw [ht]
      nlinarith [mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hz) hT]
  exact hg.trans' (mul_le_mul_of_nonneg_right hk (sq_nonneg _))

theorem quad_tangent_error {κ X Y U T B e : ℝ} (hB : 0≤B) (hX : |X|≤B) (hU : |U|≤B)
    (hT : |T|≤B) (he : |U-κ*T|≤e) :
    |quad X Y U T-quad X Y (κ*T) T|≤e*((9+|κ|)*B/4) := by
  have heq : quad X Y U T-quad X Y (κ*T) T=(U-κ*T)*(X-(U+κ*T)/4+T) := by unfold quad; ring
  rw [heq,abs_mul]
  apply mul_le_mul he _ (abs_nonneg _) (by linarith [abs_nonneg (U-κ*T)])
  have h1 := abs_sub_le X ((U+κ*T)/4) (-T)
  -- Bound the linear coefficient by triangle inequalities.
  have h2 : |X-(U+κ*T)/4+T|≤|X|+(|U|+|κ| *|T|)/4+|T| := by
    calc
      _ ≤ |X-(U+κ*T)/4|+|T| := abs_add_le _ _
      _ ≤ |X|+|(U+κ*T)/4|+|T| := by
        have h := abs_sub_le X 0 ((U+κ*T)/4)
        simpa using add_le_add_right h |T|
      _ ≤ _ := by
        rw [abs_div,show |(4:ℝ)|=4 by norm_num]
        have h := abs_add_le U (κ*T)
        rw [abs_mul] at h
        linarith [div_le_div_of_nonneg_right h (by norm_num : (0:ℝ)≤4)]
  have hκ := mul_le_mul_of_nonneg_left hT (abs_nonneg κ)
  nlinarith

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def globalFit (holdMean : Bool) {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ held holdMean b q ∧ ∀ p∈D,held holdMean b p→
    (∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem truth_held (h : Bool) (b : ℝ) : held h b (truth b) := by
  have hh := HalfStudentBothHeldRegret.truth_held b
  cases h
  · exact hh.2
  · exact hh.1

theorem competitive {h : Bool} {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit h s n ω q) : fit s n ω q := by
  refine ⟨hf.1,?_⟩
  have h := hf.2.2 (truth b) (truth_mem hb) (truth_held h b)
  simp_rw [truth_density hb (hx _)] at h
  have hp := Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ H_pos hb (s.obs i ω))
  rw [Finset.prod_div_distrib]
  exact (one_le_div hp).mpr h

theorem compare_trial {h : Bool} {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q p : V} (hf : globalFit h s n ω q) (hp : p∈D) (hh : held h b p)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2) (hr' : 0<p 2)
    (hpos : ∀ i∈Finset.range n,0<density (s.obs i ω) p) :
    edgeContrast s n ω p+bulkSum s n ω p≤edgeContrast s n ω q+bulkSum s n ω q := by
  have hqpos := fit_density_pos hb s n ω (competitive hb s n ω hx hf)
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

/-- Actual one-held likelihood comparison on the local profile trial,
with the projected Gaussian line replacing the all-free bulk cone. -/
theorem joint_regret {h : Bool} {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ}
    (hn : 0<n) (ω : Ω) {q : V} (hf : globalFit h s n ω q)
    (hx : ∀ i,0<s.obs i ω) (hr : 0<q 2)
    (d r : ℝ) (hr' : 0<r)
    (hp : trial s n ω d r (lineOpt (slope h) (X s n ω) (Y s n ω)/sqrt n)∈D)
    (hh : held h b (trial s n ω d r (lineOpt (slope h) (X s n ω) (Y s n ω)/sqrt n)))
    (ε : ℝ)
    (heq : |edgeContrast s n ω q-edgeModel s n ω q|≤ε)
    (hbq : |bulkSum s n ω q-quad (X s n ω) (Y s n ω) (slope h*(sqrt n*q 3)) (sqrt n*q 3)|≤ε)
    (hep : |edgeContrast s n ω (trial s n ω d r (lineOpt (slope h) (X s n ω) (Y s n ω)/sqrt n))-
      profile s n ω d|≤ε)
    (hbp : |bulkSum s n ω (trial s n ω d r (lineOpt (slope h) (X s n ω) (Y s n ω)/sqrt n))-
      quad (X s n ω) (Y s n ω) (slope h*lineOpt (slope h) (X s n ω) (Y s n ω)) (lineOpt (slope h) (X s n ω) (Y s n ω))|≤ε) :
    profile s n ω d-profile s n ω ((n:ℝ)*q 0)+
      ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))+
      (3/4)*(sqrt n*q 3-lineOpt (slope h) (X s n ω) (Y s n ω))^2≤4*ε := by
  have ho := compare_trial hb s hn ω hf hp hh hx hr hr'
    (trial_density_pos hb s hn ω d hr' hp.2.2.2)
  have hgap := HalfStudentBothHeldRegret.held_profile_gap hb s hn ω (competitive hb s n ω hx hf)
  have hline := line_gap (slope h) (X s n ω) (Y s n ω) (sqrt n*q 3)
    (mul_nonneg (sqrt_nonneg _) hf.1.2.2.2.1)
  linarith [(abs_le.mp heq).2,(abs_le.mp hbq).2,(abs_le.mp hep).1,(abs_le.mp hbp).1,hgap,hline]

end Sample
#print axioms joint_regret
#print axioms line_gap
end Asymptotics.HalfStudentOneHeldRegret
end
