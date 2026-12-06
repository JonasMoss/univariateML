module
public import Asymptotics.Families.HalfStudentNormalComparison
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalEdgeWindow
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalRate HalfStudentNormalHeldRate HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open TwoPieceStudentRegular (V)
noncomputable def edgeBound (b B : ℝ) (z : ℝ×ℝ×ℝ×ℝ×ℝ) :=
  let k := z.1
  let u := z.2.1
  let t := z.2.2.1
  let M := z.2.2.2.1
  let M3 := z.2.2.2.2
  let r := b/sqrt (1+u)
  k*(B^2/r^2+B^2/(2*r^2))+t*B*(M/r^2+M3/r^4)+t*B+
    B*|M/r^2-peakSlope b|+B*|r⁻¹-b⁻¹|

theorem radius_eq {b : ℝ} (hb : 0<b) {q : V} (hr : 0<q 2) :
    b/sqrt (1+uCoord b q)=q 2 := by
  unfold uCoord
  rw [show 1+(b^2/(q 2)^2-1)=b^2/(q 2)^2 by ring,← div_pow,sqrt_sq (div_nonneg hb.le hr.le)]
  field_simp [hb.ne',hr.ne']

theorem edgeBound_cont {b B M3 : ℝ} (hb : 0<b) :
    ContinuousAt (edgeBound b B) (0,0,0,HalfNormalProfileRate.m (sqrt 2*b),M3) := by
  unfold edgeBound
  fun_prop (disch := norm_num [hb.ne'])

theorem edgeBound_zero {b B M3 : ℝ} (hb : 0<b) :
    edgeBound b B (0,0,0,HalfNormalProfileRate.m (sqrt 2*b),M3)=0 := by
  simp [edgeBound,peakSlope,hb.ne']

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem edgeBound_upper {b B : ℝ} (hb : 0<b) (hB : 0≤B) (s : IIDSample P (Q b))
    {n : ℕ} (hn : 0<n) (ω : Ω) {q : V} (hq : q∈D) (hr : 0<q 2)
    (hx : ∀ i,0≤s.obs i ω) (hd : 0≤q 0)
    (hD : (n:ℝ)*q 0≤B) (hA : (n:ℝ)*q 1≤B)
    (hS : crossSquare s n ω q≤B) (hF : crossFourth s n ω q≤B) :
    |edgeContrast s n ω q-edgeModel s n ω q|≤
      edgeBound b B ((n:ℝ)⁻¹,uCoord b q,q 3,empiricalMean s id n ω,
        empiricalMean s (fun x ↦ x^3) n ω) := by
  have h := edge_error_scaled hb s hn ω hq hd hr hx
  change |edgeContrast s n ω q-edgeModel s n ω q|≤_ at h
  unfold edgeBound
  dsimp only
  rw [radius_eq hb hr]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hD0 : 0≤(n:ℝ)*q 0 := by positivity
  have hA0 : 0≤(n:ℝ)*q 1 := mul_nonneg hn0.le hq.1
  have hT0 := hq.2.2.2.1
  have h1 : (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))≤
      (n:ℝ)⁻¹*(B^2/(q 2)^2+B^2/(2*(q 2)^2)) := by
    have hA2 := pow_le_pow_left₀ hA0 hA 2
    have hD2 := pow_le_pow_left₀ hD0 hD 2
    have hh := add_le_add (div_le_div_of_nonneg_right hA2 (sq_nonneg (q 2)))
      (div_le_div_of_nonneg_right hD2 (show 0≤2*(q 2)^2 by positivity))
    have h := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hn0.le)
    convert h using 1
    rw [mul_pow,mul_pow,div_pow]
    field_simp [hn0.ne',hr.ne']
  have hm : 0≤empiricalMean s id n ω := by
    unfold empiricalMean
    exact mul_nonneg (inv_nonneg.mpr hn0.le) (Finset.sum_nonneg fun i _ ↦ hx i)
  have hm3 : 0≤empiricalMean s (fun x ↦ x^3) n ω := by
    unfold empiricalMean
    exact mul_nonneg (inv_nonneg.mpr hn0.le) (Finset.sum_nonneg fun i _ ↦ pow_nonneg (hx i) _)
  have h2 : q 3*q 0*(∑ i∈Finset.range n,(s.obs i ω/(q 2)^2+(s.obs i ω)^3/(q 2)^4))≤
      q 3*B*(empiricalMean s id n ω/(q 2)^2+
        empiricalMean s (fun x ↦ x^3) n ω/(q 2)^4) := by
    have h := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hD hT0)
      (show 0≤empiricalMean s id n ω/(q 2)^2+empiricalMean s (fun x ↦ x^3) n ω/(q 2)^4 by positivity)
    convert h using 1
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq,Finset.sum_add_distrib,← Finset.sum_div]
    field_simp [hn0.ne',hr.ne']
  have h3 : q 3*(crossSquare s n ω q+crossFourth s n ω q)/2≤q 3*B := by
    have h := mul_le_mul_of_nonneg_left (add_le_add hS hF) hT0
    linarith
  have h4 := mul_le_mul_of_nonneg_right hD (abs_nonneg (empiricalMean s id n ω/(q 2)^2-peakSlope b))
  have h5 := mul_le_mul_of_nonneg_right hA (abs_nonneg ((q 2)⁻¹-b⁻¹))
  unfold peakSlope at h4 ⊢
  exact h.trans (by linarith [h1,h2,h3,h4,h5])

theorem cube_integrable {b : ℝ} (hb : 0<b) : Integrable (fun x ↦ x^3) (Q b) := by
  let B := sqrt 2*b
  have hB : 0<B := by positivity
  have h := (HalfFaceGedBulk.power_integrable (v:=2) (k:=3) (by norm_num) hB (by norm_num)).const_mul (B^3)
  have he : ∀ x : ℝ,(x/B)^(3:ℝ)=(x/B)^3 := fun x ↦ by norm_cast
  simp_rw [he] at h
  convert h using 1
  funext x
  field_simp [hB.ne']
  rfl

/-- Uniform normal edge approximation even at disappearing widths:
only the sums of crossing ratios are bounded, rather than imposing
a positive lower bound on the discarded width. -/
theorem edge_window {b B ε : ℝ} (hb : 0<b) (hB : 0<B) (he : 0<ε)
    (s : IIDSample P (Q b)) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : V, q∈D ∧ 0<q 2 ∧ 0≤q 0 ∧
      (n:ℝ)*q 0≤B ∧ (n:ℝ)*q 1≤B ∧ crossSquare s n ω q≤B ∧ crossFourth s n ω q≤B ∧
      |sqrt n*uCoord b q|≤B ∧ |sqrt n*q 3|≤B ∧
      ε < |edgeContrast s n ω q-edgeModel s n ω q|}) atTop (𝓝 0) := by
  let c := ∫ x,x^3 ∂Q b
  let M := HalfNormalProfileRate.m (sqrt 2*b)
  let _ : IsProbabilityMeasure (SgedHalfFaceExperiment.halfLaw 2 (sqrt 2*b)) :=
    SgedHalfFaceExperiment.half_probability (by norm_num) (by positivity)
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (SgedHalfFaceExperiment.halfLaw 2 (sqrt 2*b)))
  obtain ⟨δ,hδ,hδ'⟩ := Metric.continuousAt_iff.mp (edgeBound_cont (B:=B) (M3:=c) hb) ε he
  have h1 := empirical_near s (f:=id) measurable_id (HalfNormalProfileRate.x_integrable (show 0<sqrt 2*b by positivity)) hδ
  have h2 := empirical_near s (f:=fun x ↦ x^3) (by fun_prop) (cube_integrable hb) hδ
  rw [show (∫ x,id x ∂Q b)=M from HalfNormalProfileRate.moment_one (show 0<sqrt 2*b by positivity)] at h1
  have h0 : P {ω | ¬ ∀ i,0≤s.obs i ω}=0 := ae_iff.mp ((positive_sample s).mono fun ω h i ↦ (h i).le)
  have hlim := (h1.add h2).add (tendsto_const_nhds (x:=P {ω | ¬ ∀ i,0≤s.obs i ω}))
  have hlim' : Tendsto (fun n : ℕ ↦ P {ω | ¬|empiricalMean s id n ω-M|<δ}+P {ω | ¬|empiricalMean s (fun x ↦ x^3) n ω-c|<δ}+P {ω | ¬∀ i,0≤s.obs i ω}) atTop (𝓝 0) := by
    simpa only [h0,add_zero] using hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hlim') (Eventually.of_forall fun _ ↦ bot_le)
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hk : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hs.eventually (eventually_gt_atTop (B/δ)),
    hk.eventually (Iio_mem_nhds hδ)] with n hn hns hnk
  let A := {ω | ¬|empiricalMean s id n ω-M|<δ}
  let C := {ω | ¬|empiricalMean s (fun x ↦ x^3) n ω-c|<δ}
  let F := {ω | ¬ ∀ i,0≤s.obs i ω}
  have hsub : {ω | ∃ q : V, q∈D ∧ 0<q 2 ∧ 0≤q 0 ∧
      (n:ℝ)*q 0≤B ∧ (n:ℝ)*q 1≤B ∧ crossSquare s n ω q≤B ∧ crossFourth s n ω q≤B ∧
      |sqrt n*uCoord b q|≤B ∧ |sqrt n*q 3|≤B ∧
      ε < |edgeContrast s n ω q-edgeModel s n ω q|}⊆(A∪C)∪F := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,A,C,F,mem_setOf_eq,not_not] at hbad
    obtain ⟨q,hq,hr,hd,hD,hA,hS,hF,hU,hT,hbad'⟩ := hω
    have hsn : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hsmall (v : ℝ) (hv : |sqrt n*v|≤B) : |v|<δ := by
      rw [abs_mul,abs_of_pos hsn] at hv
      by_contra! hh
      have h := mul_le_mul_of_nonneg_left hh hsn.le
      nlinarith [(div_lt_iff₀ hδ).mp hns]
    have hdist : dist ((n:ℝ)⁻¹,uCoord b q,q 3,empiricalMean s id n ω,empiricalMean s (fun x ↦ x^3) n ω)
        (0,0,0,M,c) < δ := by
      simp only [Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero]
      exact ⟨by rw [abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg (α:=ℝ) n))]; exact hnk,
        hsmall _ hU,hsmall _ hT,hbad.1.1,hbad.1.2⟩
    have H := hδ' hdist
    rw [edgeBound_zero hb,Real.dist_eq,sub_zero] at H
    have h := edgeBound_upper hb hB.le s hn ω hq hr hbad.2 hd hD hA hS hF
    exact (not_lt_of_ge (h.trans (le_abs_self _ |>.trans H.le))) hbad'
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

end Sample
#print axioms edge_window
#print axioms edgeBound_upper
end Asymptotics.HalfStudentNormalEdgeWindow
end
