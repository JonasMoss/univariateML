module
public import Asymptotics.Families.HalfStudentSignedEdge

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentSignedWindow
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalRate HalfStudentNormalHeldRate
open HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentNormalEdgeWindow (radius_eq cube_integrable)
open HalfStudentSignedEdge
open TwoPieceStudentRegular (V)

noncomputable def edgeBound (b B : ℝ) (z : ℝ×ℝ×ℝ×ℝ×ℝ) :=
  let k := z.1
  let u := z.2.1
  let t := z.2.2.1
  let M := z.2.2.2.1
  let M3 := z.2.2.2.2
  let r := b/sqrt (1+u)
  k*(B^2/r^2+B^2/(2*r^2))+t*B*((M+B*k)/r^2+4*(M3+(B*k)^3)/r^4)+t*B+
    B*|M/r^2-peakSlope b|+B*|r⁻¹-b⁻¹|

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
    (hx : ∀ i,0≤s.obs i ω)
    (hD : |(n:ℝ)*q 0|≤B) (hA : (n:ℝ)*q 1≤B)
    (hS : crossSquare s n ω q≤B) (hF : crossFourth s n ω q≤B) :
    |edgeContrast s n ω q-edgeModel s n ω q|≤
      edgeBound b B ((n:ℝ)⁻¹,uCoord b q,q 3,empiricalMean s id n ω,
        empiricalMean s (fun x ↦ x^3) n ω) := by
  have h := signed_edge_error s n ω hq hr hx
  unfold edgeBound
  dsimp only
  rw [radius_eq hb hr]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hD' : (n:ℝ)*|q 0|≤B := by rwa [abs_mul,abs_of_nonneg hn0.le] at hD
  have hA0 : 0≤(n:ℝ)*q 1 := mul_nonneg hn0.le hq.1
  have hT0 := hq.2.2.2.1
  have h1 : (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))≤
      (n:ℝ)⁻¹*(B^2/(q 2)^2+B^2/(2*(q 2)^2)) := by
    have hA2 := pow_le_pow_left₀ hA0 hA 2
    have hD2 := pow_le_pow_left₀ (abs_nonneg _) hD 2
    rw [sq_abs] at hD2
    have hh := add_le_add (div_le_div_of_nonneg_right hA2 (sq_nonneg (q 2)))
      (div_le_div_of_nonneg_right hD2 (show 0≤2*(q 2)^2 by positivity))
    have h := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hn0.le)
    convert h using 1
    rw [mul_pow,mul_pow,div_pow]
    field_simp [hn0.ne',hr.ne']
  let J := B/(n:ℝ)
  have hJ : 0≤J := div_nonneg hB hn0.le
  have hqJ : |q 0|≤J := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hD')
  let M := empiricalMean s id n ω
  let M3 := empiricalMean s (fun x ↦ x^3) n ω
  have hm : 0≤M := by unfold M empiricalMean; exact mul_nonneg (inv_nonneg.mpr hn0.le) (Finset.sum_nonneg fun i _ ↦ hx i)
  have hm3 : 0≤M3 := by unfold M3 empiricalMean; exact mul_nonneg (inv_nonneg.mpr hn0.le) (Finset.sum_nonneg fun i _ ↦ pow_nonneg (hx i) _)
  have hpoint (i : ℕ) :
      (s.obs i ω+|q 0|)/(q 2)^2*(1+((s.obs i ω+|q 0|)/q 2)^2)≤
        (s.obs i ω+J)/(q 2)^2+4*((s.obs i ω)^3+J^3)/(q 2)^4 := by
    have hx' : 0≤s.obs i ω+|q 0| := by positivity [hx i]
    have he := pow_le_pow_left₀ hx' (add_le_add_right hqJ _) 3
    have hcube : (s.obs i ω+J)^3≤4*((s.obs i ω)^3+J^3) := by
      nlinarith [mul_nonneg (add_nonneg (hx i) hJ) (sq_nonneg (s.obs i ω-J))]
    have h1 := div_le_div_of_nonneg_right (add_le_add_right hqJ (s.obs i ω)) (sq_nonneg (q 2))
    have h2 := div_le_div_of_nonneg_right (he.trans hcube) (show 0≤(q 2)^4 by positivity)
    convert add_le_add h1 h2 using 1 <;> ring
  have hsum := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hpoint i)
  have hsum' : (∑ i∈Finset.range n,((s.obs i ω+J)/(q 2)^2+4*((s.obs i ω)^3+J^3)/(q 2)^4))=
      (n:ℝ)*((M+J)/(q 2)^2+4*(M3+J^3)/(q 2)^4) := by
    unfold M M3 empiricalMean
    simp only [smul_eq_mul,id_eq,Finset.sum_add_distrib,← Finset.sum_div,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    field_simp [hn0.ne',hr.ne']
  rw [hsum'] at hsum
  have h2 := mul_le_mul_of_nonneg_left hsum (show 0≤q 3*|q 0| from mul_nonneg hT0 (abs_nonneg _))
  have h2' : q 3*|q 0| *((n:ℝ)*((M+J)/(q 2)^2+4*(M3+J^3)/(q 2)^4))≤
      q 3*B*((M+J)/(q 2)^2+4*(M3+J^3)/(q 2)^4) := by
    have hh := mul_le_mul_of_nonneg_left hD' hT0
    convert mul_le_mul_of_nonneg_right hh (show 0≤(M+J)/(q 2)^2+4*(M3+J^3)/(q 2)^4 by positivity) using 1 <;> ring
  have h3 : q 3*(crossSquare s n ω q+crossFourth s n ω q)/2≤q 3*B := by
    have h := mul_le_mul_of_nonneg_left (add_le_add hS hF) hT0
    linarith
  have hM : (∑ i∈Finset.range n,s.obs i ω)=(n:ℝ)*M := by
    unfold M empiricalMean
    simp only [smul_eq_mul,id_eq]
    field_simp [hn0.ne']
  rw [hM] at h
  have he : (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*((n:ℝ)*M)-crossSquare s n ω q/2)-edgeModel s n ω q=
      ((n:ℝ)*q 0)*(M/(q 2)^2-peakSlope b)-((n:ℝ)*q 1)*((q 2)⁻¹-b⁻¹) := by unfold edgeModel; ring
  have hh := abs_sub_le (edgeContrast s n ω q)
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*((n:ℝ)*M)-crossSquare s n ω q/2) (edgeModel s n ω q)
  rw [he] at hh
  have hbnd := abs_sub_le (((n:ℝ)*q 0)*(M/(q 2)^2-peakSlope b)) 0 (((n:ℝ)*q 1)*((q 2)⁻¹-b⁻¹))
  simp only [sub_zero,zero_sub,abs_neg,abs_mul,abs_of_nonneg hA0] at hbnd
  have h4 := mul_le_mul_of_nonneg_right hD (abs_nonneg (M/(q 2)^2-peakSlope b))
  have h5 := mul_le_mul_of_nonneg_right hA (abs_nonneg ((q 2)⁻¹-b⁻¹))
  change |edgeContrast s n ω q-edgeModel s n ω q|≤
    (n:ℝ)⁻¹*(B^2/(q 2)^2+B^2/(2*(q 2)^2))+q 3*B*((M+B*(n:ℝ)⁻¹)/(q 2)^2+4*(M3+(B*(n:ℝ)⁻¹)^3)/(q 2)^4)+q 3*B+
      B*|M/(q 2)^2-peakSlope b|+B*|(q 2)⁻¹-b⁻¹|
  rw [← div_eq_mul_inv B (n:ℝ)]
  change |edgeContrast s n ω q-edgeModel s n ω q|≤_
  have h2'' := h2.trans h2'
  have hbn : |((n:ℝ)*q 0)*(M/(q 2)^2-peakSlope b)-((n:ℝ)*q 1)*((q 2)⁻¹-b⁻¹)|≤
      |(n:ℝ)*q 0| *|M/(q 2)^2-peakSlope b|+((n:ℝ)*q 1)*|(q 2)⁻¹-b⁻¹| := by
    simpa only [abs_mul] using hbnd
  dsimp [J] at h2''
  linarith only [hh,h,hbn,h1,h2'',h3,h4,h5]

theorem edge_window {b B ε : ℝ} (hb : 0<b) (hB : 0<B) (he : 0<ε)
    (s : IIDSample P (Q b)) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : V, q∈D ∧ 0<q 2 ∧ |(n:ℝ)*q 0|≤B ∧ (n:ℝ)*q 1≤B ∧ crossSquare s n ω q≤B ∧ crossFourth s n ω q≤B ∧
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
  have hsub : {ω | ∃ q : V, q∈D ∧ 0<q 2 ∧ |(n:ℝ)*q 0|≤B ∧ (n:ℝ)*q 1≤B ∧ crossSquare s n ω q≤B ∧ crossFourth s n ω q≤B ∧
      |sqrt n*uCoord b q|≤B ∧ |sqrt n*q 3|≤B ∧
      ε < |edgeContrast s n ω q-edgeModel s n ω q|}⊆(A∪C)∪F := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,A,C,F,mem_setOf_eq,not_not] at hbad
    obtain ⟨q,hq,hr,hD,hA,hS,hF,hU,hT,hbad'⟩ := hω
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
    have h := edgeBound_upper hb hB.le s hn ω hq hr hbad.2 hD hA hS hF
    exact (not_lt_of_ge (h.trans (le_abs_self _ |>.trans H.le))) hbad'
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

end Sample
#print axioms edge_window
#print axioms edgeBound_upper
end Asymptotics.HalfStudentSignedWindow
end
