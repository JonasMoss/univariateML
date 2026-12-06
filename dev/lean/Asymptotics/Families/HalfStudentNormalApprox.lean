module
public import Asymptotics.Families.HalfStudentNormalEdgeExpansion
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalApprox
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalRate HalfStudentNormalHeldRate HalfStudentNormalEdgeExpansion
open TwoPieceStudentRegular (V)
noncomputable def quad (X Y U T : ℝ) := U*X+T*Y-U^2/4+U*T-7*T^2/4
section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def X {b : ℝ} (s : IIDSample P (Q b)) := normalizedScore s (fun x ↦ uScore (x/b))
noncomputable def Y {b : ℝ} (s : IIDSample P (Q b)) := normalizedScore s (fun x ↦ tScore (x/b))

theorem bulk_error {b : ℝ} (s : IIDSample P (Q b)) {ε : ℝ} (he : 0<ε) :
    ∃ δ>0, ∀ {n : ℕ},0<n→∀ (ω : Ω) (u t : ℝ),
      |u|<δ → t∈Icc (0:ℝ) δ →
      |empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω-1|≤ε →
      |empiricalMean s (fun x ↦ tCoeff (x/b)) n ω+7/4|≤ε →
      empiricalMean s (fun x ↦ env (x/b)) n ω≤1000 →
      |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b)) -
        quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)| ≤
          1002*ε*(n:ℝ)*(u^2+t^2) := by
  obtain ⟨δ,hδ,_,hrem⟩ := bulk_remainder he
  refine ⟨δ,hδ,fun {n} hn ω u t hu ht hc hd henv ↦ ?_⟩
  have hsum := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
    (f:=fun i ↦ bulkLog u t (s.obs i ω/b)-polynomial u t (s.obs i ω/b))).trans
      (Finset.sum_le_sum fun i _ ↦ hrem u t (s.obs i ω/b) hu ht)
  simp only [Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  have heq : (∑ i∈Finset.range n,env (s.obs i ω/b))=
      (n:ℝ)*empiricalMean s (fun x ↦ env (x/b)) n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul]
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  change |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b))-
      ∑ i∈Finset.range n,polynomial u t (s.obs i ω/b)|≤
      ε*(u^2+t^2)*(∑ i∈Finset.range n,env (s.obs i ω/b)) at hsum
  rw [heq] at hsum
  have hsum' := hsum.trans (mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_left henv (Nat.cast_nonneg n)) (by positivity : 0≤ε*(u^2+t^2)))
  let c := empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω
  let d := empiricalMean s (fun x ↦ tCoeff (x/b)) n ω
  have hpoly : (∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))-
      quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)=
      (n:ℝ)*(u*t*(c-1)+t^2*(d+7/4)) := by
    rw [sum_polynomial s hn,scaled_score_eq s hn ω (fun x ↦ uScore (x/b)),
      scaled_score_eq s hn ω (fun x ↦ tScore (x/b))]
    unfold quad X Y c d
    ring_nf
    rw [sq_sqrt (Nat.cast_nonneg n)]
    simp only [mul_comm b⁻¹]
    ring
  have h1 : |u*t*(c-1)|≤ε*(u^2+t^2)/2 := by
    rw [abs_mul,abs_mul]
    have hh : |u| * |t|≤(u^2+t^2)/2 := by
      nlinarith [sq_nonneg (|u|-|t|),sq_abs u,sq_abs t]
    exact (mul_le_mul_of_nonneg_left hc (by positivity)).trans (by nlinarith [mul_le_mul_of_nonneg_right hh he.le])
  have h2 : |t^2*(d+7/4)|≤ε*t^2 := by
    rw [abs_mul,abs_of_nonneg (sq_nonneg t)]
    simpa [mul_comm] using mul_le_mul_of_nonneg_left hd (sq_nonneg t)
  have h3 : |(∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))-
      quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)|≤
      2*ε*(n:ℝ)*(u^2+t^2) := by
    rw [hpoly,abs_mul,abs_of_nonneg (Nat.cast_nonneg n)]
    have hh := (abs_add_le _ _).trans (add_le_add h1 h2)
    have hh' := mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg (α:=ℝ) n)
    nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (mul_nonneg he.le (sq_nonneg u)),
      mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (mul_nonneg he.le (sq_nonneg t))]
  have H := abs_add_le ((∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b))-
      ∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))
      ((∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))-
      quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t))
  rw [sub_add_sub_cancel] at H
  linarith [H.trans (add_le_add hsum' h3)]
/-- Uniform bulk LAN on every fixed root-n window, derived from
the actual log kernel and empirical moments, not a LAN hypothesis. -/
theorem bulk_window {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {B ε : ℝ}
    (hB : 0<B) (he : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ u t : ℝ, 0≤t ∧ |sqrt n*u| ≤ B ∧ |sqrt n*t| ≤ B ∧
      ε < |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b)) -
        quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)|}) atTop (𝓝 0) := by
  let _ : IsProbabilityMeasure (SgedHalfFaceExperiment.halfLaw 2 (sqrt 2*b)) :=
    SgedHalfFaceExperiment.half_probability (by norm_num) (by positivity)
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (SgedHalfFaceExperiment.halfLaw 2 (sqrt 2*b)))
  let e := ε/(2004*B^2)
  have he' : 0<e := by dsimp [e]; positivity
  obtain ⟨δ,hδ,hδ'⟩ := bulk_error s he'
  obtain ⟨hC,hT⟩ := coeff_means hb
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  have h1 := empirical_near s (f:=fun x ↦ crossCoeff (x/b)) (by unfold crossCoeff; fun_prop) ((i4.sub i2).div_const 2) he'
  have h2 := empirical_near s (f:=fun x ↦ tCoeff (x/b)) (by unfold tCoeff; fun_prop) ((i4.div_const 4).sub (i6.div_const 6)) he'
  have h3 := empirical_near s (f:=fun x ↦ env (x/b)) (by unfold env; fun_prop) (env_integrable hb) (e:=100) (by norm_num)
  rw [hC] at h1
  rw [hT] at h2
  rw [env_mean hb] at h3
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using ((h1.add h2).add h3)) (Eventually.of_forall fun _ ↦ bot_le)
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hs.eventually (eventually_gt_atTop (B/δ))] with n hn hns
  let A := {ω | ¬|empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω-1|<e}
  let C := {ω | ¬|empiricalMean s (fun x ↦ tCoeff (x/b)) n ω-(-7/4)|<e}
  let F := {ω | ¬|empiricalMean s (fun x ↦ env (x/b)) n ω-889|<100}
  have hsub : {ω | ∃ u t : ℝ, 0≤t ∧ |sqrt n*u| ≤ B ∧ |sqrt n*t| ≤ B ∧
      ε < |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b)) -
        quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)|}⊆(A∪C)∪F := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,A,C,F,mem_setOf_eq,not_not] at hbad
    obtain ⟨u,t,ht,hu,hT',hbad'⟩ := hω
    have hsn : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hU : |u|<δ := by
      rw [abs_mul,abs_of_pos hsn] at hu
      by_contra! hh
      have h := mul_le_mul_of_nonneg_left hh hsn.le
      nlinarith [(div_lt_iff₀ hδ).mp hns]
    have hTT : t<δ := by
      rw [abs_of_nonneg (mul_nonneg hsn.le ht)] at hT'
      by_contra! hh
      have h := mul_le_mul_of_nonneg_left hh hsn.le
      nlinarith [(div_lt_iff₀ hδ).mp hns]
    have hE := hδ' hn ω u t hU ⟨ht,hTT.le⟩ hbad.1.1.le
      (by rw [show ∀ x : ℝ,x+7/4=x-(-7/4) by intro x; ring]; exact hbad.1.2.le)
      (by linarith [(abs_lt.mp hbad.2).2])
    have hU2 := pow_le_pow_left₀ (abs_nonneg _) hu 2
    have hT2 := pow_le_pow_left₀ (abs_nonneg _) (show |sqrt n*t|≤B from by simpa [abs_of_nonneg (mul_nonneg hsn.le ht)] using hT') 2
    rw [sq_abs,mul_pow,sq_sqrt (Nat.cast_nonneg n)] at hU2 hT2
    have hbound : (n:ℝ)*(u^2+t^2)≤2*B^2 := by nlinarith
    have hh := mul_le_mul_of_nonneg_left hbound (show 0≤1002*e by positivity)
    have heq : 1002*e*(2*B^2)=ε := by dsimp [e]; field_simp [hB.ne']; ring
    rw [heq] at hh
    exact (not_lt_of_ge (hE.trans (by convert hh using 1 <;> ring))) hbad'
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

noncomputable def markSum {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (D : ℝ) :=
  ∑ i∈Finset.range n,(max (D-(n:ℝ)*s.obs i ω) 0)^2

theorem crossSquare_eq {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω) (q : V) :
    crossSquare s n ω q=markSum s n ω ((n:ℝ)*q 0)/((n:ℝ)*q 1)^2 := by
  unfold crossSquare markSum
  rw [Finset.sum_div]
  apply Finset.sum_congr rfl
  intro i hi
  rw [← mul_sub,show max ((n:ℝ)*(q 0-s.obs i ω)) 0=(n:ℝ)*max (q 0-s.obs i ω) 0 by rw [mul_max_of_nonneg _ _ (Nat.cast_nonneg n),mul_zero],mul_pow,div_pow]
  by_cases ha : q 1=0
  · simp [ha]
  · field_simp [ha,Nat.cast_ne_zero.mpr hn.ne']

theorem edge_error_scaled {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    {n : ℕ} (hn : 0<n) (ω : Ω) {q : V} (hq : q∈D)
    (hd : 0≤q 0) (hr : 0<q 2) (hx : ∀ i,0≤s.obs i ω) :
    let A := (n:ℝ)*q 1
    let D := (n:ℝ)*q 0
    let M := empiricalMean s id n ω
    |edgeContrast s n ω q-
        ((HalfNormalProfileRate.m (sqrt 2*b)/b^2)*D-A/b-crossSquare s n ω q/2)|≤
      (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))+
      q 3*q 0*(∑ i∈Finset.range n,(s.obs i ω/(q 2)^2+(s.obs i ω)^3/(q 2)^4))+
      q 3*(crossSquare s n ω q+crossFourth s n ω q)/2+
      D*|M/(q 2)^2-HalfNormalProfileRate.m (sqrt 2*b)/b^2|+
      A*|(q 2)⁻¹-b⁻¹| := by
  dsimp only
  have h := edge_error s n ω hq hd hr hx
  have hM : (∑ i∈Finset.range n,s.obs i ω)=(n:ℝ)*empiricalMean s id n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq]
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  rw [hM] at h
  have he :
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*((n:ℝ)*empiricalMean s id n ω)-crossSquare s n ω q/2)-
      (HalfNormalProfileRate.m (sqrt 2*b)/b^2*((n:ℝ)*q 0)-(n:ℝ)*q 1/b-crossSquare s n ω q/2)=
      ((n:ℝ)*q 0)*(empiricalMean s id n ω/(q 2)^2-HalfNormalProfileRate.m (sqrt 2*b)/b^2)-
      ((n:ℝ)*q 1)*((q 2)⁻¹-b⁻¹) := by ring
  have hh := abs_sub_le (edgeContrast s n ω q)
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*((n:ℝ)*empiricalMean s id n ω)-crossSquare s n ω q/2)
      (HalfNormalProfileRate.m (sqrt 2*b)/b^2*((n:ℝ)*q 0)-(n:ℝ)*q 1/b-crossSquare s n ω q/2)
  rw [he] at hh
  have hD : 0≤(n:ℝ)*q 0 := by positivity
  have hA : 0≤(n:ℝ)*q 1 := mul_nonneg (Nat.cast_nonneg _) hq.1
  have hbnd := abs_sub_le ((n:ℝ)*q 0*(empiricalMean s id n ω/(q 2)^2-HalfNormalProfileRate.m (sqrt 2*b)/b^2)) 0
    ((n:ℝ)*q 1*((q 2)⁻¹-b⁻¹))
  simp only [sub_zero,zero_sub,abs_neg,abs_mul,abs_of_nonneg hD,abs_of_nonneg hA] at hbnd
  linarith [hh,h,hbnd]

end Sample
#print axioms edge_error_scaled
#print axioms crossSquare_eq
#print axioms bulk_window
#print axioms bulk_error
end Asymptotics.HalfStudentNormalApprox
end
