module

public import Asymptotics.Families.ParetoClanEdgeScore
public import Asymptotics.Inference.LocalWilks
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal NNReal
namespace Asymptotics.ParetoClanCriticalQuadratic
open ParetoClanEdgeScore
local notation "V" => GB2.Parameter

theorem reciprocal_square_shift {d u δ : ℝ} (hd : 0<d) (hδ : 0≤δ)
    (hδ2 : δ≤1/2) (hu : |u|≤δ*d) :
    |(d+u)⁻¹^2-d⁻¹^2|≤6*δ*d⁻¹^2 := by
  have hd' : 0<d+u := by nlinarith [neg_abs_le u,mul_le_mul_of_nonneg_right hδ2 hd.le]
  have hlow : d/2≤d+u := by nlinarith [neg_abs_le u,mul_le_mul_of_nonneg_right hδ2 hd.le]
  have hle : (d+u)⁻¹≤2*d⁻¹ := by
    have h := inv_anti₀ (show 0<d/2 by positivity) hlow
    rwa [inv_div,div_eq_mul_inv] at h
  have hdiff : |(d+u)⁻¹-d⁻¹|≤2*δ*d⁻¹ := by
    have he : (d+u)⁻¹-d⁻¹= -(u/(d+u))*d⁻¹ := by field_simp [hd.ne',hd'.ne']; ring
    rw [he,abs_mul,abs_neg,abs_div,abs_of_pos hd',abs_of_pos (inv_pos.mpr hd)]
    apply mul_le_mul_of_nonneg_right _ (inv_nonneg.mpr hd.le)
    exact (div_le_iff₀ hd').mpr (hu.trans (by nlinarith [mul_le_mul_of_nonneg_left hlow hδ]))
  have he : (d+u)⁻¹^2-d⁻¹^2=((d+u)⁻¹-d⁻¹)*((d+u)⁻¹+d⁻¹) := by ring
  rw [he,abs_mul,abs_of_nonneg (add_nonneg (inv_nonneg.mpr hd'.le) (inv_nonneg.mpr hd.le))]
  calc
    _ ≤ (2*δ*d⁻¹)*(3*d⁻¹) := mul_le_mul hdiff (by linarith) (by positivity) (by positivity)
    _ = _ := by ring

/-- Scaled critical endpoint curvature is uniformly close to the
negative inverse-square sum on a cleared window. -/
theorem critical_hessian_bound {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    {n : ℕ} (d : Fin n → ℝ) {u δ : ℝ} (hδ : 0≤δ) (hδ2 : δ≤1/2)
    (hd : ∀ i,0<d i) (hu : ∀ i,|u|≤δ*d i) :
    |deriv (fun t ↦ ∑ i,outwardScore p (d i+t)) u + ∑ i,(d i)⁻¹^2|≤
      6*δ*(∑ i,(d i)⁻¹^2)+shiftBound p*(∑ i,(d i)^(edgePower p-2)) := by
  have hhalf (i : Fin n) : |u|≤d i/2 :=
    (hu i).trans (by nlinarith [mul_le_mul_of_nonneg_right hδ2 (hd i).le])
  have hgap (i : Fin n) : 0<d i+u := by linarith [hd i,hhalf i,neg_abs_le u]
  have hder := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
    (fun i _ ↦ (outwardScore_hasDeriv (p:=p) (hgap i)).comp u ((hasDerivAt_id u).const_add (d i)))
  have he : deriv (fun t ↦ ∑ i,outwardScore p (d i+t)) u =
      ∑ i, (-(p 0*p 1-1)*(d i+u)⁻¹^2-residualDerivative p (d i+u)) := by
    simpa only [Function.comp_def,id_eq,mul_one] using hder.deriv
  rw [he,ha]
  simp only [show (2:ℝ)-1=1 by norm_num,neg_mul,one_mul]
  rw [← Finset.sum_add_distrib]
  calc
    _ ≤ ∑ i, |-(d i+u)⁻¹^2-residualDerivative p (d i+u)+(d i)⁻¹^2| :=
      Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ i, (6*δ*(d i)⁻¹^2+shiftBound p*(d i)^(edgePower p-2)) := by
      apply Finset.sum_le_sum
      intro i _
      rw [show -(d i+u)⁻¹^2-residualDerivative p (d i+u)+(d i)⁻¹^2 =
        -((d i+u)⁻¹^2-(d i)⁻¹^2)-residualDerivative p (d i+u) by ring]
      exact (abs_sub _ _).trans (add_le_add (by rw [abs_neg]; exact reciprocal_square_shift (hd i) hδ hδ2 (hu i))
        (derivative_shift_bound hp (hd i) (hhalf i)))
    _ = _ := by rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum]

theorem uniform_critical_hessian {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∃ u : ℝ, |u|≤M/Endpoint.criticalRate n ∧
      ε≤|deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u /
        (Endpoint.criticalRate n)^2 + ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2|})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  let r := Endpoint.criticalRate
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hd : Edge.EdgeDensity (distanceLaw p) c 2
      (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) := by
    have h := ParetoClanEdge.edge_density (q:=p 2) hp.2.2.2 hp.1 hp.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hc := he.coefficient_pos
  let g (d : ℝ) := d^(edgePower p-2)
  have hg : Measurable g := by unfold g; fun_prop
  have hi : Integrable g (distanceLaw p) :=
    derivative_majorant_integrable hp (by rw [ha]; linarith [(edgePower_pos hp).1])
  let B (n : ℕ) (w : Ω) := shiftBound p*((n:ℝ)/(r n)^2)*empiricalMean sample g n w
  let A (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,(sample.obs i w)⁻¹^2)/(r n)^2
  have hB : TendstoInMeasure P B atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have hm (i : ℕ) : AEMeasurable (fun w ↦ g (sample.obs i w)) P :=
        hg.comp_aemeasurable (sample.law i).aemeasurable
      exact (((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).const_mul _).const_mul _).aestronglyMeasurable
    · filter_upwards [sample.empiricalMean_tendsto_ae hg hi] with w hw
      have h := (NSBetaEdge.critical_negligible.const_mul (shiftBound p)).mul hw
      simpa only [B,mul_zero,zero_mul] using h
  have hA : TendstoInMeasure P A atTop (fun _ ↦ c) := Edge.Gaussian.critical_square_lln he hd sample
  let δ := min (1/2:ℝ) (ε/(24*(c+ε)))
  have hδ : 0<δ := lt_min (by norm_num) (by positivity)
  have hδ2 : δ≤1/2 := min_le_left _ _
  have hδbound : 6*δ*(c+ε)≤ε/4 := by
    have hh := (le_div_iff₀ (show 0<24*(c+ε) by positivity)).mp
      (min_le_right (1/2:ℝ) (ε/(24*(c+ε))))
    dsimp [δ] at *
    nlinarith
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hB (ε/4) (by positivity))
  have hF := (tendstoInMeasure_iff_measureReal_norm.mp hA (ε/4) (by positivity))
  have hG := Edge.Gaussian.critical_clearance he sample (M/δ) (div_pos hM hδ)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hE.add hF).add hG)
    (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),eventually_gt_atTop (0:ℕ)] with n hn hn0
  let E := {w | ε/4≤‖B n w-0‖}
  let F := {w | ε/4≤‖A n w-c‖}
  let G := {w | ∃ i : Fin n, sample.obs i w≤(M/δ)/r n}
  have hsub : {w | ∃ u : ℝ, |u|≤M/r n ∧
      ε≤|deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u /
        (r n)^2+c|}⊆(E∪F)∪G := by
    rintro w ⟨u,hu,herr⟩
    by_contra hb
    have hE' : |B n w|<ε/4 := by
      apply lt_of_not_ge
      intro h
      exact hb (Or.inl (Or.inl (by change ε/4≤‖B n w-0‖; simpa only [sub_zero,Real.norm_eq_abs] using h)))
    have hF' : |A n w-c|<ε/4 := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inr (by
      change ε/4≤‖A n w-c‖; simpa only [Real.norm_eq_abs] using h)))
    have hD (i : Fin n) : (M/δ)/r n<sample.obs i w :=
      lt_of_not_ge fun h ↦ hb (Or.inr ⟨i,h⟩)
    have hpos (i : Fin n) : 0<sample.obs i w := (div_pos (div_pos hM hδ) hn).trans (hD i)
    have hshift (i : Fin n) : |u|≤δ*sample.obs i w := by
      have h := mul_lt_mul_of_pos_left (hD i) hδ
      have heq : δ*((M/δ)/r n)=M/r n := by field_simp [hδ.ne',hn.ne']
      rw [heq] at h
      exact hu.trans h.le
    have H := critical_hessian_bound hp ha (fun i : Fin n ↦ sample.obs i w) hδ.le hδ2 hpos hshift
    have hB' : B n w=shiftBound p*(∑ i : Fin n,g (sample.obs i w))/(r n)^2 := by
      unfold B empiricalMean
      simp only [smul_eq_mul]
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ g (sample.obs i w))]
      field_simp [hn.ne',Nat.cast_ne_zero.mpr hn0.ne']
    have hA' : A n w=(∑ i : Fin n,(sample.obs i w)⁻¹^2)/(r n)^2 := by
      unfold A
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sample.obs i w)⁻¹^2)]
    have H' := div_le_div_of_nonneg_right H (sq_nonneg (r n))

    have H'' : |deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u/(r n)^2+A n w|≤
        6*δ*A n w+B n w := by
      rw [hB',hA']
      rw [← add_div,abs_div,abs_of_pos (sq_pos_of_pos hn)]
      unfold g
      convert H' using 1 <;> ring
    have hAb : A n w≤c+ε := by linarith [(abs_lt.mp hF').2]
    have hδA := (mul_le_mul_of_nonneg_left hAb (by positivity : 0≤6*δ)).trans hδbound
    have htriangle := abs_add_le (deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u/(r n)^2+A n w)
      (c-A n w)
    rw [show deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u/(r n)^2+A n w+
      (c-A n w)=deriv (fun t ↦ ∑ i : Fin n,outwardScore p (sample.obs i w+t)) u/(r n)^2+c by ring,
      abs_sub_comm c (A n w)] at htriangle
    linarith [le_abs_self (B n w)]
  exact (measureReal_mono (μ:=P) hsub).trans
    ((measureReal_union_le _ _).trans (add_le_add_left (measureReal_union_le _ _) _))


theorem critical_quadratic_bound {p : V} {n : ℕ} (d : Fin n → ℝ)
    {r v c ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hgap : ∀ i, |v|/r<d i)
    (hH : ∀ u, |u|≤|v|/r →
      |deriv (fun t ↦ ∑ i,outwardScore p (d i+t)) u/r^2+c|≤ε) :
    |localLogLikelihood p d (v/r)-localLogLikelihood p d 0-
      v*((∑ i,outwardScore p (d i))/r)+c*v^2/2|≤ε*v^2 := by
  let u := v/r
  let S (t : ℝ) := ∑ i,outwardScore p (d i+t)
  let L := localLogLikelihood p d
  let F (t : ℝ) := L (t*u)-t*u*S 0
  let G (t : ℝ) := u*(S (t*u)-S 0)
  let H (t : ℝ) := u^2*deriv S (t*u)
  have hpos (t : ℝ) (ht : t∈Icc (0:ℝ) 1) (i : Fin n) : 0<d i+t*u := by
    have hab : |t*u|≤|v|/r := by
      rw [abs_mul,abs_of_nonneg ht.1]
      have h := mul_le_of_le_one_left (abs_nonneg u) ht.2
      simpa [u,abs_div,abs_of_pos hr] using h
    linarith [hgap i,neg_abs_le (t*u)]
  have hF (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt F (G t) t := by
    have h := (localLogLikelihood_deriv p d (hpos t ht)).comp t ((hasDerivAt_id t).mul_const u)
    have hh := h.sub (((hasDerivAt_id t).mul_const u).mul_const (S 0))
    convert hh using 1
    · rfl
    · unfold G S
      simp [id_eq]
      ring
  have hG (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt G (H t) t := by
    have hD : DifferentiableAt ℝ S (t*u) := by
      exact (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦
        (outwardScore_hasDeriv (p:=p) (hpos t ht i)).comp (t*u)
        ((hasDerivAt_id (t*u)).const_add (d i)))).differentiableAt
    have h := ((hD.hasDerivAt.comp t ((hasDerivAt_id t).mul_const u)).sub_const (S 0)).const_mul u
    convert h using 1
    · rfl
    · unfold H
      simp
      ring
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : ‖H t+c*v^2‖≤ε*v^2 := by
    have hab : |t*u|≤|v|/r := by
      rw [abs_mul,abs_of_nonneg ht.1]
      have h := mul_le_of_le_one_left (abs_nonneg u) ht.2
      simpa [u,abs_div,abs_of_pos hr] using h
    have he : H t+c*v^2=v^2*(deriv S (t*u)/r^2+c) := by
      unfold H u
      ring
    rw [Real.norm_eq_abs,he,abs_mul,abs_of_nonneg (sq_nonneg v)]
    exact (mul_le_mul_of_nonneg_left (hH (t*u) hab) (sq_nonneg v)).trans_eq (mul_comm _ _)
  have hh := quadratic_error_of_second_derivative hF hG hb (mul_nonneg hε (sq_nonneg v))
    (show G 0=0 by simp [G])
  simp only [F,zero_mul,one_mul,sub_zero,Real.norm_eq_abs,L,u,S,add_zero] at hh
  convert hh using 1 <;> ring


theorem uniform_critical_quadratic {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (s : IIDSample P (distanceLaw p)) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∃ v : ℝ, |v|≤M ∧
      ε≤|localLogLikelihood p (fun i : Fin n ↦ s.obs i w) (v/Endpoint.criticalRate n)-
        localLogLikelihood p (fun i : Fin n ↦ s.obs i w) 0-
        v*((∑ i : Fin n,outwardScore p (s.obs i w))/Endpoint.criticalRate n)+
        (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)*v^2/2|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  let r := Endpoint.criticalRate
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  let δ := ε/(2*M^2)
  have hδ : 0<δ := div_pos hε (by positivity)
  have hH := uniform_critical_hessian hp ha s M δ hM hδ
  have hG := Edge.Gaussian.critical_clearance he s M hM
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hH.add hG) (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
  refine (measureReal_mono (μ:=P) (s₂:=
    {w | ∃ u : ℝ, |u|≤M/r n ∧ δ≤|deriv (fun t ↦ ∑ i : Fin n,outwardScore p (s.obs i w+t)) u/
      (r n)^2+c|} ∪ {w | ∃ i : Fin n,s.obs i w≤M/r n}) (h₂:=measure_ne_top _ _) ?_).trans (measureReal_union_le _ _)
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  have hgap (i : Fin n) : |v|/r n<s.obs i w :=
    (div_le_div_of_nonneg_right hv hn.le).trans_lt
      (lt_of_not_ge fun h ↦ hbad (Or.inr ⟨i,h⟩))
  have hH' (u : ℝ) (hu : |u|≤|v|/r n) :
      |deriv (fun t ↦ ∑ i : Fin n,outwardScore p (s.obs i w+t)) u/(r n)^2+c|≤δ :=
    (lt_of_not_ge fun h ↦ hbad (Or.inl ⟨u,hu.trans (div_le_div_of_nonneg_right hv hn.le),h⟩)).le
  have H := critical_quadratic_bound (p:=p) (fun i : Fin n ↦ s.obs i w)
    hn hδ.le hgap hH'
  have hv2 : v^2≤M^2 := by nlinarith [sq_abs v,abs_nonneg v]
  have h := H.trans (mul_le_mul_of_nonneg_left hv2 hδ.le)
  have hEq : δ*M^2=ε/2 := by unfold δ; field_simp [hM.ne']
  rw [hEq] at h
  linarith

end Asymptotics.ParetoClanCriticalQuadratic
