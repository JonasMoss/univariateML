module

public import Asymptotics.Families.ParetoClanMixed
public import Asymptotics.Families.ParetoClanFractionalResidual
import all Asymptotics.Edge.General

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.ParetoClanFractionalClearance
open ParetoClanEdgeScore ParetoClanFractionalScore ParetoClanFractionalFit
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem poisson_crossing_lower_tight {a : ℝ} (v : ℝ) (η : ℝ) (hη : 0<η) :
    ∃ K>0, 1-η<(Endpoint.poissonLaw a).real (Endpoint.poissonThresholdCrossing a v (-K)) := by
  let := Endpoint.poissonLaw_probability a
  let E (k : ℕ) := Endpoint.poissonThresholdCrossing a v (-(k:ℝ))
  have hm : Monotone E := by
    intro k l hkl w hw
    rcases hw with h|h
    · exact Or.inl h
    · exact Or.inr ((neg_le_neg (Nat.cast_le.mpr hkl)).trans_lt h)
  have hU : (⋃ k,E k)=univ := by
    ext w
    simp only [mem_iUnion,mem_univ,iff_true]
    obtain ⟨k,hk⟩ := exists_nat_gt (-Endpoint.poissonScoreLimit a w v)
    exact ⟨k,Or.inr (by linarith)⟩
  have hh := tendsto_measure_iUnion_atTop (μ:=Endpoint.poissonLaw a) hm
  rw [hU,measure_univ] at hh
  have hreal := (ENNReal.tendsto_toReal (by simp : (1:ℝ≥0∞)≠∞)).comp hh
  have hreal' : Tendsto (fun k ↦ (Endpoint.poissonLaw a).real (E k)) atTop (𝓝 1) := by
    simpa only [measureReal_def,Function.comp_def,ENNReal.toReal_one] using hreal
  obtain ⟨k,hk,hk'⟩ := ((eventually_gt_atTop (0:ℕ)).and
    (hreal'.eventually (Ioi_mem_nhds (show 1-η<1 by linarith)))).exists
  exact ⟨k,Nat.cast_pos.mpr hk,hk'⟩

theorem score_lower_tight {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) (s : IIDSample P (distanceLaw p)) (v η : ℝ) (hv : 0<v) (hη : 0<η) :
    ∃ K>0, ∀ᶠ n : ℕ in atTop, P.real {w | localScore s n v w≤ -K}<η := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  obtain ⟨C,hC,hprob⟩ := poisson_crossing_lower_tight (a:=exponent p) v (η/4) (by positivity)
  let K := C+1
  have hK : 0<K := by dsimp [K]; linarith
  let r := rate p
  let E (n : ℕ) := {w | ¬Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∨
      -C<Edge.score (distanceLaw p) (exponent p) (r n) n (fun i ↦ s.obs i w) v}
  let B (n : ℕ) := {w | Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∧
      1≤|localScore s n v w-Edge.score (distanceLaw p) (exponent p) (r n) n
        (fun i ↦ s.obs i w) v|}
  have hE := Edge.fractional_crossing (edge_law hp) (edge_density hp) ha ha2 s v (-C)
  have hB := ParetoClanFractionalResidual.actualScore_error_all hp ha ha2 s v 1 one_pos
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr (edge_law hp).distance_pos
  refine ⟨K,hK,?_⟩
  filter_upwards [hE.eventually (Ioi_mem_nhds hprob),hB.eventually
    (Iio_mem_nhds (show 0<η/2 by positivity)),eventually_gt_atTop (0:ℕ)] with n hnE hnB hn
  have hr := Edge.scale_pos (edge_law hp) hn
  have hsub : {w | localScore s n v w≤ -K} ≤ᵐ[P] (E n)ᶜ∪B n := by
    filter_upwards [hpos] with w hw hscore
    by_cases hb : w∈B n
    · exact Or.inr hb
    · left
      intro he
      have hfeas : Edge.feasible (r n) n (fun i ↦ s.obs i w) v :=
        fun i _ ↦ add_pos (mul_pos hr (hw i)) hv
      have hraw : -C<Edge.score (distanceLaw p) (exponent p) (r n) n (fun i ↦ s.obs i w) v :=
        he.resolve_left (not_not_intro hfeas)
      have herror : |localScore s n v w-Edge.score (distanceLaw p) (exponent p) (r n) n
        (fun i ↦ s.obs i w) v|<1 :=
        lt_of_not_ge fun h ↦ hb ⟨hfeas,h⟩
      change localScore s n v w≤ -K at hscore
      dsimp [K] at hscore
      linarith [(abs_lt.mp herror).1]
  have hm : NullMeasurableSet (E n) P :=
    SupportMixed.crossing_nullMeasurable s _ n v (SupportMixed.raw_score_aemeasurable s _ _ n v) _
  have hEc : P.real ((E n)ᶜ)=1-P.real (E n) := by
    rw [measureReal_compl₀ hm]
    simp
  have H := (ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hsub)).trans (measureReal_union_le _ _)
  rw [hEc] at H
  change P.real {w | localScore s n v w≤ -K}≤1-P.real (E n)+P.real (B n) at H
  change 1-η/4<P.real (E n) at hnE
  change P.real (B n)<η/2 at hnB
  linarith


theorem score_derivative_upper {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {u : ℝ} (hgap : ∀ i,0<d i+u) :
    deriv (fun t ↦ ∑ i,outwardScore p (d i+t)) u ≤
      -(exponent p-1)/2*(d j+u)⁻¹^2+(n:ℝ)*curvatureBound p := by
  have hd := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦
    (outwardScore_hasDeriv (p:=p) (hgap i)).comp u ((hasDerivAt_id u).const_add (d i)))
  have he : deriv (fun t ↦ ∑ i,outwardScore p (d i+t)) u =
      ∑ i, (-(exponent p-1)*(d i+u)⁻¹^2-residualDerivative p (d i+u)) := by
    simpa only [Function.comp_def,id_eq,mul_one,exponent] using hd.deriv
  rw [he]
  have hb (i : Fin n) : -(exponent p-1)*(d i+u)⁻¹^2-residualDerivative p (d i+u)≤
      -(exponent p-1)/2*(d i+u)⁻¹^2+curvatureBound p := by
    have hh := (neg_le_abs _).trans (residualDerivative_split hp ha (hgap i))
    linarith
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hb i)
  simp only [Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul] at H
  have hj : (d j+u)⁻¹^2≤∑ i : Fin n,(d i+u)⁻¹^2 :=
    Finset.single_le_sum (f:=fun i : Fin n ↦ (d i+u)⁻¹^2) (fun _ _ ↦ sq_nonneg _) (Finset.mem_univ j)
  have h := mul_le_mul_of_nonpos_left hj (show -(exponent p-1)/2≤0 by linarith)
  linarith

/-- An individual near-contact observation forces the score to fall
rapidly when moving outwards. This supplies a clearance estimate
without a joint point-process theorem for the first two order statistics. -/
theorem score_drop_from_contact {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {t u : ℝ} (htu : t≤u)
    (hgap : ∀ i,0<d i+t) :
    (∑ i,outwardScore p (d i+u))-(∑ i,outwardScore p (d i+t)) ≤
      (exponent p-1)/2*((d j+u)⁻¹-(d j+t)⁻¹)+(n:ℝ)*curvatureBound p*(u-t) := by
  let S (v : ℝ) := ∑ i,outwardScore p (d i+v)
  let a := (exponent p-1)/2
  let b := (n:ℝ)*curvatureBound p
  let F (v : ℝ) := S v-a*(d j+v)⁻¹-b*v
  have hD (v : ℝ) (hv : v∈Icc t u) : HasDerivAt F
      (deriv S v+a*(d j+v)⁻¹^2-b) v := by
    have hg (i : Fin n) : 0<d i+v := by linarith [hgap i,hv.1]
    have hS : DifferentiableAt ℝ S v := (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦
      (outwardScore_hasDeriv (p:=p) (hg i)).comp v ((hasDerivAt_id v).const_add (d i)))).differentiableAt
    have hh := (hS.hasDerivAt.sub ((((hasDerivAt_id v).const_add (d j)).inv
      (hg j).ne').const_mul a)).sub ((hasDerivAt_id v).const_mul b)
    convert hh using 1
    · rfl
    · simp only [id_eq,one_div,div_eq_mul_inv,mul_one,neg_mul,inv_pow]
      ring
  have H : AntitoneOn F (Icc t u) := antitoneOn_of_deriv_nonpos (convex_Icc _ _)
    (fun v hv ↦ (hD v hv).continuousAt.continuousWithinAt)
    (fun v hv ↦ (hD v (interior_subset hv)).differentiableAt.differentiableWithinAt) (fun v hv ↦ by
      have hv' : v∈Icc t u := interior_subset hv
      rw [(hD v hv').deriv]
      have hh := score_derivative_upper hp ha d j (u:=v) (fun i ↦ by linarith [hgap i,hv'.1])
      unfold a b S
      linarith)
  have hh := H ⟨le_rfl,htu⟩ ⟨htu,le_rfl⟩ htu
  unfold F a b S at hh
  linarith


/-- The scaled clearance of the held endpoint root from the sample
minimum is bounded away from zero in probability. -/
theorem fit_clearance {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) (s : IIDSample P (distanceLaw p)) (η : ℝ) (hη : 0<η) :
    ∃ δ>0, ∀ᶠ n : ℕ in atTop,
      P.real {w | ∃ i : Fin n,rate p n*(s.obs i w+fit hp ha s n w)≤δ}<η := by
  let r := rate p
  let a := (exponent p-1)/2
  have ha' : 0<a := by dsimp [a]; linarith
  let := Endpoint.poissonLaw_probability (exponent p)
  have hfit := fractional_fit_limit hp ha ha2 s
  have htight := boundedInProbability_of_limit hfit
  obtain ⟨R,hR,hRlim⟩ := htight (ENNReal.ofReal (η/4)) (by positivity)
  have hRlim' : ∀ᶠ n : ℕ in atTop, P.real {w | R < |r n*fit hp ha s n w|}<η/4 := by
    filter_upwards [hRlim] with n hn
    have h := (ENNReal.toReal_lt_toReal (measure_ne_top P _) ENNReal.ofReal_ne_top).mpr hn
    simpa [measureReal_def,r,Real.norm_eq_abs,ENNReal.toReal_ofReal (by positivity : 0≤η/4)] using h
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  obtain ⟨K,hK,hKlim⟩ := score_lower_tight hp ha ha2 s M (η/4) hM (by positivity)
  let δ := a/(K+a/M+2)
  have hδ : 0<δ := div_pos ha' (by positivity)
  have hroot := fit_localMax_prob hp ha ha2 s
  have hsmall := (NSBetaEdge.rate_negligible (edge_law hp) ha2).const_mul (curvatureBound p*(M+R))
  rw [mul_zero] at hsmall
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr (edge_law hp).distance_pos
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hRlim',hKlim,hroot.eventually (Iio_mem_nhds (show 0<η/4 by positivity)),
    hsmall.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),eventually_gt_atTop (0:ℕ)]
      with n hRbad hKbad hroot hsmall hn
  have hr : 0<r n := Edge.scale_pos (edge_law hp) hn
  let A := {w | R < |r n*fit hp ha s n w|}
  let B := {w | localScore s n M w≤ -K}
  let D := {w | ¬ ((∀ i : Fin n,0<s.obs i w+fit hp ha s n w) ∧
    IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ s.obs i w)) (fit hp ha s n w) ∧
    (∑ i : Fin n,outwardScore p (s.obs i w+fit hp ha s n w))=0)}
  have hsub : {w | ∃ i : Fin n,r n*(s.obs i w+fit hp ha s n w)≤δ} ≤ᵐ[P] (A∪B)∪D := by
    filter_upwards [hpos] with w hpos
    rintro ⟨j,hj⟩
    by_contra hb
    let t := fit hp ha s n w
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    have hR' : |r n*t|≤R := le_of_not_gt fun h ↦ hb (Or.inl (Or.inl h))
    have hK' : -K<localScore s n M w := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inr h))
    have hD : (∀ i : Fin n,0<d i+t) ∧
        IsLocalMax (localLogLikelihood p d) t ∧ (∑ i,outwardScore p (d i+t))=0 :=
      not_not.mp (fun h ↦ hb (Or.inr h))
    have htR : |t|≤R/r n := by
      rw [abs_mul,abs_of_pos hr] at hR'
      exact (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hR')
    have htM : t≤M/r n := (le_abs_self t).trans (htR.trans
      (div_le_div_of_nonneg_right (by dsimp [M]; linarith) hr.le))
    have H := score_drop_from_contact hp ha d j htM hD.1
    rw [hD.2.2,sub_zero] at H
    have hterm₁ : (d j+M/r n)⁻¹/r n≤1/M := by
      have hgap : M/r n≤d j+M/r n := by dsimp [d]; linarith [hpos j]
      have hh := inv_anti₀ (div_pos hM hr) hgap
      have he : (M/r n)⁻¹/r n=1/M := by field_simp [hM.ne',hr.ne']
      exact (div_le_div_of_nonneg_right hh hr.le).trans_eq he
    have hterm₂ : 1/δ≤(d j+t)⁻¹/r n := by
      have hg : 0<r n*(d j+t) := mul_pos hr (hD.1 j)
      have hh := inv_anti₀ hg hj
      simpa [mul_inv,div_eq_mul_inv,mul_comm] using hh
    have hterm₃ : (n:ℝ)*curvatureBound p*(M/r n-t)/r n≤1 := by
      have hpos' := curvatureBound_pos hp ha
      have ht : -R/r n≤t := by
        have h := (abs_le.mp htR).1
        simpa [neg_div] using h
      rw [neg_div] at ht
      have h := mul_le_mul_of_nonneg_left (show M/r n-t≤(M+R)/r n by rw [add_div M R (r n)]; linarith)
        (mul_nonneg (Nat.cast_nonneg n) hpos'.le)
      have hh := div_le_div_of_nonneg_right h hr.le
      have hEq : ((n:ℝ)*curvatureBound p*((M+R)/r n))/r n=
          (curvatureBound p*(M+R))*((n:ℝ)/(r n)^2) := by ring
      rw [hEq] at hh
      exact hh.trans hsmall.le
    have hS : localScore s n M w ≤ a*((d j+M/r n)⁻¹/r n-(d j+t)⁻¹/r n)+
        (n:ℝ)*curvatureBound p*(M/r n-t)/r n := by
      unfold localScore
      rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (s.obs i w+M/r n))]
      change (∑ i : Fin n,outwardScore p (d i+M/r n))/r n≤_
      have hh := div_le_div_of_nonneg_right H hr.le
      convert hh using 1 <;> ring
    have hδeq : a*(1/δ)=K+a/M+2 := by
      dsimp [δ]
      field_simp [ha'.ne',show K+a/M+2≠0 by positivity]
    have hh := mul_le_mul_of_nonneg_left (sub_le_sub hterm₁ hterm₂) ha'.le
    simp only [mul_sub] at hh hS hterm₃
    rw [hδeq,show a*(1/M)=a/M by ring] at hh
    linarith
  have H := (ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hsub)).trans
    ((measureReal_union_le _ _).trans (add_le_add_left (measureReal_union_le _ _) _))
  change P.real {w | ∃ i : Fin n,r n*(s.obs i w+fit hp ha s n w)≤δ}≤P.real A+P.real B+P.real D at H
  change P.real A<η/4 at hRbad
  change P.real B<η/4 at hKbad
  change P.real D<η/4 at hroot
  linarith

end Asymptotics.ParetoClanFractionalClearance
