module

public import Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Confine.GPD
import all Asymptotics.Endpoint.GPDJoint
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.PowerBeta
public import Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangCharacteristic
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Analysis.Calculus.FDeriv.Prod

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Endpoint.GPDJoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ}

theorem global_consistency_above_one (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart 1 α) :=
  global_consistency_via_confinement hα s m hm

theorem critical_endpointOracle_limit
    (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * ((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  apply powerBeta_critical_mle_limit
  intro n hn
  have hEq : ∀ᵐ ω ∂P, ∀ i : Fin n,
      s.obs i ω = (s.law i).aemeasurable.mk (s.obs i) ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hPos : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x) (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (by norm_num : (0:ℝ)<2)] with x hx
    exact hx.1
  filter_upwards [hEq, hPos] with ω he hp
  have he' : (endpointOracle s).estimate n ω = fit 2 (fun i : Fin n ↦ s.obs i ω) := by
    change fit 2 (fun i : Fin n ↦ (s.law i).aemeasurable.mk (s.obs i) ω) = _
    congr 1
    funext i
    exact (he i).symm
  rw [he', likelihood_max_iff hn (by norm_num : (1:ℝ)<2) _ hp]
  exact fit_root hn (by norm_num) _ hp

theorem critical_sqrt_ratio :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/criticalRate n) atTop (𝓝 0) := by
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  apply ((Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop).congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hp : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by linarith)
  change (Real.sqrt (Real.log (n:ℝ)))⁻¹ = Real.sqrt (n:ℝ)/criticalRate n
  rw [criticalRate, Real.sqrt_mul (by positivity : 0≤(n:ℝ))]
  field_simp [hp.ne', (Real.sqrt_pos.mpr (Real.log_pos hn')).ne']

theorem critical_endpoint_negligible {X : ℕ → Ω → ℝ}
    (hX : BoundedInProbability P (fun n ω ↦ criticalRate n * X n ω)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*X n ω) atTop (fun _ ↦ 0) := by
  apply negligible_of_good_scaled_bound hX critical_sqrt_ratio
    (G := fun _ ↦ Set.univ) (by simp)
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  exact ae_of_all _ fun ω _ ↦ by
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_mul, abs_mul, abs_of_nonneg (Real.sqrt_nonneg _),
      abs_of_pos hr, abs_of_nonneg (div_nonneg (Real.sqrt_nonneg _) hr.le)]
    apply le_of_eq
    field_simp [hr.ne']


/-- Rational part of the endpoint score after imposing both score equations.
This bound holds on a fixed two-sided neighborhood of the critical shape. -/
theorem critical_stationary_remainder {a β : ℝ}
    (ha : |a-1|≤1/2) (hβ : |β-2|≤1/2) :
    |β/((β-1)*a)-2| ≤ 4* |β-2|+4* |a-1| := by
  have ha0 : 0<a := by linarith [(abs_le.mp ha).1]
  have hb0 : 0<β-1 := by linarith [(abs_le.mp hβ).1]
  have hden : 1/4≤(β-1)*a := by
    nlinarith [mul_le_mul (show (1:ℝ)/2≤β-1 by linarith [(abs_le.mp hβ).1])
      (show (1:ℝ)/2≤a by linarith [(abs_le.mp ha).1]) (by norm_num) hb0.le]
  have he : β/((β-1)*a)-2 = (2-β)/((β-1)*a)+2*(1-a)/a := by
    field_simp [ha0.ne',hb0.ne']; ring
  rw [he]
  refine (abs_add_le _ _).trans ?_
  rw [abs_div,abs_of_pos (mul_pos hb0 ha0),abs_div,abs_of_pos ha0,abs_mul,
    abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_sub_comm 2 β,abs_sub_comm 1 a]
  apply add_le_add
  · apply (div_le_iff₀ (mul_pos hb0 ha0)).mpr
    nlinarith [mul_le_mul_of_nonneg_right hden (abs_nonneg (β-2))]
  · apply (div_le_iff₀ ha0).mpr
    nlinarith [mul_le_mul_of_nonneg_right (show (1:ℝ)/2≤a by linarith [(abs_le.mp ha).1])
      (abs_nonneg (a-1))]

/-- Deterministic critical localization, using the same two-scale inverse
secant as the triangular law, rather than a single extreme observation. -/
theorem critical_localization_point {d : ℕ → ℝ} {n : ℕ}
    {a β v C δ r K R : ℝ}
    (hn : 0<n) (hr : 0<r) (hK : 0<K) (hC : 0≤C) (hR : 0≤R)
    (hδ : 0<δ) (ha : |a-1|≤1/2) (hβ : |β-2|≤1/2)
    (hnear : |a-1|≤δ)
    (hd : ∀ i ∈ Finset.range n,0<d i)
    (hf : ∀ i ∈ Finset.range n,0<d i+(a-1))
    (hshape : |β-v|≤C* |a-1|)
    (hv : (n:ℝ)* |v-2|≤R*r)
    (hscore : |(∑ i ∈ Finset.range n,(d i)⁻¹)-2*n|≤R*r)
    (hfit : (∑ i ∈ Finset.range n,(d i+(a-1))⁻¹) = β*n/((β-1)*a))
    (hclear : ∀ i ∈ Finset.range n,K/r≤d i)
    (hfixed : 4*(4*C+4)*(n:ℝ)≤∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hcrit : 2*((4*C+4)*(n:ℝ)+r^2/8)≤∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hlarge : 5*R<K/8) :
    r* |a-1|<K := by
  have hsec := Triang.two_scale_inverse_change hd hf hδ
    (show 0≤4*C+4 by linarith) (show 0≤r^2/8 by positivity)
    (div_pos hK hr) hnear hclear hfixed hcrit
  have hbound := critical_stationary_remainder ha hβ
  have htri : |β-2|≤C* |a-1|+|v-2| := by
    calc
      _ = |(β-v)+(v-2)| := by congr 1; ring
      _ ≤ |β-v|+|v-2| := abs_add_le _ _
      _ ≤ _ := add_le_add_left hshape _
  have hupper : |(∑ i ∈ Finset.range n,(d i+(a-1))⁻¹)-
      (∑ i ∈ Finset.range n,(d i)⁻¹)| ≤ (4*C+4)*(n:ℝ)* |a-1|+5*R*r := by
    have ht := abs_sub (β*n/((β-1)*a)-2*n)
      ((∑ i ∈ Finset.range n,(d i)⁻¹)-2*n)
    rw [show β*n/((β-1)*a)-2*n = (n:ℝ)*(β/((β-1)*a)-2) by ring,
      ] at ht
    simp only [abs_mul,abs_of_nonneg (Nat.cast_nonneg n : 0 ≤ (n:ℝ))] at ht
    rw [hfit]
    have he : β*n/((β-1)*a)-(∑ i ∈ Finset.range n,(d i)⁻¹) =
        (n:ℝ)*(β/((β-1)*a)-2)-((∑ i ∈ Finset.range n,(d i)⁻¹)-2*n) := by ring
    rw [he]
    nlinarith only [ht,hscore,hv,mul_le_mul_of_nonneg_left hbound (Nat.cast_nonneg n),
      mul_le_mul_of_nonneg_left htri (Nat.cast_nonneg n)]
  by_contra! hbad
  have hh : K/r≤|a-1| := (div_le_iff₀ hr).mpr (by simpa [mul_comm] using hbad)
  rw [min_eq_right hh] at hsec
  have he : r^2/8*(K/r)=r*K/8 := by field_simp <;> ring
  rw [he] at hsec
  nlinarith only [hsec,hupper,mul_lt_mul_of_pos_right hlarge hr]


theorem inverse_sum_of_endpoint_score {n : ℕ} (x : Fin n → ℝ)
    {a β : ℝ} (ha : 0<a) (hβ : 1<β) (hf : ∀ i,x i<a)
    (he : endpointScore β x a=0) :
    (∑ i,(a-x i)⁻¹) = β*n/((β-1)*a) := by
  have hh : ∑ i, x i / (a-x i) = a * (∑ i, (a-x i)⁻¹) - n := by
    have hi (i : Fin n) : x i/(a-x i) = a*(a-x i)⁻¹-1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']; ring
    simp_rw [hi, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  unfold endpointScore at he
  rw [hh] at he
  apply (eq_div_iff (mul_ne_zero (sub_pos.mpr hβ).ne' ha.ne')).mpr
  nlinarith only [he]

/-- Known-endpoint shape transfer once the endpoint has its critical rate. -/
theorem critical_shape_oracle_error
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m)
    (hX : BoundedInProbability P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0) := by
  obtain ⟨C,hC,G,hG,hbound⟩ := local_shape_oracle_bound (by norm_num : (1:ℝ)<2) s m hm
    (global_consistency_above_one (by norm_num) s m hm)
  have hc : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/criticalRate n*C) atTop (𝓝 0) := by
    simpa using critical_sqrt_ratio.mul_const C
  apply negligible_of_good_scaled_bound hX hc hG
  filter_upwards [eventually_gt_atTop (1:ℕ),hbound] with n hn hnb
  filter_upwards [hnb] with ω hw
  intro hgood
  have h := (hw hgood).2.2.2.2.2.2
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  simp only [Real.norm_eq_abs, abs_mul, abs_of_nonneg (Real.sqrt_nonneg _), abs_of_pos hr,
    abs_of_nonneg (div_nonneg (Real.sqrt_nonneg _) hr.le), abs_of_pos hC]
  calc
    _ ≤ Real.sqrt (n:ℝ)*(C * |endpointEstimate m n ω-1|) :=
      mul_le_mul_of_nonneg_left h (Real.sqrt_nonneg _)
    _ = _ := by field_simp


private theorem critical_union {A B : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
    (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n ∪ B n)) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa only [zero_add] using ha.add hb) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)

private theorem critical_real_failure {A : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := by
  have hh := ENNReal.tendsto_ofReal ha
  rw [ENNReal.ofReal_zero] at hh
  exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)

theorem critical_endpoint_tight
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    BoundedInProbability P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1)) := by
  let := distanceLaw_probability (by norm_num : (0:ℝ)<2)
  let S := distanceSample s
  let r := criticalRate
  let d (i : ℕ) (ω : Ω) := S.obs i ω
  let A := endpointEstimate m
  let B := shapeEstimate m
  let V := shapeOracle s
  have hc := global_consistency_above_one (by norm_num : (1:ℝ)<2) s m hm
  obtain ⟨ha,hb⟩ := chart_consistent (by norm_num : (1:ℝ)<2) m hc
  obtain ⟨C,hC,G,hG,hbound⟩ := local_shape_oracle_bound (by norm_num : (1:ℝ)<2) s m hm hc
  have hed := Edge.powerBeta_edge (by norm_num : (1:ℝ)<2)
  have hden := Edge.powerBeta_density (by norm_num : (1:ℝ)<2)
  obtain ⟨δ,hδ,hfixed⟩ := Triang.fixed_curvature_cutoff hed hden S (4*C+4) (by positivity)
  let ρ := min δ (1/2:ℝ)
  have hρ : 0<ρ := lt_min hδ (by norm_num)
  let E n := {ω | ρ≤|A n ω-1|}
  let F n := {ω | (1:ℝ)/2≤|B n ω-2|}
  have hE : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := by
    simpa only [E,A,Real.norm_eq_abs] using (tendstoInMeasure_iff_norm.mp ha ρ hρ)
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := by
    simpa only [F,B,Real.norm_eq_abs] using (tendstoInMeasure_iff_norm.mp hb (1/2) (by norm_num))
  let Q n := {ω | (∑ i ∈ Finset.range n,(d i ω)⁻¹^2)/(r n)^2<1/2}
  have hQ : Tendsto (fun n ↦ P (Q n)) atTop (𝓝 0) := by
    have hh := tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln hed hden S)
      (1/2:ℝ) (by norm_num)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(d i ω)⁻¹^2)/(r n)^2<1/2 at hw
    change (1:ℝ)/2≤‖(∑ i ∈ Finset.range n,(d i ω)⁻¹^2)/(r n)^2-1‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  let L n ω := endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/r n
  have hL : BoundedInProbability P L := boundedInProbability_of_limit (critical_truth_score_clt s)
  have hV : BoundedInProbability P (rootNError V 2) :=
    boundedInProbability_of_limit (shapeOracle_limit (by norm_num : (0:ℝ)<2) s)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<η/2/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨R1,hR1,hT1⟩ := hL (η/2/2) hη4
  obtain ⟨R2,hR2,hT2⟩ := hV (η/2/2) hη4
  let R := R1+R2+1
  have hR : 0<R := by dsimp [R]; linarith
  let K := 40*R+1
  have hK : 0<K := by dsimp [K]; positivity
  let Clear n := {ω | ∃ i : Fin n,d i ω≤K/r n}
  have hClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    critical_real_failure (Edge.Gaussian.critical_clearance hed S K hK)
  let Fix n := {ω | (∑ i ∈ Finset.range n,(tailInverse δ (d i ω))^2)<4*(4*C+4)*(n:ℝ)}
  have hFix : Tendsto (fun n ↦ P (Fix n)) atTop (𝓝 0) := hfixed
  let Bad n := (G n)ᶜ ∪ (E n ∪ (F n ∪ (Q n ∪ (Fix n ∪ Clear n))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    critical_union hG (critical_union hE (critical_union hF (critical_union hQ (critical_union hFix hClear))))
  refine ⟨K,hK.le,?_⟩
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hT1,hT2,hbound,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (max 1 (8*(4*C+4)))),
    eventually_gt_atTop (1:ℕ)] with n ht1 ht2 hnb hbad hlogn hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hn0 : 0<(n:ℝ) := by linarith
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn0 (Real.log_pos hn'))
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (by positivity)
  have hN : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hn0
  have hNr : Real.sqrt (n:ℝ)≤r n := Real.sqrt_le_sqrt (by nlinarith only [mul_le_mul_of_nonneg_left hlog1.le hn0.le])
  have hsub : {ω | K<‖r n*(A n ω-1)‖} ≤ᵐ[P]
      ({ω | R1<‖L n ω‖} ∪ {ω | R2<‖rootNError V 2 n ω‖}) ∪ Bad n := by
    filter_upwards [hnb] with ω hw
    intro ht
    by_contra hnot
    have hgood : ω∈G n ∧ ω∉E n ∧ ω∉F n ∧ ω∉Q n ∧ ω∉Fix n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or,mem_compl_iff,not_not] using
        (show ω∉Bad n from fun h ↦ hnot (Or.inr h))
    obtain ⟨ha0,hβ0,_,hx,hf,hscore,hshape⟩ := hw hgood.1
    have hnear : |A n ω-1|≤ρ := (lt_of_not_ge hgood.2.1).le
    have hbnear : |B n ω-2|≤1/2 := (lt_of_not_ge hgood.2.2.1).le
    have hd (i : ℕ) (hi : i∈Finset.range n) : 0<d i ω := by
      change 0<1-s.obs i ω
      linarith [(hx ⟨i,Finset.mem_range.mp hi⟩).2]
    have hf' (i : ℕ) (hi : i∈Finset.range n) : 0<d i ω+(A n ω-1) := by
      change 0<1-s.obs i ω+(A n ω-1)
      linarith [hf ⟨i,Finset.mem_range.mp hi⟩]
    have hfit := inverse_sum_of_endpoint_score _ ha0 hβ0 hf hscore
    have hfit' : (∑ i∈Finset.range n,(d i ω+(A n ω-1))⁻¹) =
        B n ω*n/((B n ω-1)*A n ω) := by
      rw [← Fin.sum_univ_eq_sum_range]
      convert hfit using 1
      apply Finset.sum_congr rfl
      intro i _
      congr 1
      change 1-s.obs i ω+(A n ω-1)=A n ω-s.obs i ω
      ring
    have hS : |L n ω|≤R1 := le_of_not_gt (fun h ↦ hnot (Or.inl (Or.inl (by simpa [Real.norm_eq_abs] using h))))
    have hS' : |(∑ i∈Finset.range n,(d i ω)⁻¹)-2*n|≤R*r n := by
      have he : L n ω = ((∑ i∈Finset.range n,(d i ω)⁻¹)-2*n)/r n := by
        unfold L
        rw [endpointScore_truth_sum 2 _ (fun i ↦ (hx i).2),← Fin.sum_univ_eq_sum_range]
        simp only [Asymptotics.Endpoint.distanceScore,show (2:ℝ)-1=1 by norm_num,one_mul,
          Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
        congr 1
        change (∑ i : Fin n,(1-s.obs i ω)⁻¹)-n*2 = _
        simp only [d,S,distanceSample,Function.comp_apply]
        ring
      rw [he,abs_div,abs_of_pos hr] at hS
      exact ((div_le_iff₀ hr).mp hS).trans (mul_le_mul_of_nonneg_right (by dsimp [R]; linarith) hr.le)
    have hVo : ‖rootNError V 2 n ω‖≤R2 :=
      le_of_not_gt (fun h ↦ hnot (Or.inl (Or.inr h)))
    have hVo' : (n:ℝ)* |V n ω-2|≤R*r n := by
      rw [rootNError,smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_pos hN] at hVo
      have hh := mul_le_mul_of_nonneg_right hVo (Real.sqrt_nonneg (n:ℝ))
      rw [show Real.sqrt (n:ℝ)* |V n ω-2| *Real.sqrt (n:ℝ)=(n:ℝ)* |V n ω-2| by
        calc
          _ = (Real.sqrt (n:ℝ))^2*|V n ω-2| := by ring
          _ = _ := by rw [Real.sq_sqrt hn0.le]] at hh
      exact hh.trans (mul_le_mul (by dsimp [R]; linarith) hNr (Real.sqrt_nonneg _) hR.le)
    have hclear : ∀ i∈Finset.range n,K/r n≤d i ω := fun i hi ↦
      (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le
    have hcrit : 2*((4*C+4)*(n:ℝ)+(r n)^2/8)≤∑ i∈Finset.range n,(d i ω)⁻¹^2 := by
      have hh := (le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.1)
      have hlog' := (le_max_right 1 (8*(4*C+4))).trans_lt hlogn
      change 8*(4*C+4)<Real.log (n:ℝ) at hlog'
      have hmul := mul_le_mul_of_nonneg_right hlog'.le hn0.le
      rw [hr2] at hh ⊢
      nlinarith only [hh,hmul]
    have hloc := critical_localization_point (show 0<n by omega) hr hK hC.le hR.le hδ
      (hnear.trans (min_le_right _ _)) hbnear (hnear.trans (min_le_left _ _))
      hd hf' hshape hVo' hS' hfit' hclear (le_of_not_gt hgood.2.2.2.2.1) hcrit
      (show 5*R<K/8 by dsimp [K]; linarith)
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos hr] at ht
    exact (not_lt_of_ge hloc.le) ht
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  have hT : P ({ω | R1<‖L n ω‖}∪{ω | R2<‖rootNError V 2 n ω‖})<η/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add ht1 ht2
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hT hbad


/-- The critical/regular cross normalization vanishes at exactly the
inverse square-root logarithmic rate. -/
theorem critical_cross_scale :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*((criticalRate n)⁻¹*(Real.sqrt (n:ℝ))⁻¹))
      atTop (𝓝 0) := by
  refine critical_sqrt_ratio.congr' ?_
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn0 : 0<(n:ℝ) := by positivity
  have hh : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hn0
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 (Real.log_pos hn'))
  field_simp [hh.ne',hr.ne']
  rw [Real.sq_sqrt hn0.le]

/-- The GPD chart consists of the upper endpoint and the shape only.
The reported scale is endpoint/shape, not a third free parameter. -/
theorem critical_chart_scale_derivative {e : ℝ} :
    HasFDerivAt (fun p : ℝ × ℝ ↦ unchart p.1 p.2)
      ((ContinuousLinearMap.fst ℝ ℝ ℝ -
        (e/2) • ContinuousLinearMap.snd ℝ ℝ ℝ).smulRight (1/2:ℝ) |>.prod
        ((ContinuousLinearMap.snd ℝ ℝ ℝ).smulRight (1/4:ℝ))) (e,2) := by
  let F := ContinuousLinearMap.fst ℝ ℝ ℝ
  let G := ContinuousLinearMap.snd ℝ ℝ ℝ
  have hF : HasFDerivAt (fun p : ℝ × ℝ ↦ p.1) F (e,2) := F.hasFDerivAt
  have hG : HasFDerivAt (fun p : ℝ × ℝ ↦ p.2) G (e,2) := G.hasFDerivAt
  have hi := (hasDerivAt_inv (by norm_num : (2:ℝ)≠0)).comp_hasFDerivAt (e,2) hG
  have hD := (hF.mul hi).prodMk hi.neg
  convert hD using 1
  · funext p
    simp [unchart,div_eq_mul_inv,Function.comp_def]
  · apply ContinuousLinearMap.ext
    intro p
    apply Prod.ext <;> simp [F,G,Function.comp_def] <;> ring


/-- Integral of the absolute product of the critical and ordinary scores.
The inverse-distance singularity cancels the linear density, leaving an
integrable logarithm. -/
theorem critical_cross_moment :
    Integrable (fun d : ℝ ↦ |d⁻¹-2| * |distanceScore 2 d|) (distanceLaw 2) := by
  rw [distanceLaw_density (by norm_num : (1:ℝ)<2),
    integrable_withDensity_iff_integrable_smul' (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hi := (intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)).1
  have hI : Integrable (fun d : ℝ ↦ 6*(|Real.log d|+1/2))
      (volume.restrict (Ioc 0 1)) :=
    (hi.abs.add (integrable_const (1/2:ℝ))).const_mul 6
  have hm1 : Measurable (fun x : ℝ ↦ (ENNReal.ofReal (2*x^((2:ℝ)-1))).toReal) :=
    ENNReal.measurable_toReal.comp (ENNReal.measurable_ofReal.comp (by fun_prop))
  have hm2 : Measurable (fun x : ℝ ↦ |x⁻¹-2| * |distanceScore 2 x|) := by
    unfold distanceScore
    fun_prop
  refine hI.mono' (hm1.smul hm2).aestronglyMeasurable ?_
  filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with d hd
  have hd0 : 0<d := hd.1
  have hd1 : d≤1 := hd.2
  simp only [show (2:ℝ)-1=1 by norm_num,Real.rpow_one,
    ENNReal.toReal_ofReal (show 0≤2*d by positivity),smul_eq_mul]
  rw [Real.norm_of_nonneg (by positivity)]
  have h1 : |d⁻¹-2| ≤ d⁻¹+2 := by
    exact (abs_sub _ _).trans_eq (by rw [abs_of_pos (inv_pos.mpr hd0),abs_of_pos (by norm_num : (0:ℝ)<2)])
  have h2 : |distanceScore 2 d|≤|Real.log d|+1/2 := by
    unfold distanceScore
    have h := abs_sub (-Real.log d) ((2:ℝ)⁻¹)
    simpa [abs_neg] using h
  have h3 : 2*d*(d⁻¹+2)≤6 := by
    rw [mul_add,show 2*d*d⁻¹=2 by field_simp [hd0.ne']]
    linarith
  calc
    _ ≤ (2*d*(d⁻¹+2))*(|Real.log d|+1/2) := by
      rw [← mul_assoc]
      exact mul_le_mul (mul_le_mul_of_nonneg_left h1 (by positivity)) h2
        (abs_nonneg _) (by positivity)
    _ ≤ _ := mul_le_mul_of_nonneg_right h3 (by positivity)


/-- Mixed-scale independent-product score limit.  The third coordinate of
the generic triangular factorization is specialized to a zero score. -/
theorem critical_score_joint (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦
      (endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/criticalRate n,
       normalizedScore (distanceSample s) (distanceScore 2) n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 (1/4))) := by
  let := distanceLaw_probability (by norm_num : (0:ℝ)<2)
  let S := distanceSample s
  let f : ℝ → ℝ := fun d ↦ d⁻¹-2
  let g := distanceScore 2
  let u := fun n ↦ (criticalRate n)⁻¹
  let v := fun n : ℕ ↦ (Real.sqrt (n:ℝ))⁻¹
  have hf : Measurable f := by unfold f; fun_prop
  have hg : Measurable g := distanceScore_measurable 2
  have hfi : Integrable f (distanceLaw 2) := by
    have hi := Edge.inverse_moment_integrable (Edge.powerBeta_edge (by norm_num : (1:ℝ)<2))
      (Edge.powerBeta_density (by norm_num : (1:ℝ)<2)) 1 (by norm_num)
    exact (show Integrable (fun d : ℝ ↦ d⁻¹) (distanceLaw 2) by simpa using hi).sub (integrable_const 2)
  have hgi := (distanceScore_memLp (by norm_num : (0:ℝ)<2)).integrable one_le_two
  have hfg : Integrable (fun d ↦ |f d| * |g d|) (distanceLaw 2) := critical_cross_moment
  have hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |v n|)) atTop (𝓝 0) := by
    simpa [u,v,abs_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _)),
      criticalRate] using critical_cross_scale
  have hF : TendstoInDistribution (Triang.rowSum S f u) atTop id (fun _ ↦ P)
      (gaussianReal 0 1) := by
    refine (critical_truth_score_clt s).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    have hs : ∀ᵐ ω ∂P,∀ i : Fin n,s.obs i ω<1 := by
      apply ae_all_iff.mpr
      intro i
      apply (s.law i).ae_iff (p:=fun x : ℝ ↦ x < 1) (by fun_prop) |>.mpr
      filter_upwards [powerBetaLaw_support (by norm_num : (0:ℝ)<2)] with x hx
      exact hx.2
    filter_upwards [hs] with ω hh
    rw [endpointScore_truth_sum 2 _ hh]
    unfold Triang.rowSum S f u distanceSample
    rw [← Fin.sum_univ_eq_sum_range]
    simp only [Function.comp_apply,Asymptotics.Endpoint.distanceScore,show (2:ℝ)-1=1 by norm_num,one_mul]
    ring
  have hG : TendstoInDistribution (Triang.rowSum S g v) atTop id (fun _ ↦ P)
      (gaussianReal 0 (1/4)) := by
    have h := distanceScore_limit (by norm_num : (0:ℝ)<2) s
    rw [show (((2:ℝ)^2)⁻¹).toNNReal=(1/4:ℝ≥0) by
      apply NNReal.eq
      rw [Real.coe_toNNReal _ (by positivity)]
      norm_num] at h
    exact h.congr (fun n ↦ ae_of_all _ fun ω ↦ by rfl) (ae_of_all _ fun _ ↦ rfl)
  let T : Measure ℝ := Measure.dirac 0
  have hH : TendstoInDistribution (Triang.rowSum S (fun _ ↦ 0) (fun _ ↦ 0))
      atTop id (fun _ ↦ P) T := by
    have hz (n : ℕ) : Triang.rowSum S (fun _ ↦ 0) (fun _ ↦ 0) n = fun _ : Ω ↦ 0 := by
      funext ω
      unfold Triang.rowSum
      simp
    refine ⟨fun n ↦ by rw [hz]; exact aemeasurable_const, aemeasurable_id,?_⟩
    have he (n : ℕ) : P.map (Triang.rowSum S (fun _ ↦ 0) (fun _ ↦ 0) n)=T := by
      rw [hz]
      simp [T,Measure.map_const]
    apply tendsto_const_nhds.congr
    intro n
    apply Subtype.ext
    simpa using (he n).symm
  have hj := Triang.joint_rowSum_of_cross S hf hg measurable_const hfi hgi
    (integrable_const (0:ℝ)) hfg (by simp) (by simp) u v (fun _ ↦ 0)
    hu (by simp) (by simp) hF hG hH
  let Φ : ℝ × (ℝ × ℝ) → ℝ × ℝ := fun p ↦ (p.1,p.2.1)
  have hΦ : Continuous Φ := continuous_fst.prodMk continuous_snd.fst
  have hj' := hj.continuous_comp hΦ
  have hmap : (((gaussianReal 0 1).prod ((gaussianReal 0 (1/4)).prod T)).map Φ) =
      (gaussianReal 0 1).prod (gaussianReal 0 (1/4)) := by
    change _ = _
    rw [show Φ = Prod.map id Prod.fst from rfl,← Measure.map_prod_map _
      _ measurable_id measurable_fst,Measure.map_id,Measure.map_fst_prod]
    simp [T]
  have hJ : TendstoInDistribution (fun n ω ↦ (Triang.rowSum S f u n ω,Triang.rowSum S g v n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 (1/4))) := by
    refine ⟨hj'.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(((gaussianReal 0 1).prod ((gaussianReal 0 (1/4)).prod T)).map (Φ ∘ id)),inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
      ⟨((gaussianReal 0 1).prod (gaussianReal 0 (1/4))).map id,inferInstance⟩ := Subtype.ext (by
        change (((gaussianReal 0 1).prod ((gaussianReal 0 (1/4)).prod T)).map (Φ ∘ id)) =
          ((gaussianReal 0 1).prod (gaussianReal 0 (1/4))).map id
        rw [Function.comp_id,hmap,Measure.map_id])
    exact he ▸ hj'.tendsto
  refine hJ.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hs : ∀ᵐ ω ∂P,∀ i : Fin n,s.obs i ω<1 := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (p:=fun x : ℝ ↦ x < 1) (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (by norm_num : (0:ℝ)<2)] with x hx
    exact hx.2
  filter_upwards [hs] with ω hh
  apply Prod.ext
  · rw [endpointScore_truth_sum 2 _ hh]
    unfold Triang.rowSum S f u distanceSample
    rw [← Fin.sum_univ_eq_sum_range]
    simp only [Function.comp_apply,Asymptotics.Endpoint.distanceScore,show (2:ℝ)-1=1 by norm_num,one_mul]
    ring
  · rfl


/-- The local endpoint equation is linearized by the critical empirical
inverse-square sum, while the fitted nuisance contributes only O(sqrt n). -/
theorem critical_endpoint_linearization
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1)-
      endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/criticalRate n)
      atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (by norm_num : (0:ℝ)<2)
  let S := distanceSample s
  let d (i : ℕ) (ω : Ω) := S.obs i ω
  let r := criticalRate
  let A := endpointEstimate m
  let B := shapeEstimate m
  let V := shapeOracle s
  let L n ω := endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/r n
  let X n ω := r n*(A n ω-1)
  have hX := critical_endpoint_tight s m hm
  have hV := boundedInProbability_of_limit (shapeOracle_limit (by norm_num : (0:ℝ)<2) s)
  have hc := global_consistency_above_one (by norm_num : (1:ℝ)<2) s m hm
  obtain ⟨ha,hb⟩ := chart_consistent (by norm_num : (1:ℝ)<2) m hc
  obtain ⟨C,hC,G,hG,hbound⟩ := local_shape_oracle_bound (by norm_num : (1:ℝ)<2) s m hm hc
  have hed := Edge.powerBeta_edge (by norm_num : (1:ℝ)<2)
  have hden := Edge.powerBeta_density (by norm_num : (1:ℝ)<2)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<η/2/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨K1,hK1,hTail1⟩ := hX (η/2/2) hη4
  obtain ⟨K2,hK2,hTail2⟩ := hV (η/2/2) hη4
  let K := K1+K2+1
  have hK : 0<K := by dsimp [K]; linarith
  let t := min (1/2:ℝ) (ε/(16*K))
  have ht : 0<t := lt_min (by norm_num) (by positivity)
  have htHalf : t≤1/2 := min_le_left _ _
  have htK : 4*K*t≤ε/4 := by
    have hh := (le_div_iff₀ (show 0<16*K by positivity)).mp (min_le_right (1/2:ℝ) (ε/(16*K)))
    linarith
  let E n := {ω | (1:ℝ)/2≤|A n ω-1|}
  let F n := {ω | (1:ℝ)/2≤|B n ω-2|}
  let Q n ω := (∑ i∈Finset.range n,(d i ω)⁻¹^2)/(r n)^2
  let Qbad n := {ω | t≤|Q n ω-1|}
  let Clear n := {ω | ∃ i : Fin n,d i ω≤(K/t)/r n}
  have hE : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := by
    simpa [E,A,Real.norm_eq_abs] using (tendstoInMeasure_iff_norm.mp ha (1/2) (by norm_num))
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := by
    simpa [F,B,Real.norm_eq_abs] using (tendstoInMeasure_iff_norm.mp hb (1/2) (by norm_num))
  have hQ : Tendsto (fun n ↦ P (Qbad n)) atTop (𝓝 0) := by
    simpa only [Qbad,Q,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln hed hden S) t ht)
  have hClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    critical_real_failure (Edge.Gaussian.critical_clearance hed S (K/t) (div_pos hK ht))
  let Bad n := (G n)ᶜ ∪ (E n ∪ (F n ∪ (Qbad n ∪ Clear n)))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    critical_union hG (critical_union hE (critical_union hF (critical_union hQ hClear)))
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n : ℕ ↦ ((4*C+8)*K)*(Real.sqrt (n:ℝ)/r n)) atTop (𝓝 0) := by
    simpa only [mul_zero] using critical_sqrt_ratio.const_mul ((4*C+8)*K)
  filter_upwards [hTail1,hTail2,hbound,hBad.eventually (Iio_mem_nhds hη2),
    hratio.eventually (Iio_mem_nhds (show 0<ε/4 by positivity)),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),eventually_gt_atTop (1:ℕ)] with n ht1 ht2 hnb hbad hrat hlogn hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hn0 : 0<(n:ℝ) := by linarith
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn0 (Real.log_pos hn'))
  have hN : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hn0
  have hNr : Real.sqrt (n:ℝ)≤r n :=
    Real.sqrt_le_sqrt (by nlinarith only [mul_le_mul_of_nonneg_left (show 1≤Real.log (n:ℝ) from hlogn.le) hn0.le])
  have hsub : {ω | ε≤‖X n ω-L n ω‖} ≤ᵐ[P]
      ({ω | K1<‖X n ω‖} ∪ {ω | K2<‖rootNError V 2 n ω‖}) ∪ Bad n := by
    filter_upwards [hnb] with ω hw
    intro hfail
    by_contra hnot
    have hgood : ω∈G n ∧ ω∉E n ∧ ω∉F n ∧ ω∉Qbad n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or,mem_compl_iff,not_not] using
        (show ω∉Bad n from fun h ↦ hnot (Or.inr h))
    obtain ⟨ha0,hβ0,_,hx,hf,hscore,hshape⟩ := hw hgood.1
    have haNear : |A n ω-1|≤1/2 := (lt_of_not_ge hgood.2.1).le
    have hbNear : |B n ω-2|≤1/2 := (lt_of_not_ge hgood.2.2.1).le
    have hd (i : ℕ) (hi : i∈Finset.range n) : 0<d i ω := by
      change 0<1-s.obs i ω
      linarith [(hx ⟨i,Finset.mem_range.mp hi⟩).2]
    have hf' (i : ℕ) (hi : i∈Finset.range n) : 0<d i ω+(A n ω-1) := by
      change 0<1-s.obs i ω+(A n ω-1)
      linarith [hf ⟨i,Finset.mem_range.mp hi⟩]
    have hfit := inverse_sum_of_endpoint_score _ ha0 hβ0 hf hscore
    have hfit' : (∑ i∈Finset.range n,(d i ω+(A n ω-1))⁻¹) =
        B n ω*n/((B n ω-1)*A n ω) := by
      rw [← Fin.sum_univ_eq_sum_range]
      convert hfit using 1
      apply Finset.sum_congr rfl
      intro i _
      congr 1
      change 1-s.obs i ω+(A n ω-1)=A n ω-s.obs i ω
      ring
    have he : L n ω = ((∑ i∈Finset.range n,(d i ω)⁻¹)-2*n)/r n := by
      unfold L
      rw [endpointScore_truth_sum 2 _ (fun i ↦ (hx i).2),← Fin.sum_univ_eq_sum_range]
      simp only [Asymptotics.Endpoint.distanceScore,show (2:ℝ)-1=1 by norm_num,one_mul,
        Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      congr 1
      simp only [d,S,distanceSample,Function.comp_apply]
      ring
    have hKx : |X n ω|≤K := (le_of_not_gt (fun h ↦ hnot (Or.inl (Or.inl (by simpa only [mem_setOf_eq,Real.norm_eq_abs] using h))))).trans (by dsimp [K]; linarith)
    have hKv : ‖rootNError V 2 n ω‖≤K :=
      (le_of_not_gt (fun h ↦ hnot (Or.inl (Or.inr h)))).trans (by dsimp [K]; linarith)
    have hA : |A n ω-1|≤K/r n := by
      have hh : |r n*(A n ω-1)|≤K := hKx
      rw [abs_mul,abs_of_pos hr] at hh
      exact (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hh)
    have hV' : |V n ω-2|≤K/Real.sqrt (n:ℝ) := by
      rw [rootNError,smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_pos hN] at hKv
      exact (le_div_iff₀ hN).mpr (by simpa [mul_comm] using hKv)
    have hClear' (i : ℕ) (hi : i∈Finset.range n) : |A n ω-1|≤t*d i ω := by
      have hh : (K/t)/r n < d i ω :=
        lt_of_not_ge (fun h ↦ hgood.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      apply hA.trans
      have heq : K/r n/t=(K/t)/r n := div_right_comm _ _ _
      rw [← heq] at hh
      exact ((div_lt_iff₀ ht).mp hh).le.trans_eq (mul_comm _ _)
    have hQ1 : |Q n ω-1|≤t := (lt_of_not_ge hgood.2.2.2.1).le
    have hsec := Triang.secant_square_bound hr ht.le htHalf hd hClear'
    have hcoef : |(∑ i∈Finset.range n,(d i ω*(d i ω+(A n ω-1)))⁻¹)/(r n)^2-1|≤4*t := by
      have hh := abs_sub_le ((∑ i∈Finset.range n,(d i ω*(d i ω+(A n ω-1)))⁻¹)/(r n)^2) (Q n ω) 1
      change _ ≤ 2*t*Q n ω at hsec
      have hq : Q n ω≤3/2 := by linarith [(abs_le.mp hQ1).2,htHalf]
      have hq' := mul_le_mul_of_nonneg_left hq (show 0≤2*t by positivity)
      linarith only [hh,hsec,hQ1,hq']
    have hrem := critical_stationary_remainder haNear hbNear
    have htri : |B n ω-2|≤C* |A n ω-1|+|V n ω-2| := by
      have ht := abs_sub_le (B n ω) (V n ω) 2
      linarith only [ht,hshape]
    have hR : |B n ω*n/((B n ω-1)*A n ω)-2*n|/r n≤
        ((4*C+8)*K)*(Real.sqrt (n:ℝ)/r n) := by
      rw [show B n ω*n/((B n ω-1)*A n ω)-2*n =
        (n:ℝ)*(B n ω/((B n ω-1)*A n ω)-2) by ring,
        abs_mul,abs_of_nonneg hn0.le]
      apply (div_le_iff₀ hr).mpr
      have hh := hA.trans (div_le_div_of_nonneg_left hK.le hN hNr)
      have heq : (n:ℝ)*(K/Real.sqrt (n:ℝ))=K*Real.sqrt (n:ℝ) := by
        field_simp [hN.ne']
        rw [Real.sq_sqrt hn0.le] <;> ring
      have ht1 := mul_le_mul_of_nonneg_left hh hn0.le
      have ht2 := mul_le_mul_of_nonneg_left hV' hn0.le
      rw [heq] at ht1 ht2
      rw [show ((4*C+8)*K)*(Real.sqrt (n:ℝ)/r n)*r n =
        (4*C+8)*K*Real.sqrt (n:ℝ) by field_simp [hr.ne']]
      nlinarith only [mul_le_mul_of_nonneg_left hrem hn0.le,
        mul_le_mul_of_nonneg_left htri hn0.le,ht1,ht2,
        mul_le_mul_of_nonneg_left ht1 hC.le]
    have hlin := Triang.inverse_linearization_point hr (by norm_num : (0:ℝ)<1)
      (z:=A n ω-1) (S:=L n ω) (R0:=2*n)
      (R1:=B n ω*n/((B n ω-1)*A n ω)) hd hf' hfit'.symm
    have hzero : (2*(n:ℝ)-(∑ i∈Finset.range n,(d i ω)⁻¹))/r n+L n ω=0 := by rw [he]; ring
    rw [div_one,div_one,hzero,abs_zero,add_zero] at hlin
    change |X n ω-L n ω|≤_ at hlin
    have hbound' := mul_le_mul hKx hcoef (abs_nonneg _) hK.le
    have hfail' : ε≤|X n ω-L n ω| := by simpa only [Real.norm_eq_abs] using hfail
    linarith only [hlin,hbound',hR,hrat,htK,hfail',hε]
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  have hh : P ({ω | K1<‖X n ω‖}∪{ω | K2<‖rootNError V 2 n ω‖})<η/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add ht1 ht2
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hh hbad


private theorem critical_error_add {A B : ℕ → Ω → ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0)) (hB : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ A n ω+B n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hA hB ⊢
  intro ε hε
  have hh := (hA (ε/2) (by linarith)).add (hB (ε/2) (by linarith))
  rw [zero_add] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t := _ ∪ _) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra! hn
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,sub_zero] at hn
  simp only [mem_ofPred_eq,sub_zero] at hw
  linarith [norm_add_le (A n ω) (B n ω)]

/-- All-free normalized GPD, including positive and zero shapes in the
fitted domain, at the critical truth xi=-1/2. -/
theorem critical_global_joint_limit
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-1),rootNError (shapeEstimate m) 2 n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 4)) := by
  let D : ℝ → ℝ := fun x ↦ -4*x
  let F := gaussianReal 0 1
  let R := gaussianReal 0 (1/4)
  let Q := gaussianReal 0 4
  let L n ω := endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/criticalRate n
  let Y := normalizedScore (distanceSample s) (distanceScore 2)
  have hDc : Continuous D := continuous_const.mul continuous_id
  have hmap : R.map D = Q := by
    unfold R Q D
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    norm_num
  have hJ := critical_score_joint s
  have hj := hJ.continuous_comp (g:=fun p : ℝ × ℝ ↦ (p.1,D p.2))
    (continuous_fst.prodMk (hDc.comp continuous_snd))
  have hj' : TendstoInDistribution (fun n ω ↦ (L n ω,D (Y n ω)))
      atTop id (fun _ ↦ P) (F.prod Q) := by
    refine ⟨hj.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have he : (F.prod R).map (Prod.map id D) = F.prod Q := by
      rw [← Measure.map_prod_map F R measurable_id hDc.measurable,Measure.map_id,hmap]
    have he' : (⟨(F.prod R).map (Prod.map id D),inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
        ⟨(F.prod Q).map id,inferInstance⟩ := Subtype.ext (by
          change (F.prod R).map (Prod.map id D) = (F.prod Q).map id
          rw [he,Measure.map_id])
    exact he' ▸ hj.tendsto
  have hE := critical_endpoint_linearization s m hm
  have hS := critical_shape_oracle_error s m hm (critical_endpoint_tight s m hm)
  have hO := shapeOracle_linearization (by norm_num : (0:ℝ)<2) s
  have hshape : TendstoInMeasure P (fun n ω ↦ rootNError (shapeEstimate m) 2 n ω-D (Y n ω))
      atTop (fun _ ↦ 0) := by
    have hh := critical_error_add hS hO
    convert hh using 1
    funext n ω
    simp [rootNError,smul_eq_mul,D,Y]
    ring
  apply limit_of_sub_tendstoInMeasure hj'
    (fun n ↦ (((endpointEstimate_measurable m n).sub_const 1).aemeasurable.const_mul _).prodMk
      (((shapeEstimate_measurable m n).sub_const 2).aemeasurable.const_mul _))
  exact pair_error_negligible hE hshape

/-- Physical endpoint scale transported by exact likelihood equivariance. -/
theorem critical_global_joint_limit_scaled {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-c),
        rootNError (shapeEstimate m) 2 n ω))
      atTop (fun p : ℝ × ℝ ↦ (c*p.1,p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4)) := by
  have h := critical_global_joint_limit (normalizeSample hc s) (normalizeEstimator c m)
    (normalized_global_fits hc s m hm)
  have hmap := h.continuous_comp (g:=fun p : ℝ × ℝ ↦ (c*p.1,p.2))
    ((continuous_const.mul continuous_fst).prodMk continuous_snd)
  refine hmap.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  apply Prod.ext
  · change c*(criticalRate n*(endpointEstimate (normalizeEstimator c m) n ω-1)) =
      criticalRate n*(endpointEstimate m n ω-c)
    have he : endpointEstimate (normalizeEstimator c m) n ω = endpointEstimate m n ω/c := by
      unfold endpointEstimate normalizeEstimator chart
      by_cases h : (m.estimate n ω).2=0
      · simp [h]
      · field_simp [hc.ne',h]
    rw [he]
    field_simp [hc.ne']
  · rfl

/-- Endpoint error is negligible on the root-n shape scale, for every
global fit in physical units. -/
theorem critical_global_endpoint_negligible {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*(endpointEstimate m n ω-c))
      atTop (fun _ ↦ 0) := by
  have hj := critical_global_joint_limit_scaled hc s m hm
  have h := hj.continuous_comp (g:=Prod.fst) continuous_fst
  exact critical_endpoint_negligible (boundedInProbability_of_limit h)


theorem critical_rootN_chart_limit {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (c,2))
      atTop (fun p : ℝ × ℝ ↦ (0,p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4)) := by
  have h := critical_global_joint_limit_scaled hc s m hm
  have hj := h.continuous_comp (g:=fun p : ℝ × ℝ ↦ ((0:ℝ),p.2))
    (continuous_const.prodMk continuous_snd)
  apply limit_of_sub_tendstoInMeasure hj
  · intro n
    have hh := m.measurable_estimate n
    unfold rootNError chart
    fun_prop
  · have he := critical_global_endpoint_negligible hc s m hm
    have hz : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ tendsto_const_nhds)
    have hh := pair_error_negligible he hz
    convert hh using 1
    funext n ω
    apply Prod.ext <;> simp [rootNError,endpointEstimate,shapeEstimate]

/-- Root-n limit in the two reported coefficients: the fast endpoint
drops out of the differential, leaving a rank-one Gaussian law. -/
theorem critical_reported_joint_limit {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (rootNError m.estimate (unchart c 2))
      atTop (fun p : ℝ × ℝ ↦ (-(c/4)*p.2,(1/4)*p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4)) := by
  let M : EstimatorSequence Ω (ℝ × ℝ) :=
    ⟨fun n ω ↦ chart (m.estimate n ω),fun n ↦ by
      have hh := m.measurable_estimate n
      unfold chart
      fun_prop⟩
  have h := critical_rootN_chart_limit hc s m hm
  have hδ := Reparam.delta_method (m:=M) (critical_chart_scale_derivative (e:=c))
    (by unfold unchart; fun_prop) h
  have hδ' : TendstoInDistribution (rootNError (fun n ω ↦ unchart (M.estimate n ω).1 (M.estimate n ω).2) (unchart c 2))
      atTop (fun p : ℝ × ℝ ↦ (-(c/4)*p.2,(1/4)*p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4)) := by
    refine hδ.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun p ↦ ?_)
    apply Prod.ext <;> simp [Function.comp_def] <;> ring
  apply limit_of_sub_tendstoInMeasure hδ'
  · intro n
    exact ((measurable_const (a:=Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable
  · have hcons := consistent_of_rootN_limit (m:=M) h
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp only [sub_zero]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hcons) 2 (by norm_num))
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw
    by_contra! hb
    have hs : (m.estimate n ω).2 ≠ 0 := by
      intro he
      have he' : (M.estimate n ω).2 = 0 := by simp [M,chart,he]
      have hh : (2:ℝ) ≤ ‖M.estimate n ω-(c,2)‖ := by
        rw [Prod.norm_def]
        apply (le_max_right _ _).trans' ?_
        change (2:ℝ)≤|(M.estimate n ω).2-2|
        rw [he']
        norm_num
      exact hb hh
    have he : unchart (M.estimate n ω).1 (M.estimate n ω).2 = m.estimate n ω :=
      unchart_chart hs
    change ε≤‖rootNError m.estimate (unchart c 2) n ω -
      rootNError (fun n ω ↦ unchart (M.estimate n ω).1 (M.estimate n ω).2) (unchart c 2) n ω‖ at hw
    simp only [rootNError,he,sub_self,norm_zero] at hw
    linarith


/-- Physical GPD density is exactly linear in the distance from the
endpoint at xi = -1/2. The endpoint itself is the negative-shape chart's
scale coordinate; there is no third free coordinate. -/
theorem critical_density_gap {c d : ℝ} (hc : 0<c) (hd : 0<d) (hdc : d≤c) :
    density (c-d) (c/2) (-1/2) = (2/c^2)*d := by
  rw [density_chart hc (by norm_num : (1:ℝ)<2) (by linarith : 0≤c-d) (by linarith : c-d<c),
    show (2:ℝ)-1=1 by norm_num,Real.rpow_one]
  field_simp [hc.ne']
  ring

theorem critical_physical_endpoint_variance {c : ℝ} (hc : 0<c) :
    2/(2/c^2)=c^2 := by field_simp [hc.ne']

theorem critical_shape_information :
    (∫ x, (2:ℝ)⁻¹+Real.log (1-x) ∂powerBetaLaw 2)=0 ∧
    Var[fun x ↦ (2:ℝ)⁻¹+Real.log (1-x); powerBetaLaw 2] = 1/4 := by
  obtain ⟨hm,hv⟩ := shape_score_information (by norm_num : (0:ℝ)<2)
  exact ⟨hm,by norm_num at hv ⊢; exact hv⟩

/-- Same physical-scale joint law as the equivariance theorem, with the
endpoint variance written directly in the product of Gaussian measures. -/
theorem critical_global_joint_product {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-c),rootNError (shapeEstimate m) 2 n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (c^2).toNNReal).prod (gaussianReal 0 4)) := by
  have h := critical_global_joint_limit_scaled hc s m hm
  refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  let g : ℝ → ℝ := fun x ↦ c*x
  have hg : Measurable g := continuous_const.mul continuous_id |>.measurable
  have hmap : (gaussianReal 0 1).map g = gaussianReal 0 (c^2).toNNReal := by
    unfold g
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.coe_toNNReal _ (sq_nonneg c)]
  have he : (⟨((gaussianReal 0 1).prod (gaussianReal 0 4)).map (Prod.map g id),inferInstance⟩ :
      ProbabilityMeasure (ℝ × ℝ)) =
      ⟨((gaussianReal 0 (c^2).toNNReal).prod (gaussianReal 0 4)).map id,inferInstance⟩ :=
    Subtype.ext (by
      change ((gaussianReal 0 1).prod (gaussianReal 0 4)).map (Prod.map g id) =
        ((gaussianReal 0 (c^2).toNNReal).prod (gaussianReal 0 4)).map id
      rw [← Measure.map_prod_map _ _ hg measurable_id,Measure.map_id,hmap,Measure.map_id])
  exact he ▸ h.tendsto

end Asymptotics.Endpoint.GPDJoint
end
