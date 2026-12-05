module

public import Asymptotics.Families.SupportMixed
public import Asymptotics.Families.ParetoClanFractionalFit
public import Asymptotics.Families.ParetoClanJointScore
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.TriangCharacteristic
public import Asymptotics.Endpoint.GPDCritical

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal NNReal InnerProductSpace Matrix
namespace Asymptotics.ParetoClanMixed
open ParetoClanEdgeScore ParetoClanFractionalScore ParetoClanFractionalFit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => GB2.Parameter

theorem fit_crossing_disagreement {p : V} (hp : p∈GB2.domain)
    (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    let A n := {w | v<rate p n*fit hp ha sample n w}
    let B n := {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
        0<localScore sample n v w}
    Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0) := by
  let A n := {w | v<rate p n*fit hp ha sample n w}
  let B n := {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
        0<localScore sample n v w}
  change Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0)
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro ε hε
  obtain ⟨k,hk,hG⟩ := good_probability hp ha ha2 sample v (ε/2) (by positivity)
  filter_upwards [hG,eventually_gt_atTop (0:ℕ)] with n hC hn
  have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn
  let C := {w | ¬good p k (fun i : Fin n ↦ sample.obs i w)}
  have he (w : Ω) (hg : good p k (fun i : Fin n ↦ sample.obs i w)) : w∈A n ↔ w∈B n := by
    rw [show w∈A n ↔ v<rate p n*fitData hp ha n (fun i : Fin n ↦ sample.obs i w) from Iff.rfl,
      fit_tail_on_good hp ha _ hg v hk hr]
    have he : (∀ i : Fin n,0<sample.obs i w+v/rate p n) ↔
        Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v := by
      unfold Edge.feasible
      constructor
      · intro h i hi
        have hh := mul_pos hr (h ⟨i,hi⟩)
        rw [mul_add,mul_div_cancel₀ _ hr.ne'] at hh
        exact hh
      · intro h i
        have hh := div_pos (h i i.isLt) hr
        rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at hh
        exact hh
    rw [he]
    change (_ ∨ 0<∑ i : Fin n,outwardScore p (sample.obs i w+v/rate p n)) ↔
      (_ ∨ 0<localScore sample n v w)
    unfold localScore
    rw [div_pos_iff_of_pos_right hr,
      Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+v/rate p n))]
  have hsub : (A n \ B n) ∪ (B n \ A n) ⊆ C := by
    intro w hw hg
    rcases hw with hw|hw
    · exact hw.2 ((he w hg).mp hw.1)
    · exact hw.2 ((he w hg).mpr hw.1)
  exact (measureReal_mono (μ:=P) hsub).trans_lt (hC.trans (by linarith))

/-- The held-nuisance endpoint fit is jointly asymptotically independent
of any square integrable regular score block with an ordinary CLT. -/
theorem fractional_fit_score_joint {p : V} (hp : p∈GB2.domain)
    (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p))
    {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
    (G : ℝ → E) (hG : Measurable G) (hG2 : MemLp G 2 (distanceLaw p))
    {R : Measure E} [IsProbabilityMeasure R]
    (hclt : TendstoInDistribution (normalizedScore sample G) atTop id (fun _ ↦ P) R) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    TendstoInDistribution (fun n w ↦ (rate p n*fit hp ha sample n w, normalizedScore sample G n w))
      atTop id (fun _ ↦ P) (L.prod R) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let a := exponent p
  let := Endpoint.poissonLaw_probability a
  let Q := Endpoint.poissonLaw a
  let L := Q.map (Endpoint.poissonRoot a)
  let hm := Endpoint.measurable_poissonRoot a
  let := (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr (inferInstance : IsProbabilityMeasure Q)
  apply SupportMixed.joint_of_mixed_char_any_tail
    (fun n ↦ (fit_aemeasurable hp ha sample n).const_mul _) hclt.forall_aemeasurable
  intro v u
  let A n := {w | v<rate p n*fit hp ha sample n w}
  let B n := {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
        0<localScore sample n v w}
  let C n := {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
      0<Edge.score (distanceLaw p) a (rate p n) n (fun i ↦ sample.obs i w) v}
  let g n w := Complex.exp ((↑⟪normalizedScore sample G n w,u⟫:ℂ)*Complex.I)
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : E ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (w : Ω) : ‖g n w‖≤1 := by simp [g,Complex.norm_exp]
  have hA (n : ℕ) : NullMeasurableSet (A n) P :=
    nullMeasurableSet_lt aemeasurable_const ((fit_aemeasurable hp ha sample n).const_mul _)
  have hB (n : ℕ) : NullMeasurableSet (B n) P := by
    apply SupportMixed.crossing_nullMeasurable sample _ n v _ 0
    unfold localScore
    have hobs (i : ℕ) : AEMeasurable (fun w ↦ outwardScore p (sample.obs i w+v/rate p n)) P :=
      ((ParetoClanThreshold.score_continuous p).neg.measurable.comp measurable_log).comp_aemeasurable
        ((sample.law i).aemeasurable.add_const _)
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hobs i).div_const _
  have hC (n : ℕ) : NullMeasurableSet (C n) P :=
    SupportMixed.crossing_nullMeasurable sample _ n v (SupportMixed.raw_score_aemeasurable sample _ _ n v) 0
  have hQ : L.real (Ioi v)=Q.real (Endpoint.poissonThresholdCrossing a v 0) := by
    rw [Measure.real,Measure.map_apply hm measurableSet_Ioi,← Measure.real]
    apply measureReal_congr
    filter_upwards [Endpoint.poisson_path_limit ha ha2] with w hw
    exact Endpoint.poisson_root_tail hw.2.2.1 hw.1 hw.2.1
  rw [hQ]
  apply SupportMixed.mixed_tail_transfer hA hB g hg hg1
    (fit_crossing_disagreement hp ha ha2 sample v)
  apply SupportMixed.mixed_tail_transfer hB hC g hg hg1
    (SupportMixed.crossing_disagreement (edge_law hp) (edge_density hp) ha ha2 sample v
      (fun n w ↦ localScore sample n v w)
      (ParetoClanFractionalResidual.actualScore_error_all hp ha ha2 sample v))
  exact SupportMixed.fractional_mixed_crossing (edge_law hp) (edge_density hp) ha ha2 sample G hG hG2 hclt v u


@[expose] noncomputable def nuisanceScore (p : V) (d : ℝ) : V := GB2.score (log d) p

theorem log_map_distance (p : V) : (distanceLaw p).map log = GB2.law p := by
  rw [distanceLaw_map,Measure.map_map measurable_log measurable_exp]
  simp [Function.comp_def]

theorem nuisanceMoments {p : V} (hp : p∈GB2.domain) :
    ScoreMoments (distanceLaw p) (nuisanceScore p) (GB2.information p) := by
  have h := GB2.scoreMoments hp
  have hm : Measurable (nuisanceScore p) := h.measurable_score.comp measurable_log
  refine ⟨h.posDef,hm,?_,?_,?_⟩
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GB2.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.square_integrable v
    rw [← log_map_distance p,memLp_map_measure_iff
      hv.aestronglyMeasurable
      measurable_log.aemeasurable] at hL
    exact hL
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GB2.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.centered v
    rw [← log_map_distance p,integral_map measurable_log.aemeasurable
      hv.aestronglyMeasurable] at hL
    exact hL
  · intro v
    have hv : Measurable (fun x : ℝ ↦ ⟪GB2.score x p,v⟫) := by exact continuous_inner.measurable.comp (h.measurable_score.prodMk measurable_const)
    have hL := h.variance v
    rw [← log_map_distance p,variance_map
      hv.aemeasurable
      measurable_log.aemeasurable] at hL
    exact hL

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def freeInformation (p : V) (e : Fin k ↪ Fin 4) :=
  (GB2.information p).submatrix e e

@[expose] noncomputable def freeScore (p : V) (e : Fin k ↪ Fin 4) (d : ℝ) : F :=
  (Held.includeCoordinates e).adjoint (nuisanceScore p d)

theorem freeMoments {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4) :
    ScoreMoments (distanceLaw p) (freeScore p e) (freeInformation p e) := by
  have H := Held.scoreMoments_restrict (nuisanceMoments hp) (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e).injective
  rwa [Held.includeCoordinates_information] at H

/-- Inverse-information score, not an estimator at a fitted endpoint. -/
@[expose] noncomputable def influence (p : V) (e : Fin k ↪ Fin 4) (d : ℝ) : F :=
  op (freeInformation p e)⁻¹ (freeScore p e d)

theorem influence_measurable {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4) :
    Measurable (influence p e) :=
  (op (freeInformation p e)⁻¹).continuous.measurable.comp (freeMoments hp e).measurable_score

theorem influence_memLp {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4) :
    MemLp (influence p e) 2 (distanceLaw p) := by
  apply (op (freeInformation p e)⁻¹).comp_memLp'
  apply MemLp.of_eval_piLp
  intro i
  convert (freeMoments hp e).square_integrable (EuclideanSpace.basisFun (Fin k) ℝ i) using 1
  funext x
  change freeScore p e x i = ⟪freeScore p e x, EuclideanSpace.basisFun (Fin k) ℝ i⟫
  rw [real_inner_comm,EuclideanSpace.basisFun_inner]

theorem influence_clt {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (normalizedScore s (influence p e)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (freeInformation p e)⁻¹) := by
  have H := (freeMoments hp e).inverse_information_clt s
  convert H using 2
  funext w
  simp [influence,normalizedScore,map_sum,map_smul]

theorem fractional_fit_influence_joint {p : V} (hp : p∈GB2.domain)
    (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) (e : Fin k ↪ Fin 4) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    TendstoInDistribution
      (fun n w ↦ (rate p n*fit hp ha sample n w, normalizedScore sample (influence p e) n w))
      atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) :=
  fractional_fit_score_joint hp ha ha2 sample (influence p e)
    (influence_measurable hp e) (influence_memLp hp e) (influence_clt hp e sample)


theorem cross_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1)
    (v : V) :
    Integrable (fun d ↦ |outwardScore p d| * |⟪nuisanceScore p d,v⟫|) (distanceLaw p) := by
  obtain ⟨C,hC,N,hB⟩ := GB2.score_hessian_growth (S:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  let K := (1+p 0*(p 1+p 2))*C*‖v‖
  have hcoef : 0≤1+p 0*(p 1+p 2) := le_add_of_nonneg_right (mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le)) |>.trans' zero_le_one
  have hK : 0≤K := mul_nonneg (mul_nonneg hcoef hC) (norm_nonneg _)
  have hα : ∃ t : ℝ, 1<t ∧ t<p 0*p 1 := exists_between ha
  obtain ⟨t,ht,ht'⟩ := hα
  have hi := ParetoClanThreshold.exp_integrable hp (t:= -t) (by linarith)
    (by have H := mul_pos hp.1 hp.2.2.1; linarith)
  -- For the critical/subcritical cross product, use an integer power majorant
  -- with the critical exponent 3/2 when available; the general claim below
  -- is only used at alpha=2.
  have hm : Measurable (fun d ↦ |outwardScore p d| * |⟪nuisanceScore p d,v⟫|) := by
    have h1 : Measurable (outwardScore p) :=
      (ParetoClanThreshold.score_continuous p).neg.measurable.comp measurable_log
    have h2 : Measurable (fun d ↦ ⟪nuisanceScore p d,v⟫) :=
      continuous_inner.measurable.comp ((nuisanceMoments hp).measurable_score.prodMk measurable_const)
    fun_prop
  rw [distanceLaw_map,integrable_map_measure hm.aestronglyMeasurable measurable_exp.aemeasurable]
  -- Use a polynomial of sufficiently high integer order to absorb the
  -- logarithmic score at the integrable inverse-distance power.
  obtain ⟨m,hm'⟩ := exists_nat_gt (t/(t-1))
  have hPow : 1≤(m:ℝ) := by
    have hdiv : 1<t/(t-1) := (lt_div_iff₀ (by linarith)).mpr (by linarith)
    linarith
  have hpoly := GB2.growthProfile_pow_integrable hp (N*m)
  apply ((hi.add hpoly).const_mul K).mono'
    (hm.comp measurable_exp).aestronglyMeasurable
  filter_upwards [] with y
  change ‖|outwardScore p (exp y)| * |⟪nuisanceScore p (exp y),v⟫|‖ ≤
    K*(exp (-t*y)+(TrGamma.growthProfile 0 y)^(N*m))
  rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
  simp only [outwardScore,nuisanceScore,log_exp,abs_neg,ParetoClanThreshold.score,abs_mul,
    abs_of_pos (exp_pos _)]
  have hA := ParetoClanThreshold.coefficient_bound hp y
  have hB' := (abs_real_inner_le_norm (GB2.score y p) v).trans
    (mul_le_mul_of_nonneg_right (hB y p (mem_singleton p)).1 (norm_nonneg _))
  have hg : 0 ≤ (TrGamma.growthProfile 0 y)^N := by positivity [TrGamma.growthProfile_one_le 0 y]
  calc
    _ ≤ (1+p 0*(p 1+p 2))*exp (-y)*(C*(TrGamma.growthProfile 0 y)^N*‖v‖) :=
      mul_le_mul (mul_le_mul_of_nonneg_right hA (exp_pos _).le) hB'
        (abs_nonneg _) (mul_nonneg hcoef (exp_pos _).le)
    _ = K*(exp (-y)*(TrGamma.growthProfile 0 y)^N) := by dsimp [K]; ring
    _ ≤ _ := by
      apply mul_le_mul_of_nonneg_left _ hK
      let a := exp (-y)
      let b := (TrGamma.growthProfile 0 y)^N
      have ha' : 0<a := exp_pos _
      have hb : 1≤b := one_le_pow₀ (TrGamma.growthProfile_one_le _ _)
      have ht0 : 0<t-1 := by linarith
      have he : exp (-t*y)=a^t := by dsimp [a]; rw [← Real.exp_mul]; congr 1; ring
      rw [he,pow_mul]
      change a*b≤a^t+b^m
      by_cases hab : b≤a^(t-1)
      · have hh := mul_le_mul_of_nonneg_left hab ha'.le
        have heq : a*a^(t-1)=a^t := by
          calc
            a*a^(t-1) = a^(1:ℝ)*a^(t-1) := by rw [Real.rpow_one]
            _ = a^t := by rw [← Real.rpow_add ha',show 1+(t-1)=t by ring]
        rw [heq] at hh
        exact hh.trans (le_add_of_nonneg_right (pow_nonneg (zero_le_one.trans hb) _))
      · have hab' : a^(t-1)≤b := le_of_not_ge hab
        have hle := Real.rpow_le_rpow (Real.rpow_nonneg ha'.le _) hab' (inv_nonneg.mpr ht0.le)
        rw [← Real.rpow_mul ha'.le,mul_inv_cancel₀ ht0.ne',Real.rpow_one] at hle
        have hmul := mul_le_mul_of_nonneg_right hle (zero_le_one.trans hb)
        have hh : b^(t-1)⁻¹*b=b^((t-1)⁻¹+1) := by
          rw [← Real.rpow_add_one (zero_lt_one.trans_le hb).ne']
        rw [hh] at hmul
        have hx : (t-1)⁻¹+1≤(m:ℝ) := by
          have hEq : (t-1)⁻¹+1=t/(t-1) := by field_simp; ring
          rw [hEq]
          exact hm'.le
        have hbpow := Real.rpow_le_rpow_of_exponent_le hb hx
        rw [Real.rpow_natCast] at hbpow
        exact hmul.trans (hbpow.trans (le_add_of_nonneg_left (Real.rpow_nonneg ha'.le _)))


/-- Critical endpoint score and ordinary inverse-information nuisance
score have a product Gaussian limit for every held slice. -/
theorem critical_score_influence_joint {p : V} (hp : p∈GB2.domain)
    (ha : p 0*p 1=2) (s : IIDSample P (distanceLaw p)) (e : Fin k ↪ Fin 4) :
    TendstoInDistribution
      (fun n w ↦ ((∑ i ∈ Finset.range n,outwardScore p (s.obs i w))/Endpoint.criticalRate n,
        normalizedScore s (influence p e) n w))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2).toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  have hf : Measurable (outwardScore p) :=
    (ParetoClanThreshold.score_continuous p).neg.measurable.comp measurable_log
  have hfi : Integrable (outwardScore p) (distanceLaw p) := by
    rw [distanceLaw_map,integrable_map_measure hf.aestronglyMeasurable measurable_exp.aemeasurable]
    simpa [Function.comp_def,outwardScore,log_exp] using
      (score_integrable hp (show 1<p 0*p 1 by rw [ha]; norm_num)).neg
  have hc (v : F) : Integrable (fun d ↦ |outwardScore p d| * |⟪influence p e d,v⟫|) (distanceLaw p) := by
    let A := Held.includeCoordinates e
    let B := op (freeInformation p e)⁻¹
    have he (d : ℝ) : ⟪influence p e d,v⟫ = ⟪nuisanceScore p d,A (B.adjoint v)⟫ := by
      unfold influence freeScore
      rw [← ContinuousLinearMap.adjoint_inner_right,ContinuousLinearMap.adjoint_inner_left]
    simpa only [he] using cross_integrable hp (show 1<p 0*p 1 by rw [ha]; norm_num) (A (B.adjoint v))
  have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|(Endpoint.criticalRate n)⁻¹| * |(sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    apply Endpoint.GPDJoint.critical_sqrt_ratio.congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by linarith)
    have hR : 0<Endpoint.criticalRate n := sqrt_pos.mpr (mul_pos (by linarith) (log_pos hn'))
    rw [abs_of_pos (inv_pos.mpr hs),abs_of_pos (inv_pos.mpr hR)]
    field_simp [hs.ne',hR.ne']
    nlinarith [sq_sqrt (show 0≤(n:ℝ) by positivity)]
  have hF := critical_truth_score hp ha s
  have hF' : TendstoInDistribution (Endpoint.Triang.rowSum s (outwardScore p)
      (fun n ↦ (Endpoint.criticalRate n)⁻¹)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2).toNNReal) := by
    apply hF.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by unfold Endpoint.Triang.rowSum; ring
  have H := SupportMixed.critical_mixed_rows s hf (influence_measurable hp e) hfi
    ((influence_memLp hp e).integrable (by norm_num)) hc _ hr hF' (influence_clt hp e s)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    apply Prod.ext
    · unfold Endpoint.Triang.rowSum
      ring
    · rfl

end Asymptotics.ParetoClanMixed
