module

public import Asymptotics.Endpoint.GEVCriticalGlobal
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Edge.General
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.Probability.Independence.CharacteristicFunction

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Logarithmic weights of the first inverse-distance moment are integrable
at the critical Weibull law. -/
theorem critical_log_power_integrable {a q : ℝ} (ha : 0<a) (hq : -(3/2:ℝ)<q) :
    Integrable (fun d ↦ d^q*Real.log d) (distanceLaw a 2) := by
  have h1 := distance_power_integrable (β:=q-1/2) ha (by norm_num : (1:ℝ)<2) (by linarith)
  have h2 := distance_power_integrable (β:=q+1) ha (by norm_num : (1:ℝ)<2) (by linarith)
  apply ((h1.const_mul 2).add h2).mono' (by fun_prop)
  filter_upwards [(edgeLaw ha (by norm_num : (0:ℝ)<2)).distance_pos] with d hd
  simp only [Pi.add_apply,Real.norm_eq_abs,abs_mul,abs_of_pos (Real.rpow_pos_of_pos hd q)]
  by_cases h : d≤1
  · have hh := Real.abs_log_mul_self_rpow_lt d (1/2) hd h (by norm_num)
    rw [abs_mul,abs_of_pos (Real.rpow_pos_of_pos hd _)] at hh
    have hm := mul_le_mul_of_nonneg_left hh.le (Real.rpow_nonneg hd.le (q-1/2))
    have he : d^(q-1/2)*(|Real.log d| *d^(1/2:ℝ)) = d^q* |Real.log d| := by
      calc
        _ = (d^(q-1/2)*d^(1/2:ℝ))*|Real.log d| := by ring
        _ = _ := by rw [← Real.rpow_add hd,show q-1/2+1/2=q by ring]
    rw [he] at hm
    linarith [Real.rpow_nonneg hd.le (q+1)]
  · have hl : |Real.log d|≤d := by
      rw [abs_of_nonneg (Real.log_nonneg (le_of_not_ge h))]
      linarith [Real.log_le_sub_one_of_pos hd]
    have hh := mul_le_mul_of_nonneg_left hl (Real.rpow_nonneg hd.le q)
    rw [show d^q*d=d^(q+1) by rw [Real.rpow_add hd,Real.rpow_one]] at hh
    exact hh.trans (by linarith [Real.rpow_nonneg hd.le (q-1/2)])

theorem critical_inverse_nuisance_integrable {a : ℝ} (ha : 0<a) :
    Integrable (fun d ↦ d⁻¹ • nuisanceScore a 2 d) (distanceLaw a 2) := by
  apply Integrable.of_eval_piLp
  intro i
  have h1 := distance_power_integrable (β:=1) ha (by norm_num : (1:ℝ)<2) (by norm_num)
  simp only [Real.rpow_one] at h1
  have hi := inverse_distance_integrable ha (by norm_num : (1:ℝ)<2)
  have hl := critical_log_power_integrable (q:=-1) ha (by norm_num)
  simp only [Real.rpow_neg_one] at hl
  have hl1 := critical_log_power_integrable (q:=1) ha (by norm_num)
  simp only [Real.rpow_one] at hl1
  fin_cases i
  · apply ((h1.const_mul (2/a^3)).sub (hi.const_mul (2/a))).congr
    filter_upwards [(edgeLaw ha (by norm_num : (0:ℝ)<2)).distance_pos] with d hd
    change (2/a^3)*d-(2/a)*d⁻¹ = d⁻¹*(2/a*((d/a)^((2:ℝ))-1))
    rw [Real.rpow_two]
    field_simp [hd.ne',ha.ne']
    <;> ring
  · apply (((hi.const_mul (1/2)).add hl).sub (hi.const_mul (Real.log a))).sub
      ((hl1.sub (h1.const_mul (Real.log a))).const_mul (a^2)⁻¹) |>.congr
    filter_upwards [(edgeLaw ha (by norm_num : (0:ℝ)<2)).distance_pos] with d hd
    change (1/2)*d⁻¹+d⁻¹*Real.log d-Real.log a*d⁻¹-
      (a^2)⁻¹*(d*Real.log d-Real.log a*d)=d⁻¹*((2:ℝ)⁻¹+
      (1-(d/a)^(2:ℝ))*Real.log (d/a))
    rw [Real.rpow_two,Real.log_div hd.ne' ha.ne']
    field_simp [hd.ne',ha.ne']
    <;> ring

theorem critical_cross_integrable {a : ℝ} (ha : 0<a) (v : Nuisance) :
    Integrable (fun d ↦ |d⁻¹-(∫ x,x⁻¹ ∂distanceLaw a 2)| *
      |⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹ (nuisanceScore a 2 d),v⟫|)
      (distanceLaw a 2) := by
  let := distanceLaw_probability (α:=2) ha
  let L := Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹
  let f : ℝ → ℝ := fun d ↦ d⁻¹-(∫ x,x⁻¹ ∂distanceLaw a 2)
  have h := (critical_inverse_nuisance_integrable ha).sub
    ((nuisance_moments ha (by norm_num : (1:ℝ)<2)).1.integrable one_le_two |>.smul
      (∫ x,x⁻¹ ∂distanceLaw a 2))
  have hf : Integrable (fun d ↦ f d • nuisanceScore a 2 d) (distanceLaw a 2) := by
    apply h.congr
    exact ae_of_all _ fun d ↦ by simp [f,sub_smul]
  have hh := L.integrable_comp hf
  have hh' : Integrable (fun d ↦ f d • L (nuisanceScore a 2 d)) (distanceLaw a 2) :=
    hh.congr (ae_of_all _ fun d ↦ by simp [Function.comp_apply,map_smul])
  have hv := (innerSL ℝ v).integrable_comp hh'
  apply hv.abs.congr
  exact ae_of_all _ fun d ↦ by
    simp [Function.comp_apply,real_inner_smul_right,real_inner_comm,abs_mul, f, L]


/-- Product limit for a scalar critical score and a correlated two-dimensional
ordinary score. Factorize only across the rates, not within the nuisance block. -/
theorem critical_mixed_rows {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} {G : ℝ → Nuisance}
    (hf : Measurable f) (hG : Measurable G)
    (hfi : Integrable f ν) (hGi : Integrable G ν)
    (hcross : ∀ v : Nuisance, Integrable (fun d ↦ |f d| * |⟪G d,v⟫|) ν)
    (u : ℕ → ℝ)
    (hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure Nuisance} [IsProbabilityMeasure R]
    (hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n ω ↦ (Triang.rowSum s f u n ω,normalizedScore s G n ω))
      atTop id (fun _ ↦ P) (Q.prod R) := by
  let pack : ℝ × Nuisance → Triang.E3 := fun x ↦ Triang.triplePack (x.1,x.2 0,x.2 1)
  let unpack : Triang.E3 → ℝ × Nuisance := fun x ↦ (x 0,WithLp.toLp 2 ![x 1,x 2])
  have hp : Continuous pack := Triang.triplePack_continuous.comp
    (continuous_fst.prodMk (((EuclideanSpace.proj 0).continuous.comp continuous_snd).prodMk
      ((EuclideanSpace.proj 1).continuous.comp continuous_snd)))
  have hU : Continuous unpack := by
    apply (EuclideanSpace.proj 0).continuous.prodMk
    apply (EuclideanSpace.equiv (𝕜:=ℝ) (ι:=Fin 2)).symm.continuous.comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp <;> exact (EuclideanSpace.proj _).continuous
  have hpu (x : ℝ × Nuisance) : unpack (pack x) = x := by
    apply Prod.ext
    · rfl
    · ext i
      fin_cases i <;> rfl
  let J n ω := (Triang.rowSum s f u n ω,normalizedScore s G n ω)
  have hm n : AEMeasurable (J n) P :=
    (hF.forall_aemeasurable n).prodMk (hN.forall_aemeasurable n)
  have hpack : TendstoInDistribution (fun n ω ↦ pack (J n ω)) atTop pack
      (fun _ ↦ P) (Q.prod R) := by
    apply TendstoInDistribution.of_tendsto_charFun
      (fun n ↦ hp.measurable.comp_aemeasurable (hm n)) hp.measurable.aemeasurable
    intro t
    let w : Nuisance := WithLp.toLp 2 ![t 1,t 2]
    let g : ℝ → ℝ := fun d ↦ ⟪G d,w⟫
    let v (n : ℕ) := (Real.sqrt (n:ℝ))⁻¹
    have hg : Measurable g := continuous_inner.measurable.comp (hG.prodMk measurable_const)
    have hgi : Integrable g ν := hGi.inner_const w
    have hinner (x : ℝ × Nuisance) : ⟪pack x,t⟫ = t 0*x.1+⟪x.2,w⟫ := by
      unfold pack
      rw [Triang.inner_triplePack]
      simp [w,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply]
      ring
    have htarget : charFun ((Q.prod R).map pack) t = charFun Q (t 0)*charFun R w := by
      rw [charFun_apply,integral_map hp.measurable.aemeasurable (by fun_prop)]
      have he : (fun x : ℝ × Nuisance ↦ Complex.exp ((↑⟪pack x,t⟫:ℂ)*Complex.I)) =
          fun x ↦ Triang.phase (t 0*x.1)*Triang.phase ⟪x.2,w⟫ := by
        funext x
        rw [hinner,← Triang.phase_add]
        unfold Triang.phase
        rw [mul_comm]
      rw [he,integral_prod_mul (fun x : ℝ ↦ Triang.phase (t 0*x)) (fun z : Nuisance ↦ Triang.phase ⟪z,w⟫)]
      rw [charFun_apply_real,charFun_apply]
      congr 1 <;> apply integral_congr_ae <;> exact ae_of_all _ fun x ↦ by
        unfold Triang.phase
        push_cast
        ring_nf
    rw [htarget]
    let A n := ∫ d,Triang.phase ((t 0*u n)*f d) ∂ν
    let B n := ∫ d,Triang.phase (v n*g d) ∂ν
    let D n := ∫ d,Triang.phase ((t 0*u n)*f d+v n*g d) ∂ν
    have hF' := hF.tendsto_charFun (t 0)
    rw [Measure.map_id] at hF'
    simp_rw [Triang.rowSum_char s hf u] at hF'
    have hN' := hN.tendsto_charFun w
    rw [Measure.map_id] at hN'
    have hnchar (n : ℕ) : charFun (P.map (normalizedScore s G n)) w = B n^n := by
      rw [charFun_apply,integral_map (hN.forall_aemeasurable n) (by fun_prop)]
      rw [← Triang.iid_phase_power s (hg.const_mul (v n)) n]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        unfold normalizedScore Triang.phase g v
        dsimp only
        rw [real_inner_smul_left, sum_inner, ← Finset.mul_sum]
        push_cast
        ring_nf
    simp_rw [hnchar] at hN'
    have hjchar (n : ℕ) : charFun (P.map (fun ω ↦ pack (J n ω))) t = D n^n := by
      rw [charFun_apply,integral_map (show AEMeasurable (fun ω ↦ pack (J n ω)) P from hp.measurable.comp_aemeasurable (hm n)) (by fun_prop)]
      unfold D
      have hpw := Triang.iid_phase_power s (k:=fun d ↦ (t 0*u n)*f d+v n*g d)
        ((hf.const_mul (t 0*u n)).add (hg.const_mul (v n))) n
      rw [← hpw]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        dsimp only
        rw [hinner]
        unfold J Triang.rowSum normalizedScore Triang.phase g v
        rw [real_inner_smul_left,sum_inner,Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum]
        push_cast
        ring_nf
    have hProd : Tendsto (fun n ↦ A n^n*B n^n) atTop (𝓝 (charFun Q (t 0)*charFun R w)) := hF'.mul hN'
    have he : Tendsto (fun n ↦ ‖D n^n-A n^n*B n^n‖) atTop (𝓝 0) := by
      let C := (∫ d,|f d| * |g d| ∂ν)+(∫ d,|f d| ∂ν)*(∫ d,|g d| ∂ν)
      have hlim := hu.const_mul (|t 0| * C)
      rw [mul_zero] at hlim
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim (fun _ ↦ norm_nonneg _)
      intro n
      have ha : ‖A n‖≤1 := Triang.phase_mean_norm_le (hf.const_mul _)
      have hb : ‖B n‖≤1 := Triang.phase_mean_norm_le (hg.const_mul _)
      have hd : ‖D n‖≤1 := Triang.phase_mean_norm_le ((hf.const_mul _).add (hg.const_mul _))
      have hab : ‖A n*B n‖≤1 := by
        rw [norm_mul]
        nlinarith only [mul_le_mul ha hb (norm_nonneg _) zero_le_one]
      have hh := Triang.phase_cov_bound hf hg hfi hgi (hcross w) (t 0*u n) (v n)
      change ‖D n-A n*B n‖≤_ at hh
      have hpow := Triang.pow_close (D n) (A n*B n) hd hab n
      rw [mul_pow] at hpow
      refine hpow.trans ((mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg n)).trans_eq ?_)
      simp only [abs_mul]
      change _ = |t 0| * C * ((n:ℝ)*(|u n| * |v n|))
      ring
    have he' : Tendsto (fun n ↦ D n^n-A n^n*B n^n) atTop (𝓝 0) := by
      apply (tendsto_iff_norm_sub_tendsto_zero).mpr
      simpa only [sub_zero] using he
    have hh := he'.add hProd
    simp only [zero_add] at hh
    refine hh.congr fun n ↦ ?_
    change _ = charFun (P.map (fun ω ↦ pack (J n ω))) t
    rw [hjchar]
    ring
  exact (hpack.continuous_comp hU).congr
    (fun n ↦ ae_of_all _ fun ω ↦ hpu (J n ω)) (ae_of_all _ hpu)


theorem critical_inverse_score_joint {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2,
        Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹
          (normalizedScore s (nuisanceScore a 2) n ω)))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod
        (multivariateGaussian 0 (information a 2)⁻¹)) := by
  let := distanceLaw_probability (α:=2) ha
  let ν := distanceLaw a 2
  let k := coefficient a 2
  have hk : 0<k := (edgeLaw ha (by norm_num : (0:ℝ)<2)).coefficient_pos
  have hk' : k=(a⁻¹)^2 := by unfold k coefficient; rw [Real.rpow_two]
  let f : ℝ → ℝ := fun d ↦ d⁻¹-(∫ x,x⁻¹ ∂ν)
  let L := Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹
  let G := fun d ↦ L (nuisanceScore a 2 d)
  let u n := k⁻¹*(criticalRate n)⁻¹
  have hf : Measurable f := by unfold f; fun_prop
  have hG : Measurable G :=
    L.continuous.measurable.comp (nuisance_score_moments ha (by norm_num : (1:ℝ)<2)).measurable_score
  have hfi : Integrable f ν := (inverse_distance_integrable ha (by norm_num : (1:ℝ)<2)).sub (integrable_const _)
  have hGi : Integrable G ν := L.integrable_comp
    ((nuisance_moments ha (by norm_num : (1:ℝ)<2)).1.integrable one_le_two)
  have hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    have h := GPDJoint.critical_cross_scale.const_mul k⁻¹
    rw [mul_zero] at h
    apply h.congr
    intro n
    unfold u
    rw [abs_mul,abs_of_pos (inv_pos.mpr hk),abs_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _)),
      abs_of_nonneg (inv_nonneg.mpr (show 0≤criticalRate n from Real.sqrt_nonneg _))]
    ring
  have hrow (n : ℕ) (ω : Ω) :
      Triang.rowSum s f u n ω =
        Edge.score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/k := by
    unfold Triang.rowSum f u Edge.score
    simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
    ring
  have hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P)
      (gaussianReal 0 (a^2).toNNReal) := by
    have h := critical_edge_score ha s 0
    simp only [mul_zero] at h
    let g : ℝ → ℝ := fun x ↦ k⁻¹*x
    have hg : Continuous g := continuous_const.mul continuous_id
    have hmap : (gaussianReal 0 ((a⁻¹)^2).toNNReal).map g = gaussianReal 0 (a^2).toNNReal := by
      unfold g
      rw [gaussianReal_map_const_mul,mul_zero]
      congr 1
      apply NNReal.eq
      rw [NNReal.coe_mul,Real.coe_toNNReal _ (by positivity),Real.coe_toNNReal _ (by positivity)]
      change k⁻¹^2*(a⁻¹)^2=a^2
      rw [hk']
      field_simp [ha.ne']
    have hl := h.continuous_comp hg
    have hl' : TendstoInDistribution (fun n ω ↦
        g (Edge.score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0))
        atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
      refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
      have he : (⟨(gaussianReal 0 ((a⁻¹)^2).toNNReal).map (g ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
          ⟨(gaussianReal 0 (a^2).toNNReal).map id,inferInstance⟩ := Subtype.ext (by
        change (gaussianReal 0 ((a⁻¹)^2).toNNReal).map (g ∘ id) =
          (gaussianReal 0 (a^2).toNNReal).map id
        rw [Function.comp_id,hmap,Measure.map_id])
      exact he ▸ hl.tendsto
    refine hl'.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    rw [hrow]
    unfold g
    ring
  have hnrow (n : ℕ) (ω : Ω) :
      normalizedScore s G n ω = L (normalizedScore s (nuisanceScore a 2) n ω) := by
    unfold normalizedScore G
    rw [map_smul,map_sum]
  have hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information a 2)⁻¹) :=
    (nuisance_score_clt ha (by norm_num : (1:ℝ)<2) s).congr
      (fun n ↦ ae_of_all _ fun ω ↦ (hnrow n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hj := critical_mixed_rows s hf hG hfi hGi (critical_cross_integrable ha) u hu hF hN
  exact hj.congr (fun n ↦ ae_of_all _ fun ω ↦ Prod.ext (hrow n ω) (hnrow n ω))
    (ae_of_all _ fun _ ↦ rfl)

theorem critical_oracle_joint {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInDistribution (criticalOracleError a b v) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
  apply limit_of_sub_tendstoInMeasure (critical_inverse_score_joint ha s)
  · intro n
    unfold criticalOracleError nuisance
    have hb' := b.measurable_estimate n
    have hv' := v.measurable_estimate n
    fun_prop
  · have he := critical_endpoint_oracle_linearization ha s b hb
    have hn := nuisance_oracle_linearization ha (by norm_num : (1:ℝ)<2) s v hv
    rw [tendstoInMeasure_iff_norm] at he hn ⊢
    intro ε hε
    have hh := (he ε hε).add (hn ε hε)
    simp only [add_zero,sub_zero] at hh
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh (fun _ ↦ bot_le)
    intro n
    refine (measure_mono (t := _ ∪ _) ?_).trans (measure_union_le _ _)
    intro ω hw
    simpa only [criticalOracleError,Prod.mk_sub_mk,Prod.norm_def,sub_zero,le_max_iff,
      mem_union,mem_ofPred_eq] using hw

/-- All-free critical GEV in the endpoint/physical scale/shape chart. -/
theorem critical_global_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    TendstoInDistribution (criticalMixedError a m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
  obtain ⟨b,hb⟩ := endpointOracle_exists ha (by norm_num : (1:ℝ)<2) s
  obtain ⟨v,hv⟩ := nuisanceOracle_exists ha (by norm_num : (1:ℝ)<2) s
  apply limit_of_sub_tendstoInMeasure (critical_oracle_joint ha s b v hb hv)
  · intro n
    unfold criticalMixedError chart nuisance
    have hm' := m.measurable_estimate n
    fun_prop
  · exact critical_oracle_transfer ha s m hm b v hb hv


@[expose] noncomputable def criticalMixedErrorAt (e0 a : ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (criticalRate n*((chart (m.estimate n ω)).1-e0),
    Real.sqrt (n:ℝ) • (nuisance (chart (m.estimate n ω))-nuisance (e0,a,2)))

theorem critical_global_joint_limit_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (criticalMixedErrorAt e0 a m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
  have h := critical_global_joint_limit ha s (shiftedEstimator e0 m) (shifted_globalFits e0 s m hm)
  have he : criticalMixedError a (shiftedEstimator e0 m) = criticalMixedErrorAt e0 a m := by
    funext n ω
    unfold criticalMixedError criticalMixedErrorAt shiftedEstimator
    dsimp only
    rw [chart_shift]
    rfl
  rwa [he] at h

theorem critical_global_endpoint_negligible_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*((chart (m.estimate n ω)).1-e0))
      atTop (fun _ ↦ 0) := by
  have h := (critical_global_joint_limit_at ha s m hm).continuous_comp (g:=Prod.fst) continuous_fst
  exact GPDJoint.critical_endpoint_negligible (boundedInProbability_of_limit h)

theorem critical_rootN_chart_limit_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,2))
      atTop (fun z : ℝ × Nuisance ↦ (0,z.2 0,z.2 1))
      (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
  let X := criticalMixedErrorAt e0 a m
  let Φ (z : ℝ × Nuisance) : Param := (0,z.2 0,z.2 1)
  have hΦ : Continuous Φ := by unfold Φ; fun_prop
  have hlim := (critical_global_joint_limit_at ha s m hm).continuous_comp hΦ
  apply limit_of_sub_tendstoInMeasure hlim
  · intro n
    have hm' := m.measurable_estimate n
    unfold rootNError chart
    exact (by fun_prop : Measurable _).aemeasurable
  · have he := critical_global_endpoint_negligible_at ha s m hm
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    convert he ε hε using 1
    funext n
    congr 1
    ext ω
    have hh : rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,2) n ω - Φ (X n ω) =
        (Real.sqrt (n:ℝ)*((chart (m.estimate n ω)).1-e0),0,0) := by
      unfold rootNError Φ X criticalMixedErrorAt nuisance
      ext <;> simp
    change ε≤‖rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,2) n ω - Φ (X n ω)-0‖ ↔ _
    rw [sub_zero,hh,Prod.norm_def,Prod.norm_def]
    simp [not_le_of_gt hε]

theorem critical_reported_joint_limit_at {e0 a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (rootNError m.estimate (unchart (e0,a,2)))
      atTop (fun z : ℝ × Nuisance ↦
        (-z.2 0,(2:ℝ)⁻¹*z.2 0-(a/(2:ℝ)^2)*z.2 1,((2:ℝ)^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
  let M : EstimatorSequence Ω Param :=
    ⟨fun n ω ↦ chart (m.estimate n ω),fun n ↦ by
      have h := m.measurable_estimate n
      unfold chart
      fun_prop⟩
  have h := critical_rootN_chart_limit_at ha s m hm
  have hδ := Reparam.delta_method (m:=M) (unchart_derivative (by norm_num : (2:ℝ) ≠ 0))
    (by unfold unchart; fun_prop) h
  have hδ' : TendstoInDistribution (rootNError (fun n ω ↦ unchart (M.estimate n ω)) (unchart (e0,a,2)))
      atTop (fun z : ℝ × Nuisance ↦
        (-z.2 0,(2:ℝ)⁻¹*z.2 0-(a/(2:ℝ)^2)*z.2 1,((2:ℝ)^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹)) := by
    simpa only [Function.comp_def,reportedDerivative_apply,zero_sub] using hδ
  apply limit_of_sub_tendstoInMeasure hδ'
  · intro n
    exact ((measurable_const (a:=Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable
  · have hc := consistent_of_rootN_limit (m:=M) h
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp only [sub_zero]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hc) 2 (by norm_num))
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw
    by_contra! hb
    have hs : (m.estimate n ω).2.2 ≠ 0 := by
      intro he
      have he' : (M.estimate n ω).2.2 = 0 := by simp [M,chart,he]
      have hh : (2:ℝ) ≤ ‖M.estimate n ω-(e0,a,2)‖ := by
        rw [Prod.norm_def,Prod.norm_def]
        apply (le_max_right _ _).trans' ?_
        apply (le_max_right _ _).trans' ?_
        change (2:ℝ) ≤ |(M.estimate n ω).2.2-2|
        rw [he',zero_sub,abs_neg,abs_of_nonneg (by linarith)]
      exact hb hh
    have he := unchart_chart hs
    have he' : unchart (M.estimate n ω) = m.estimate n ω := he
    change ε ≤ ‖rootNError m.estimate (unchart (e0,a,2)) n ω -
      rootNError (fun n ω ↦ unchart (M.estimate n ω)) (unchart (e0,a,2)) n ω‖ at hw
    simp only [rootNError,he',sub_self,norm_zero] at hw
    exact (not_le_of_gt hε) hw


end Asymptotics.Endpoint.GEV
end
