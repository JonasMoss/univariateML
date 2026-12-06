module

public import Asymptotics.Families.WeibullClanExpectedTail
public import Asymptotics.Families.WeibullClanFiniteEscape
public import Asymptotics.Confine.Blocks

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan
open GenGamma (spike spike_measurable)

@[expose] def chartDomain : Set (ℝ × ℝ × ℝ) := {p | 0<p.1 ∧ 0<p.2.2}

theorem pgw_chart_continuousOn (y : ℝ) :
    ContinuousOn (PGW.logChartDensity y) chartDomain := by
  intro p hp
  apply ContinuousAt.continuousWithinAt
  unfold PGW.logChartDensity PGW.logCore UnivariateML.PGWEnvelope.softplus
    UnivariateML.PGWEnvelope.loss
  have hb : p.1≠0 := hp.1.ne'
  have hc : p.2.2≠0 := hp.2.ne'
  have hpos : 1+exp (p.1*(y-p.2.1))≠0 := by positivity
  fun_prop (disch := assumption)

theorem expweibull_chart_continuousOn (y : ℝ) :
    ContinuousOn (ExpWeibull.logChartDensity y) chartDomain := by
  intro p hp
  apply ContinuousAt.continuousWithinAt
  unfold ExpWeibull.logChartDensity ExpWeibull.residueZ ExpWeibull.logcdfZ
  have hb : p.1≠0 := hp.1.ne'
  have hc : p.2.2≠0 := hp.2.ne'
  have hpos : 1-exp (-exp (p.1*(y-p.2.1)))≠0 :=
    (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _)))).ne'
  fun_prop (disch := assumption)

theorem pgw_log_sum {p : PGW.Param} (hp : p∈chartDomain) {n : ℕ} (y : Fin n → ℝ) :
    (∑ i, PGW.logChartDensity (y i) p)=
      UnivariateML.PGWEnvelope.logProduct y p.1 p.2.2 p.2.1 := by
  unfold UnivariateML.PGWEnvelope.logProduct
  apply Finset.sum_congr rfl
  intro i _
  unfold PGW.logChartDensity PGW.logCore UnivariateML.PGWEnvelope.logistic
  rw [log_mul (mul_pos hp.1 hp.2).ne' (div_pos (exp_pos _) (by positivity)).ne',
    log_mul hp.1.ne' hp.2.ne',log_div (exp_pos _).ne' (by positivity : 1+exp (p.1*(y i-p.2.1))≠0),
    log_exp]
  unfold UnivariateML.PGWEnvelope.softplus
  ring

theorem expweibull_log_sum {p : ExpWeibull.Param} (hp : p∈chartDomain) {n : ℕ} (y : Fin n → ℝ) :
    (∑ i, ExpWeibull.logChartDensity (y i) p)=
      UnivariateML.ShapeFacesExpWeibull.logLik (fun i ↦ exp (y i)) p.1 (exp p.2.1) p.2.2+
      ∑ i,y i := by
  let q : ExpWeibull.Param := (p.1,exp p.2.1,p.2.2)
  have hq : q∈ExpWeibull.domain := ⟨hp.1,exp_pos _,hp.2⟩
  have he (i : Fin n) : ExpWeibull.logChartDensity (y i) p =
      ExpWeibull.logDensity (exp (y i)) q+y i := by
    have H := ExpWeibull.logChartDensity_physical hq (y i)
    simpa only [q,log_exp] using H
  simp_rw [he,Finset.sum_add_distrib,ExpWeibull.sum_logDensity_eq]
  rfl

/-- PGW's finite large-shape limit is uniformly below the lower-threshold
trace, to any positive error, for every distinct block. -/
theorem pgw_large_shape_trace (n : ℕ) (hn : 2≤n) (y : Fin n → ℝ) (hy : Function.Injective y)
    (ε : ℝ) (hε : 0<ε) :
    ∃ B>0, ∀ q∈chartDomain, B<q.1 →
      (∑ i,PGW.logChartDensity (y i) q)/n≤lowerTrace n y+ε := by
  have hn' : 0<n := by omega
  obtain ⟨i,hi⟩ := minObs_attained hn' y
  obtain ⟨j,hj⟩ := maxObs_attained hn' y
  have hij : y i<y j := by
    by_contra! h
    have he (l : Fin n) : y l=y i := by
      have h₁ := minObs_le y l
      have h₂ := le_maxObs y l
      linarith
    have hh := hy ((he ⟨0,by omega⟩).trans (he ⟨1,by omega⟩).symm)
    exact (by decide : (0:ℕ)≠1) (congrArg Fin.val hh)
  have hnR : (0:ℝ)<n := by exact_mod_cast hn'
  have hbound : -(n:ℝ)*log ((∑ l,(y l-y i))/n)<n*(lowerTrace n y+ε) := by
    rw [hi,lowerTrace]
    nlinarith
  obtain ⟨B,hB,H⟩ := pgw_large_shape_neighborhood hij
    (fun l ↦ hi ▸ minObs_le y l) (fun l ↦ hj ▸ le_maxObs y l) hbound
  refine ⟨B,hB,fun q hq hb ↦ ?_⟩
  rw [pgw_log_sum hq]
  apply le_of_lt
  apply (div_lt_iff₀ hnR).mpr
  simpa only [mul_comm] using H (μ:=q.2.1) hb hq.2

/-- EW's finite large-shape profile tends to its optimized upper power
trace. The theorem uses the existing existence-library profile, without
requiring a bound on the other (small-shape) trace. -/
theorem expweibull_large_shape_trace (n : ℕ) (hn : 2≤n) (y : Fin n → ℝ) (hy : Function.Injective y)
    (ε : ℝ) (hε : 0<ε) :
    ∃ B>0, ∀ q∈chartDomain, B<q.1 →
      (∑ i,ExpWeibull.logChartDensity (y i) q)/n≤upperTrace n y+ε := by
  have hn' : 0<n := by omega
  have hnR : (0:ℝ)<n := by exact_mod_cast hn'
  let x : Fin n → ℝ := fun i ↦ exp (y i)
  have hx (i : Fin n) : 0<x i := exp_pos _
  have hne : ∃ i j, x i≠x j := by
    refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
    intro h
    exact (by decide : (0:ℕ)≠1) (congrArg Fin.val (hy (exp_injective h)))
  obtain ⟨j,hj⟩ := maxObs_attained hn' y
  have htop : ∃ i,log (x i)=maxObs y := ⟨j,by simpa [x] using hj⟩
  obtain ⟨p,hp,_,_,hlim⟩ := UnivariateML.EVExpWeibull.profile_face_limits hn' hx hne
    (M:=maxObs y) (fun i ↦ by simpa [x] using le_maxObs y i) htop
  have hvalue : UnivariateML.EVExpWeibull.physicalPowerValue x (maxObs y)=
      n*upperTrace n y-∑ i,y i := by
    unfold UnivariateML.EVExpWeibull.physicalPowerValue upperTrace x
    simp only [log_exp]
    rw [show (n:ℝ)/(∑ i,(maxObs y-y i))=((∑ i,(maxObs y-y i))/n)⁻¹ by rw [inv_div],
      log_inv]
  have hlt : UnivariateML.EVExpWeibull.physicalPowerValue x (maxObs y)<
      n*(upperTrace n y+ε)-∑ i,y i := by rw [hvalue]; nlinarith
  obtain ⟨B,hB⟩ := eventually_atTop.mp (hlim.eventually (Iio_mem_nhds hlt))
  refine ⟨max 1 B,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro q hq hqB
  have hqb := (le_max_right _ _).trans hqB.le
  have hprofile : UnivariateML.ShapeFacesExpWeibull.logLik x q.1 (exp q.2.1) q.2.2
      ≤ UnivariateML.EVExpWeibull.shapeProfile x q.1 := by
    obtain ⟨r,hr,hm⟩ := UnivariateML.ShapeFacesExpWeibull.held_shape_attains hn' hx hq.1 hne
    apply le_csSup
    · refine ⟨UnivariateML.ShapeFacesExpWeibull.logLik x q.1 r.1 r.2,?_⟩
      rintro v ⟨w,hw,rfl⟩
      exact hm hw
    · exact ⟨(exp q.2.1,q.2.2),⟨exp_pos _,hq.2⟩,rfl⟩
  rw [expweibull_log_sum hq]
  apply (div_le_iff₀ hnR).mpr
  have H := hB q.1 hqb
  change UnivariateML.EVExpWeibull.shapeProfile x q.1<_ at H
  change UnivariateML.ShapeFacesExpWeibull.logLik x q.1 (exp q.2.1) q.2.2+_≤_
  linarith


/-- PGW small shape and small shape-exponent product are uniformly
excluded at each fixed likelihood level, without a stochastic envelope. -/
theorem pgw_small_rate_bound {n : ℕ} (hn : 0<n) (y : Fin n → ℝ)
    {q : PGW.Param} (hq : q∈chartDomain) (T : ℝ)
    (h : q.1<exp T ∨ q.1*q.2.2<exp T) :
    (∑ i,PGW.logChartDensity (y i) q)/n<T := by
  rw [pgw_log_sum hq]
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  obtain ⟨h₁,h₂⟩ := UnivariateML.PGWEnvelope.logProduct_le (y:=y) (μ:=q.2.1) hq.1 hq.2
  apply (div_lt_iff₀ hnR).mpr
  rcases h with h|h
  · have H := log_lt_log hq.1 h
    rw [log_exp] at H
    nlinarith
  · have H := log_lt_log (mul_pos hq.1 hq.2) h
    rw [log_exp] at H
    nlinarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A deterministic large-shape cutoff for ExpWeibull, with a strictly
inferior integrable expected normalized block envelope at any level. -/
theorem expweibull_large_shape_expected {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) (T : ℝ) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p),
        ∀ q∈chartDomain, B<q.1 → (∑ i,ExpWeibull.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p))<T := by
  let ν := ExpWeibull.logChartLaw p
  letI : IsProbabilityMeasure ν := ExpWeibull.logChartLaw_probability hp.1 hp.2
  have hν (x : ℝ) : ν {x}=0 := by
    unfold ν ExpWeibull.logChartLaw
    exact withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (ExpWeibull.logChartDensity_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (ExpWeibull.logChartDensity_exp_upper hp.1 hp.2) rfl
  have hinterval {a b : ℝ} (h : a<b) : 0<ν (Ioo a b) :=
    density_interval_pos (ExpWeibull.logChartDensity_continuous p).measurable h
  have hbad := upperTrace_bad_tendsto s
    (fun a ↦ (hinterval (show a<a+1 by linarith)).trans_le
      (measure_mono (fun _ hx ↦ hx.1)))
    ((hinterval (show (-1:ℝ)<0 by norm_num)).trans_le
      (measure_mono (fun _ hx ↦ hx.2.le))) (T-2)
  exact expected_large_shape_envelope (domain:=chartDomain) (b:=fun q ↦ q.1)
    (L:=ExpWeibull.logChartDensity) (fun q hq ↦ hq.1)
    (fun q hq ↦ ExpWeibull.logChartDensity_concave hq.2.le)
    (fun q _ ↦ ExpWeibull.logChartDensity_continuous q)
    (fun q hq ↦ ExpWeibull.logChartDensity_integrable hq.1 hq.2)
    (fun q hq ↦ ExpWeibull.logChartDensity_integral hq.1 hq.2)
    expweibull_chart_continuousOn hν hsp upperTrace upperTrace_measurable T hbad
    expweibull_large_shape_trace

/-- A deterministic large-shape cutoff for PGW, with a strictly
inferior integrable expected normalized block envelope at any level. -/
theorem pgw_large_shape_expected {p : PGW.Param} (hp : p∈chartDomain)
    (s : IIDSample P (PGW.logChartLaw p)) (T : ℝ) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p),
        ∀ q∈chartDomain, B<q.1 → (∑ i,PGW.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ PGW.logChartLaw p))<T := by
  let ν := PGW.logChartLaw p
  letI : IsProbabilityMeasure ν := PGW.logChartLaw_probability hp.1 hp.2
  have hν (x : ℝ) : ν {x}=0 := by
    unfold ν PGW.logChartLaw
    exact withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (PGW.logChartDensity_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (PGW.logChartDensity_exp_upper hp.1 hp.2) rfl
  have hinterval {a b : ℝ} (h : a<b) : 0<ν (Ioo a b) :=
    density_interval_pos (PGW.logChartDensity_continuous p).measurable h
  have hbad := lowerTrace_bad_tendsto s
    (fun a ↦ (hinterval (show a-1<a by linarith)).trans_le
      (measure_mono (fun _ hx ↦ hx.2)))
    ((hinterval (show (0:ℝ)<1 by norm_num)).trans_le
      (measure_mono (fun _ hx ↦ hx.1.le))) (T-2)
  exact expected_large_shape_envelope (domain:=chartDomain) (b:=fun q ↦ q.1)
    (L:=PGW.logChartDensity) (fun q hq ↦ hq.1)
    (fun q hq ↦ PGW.logChartDensity_concave hq.2.le)
    (fun q _ ↦ PGW.logChartDensity_continuous q)
    (fun q hq ↦ PGW.logChartDensity_integrable hq.1 hq.2)
    (fun q hq ↦ PGW.logChartDensity_integral hq.1 hq.2)
    pgw_chart_continuousOn hν hsp lowerTrace lowerTrace_measurable T hbad
    pgw_large_shape_trace

/-- The entropy is integrable for a continuous bounded-above concave log
density. Concavity at the midpoint gives an integrable envelope for its
square-root density, avoiding a separate tail calculation. -/
theorem concave_log_entropy_integrable {L : ℝ → ℝ}
    (hc : ConcaveOn ℝ univ L) (hL : Continuous L)
    (hi : Integrable (fun x ↦ exp (L x))) {M : ℝ} (hM : ∀ x,L x≤M) :
    Integrable L (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))) := by
  have hmid (x : ℝ) : L x/2+L 0/2≤L (x/2) := by
    have H := hc.2 (mem_univ x) (mem_univ 0)
      (by norm_num : (0:ℝ)≤1/2) (by norm_num : (0:ℝ)≤1/2) (by norm_num : (1:ℝ)/2+1/2=1)
    simp only [smul_eq_mul,mul_zero,add_zero] at H
    convert H using 1 <;> ring
  have hi' : Integrable (fun x ↦ exp (L (x/2))) := by
    have H := (integrable_comp_mul_right_iff (fun x ↦ exp (L x))
      (R:=1/2) (by norm_num)).mpr hi
    simpa only [div_eq_mul_inv,one_div,one_mul] using H
  have hhalf : Integrable (fun x ↦ exp (L x/2)) :=
    (hi'.const_mul (exp (-L 0/2))).mono'
      (by fun_prop) (ae_of_all _ fun x ↦ by
        rw [Real.norm_of_nonneg (exp_pos _).le,← exp_add]
        exact exp_le_exp.mpr (by linarith [hmid x]))
  rw [integrable_withDensity_iff_integrable_smul'
    (hL.measurable.exp.ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  let C := 2+max 0 M*exp (M/2)
  have hC : 0≤max 0 M*exp (M/2) := mul_nonneg (le_max_left _ _) (exp_pos _).le
  refine (hhalf.const_mul C).mono' (by fun_prop) (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
  have he : exp (L x)=exp (L x/2)*exp (L x/2) := by rw [← exp_add]; ring_nf
  rw [he]
  -- It suffices to bound the remaining half-density times |L|.
  have H : |L x| * exp (L x/2)≤C := by
    by_cases hx : L x≤0
    · rw [abs_of_nonpos hx]
      have h := mul_le_mul_of_nonneg_right (add_one_le_exp (-L x/2)) (exp_pos (L x/2)).le
      rw [← exp_add,show -L x/2+L x/2=0 by ring,exp_zero] at h
      dsimp [C]
      nlinarith [exp_pos (L x/2)]
    · rw [abs_of_nonneg (le_of_not_ge hx)]
      have h := mul_le_mul ((hM x).trans (le_max_right _ _))
        (exp_le_exp.mpr (by linarith [hM x] : L x/2≤M/2))
        (exp_pos _).le (le_max_left 0 M)
      dsimp [C]
      linarith
  nlinarith only [mul_le_mul_of_nonneg_right H (exp_pos (L x/2)).le]


theorem expweibull_truth_log_integrable {p : ExpWeibull.Param} (hp : p∈chartDomain) :
    Integrable (fun y ↦ ExpWeibull.logChartDensity y p) (ExpWeibull.logChartLaw p) :=
  concave_log_entropy_integrable (ExpWeibull.logChartDensity_concave hp.2.le)
    (ExpWeibull.logChartDensity_continuous p) (ExpWeibull.logChartDensity_integrable hp.1 hp.2)
    (ExpWeibull.logChartDensity_upper hp.2)

theorem expweibull_large_shape_excludes {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s ExpWeibull.logChartDensity p)
      (chartDomain ∩ {q | B<q.1}) δ := by
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    expweibull_large_shape_expected hp s (∫ y,ExpWeibull.logChartDensity y p ∂ExpWeibull.logChartLaw p)
  have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (ExpWeibull.logChartDensity_continuous p).measurable (expweibull_truth_log_integrable hp)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with y hy q hq
    unfold finLogLikelihood
    have H := (div_le_iff₀ hnR).mp (hy q hq.1 hq.2)
    linarith
  · rw [integral_const_mul]
    exact mul_lt_mul_of_pos_left hgap hnR

theorem pgw_truth_log_integrable {p : PGW.Param} (hp : p∈chartDomain) :
    Integrable (fun y ↦ PGW.logChartDensity y p) (PGW.logChartLaw p) :=
  concave_log_entropy_integrable (PGW.logChartDensity_concave hp.2.le)
    (PGW.logChartDensity_continuous p) (PGW.logChartDensity_integrable hp.1 hp.2)
    (PGW.logChartDensity_upper hp.2)

theorem pgw_large_shape_excludes {p : PGW.Param} (hp : p∈chartDomain)
    (s : IIDSample P (PGW.logChartLaw p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s PGW.logChartDensity p)
      (chartDomain ∩ {q | B<q.1}) δ := by
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    pgw_large_shape_expected hp s (∫ y,PGW.logChartDensity y p ∂PGW.logChartLaw p)
  have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (PGW.logChartDensity_continuous p).measurable (pgw_truth_log_integrable hp)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with y hy q hq
    unfold finLogLikelihood
    have H := (div_le_iff₀ hnR).mp (hy q hq.1 hq.2)
    linarith
  · rw [integral_const_mul]
    exact mul_lt_mul_of_pos_left hgap hnR

end Asymptotics.WeibullClan
end
