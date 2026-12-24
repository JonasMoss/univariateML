module

public import Asymptotics.Confine.Pullback
public import Asymptotics.Families.Lomax
public import Asymptotics.Families.BurrCommon
public import Asymptotics.Families.BurrFace
import Asymptotics.ExpFamily.DataTransform
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-! # Lomax confinement on the power-one Burr slice

## Deviations

The whole shape-rate quadrant is fitted. Log observations are extended
off the positive support only for the common sample-level comparison.
-/

public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Lomax

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : ℝ × ℝ}

/-- A harmless smooth-in-parameters version on the null complement of
the positive support, required by the all-observations local route. -/
@[expose] noncomputable def positiveObs (x : ℝ) : ℝ := if 0 < x then x else 1

theorem positiveObs_pos (x : ℝ) : 0 < positiveObs x := by
  unfold positiveObs
  split_ifs <;> positivity

theorem measurable_positiveObs : Measurable positiveObs :=
  Measurable.ite measurableSet_Ioi measurable_id measurable_const

@[expose] noncomputable def safeLogDensity (x : ℝ) (q : ℝ × ℝ) : ℝ :=
  logDensity (positiveObs x) q

theorem safe_eq_ae (p q : ℝ × ℝ) :
    (fun x ↦ safeLogDensity x q) =ᵐ[law p] fun x ↦ logDensity x q := by
  filter_upwards [law_support p] with x hx
  simp [safeLogDensity,positiveObs,hx]

omit [IsProbabilityMeasure P] in
theorem sample_positive_ae (s : IIDSample P (law p)) : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
  apply ae_all_iff.mpr
  intro i
  have h := law_support p
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

omit [IsProbabilityMeasure P] in
theorem excludes_safe_iff (s : IIDSample P (law p)) {S : Set (ℝ × ℝ)} {δ : ℝ} :
    Excludes P (meanGap s safeLogDensity p) S δ ↔ Excludes P (meanGap s logDensity p) S δ := by
  let E : Set Ω := {w | ∀ i, 0 < s.obs i w}
  have hE : P Eᶜ = 0 := mem_ae_iff.mp (sample_positive_ae s)
  have he (n : ℕ) (w : Ω) (hw : w ∈ E) (q : ℝ × ℝ) :
      meanGap s safeLogDensity p n w q = meanGap s logDensity p n w q := by
    unfold meanGap empiricalMean
    have hw' : ∀ i, 0 < s.obs i w := hw
    simp [safeLogDensity,positiveObs,hw']
  constructor <;> intro h
  all_goals
    obtain ⟨G,hG,hb⟩ := h
    refine ⟨fun n ↦ G n ∩ E,?_,?_⟩
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
        (Eventually.of_forall fun _ ↦ bot_le)
      exact Eventually.of_forall fun n ↦ by
        rw [compl_inter]
        exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
    · intro n w hw q hq
      first
      | rw [← he n w hw.2 q]; exact hb n w hw.1 q hq
      | rw [he n w hw.2 q]; exact hb n w hw.1 q hq

/-- Burr log-data coordinates at power one. Lomax reports a rate, whereas
Burr uses log scale. -/
@[expose] noncomputable def burrChart (p : ℝ × ℝ) : Burr.Chart := (p.1,1,-log p.2)

theorem burrChart_mem (hp : p ∈ domain) : burrChart p ∈ Burr.domain :=
  ⟨hp.1,zero_lt_one,mem_univ _⟩

private noncomputable def fromBurr (q : Burr.Chart) : ℝ × ℝ := (q.1,exp (-q.2.2))

private theorem fromBurr_chart (hp : p ∈ domain) : fromBurr (burrChart p) = p := by
  simp [fromBurr,burrChart,exp_log (show 0 < p.2 from hp.2)]

theorem burr_logDensity (hp : p ∈ domain) (y : ℝ) :
    Burr.logDensity y (burrChart p) = logDensity (exp y) p + y := by
  unfold Burr.logDensity Burr.z burrChart UnivariateML.BurrHeld.softplus logDensity
    UnivariateML.Lomax.logDensity
  simp only [one_mul,log_one,sub_neg_eq_add,exp_add,exp_log (show 0 < p.2 from hp.2),
    mul_comm (exp y) p.2]
  ring

/-- Exponentiation takes the power-one Burr log law to the physical Lomax law. -/
theorem burr_map_exp (hp : p ∈ domain) : (Burr.law (burrChart p)).map exp = law p := by
  apply Measure.ext
  intro A hA
  rw [Measure.map_apply measurable_exp hA,Burr.law,withDensity_apply _ (measurable_exp hA),
    law,withDensity_apply _ hA]
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul (measurable_exp hA)
    (fun y _ ↦ (Real.hasDerivAt_exp y).hasDerivWithinAt) Real.exp_injective.injOn
    (fun x ↦ ENNReal.ofReal (exp (logDensity x p)))
  rw [image_preimage_eq_inter_range,Real.range_exp,inter_comm] at hj
  rw [← lintegral_indicator hA]
  calc
    _ = _ := setLIntegral_congr_fun (measurable_exp hA) (g := fun y ↦
      ENNReal.ofReal |exp y| * ENNReal.ofReal (exp (logDensity (exp y) p))) (by
        intro y _
        dsimp only
        rw [burr_logDensity hp,exp_add,mul_comm,abs_of_pos (exp_pos _),
          ENNReal.ofReal_mul (exp_pos _).le])
    _ = _ := hj.symm
    _ = _ := by
      rw [← lintegral_indicator (measurableSet_Ioi.inter hA)]
      apply lintegral_congr
      intro x
      by_cases hx : 0 < x <;> by_cases ha : x ∈ A <;> simp [hx,ha]

private noncomputable def logObs (x : ℝ) := log (positiveObs x)

private theorem logObs_measurable : Measurable logObs := measurable_log.comp measurable_positiveObs

private noncomputable def burrSample (hp : p ∈ domain) (s : IIDSample P (law p)) :
    IIDSample P (Burr.law (burrChart p)) where
  obs i := logObs ∘ s.obs i
  independent := (s.mapObservations logObs_measurable).independent
  law i := by
    have he : (law p).map logObs = Burr.law (burrChart p) := by
      rw [← burr_map_exp hp,Measure.map_map logObs_measurable measurable_exp,
        show logObs ∘ exp = id by funext y; simp [logObs,positiveObs,exp_pos],Measure.map_id]
    rw [← he]
    exact (s.mapObservations logObs_measurable).law i

omit [IsProbabilityMeasure P] in
/-- The log-Jacobian cancels from every empirical gap on the slice. -/
private theorem burr_gap (hp : p ∈ domain) (s : IIDSample P (law p))
    (n : ℕ) (w : Ω) (q : ℝ × ℝ) (hq : q ∈ domain) :
    meanGap (burrSample hp s) Burr.logDensity (burrChart p) n w (burrChart q) ≤
      meanGap s safeLogDensity p n w q := by
  have he (a : ℝ × ℝ) (ha : a ∈ domain) (x : ℝ) :
      Burr.logDensity (logObs x) (burrChart a) = safeLogDensity x a + logObs x := by
    rw [burr_logDensity ha,logObs,exp_log (positiveObs_pos x)]
    rfl
  unfold meanGap empiricalMean
  simp only [burrSample,Function.comp_apply,he p hp,he q hq,Finset.sum_add_distrib,smul_eq_mul]
  linarith

theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  simp_rw [← excludes_safe_iff s]
  exact compact_confinement_of_leftInvOn burrChart fromBurr (fun _ h ↦ burrChart_mem h)
    (fun _ h ↦ ⟨h.1,exp_pos _⟩) (by unfold fromBurr; fun_prop) (fun _ h ↦ fromBurr_chart h)
    (burr_gap hp s) (Burr.confines (burrSample hp s) (burrChart_mem hp))

/-- Compact confinement bounds any positive continuous statistic
away from zero. -/
private theorem excludes_low (hp : p ∈ domain) (s : IIDSample P (law p))
    (f : ℝ × ℝ → ℝ) (hf : Continuous f) (hpos : ∀ q ∈ domain, 0 < f q) :
    ∃ a > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p) {q ∈ domain | f q ≤ a} δ := by
  obtain ⟨K,hK,hd,d,hd',h⟩ := confines hp s
  obtain ⟨q,hq,hmin⟩ := (hK.insert p).exists_isMinOn (insert_nonempty _ _) hf.continuousOn
  have hq' := hpos q (insert_subset hp hd hq)
  refine ⟨f q/2,half_pos hq',d,hd',h.mono ?_ le_rfl⟩
  exact fun z hz ↦ ⟨hz.1,fun hKz ↦ (half_lt_self hq').not_ge
    ((hmin (mem_insert_of_mem p hKz)).trans hz.2)⟩

private theorem excludes_high (hp : p ∈ domain) (s : IIDSample P (law p))
    (f : ℝ × ℝ → ℝ) (hf : Continuous f) :
    ∃ a > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p) {q ∈ domain | a ≤ f q} δ := by
  obtain ⟨K,hK,hd,d,hd',h⟩ := confines hp s
  obtain ⟨B,hB⟩ := hK.bddAbove_image hf.continuousOn
  refine ⟨max 0 B + 1,by positivity,d,hd',h.mono ?_ le_rfl⟩
  intro z hz
  exact ⟨hz.1,fun hz' ↦ (lt_add_one (max 0 B)).not_ge
    (hz.2.trans ((hB (mem_image_of_mem f hz')).trans (le_max_right _ _)))⟩

theorem excludes_small_product (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ m > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.1*q.2 ≤ m} δ := by
  exact excludes_low hp s (fun q ↦ q.1*q.2) (continuous_fst.mul continuous_snd)
    (fun _ h ↦ mul_pos h.1 h.2)

/-- Every positive open observation interval has positive mass. -/
theorem law_interval_pos (p : ℝ × ℝ) {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    0 < law p (Ioo a b) := by
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm : Measurable
      (fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0) :=
    Measurable.ite measurableSet_Ioi (measurable_logDensity p).exp.ennreal_ofReal measurable_const
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | (if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0) ≠ 0} ∩
      Ioo a b = Ioo a b := by
    ext x
    constructor
    · exact fun hx ↦ hx.2
    · intro hx
      refine ⟨?_,hx⟩
      have hxpos := ha.trans hx.1
      simp [hxpos, exp_pos]
  have hzero : volume (Ioo a b) = 0 := by rwa [he] at h
  exact (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ))
    (nonempty_Ioo.mpr hab)).ne' hzero

theorem excludes_large_rate (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ R > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | R ≤ q.2} δ := by
  exact excludes_high hp s Prod.snd continuous_snd

theorem excludes_large_product_bounded_rate (hp : p ∈ domain) (s : IIDSample P (law p))
    {R : ℝ} (hR : 0 < R) :
    ∃ M > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.2 ≤ R ∧ M ≤ q.1*q.2} δ := by
  obtain ⟨M,hM,d,hd,h⟩ := excludes_high hp s (fun q ↦ q.1*q.2) (continuous_fst.mul continuous_snd)
  exact ⟨M,hM,d,hd,h.mono (fun _ hq ↦ ⟨hq.1,hq.2.2⟩) le_rfl⟩

theorem excludes_small_rate (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ e > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.2 ≤ e} δ := by
  exact excludes_low hp s Prod.snd continuous_snd (fun _ h ↦ h.2)

private theorem burr_log_sub (hp : p ∈ domain) (y : ℝ) :
    logDensity (exp y) p = Burr.logDensity y (burrChart p) - y := by
  rw [burr_logDensity hp,add_sub_cancel_right]

theorem integrable_logDensity {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  rw [← burr_map_exp hp,integrable_map_measure (measurable_logDensity w).aestronglyMeasurable
    measurable_exp.aemeasurable]
  simp only [Function.comp_def,burr_log_sub hw]
  exact (Burr.integrable_logDensity (burrChart_mem hp) (burrChart_mem hw)).sub
    (Burr.integrable_observation (burrChart_mem hp))

theorem burrChart_inj {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain)
    (he : burrChart w = burrChart p) : w = p := by
  simpa only [fromBurr_chart hp,fromBurr_chart hw] using congrArg fromBurr he

theorem logDensity_identifiable {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x > 0, logDensity x w = logDensity x p) : w = p := by
  apply burrChart_inj hp hw
  apply Burr.identifiable (burrChart_mem hp) (burrChart_mem hw)
  intro y
  rw [burr_logDensity hw,burr_logDensity hp,h _ (exp_pos _)]

theorem likelihood_ratio_mean {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ exp (logDensity x w - logDensity x p)) (law p) ∧
      (∫ x, exp (logDensity x w - logDensity x p) ∂law p) = 1 := by
  let := law_isProbabilityMeasure hp
  let := law_isProbabilityMeasure hw
  let f := fun x ↦ exp (logDensity x w - logDensity x p)
  have hm : Measurable f := ((measurable_logDensity w).sub (measurable_logDensity p)).exp
  have hdf (q : ℝ × ℝ) : Measurable (fun x ↦
      if 0 < x then ENNReal.ofReal (exp (logDensity x q)) else 0) :=
    Measurable.ite measurableSet_Ioi (measurable_logDensity q).exp.ennreal_ofReal measurable_const
  have hlin : (∫⁻ x, ENNReal.ofReal (f x) ∂law p) = 1 := by
    rw [law, lintegral_withDensity_eq_lintegral_mul _ (hdf p) hm.ennreal_ofReal]
    have he : (fun x : ℝ ↦
      (if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0)* ENNReal.ofReal (f x)) =
      fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x w)) else 0 := by
      funext x
      by_cases hx : 0 < x
      · simp only [hx,ite_true]
        rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
        congr 2
        ring
      · simp [hx]
    simp only [Pi.mul_apply]
    rw [he]
    rw [← show law w univ = 1 from measure_univ, law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ]
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun x ↦ (exp_pos _).le)
    hm.aestronglyMeasurable,hlin,ENNReal.toReal_one]

theorem expected_logDensity_gap {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain)
    (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  have he (q : ℝ × ℝ) (hq : q ∈ domain) :
      (∫ x, logDensity x q ∂law p) =
        (∫ y, Burr.logDensity y (burrChart q) ∂Burr.law (burrChart p)) -
        ∫ y, y ∂Burr.law (burrChart p) := by
    rw [← burr_map_exp hp, integral_map measurable_exp.aemeasurable
      (measurable_logDensity q).aestronglyMeasurable]
    simp_rw [burr_log_sub hq]
    exact integral_sub (Burr.integrable_logDensity (burrChart_mem hp) (burrChart_mem hq))
      (Burr.integrable_observation (burrChart_mem hp))
  rw [he w hw,he p hp]
  exact sub_lt_sub_right (Burr.expected_gap (burrChart_mem hp) (burrChart_mem hw)
    (fun h ↦ hne (burrChart_inj hp hw h))) _

/-- Compact Wald separation for every compact set disjoint from truth. -/
theorem compact_separation (hp : p ∈ domain) (s : IIDSample P (law p))
    {K A : Set (ℝ × ℝ)} (hK : K ⊆ domain) (hA : IsCompact A)
    (hAK : A ⊆ K) (hpA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) A δ := by
  have hd := hAK.trans hK
  have hc : ContinuousOn burrChart A :=
    continuousOn_fst.prodMk (continuousOn_const.prodMk
      (continuousOn_snd.log (fun q hq ↦ (show 0 < q.2 from (hd hq).2).ne')).neg)
  simp_rw [← excludes_safe_iff s]
  exact compact_separation_pullback burrChart hA hc (fun _ h ↦ burrChart_mem (hd h)) hpA
    (fun _ h ↦ burrChart_inj hp (hd h)) (fun n w q h ↦ burr_gap hp s n w q (hd h))
    (Burr.compact_separation (burrSample hp s) (burrChart_mem hp))

/-- Consistency with vanishing mean-likelihood slack in the all-free domain.
The report map permits subsequent use in Euclidean coordinates or held slices. -/
theorem consistent_chart {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    (hp : p ∈ domain) (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (toPair : E → ℝ × ℝ) (report : ℝ × ℝ → E) (hr : Continuous report)
    {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (toPair (m.estimate n w) ∈ domain ∧
      report (toPair (m.estimate n w)) = m.estimate n w ∧
      meanGap s logDensity p n w (toPair (m.estimate n w)) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (report p) := by
  obtain ⟨K,hK,hKd,hconf⟩ := confines hp s
  exact consistent_of_positive_excludes_chart m toPair report hconf
    (excludes_away_of_compact (p := p) hK hr (compact_separation hp s hKd)) hs hfit

end Asymptotics.Lomax

end
