module

public import Asymptotics.Families.FKMLStrongSelection
public import Asymptotics.Families.FKMLUniformTrial
public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Basic.ClosedGraphTransfer
import all Asymptotics.Families.FKMLUniform
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact uniform selection with held location and free scale

On sequences with distinct limiting spacings, the farther side decides
whether a uniform fit survives. The empirical log moments are controlled
in both orientations before looking at the extremes.

## Deviations
Fixed uniform truth, correct holds, ideal likelihood. The decision concerns
joint equality of the two shapes to one.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.FKMLFractional
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLGlobal.Uniform

variable {m S : ℝ}

theorem depth_mean (b : Bool) (m : ℝ) (hs : 0 < S) :
    (∫ x, depth b m S x ∂Strong.law (param m S)) = 1 := by
  have h0 : 0 < 2*S := by positivity
  have h : (∫ x in (0:ℝ)..2*S, log (x/(2*S))) = -(2*S) := by
    rw [intervalIntegral.integral_comp_div _ h0.ne',zero_div,div_self h0.ne',integral_log]
    simp
  rw [law_eq m hs,uniformLaw,integral_smul_measure,smul_eq_mul,
    ENNReal.toReal_inv,show m+S-(m-S) = 2*S by ring,ENNReal.toReal_ofReal h0.le,
    ← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le (by linarith : m-S ≤ m+S)]
  cases b
  · have he : depth false m S = fun x ↦ -log ((x-(m-S))/(2*S)) := by
      funext x; simp [depth,orient]; ring_nf
    rw [he,intervalIntegral.integral_neg,
      intervalIntegral.integral_comp_sub_right (fun x ↦ log (x/(2*S))) (m-S),
      sub_self,show m+S-(m-S) = 2*S by ring,h,neg_neg,inv_mul_cancel₀ h0.ne']
  have he : depth true m S = fun x ↦ -log ((m+S-x)/(2*S)) := by
    funext x; simp [depth,orient]; ring_nf
  rw [he,intervalIntegral.integral_neg,
    intervalIntegral.integral_comp_sub_left (fun x ↦ log (x/(2*S))) (m+S),
    sub_self,show m+S-(m-S) = 2*S by ring,h,neg_neg,inv_mul_cancel₀ h0.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (y : IIDSample P (Strong.law (param m S)))

private theorem depths (b : Bool) (hs : 0 < S) :
    ∀ᶠ i in highProbability P, empiricalMean y (depth b m S) i.1 i.2 ≤ 11/10 := by
  have h := depth_mean b m hs
  have hi := Integrable.of_integral_ne_zero (h.trans_ne one_ne_zero)
  have hm : Measurable (depth b m S) := by
    unfold depth
    cases b <;> simp only [orient,Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  filter_upwards [y.empiricalMean_highProbability hm hi (by norm_num : (0:ℝ) < 1/10)]
    with i h'
  rw [h] at h'
  linarith [(abs_lt.mp h').2]

private theorem rates {N : ℕ → ℕ} {r R : ℕ → ℝ} {e d : ℝ}
    (hs : 0 < S) (hn : Tendsto N atTop atTop) (hed : e < d)
    (he : Tendsto (fun j ↦ (N j : ℝ) * (S - R j)) atTop (𝓝 e))
    (hd : Tendsto (fun j ↦ (N j : ℝ) * (S - r j)) atTop (𝓝 d)) :
    ∀ᶠ j in atTop, 0 < r j ∧ r j < R j ∧
      let t := (R j-r j)/r j
      t ≤ 1 / 20 ∧ smallGap t ≤ 1 / 10 ∧
      ∃ K : ℝ, (S - r j) / S ≤ K * (t / 40) ∧ 20 * ((S - r j) / S) ≤ exp (-10 * K) := by
  have hn' : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have hp := hn'.eventually (eventually_gt_atTop 0)
  have hr : Tendsto r atTop (𝓝 S) := by
    have h := (tendsto_const_nhds (x := S)).sub (hd.div_atTop hn')
    rw [sub_zero] at h
    refine h.congr' ?_
    filter_upwards [hp] with j hj
    rw [mul_div_cancel_left₀ _ hj.ne',sub_sub_cancel]
  let t (j : ℕ) := (R j-r j)/r j
  have hdiff : Tendsto (fun j ↦ (N j:ℝ)*(R j-r j)) atTop (𝓝 (d-e)) := by
    refine (hd.sub he).congr fun j ↦ ?_
    ring
  have ht : Tendsto t atTop (𝓝 0) := by
    have h := (hdiff.div_atTop hn').div hr hs.ne'
    rw [zero_div] at h
    refine h.congr' ?_
    filter_upwards [hp] with j hj
    simp only [Pi.div_apply,t,mul_div_cancel_left₀ _ hj.ne']
  have hc : Continuous smallGap := by
    exact continuous_const.mul (Real.continuous_mul_log.comp (by fun_prop : Continuous
      (fun t : ℝ ↦ t/40)))
  have hg := (hc.tendsto _).comp ht
  rw [show smallGap 0 = 0 by simp [smallGap]] at hg
  let K := (d/S+1)*40*S/(d-e)
  have hK : d/S < K*((d-e)/S/40) := by
    unfold K
    have := sub_pos.mpr hed
    field_simp
    linarith
  have hsmall := ((tendsto_const_nhds (x := S)).sub hr).div_const S |>.const_mul 20
  rw [sub_self,zero_div,mul_zero] at hsmall
  filter_upwards [hp,hr.eventually (lt_mem_nhds hs),
    hdiff.eventually (lt_mem_nhds (sub_pos.mpr hed)),
    ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/20)),
    hg.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/10)),
    (hd.div_const S).eventually_lt (((hdiff.div hr hs.ne').div_const 40).const_mul K) hK,
    hsmall.eventually (gt_mem_nhds (exp_pos (-10*K)))] with j hj hjr hu ht' hg' hk hsm
  refine ⟨hjr,sub_pos.mp (pos_of_mul_pos_right hu hj.le),ht'.le,hg'.le,K,?_,hsm.le⟩
  apply le_of_mul_le_mul_left _ hj
  simp only [Pi.div_apply] at hk
  convert hk.le using 1 <;> ring

private def Good (n : ℕ) (w : Ω) :=
  2 ≤ n ∧ Function.Injective (fun i ↦ y.obs i w) ∧
    (∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) ∧
    ∀ b, empiricalMean y (depth b m S) n w ≤ 11/10

private theorem good_prob (hs : 0 < S) :
    ∀ᶠ i in highProbability P, Good y i.1 i.2 := by
  let := Strong.probability (mem m hs)
  let : NullSingletonClass (Strong.law (param m S)) := by unfold Strong.law; infer_instance
  have hi : ∀ᵐ x ∂Strong.law (param m S), x ∈ Ioo (m-S) (m+S) := by
    rw [law_eq m hs,uniformLaw,ae_iff]
    change ((ENNReal.ofReal (m+S-(m-S)))⁻¹ • (volume.restrict (Ioo (m-S) (m+S))))
      (Ioo (m-S) (m+S))ᶜ = 0
    rw [smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,compl_inter_self,
      measure_empty,smul_zero]
  have ha : ∀ᶠ i in highProbability P, Function.Injective (fun j ↦ y.obs j i.2) ∧
      ∀ j, y.obs j i.2 ∈ Ioo (m-S) (m+S) :=
    highProbability_of_ae (.of_forall fun _ ↦ (distinct_of_atomless y).and
      (StrongExcludes.observations y hi))
  filter_upwards [ha,depths y false hs,depths y true hs,highProbability_atTop P
    (eventually_ge_atTop 2)] with i h hl hr hn
  exact ⟨hn,h.1,h.2,by rintro (_|_) <;> assumption⟩

omit [IsProbabilityMeasure P] in
private theorem decision_seq (hs : 0 < S) (b : Bool) (f : Bool → Bool)
    {N : ℕ → ℕ} {w : ℕ → Ω} {e d : ℝ}
    (hn : Tendsto N atTop atTop) (hed : e < d)
    (he : Tendsto (fun j ↦ (N j : ℝ) * (S - radius y m b (N j) (w j))) atTop (𝓝 e))
    (hd : Tendsto (fun j ↦ (N j : ℝ) * (S - radius y m (!b) (N j) (w j))) atTop (𝓝 d))
    (hgood : ∀ j, Good y (N j) (w j)) :
    ∀ᶠ j in atTop, ∀ q ∈ centered m f,
      IsMaxOn (extendedTotal y logE (N j) (w j)) (centered m f) q →
        (q.2 = (1,1) ↔ f b = false) := by
  filter_upwards [rates hs hn hed he hd] with j hj q hq hm
  obtain ⟨hn',hw,hx,hmean⟩ := hgood j
  obtain ⟨hr,hR,ht,hg,K,hk,hD⟩ := hj
  have hn0 : 0 < N j := by omega
  obtain ⟨hl,i,hi⟩ := radius_spec y b m hn0 (w j)
  have hu (k : Fin (N j)) : orient b m (y.obs k (w j)) ≤ radius y m (!b) (N j) (w j) := by
    have h := (radius_spec y (!b) m hn0 (w j)).1 k
    cases b <;> simpa [orient] using h
  have hlt (k : Fin (N j)) : -orient b m (y.obs k (w j)) < S := by
    cases b <;> simp [orient] <;> linarith [(hx k).1,(hx k).2]
  exact centered_decision y b f hn' hw rfl rfl hr hR
    (fun _ ↦ trial_wins y b hn0 hr hR (hi ▸ (hlt i).le) rfl ht hg hk hD hl hu hlt (hmean b))
    hq hm

private theorem off_diag (μ : Measure ℝ) [IsProbabilityMeasure μ] [NullSingletonClass μ] :
    ∀ᵐ z ∂μ.prod μ, z.1 ≠ z.2 := by
  rw [ae_iff]
  simp only [ne_eq,not_not]
  apply Measure.measure_prod_null_of_ae_null (measurableSet_eq_fun measurable_fst measurable_snd)
  filter_upwards with x
  rw [show Prod.mk x ⁻¹' {z : ℝ × ℝ | z.1 = z.2} = {x} by ext y; simp [eq_comm],
    measure_singleton]
  rfl

private def event (f : Bool → Bool) (z : ℝ × ℝ) : Prop :=
  if z.1 < z.2 then f false = false else f true = false

open Classical in
private theorem indicator_limit (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hq : ∀ n, Measurable (q n))
    (hfit : ∀ᶠ i in highProbability P, q i.1 i.2 ∈ centered m f ∧
      IsMaxOn (extendedTotal y logE i.1 i.2) (centered m f) (q i.1 i.2)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
    TendstoInDistribution (fun n w ↦ if (q n w).2 = (1,1) then (1:ℝ) else 0)
      atTop (fun z ↦ if event f z then (1:ℝ) else 0) (fun _ ↦ P)
      ((expMeasure (1/(2*S))).prod (expMeasure (1/(2*S)))) := by
  let μ := expMeasure (1/(2*S))
  let : IsProbabilityMeasure μ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  let : NullSingletonClass μ := by unfold μ expMeasure gammaMeasure; infer_instance
  let D (n : ℕ) (w : Ω) := Good y n w ∧ q n w ∈ centered m f ∧
    IsMaxOn (extendedTotal y logE n w) (centered m f) (q n w)
  have hd : Tendsto (fun n ↦ P {w | ¬ D n w}) atTop (𝓝 0) :=
    highProbability_iff.mp ((good_prob y hs).and hfit)
  apply limit_of_successful_sequences (spacings y hs rfl) _ _ hd
  · filter_upwards [off_diag μ] with z hz N w hn hD hz'
    have hl : Tendsto (fun j ↦ (N j : ℝ)*(S-radius y m false (N j) (w j)))
        atTop (𝓝 z.1) := by
      refine ((continuous_fst.tendsto z).comp hz').congr fun j ↦ ?_
      simp only [Function.comp_apply,radius,Bool.false_eq_true,ite_false]; ring
    have hr : Tendsto (fun j ↦ (N j : ℝ)*(S-radius y m true (N j) (w j)))
        atTop (𝓝 z.2) := by
      refine ((continuous_snd.tendsto z).comp hz').congr fun j ↦ ?_
      simp only [Function.comp_apply,radius,ite_true]; ring
    apply tendsto_const_nhds.congr'
    rcases lt_or_gt_of_ne hz with h|h
    · filter_upwards [decision_seq y hs false f hn h hl hr (fun j ↦ (hD j).1)] with j hj
      have hh := hj _ (hD j).2.1 (hD j).2.2
      simp [event,h,hh]
    filter_upwards [decision_seq y hs true f hn h hr hl (fun j ↦ (hD j).1)] with j hj
    have hh := hj _ (hD j).2.1 (hD j).2.2
    simp [event,not_lt.mpr h.le,hh]
  · exact fun n ↦ (Measurable.ite (measurableSet_eq_fun (hq n).snd measurable_const)
      measurable_const measurable_const).aemeasurable
  · have hm : MeasurableSet {z | event f z} := by
      have h : MeasurableSet {z : ℝ × ℝ | z.1 < z.2} :=
        measurableSet_lt measurable_fst measurable_snd
      unfold event
      cases h₁ : f false <;> cases h₂ : f true <;> simp [h,
        measurableSet_setOfPred.mp (measurableSet_le measurable_snd measurable_fst :
        MeasurableSet {z : ℝ × ℝ | z.2 ≤ z.1})]
    exact (Measurable.ite hm measurable_const measurable_const).aemeasurable

private theorem event_prob (μ : Measure ℝ) [IsProbabilityMeasure μ] [NullSingletonClass μ]
    (f : Bool → Bool) :
    (μ.prod μ) {z | event f z} =
      if f false = f true then (if f false then 0 else 1) else 1/2 := by
  let A := {z : ℝ × ℝ | z.1 < z.2}
  have hm : MeasurableSet A := measurableSet_lt measurable_fst measurable_snd
  have he : (μ.prod μ) A = (μ.prod μ) Aᶜ := by
    calc
      _ = ((μ.prod μ).map Prod.swap) A := by rw [Measure.prod_swap]
      _ = _ := by
        rw [Measure.map_apply measurable_swap hm]
        apply measure_congr
        filter_upwards [off_diag μ] with z hz
        change z.2 < z.1 ↔ ¬ z.1 < z.2
        exact ⟨not_lt.mpr ∘ le_of_lt,fun h ↦ (le_of_not_gt h).lt_of_ne hz.symm⟩
  have hh : (μ.prod μ) A = 1/2 := by
    have h := measure_add_measure_compl (μ := μ.prod μ) hm
    rw [← he,measure_univ,← two_mul] at h
    exact (ENNReal.eq_div_iff (by norm_num) (by norm_num)).mpr h
  have hh' := he.symm.trans hh
  cases hl : f false <;> cases hr : f true <;> simp [event,hl,hr]
  · simpa [A] using hh
  simpa [A,Set.compl_ofPred] using hh'

/-- Probability of an exactly uniform global fit. With one shape free
it tends to one half, with both free to zero, and with neither to one. -/
theorem selection_probability (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hq : ∀ n, Measurable (q n))
    (hfit : ∀ᶠ i in highProbability P, q i.1 i.2 ∈ centered m f ∧
      IsMaxOn (extendedTotal y logE i.1 i.2) (centered m f) (q i.1 i.2)) :
    Tendsto (fun n ↦ P {w | (q n w).2 = (1,1)}) atTop
      (𝓝 (if f false = f true then (if f false then 0 else 1) else 1/2)) := by
  classical
  let μ := expMeasure (1/(2*S))
  let : IsProbabilityMeasure μ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  let : NullSingletonClass μ := by unfold μ expMeasure gammaMeasure; infer_instance
  rw [← event_prob μ f]
  exact BinaryDecision.indicator_tendsto (fun n w ↦ (q n w).2 = (1,1)) (event f)
    (indicator_limit y hs f q hq hfit)

/-- A measurable global MLE realizing the exact selection law. -/
theorem exists_centered_mle (hs : 0 < S) (f : Bool → Bool) :
    ∃ q : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, (∀ n ≥ 3, q.estimate n w ∈ centered m f ∧
        IsMaxOn (extendedTotal y logE n w) (centered m f) (q.estimate n w)) ∧
        Tendsto (fun n ↦ q.estimate n w) atTop (𝓝 (param m S))) ∧
      Tendsto (fun n ↦ P {w | (q.estimate n w).2 = (1,1)}) atTop
        (𝓝 (if f false = f true then (if f false then 0 else 1) else 1/2)) := by
  have ht : param m S ∈ holds (some m) none (mask f false) (mask f true) := by
    refine ⟨⟨rfl,trivial⟩,?_,?_⟩ <;> unfold mask <;> split <;> simp [allowed,param]
  obtain ⟨q,hq⟩ := Strong.selection (mem m hs) y (holds_closed _ _ _ _) ht
  refine ⟨q,hq,selection_probability y hs f q.estimate q.measurable_estimate ?_⟩
  apply highProbability_of_ae
  filter_upwards [eventually_ge_atTop 3] with n hn
  filter_upwards [hq] with w hw
  exact hw.1 n hn

end Asymptotics.FKMLGlobal.Uniform
