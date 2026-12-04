module

public import UnivariateML.Family.D8BNBinomMixture
public import Asymptotics.Families.YuleSimonRegular
public import Asymptotics.Families.DiscreteCommon
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory
open scoped ENNReal NNReal
open scoped BigOperators

namespace Asymptotics.BNBinomOrdered

abbrev Parameter := ℝ × ℝ × ℝ

def domain : Set Parameter := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ p.1 ≤ p.2.2}

noncomputable def mass (p : Parameter) (k : ℕ) : ℝ :=
  UnivariateML.Base8bBNBinom.gammaMass k p.1 p.2.1 p.2.2

theorem mass_pos {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 < mass p k := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  unfold mass UnivariateML.Base8bBNBinom.gammaMass
  exact mul_pos (div_pos (mul_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity)))
    (mul_pos (Gamma_pos_of_pos ha) (Gamma_pos_of_pos (by positivity))))
    (Finset.prod_pos fun j _ ↦ by positivity)

noncomputable def step (p : Parameter) (j : ℕ) : ℝ :=
  (p.1+j)*(p.2.2+j)/(p.2.1+p.1+p.2.2+j)

theorem step_eq {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    (j+1:ℝ) * mass p (j+1)/mass p j = step p j := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  have hm := (mass_pos hp j).ne'
  have he : mass p (j+1) = mass p j *
      ((p.1+j)*(p.2.2+j)/((p.2.1+p.1+p.2.2+j)*(j+1))) := by
    simp only [mass,UnivariateML.Base8bBNBinom.gammaMass,Finset.prod_range_succ]
    ring
  rw [he]
  unfold step
  field_simp [hm,show (j:ℝ)+1 ≠ 0 by positivity,show p.2.1+p.1+p.2.2+j ≠ 0 by positivity]

noncomputable def total (u v w : ℝ) : ℝ := -2*(v-u-1)/(w-2*v+u)-2

noncomputable def alpha (u v w : ℝ) : ℝ :=
  u*total u v w+1-v*(total u v w+1)+total u v w

theorem second_diff {p : Parameter} (hp : p ∈ domain) :
    step p 2-2*step p 1+step p 0 =
    2*(p.1*p.2.2+p.2.1*(p.2.1+p.1+p.2.2))/
      ((p.2.1+p.1+p.2.2)*(p.2.1+p.1+p.2.2+1)*(p.2.1+p.1+p.2.2+2)) := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  norm_num [step]
  field_simp (disch := positivity)
  <;> ring

theorem second_diff_pos {p : Parameter} (hp : p ∈ domain) :
    0 < step p 2-2*step p 1+step p 0 := by
  rw [second_diff hp]
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  positivity

theorem total_step {p : Parameter} (hp : p ∈ domain) :
    total (step p 0) (step p 1) (step p 2) = p.2.1+p.1+p.2.2 := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  unfold total
  rw [second_diff hp]
  norm_num [step]
  field_simp (disch := positivity)
  <;> ring

theorem alpha_step {p : Parameter} (hp : p ∈ domain) :
    alpha (step p 0) (step p 1) (step p 2) = p.2.1 := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  unfold alpha
  rw [total_step hp]
  norm_num [step]
  field_simp (disch := positivity)
  <;> ring

noncomputable def recoverSteps (q : ℝ × ℝ × ℝ) : Parameter :=
  let t := total q.1 q.2.1 q.2.2
  let a := alpha q.1 q.2.1 q.2.2
  let s := t-a
  let d := sqrt (s^2-4*q.1*t)
  ((s-d)/2,a,(s+d)/2)

theorem recoverSteps_eq {p : Parameter} (hp : p ∈ domain) :
    recoverSteps (step p 0,step p 1,step p 2) = p := by
  have hb : 0 < p.2.2 := hp.1.trans_le hp.2.2
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  have hprod : step p 0*(p.2.1+p.1+p.2.2) = p.1*p.2.2 := by
    norm_num [step]
    field_simp (disch := positivity)
  unfold recoverSteps
  dsimp only
  rw [total_step hp,alpha_step hp]
  have hs : p.2.1+p.1+p.2.2-p.2.1 = p.1+p.2.2 := by ring
  rw [hs,show (p.1+p.2.2)^2-4*step p 0*(p.2.1+p.1+p.2.2) =
      (p.2.2-p.1)^2 by rw [show 4*step p 0*(p.2.1+p.1+p.2.2) = 4*p.1*p.2.2 by
        linear_combination 4*hprod]; ring,sqrt_sq (sub_nonneg.mpr hp.2.2)]
  exact Prod.ext (by ring) (Prod.ext rfl (by ring))

noncomputable def firstMasses (p : Parameter) : ℝ × ℝ × ℝ × ℝ :=
  (mass p 0,mass p 1,mass p 2,mass p 3)

noncomputable def recover (q : ℝ × ℝ × ℝ × ℝ) : Parameter :=
  recoverSteps (q.2.1/q.1,2*q.2.2.1/q.2.1,3*q.2.2.2/q.2.2.1)

theorem recover_mass {p : Parameter} (hp : p ∈ domain) :
    recover (firstMasses p) = p := by
  unfold recover firstMasses
  dsimp only
  have h0 := step_eq hp 0
  have h1 := step_eq hp 1
  have h2 := step_eq hp 2
  norm_num at h0 h1 h2
  rw [h0,h1,h2,recoverSteps_eq hp]

theorem recoverSteps_continuousAt {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt recoverSteps (step p 0,step p 1,step p 2) := by
  unfold recoverSteps alpha total
  have h : step p 2-2*step p 1+step p 0 ≠ 0 := (second_diff_pos hp).ne'
  fun_prop (disch := assumption)

theorem recover_continuousAt {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt recover (firstMasses p) := by
  have h0 := (mass_pos hp 0).ne'
  have h1 := (mass_pos hp 1).ne'
  have h2 := (mass_pos hp 2).ne'
  have H : (fun q : ℝ × ℝ × ℝ × ℝ ↦
      (q.2.1/q.1,2*q.2.2.1/q.2.1,3*q.2.2.2/q.2.2.1)) (firstMasses p) =
      (step p 0,step p 1,step p 2) := by
    have h0 := step_eq hp 0
    have h1 := step_eq hp 1
    have h2 := step_eq hp 2
    norm_num at h0 h1 h2
    simp only [firstMasses,h0,h1,h2]
  unfold recover
  change ContinuousAt (recoverSteps ∘ (fun q : ℝ × ℝ × ℝ × ℝ ↦
      (q.2.1/q.1,2*q.2.2.1/q.2.1,3*q.2.2.2/q.2.2.1))) (firstMasses p)
  apply ContinuousAt.comp
  · dsimp only at H
    rw [H]
    exact recoverSteps_continuousAt hp
  · fun_prop (disch := first | assumption | exact h0 | exact h1 | exact h2)

theorem mass_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p →
      ∃ j ∈ Finset.range 4, δ ≤ |mass q j-mass p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have hd : dist (firstMasses q) (firstMasses p) < δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by decide),hn 1 (by decide),hn 2 (by decide),hn 3 (by decide)⟩
  have hh := h hd
  rw [recover_mass hp,recover_mass hq] at hh
  exact (not_lt_of_ge hdist) hh

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1 :=
  UnivariateML.D8BNBinomMixture.count_mass_normalized hp.1 hp.2.1 (hp.1.trans_le hp.2.2)

noncomputable def law (p : Parameter) : Measure ℕ := by
  classical
  exact if p ∈ domain then Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k)
    else Measure.dirac 0

theorem law_eq {p : Parameter} (hp : p ∈ domain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by simp [law,hp]

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ domain
  · rw [law_eq hp]
    exact (mass_normalized hp).isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)
  · simp [law,hp]
    infer_instance

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos hp k).le]

noncomputable def logDensity (k : ℕ) (p : Parameter) : ℝ := log (mass p k)

theorem exp_logDensity {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    exp (logDensity k p) = mass p k := exp_log (mass_pos hp k)


open YuleSimonRegular in
theorem log_shift_bound {u v : ℝ} (hu : 0 < u) (hv : 0 < v) (j : ℕ) :
    |log (u+j)-log (v+j)| ≤
      (|u-v|/min 1 (min u v))*((j:ℝ)+1)⁻¹ := by
  have hc : 0 < min 1 (min u v) := lt_min zero_lt_one (lt_min hu hv)
  have hcu : min 1 (min u v) ≤ u := (min_le_right _ _).trans (min_le_left _ _)
  have hcv : min 1 (min u v) ≤ v := (min_le_right _ _).trans (min_le_right _ _)
  have hc1 : min 1 (min u v) ≤ 1 := min_le_left _ _
  have hju : 0 < u+(j:ℝ) := by positivity
  have hjv : 0 < v+(j:ℝ) := by positivity
  have hj : 0 ≤ (j:ℝ) := Nat.cast_nonneg _
  rw [← div_eq_mul_inv,div_div]
  rcases le_total u v with huv | hvu
  · rw [abs_of_nonpos (sub_nonpos.mpr (log_le_log hju (by linarith))),
      abs_of_nonpos (sub_nonpos.mpr huv),neg_sub,neg_sub]
    have h := (log_gap_bounds hju (show u+(j:ℝ) ≤ v+j by linarith)).2
    rw [show v+(j:ℝ)-(u+j)=v-u by ring] at h
    exact h.trans (div_le_div_of_nonneg_left (sub_nonneg.mpr huv) (by positivity)
      (by nlinarith [mul_le_mul_of_nonneg_right hc1 hj]))
  · rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hjv (by linarith))),
      abs_of_nonneg (sub_nonneg.mpr hvu)]
    have h := (log_gap_bounds hjv (show v+(j:ℝ) ≤ u+j by linarith)).2
    rw [show u+(j:ℝ)-(v+j)=u-v by ring] at h
    exact h.trans (div_le_div_of_nonneg_left (sub_nonneg.mpr hvu) (by positivity)
      (by nlinarith [mul_le_mul_of_nonneg_right hc1 hj]))

noncomputable def logStep (p : Parameter) (j : ℕ) : ℝ :=
  log (p.1+j)-log ((j:ℝ)+1) + (log (p.2.2+j)-log (p.2.1+p.1+p.2.2+j))

theorem logDensity_formula {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p = logDensity 0 p + ∑ j ∈ Finset.range k, logStep p j := by
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  have hb : 0 < p.2.2 := hr.trans_le hp.2.2
  induction k with
  | zero => simp
  | succ k ih =>
    have hm := mass_pos hp k
    have ht : 0 < p.2.1+p.1+p.2.2+(k:ℝ) := by positivity
    have he' : mass p (k+1) = mass p k *
        ((p.1+k)*(p.2.2+k)/((p.2.1+p.1+p.2.2+k)*(k+1))) := by
      simp only [mass,UnivariateML.Base8bBNBinom.gammaMass,Finset.prod_range_succ]
      ring
    rw [Finset.sum_range_succ,← add_assoc,← ih]
    unfold logDensity logStep
    rw [he',log_mul hm.ne' (by positivity),log_div (by positivity) (by positivity),
      log_mul (by positivity) (by positivity),log_mul ht.ne' (by positivity)]
    ring

noncomputable def ref (p : Parameter) : Parameter := (p.1,p.2.1/2,p.2.2)

theorem ref_mem {p : Parameter} (hp : p ∈ domain) : ref p ∈ domain :=
  ⟨hp.1,half_pos hp.2.1,hp.2.2⟩

noncomputable def rate (p : Parameter) : ℝ :=
  (p.2.1/2)/max 1 (p.2.1+p.1+p.2.2)

theorem rate_pos {p : Parameter} (hp : p ∈ domain) : 0 < rate p :=
  div_pos (half_pos hp.2.1) (zero_lt_one.trans_le (le_max_left _ _))

open YuleSimonRegular in
theorem log_ratio_bound {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p-logDensity k (ref p) ≤
      logDensity 0 p-logDensity 0 (ref p)-rate p*harm k := by
  rw [logDensity_formula hp,logDensity_formula (ref_mem hp)]
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  have hb : 0 < p.2.2 := hr.trans_le hp.2.2
  have hs : (∑ j ∈ Finset.range k, logStep p j) -
      (∑ j ∈ Finset.range k, logStep (ref p) j) ≤ -rate p*harm k := by
    rw [← Finset.sum_sub_distrib]
    unfold harm
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro j _
    have hj : 0 ≤ (j:ℝ) := Nat.cast_nonneg _
    have h := (log_gap_bounds (show 0 < p.2.1/2+p.1+p.2.2+(j:ℝ) by positivity)
      (show p.2.1/2+p.1+p.2.2+(j:ℝ) ≤ p.2.1+p.1+p.2.2+j by linarith)).1
    have h' : rate p*((j:ℝ)+1)⁻¹ ≤ (p.2.1/2)/(p.2.1+p.1+p.2.2+j) := by
      unfold rate
      rw [← div_eq_mul_inv,div_div]
      apply div_le_div_of_nonneg_left (by positivity) (by positivity)
      nlinarith [le_max_right 1 (p.2.1+p.1+p.2.2),
        mul_le_mul_of_nonneg_right (le_max_left 1 (p.2.1+p.1+p.2.2)) hj]
    rw [show p.2.1+p.1+p.2.2+(j:ℝ)-(p.2.1/2+p.1+p.2.2+j)=p.2.1/2 by ring] at h
    simp only [logStep,ref]
    linarith
  linarith

open YuleSimonRegular in
theorem harm_memLp {p : Parameter} (hp : p ∈ domain) :
    MemLp harm 2 (law p) := by
  let C := exp (logDensity 0 p-logDensity 0 (ref p))
  have hC : 0 < C := exp_pos _
  have hsum : Summable (fun k : ℕ ↦ mass p k*(harm k)^2) := by
    refine Summable.of_nonneg_of_le (fun k ↦ mul_nonneg (mass_pos hp k).le (sq_nonneg _))
      (fun k ↦ ?_) ((mass_normalized (ref_mem hp)).summable.mul_left (C*(2/rate p)^2))
    have h := exp_le_exp.mpr (log_ratio_bound hp k)
    rw [exp_sub,exp_logDensity hp,exp_logDensity (ref_mem hp),exp_sub] at h
    have h' := (div_le_iff₀ (mass_pos (ref_mem hp) k)).mp h
    rw [div_eq_mul_inv,← exp_neg] at h'
    have h'' := mul_le_mul_of_nonneg_right h' (sq_nonneg (harm k))
    have hB := mul_le_mul_of_nonneg_left
      (harm_exp_bound (rate_pos hp) (harm_nonneg k))
      (mul_nonneg hC.le (mass_pos (ref_mem hp) k).le)
    change mass p k * harm k ^ 2 ≤ C * (2 / rate p) ^ 2 * mass (ref p) k
    calc
      _ ≤ C * exp (-rate p * harm k) * mass (ref p) k * harm k ^ 2 := by
        simpa only [C,neg_mul] using h''
      _ ≤ _ := by
        convert hB using 1 <;> ring
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [law_eq hp,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simpa only [ENNReal.toReal_ofReal (mass_pos hp _).le,Real.norm_of_nonneg (sq_nonneg _)] using hsum

open YuleSimonRegular in
theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law p) := by
  let C := |p.1-1|/min 1 (min p.1 1) +
    |p.2.2-(p.2.1+p.1+p.2.2)|/min 1 (min p.2.2 (p.2.1+p.1+p.2.2))
  have hr : 0 < p.1 := hp.1
  have ha : 0 < p.2.1 := hp.2.1
  have hb : 0 < p.2.2 := hr.trans_le hp.2.2
  have hB : Integrable (fun k : ℕ ↦ |logDensity 0 p|+C*harm k) (law p) :=
    (integrable_const _).add (((harm_memLp hp).integrable (by norm_num)).const_mul _)
  apply hB.mono' Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun k ↦ ?_
  rw [Real.norm_eq_abs,logDensity_formula hp]
  refine (abs_add_le _ _).trans (add_le_add_right ?_ _)
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  unfold harm
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j _
  have h0 := log_shift_bound hr zero_lt_one j
  have h1 := log_shift_bound hb (show 0 < p.2.1+p.1+p.2.2 by positivity) j
  rw [logStep]
  refine (abs_add_le _ _).trans ?_
  simpa only [C,add_mul,add_comm (1:ℝ)] using add_le_add h0 h1

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
       {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation hp hε
  refine DiscreteCommon.excludes_of_count_law sample (domain := domain)
    (fun q hq ↦ ?_) hp (integrable_logDensity hp) (fun k ↦ ?_) (Finset.range 4) hd ?_
  · rw [show DiscreteCommon.mass logDensity q = mass q from funext (fun k ↦ exp_logDensity hq k)]
    exact mass_normalized hq
  · simpa only [DiscreteCommon.mass,exp_logDensity hp] using singleton hp k
  · intro q hq
    obtain ⟨j,hj,hgap⟩ := h q hq.1 hq.2
    exact ⟨hq.1,j,hj,by simpa only [DiscreteCommon.mass,exp_logDensity hq.1,exp_logDensity hp] using hgap⟩


theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (R : ℝ) (hR : 0 < R) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ Metric.closedBall p R) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample R hR
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hgap⟩ := excludes_away hp sample ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hm) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := (G n)ᶜ ∪
    {ω | m.estimate n ω ∈ domain → ¬ IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω)}) ?_).trans
    (measure_union_le _ _)
  intro ω hω
  by_contra hnot
  simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not,not_imp] at hnot
  have hg := hgap n ω hnot.1 (m.estimate n ω)
    ⟨hnot.2.1,hω⟩
  have hfit := hnot.2.2 hp
  unfold meanGap empiricalMean at hg
  have hh : (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ 0 :=
    sub_nonpos.mpr (mul_le_mul_of_nonneg_left hfit (by positivity))
  exact (not_lt_of_ge (hh.trans hδ.le)) hg

end Asymptotics.BNBinomOrdered
