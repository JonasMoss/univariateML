module
public import Asymptotics.Families.LeftPowerCompact
public import Asymptotics.Families.BurrSeamConfine
import all Asymptotics.Families.BurrSeamConfine
public import Asymptotics.Families.TrGammaHeldLayerRate
public import Asymptotics.Families.GenGammaFreePowerConfine
import all Asymptotics.Families.BurrFace

set_option linter.style.header false
set_option maxHeartbeats 400000
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrCollar
open Burr (Chart domain logDensity logDensity_penalty shiftedLocation shifted_upper shiftedLocation_eq)
open BurrSeamConfine
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem exp_window_pos (ha : 0<a) {l u : ℝ} (hl : 0≤l) (h : l<u) :
    0<expMeasure a (Ioo l u) := by
  change 0<volume.withDensity (exponentialPDF a) (Ioo l u)
  by_contra! hbad
  have hz := le_antisymm hbad bot_le
  have H := (withDensity_apply_eq_zero (measurable_exponentialPDFReal a).ennreal_ofReal).mp hz
  have he : {x | ENNReal.ofReal (exponentialPDFReal a x)≠0}∩Ioo l u=Ioo l u := by
    ext x
    constructor
    · exact fun hx ↦ hx.2
    · intro hx
      refine ⟨?_,hx⟩
      change exponentialPDF a x≠0
      rw [exponentialPDF_of_nonneg (hl.trans hx.1.le)]
      exact ENNReal.ofReal_ne_zero_iff.mpr (mul_pos ha (exp_pos _))
  rw [he] at H
  exact (isOpen_Ioo.measure_pos (μ:=(volume:Measure ℝ)) (nonempty_Ioo.mpr h)).ne' H

noncomputable def event (s : IIDSample P (expMeasure a)) (l u η : ℝ) (n : ℕ) : Set Ω :=
  {w | 0<n ∧ η≤empiricalMean s (window l u) n w}

theorem window_event_pos (ha : 0<a) (s : IIDSample P (expMeasure a)) {l u : ℝ}
    (hl : 0≤l) (hlu : l<u) :
    ∃ η>0,Tendsto (fun n ↦ P (event s l u η n)ᶜ) atTop (𝓝 0) := by
  let _ := isProbabilityMeasure_expMeasure ha
  have hpos : 0<∫ y,window l u y ∂expMeasure a := by
    unfold window
    change 0<∫ y,(Ioo l u).indicator (1:ℝ→ℝ) y ∂expMeasure a
    rw [integral_indicator_one measurableSet_Ioo,Measure.real]
    exact ENNReal.toReal_pos (exp_window_pos ha hl hlu).ne' (measure_ne_top _ _)
  let η := (∫ y,window l u y ∂expMeasure a)/2
  refine ⟨η,half_pos hpos,?_⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · have hm : AEMeasurable (empiricalMean s (window l u) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (window_measurable l u).comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      simpa [event,hn] using nullMeasurableSet_le aemeasurable_const hm
    · simp [event,hn]
  · have hi : Integrable (window l u) (expMeasure a) := (integrable_const _).indicator measurableSet_Ioo
    filter_upwards [s.empiricalMean_tendsto_ae (window_measurable l u) hi] with w hw
    have hh : η<∫ y,window l u y ∂expMeasure a := by unfold η; linarith
    filter_upwards [hw.eventually_const_lt hh,eventually_gt_atTop (0:ℕ)] with n hn₁ hn₂
    exact ⟨hn₂,hn₁.le⟩

theorem mean_abs_pos (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} {w : Ω} {η₁ η₂ : ℝ}
    (h₁ : w∈event s 1 2 η₁ n) (h₂ : w∈event s 4 5 η₂ n) (m : ℝ) :
    min η₁ η₂*(1+|m-3|)≤empiricalMean s (fun y ↦ |y-m|) n w := by
  let _ := isProbabilityMeasure_expMeasure ha
  by_cases hm : 3≤m
  · have hb (y : ℝ) : (1+|m-3|)*window 1 2 y≤|y-m| := by
      by_cases hy : y∈Ioo (1:ℝ) 2
      · rw [window,indicator_of_mem hy,mul_one,abs_of_nonneg (sub_nonneg.mpr hm),abs_of_neg (by linarith [hy.2])]
        linarith [hy.2]
      · simp [window,indicator_of_notMem hy,abs_nonneg]
    have h := mean_le s hb (n:=n) (w:=w)
    rw [mean_mul] at h
    simpa only [mul_comm (1+|m-3|)] using (mul_le_mul_of_nonneg_left ((min_le_left η₁ η₂).trans h₁.2) (by positivity)).trans h
  · have hb (y : ℝ) : (1+|m-3|)*window 4 5 y≤|y-m| := by
      by_cases hy : y∈Ioo (4:ℝ) 5
      · rw [window,indicator_of_mem hy,mul_one,abs_of_neg (sub_neg.mpr (lt_of_not_ge hm)),
          abs_of_nonneg (by linarith [hy.1])]
        linarith [hy.1]
      · simp [window,indicator_of_notMem hy,abs_nonneg]
    have h := mean_le s hb (n:=n) (w:=w)
    rw [mean_mul] at h
    simpa only [mul_comm (1+|m-3|)] using (mul_le_mul_of_nonneg_left ((min_le_right η₁ η₂).trans h₂.2) (by positivity)).trans h

/-- Common deterministic confinement inequality in a rate/location chart. -/
theorem log_penalty_confine {M C η : ℝ} (hη : 0<η) :
    ∃ lo hi B : ℝ,0<lo ∧ 0<hi ∧ 0<B ∧
      ∀ A m : ℝ,0<A → M≤log A+C-A*η*(1+|m-3|) →
        A∈Icc lo hi ∧ |m-3|≤B := by
  let lo := exp (M-C)
  let hi := max 1 ((C-M-1-log (η/2))/(η/2))
  let B := max 1 ((log hi+C-M)/(lo*η))
  have hlo : 0<lo := exp_pos _
  have hhi : 0<hi := one_pos.trans_le (le_max_left _ _)
  have hB : 0<B := one_pos.trans_le (le_max_left _ _)
  refine ⟨lo,hi,B,hlo,hhi,hB,fun A m hA h ↦ ?_⟩
  have hl : lo≤A := by
    unfold lo
    rw [← exp_log hA]
    exact exp_le_exp.mpr (by linarith [mul_nonneg (mul_nonneg hA.le hη.le) (show 0≤1+|m-3| by positivity)])
  have hm := log_le_sub_one_of_pos (mul_pos hA (half_pos hη))
  rw [log_mul hA.ne' (half_pos hη).ne'] at hm
  have hh : A≤hi := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (half_pos hη)).mpr
    nlinarith only [h,hm,mul_nonneg (mul_nonneg hA.le hη.le) (abs_nonneg (m-3))]
  have hlog := log_le_log hA hh
  have hml : |m-3|≤B := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (mul_pos hlo hη)).mpr
    have H := mul_le_mul_of_nonneg_right hl (show 0≤η*|m-3| by positivity)
    nlinarith only [h,hlog,H,mul_nonneg hA.le hη.le]
  exact ⟨⟨hl,hh⟩,hml⟩

/-- All competitive Burr charts on exponential observations enter
one of two deterministic collars: bounded left-rate/location or
bounded power/shifted location. -/
theorem preliminary_collars (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ lo hi B l u D : ℝ,0<lo ∧ 0<hi ∧ 0<B ∧ 0<l ∧ 0<u ∧ 0<D ∧
      ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈domain,
        (∑ i : Fin n,(log a-a*s.obs i w))≤∑ i : Fin n,logDensity (s.obs i w) q →
        (q.1≤2 → q.1*q.2.1∈Icc lo hi ∧ |q.2.2-3|≤B) ∧
        (2≤q.1 → q.2.1∈Icc l u ∧ |shiftedLocation q-3|≤D) := by
  let _ := isProbabilityMeasure_expMeasure ha
  obtain ⟨η₁,hη₁,hE₁⟩ := window_event_pos ha s (show (0:ℝ)≤1 by norm_num) (by norm_num : (1:ℝ)<2)
  obtain ⟨η₂,hη₂,hE₂⟩ := window_event_pos ha s (show (0:ℝ)≤4 by norm_num) (by norm_num : (4:ℝ)<5)
  let η := min η₁ η₂
  have hη : 0<η := lt_min hη₁ hη₂
  let M := log a-2
  obtain ⟨lo,hi,B,hlo,hhi,hB,hc⟩ := log_penalty_confine (M:=M) (C:=0) (half_pos hη)
  obtain ⟨l,u,D,hl,hu,hD,hs⟩ := log_penalty_confine (M:=M) (C:=2*log 2) hη
  obtain ⟨J,hJ,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1/a) (by positivity)
  refine ⟨lo,hi,B,l,u,D,hlo,hhi,hB,hl,hu,hD,fun n ↦
    (event s 1 2 η₁ n∩event s 4 5 η₂ n)∩J n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hE₁ hE₂) hJ,?_⟩
  intro n w hn hw q hq hwin
  have hwin' : M≤empiricalMean s (fun y ↦ logDensity y q) n w := by
    have hd := (abs_lt.mp (hmean n w hw.2).2).2
    have hm : empiricalMean s id n w<a⁻¹+1/a := by linarith
    have H := mul_lt_mul_of_pos_left hm ha
    have he : a*(a⁻¹+1/a)=2 := by field_simp; norm_num
    rw [he] at H
    have hL := mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr (Nat.cast_nonneg n))
    have H' : empiricalMean s (fun d ↦ log a-a*d) n w≤empiricalMean s (fun y ↦ logDensity y q) n w := by
      unfold empiricalMean
      simpa only [smul_eq_mul,← Fin.sum_univ_eq_sum_range] using hL
    rw [mean_affine s hn] at H'
    change log a-a*empiricalMean s id n w≤_ at H'
    unfold M
    linarith
  have hk : 0<q.1 := hq.1
  have hb : 0<q.2.1 := hq.2.1
  constructor
  · intro hsmall
    let A := q.1*q.2.1
    have hA : 0<A := mul_pos hk hb
    have hmin : A/2≤min q.2.1 A := by
      apply le_min
      · unfold A; nlinarith [mul_le_mul_of_nonneg_right hsmall hb.le]
      · linarith
    have H := mean_le s (fun y ↦ logDensity_penalty y hq) (n:=n) (w:=w)
    rw [mean_affine s hn] at H
    have hdist := mean_abs_pos ha s hw.1.1 hw.1.2 q.2.2
    have hP := mul_le_mul hmin hdist (by positivity : 0≤η*(1+|q.2.2-3|)) (lt_min hb hA).le
    exact hc A q.2.2 hA (by nlinarith only [H,hwin',hP])
  · intro hlarge
    have hb' (y : ℝ) : logDensity y q≤log q.2.1+2*log 2-q.2.1*|y-shiftedLocation q| := by
      have H := shifted_upper y hq hlarge
      rwa [shiftedLocation_eq hq,abs_mul,abs_of_pos hb] at H
    have H := mean_le s hb' (n:=n) (w:=w)
    rw [mean_affine s hn] at H
    have hP := mul_le_mul_of_nonneg_left (mean_abs_pos ha s hw.1.1 hw.1.2 (shiftedLocation q)) hb.le
    exact hs q.2.1 (shiftedLocation q) hb (by nlinarith only [H,hwin',hP])

#print axioms preliminary_collars
end Asymptotics.LeftInvBurrCollar
