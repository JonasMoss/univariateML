module

public import Asymptotics.Families.WeibullClanFaces
public import Asymptotics.Confine.Basic
public import Asymptotics.ExpFamily.DataTransform

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.WeibullClan

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- For an unbounded-left log-observation law, every admissible lower
threshold eventually has arbitrarily large mean distance to the sample.
Only two indicator LLNs are needed, not a log moment hypothesis. -/
theorem lower_mean_distance {s : IIDSample P ν}
    (hleft : ∀ a : ℝ, 0 < ν (Iio a)) (hcentral : 0 < ν (Ici 0)) (A : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → 0 < n ∧
        ∀ m : ℝ, (∀ i : Fin n, m ≤ s.obs i w) →
          A < (∑ i : Fin n, (s.obs i w-m))/n := by
  let c := (ν.real (Ici 0))/2
  have hc : 0 < c := by
    exact half_pos (ENNReal.toReal_pos hcentral.ne' (measure_ne_top _ _))
  let R := (|A|+1)/c
  have hR : 0 < R := by unfold R; positivity
  let f : ℝ → ℝ := (Ici 0).indicator (fun _ ↦ 1)
  let g : ℝ → ℝ := (Iio (-R)).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ici
  have hg : Measurable g := measurable_const.indicator measurableSet_Iio
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Ici
  have hgi : Integrable g ν := (integrable_const _).indicator measurableSet_Iio
  have hF : (∫ x,f x ∂ν)=2*c := by
    rw [show f=(Ici 0).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Ici,
      setIntegral_const,smul_eq_mul,mul_one]
    unfold c
    ring
  have hG : 0 < ∫ x,g x ∂ν := by
    rw [show g=(Iio (-R)).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Iio,
      setIntegral_const,smul_eq_mul,mul_one]
    exact ENNReal.toReal_pos (hleft (-R)).ne' (measure_ne_top _ _)
  let H (n : ℕ) : Set Ω := {w | 0<n ∧ c<empiricalMean s f n w ∧ 0<empiricalMean s g n w}
  have hm {u : ℝ → ℝ} (hu : Measurable u) (n : ℕ) :
      AEMeasurable (empiricalMean s u n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hu.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  refine ⟨H,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · simpa [H,hn,← Set.ofPred_and] using
          (nullMeasurableSet_lt (aemeasurable_const (b:=c)) (hm hf n)).inter
          (nullMeasurableSet_lt (aemeasurable_const (b:=(0:ℝ))) (hm hg n))
      · simp [H,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hf hfi,s.empiricalMean_tendsto_ae hg hgi] with w hw hw'
      filter_upwards [eventually_gt_atTop (0:ℕ),
        hw.eventually (Ioi_mem_nhds (show c < ∫ x,f x ∂ν by rw [hF]; linarith)),
        hw'.eventually (Ioi_mem_nhds hG)] with n hn hcn hgn
      exact ⟨hn,hcn,hgn⟩
  · intro n w hw
    obtain ⟨hn,hcn,hgn⟩ := hw
    refine ⟨hn,?_⟩
    intro m hmin
    have hmR : m < -R := by
      by_contra! hh
      have he (i : Fin n) : g (s.obs i w)=0 := by
        have hx : -R ≤ s.obs i w := hh.trans (hmin i)
        simp [g,not_lt.mpr hx]
      have hz : empiricalMean s g n w=0 := by
        unfold empiricalMean
        rw [← Fin.sum_univ_eq_sum_range]
        simp [he]
      linarith
    have hpoint (i : Fin n) : R*f (s.obs i w) ≤ s.obs i w-m := by
      by_cases hi : 0 ≤ s.obs i w
      · simp [f,hi]
        linarith
      · simp [f,hi,sub_nonneg.mpr (hmin i)]
    have hsum := Finset.sum_le_sum (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦ hpoint i)
    rw [← Finset.mul_sum] at hsum
    have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hmean : R*empiricalMean s f n w ≤ (∑ i : Fin n, (s.obs i w-m))/n := by
      unfold empiricalMean
      rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul]
      calc
        _ = (R*(∑ i : Fin n, f (s.obs i w)))/n := by ring
        _ ≤ _ := div_le_div_of_nonneg_right hsum hnR.le
    have he : R*c=|A|+1 := by unfold R; field_simp
    have hstrict := mul_lt_mul_of_pos_left hcn hR
    linarith [le_abs_self A]

/-- Actual PGW threshold traces are excluded uniformly in the threshold and
shape product, at every fixed per-observation level. This concerns the
limit traces, not yet their finite-shape neighborhoods. -/
theorem pgw_threshold_trace_exclusion {s : IIDSample P ν}
    (hleft : ∀ a : ℝ, 0<ν (Iio a)) (hcentral : 0<ν (Ici 0)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m k : ℝ, 0<k →
      (∀ i : Fin n, m ≤ s.obs i w) →
      UnivariateML.PGWEnvelope.thresholdProduct (fun i : Fin n ↦ s.obs i w) m k < n*L := by
  obtain ⟨G,hG,h⟩ := lower_mean_distance (s:=s) hleft hcentral (Real.exp (-L))
  refine ⟨G,hG,?_⟩
  intro n w hw m k hk hm
  obtain ⟨hn,hD⟩ := h n w hw
  have hmean := hD m hm
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hpos : 0 < (∑ i : Fin n, (s.obs i w-m)) := by
    have h := (Real.exp_pos (-L)).trans hmean
    exact (div_pos_iff.mp h).resolve_right (fun hh ↦ hnR.not_gt hh.2) |>.1
  have he := pgw_threshold_mean_upper hn (fun i ↦ s.obs i w) hk hm hpos
  have hlog := Real.log_lt_log (Real.exp_pos _) hmean
  rw [Real.log_exp] at hlog
  exact he.trans_lt (by nlinarith)

/-- Upper threshold counterpart, by a fixed data reflection. -/
theorem expweibull_power_trace_exclusion {s : IIDSample P ν}
    (hright : ∀ a : ℝ, 0<ν (Ioi a)) (hcentral : 0<ν (Iic 0)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m : ℝ, (∀ i : Fin n, s.obs i w ≤ m) →
      UnivariateML.EVExpWeibull.powerValue (fun i : Fin n ↦ s.obs i w) m < n*L := by
  let ν' := ν.map (fun x : ℝ ↦ -x)
  let : IsProbabilityMeasure ν' := (Measure.isProbabilityMeasure_map_iff
    measurable_neg.aemeasurable).mpr inferInstance
  let s' := s.mapObservations (e:=fun x : ℝ ↦ -x) measurable_neg
  have hl (a : ℝ) : 0<ν' (Iio a) := by
    unfold ν'
    rw [Measure.map_apply measurable_neg measurableSet_Iio]
    have he : (fun x : ℝ ↦ -x) ⁻¹' Iio a=Ioi (-a) := by ext x; simp
    rw [he]
    exact hright _
  have hc : 0<ν' (Ici 0) := by
    unfold ν'
    rw [Measure.map_apply measurable_neg measurableSet_Ici]
    have he : (fun x : ℝ ↦ -x) ⁻¹' Ici 0=Iic 0 := by ext x; simp
    rw [he]
    exact hcentral
  obtain ⟨G,hG,h⟩ := lower_mean_distance (s:=s') hl hc (Real.exp (-L))
  refine ⟨G,hG,?_⟩
  intro n w hw m hm
  obtain ⟨hn,hD⟩ := h n w hw
  have hmean := hD (-m) (fun i ↦ neg_le_neg (hm i))
  have he : (∑ i : Fin n, (s'.obs i w - -m))=∑ i : Fin n, (m-s.obs i w) := by
    apply Finset.sum_congr rfl
    intro i _
    change -s.obs i w - -m = _
    ring
  rw [he] at hmean
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hpos : 0 < (∑ i : Fin n, (m-s.obs i w)) := by
    have h := (Real.exp_pos (-L)).trans hmean
    exact (div_pos_iff.mp h).resolve_right (fun hh ↦ hnR.not_gt hh.2) |>.1
  rw [expweibull_power_mean_eq hn _ hpos]
  have hlog := Real.log_lt_log (Real.exp_pos _) hmean
  rw [Real.log_exp] at hlog
  nlinarith

/-- Every real log interval has positive mass for a positive-support
density which is strictly positive on that support. -/
theorem log_interval_positive {f : ℝ → ℝ} (hf : Measurable f) {a b : ℝ} (hab : a < b) :
    0 < ((volume.restrict (Ioi (0:ℝ))).withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (f x)))).map Real.log (Ioo a b) := by
  rw [Measure.map_apply Real.measurable_log measurableSet_Ioo,
    withDensity_apply _ (Real.measurable_log measurableSet_Ioo)]
  rw [lintegral_pos_iff_support (f:=fun x ↦ ENNReal.ofReal (Real.exp (f x))) (Real.measurable_exp.comp hf).ennreal_ofReal]
  have hs : Function.support (fun x ↦ ENNReal.ofReal (Real.exp (f x))) = univ := by
    ext x
    simp [Real.exp_pos]
  rw [hs,Measure.restrict_apply MeasurableSet.univ,univ_inter,
    Measure.restrict_apply (Real.measurable_log measurableSet_Ioo)]
  have hsub : Ioo (Real.exp a) (Real.exp b) ⊆ (Real.log ⁻¹' Ioo a b) ∩ Ioi 0 := by
    intro x hx
    have hx0 := (Real.exp_pos a).trans hx.1
    refine ⟨?_,hx0⟩
    exact ⟨(Real.lt_log_iff_exp_lt hx0).mpr hx.1,(Real.log_lt_iff_lt_exp hx0).mpr hx.2⟩
  have hp : 0 < volume (Ioo (Real.exp a) (Real.exp b)) := by
    rw [Real.volume_Ioo]
    exact ENNReal.ofReal_pos.mpr (sub_pos.mpr (Real.exp_lt_exp.mpr hab))
  exact hp.trans_le
    (measure_mono hsub)

theorem log_left_positive {f : ℝ → ℝ} (hf : Measurable f) (a : ℝ) :
    0 < ((volume.restrict (Ioi (0:ℝ))).withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (f x)))).map Real.log (Iio a) :=
  (log_interval_positive hf (show a-1<a by linarith)).trans_le (measure_mono (fun _ hx ↦ hx.2))

theorem log_right_positive {f : ℝ → ℝ} (hf : Measurable f) (a : ℝ) :
    0 < ((volume.restrict (Ioi (0:ℝ))).withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (f x)))).map Real.log (Ioi a) :=
  (log_interval_positive hf (show a<a+1 by linarith)).trans_le (measure_mono (fun _ hx ↦ hx.1))

/-- PGW's exact lower-threshold escape trace is uniformly inferior at
every fixed normalized log-likelihood level for an interior PGW truth. -/
theorem pgw_truth_threshold_exclusion {p : PGW.Param} (hp : p ∈ PGW.domain)
    (s : IIDSample P (PGW.law p)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m k : ℝ, 0<k →
      (∀ i : Fin n, m ≤ Real.log (s.obs i w)) →
      UnivariateML.PGWEnvelope.thresholdProduct (fun i : Fin n ↦ Real.log (s.obs i w)) m k < n*L := by
  let := PGW.law_probability hp
  let ν' := (PGW.law p).map Real.log
  let : IsProbabilityMeasure ν' := (Measure.isProbabilityMeasure_map_iff
    Real.measurable_log.aemeasurable).mpr inferInstance
  let t := s.mapObservations Real.measurable_log
  have hf : Measurable (fun x ↦ PGW.logDensity x p) := by
    unfold PGW.logDensity UnivariateML.ShapeFacesPGW.logDensity
    fun_prop
  apply pgw_threshold_trace_exclusion (s:=t) _ _ L
  · exact log_left_positive hf
  · exact (log_right_positive hf 0).trans_le (measure_mono Ioi_subset_Ici_self)

/-- ExpWeibull's optimized upper-endpoint power trace has the same
arbitrarily negative mean log likelihood on the log-data scale. -/
theorem expweibull_truth_power_exclusion {p : ExpWeibull.Param} (hp : p ∈ ExpWeibull.domain)
    (s : IIDSample P (ExpWeibull.law p)) (L : ℝ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w ∈ G n → ∀ m : ℝ, (∀ i : Fin n, Real.log (s.obs i w) ≤ m) →
      UnivariateML.EVExpWeibull.powerValue (fun i : Fin n ↦ Real.log (s.obs i w)) m < n*L := by
  let := ExpWeibull.law_probability hp
  let ν' := (ExpWeibull.law p).map Real.log
  let : IsProbabilityMeasure ν' := (Measure.isProbabilityMeasure_map_iff
    Real.measurable_log.aemeasurable).mpr inferInstance
  let t := s.mapObservations Real.measurable_log
  have hf : Measurable (fun x ↦ ExpWeibull.logDensity x p) := by
    unfold ExpWeibull.logDensity UnivariateML.Weibull.logDensity
    fun_prop
  apply expweibull_power_trace_exclusion (s:=t) _ _ L
  · exact log_right_positive hf
  · exact (log_left_positive hf 0).trans_le (measure_mono Iio_subset_Iic_self)

end Asymptotics.WeibullClan

end
