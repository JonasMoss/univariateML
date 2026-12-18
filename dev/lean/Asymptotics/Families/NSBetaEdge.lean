module

public import Asymptotics.Families.SupportEdgeCommon
public import Asymptotics.Families.NSBetaJointLaw
public import Asymptotics.Families.NSBetaJointLimit
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaEdge

noncomputable def coefficient (a b : ℝ) := (beta a b)⁻¹

theorem density_ratio {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    Tendsto (fun d : ℝ ↦ betaPDFReal a b d/(coefficient a b*d^(a-1)))
      (𝓝[>] 0) (𝓝 1) := by
  have h : Tendsto (fun d : ℝ ↦ 1-d) (𝓝[>] 0) (𝓝 1) := by
    simpa using (tendsto_const_nhds.sub (tendsto_id :
      Tendsto (fun d : ℝ ↦ d) (𝓝 0) (𝓝 0))).mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
  have hl := (Real.continuousAt_rpow_const 1 (b-1) (Or.inl one_ne_zero)).tendsto.comp h
  rw [Real.one_rpow] at hl
  apply hl.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with d hd hd'
  rw [betaPDFReal,ite_eq_left ⟨hd,hd'⟩,coefficient]
  have hn := (beta_pos ha hb).ne'
  have hd'' := (Real.rpow_pos_of_pos hd (a-1)).ne'
  dsimp [Function.comp_def]
  field_simp

theorem edge {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    Edge.EdgeLaw (betaMeasure a b) (coefficient a b/a) a ∧
    Edge.EdgeDensity (betaMeasure a b) (coefficient a b/a) a (betaPDFReal a b) := by
  apply SupportEdge.edge_of_density ha (inv_pos.mpr (beta_pos ha hb))
  · exact measurable_betaPDFReal _ _
  · intro x
    by_cases hx : 0<x ∧ x<1
    · exact (betaPDFReal_pos hx.1 hx.2 ha hb).le
    · simp [betaPDFReal,hx]
  · intro x hx
    rw [betaPDFReal,ite_eq_right (fun h ↦ (not_lt.mpr hx) h.1)]
  · exact isProbabilityMeasureBeta ha hb
  · exact density_ratio ha hb

theorem beta_recurrence {a b : ℝ} (ha : 1<a) (hb : 0<b) :
    beta a b = (a-1)/(a+b-1)*beta (a-1) b := by
  unfold beta
  have h1 : 0<a-1 := by linarith
  have h2 : 0<a+b-1 := by linarith
  rw [show a=(a-1)+1 by ring,Real.Gamma_add_one h1.ne',
    show (a-1)+1+b=(a+b-1)+1 by ring,Real.Gamma_add_one h2.ne']
  rw [show a-1+1-1=a-1 by ring,show a+b-1+1-1=a+b-1 by ring,show a-1+b=a+b-1 by ring]
  field_simp [(Real.Gamma_pos_of_pos h2).ne',h2.ne']

theorem inverse_mean {a b : ℝ} (ha : 1<a) (hb : 0<b) :
    (a-1)*(∫ x, x⁻¹ ∂betaMeasure a b) = a+b-1 := by
  have h1 : 0<a-1 := by linarith
  have h2 : 0<a+b-1 := by linarith
  have hB := beta_pos (show 0<a by linarith) hb
  have hB' := beta_pos h1 hb
  have hrec := beta_recurrence ha hb
  have hpdf (x : ℝ) : betaPDFReal a b x*x⁻¹ =
      ((a+b-1)/(a-1))*betaPDFReal (a-1) b x := by
    by_cases hx : 0<x ∧ x<1
    · rw [betaPDFReal,ite_eq_left hx,betaPDFReal,ite_eq_left hx]
      rw [show a-1-1=(a-1)+(-1) by ring,Real.rpow_add hx.1,Real.rpow_neg_one]
      rw [hrec]
      field_simp [h1.ne',h2.ne',hB'.ne']
    · simp [betaPDFReal,hx]
  have hnorm : ∫ x, betaPDFReal (a-1) b x = 1 := by
    have h := lintegral_betaPDF_eq_one h1 hb
    change (∫⁻ x, ENNReal.ofReal (betaPDFReal (a-1) b x)) = 1 at h
    rw [integral_eq_lintegral_of_nonneg_ae _ (measurable_betaPDFReal _ _).aestronglyMeasurable,h]
    · simp
    · exact ae_of_all _ fun x ↦ by
        by_cases hx : 0<x ∧ x<1
        · exact (betaPDFReal_pos hx.1 hx.2 h1 hb).le
        · simp [betaPDFReal,hx]
  rw [betaMeasure]
  change (a-1)*(∫ x, x⁻¹ ∂volume.withDensity (fun x ↦ ENNReal.ofReal (betaPDFReal a b x))) = _
  rw [integral_withDensity_eq_integral_toReal_smul
    (measurable_betaPDFReal _ _).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top) (fun x ↦ x⁻¹)]
  have he : (fun x ↦ (ENNReal.ofReal (betaPDFReal a b x)).toReal • x⁻¹) =
      fun x ↦ ((a+b-1)/(a-1))*betaPDFReal (a-1) b x := by
    funext x
    rw [ENNReal.toReal_ofReal,smul_eq_mul,hpdf]
    by_cases hx : 0<x ∧ x<1
    · exact (betaPDFReal_pos hx.1 hx.2 (by linarith) hb).le
    · simp [betaPDFReal,hx]
  rw [he,integral_const_mul,hnorm,mul_one]
  field_simp [h1.ne']

/-- Shape-one and subunit left edges have strictly positive threshold
score, even if the fixed opposite shape is below one. -/
theorem left_logScore_pos {a b L U x : ℝ} (ha : a≤1) (hb : 0<b)
    (hx : L<x) (hU : x<U) :
    0 < (a+b-1)/(U-L)-(a-1)/(x-L) := by
  have hW : 0<U-L := by linarith
  have hgap : 0<x-L := sub_pos.mpr hx
  have h : (1-a)/(U-L)≤(1-a)/(x-L) :=
    div_le_div_of_nonneg_left (by linarith) hgap (by linarith)
  have he : (a+b-1)/(U-L)-(a-1)/(x-L) =
      b/(U-L)+((1-a)/(x-L)-(1-a)/(U-L)) := by ring
  rw [he]
  exact add_pos_of_pos_of_nonneg (div_pos hb hW) (sub_nonneg.mpr h)

noncomputable def leftLogKernel (a b U x L : ℝ) :=
  -(a+b-1)*log (U-L)+(a-1)*log (x-L)

theorem leftLogKernel_deriv {a b U x L : ℝ} (hx : L<x) (hU : x<U) :
    HasDerivAt (leftLogKernel a b U x)
      ((a+b-1)/(U-L)-(a-1)/(x-L)) L := by
  have hw : 0<U-L := by linarith
  have hg : 0<x-L := sub_pos.mpr hx
  have h1 := ((hasDerivAt_const L U).sub (hasDerivAt_id L)).log hw.ne'
  have h2 := ((hasDerivAt_const L x).sub (hasDerivAt_id L)).log hg.ne'
  convert (h1.const_mul (-(a+b-1))).add (h2.const_mul (a-1)) using 1
  · rfl
  · simp only [Pi.sub_apply,id_eq]; ring

theorem threshold_strictMono {a b U x : ℝ} (ha : a≤1) (hb : 0<b) (hx : x<U) :
    StrictMonoOn (leftLogKernel a b U x) (Iio x) := by
  apply strictMonoOn_of_deriv_pos (convex_Iio x)
  · intro L hL
    exact (leftLogKernel_deriv hL hx).continuousAt.continuousWithinAt
  · intro L hL
    have hL' : L<x := by simpa using interior_subset hL
    rw [(leftLogKernel_deriv hL' hx).deriv]
    exact left_logScore_pos ha hb hL' hx

/-- Unit opposite endpoint, distance observations from the left edge.
The width is the power-beta fit with a changed score coefficient; the
underlying law is still beta(a,b), not a power-beta law. -/
noncomputable def widthFit {n : ℕ} (a b : ℝ) (d : Fin n → ℝ) :=
  Endpoint.fit (1+(a-1)/b) (fun i ↦ 1-d i)

noncomputable def widthLogLik {n : ℕ} (a b : ℝ) (d : Fin n → ℝ) (w : ℝ) :=
  (a-1)*(∑ i, log (w-(1-d i)))-(a+b-1)*n*log w

theorem widthLogLik_eq {n : ℕ} (a b : ℝ) (hb : 0<b) (d : Fin n → ℝ) (w : ℝ) :
    widthLogLik a b d w =
      b*Endpoint.logLik (1+(a-1)/b) (fun i ↦ 1-d i) w := by
  unfold widthLogLik Endpoint.logLik
  field_simp [hb.ne']
  ring

theorem widthFit_strict_max {n : ℕ} (hn : 0<n) {a b : ℝ} (ha : 1<a) (hb : 0<b)
    (d : Fin n → ℝ) (hd : ∀ i, d i<1) :
    (∀ i, 1-d i<widthFit a b d) ∧
    ∀ w, (∀ i, 1-d i<w) → w≠widthFit a b d →
      widthLogLik a b d w<widthLogLik a b d (widthFit a b d) := by
  have hα : 1<1+(a-1)/b := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hb)
  have hx : ∀ i, 0<1-d i := fun i ↦ sub_pos.mpr (hd i)
  have hf := Endpoint.fit_root hn hα (fun i ↦ 1-d i) hx
  refine ⟨hf.1,fun w hw hne ↦ ?_⟩
  rw [widthLogLik_eq _ _ hb, widthLogLik_eq _ _ hb]
  exact mul_lt_mul_of_pos_left (Endpoint.root_strict_max hn hα _ hx hf.1 hf.2 hw hne) hb

theorem widthFit_measurable {n : ℕ} (a b : ℝ) :
    Measurable (widthFit (n:=n) a b) :=
  (Endpoint.measurable_fit _).comp (by fun_prop)

theorem widthFit_crossing {n : ℕ} (hn : 0<n) {a b r : ℝ} (ha : 1<a) (hb : 0<b)
    (hr : 0<r) (d : Fin n → ℝ) (hd : ∀ i, d i<1) (v : ℝ)
    (hw : 0<r+v) :
    v<r*(widthFit a b d-1) ↔
      (¬ ∀ i : Fin n, 0<r*d i+v) ∨
      0<(a-1)*(∑ i : Fin n, (r*d i+v)⁻¹)-(a+b-1)*n/(r+v) := by
  have hα : 1<1+(a-1)/b := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hb)
  have hx : ∀ i, 0<1-d i := fun i ↦ sub_pos.mpr (hd i)
  have hf := Endpoint.fit_root hn hα (fun i ↦ 1-d i) hx
  have ht := Endpoint.endpoint_root_tail hn hα (fun i ↦ 1-d i) hx hf.1 hf.2 (1+v/r)
  have he : v<r*(widthFit a b d-1) ↔ 1+v/r < widthFit a b d := by
    rw [mul_comm r (widthFit a b d-1),← div_lt_iff₀ hr]
    constructor <;> intro h <;> linarith
  rw [he]
  change _ < Endpoint.fit _ _ ↔ _
  rw [ht]
  have hf' : (∀ i : Fin n, 1-d i<1+v/r) ↔ ∀ i : Fin n, 0<r*d i+v := by
    constructor
    · intro h i
      have h' : 0<d i+v/r := by linarith [h i]
      have hh := mul_pos hr h'
      rw [mul_add,mul_div_cancel₀ _ hr.ne'] at hh
      exact hh
    · intro h i
      have hh : 0<(r*d i+v)/r := div_pos (h i) hr
      rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at hh
      linarith
  rw [hf']
  by_cases h : ∀ i : Fin n, 0<r*d i+v
  · rw [iff_false_intro (not_not_intro h), false_or, false_or]
    have heq : b/(r+v)*Endpoint.endpointScore (1+(a-1)/b) (fun i ↦ 1-d i) (1+v/r) =
        (a-1)*(∑ i : Fin n, (r*d i+v)⁻¹)-(a+b-1)*n/(r+v) := by
      unfold Endpoint.endpointScore
      have hi (i : Fin n) : (1-d i)/(1+v/r-(1-d i)) =
          (r+v)*(r*d i+v)⁻¹-1 := by
        have hnz := (h i).ne'
        have hd' : 1+v/r-(1-d i)=(r*d i+v)/r := by field_simp; ring
        rw [hd']
        field_simp [hnz,hr.ne',show d i*r+v≠0 by simpa [mul_comm] using hnz]
        ring
      simp_rw [hi,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
        Fintype.card_fin,nsmul_eq_mul,mul_one]
      field_simp [hb.ne',hw.ne']
      ring
    rw [← heq]
    exact ⟨fun h ↦ mul_pos (div_pos hb hw) h,
      fun h ↦ pos_of_mul_pos_right h (div_pos hb hw).le⟩
  · simp [h]

theorem rate_negligible {a c : ℝ} {ν : Measure ℝ} (he : Edge.EdgeLaw ν c a)
    (ha : a<2) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(Edge.scale c a n)^2) atTop (𝓝 0) := by
  have hr := Edge.scale_tendsto he
  have hp := (tendsto_rpow_neg_atTop (show 0<2-a by linarith)).comp hr
  have hl := hp.div_const c
  rw [zero_div] at hl
  apply hl.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr' := Edge.scale_pos he hn
  have heq : (Edge.scale c a n)^a = c*(n:ℝ) := by
    unfold Edge.scale
    rw [Real.rpow_inv_rpow (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg _)) he.exponent_pos.ne']
  change (Edge.scale c a n)^(-(2-a))/c = _
  rw [neg_sub,Real.rpow_sub hr',Real.rpow_two,heq]
  field_simp [he.coefficient_pos.ne',hr'.ne']

theorem critical_negligible :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(Endpoint.criticalRate n)^2) atTop (𝓝 0) := by
  apply (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have h : (1:ℝ)<n := by exact_mod_cast hn
  rw [Endpoint.criticalRate, Real.sq_sqrt (mul_nonneg (Nat.cast_nonneg _) (Real.log_nonneg h.le))]
  change (Real.log (n:ℝ))⁻¹ = _
  field_simp [(show (n:ℝ)≠0 by linarith), (Real.log_pos h).ne']

theorem drift_negligible {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    (hn : Tendsto (fun n : ℕ ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0))
    (k v : ℝ) :
    Tendsto (fun n : ℕ ↦ k*(n:ℝ)/r n-k*(n:ℝ)/(r n+v)) atTop (𝓝 0) := by
  have hden := (hr.inv_tendsto_atTop.const_mul v).const_add 1
  simp only [mul_zero,add_zero] at hden
  have hlim := ((hn.const_mul (k*v)).div hden one_ne_zero)
  simp only [mul_zero,zero_div] at hlim
  apply hlim.congr'
  filter_upwards [hr.eventually (eventually_gt_atTop (|v|+1))] with n h
  have hr' : 0<r n := by linarith [abs_nonneg v]
  have hv : 0<r n+v := by linarith [neg_abs_le v]
  change (k*v)*((n:ℝ)/(r n)^2)/(1+v*(r n)⁻¹)=_
  field_simp [hr'.ne',hv.ne']
  ring

theorem sample_lt_one {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {a b : ℝ} (sample : IIDSample P (betaMeasure a b)) :
    ∀ᵐ w ∂P, ∀ i, sample.obs i w<1 := by
  have hl : ∀ᵐ x ∂betaMeasure a b, x<1 := by
    rw [betaMeasure]
    change ∀ᵐ x ∂volume.withDensity (fun x ↦ ENNReal.ofReal (betaPDFReal a b x)), x<1
    rw [ae_withDensity_iff (measurable_betaPDFReal _ _).ennreal_ofReal]
    exact ae_of_all _ fun x hx ↦ by
      by_contra hn
      exact hx (by simp [betaPDFReal,hn])
  rw [ae_all_iff]
  intro i
  exact ((sample.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ x<1))).mpr hl

noncomputable def widthStatistic {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {a b : ℝ} (sample : IIDSample P (betaMeasure a b)) (r : ℕ → ℝ)
    (n : ℕ) (w : Ω) :=
  r n*(widthFit a b (fun i : Fin n ↦ sample.obs i w)-1)

theorem widthStatistic_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {a b : ℝ} (sample : IIDSample P (betaMeasure a b)) (r : ℕ → ℝ) (n : ℕ) :
    AEMeasurable (widthStatistic sample r n) P := by
  have hm (i : Fin n) := (sample.law i).aemeasurable
  have hf : AEMeasurable (fun w ↦ widthFit a b (fun i : Fin n ↦ sample.obs i w)) P :=
    (widthFit_measurable a b).comp_aemeasurable (AEMeasurable.of_eval hm)
  exact (hf.sub_const 1).const_mul _

theorem widthStatistic_crossing {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {a b : ℝ} (ha : 1<a) (hb : 0<b) (sample : IIDSample P (betaMeasure a b))
    (r : ℕ → ℝ) (v : ℝ) {n : ℕ} (hn : 0<n) (hr : 0<r n) (hv : 0<r n+v) :
    P.real (widthStatistic sample r n ⁻¹' Ioi v) =
      P.real {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨
        ((a+b-1)*(n:ℝ)/(r n+v)-(a+b-1)*(n:ℝ)/r n) <
          Edge.score (betaMeasure a b) a (r n) n (fun i ↦ sample.obs i w) v} := by
  apply measureReal_congr
  filter_upwards [sample_lt_one sample] with w hw
  have h := widthFit_crossing hn ha hb hr (fun i : Fin n ↦ sample.obs i w) (fun i ↦ hw i) v hv
  simp only [mem_preimage,mem_Ioi,widthStatistic]
  rw [h]
  unfold Edge.feasible Edge.score
  rw [Finset.sum_fin_eq_sum_range]
  have hs : (∑ i ∈ Finset.range n, if h : i<n then (r n*sample.obs (⟨i,h⟩ : Fin n) w+v)⁻¹ else 0) =
      ∑ i ∈ Finset.range n, (r n*sample.obs i w+v)⁻¹ := by
    apply Finset.sum_congr rfl
    intro i hi
    rw [dite_eq_left (Finset.mem_range.mp hi)]
  rw [hs]
  have hmean : (a-1)*(n:ℝ)/r n*(∫ x, x⁻¹ ∂betaMeasure a b) =
      (a+b-1)*(n:ℝ)/r n := by
    rw [show (a-1)*(n:ℝ)/r n*(∫ x, x⁻¹ ∂betaMeasure a b) =
      ((a-1)*(∫ x, x⁻¹ ∂betaMeasure a b))*(n:ℝ)/r n by ring, inverse_mean ha hb]
  rw [hmean]
  have he : (∀ i : Fin n, 0<r n*sample.obs i w+v) ↔
      ∀ i<n, 0<r n*sample.obs i w+v :=
    ⟨fun h i hi ↦ h ⟨i,hi⟩,fun h i ↦ h i i.isLt⟩
  rw [he]
  exact or_congr Iff.rfl ⟨fun h ↦ by linarith,fun h ↦ by linarith⟩

theorem fractional_width_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b : ℝ} (ha : 1<a) (ha2 : a<2) (hb : 0<b)
    (sample : IIDSample P (betaMeasure a b)) :
    let := Endpoint.poissonLaw_probability a
    TendstoInDistribution (widthStatistic sample (Edge.scale (coefficient a b/a) a))
      atTop (Endpoint.poissonRoot a) (fun _ ↦ P) (Endpoint.poissonLaw a) := by
  let := isProbabilityMeasureBeta (show 0<a by linarith) hb
  let := Endpoint.poissonLaw_probability a
  let Q := Endpoint.poissonLaw a
  let c := coefficient a b/a
  let r := Edge.scale c a
  have he := edge (show 0<a by linarith) hb
  have hr := Edge.scale_tendsto he.1
  have hd := drift_negligible hr (rate_negligible he.1 ha2)
  let L := Q.map (Endpoint.poissonRoot a)
  let hmeas := Endpoint.measurable_poissonRoot a
  let := (Measure.isProbabilityMeasure_map_iff hmeas.aemeasurable).mpr (inferInstance : IsProbabilityMeasure Q)
  have hlim : TendstoInDistribution (widthStatistic sample r) atTop id (fun _ ↦ P) L := by
    apply Threshold.distribution_of_tails (widthStatistic_measurable sample r)
    intro v
    have hQ : L.real (Ioi v) = Q.real (Endpoint.poissonThresholdCrossing a v 0) := by
      rw [Measure.real,Measure.map_apply hmeas measurableSet_Ioi,← Measure.real]
      apply measureReal_congr
      filter_upwards [Endpoint.poisson_path_limit ha ha2] with w hw
      exact Endpoint.poisson_root_tail hw.2.2.1 hw.1 hw.2.1
    rw [hQ]
    let z := Q.real (Endpoint.poissonThresholdCrossing a v 0)
    let E (n : ℕ) (t : ℝ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨
      t<Edge.score (betaMeasure a b) a (r n) n (fun i ↦ sample.obs i w) v}
    let D (n : ℕ) := (a+b-1)*(n:ℝ)/(r n+v)-(a+b-1)*(n:ℝ)/r n
    have hD : Tendsto D atTop (𝓝 0) := by
      simpa [D,neg_sub] using (hd (a+b-1) v).neg
    rw [Metric.tendsto_nhds]
    intro η hη
    let δ := η/4
    have hδ : 0<δ := by dsimp [δ]; positivity
    let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
    have hie : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hE : Tendsto e atTop (𝓝 0) := by
      have h := hie.inv_tendsto_atTop
      change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h
      simpa [e,one_div] using h
    have hp := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v hE
    have hm := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v
      (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using hE.neg)
    obtain ⟨k,hk₁,hk₂⟩ := ((hp.eventually (Ioi_mem_nhds (show z-δ<z by linarith))).and
      (hm.eventually (Iio_mem_nhds (show z<z+δ by linarith)))).exists
    let ε := e k
    have hε : 0<ε := by dsimp [ε,e]; positivity
    have hL : z-δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) := hk₁
    have hU : Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<z+δ := hk₂
    have hs₁ := Edge.fractional_crossing he.1 he.2 ha ha2 sample v ε
    have hs₂ := Edge.fractional_crossing he.1 he.2 ha ha2 sample v (-ε)
    filter_upwards [
      hs₁.eventually (Ioi_mem_nhds (show z-2*δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) by linarith)),
      hs₂.eventually (Iio_mem_nhds (show Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<z+2*δ by linarith)),
      hr.eventually (eventually_gt_atTop (|v|+1)), eventually_gt_atTop (0:ℕ),
      hD.eventually (Ioo_mem_nhds (neg_lt_zero.mpr hε) hε)] with n hlo hhi hrn hn hdn
    have hr' : 0<r n := by linarith [abs_nonneg v]
    have hv : 0<r n+v := by linarith [neg_abs_le v]
    rw [widthStatistic_crossing ha hb sample r v hn hr' hv]
    change dist (P.real (E n (D n))) z<η
    have hsub₁ : E n ε ⊆ E n (D n) := fun w hw ↦
      hw.elim Or.inl (fun h ↦ Or.inr (hdn.2.trans h))
    have hsub₂ : E n (D n) ⊆ E n (-ε) := fun w hw ↦
      hw.elim Or.inl (fun h ↦ Or.inr (hdn.1.trans h))
    have hlo' : z-2*δ<P.real (E n ε) := hlo
    have hhi' : P.real (E n (-ε))<z+2*δ := hhi
    rw [Real.dist_eq,abs_lt]
    constructor <;> dsimp [δ] at * <;>
      linarith [measureReal_mono (μ:=P) hsub₁,measureReal_mono (μ:=P) hsub₂]
  exact ⟨hlim.forall_aemeasurable,hmeas.aemeasurable,by simpa only [Measure.map_id] using hlim.tendsto⟩

theorem critical_width_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b : ℝ} (hb : 0<b) (sample : IIDSample P (betaMeasure 2 b)) :
    TendstoInDistribution (widthStatistic sample Endpoint.criticalRate) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 b/2)⁻¹).toNNReal) := by
  let := isProbabilityMeasureBeta (by norm_num : 0<(2:ℝ)) hb
  let c := coefficient 2 b/2
  let r := Endpoint.criticalRate
  have he := edge (by norm_num : 0<(2:ℝ)) hb
  have hc : 0<c := he.1.coefficient_pos
  have hr := Endpoint.criticalRate_atTop
  let G := gaussianReal 0 c⁻¹.toNNReal
  apply Threshold.distribution_of_tails (widthStatistic_measurable sample r)
  intro v
  let D (n : ℕ) := (2+b-1)*(n:ℝ)/(r n+v)-(2+b-1)*(n:ℝ)/r n
  have hd : Tendsto D atTop (𝓝 0) := by
    simpa [D,neg_sub] using (drift_negligible hr critical_negligible (2+b-1) v).neg
  let S (n : ℕ) (w : Ω) := Edge.score (betaMeasure 2 b) 2 (r n) n (fun i ↦ sample.obs i w) v
  have hs := Edge.critical_score he.1 he.2 sample v
  have hS : TendstoInDistribution S atTop id (fun _ ↦ P) (gaussianReal (-c*v) c.toNNReal) := hs
  let X (n : ℕ) (w : Ω) := S n w-D n
  have hX : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal (-c*v) c.toNNReal) := by
    apply limit_of_sub_tendstoInMeasure hS
      (fun n ↦ (hS.forall_aemeasurable n).sub_const _) 
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      exact (((hS.forall_aemeasurable n).sub_const (D n)).sub (hS.forall_aemeasurable n)).aestronglyMeasurable
    · exact ae_of_all _ fun w ↦ by
        have h := hd.neg
        rw [neg_zero] at h
        apply h.congr
        intro n
        change -D n = X n w-S n w
        dsimp [X]
        ring
  let g (z : ℝ) := c⁻¹*z+v
  have hg : Continuous g := by unfold g; fun_prop
  have hmap : (gaussianReal (-c*v) c.toNNReal).map g=G := by
    change (gaussianReal (-c*v) c.toNNReal).map ((·+v) ∘ (c⁻¹*·))=_
    rw [← Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_const_mul,gaussianReal_map_add_const]
    have hmean : c⁻¹*(-c*v)+v=0 := by field_simp [hc.ne']; ring
    rw [hmean]
    congr 1
    apply NNReal.eq
    simp [Real.coe_toNNReal _ hc.le,Real.coe_toNNReal _ (inv_nonneg.mpr hc.le)]
    field_simp [hc.ne']
  have hY : TendstoInDistribution (fun n w ↦ g (X n w)) atTop id (fun _ ↦ P) G := by
    have H := hX.continuous_comp hg
    exact ⟨H.forall_aemeasurable,aemeasurable_id,by
      simpa only [Function.comp_id,Function.comp_def,id_eq,Measure.map_id,hmap] using H.tendsto⟩
  let E (n : ℕ) := {w | D n<S n w}
  let F (n : ℕ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v}
  have hG : c⁻¹.toNNReal ≠ 0 := by
    apply ne_of_gt
    rw [Real.toNNReal_pos]
    exact inv_pos.mpr hc
  let := nullSingletonClass_gaussianReal (μ:=0) hG
  have hfront : G (frontier (Ioi v)) = 0 := by
    rw [frontier_Ioi]
    exact measure_singleton _
  have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    hY.tendsto (E:=Ioi v) (by simpa only [ProbabilityMeasure.coe_mk,Measure.map_id] using hfront)
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hh
  have hh' := (ENNReal.continuousAt_toReal (measure_ne_top G (Ioi v))).tendsto.comp hh
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 (G.real (Ioi v))) := by
    refine (show Tendsto (fun n ↦ ((P.map (fun w ↦ g (X n w))) (Ioi v)).toReal) atTop
      (𝓝 (G.real (Ioi v))) from hh').congr fun n ↦ ?_
    rw [Measure.map_apply_of_aemeasurable (hY.forall_aemeasurable n) measurableSet_Ioi,← Measure.real]
    congr 1
    ext w
    change v<c⁻¹*(S n w-D n)+v ↔ D n<S n w
    rw [lt_add_iff_pos_left, mul_pos_iff_of_pos_left (inv_pos.mpr hc), sub_pos]
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) := by
    let K := |v|+1
    have hK : 0<K := by dsimp [K]; positivity
    have hclear := Edge.Gaussian.critical_clearance he.1 sample K hK
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hclear
    · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [hr.eventually (eventually_gt_atTop 0)] with n hn
      apply measureReal_mono
      intro w hw
      change ¬∀ i<n,0<r n*sample.obs i w+v at hw
      push Not at hw
      obtain ⟨i,hi,h⟩ := hw
      refine ⟨⟨i,hi⟩,(le_div_iff₀ hn).mpr ?_⟩
      dsimp [K]
      linarith [neg_abs_le v]
      exact measure_ne_top _ _
  have hlim : Tendsto (fun n ↦ P.real (F n ∪ E n)) atTop (𝓝 (G.real (Ioi v))) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hE (by simpa using hE.add hF)
    · exact Eventually.of_forall fun n ↦ measureReal_mono (by exact subset_union_right)
    · exact Eventually.of_forall fun n ↦ by
        simpa [add_comm] using measureReal_union_le (μ:=P) (F n) (E n)
  apply hlim.congr'
  filter_upwards [hr.eventually (eventually_gt_atTop (|v|+1)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hR : 0<r n := by linarith [abs_nonneg v]
  have hv : 0<r n+v := by linarith [neg_abs_le v]
  exact (widthStatistic_crossing (by norm_num) hb sample r v hn0 hR hv).symm

theorem critical_width_limit_of_eq {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b : ℝ} (ha : a=2) (hb : 0<b)
    (sample : IIDSample P (betaMeasure a b)) :
    TendstoInDistribution (widthStatistic sample Endpoint.criticalRate) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 b/2)⁻¹).toNNReal) := by
  subst a
  exact critical_width_limit hb sample

noncomputable def leftDensity (a b U x L : ℝ) :=
  if L<x ∧ x<U then exp (-UnivariateML.Beta.logBeta (a,b)+
    (b-1)*log (U-x)+leftLogKernel a b U x L) else 0

theorem leftDensity_strictMono {a b U x : ℝ} (ha : a≤1) (hb : 0<b) (hx : x<U) :
    StrictMonoOn (leftDensity a b U x) (Iio x) := by
  intro L hL M hM h
  change leftDensity a b U x L<leftDensity a b U x M
  rw [leftDensity,ite_eq_left ⟨hL,hx⟩,leftDensity,ite_eq_left ⟨hM,hx⟩]
  exact exp_lt_exp.mpr (add_lt_add_right ((threshold_strictMono ha hb hx) hL hM h) _)

theorem leftDensity_pos {a b U x L : ℝ} (hx : L<x) (hU : x<U) :
    0<leftDensity a b U x L := by rw [leftDensity,ite_eq_left ⟨hx,hU⟩]; positivity

theorem leftDensity_ratio {a b U m : ℝ} (hU : m<U) :
    Tendsto (fun d : ℝ ↦ leftDensity a b U m (m-d)/(
      exp (-UnivariateML.Beta.logBeta (a,b)+(b-1)*log (U-m)-
        (a+b-1)*log (U-m))*d^(a-1))) (𝓝[>] 0) (𝓝 1) := by
  let C := exp (-UnivariateML.Beta.logBeta (a,b)+(b-1)*log (U-m))
  have h := (((continuous_const.add continuous_id : Continuous (fun d : ℝ ↦ U-m+d)).continuousAt
    (x:=0)).tendsto.mono_left (nhdsWithin_le_nhds (s:=Ioi (0:ℝ))))
  change Tendsto (fun d : ℝ ↦ U-m+d) (𝓝[>] 0) (𝓝 (U-m+0)) at h
  rw [add_zero] at h
  have hl := (Real.continuousAt_log (sub_ne_zero.mpr hU.ne')).tendsto.comp h
  have he := Real.continuous_exp.continuousAt.tendsto.comp (hl.const_mul (-(a+b-1)))
  have hlim := he.div_const (exp (-(a+b-1)*log (U-m)))
  rw [div_self (exp_ne_zero _)] at hlim
  apply hlim.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [leftDensity,ite_eq_left ⟨show m-d<m by linarith [show 0<d from hd],hU⟩,
    leftLogKernel,sub_sub_cancel,Real.rpow_def_of_pos hd,
    show U-(m-d)=U-m+d by ring]
  simp only [Function.comp_apply]
  field_simp [exp_ne_zero _]
  rw [← exp_add,← exp_add,← exp_add]
  congr 1
  ring

theorem leftLikelihood_spike {n : ℕ} {a b U m : ℝ} (ha : a<1) (hb : 0<b)
    (x : Fin n → ℝ) (j : Fin n) (hm : ∀ i, m≤x i) (hU : ∀ i, x i<U)
    (hj : x j=m) :
    Tendsto (fun d : ℝ ↦ ∏ i, leftDensity a b U (x i) (m-d)) (𝓝[>] 0) atTop := by
  apply SupportEdge.product_spike j
    (fun i ↦ (leftDensity_strictMono ha.le hb (hU i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ leftDensity_pos (ht.trans_le (hm i)) (hU i))
  rw [hj]
  exact SupportEdge.spike (exp_pos _) ha (leftDensity_ratio ((hm j).trans_lt (hU j)))

theorem leftLikelihood_strictMono {n : ℕ} (hn : 0<n) {a b U m : ℝ} (ha : a≤1) (hb : 0<b)
    (x : Fin n → ℝ) (hm : ∀ i, m≤x i) (hU : ∀ i, x i<U) :
    StrictMonoOn (fun L ↦ ∏ i, leftDensity a b U (x i) L) (Iio m) :=
  SupportEdge.product_strictMono hn
    (fun i ↦ (leftDensity_strictMono ha hb (hU i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ leftDensity_pos (ht.trans_le (hm i)) (hU i))

theorem unit_likelihood_bound {n : ℕ} {b U m : ℝ} (hb : 0<b) (hU : m<U)
    (x : Fin n → ℝ) (_hm : ∀ i, m≤x i) (hx : ∀ i, x i<U)
    (t : ℝ) (ht : t≤m) :
    (∏ i, leftDensity 1 b U (x i) t) ≤
      ∏ i, exp (-UnivariateML.Beta.logBeta (1,b)+(b-1)*log (U-x i)-b*log (U-m)) := by
  apply Finset.prod_le_prod₀
  · intro i _
    unfold leftDensity
    split_ifs <;> positivity
  · intro i _
    by_cases hi : t<x i
    · rw [leftDensity,ite_eq_left ⟨hi,hx i⟩,leftLogKernel]
      apply exp_le_exp.mpr
      have h : log (U-m)≤log (U-t) :=
        Real.log_le_log (sub_pos.mpr hU) (by linarith)
      nlinarith [mul_le_mul_of_nonneg_left h hb.le]
    · simp [leftDensity,hi,(exp_pos _).le]

local notation "W" => EuclideanSpace ℝ (Fin 4)

theorem leftDensity_eq (a b U x L : ℝ) :
    leftDensity a b U x L=NSBetaJoint.density x (WithLp.toLp 2 ![L,U,a,b]) := by
  unfold leftDensity NSBetaJoint.density
  simp only [Matrix.cons_val_zero,Matrix.cons_val_one]
  by_cases h : L<x ∧ x<U
  · simp only [h]
    congr 1
    unfold NSBetaJoint.kernel leftLogKernel
    simp [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two]
    ring
  · simp [h]

theorem density_eq_betaPDF_pos {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (x : ℝ) :
    NSBetaJoint.density x z=betaPDFReal (z 2) (z 3) ((x-z 0)/(z 1-z 0))/(z 1-z 0) := by
  have hw := sub_pos.mpr hz.1
  have ha : 0<z 2 := by linarith [hz.2.1]
  have hb : 0<z 3 := by linarith [hz.2.2]
  have hB := beta_pos ha hb
  have he : 1-(x-z 0)/(z 1-z 0)=(z 1-x)/(z 1-z 0) := by field_simp [hw.ne']; ring
  by_cases hx : z 0<x ∧ x<z 1
  · have hmem : 0<(x-z 0)/(z 1-z 0) ∧ (x-z 0)/(z 1-z 0)<1 :=
      ⟨div_pos (sub_pos.mpr hx.1) hw,(div_lt_one hw).mpr (by linarith [hx.2])⟩
    rw [NSBetaJoint.density,ite_eq_left hx,betaPDFReal,ite_eq_left hmem,
      Real.rpow_def_of_pos hmem.1,Real.rpow_def_of_pos (sub_pos.mpr hmem.2),
      he,log_div (sub_pos.mpr hx.1).ne' hw.ne',log_div (sub_pos.mpr hx.2).ne' hw.ne']
    unfold NSBetaJoint.kernel UnivariateML.Beta.logBeta
    rw [GB2LogLaw.beta_normalizer,← exp_log hB,← exp_log hw]
    simp only [log_exp]
    rw [div_eq_mul_inv,one_div,← exp_neg,← exp_neg,← exp_add,← exp_add,← exp_add]
    congr 1
    ring
  · rw [NSBetaJoint.density,ite_eq_right hx,betaPDFReal]
    have hnot : ¬(0<(x-z 0)/(z 1-z 0) ∧ (x-z 0)/(z 1-z 0)<1) := by
      intro h
      apply hx
      exact ⟨sub_pos.mp ((div_pos_iff_of_pos_right hw).mp h.1),by
        have h' := (div_lt_one hw).mp h.2
        linarith⟩
    rw [ite_eq_right hnot,zero_div]

theorem physicalLaw_map_pos {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) :
    NSBetaJoint.physicalLaw z=(betaMeasure (z 2) (z 3)).map (fun u ↦ z 0+(z 1-z 0)*u) := by
  let e (u : ℝ) := z 0+(z 1-z 0)*u
  have hw := sub_pos.mpr hz.1
  have hm : Measurable e := by unfold e; fun_prop
  have hi : Function.Injective e := fun x y h ↦ mul_left_cancel₀ hw.ne' (add_left_cancel h)
  have hr : range e=univ := by
    ext x
    constructor
    · intro; trivial
    · intro; refine ⟨(x-z 0)/(z 1-z 0),?_⟩
      unfold e
      field_simp [hw.ne']
      ring
  ext A hA
  rw [NSBetaJoint.physicalLaw,withDensity_apply _ hA,Measure.map_apply hm hA,betaMeasure,withDensity_apply _ (hm hA)]
  have he : e '' (e ⁻¹' A)=A := by rw [image_preimage_eq_inter_range,hr,inter_univ]
  have h := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun u _ ↦ (((hasDerivAt_id u).const_mul (z 1-z 0)).const_add (z 0)).hasDerivWithinAt)
    hi.injOn (fun x ↦ ENNReal.ofReal (NSBetaJoint.density x z))
  change (∫⁻ x in e '' (e ⁻¹' A),ENNReal.ofReal (NSBetaJoint.density x z))=
    ∫⁻ u in e ⁻¹' A,ENNReal.ofReal |(z 1-z 0)*1| *ENNReal.ofReal (NSBetaJoint.density (e u) z) at h
  rw [he] at h
  rw [h]
  apply lintegral_congr
  intro u
  rw [mul_one,← ENNReal.ofReal_mul (abs_nonneg _),abs_of_pos hw,density_eq_betaPDF_pos hz]
  have he' : (e u-z 0)/(z 1-z 0)=u := by unfold e; rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hw.ne']
  rw [he']
  change ENNReal.ofReal ((z 1-z 0)*(betaPDFReal (z 2) (z 3) u/(z 1-z 0)))=_
  rw [mul_div_cancel₀ _ hw.ne']
  rfl

theorem widthLogLik_physical {n : ℕ} (a b : ℝ) (d : Fin n → ℝ) {w : ℝ}
    (hd : ∀ i, d i<1) (hw : ∀ i, 1-d i<w) :
    (∑ i, log (leftDensity a b 1 (d i) (1-w))) =
      (∑ i : Fin n, (-UnivariateML.Beta.logBeta (a,b)+(b-1)*log (1-d i)))+
        widthLogLik a b d w := by
  have he (i : Fin n) : log (leftDensity a b 1 (d i) (1-w)) =
      -UnivariateML.Beta.logBeta (a,b)+(b-1)*log (1-d i)-
        (a+b-1)*log w+(a-1)*log (w-(1-d i)) := by
    rw [leftDensity,ite_eq_left ⟨by linarith [hw i],hd i⟩,log_exp,leftLogKernel]
    rw [show (1:ℝ)-(1-w)=w by ring,show d i-(1-w)=w-(1-d i) by ring]
    ring
  simp_rw [he]
  unfold widthLogLik
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

theorem widthFit_physical_max {n : ℕ} (hn : 0<n) {a b : ℝ} (ha : 1<a) (hb : 0<b)
    (d : Fin n → ℝ) (hd : ∀ i,d i<1) :
    (∀ i,1-widthFit a b d<d i) ∧
    ∀ L, (∀ i,L<d i) → L≠1-widthFit a b d →
      (∑ i, log (leftDensity a b 1 (d i) L)) <
      ∑ i, log (leftDensity a b 1 (d i) (1-widthFit a b d)) := by
  have h := widthFit_strict_max hn ha hb d hd
  refine ⟨fun i ↦ by linarith [h.1 i],fun L hL hne ↦ ?_⟩
  rw [show L=1-(1-L) by ring,widthLogLik_physical a b d hd (fun i ↦ by linarith [hL i]),
    widthLogLik_physical a b d hd h.1]
  apply add_lt_add_right
  exact h.2 _ (fun i ↦ by linarith [hL i]) (fun hh ↦ hne (by linarith))

theorem normalizedLaw {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) :
    (NSBetaJoint.physicalLaw z).map (fun x ↦ (x-z 0)/(z 1-z 0))=betaMeasure (z 2) (z 3) := by
  rw [physicalLaw_map_pos hz,Measure.map_map (by fun_prop) (by fun_prop)]
  have h : (fun x : ℝ ↦ (x-z 0)/(z 1-z 0)) ∘ (fun u : ℝ ↦ z 0+(z 1-z 0)*u) = id := by
    funext u
    simp only [Function.comp_apply,id_eq,add_sub_cancel_left]
    exact mul_div_cancel_left₀ _ (sub_pos.mpr hz.1).ne'
  rw [h,Measure.map_id]

theorem reflectedLaw {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) :
    (NSBetaJoint.physicalLaw z).map (fun x ↦ (z 1-x)/(z 1-z 0))=betaMeasure (z 3) (z 2) := by
  rw [← NSBetaJoint.betaMeasure_reflect hz.2.1 hz.2.2,← normalizedLaw hz,Measure.map_map (by fun_prop) (by fun_prop)]
  congr 1
  funext x
  dsimp
  field_simp [(sub_pos.mpr hz.1).ne']
  ring

noncomputable def lowerSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    IIDSample P (betaMeasure (z 2) (z 3)) :=
  normalizedLaw hz ▸ Threshold.mapSample sample (fun x ↦ (x-z 0)/(z 1-z 0)) (by fun_prop)

noncomputable def upperSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    IIDSample P (betaMeasure (z 3) (z 2)) :=
  reflectedLaw hz ▸ Threshold.mapSample sample (fun x ↦ (z 1-x)/(z 1-z 0)) (by fun_prop)

theorem lowerSample_obs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    (i : ℕ) (w : Ω) :
    (lowerSample hz sample).obs i w=(sample.obs i w-z 0)/(z 1-z 0) :=
  SupportEdge.transport_obs (normalizedLaw hz) _ i w

theorem upperSample_obs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    (i : ℕ) (w : Ω) :
    (upperSample hz sample).obs i w=(z 1-sample.obs i w)/(z 1-z 0) :=
  SupportEdge.transport_obs (reflectedLaw hz) _ i w

theorem lower_min_eq {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    {n : ℕ} (hn : 0<n) (w : Ω) :
    Threshold.sampleMin (lowerSample hz sample) n w=
      (Threshold.sampleMin sample n w-z 0)/(z 1-z 0) := by
  apply eq_of_forall_lt_iff
  intro t
  rw [Threshold.lt_sampleMin_iff _ hn,lt_div_iff₀ (sub_pos.mpr hz.1),lt_sub_iff_add_lt,
    Threshold.lt_sampleMin_iff _ hn]
  constructor <;> intro h i hi
  · have hh := h i hi
    rw [lowerSample_obs,lt_div_iff₀ (sub_pos.mpr hz.1)] at hh
    linarith
  · rw [lowerSample_obs,lt_div_iff₀ (sub_pos.mpr hz.1)]
    linarith [h i hi]

theorem upper_min_eq {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    {n : ℕ} (hn : 0<n) (w : Ω) :
    Threshold.sampleMin (upperSample hz sample) n w=
      (z 1-Threshold.sampleMax sample n w)/(z 1-z 0) := by
  apply eq_of_forall_lt_iff
  intro t
  rw [Threshold.lt_sampleMin_iff _ hn,lt_div_iff₀ (sub_pos.mpr hz.1),lt_sub_comm,
    Threshold.sampleMax_lt_iff _ hn]
  constructor <;> intro h i hi
  · have hh := h i hi
    rw [upperSample_obs,lt_div_iff₀ (sub_pos.mpr hz.1)] at hh
    linarith
  · rw [upperSample_obs,lt_div_iff₀ (sub_pos.mpr hz.1)]
    linarith [h i hi]

theorem lower_minimum_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Threshold.weibullExtremeLaw_probability (α:=z 2)
      (c:=coefficient (z 2) (z 3)/z 2) (div_pos (inv_pos.mpr (beta_pos hz.2.1 hz.2.2)) hz.2.1)
    TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^(z 2)⁻¹*
      ((Threshold.sampleMin sample n w-z 0)/(z 1-z 0))) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw (coefficient (z 2) (z 3)/z 2) (z 2)) := by
  let := isProbabilityMeasureBeta hz.2.1 hz.2.2
  let := Threshold.weibullExtremeLaw_probability (α:=z 2)
    (c:=coefficient (z 2) (z 3)/z 2) (div_pos (inv_pos.mpr (beta_pos hz.2.1 hz.2.2)) hz.2.1)
  have H := SupportEdge.minimum_limit (edge hz.2.1 hz.2.2).1 (lowerSample hz sample)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    by_cases hn : 0<n
    · change (n:ℝ)^(z 2)⁻¹*Threshold.sampleMin (lowerSample hz sample) n w=_
      rw [lower_min_eq hz sample hn w]
    · have h : n=0 := by omega
      subst n
      simp only [Nat.cast_zero,Real.zero_rpow (inv_ne_zero hz.2.1.ne'),zero_mul]

theorem upper_minimum_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Threshold.weibullExtremeLaw_probability (α:=z 3)
      (c:=coefficient (z 3) (z 2)/z 3) (div_pos (inv_pos.mpr (beta_pos hz.2.2 hz.2.1)) hz.2.2)
    TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^(z 3)⁻¹*
      ((z 1-Threshold.sampleMax sample n w)/(z 1-z 0))) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw (coefficient (z 3) (z 2)/z 3) (z 3)) := by
  let := isProbabilityMeasureBeta hz.2.2 hz.2.1
  let := Threshold.weibullExtremeLaw_probability (α:=z 3)
    (c:=coefficient (z 3) (z 2)/z 3) (div_pos (inv_pos.mpr (beta_pos hz.2.2 hz.2.1)) hz.2.2)
  have H := SupportEdge.minimum_limit (edge hz.2.2 hz.2.1).1 (upperSample hz sample)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    by_cases hn : 0<n
    · change (n:ℝ)^(z 3)⁻¹*Threshold.sampleMin (upperSample hz sample) n w=_
      rw [upper_min_eq hz sample hn w]
    · have h : n=0 := by omega
      subst n
      simp only [Nat.cast_zero,Real.zero_rpow (inv_ne_zero hz.2.2.ne'),zero_mul]

/-- Reported endpoint estimates on the original affine scale. -/
noncomputable def lowerFit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    (n : ℕ) (w : Ω) :=
  z 1-(z 1-z 0)*widthFit (z 2) (z 3) (fun i : Fin n ↦ (lowerSample hz sample).obs i w)

noncomputable def upperFit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (sample : IIDSample P (NSBetaJoint.physicalLaw z))
    (n : ℕ) (w : Ω) :=
  z 0+(z 1-z 0)*widthFit (z 3) (z 2) (fun i : Fin n ↦ (upperSample hz sample).obs i w)

theorem lower_fit_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : 1<z 2) (ha2 : z 2<2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Endpoint.poissonLaw_probability (z 2)
    TendstoInDistribution (fun n w ↦ Edge.scale (coefficient (z 2) (z 3)/z 2) (z 2) n*
      (lowerFit hz sample n w-z 0)) atTop
      (fun w ↦ -(z 1-z 0)*Endpoint.poissonRoot (z 2) w) (fun _ ↦ P) (Endpoint.poissonLaw (z 2)) := by
  let := Endpoint.poissonLaw_probability (z 2)
  have H := (fractional_width_limit ha ha2 hz.2.2 (lowerSample hz sample)).continuous_comp
    (show Continuous (fun x : ℝ ↦ -(z 1-z 0)*x) by fun_prop)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    change -(z 1-z 0)*widthStatistic (lowerSample hz sample) _ n w=_
    unfold widthStatistic lowerFit
    ring

theorem upper_fit_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : 1<z 3) (ha2 : z 3<2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Endpoint.poissonLaw_probability (z 3)
    TendstoInDistribution (fun n w ↦ Edge.scale (coefficient (z 3) (z 2)/z 3) (z 3) n*
      (upperFit hz sample n w-z 1)) atTop
      (fun w ↦ (z 1-z 0)*Endpoint.poissonRoot (z 3) w) (fun _ ↦ P) (Endpoint.poissonLaw (z 3)) := by
  let := Endpoint.poissonLaw_probability (z 3)
  have H := (fractional_width_limit ha ha2 hz.2.1 (upperSample hz sample)).continuous_comp
    (show Continuous (fun x : ℝ ↦ (z 1-z 0)*x) by fun_prop)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    change (z 1-z 0)*widthStatistic (upperSample hz sample) _ n w=_
    unfold widthStatistic upperFit
    ring

theorem lower_fit_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : z 2=2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(lowerFit hz sample n w-z 0))
      atTop (fun x ↦ -(z 1-z 0)*x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 3)/2)⁻¹).toNNReal) := by
  have H := (critical_width_limit_of_eq ha hz.2.2 (lowerSample hz sample)).continuous_comp
    (show Continuous (fun x : ℝ ↦ -(z 1-z 0)*x) by fun_prop)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    change -(z 1-z 0)*widthStatistic (lowerSample hz sample) _ n w=_
    unfold widthStatistic lowerFit
    ring

theorem upper_fit_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : z 3=2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(upperFit hz sample n w-z 1))
      atTop (fun x ↦ (z 1-z 0)*x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 2)/2)⁻¹).toNNReal) := by
  have H := (critical_width_limit_of_eq ha hz.2.1 (upperSample hz sample)).continuous_comp
    (show Continuous (fun x : ℝ ↦ (z 1-z 0)*x) by fun_prop)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    change (z 1-z 0)*widthStatistic (upperSample hz sample) _ n w=_
    unfold widthStatistic upperFit
    ring

theorem fit_scale {n : ℕ} (hn : 0<n) {a k : ℝ} (ha : 1<a) (hk : 0<k)
    (x : Fin n → ℝ) (hx : ∀ i, 0<x i) :
    Endpoint.fit a (fun i ↦ k*x i)=k*Endpoint.fit a x := by
  have hf := Endpoint.fit_root hn ha x hx
  have hfx : ∀ i, 0<k*x i := fun i ↦ mul_pos hk (hx i)
  have H := Endpoint.fit_root hn ha (fun i ↦ k*x i) hfx
  obtain ⟨r,hr,hu⟩ := Endpoint.exists_endpoint_root hn ha (fun i ↦ k*x i) hfx
  have hs : (∀ i, k*x i<k*Endpoint.fit a x) ∧
      Endpoint.endpointScore a (fun i ↦ k*x i) (k*Endpoint.fit a x)=0 := by
    refine ⟨fun i ↦ mul_lt_mul_of_pos_left (hf.1 i) hk,?_⟩
    unfold Endpoint.endpointScore
    have he (i : Fin n) : k*x i/(k*Endpoint.fit a x-k*x i)=x i/(Endpoint.fit a x-x i) := by
      rw [← mul_sub,mul_div_mul_left _ _ hk.ne']
    simp_rw [he]
    exact hf.2
  exact (hu _ H).trans (hu _ hs).symm

theorem lowerFit_data_only {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (ha : 1<z 2)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0<n)
    (w : Ω) (hw : ∀ i : Fin n, sample.obs i w<z 1) :
    lowerFit hz sample n w =
      z 1-Endpoint.fit (1+(z 2-1)/z 3) (fun i : Fin n ↦ z 1-sample.obs i w) := by
  unfold lowerFit widthFit
  simp_rw [lowerSample_obs]
  have hα : 1<1+(z 2-1)/z 3 := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hz.2.2)
  have hW := sub_pos.mpr hz.1
  have hx (i : Fin n) : 0<1-(sample.obs i w-z 0)/(z 1-z 0) := by
    apply sub_pos.mpr
    exact (div_lt_one hW).mpr (by linarith [hw i])
  have H := fit_scale hn hα hW _ hx
  have he : (fun i : Fin n ↦ (z 1-z 0)*(1-(sample.obs i w-z 0)/(z 1-z 0))) =
      fun i : Fin n ↦ z 1-sample.obs i w := by
    funext i
    field_simp [hW.ne']
    ring
  rw [he] at H
  rw [H]

theorem upperFit_data_only {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (ha : 1<z 3)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0<n)
    (w : Ω) (hw : ∀ i : Fin n, z 0<sample.obs i w) :
    upperFit hz sample n w =
      z 0+Endpoint.fit (1+(z 3-1)/z 2) (fun i : Fin n ↦ sample.obs i w-z 0) := by
  unfold upperFit widthFit
  simp_rw [upperSample_obs]
  have hα : 1<1+(z 3-1)/z 2 := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hz.2.1)
  have hW := sub_pos.mpr hz.1
  have hx (i : Fin n) : 0<1-(z 1-sample.obs i w)/(z 1-z 0) := by
    apply sub_pos.mpr
    exact (div_lt_one hW).mpr (by linarith [hw i])
  have H := fit_scale hn hα hW _ hx
  have he : (fun i : Fin n ↦ (z 1-z 0)*(1-(z 1-sample.obs i w)/(z 1-z 0))) =
      fun i : Fin n ↦ sample.obs i w-z 0 := by
    funext i
    field_simp [hW.ne']
    ring
  rw [he] at H
  rw [H]

theorem leftLikelihood_powerBeta {n : ℕ} {a b U L : ℝ} (hb : 0<b)
    (x : Fin n → ℝ) (hL : ∀ i,L<x i) (hU : ∀ i,x i<U) :
    (∑ i, log (leftDensity a b U (x i) L)) =
      (∑ i : Fin n, (-UnivariateML.Beta.logBeta (a,b)+(b-1)*log (U-x i)))+
        b*Endpoint.logLik (1+(a-1)/b) (fun i ↦ U-x i) (U-L) := by
  have he (i : Fin n) : log (leftDensity a b U (x i) L) =
    -UnivariateML.Beta.logBeta (a,b)+(b-1)*log (U-x i)-
      (a+b-1)*log (U-L)+(a-1)*log (U-L-(U-x i)) := by
    rw [leftDensity,ite_eq_left ⟨hL i,hU i⟩,log_exp,leftLogKernel]
    rw [show U-L-(U-x i)=x i-L by ring]
    ring
  simp_rw [he]
  unfold Endpoint.logLik
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  field_simp [hb.ne']
  ring

theorem lowerFit_max {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (ha : 1<z 2)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0<n)
    (w : Ω) (hw : ∀ i : Fin n, sample.obs i w<z 1) :
    (∀ i : Fin n, lowerFit hz sample n w<sample.obs i w) ∧
      ∀ t, (∀ i : Fin n,t<sample.obs i w) → t≠lowerFit hz sample n w →
      (∑ i : Fin n, log (leftDensity (z 2) (z 3) (z 1) (sample.obs i w) t)) <
      ∑ i : Fin n, log (leftDensity (z 2) (z 3) (z 1) (sample.obs i w) (lowerFit hz sample n w)) := by
  let x : Fin n → ℝ := fun i ↦ z 1-sample.obs i w
  let a : ℝ := 1+(z 2-1)/z 3
  have ha' : 1<a := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hz.2.2)
  have hx (i : Fin n) : 0<x i := sub_pos.mpr (hw i)
  have hf := Endpoint.fit_root hn ha' x hx
  have hfit := lowerFit_data_only hz ha sample hn w hw
  have hfeas (i : Fin n) : lowerFit hz sample n w<sample.obs i w := by
    rw [hfit]
    linarith [hf.1 i]
  refine ⟨hfeas,fun t ht hne ↦ ?_⟩
  rw [leftLikelihood_powerBeta hz.2.2 _ ht hw,leftLikelihood_powerBeta hz.2.2 _ hfeas hw]
  apply add_lt_add_right
  apply mul_lt_mul_of_pos_left _ hz.2.2
  rw [hfit,sub_sub_cancel]
  exact Endpoint.root_strict_max hn ha' x hx hf.1 hf.2
    (fun i ↦ by dsimp [x]; linarith [ht i]) (fun h ↦ hne (by rw [hfit]; linarith))

theorem rightDensity_eq {a b : ℝ} (ha : 0<a) (hb : 0<b) (L U x : ℝ) :
    leftDensity b a (-L) (-x) (-U)=NSBetaJoint.density x (WithLp.toLp 2 ![L,U,a,b]) := by
  rw [← leftDensity_eq]
  unfold leftDensity leftLogKernel
  have he : (-U < -x ∧ -x < -L) ↔ (L<x ∧ x<U) := by
    simp only [neg_lt_neg_iff]; exact and_comm
  rw [if_congr he rfl rfl]
  split_ifs
  · congr 1
    rw [NSBetaOneEdge.logBeta_swap hb ha,show -L- -x=x-L by ring,
      show -L- -U=U-L by ring,show -x- -U=U-x by ring]
    ring
  · rfl

theorem upperFit_max {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}
    (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3) (ha : 1<z 3)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0<n)
    (w : Ω) (hw : ∀ i : Fin n,z 0<sample.obs i w) :
    (∀ i : Fin n,sample.obs i w<upperFit hz sample n w) ∧
      ∀ t, (∀ i : Fin n,sample.obs i w<t) → t≠upperFit hz sample n w →
      (∑ i : Fin n, log (leftDensity (z 3) (z 2) (-z 0) (-sample.obs i w) (-t))) <
      ∑ i : Fin n, log (leftDensity (z 3) (z 2) (-z 0) (-sample.obs i w) (-upperFit hz sample n w)) := by
  let x : Fin n → ℝ := fun i ↦ sample.obs i w-z 0
  let a : ℝ := 1+(z 3-1)/z 2
  have ha' : 1<a := lt_add_of_pos_right _ (div_pos (sub_pos.mpr ha) hz.2.1)
  have hx (i : Fin n) : 0<x i := sub_pos.mpr (hw i)
  have hf := Endpoint.fit_root hn ha' x hx
  have hfit := upperFit_data_only hz ha sample hn w hw
  have hfeas (i : Fin n) : sample.obs i w<upperFit hz sample n w := by
    rw [hfit]
    linarith [hf.1 i]
  refine ⟨hfeas,fun t ht hne ↦ ?_⟩
  rw [leftLikelihood_powerBeta hz.2.1 _ (fun i ↦ neg_lt_neg (ht i)) (fun i ↦ neg_lt_neg (hw i)),
    leftLikelihood_powerBeta hz.2.1 _ (fun i ↦ neg_lt_neg (hfeas i)) (fun i ↦ neg_lt_neg (hw i))]
  apply add_lt_add_right
  apply mul_lt_mul_of_pos_left _ hz.2.1
  have he : (fun i : Fin n ↦ -z 0- -sample.obs i w)=x := by funext i; dsimp [x]; ring
  rw [he, hfit,show -z 0- -(z 0+Endpoint.fit a x)=Endpoint.fit a x by ring]
  exact Endpoint.root_strict_max hn ha' x hx hf.1 hf.2
    (fun i ↦ by dsimp [x]; linarith [ht i]) (fun h ↦ hne (by rw [hfit]; linarith))

/-- Holding the lower endpoint at a data point annihilates the raw likelihood. -/
theorem likelihood_at_lower_contact_zero {n : ℕ} (a b U : ℝ)
    (x : Fin n → ℝ) (j : Fin n) :
    (∏ i, leftDensity a b U (x i) (x j)) = 0 := by
  apply Finset.prod_eq_zero (Finset.mem_univ j)
  simp [leftDensity]

/-- Holding the upper endpoint at a data point has the same degeneracy. -/
theorem likelihood_at_upper_contact_zero {n : ℕ} (a b L : ℝ)
    (x : Fin n → ℝ) (j : Fin n) :
    (∏ i, leftDensity b a (-L) (-x i) (-x j)) = 0 := by
  apply Finset.prod_eq_zero (Finset.mem_univ j)
  simp [leftDensity]


end Asymptotics.NSBetaEdge
