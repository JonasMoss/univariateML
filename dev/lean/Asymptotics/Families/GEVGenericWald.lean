module

public import Asymptotics.Families.GEVUniversalConfine
public import Asymptotics.Families.GEVRegular
public import Asymptotics.Endpoint.GEVConfine

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GEVRegular
open Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem generic_density_pos {truth : Param} (htruth : truth∈GEV.fitDomain) :
    ∀ᵐ d ∂law truth, 0<GEV.density d truth := by
  rw [law,GEV.density_law_map htruth]
  have hm := (GEV.density_measurable_on_data truth).ennreal_ofReal
  rw [ae_withDensity_iff hm]
  exact ae_of_all _ fun x hx ↦ ENNReal.ofReal_pos.mp (pos_iff_ne_zero.mpr hx)

theorem generic_strict_affinity {truth : Param} (htruth : truth ∈ GEV.fitDomain) {p : Param}
    (hp : p ∈ GEV.fitDomain) (hne : p ≠ truth) :
    (∫ d,Real.sqrt (GEV.density d p/GEV.density d truth) ∂GEVRegular.law truth) < 1 := by
  let f (d : ℝ) := GEV.density d truth
  let g (d : ℝ) := GEV.density d p
  have hf : ∀ d, 0 ≤ f d := fun d ↦ GEV.density_nonnegative_on_domain (d := d) htruth
  have hg : ∀ d, 0 ≤ g d := fun d ↦ GEV.density_nonnegative_on_domain hp
  have hfm : Measurable f := GEV.density_measurable_on_data truth
  have hgm : Measurable g := GEV.density_measurable_on_data p
  have hfi' : (∫ d,f d) = 1 := by
    exact GEV.density_integral htruth
  have hgi' : (∫ d,g d) = 1 := GEV.density_integral hp
  have hfi := Integrable.of_integral_ne_zero (show (∫ d,f d) ≠ 0 by rw [hfi'];norm_num)
  have hgi := Integrable.of_integral_ne_zero (show (∫ d,g d) ≠ 0 by rw [hgi'];norm_num)
  let H (d : ℝ) := Real.sqrt (f d)*Real.sqrt (g d)
  have hHm : Measurable H := hfm.sqrt.mul hgm.sqrt
  have hHi : Integrable H := by
    refine ((hfi.add hgi).div_const 2).mono' hHm.aestronglyMeasurable ?_
    apply ae_of_all
    intro d
    have h := sq_nonneg (Real.sqrt (f d)-Real.sqrt (g d))
    rw [Real.norm_of_nonneg (mul_nonneg (Real.sqrt_nonneg _) (Real.sqrt_nonneg _))]
    change H d ≤ (f d+g d)/2
    unfold H
    nlinarith [Real.sq_sqrt (hf d),Real.sq_sqrt (hg d)]
  let D (d : ℝ) := (Real.sqrt (f d)-Real.sqrt (g d))^2
  have hD : D = fun d ↦ f d+g d-2*H d := by
    funext d
    unfold D H
    nlinarith [Real.sq_sqrt (hf d),Real.sq_sqrt (hg d)]
  have hDi : Integrable D := by rw [hD]; exact (hfi.add hgi).sub (hHi.const_mul _)
  have hDint : (∫ d,D d) = 2-2*(∫ d,H d) := by
    rw [hD]
    change (∫ d, (f+g) d - 2*H d) = _
    rw [integral_sub (hfi.add hgi) (hHi.const_mul _)]
    simp only [Pi.add_apply]
    rw [integral_add hfi hgi,integral_const_mul,hfi',hgi']
    ring
  have hDpos : 0 < ∫ d,D d := by
    have hn : 0 ≤ ∫ d,D d := integral_nonneg fun _ ↦ sq_nonneg _
    refine lt_of_le_of_ne hn ?_
    intro hzero
    have hae : D =ᵐ[volume] 0 :=
      (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _) hDi).mp hzero.symm
    have hfg : f =ᵐ[volume] g := by
      filter_upwards [hae] with d hd
      have h' : Real.sqrt (f d)=Real.sqrt (g d) := by
        have hz : (Real.sqrt (f d)-Real.sqrt (g d))^2=0 := hd
        exact sub_eq_zero.mp (eq_zero_of_pow_eq_zero hz)
      change f d = g d
      rw [← Real.sq_sqrt (hf d),← Real.sq_sqrt (hg d),h']
    apply hne
    apply GEV.density_identifiable hp htruth
    apply withDensity_congr_ae
    filter_upwards [hfg] with d hd
    exact congrArg ENNReal.ofReal hd.symm
  have hEq : (∫ d,Real.sqrt (g d/f d) ∂GEVRegular.law truth) = ∫ d,H d := by
    rw [GEVRegular.law,GEV.density_law_map htruth,integral_withDensity_eq_integral_toReal_smul hfm.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply integral_congr_ae
    apply ae_of_all
    intro d
    dsimp only
    rw [ENNReal.toReal_ofReal (hf d),smul_eq_mul]
    by_cases h : f d=0
    · simp [H,h]
    · have hp' : 0 < f d := lt_of_le_of_ne (hf d) (Ne.symm h)
      rw [Real.sqrt_div (hg d),div_eq_mul_inv]
      unfold H
      have hh := Real.sq_sqrt (hf d)
      have hn := (Real.sqrt_pos.mpr hp').ne'
      field_simp [hn]
      rw [hh,mul_comm]
  change (∫ d,Real.sqrt (g d/f d) ∂GEVRegular.law truth) < 1
  rw [hEq]
  linarith

theorem generic_envelope_ratio_integrable {truth : Param} {C : ℝ} (htruth : truth ∈ GEV.fitDomain) (hC : 0 < C) :
    Integrable (fun d ↦ (C/(1+d^2))/GEV.density d truth) (GEVRegular.law truth) := by
  rw [GEVRegular.law,GEV.density_law_map htruth,integrable_withDensity_iff_integrable_smul'
    (GEV.density_measurable_on_data truth).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have h := integrable_inv_one_add_sq.const_mul C
  have hf := GEV.density_measurable_on_data truth
  refine h.mono' ((hf.ennreal_ofReal.ennreal_toReal).smul ((by fun_prop : Measurable (fun d : ℝ ↦ C/(1+d^2))).div hf) |>.aestronglyMeasurable) (ae_of_all _ fun d ↦ ?_)
  simp only [ENNReal.toReal_ofReal (GEV.density_nonnegative_on_domain htruth),smul_eq_mul]
  by_cases hd : GEV.density d truth = 0
  · simp [hd]
    positivity
  · rw [show GEV.density d truth*(C/(1+d^2)/GEV.density d truth) = C/(1+d^2) by field_simp]
    rw [Real.norm_of_nonneg (by positivity),div_eq_mul_inv]

@[expose] noncomputable def generic_sqrtContrast (truth : Param) (d : ℝ) (p : Param) : ℝ :=
  Real.log (GEV.density d truth) + 2*(Real.sqrt (GEV.density d p/GEV.density d truth)-1)

theorem generic_logDensity_le_sqrtContrast {truth : Param} (htruth : truth ∈ GEV.fitDomain) {d : ℝ} (hf : 0 < GEV.density d truth)
    {p : Param} (hp : p ∈ GEV.fitDomain) :
    GEV.logDensity d p ≤ (generic_sqrtContrast truth d p : EReal) := by
  unfold GEV.logDensity generic_sqrtContrast
  split
  · rename_i hg
    apply EReal.coe_le_coe_iff.mpr
    have h := Real.log_le_sub_one_of_pos (Real.sqrt_pos.mpr (div_pos hg hf))
    rw [Real.log_sqrt (div_nonneg hg.le hf.le),Real.log_div hg.ne' hf.ne'] at h
    linarith
  · exact bot_le

theorem generic_compact_sqrt_envelope {truth : Param} (htruth : truth ∈ GEV.fitDomain)
    (hlog : Integrable (fun d ↦ Real.log (GEV.density d truth)) (GEVRegular.law truth))
    (K : Set Param) (hK : IsCompact K) (hdom : K ⊆ GEV.fitDomain)
    {p : Param} (hp : p ∈ K) (hne : p ≠ truth) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ p ∈ U ∧ Measurable g ∧
      Integrable g (GEVRegular.law truth) ∧
      (∀ᵐ d ∂GEVRegular.law truth, ∀ q ∈ K ∩ U, generic_sqrtContrast truth d q ≤ g d) ∧
      (∫ d,g d ∂GEVRegular.law truth) < ∫ d,Real.log (GEV.density d truth) ∂GEVRegular.law truth := by
  let := GEVRegular.law_probability truth
  obtain ⟨C,hC,hbound⟩ := GEV.compact_density_envelope K hK hdom ⟨p,hp⟩
  let r (n : ℕ) : ℝ := 1/((n:ℝ)+1)
  let J (n : ℕ) := K ∩ Metric.closedBall p (r n)
  have hr (n : ℕ) : 0 < r n := by dsimp [r]; positivity
  have hpJ (n : ℕ) : p ∈ J n := ⟨hp,Metric.mem_closedBall_self (hr n).le⟩
  have hj (n : ℕ) : IsCompact (J n) := hK.inter_right Metric.isClosed_closedBall
  let e (n : ℕ) (d : ℝ) := sSup ((fun q ↦ GEV.density d q) '' J n)
  have heme (n : ℕ) : Measurable (e n) :=
    GEV.compact_density_sup (J n) (hj n) (fun q hq ↦ hdom hq.1) ⟨p,hpJ n⟩
  have hbd (n : ℕ) (d : ℝ) : BddAbove ((fun q ↦ GEV.density d q) '' J n) := by
    refine ⟨C/(1+d^2),?_⟩
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hle (n : ℕ) (d : ℝ) (q : Param) (hq : q ∈ J n) : GEV.density d q ≤ e n d :=
    le_csSup (hbd n d) (mem_image_of_mem _ hq)
  have he0 (n : ℕ) (d : ℝ) : 0 ≤ e n d :=
    (GEV.density_nonnegative_on_domain (hdom hp)).trans (hle n d p (hpJ n))
  have heB (n : ℕ) (d : ℝ) : e n d ≤ C/(1+d^2) := by
    apply csSup_le (show ((fun q ↦ GEV.density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
    rintro y ⟨q,hq,rfl⟩
    exact hbound q hq.1 d
  have hlim (d : ℝ) : Tendsto (fun n ↦ e n d) atTop (𝓝 (GEV.density d p)) := by
    have hu : UpperSemicontinuousOn (fun q ↦ GEV.density d q) K :=
      GEV.density_usc.comp (continuous_const.prodMk continuous_id).continuousOn
        (fun q hq ↦ ⟨mem_univ _,hdom hq⟩)
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hh := hu p hp (GEV.density d p+ε/2) (by linarith)
    obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
    obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp hV
    have hz : Tendsto r atTop (𝓝 0) := by
      have hh := tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
      have hh' := hh.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) at hh'
      simpa [r,one_div] using hh'
    filter_upwards [hz.eventually (Iio_mem_nhds hρ)] with n hn
    have hupper : e n d ≤ GEV.density d p+ε/2 := by
      apply csSup_le (show ((fun q ↦ GEV.density d q) '' J n).Nonempty from ⟨_,mem_image_of_mem _ (hpJ n)⟩)
      rintro y ⟨q,hq,rfl⟩
      have hball : q ∈ Metric.ball p ρ := lt_of_le_of_lt hq.2 hn
      exact (hsub ⟨hρsub hball,hq.1⟩).le
    rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr (hle n d p (hpJ n)))]
    linarith
  let F (n : ℕ) (d : ℝ) := Real.sqrt (e n d/GEV.density d truth)
  have hFm (n : ℕ) : Measurable (F n) :=
    ((heme n).div (GEV.density_measurable_on_data truth)).sqrt
  let D (d : ℝ) := 1+(C/(1+d^2))/GEV.density d truth
  have hDi : Integrable D (GEVRegular.law truth) := (integrable_const _).add (generic_envelope_ratio_integrable htruth hC)
  have hFB (n : ℕ) : ∀ᵐ d ∂GEVRegular.law truth, ‖F n d‖ ≤ D d := by
    filter_upwards [generic_density_pos htruth] with d hf
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    unfold D
    have h := Real.sq_sqrt (div_nonneg (he0 n d) hf.le)
    have hh := div_le_div_of_nonneg_right (heB n d) hf.le
    nlinarith [sq_nonneg (Real.sqrt (e n d/GEV.density d truth)-1)]
  have hFi (n : ℕ) : Integrable (F n) (GEVRegular.law truth) := hDi.mono' (hFm n).aestronglyMeasurable (hFB n)
  have hFlim : ∀ᵐ d ∂GEVRegular.law truth, Tendsto (fun n ↦ F n d) atTop
      (𝓝 (Real.sqrt (GEV.density d p/GEV.density d truth))) := by
    exact ae_of_all _ fun d ↦ Real.continuous_sqrt.continuousAt.tendsto.comp ((hlim d).div_const _)
  have hi := tendsto_integral_filter_of_dominated_convergence D
    (Eventually.of_forall fun n ↦ (hFm n).aestronglyMeasurable)
    (Eventually.of_forall hFB) hDi hFlim
  obtain ⟨n,hn⟩ := (hi.eventually (Iio_mem_nhds (generic_strict_affinity htruth (hdom hp) hne))).exists
  let g (d : ℝ) := Real.log (GEV.density d truth)+2*(F n d-1)
  refine ⟨Metric.ball p (r n),g,Metric.isOpen_ball,Metric.mem_ball_self (hr n),
    (GEV.density_measurable_on_data truth).log.add ((hFm n).sub measurable_const |>.const_mul _),
    (hlog).add (((hFi n).sub (integrable_const _)).const_mul _),?_,?_⟩
  · filter_upwards [generic_density_pos htruth] with d hf q hq
    have hh := hle n d q ⟨hq.1,Metric.ball_subset_closedBall hq.2⟩
    have h := Real.sqrt_le_sqrt (div_le_div_of_nonneg_right hh hf.le)
    unfold generic_sqrtContrast g F
    linarith
  · unfold g
    change (∫ d,Real.log (GEV.density d truth)+2*((F n) - (fun _ : ℝ ↦ (1:ℝ))) d ∂GEVRegular.law truth) < _
    rw [integral_add (hlog) (((hFi n).sub (integrable_const _)).const_mul _),
      integral_const_mul]
    simp only [Pi.sub_apply]
    rw [integral_sub (hFi n) (integrable_const _)]
    simp only [integral_const,probReal_univ,smul_eq_mul,one_mul]
    linarith

/-- Compact Wald separation for the extended log likelihood (including contact). -/
theorem generic_compact_separation {truth : Param} (htruth : truth ∈ GEV.fitDomain)
    (hlog : Integrable (fun d ↦ Real.log (GEV.density d truth)) (GEVRegular.law truth))
    (s : IIDSample P (GEVRegular.law truth)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ GEV.fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun d ↦ Real.log (GEV.density d truth)) GEV.logDensity)
      (K ∩ {p | ε ≤ dist p truth}) δ := by
  classical
  let := GEVRegular.law_probability truth
  let A := K ∩ {p | ε ≤ dist p truth}
  have hc : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have h (p : A) := generic_compact_sqrt_envelope htruth hlog K hK hdom p.prop.1 (by
    intro he
    have hh := p.prop.2
    change ε ≤ dist (p:Param) truth at hh
    rw [he,dist_self] at hh
    linarith)
  choose U g ho hz hm hi hbound hgap using h
  obtain ⟨F,hF⟩ := hc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i)
    (fun i _ ↦ excludes_of_extended_envelope s ((GEV.density_measurable_on_data truth).log)
      (hlog) (hm i) (hi i) (by
        filter_upwards [hbound i,generic_density_pos htruth] with d hd hpos q hq
        exact (generic_logDensity_le_sqrtContrast htruth hpos (hdom hq.1)).trans
          (EReal.coe_le_coe_iff.mpr (hd q hq))) (hgap i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,hz'.1,hiU⟩⟩


end Asymptotics.GEVRegular
end
