module
public import Asymptotics.Families.Twopiece2HeldUniformConfine
public import Asymptotics.Families.Twopiece2HeldUniformPeel
import all Asymptotics.Threshold.Uniform
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformConfine
open Threshold
open Twopiece2HeldUniformConfine (ell ell_continuous integrable_uniform_continuous)

/-- At uniform truth, any positive finite shape has a strict
population likelihood gap: its normalized density leaks outside the
fixed interval. No Gamma inequality comparing shape scores is needed. -/
theorem population_strict {μ m σ v : ℝ} (hσ : 0<σ) (hv : 1≤v) :
    (∫ x,ell m σ x v ∂uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))<
      ∫ x,ell μ σ x 0 ∂uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  let S := Ioo (μ-ρ) (μ+ρ)
  have hwidth : μ-ρ<μ+ρ := by linarith
  let ν := uniformLaw (μ-ρ) (μ+ρ)
  let _ : IsProbabilityMeasure ν := uniformLaw_probability hwidth
  let p := Ged.chart (m,σ,v)
  have hp : p∈Ged.domain := Ged.chart_mem (show (m,σ,v)∈Ged.domain from ⟨hσ,hv⟩)
  let _ : IsProbabilityMeasure (Ged.law p) := Ged.law_isProbabilityMeasure hp
  let f := Ged.density p
  have hF : Continuous f := (Ged.continuous_logDensity_obs hp).rexp
  have hf : Integrable f := Integrable.of_integral_ne_zero ((Ged.integral_density hp).trans_ne one_ne_zero)
  have hcomp : Ged.law p Sᶜ≠0 := by
    intro hz
    have hzero := (Ged.law_null_iff p Sᶜ).mp hz
    have hs : Ioo (μ+ρ) (μ+ρ+1)⊆Sᶜ := by
      intro x hx
      change x∉Ioo (μ-ρ) (μ+ρ)
      exact fun h ↦ (not_lt_of_ge hx.1.le) h.2
    have hh := measure_mono (μ:=volume) hs
    rw [hzero] at hh
    simp at hh
  have hmass : (Ged.law p).real S<1 := by
    have hm : 0<(Ged.law p).real Sᶜ := ENNReal.toReal_pos hcomp (measure_ne_top _ _)
    rw [probReal_compl_eq_one_sub measurableSet_Ioo] at hm
    linarith
  have hint : ∫ x in S,f x=(Ged.law p).real S := by
    rw [measureReal_def,Ged.law,withDensity_apply _ measurableSet_Ioo,
      ← ofReal_integral_eq_lintegral_ofReal hf.integrableOn (ae_of_all _ fun _ ↦ (exp_pos _).le),
      ENNReal.toReal_ofReal (integral_nonneg (f:=f) fun _ ↦ (exp_pos _).le)]
  have hratio : (∫ x,2*ρ*f x ∂ν)<1 := by
    rw [GedUniformExperiment.uniform_integral _ _ hwidth,integral_const_mul,
      show μ+ρ-(μ-ρ)=2*ρ by ring,inv_mul_cancel_left₀ (by positivity : (2*ρ:ℝ)≠0)]
    exact hint ▸ hmass
  have hi : Integrable (fun x ↦ ell m σ x v) ν :=
    integrable_uniform_continuous hwidth (ell_continuous m σ v hσ hv)
  have hfi : Integrable (fun x ↦ 2*ρ*f x) ν := integrable_uniform_continuous hwidth (hF.const_mul _)
  have hlog (x : ℝ) : ell m σ x v+log (2*ρ)≤2*ρ*f x-1 := by
    have h := log_le_sub_one_of_pos (show 0<2*ρ*f x from mul_pos (by positivity) (exp_pos _))
    rw [log_mul (by positivity : (2*ρ:ℝ)≠0) (show f x≠0 from (exp_pos _).ne'),show log (f x)=Ged.logDensity x p from log_exp _] at h
    rw [ell,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv))]
    exact (le_of_eq (add_comm _ _)).trans h
  have hm := integral_mono (hi.add (integrable_const _)) (hfi.sub (integrable_const _)) hlog
  change (∫ x,ell m σ x v+log (2*ρ) ∂ν)≤∫ x,2*ρ*f x-1 ∂ν at hm
  rw [integral_add hi (integrable_const _),integral_sub hfi (integrable_const _)] at hm
  simp only [integral_const,probReal_univ,one_smul] at hm
  have hres : (∫ x,ell m σ x v ∂ν)< -log (2*ρ) := by linarith
  simpa [ell,ρ,ν] using hres


/-- The compact comparison now includes the location parameter.
The zero-shape sentinel is the uniform log-density on the true support. -/
noncomputable def jointEll (σ x : ℝ) (p : ℝ×ℝ) := ell p.1 σ x p.2

theorem joint_continuousOn (σ x : ℝ) (hσ : 0<σ) :
    ContinuousOn (jointEll σ x) (univ ×ˢ Ici 1) := by
  have h : Continuous (fun p : ℝ×ℝ ↦ Ged.chart (p.1,σ,p.2)) :=
    Ged.continuous_chart.comp (by fun_prop)
  apply ((Ged.continuousOn_logDensity_param x).comp (h.continuousOn : ContinuousOn _ (univ ×ˢ Ici (1:ℝ)))
    (fun p hp ↦ Ged.chart_mem (show (p.1,σ,p.2)∈Ged.domain from ⟨hσ,hp.2⟩))).congr
  intro p hp
  exact ite_eq_right (ne_of_gt (zero_lt_one.trans_le hp.2))

theorem compact_location_shape_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ) (M : ℝ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ δ>0, Excludes P (meanGap sample (jointEll σ) (μ,0))
      (Icc (μ-sqrt 3*σ) (μ+sqrt 3*σ) ×ˢ Icc 1 M) δ := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  let K := Icc (μ-ρ) (μ+ρ) ×ˢ Icc (1:ℝ) M
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hmap : Continuous (fun p : ℝ×ℝ ↦ Ged.chart (p.1,σ,p.2)) :=
    Ged.continuous_chart.comp (by fun_prop)
  let Q := (fun p : ℝ×ℝ ↦ Ged.chart (p.1,σ,p.2)) '' K
  have hQ : IsCompact Q := hK.image hmap
  have hdom : Q⊆Ged.domain := by rintro _ ⟨p,hp,rfl⟩; exact Ged.chart_mem ⟨hσ,hp.2.1⟩
  obtain ⟨c,hc,hc'⟩ := Ged.exists_normalizer_lower
  have hB : ∃ B : ℝ, ∀ x p, p∈K → jointEll σ x p≤B := by
    by_cases h : Q.Nonempty
    · obtain ⟨q,hq,hmin⟩ := hQ.exists_isMinOn h (continuous_fst.comp continuous_snd).continuousOn
      have hqpos := (hdom hq).1
      refine ⟨-log (2*q.2.1*c),fun x p hp ↦ ?_⟩
      have hqp : Ged.chart (p.1,σ,p.2)∈Q := mem_image_of_mem _ hp
      have hw : q.2.1≤(Ged.chart (p.1,σ,p.2)).2.1 := hmin hqp
      have hu := Ged.logDensity_le hc hc' (hdom hqp) x
      have hlog := log_le_log (show 0<2*c*q.2.1 by positivity)
        (mul_le_mul_of_nonneg_left hw (show 0≤2*c by positivity))
      rw [jointEll,ell,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hp.2.1)),
        show 2*q.2.1*c=2*c*q.2.1 by ring]
      exact hu.trans (neg_le_neg hlog)
    · exact ⟨0,fun x p hp ↦ (h ⟨_,mem_image_of_mem _ hp⟩).elim⟩
  obtain ⟨B,hB⟩ := hB
  apply compact_excludes_of_continuous sample hK Subset.rfl (by simp [K])
    (by simp [jointEll,ell]) (by simp [jointEll,ell])
    (fun p hp ↦ (ell_continuous p.1 σ p.2 hσ hp.2.1).measurable)
    (fun p hp ↦ integrable_uniform_continuous hwidth (ell_continuous p.1 σ p.2 hσ hp.2.1))
    (fun x ↦ (joint_continuousOn σ x hσ).mono (fun p hp ↦ ⟨mem_univ _,hp.2.1⟩)) ?_ ?_
  · intro z hz
    exact ⟨univ,fun _ ↦ B,isOpen_univ,mem_univ _,integrable_const _,
      ae_of_all _ fun x p hp ↦ hB x p hp.1⟩
  · intro p hp _
    exact population_strict (μ:=μ) (m:=p.1) hσ hp.2.1


/-- Clipping a trial center to the true interval can only improve its
likelihood, on data in that interval. -/
theorem clip_improves {n : ℕ} {μ σ v m : ℝ} (hσ : 0<σ) (hv : 0<v)
    (x : Fin n → ℝ) (hx : ∀ i,x i∈Icc (μ-sqrt 3*σ) (μ+sqrt 3*σ)) :
    UnivariateML.Ged.logLik v x (m,σ)≤
      UnivariateML.Ged.logLik v x (max (μ-sqrt 3*σ) (min m (μ+sqrt 3*σ)),σ) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have he := GedUniformHeldMoments.held_contrast hv hσ x m
  have he' := GedUniformHeldMoments.held_contrast hv hσ x (max (μ-ρ) (min m (μ+ρ)))
  have h : ∑ i : Fin n,(|x i-max (μ-ρ) (min m (μ+ρ))|/ρ)^v≤
      ∑ i : Fin n,(|x i-m|/ρ)^v := by
    apply Finset.sum_le_sum
    intro i hi
    apply rpow_le_rpow (by positivity) _ hv.le
    apply div_le_div_of_nonneg_right _ hρ.le
    obtain ⟨hl,hu⟩ := hx i
    change μ-ρ≤x i at hl
    change x i≤μ+ρ at hu
    by_cases hm : m<μ-ρ
    · rw [min_eq_left (by linarith : m≤μ+ρ),max_eq_left hm.le,
        abs_of_nonneg (by linarith : 0≤x i-(μ-ρ)),abs_of_nonneg (by linarith : 0≤x i-m)]
      linarith
    · by_cases hm' : μ+ρ<m
      · rw [min_eq_right hm'.le,max_eq_right (by linarith : μ-ρ≤μ+ρ),
          abs_of_nonpos (by linarith : x i-(μ+ρ)≤0),abs_of_nonpos (by linarith : x i-m≤0)]
        linarith
      · rw [min_eq_left (le_of_not_gt hm'),max_eq_right (le_of_not_gt hm)]
  have hh := mul_le_mul_of_nonneg_left h (exp_pos (-(v*GedUniformHeldMoments.widthLog v⁻¹))).le
  dsimp [ρ] at hh he'
  linarith

theorem competitive_finite_shape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ) (M : ℝ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ m : ℝ, ∃ v∈Icc (1:ℝ) M,
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,G,hG,hsep⟩ := compact_location_shape_exclusion hσ M sample
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  have hρ : 0<sqrt 3*σ := by positivity
  have hobs (i : ℕ) : ∀ᵐ w ∂P, sample.obs i w∈Ioo (μ-sqrt 3*σ) (μ+sqrt 3*σ) :=
    ((sample.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-sqrt 3*σ) (μ+sqrt 3*σ)))).mpr
      (Twopiece2HeldUniformPeel.uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨m,v,hv,hcomp⟩
  intro hwG
  let m' := max (μ-sqrt 3*σ) (min m (μ+sqrt 3*σ))
  have hm' : m'∈Icc (μ-sqrt 3*σ) (μ+sqrt 3*σ) :=
    ⟨le_max_left _ _,max_le (by linarith) (min_le_right _ _)⟩
  have hclip := clip_improves (μ:=μ) hσ (zero_lt_one.trans_le hv.1) (fun i : Fin n ↦ sample.obs i w)
    (fun i ↦ ⟨(hw i).1.le,(hw i).2.le⟩) (m:=m)
  have hcomp' : 0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m',σ)+
      (n:ℝ)*log (2*(sqrt 3*σ)) := by linarith
  have h := hsep n w hwG (m',v) ⟨hm',hv⟩
  unfold meanGap empiricalMean at h
  simp only [jointEll,ell,ite_true,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv.1)),
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul] at h
  have he : (∑ i ∈ Finset.range n,Ged.reportedLogDensity (sample.obs i w) (m',σ,v))=
      UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m',σ) := by
    rw [← Fin.sum_univ_eq_sum_range]
    exact Ged.reported_finLogLikelihood_eq ⟨hσ,hv.1⟩ _
  rw [he] at h
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hh := mul_nonneg (inv_nonneg.mpr hn'.le) hcomp'
  rw [← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at h
  rw [mul_add,← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at hh
  linarith

end Asymptotics.Twopiece2MovingUniformConfine
