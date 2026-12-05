module
public import Asymptotics.Families.GedUniformExperiment
public import Asymptotics.Confine.Basic
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2HeldUniformConfine
open Threshold

/-- The sentinel zero denotes the uniform trace in this held-moment
comparison. Actual fitted shapes are at least one. -/
noncomputable def ell (μ σ x v : ℝ) :=
  if v=0 then -log (2*(sqrt 3*σ)) else Ged.reportedLogDensity x (μ,σ,v)

theorem ell_continuousOn (μ σ x : ℝ) (hσ : 0<σ) :
    ContinuousOn (ell μ σ x) (Ici 1) := by
  have h : Continuous (fun v : ℝ ↦ Ged.chart (μ,σ,v)) :=
    Ged.continuous_chart.comp (by fun_prop)
  apply ((Ged.continuousOn_logDensity_param x).comp h.continuousOn
    (fun v hv ↦ Ged.chart_mem (show (μ,σ,v)∈Ged.domain from ⟨hσ,hv⟩))).congr
  intro v hv
  exact ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv))

theorem ell_continuous (μ σ v : ℝ) (hσ : 0<σ) (hv : 1≤v) :
    Continuous (fun x ↦ ell μ σ x v) := by
  have he (x : ℝ) : ell μ σ x v=Ged.logDensity x (Ged.chart (μ,σ,v)) :=
    ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv))
  simp_rw [he]
  exact Ged.continuous_logDensity_obs (Ged.chart_mem (show (μ,σ,v)∈Ged.domain from ⟨hσ,hv⟩))

theorem integrable_uniform_continuous {a b : ℝ} (hab : a<b) {f : ℝ→ℝ} (hf : Continuous f) :
    Integrable f (uniformLaw a b) := by
  unfold uniformLaw
  exact (hf.integrableOn_Icc.mono_set Ioo_subset_Icc_self).smul_measure (by simp [hab])

/-- At uniform truth, any positive finite shape has a strict
population likelihood gap: its normalized density leaks outside the
fixed interval. No Gamma inequality comparing shape scores is needed. -/
theorem population_strict {μ σ v : ℝ} (hσ : 0<σ) (hv : 1≤v) :
    (∫ x,ell μ σ x v ∂uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))<
      ∫ x,ell μ σ x 0 ∂uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  let S := Ioo (μ-ρ) (μ+ρ)
  have hwidth : μ-ρ<μ+ρ := by linarith
  let ν := uniformLaw (μ-ρ) (μ+ρ)
  let _ : IsProbabilityMeasure ν := uniformLaw_probability hwidth
  let p := Ged.chart (μ,σ,v)
  have hp : p∈Ged.domain := Ged.chart_mem (show (μ,σ,v)∈Ged.domain from ⟨hσ,hv⟩)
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
  have hi : Integrable (fun x ↦ ell μ σ x v) ν :=
    integrable_uniform_continuous hwidth (ell_continuous μ σ v hσ hv)
  have hfi : Integrable (fun x ↦ 2*ρ*f x) ν := integrable_uniform_continuous hwidth (hF.const_mul _)
  have hlog (x : ℝ) : ell μ σ x v+log (2*ρ)≤2*ρ*f x-1 := by
    have h := log_le_sub_one_of_pos (show 0<2*ρ*f x from mul_pos (by positivity) (exp_pos _))
    rw [log_mul (by positivity : (2*ρ:ℝ)≠0) (show f x≠0 from (exp_pos _).ne'),show log (f x)=Ged.logDensity x p from log_exp _] at h
    rw [ell,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv))]
    exact (le_of_eq (add_comm _ _)).trans h
  have hm := integral_mono (hi.add (integrable_const _)) (hfi.sub (integrable_const _)) hlog
  change (∫ x,ell μ σ x v+log (2*ρ) ∂ν)≤∫ x,2*ρ*f x-1 ∂ν at hm
  rw [integral_add hi (integrable_const _),integral_sub hfi (integrable_const _)] at hm
  simp only [integral_const,probReal_univ,one_smul] at hm
  have hres : (∫ x,ell μ σ x v ∂ν)< -log (2*ρ) := by linarith
  simpa [ell,ρ,ν] using hres

/-- Exclusion of every fixed finite shape range. The envelope is the
compact minimum and maximum of the natural width and Gamma normalizer. -/
theorem finite_shape_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ) (M : ℝ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ δ>0, Excludes P (meanGap sample (ell μ σ) 0) (Icc 1 M) δ := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  let K := Icc (1:ℝ) M
  have hK : IsCompact K := isCompact_Icc
  have hmap : Continuous (fun v : ℝ ↦ Ged.chart (μ,σ,v)) :=
    Ged.continuous_chart.comp (by fun_prop)
  let Q := (fun v : ℝ ↦ Ged.chart (μ,σ,v)) '' K
  have hQ : IsCompact Q := hK.image hmap
  have hdom : Q⊆Ged.domain := by rintro _ ⟨v,hv,rfl⟩; exact Ged.chart_mem ⟨hσ,hv.1⟩
  obtain ⟨c,hc,hc'⟩ := Ged.exists_normalizer_lower
  have hB : ∃ B : ℝ, ∀ x v, v∈K → ell μ σ x v≤B := by
    by_cases h : Q.Nonempty
    · obtain ⟨q,hq,hmin⟩ := hQ.exists_isMinOn h (continuous_fst.comp continuous_snd).continuousOn
      have hqpos := (hdom hq).1
      refine ⟨-log (2*q.2.1*c),fun x v hv ↦ ?_⟩
      have hqv : Ged.chart (μ,σ,v)∈Q := mem_image_of_mem _ hv
      have hw : q.2.1≤(Ged.chart (μ,σ,v)).2.1 := hmin hqv
      rw [ell,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv.1))]
      have hu := Ged.logDensity_le hc hc' (hdom hqv) x
      have hlog := log_le_log (show 0<2*c*q.2.1 by positivity)
        (mul_le_mul_of_nonneg_left hw (show 0≤2*c by positivity))
      rw [show 2*q.2.1*c=2*c*q.2.1 by ring]
      exact hu.trans (neg_le_neg hlog)
    · refine ⟨0,fun x v hv ↦ ?_⟩
      exact (h ⟨_,mem_image_of_mem _ hv⟩).elim
  obtain ⟨B,hB⟩ := hB
  apply compact_excludes_of_continuous sample hK (Subset.rfl) (by simp [K])
    (by simp [ell]) (by simp [ell])
    (fun v hv ↦ (ell_continuous μ σ v hσ hv.1).measurable)
    (fun v hv ↦ integrable_uniform_continuous hwidth (ell_continuous μ σ v hσ hv.1))
    (fun x ↦ (ell_continuousOn μ σ x hσ).mono (fun v hv ↦ hv.1)) ?_ ?_
  · intro z hz
    exact ⟨univ,fun _ ↦ B,isOpen_univ,mem_univ _,integrable_const _,
      ae_of_all _ fun x v hv ↦ hB x v hv.1⟩
  · intro v hv _
    exact population_strict hσ hv.1


/-- Competitive finite sample fits escape every bounded shape set
under the held-mean/SD uniform truth. -/
theorem competitive_finite_shape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ) (M : ℝ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v∈Icc (1:ℝ) M,
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,G,hG,hsep⟩ := finite_shape_exclusion hσ M sample
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  rintro w ⟨v,hv,hcomp⟩
  intro hw
  have h := hsep n w hw v hv
  unfold meanGap empiricalMean at h
  simp only [ell,ite_true,ite_eq_right (ne_of_gt (zero_lt_one.trans_le hv.1)),
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul] at h
  have he : (∑ i ∈ Finset.range n,Ged.reportedLogDensity (sample.obs i w) (μ,σ,v))=
      UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ) := by
    rw [← Fin.sum_univ_eq_sum_range]
    exact Ged.reported_finLogLikelihood_eq ⟨hσ,hv.1⟩ _
  rw [he] at h
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hh := mul_nonneg (inv_nonneg.mpr hn'.le) hcomp
  rw [← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at h
  rw [mul_add,← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at hh
  linarith

end Asymptotics.Twopiece2HeldUniformConfine
