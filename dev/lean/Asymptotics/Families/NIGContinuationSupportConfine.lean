module

public import Asymptotics.Families.NIGBoundaryConfinement
import all Asymptotics.Families.NIGQuasiUnimodal
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGDistinctEscape Asymptotics.NIGBoundaryConfinement
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse
namespace Asymptotics.NIGContinuationSupportConfine

theorem support_log_floor {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0≤d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ x,0≤f x)
    (hm : (∫⁻ x,ENNReal.ofReal (f x))≤1) (hne : f≠d) :
    ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) ∧
      (∀ x,f x≤exp (g x)) ∧
      (∫ x,g x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<∫ x,log (d x) ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)) := by
  letI : IsProbabilityMeasure (volume.withDensity fun x ↦ ENNReal.ofReal (d x)) :=
    ⟨by rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,hdm]⟩
  have hdi := density_integrable_of_mass hd hdp hdm.le
  have hfi := density_integrable_of_mass hf hn hm
  have hd1 : (∫ x,d x)=1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hdi (ae_of_all _ fun x ↦ hdp x)
    rw [hdm] at h
    exact ENNReal.ofReal_eq_one.mp h
  have hf1 : (∫ x,f x)≤1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hfi (ae_of_all _ hn)
    rw [← h] at hm
    exact (ENNReal.ofReal_le_ofReal_iff (by norm_num : 0≤(1:ℝ))).mp (by simpa using hm)
  let r (x : ℝ) := √(f x/d x)
  have hr : Measurable r := (hf.measurable.div hd.measurable).sqrt
  have hrn (x : ℝ) : 0≤r x := sqrt_nonneg _
  have he (x : ℝ) (hx : 0<d x) : d x*r x^2=f x := by
    dsimp [r]
    rw [sq_sqrt (div_nonneg (hn x) hx.le)]
    field_simp [hx.ne']
  have hcross (x : ℝ) : d x*r x=sqrt (d x)*sqrt (f x) := by
    rcases eq_or_lt_of_le (hdp x) with hx|hx
    · simp [←hx,r]
    · apply (sq_eq_sq₀ (by positivity [hdp x,hrn x]) (by positivity)).mp
      rw [mul_pow,mul_pow,sq_sqrt (hdp x),sq_sqrt (hn x)]
      nlinarith only [congrArg (fun u : ℝ ↦ d x*u) (he x hx)]
  have hb (x : ℝ) : d x*r x≤(d x+f x)/2 := by
    rw [hcross]
    nlinarith only [sq_nonneg (sqrt (d x)-sqrt (f x)),sq_sqrt (hdp x),sq_sqrt (hn x)]
  have hwi : Integrable (fun x ↦ d x*r x) := by
    apply ((hdi.add hfi).div_const 2).mono' (hd.measurable.mul hr).aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖d x*r x‖≤(d x+f x)/2
      rw [Real.norm_of_nonneg (mul_nonneg (hdp x) (hrn x))]
      exact hb x
  have hri : Integrable r ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) := by
    rw [integrable_withDensity_iff_integrable_smul' hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa only [ENNReal.toReal_ofReal (hdp _),smul_eq_mul] using hwi
  let F (x : ℝ) := (sqrt (d x)-sqrt (f x))^2
  have hF : Continuous F := (hd.sqrt.sub hf.sqrt).pow 2
  have hFn (x : ℝ) : 0≤F x := sq_nonneg _
  have hFe (x : ℝ) : F x=d x+f x-2*(d x*r x) := by
    rw [hcross]
    dsimp [F]
    nlinarith only [sq_sqrt (hdp x),sq_sqrt (hn x)]
  have hFi : Integrable F := ((hdi.add hfi).sub (hwi.const_mul 2)).congr
    (ae_of_all _ fun x ↦ (hFe x).symm)
  obtain ⟨y,hy⟩ : ∃ y,sqrt (d y)≠sqrt (f y) := by
    by_contra! h
    apply hne
    funext y
    rw [←sq_sqrt (hn y),←sq_sqrt (hdp y),h y]
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF hFi hFn
    (x:=y) (sq_pos_of_ne_zero (sub_ne_zero.mpr hy)).ne'
  have hri_eq : (∫ x,r x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))=∫ x,d x*r x := by
    rw [integral_withDensity_eq_integral_toReal_smul hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by
      change (ENNReal.ofReal (d x)).toReal • r x = d x*r x
      rw [ENNReal.toReal_ofReal (hdp x),smul_eq_mul]
  simp_rw [hFe] at hpos
  change 0 < ∫ x, (d+f) x-2*(d x*r x) at hpos
  rw [integral_sub (hdi.add hfi) (hwi.const_mul 2),integral_add' hdi hfi,
    integral_const_mul,hd1,← hri_eq] at hpos
  have hr1 : (∫ x,r x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<1 := by linarith
  let g₀ (x : ℝ) := log (d x)+2*r x-2
  let g (x : ℝ) := if 0<d x then g₀ x else log (max 1 (f x))
  have hp : ∀ᵐ x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)),0<d x := by
    rw [ae_withDensity_iff hd.measurable.ennreal_ofReal]
    exact ae_of_all _ fun x hx ↦ lt_of_le_of_ne (hdp x) (by
      intro he
      apply hx
      rw [←he,ENNReal.ofReal_zero])
  have hgg : g₀ =ᵐ[(volume.withDensity fun x ↦ ENNReal.ofReal (d x))] g := by
    filter_upwards [hp] with x hx
    simp [g,hx]
  have hgi : Integrable g₀ (volume.withDensity fun x ↦ ENNReal.ofReal (d x)) :=
    (hli.add (hri.const_mul 2)).sub (integrable_const _)
  have hgm : Measurable g := Measurable.ite (measurableSet_lt measurable_const hd.measurable)
    ((Real.measurable_log.comp hd.measurable |>.add (hr.const_mul 2)).sub measurable_const)
    (Real.measurable_log.comp (measurable_const.max hf.measurable))
  refine ⟨g,hgm,hgi.congr hgg,fun x ↦ ?_,?_⟩
  · by_cases hx : 0<d x
    · rw [show g x=g₀ x by simp [g,hx]]
      by_cases hf0 : f x=0
      · rw [hf0]; exact exp_nonneg _
      have hfp : 0<f x := lt_of_le_of_ne (hn x) (Ne.symm hf0)
      have hrp : 0<r x := sqrt_pos.mpr (div_pos hfp hx)
      have H := log_le_sub_one_of_pos hrp
      have hh := congrArg log (he x hx)
      rw [log_mul hx.ne' (pow_ne_zero _ hrp.ne'),log_pow] at hh
      rw [←exp_log hfp]
      apply exp_le_exp.mpr
      dsimp [g₀]
      norm_num at hh
      linarith only [H,hh]
    · rw [show g x=log (max 1 (f x)) by simp [g,hx],exp_log (by positivity)]
      exact le_max_right _ _
  · rw [←integral_congr_ae hgg]
    change (∫ x, ((fun x ↦ log (d x)) + (fun x ↦ 2*r x)) x-2
      ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<_
    rw [integral_sub (hli.add (hri.const_mul 2)) (integrable_const _),
      integral_add' hli (hri.const_mul 2),integral_const_mul,integral_const]
    simp only [probReal_univ,one_smul]
    linarith

theorem support_block_separation {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0≤d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    {K : ℝ} (hK : ∀ x,d x≤K)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {z : TraceSpace} (hz : ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    let ν := volume.withDensity fun x ↦ ENNReal.ofReal (d x)
    ∃ (U : Set TraceSpace) (g : (Fin 4 → ℝ) → ℝ), IsOpen U ∧ z∈U ∧
      Measurable g ∧ Integrable g (Measure.pi fun _ : Fin 4 ↦ ν) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), ∀ p ∈ feasible,
        traceEmbed p∈U → finLogLikelihood nigLog x p ≤ g x) ∧
      (∫ x,g x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) < 4*(∫ x,log (d x) ∂ν) := by
  let ν := volume.withDensity fun x ↦ ENNReal.ofReal (d x)
  letI : IsProbabilityMeasure ν := ⟨by dsimp [ν]; rw [withDensity_apply _ MeasurableSet.univ,
      Measure.restrict_univ,hdm]⟩
  obtain ⟨f,hf,hn,hm,hmatch,htrace⟩ := NIGBoundaryConfinement.competitor_upper_trace (z:=z)
  have hne : f≠d := by
    rcases hmatch with hzero|hr
    · intro he
      have hz : d = (fun _ ↦ 0) := he.symm.trans hzero
      rw [hz] at hdm
      simp at hdm
    · intro he
      obtain ⟨r,hr'⟩ := hz
      exact hr' (he ▸ hr r)
  obtain ⟨g,hgm,hgi,hg,hgap⟩ := support_log_floor hd hdp hdm hli hf hn hm hne
  let G (x : Fin 4→ℝ) := ∑ i,g (x i)
  obtain ⟨upper,hum,hui,hub⟩ := integrable_block_envelope hd.measurable
    hdp hK (ν:=ν) rfl
  have hGm : Measurable G := Finset.measurable_fun_sum _ fun i _ ↦ hgm.comp (measurable_pi_apply i)
  have hGi : Integrable G (Measure.pi fun _ : Fin 4 ↦ ν) := NIGBoundaryConfinement.block_sum_integrable hgi
  have hGap : (∫ x,G x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) < 4*(∫ x,log (d x) ∂ν) := by
    rw [show (∫ x,G x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) = 4*(∫ x,g x ∂ν) from NIGBoundaryConfinement.block_sum_integral hgi]
    exact mul_lt_mul_of_pos_left hgap (by norm_num)
  have hlm (q : Param) (hq : q∈feasible) : Measurable (fun x ↦ nigLog x q) :=
    Real.measurable_log.comp (observationDensity_measurable q hq)
  obtain ⟨U,hU,ho,hzU,hUm,hUi,hUb,hUg⟩ :=
    exists_integrable_neighborhood_envelope (floor:=G) (upper:=upper) (z:=z)
      (embed:=traceEmbed) (domain:=feasible)
      (L:=fun x p ↦ finLogLikelihood nigLog x p)
      (fun q hq ↦ Finset.measurable_fun_sum _ fun i _ ↦ (hlm q hq).comp (measurable_pi_apply i))
      (fun x ↦ continuousOn_finsetSum _ fun i _ ↦ log_continuousOn_param (x i))
      hGm hGi hui hub (by
        filter_upwards [NIGBoundaryConfinement.ae_distinct_block hdm] with x hx
        intro ε he
        have hprod : (∏ i,f (x i))≤exp (G x) := by
          rw [show G x=∑ i,g (x i) from rfl,exp_sum]
          exact Finset.prod_le_prod₀ (fun i _ ↦ hn _) (fun i _ ↦ hg _)
        let δ := exp (G x+ε)-exp (G x)
        have hδ : 0<δ := sub_pos.mpr (exp_lt_exp.mpr (lt_add_of_pos_right _ he))
        obtain ⟨V,hV,hzV,hbound⟩ := htrace x hx δ hδ
        refine ⟨V,hV.mem_nhds hzV,fun q hq ↦ ?_⟩
        apply exp_le_exp.mp
        change exp (finLogLikelihood nigLog x q)≤exp (G x+ε)
        rw [show exp (finLogLikelihood nigLog x q)=joint x q from exp_block_log hq.1 x]
        have hh := hbound q hq.1 hq.2
        dsimp [δ] at hh
        linarith) hGap
  exact ⟨U,hU,ho,hzU,hUm,hUi,by
    filter_upwards [hUb] with x hx p hp hpU
    exact hx p ⟨hp,hpU⟩,hUg⟩

/-- Uniform positive-margin exclusion of compact sets of NIG traces
whose rational evaluations distinguish them from a positive bounded truth.
The truth itself is adjoined, so it need not be a finite parameter. -/
theorem support_compact_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {d : ℝ → ℝ}
    (hd : Continuous d) (hdp : ∀ x,0≤d x)
    (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    {K : ℝ} (hK : ∀ x,d x≤K)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    (sample : IIDSample P (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog d) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ := by
  classical
  have h (z : A) := support_block_separation hd hdp hdm hK hli (hsep z z.prop)
  choose U g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  let S (z : A) : Set (Option Param) :=
    {q | ∃ p∈feasible, q=some p ∧ traceEmbed p∈U z}
  have hE (z : A) : ∃ δ>0, Excludes P (meanGap sample (boundaryLog d) none) (S z) δ := by
    apply excludes_of_block_envelope sample (k:=4) (by norm_num) (g:=g z)
      (show Measurable (fun x ↦ boundaryLog d x none) from Real.measurable_log.comp hd.measurable)
      hli (hm z) (hi z) ?_ (by exact hg z)
    filter_upwards [hb z] with x hx q hq
    obtain ⟨p,hp,rfl,hpU⟩ := hq
    exact hx p hp hpU
  obtain ⟨δ,hδ,he⟩ := excludes_finite (P:=P) F S (fun i _ ↦ hE i)
  refine ⟨δ,hδ,he.mono ?_ le_rfl⟩
  intro q hq
  obtain ⟨p,hp,rfl,hpA⟩ := hq
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hpA)
  obtain ⟨hiF,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hiF,⟨p,hp,rfl,hiU⟩⟩⟩


#print axioms support_log_floor
#print axioms support_block_separation
#print axioms support_compact_exclusion
end Asymptotics.NIGContinuationSupportConfine
end
