module

public import Asymptotics.Families.NIGFaceSeparation
import all Asymptotics.Families.NIGQuasiUnimodal
public import Asymptotics.Confine.Blocks
public import Asymptotics.Families.CauchyLocScale
import all Asymptotics.Families.CauchyLocScale
public import Mathlib.Probability.Distributions.Cauchy
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGDistinctEscape
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse

namespace Asymptotics.NIGBoundaryConfinement

/-- Strict Kullback-type envelope for a positive continuous boundary truth.
The truth need not be represented by finite NIG parameters. -/
theorem subprobability_log_floor {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0<d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ x,0≤f x)
    (hm : (∫⁻ x,ENNReal.ofReal (f x))≤1) (hne : f≠d) :
    ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) ∧
      (∀ x,f x≤exp (g x)) ∧
      (∫ x,g x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<∫ x,log (d x) ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)) := by
  letI : IsProbabilityMeasure (volume.withDensity fun x ↦ ENNReal.ofReal (d x)) :=
    ⟨by rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,hdm]⟩
  have hdi := density_integrable_of_mass hd (fun x ↦ (hdp x).le) hdm.le
  have hfi := density_integrable_of_mass hf hn hm
  have hd1 : (∫ x,d x)=1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hdi (ae_of_all _ fun x ↦ (hdp x).le)
    rw [hdm] at h
    exact ENNReal.ofReal_eq_one.mp h
  have hf1 : (∫ x,f x)≤1 := by
    have h := ofReal_integral_eq_lintegral_ofReal hfi (ae_of_all _ hn)
    rw [← h] at hm
    exact (ENNReal.ofReal_le_ofReal_iff (by norm_num : 0≤(1:ℝ))).mp (by simpa using hm)
  let r (x : ℝ) := √(f x/d x)
  have hr : Continuous r := (hf.div hd fun x ↦ (hdp x).ne').sqrt
  have hrn (x : ℝ) : 0≤r x := sqrt_nonneg _
  have he (x : ℝ) : d x*r x^2=f x := by
    dsimp [r]
    rw [sq_sqrt (div_nonneg (hn x) (hdp x).le)]
    field_simp [(hdp x).ne']
  have hb (x : ℝ) : d x*r x≤(d x+f x)/2 := by
    nlinarith [mul_nonneg (hdp x).le (sq_nonneg (r x-1)),he x]
  have hwi : Integrable (fun x ↦ d x*r x) := by
    apply ((hdi.add hfi).div_const 2).mono' (hd.mul hr).measurable.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖d x*r x‖≤(d x+f x)/2
      rw [Real.norm_of_nonneg (mul_nonneg (hdp x).le (hrn x))]
      exact hb x
  have hri : Integrable r ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) := by
    rw [integrable_withDensity_iff_integrable_smul' hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa only [ENNReal.toReal_ofReal (hdp _).le,smul_eq_mul] using hwi
  let F (x : ℝ) := d x*(r x-1)^2
  have hF : Continuous F := hd.mul ((hr.sub continuous_const).pow 2)
  have hFn (x : ℝ) : 0≤F x := mul_nonneg (hdp x).le (sq_nonneg _)
  have hFe (x : ℝ) : F x=d x+f x-2*(d x*r x) := by
    dsimp [F]; nlinarith [he x]
  have hFi : Integrable F := ((hdi.add hfi).sub (hwi.const_mul 2)).congr
    (ae_of_all _ fun x ↦ (hFe x).symm)
  obtain ⟨y,hy⟩ : ∃ y,r y≠1 := by
    by_contra! h
    apply hne
    funext y
    have hh := he y
    rw [h y,one_pow,mul_one] at hh
    exact hh.symm
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF hFi hFn
    (x:=y) (mul_pos (hdp y) (sq_pos_of_ne_zero (sub_ne_zero.mpr hy))).ne'
  have hri_eq : (∫ x,r x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))=∫ x,d x*r x := by
    rw [integral_withDensity_eq_integral_toReal_smul hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by
      change (ENNReal.ofReal (d x)).toReal • r x = d x*r x
      rw [ENNReal.toReal_ofReal (hdp x).le,smul_eq_mul]
  simp_rw [hFe] at hpos
  change 0 < ∫ x, (d+f) x-2*(d x*r x) at hpos
  rw [integral_sub (hdi.add hfi) (hwi.const_mul 2),integral_add' hdi hfi,
    integral_const_mul,hd1,← hri_eq] at hpos
  have hr1 : (∫ x,r x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<1 := by linarith
  let g (x : ℝ) := log (d x)+2*r x-2
  have hg : Integrable g ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) := (hli.add (hri.const_mul 2)).sub (integrable_const _)
  refine ⟨g,(Real.measurable_log.comp hd.measurable |>.add (hr.measurable.const_mul 2)).sub measurable_const,
    hg,fun x ↦ ?_,?_⟩
  · by_cases hx : f x=0
    · rw [hx]; exact exp_nonneg _
    have hfp : 0<f x := lt_of_le_of_ne (hn x) (Ne.symm hx)
    have hrp : 0<r x := sqrt_pos.mpr (div_pos hfp (hdp x))
    have H := log_le_sub_one_of_pos hrp
    have hh := congrArg log (he x)
    rw [log_mul (hdp x).ne' (pow_ne_zero _ hrp.ne'),log_pow] at hh
    rw [← exp_log hfp]
    apply exp_le_exp.mpr
    dsimp [g]
    norm_num at hh
    linarith only [H,hh]
  · have hli' : Integrable (fun x ↦ log (d x)) ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) := hli
    change (∫ x, ((fun x ↦ log (d x)) + (fun x ↦ 2*r x)) x-2 ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<∫ x,log (d x) ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x))
    rw [integral_sub (hli'.add (hri.const_mul 2)) (integrable_const _),
      integral_add' hli' (hri.const_mul 2),integral_const_mul,integral_const]
    simp only [probReal_univ,one_smul]
    linarith


/-- An arbitrary compactified NIG trace either kills every distinct
block locally, or has an upper density identified by rational evaluation. -/
theorem competitor_upper_trace {z : TraceSpace} :
    ∃ f : ℝ→ℝ, Continuous f ∧ (∀ y,0≤f y) ∧
      (∫⁻ y,ENNReal.ofReal (f y))≤1 ∧ (f = (fun _ ↦ 0) ∨ ∀ r : ℚ, z.2 r=(f r : EReal)) ∧
      ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
        ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
          ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε := by
  classical
  by_cases h : ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
      ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
        ∀ p∈feasible, traceEmbed p∈U → joint x p≤ε
  · refine ⟨fun _ ↦ 0,continuous_const,fun _ ↦ le_rfl,by simp,Or.inl rfl,?_⟩
    intro x hx ε he
    simpa using h x hx ε he
  push Not at h
  obtain ⟨x,hx,ε,he,hbad⟩ := h
  obtain ⟨u,hu,hl⟩ := bad_trace_sequence (B:={p | p∈feasible ∧ ε<joint x p})
    (z:=z) (fun U hU hzU ↦ by
      obtain ⟨p,hp,hpu,hbad⟩ := hbad U hU hzU
      exact ⟨p,⟨hp,hbad⟩,hpu⟩)
  by_cases hpar : ∃ p∈feasible, parameterTrace p=z.1
  · obtain ⟨p,hp,hzpar⟩ := hpar
    have hlim := trace_parameter_tendsto hzpar hl
    have hpoint (y : ℝ) : Tendsto (fun n ↦ observationDensity (u n) y) atTop
        (𝓝 (observationDensity p y)) := (density_continuousOn_param y p hp).tendsto.comp
      (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall fun n ↦ (hu n).1⟩)
    have hr (r : ℚ) : z.2 r=(observationDensity p r : EReal) :=
      tendsto_nhds_unique (((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp hl)
        (EReal.tendsto_coe.mpr (hpoint r))
    obtain ⟨hn,hm⟩ := trace_subprobability (fun n ↦ (hu n).1) hpoint
    refine ⟨_,observationDensity_continuous hp,hn,hm,Or.inr hr,?_⟩
    intro y hy η hη
    by_contra! hb
    obtain ⟨v,hv,hvlim⟩ := bad_trace_sequence
      (B:={q | q∈feasible ∧ (∏ i,observationDensity p (y i))+η<joint y q})
      (z:=z) (fun U hU hzU ↦ by
        obtain ⟨q,hq,hqu,hbad⟩ := hb U hU hzU
        exact ⟨q,⟨hq,hbad⟩,hqu⟩)
    have hvp := trace_parameter_tendsto hzpar hvlim
    have hprod : Tendsto (fun n ↦ joint y (v n)) atTop
        (𝓝 (∏ i,observationDensity p (y i))) := by
      simp only [joint_eq_prod]
      exact (continuousOn_finsetProd _ (fun i _ ↦ density_continuousOn_param (y i)) p hp).tendsto.comp
        (tendsto_nhdsWithin_iff.mpr ⟨hvp,Eventually.of_forall fun n ↦ (hv n).1⟩)
    obtain ⟨n,hn⟩ := (hprod.eventually_lt_const (lt_add_of_pos_right _ hη)).exists
    exact (not_lt_of_ge (hv n).2.le) hn
  · have hi : x 0≠x 1 := fun e ↦ (by decide : (0:Fin 4)≠1) (hx e)
    obtain ⟨i,j,hij⟩ : ∃ i j : Fin 4,x i<x j := by
      rcases lt_or_gt_of_ne hi with h|h
      · exact ⟨0,1,h⟩
      · exact ⟨1,0,h⟩
    obtain ⟨φ,hφ,L,hLp,hlim,f,hf,hpoint,hprod⟩ := continuous_law_trace hx hij he
      (Eventually.of_forall fun n ↦ (hu n).1)
      (Eventually.of_forall fun n ↦ (hu n).2.le) (trace_escape hpar hl)
    obtain ⟨hn,hm⟩ := trace_subprobability (fun n ↦ (hu (φ n)).1) hpoint
    have hr (r : ℚ) : z.2 r=(f r : EReal) :=
      tendsto_nhds_unique (((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp
        (hl.comp hφ.tendsto_atTop)) (EReal.tendsto_coe.mpr (hpoint r))
    exact ⟨f,hf,hn,hm,Or.inr hr,fun x hx ε he ↦ boundary_block_upper hpar hf hn hr x hx he⟩


theorem ae_distinct_block {d : ℝ→ℝ} (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ (volume.withDensity fun x ↦ ENNReal.ofReal (d x))), Function.Injective x := by
  let ν := (volume.withDensity fun x ↦ ENNReal.ofReal (d x))
  letI : IsProbabilityMeasure ν := ⟨by dsimp [ν]; rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,hdm]⟩
  have hsingle (y : ℝ) : ν {y}=0 := by unfold ν; exact measure_singleton _
  have hpair : ∀ᵐ z ∂ν.prod ν, z.1≠z.2 := by
    apply (Measure.ae_prod_iff_ae_ae ((measurableSet_eq_fun measurable_fst measurable_snd).compl)).mpr
    exact ae_of_all _ fun y ↦ by
      rw [ae_iff]
      change ν {z | ¬ y≠z}=0
      rw [show {z | ¬ y≠z}={y} from by ext z; simp [eq_comm]]
      exact hsingle y
  have hne (i j : Fin 4) : ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), i≠j → x i≠x j := by
    by_cases hij : i=j
    · exact ae_of_all _ fun _ h ↦ (h hij).elim
    · filter_upwards [(pair_map hij).quasiMeasurePreserving.ae hpair] with x hx _
      exact hx
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hne i)] with x hx
  exact fun i j he ↦ by by_contra hij; exact hx i j hij he

theorem block_sum_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] {g : ℝ→ℝ}
    (hg : Integrable g (ν)) :
    Integrable (fun x : Fin 4→ℝ ↦ ∑ i,g (x i)) (Measure.pi fun _ : Fin 4 ↦ ν) := by
  exact integrable_finsetSum _ fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 4 ↦ ν) i).integrable_comp_of_integrable hg

theorem block_sum_integral {ν : Measure ℝ} [IsProbabilityMeasure ν] {g : ℝ→ℝ}
    (hg : Integrable g (ν)) :
    (∫ x : Fin 4→ℝ, ∑ i,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ ν))=
      4*(∫ x,g x ∂ν) := by
  rw [integral_finsetSum _ (f := fun i (x : Fin 4→ℝ) ↦ g (x i)) (fun i _ ↦
    (measurePreserving_eval (fun _ : Fin 4 ↦ ν) i).integrable_comp_of_integrable hg)]
  have he (i : Fin 4) : (∫ x : Fin 4→ℝ,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ ν))=
      ∫ x,g x ∂ν := by
    let h := measurePreserving_eval (fun _ : Fin 4 ↦ ν) i
    have hh := integral_map (μ:=Measure.pi fun _ : Fin 4 ↦ ν)
      (φ:=Function.eval i) (f:=g) h.measurable.aemeasurable (by rw [h.map_eq]; exact hg.aestronglyMeasurable)
    rw [h.map_eq] at hh
    exact hh.symm
  simp only [he,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Nat.cast_ofNat]


/-- A compactified competitor whose rational densities disagree with a
positive, bounded probability truth has an integrable four-block
envelope with strictly smaller expected log likelihood. -/
theorem boundary_block_separation {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0<d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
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
  obtain ⟨f,hf,hn,hm,hmatch,htrace⟩ := competitor_upper_trace (z:=z)
  have hne : f≠d := by
    rcases hmatch with hzero|hr
    · intro he
      have h := congrFun (hzero.symm.trans he) 0
      exact (hdp 0).ne' h.symm
    · intro he
      obtain ⟨r,hr'⟩ := hz
      exact hr' (he ▸ hr r)
  obtain ⟨g,hgm,hgi,hg,hgap⟩ := subprobability_log_floor hd hdp hdm hli hf hn hm hne
  let G (x : Fin 4→ℝ) := ∑ i,g (x i)
  obtain ⟨upper,hum,hui,hub⟩ := integrable_block_envelope hd.measurable
    (fun x ↦ (hdp x).le) hK (ν:=ν) rfl
  have hGm : Measurable G := Finset.measurable_fun_sum _ fun i _ ↦ hgm.comp (measurable_pi_apply i)
  have hGi : Integrable G (Measure.pi fun _ : Fin 4 ↦ ν) := block_sum_integrable hgi
  have hGap : (∫ x,G x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) < 4*(∫ x,log (d x) ∂ν) := by
    rw [show (∫ x,G x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) = 4*(∫ x,g x ∂ν) from block_sum_integral hgi]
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
        filter_upwards [ae_distinct_block hdm] with x hx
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

/-- Likelihood with a boundary reference point adjoined. -/
noncomputable def boundaryLog (d : ℝ → ℝ) (x : ℝ) : Option Param → ℝ
  | none => log (d x)
  | some p => nigLog x p

/-- Uniform positive-margin exclusion of compact sets of NIG traces
whose rational evaluations distinguish them from a positive bounded truth.
The truth itself is adjoined, so it need not be a finite parameter. -/
theorem compact_boundary_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {d : ℝ → ℝ}
    (hd : Continuous d) (hdp : ∀ x,0<d x)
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
  have h (z : A) := boundary_block_separation hd hdp hdm hK hli (hsep z z.prop)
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

/-- The Cauchy density from the existence library is the same law as
the regular location-scale Cauchy family. -/
theorem cauchy_density_eq {p : CauchyLocScale.Parameter} (hp : p∈CauchyLocScale.domain)
    (x : ℝ) :
    UnivariateML.NIGFaces.cauchyDensity (p 1) (x-p 0) =
      cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x := by
  have hs : 0<p 1 := hp
  rw [cauchyPDFReal_def, Real.coe_toNNReal _ hs.le]
  unfold UnivariateML.NIGFaces.cauchyDensity
  rw [add_comm ((p 1)^2),div_eq_mul_inv,mul_inv_rev]
  ring

theorem cauchy_boundary_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {p : CauchyLocScale.Parameter} (hp : p∈CauchyLocScale.domain)
    (sample : IIDSample P (CauchyLocScale.law p))
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠
      (UnivariateML.NIGFaces.cauchyDensity (p 1) (r-p 0) : EReal)) :
    ∃ δ>0, Excludes P
      (meanGap sample (boundaryLog (fun x ↦
        UnivariateML.NIGFaces.cauchyDensity (p 1) (x-p 0))) none)
      {q : Option Param | ∃ u∈feasible, q=some u ∧ traceEmbed u∈A} δ := by
  let d (x : ℝ) := UnivariateML.NIGFaces.cauchyDensity (p 1) (x-p 0)
  have hs : 0<p 1 := hp
  have hs' : Real.toNNReal (p 1) ≠ 0 := ne_of_gt (Real.toNNReal_pos.mpr hs)
  have hLaw : CauchyLocScale.law p=volume.withDensity (fun x ↦ ENNReal.ofReal (d x)) := by
    rw [CauchyLocScale.law,cauchyMeasure_of_scale_ne_zero _ hs']
    congr 1
    funext x
    rw [cauchyPDF_def]
    exact congrArg ENNReal.ofReal (cauchy_density_eq hp x).symm
  have hd : Continuous d := by
    unfold d UnivariateML.NIGFaces.cauchyDensity
    exact continuous_const.div (by fun_prop) (fun x ↦ by positivity)
  have hdp (x : ℝ) : 0<d x := by unfold d UnivariateML.NIGFaces.cauchyDensity; positivity
  have hdm : (∫⁻ x,ENNReal.ofReal (d x))=1 := by
    simpa only [d,cauchy_density_eq hp,← cauchyPDF_def] using
      lintegral_cauchyPDF_eq_one (p 0) hs'
  have hK (x : ℝ) : d x≤1/(π*p 1) := by
    unfold d UnivariateML.NIGFaces.cauchyDensity
    apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    nlinarith only [mul_nonneg pi_pos.le (sq_nonneg (x-p 0))]
  have hi : Integrable (fun x ↦ log (d x)) (CauchyLocScale.law p) := by
    apply (CauchyLocScale.integrable_logDensity_truth hp).congr
    filter_upwards with x
    rw [CauchyLocScale.logDensity_eq_log_pdf hp]
    dsimp [d]
    rw [cauchy_density_eq hp]
  rw [hLaw] at hi
  -- transport the sample through the equality of observation laws
  have H := compact_boundary_exclusion hd hdp hdm hK hi (hLaw ▸ sample) hA hsep
  have hobs : (hLaw ▸ sample : IIDSample P (volume.withDensity fun x ↦ ENNReal.ofReal (d x))).obs = sample.obs := by
    generalize CauchyLocScale.law p = ν at sample hLaw
    cases hLaw
    rfl
  obtain ⟨δ,hδ,G,hG,hbound⟩ := H
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n ω hw q hq
  have h := hbound n ω hw q hq
  simpa only [meanGap,empiricalMean,sampleLogLikelihood,hobs] using h

#print axioms cauchy_density_eq
#print axioms cauchy_boundary_exclusion
#print axioms compact_boundary_exclusion
#print axioms boundary_block_separation
#print axioms competitor_upper_trace
#print axioms subprobability_log_floor
end Asymptotics.NIGBoundaryConfinement
end
