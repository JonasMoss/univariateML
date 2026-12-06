module

public import Asymptotics.Families.TrGamma
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

/-! # Exclusion of the lognormal collar of transformed gamma -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.TrGamma

noncomputable section

def meanY (p : Parameter) : ℝ := ∫ y : ℝ, y ∂law p

def varY (p : Parameter) : ℝ := ∫ y, (y-meanY p)^2 ∂law p

theorem power_integrable {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    Integrable (fun y : ℝ ↦ y^j) (law p) := by
  have h := expSet_interior hp (by simpa using hp.1 : 0 < p 0 + 0/p 1)
  exact integrable_pow_of_mem_interior_integrableExpSet h j

theorem centered_square_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ (y-meanY p)^2) (law p) := by
  let := law_isProbabilityMeasure hp
  have h := ((power_integrable hp 2).sub ((power_integrable hp 1).const_mul
    (2*meanY p))).add (integrable_const ((meanY p)^2))
  refine h.congr (ae_of_all _ fun y ↦ ?_)
  change y^2-2*meanY p*y^1+(meanY p)^2=(y-meanY p)^2
  ring

theorem law_volume_ac {p : Parameter} (hp : p ∈ domain) :
    (volume : Measure ℝ) ≪ law p := by
  rw [law_eq_withDensity hp]
  apply withDensity_absolutelyContinuous' ((measurable_logDensity p).exp.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'

theorem varY_pos {p : Parameter} (hp : p ∈ domain) : 0 < varY p := by
  let := law_isProbabilityMeasure hp
  have h := expSet_interior hp (by simpa using hp.1 : 0 < p 0 + 0/p 1)
  have hLp : MemLp (fun y : ℝ ↦ y) 2 (law p) :=
    memLp_of_mem_interior_integrableExpSet h 2
  have hv : Var[(fun y : ℝ ↦ y); law p] = varY p := by
    rw [variance_eq_integral hLp.aemeasurable]
    rfl
  rw [← hv]
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero hLp hz
  have he := Measure.eq_of_ae_eq ((law_volume_ac hp).ae_eq hae)
    continuous_id continuous_const
  have h0 := congrFun he (0:ℝ)
  have h1 := congrFun he (1:ℝ)
  linarith

def normalPar (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![meanY p,Real.sqrt (varY p),0]

def normalValue (v : ℝ) : ℝ :=
  -Real.log (2*Real.pi)/2-Real.log v/2-1/2

theorem normalPar_mem {p : Parameter} (hp : p ∈ domain) :
    normalPar p ∈ GenGamma.domain := Real.sqrt_pos.mpr (varY_pos hp)

theorem normal_logDensity_eq {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    GenGamma.logDensity y (normalPar p) =
      -Real.log (varY p)/2-Real.log (2*Real.pi)/2-(y-meanY p)^2/(2*varY p) := by
  change UnivariateML.GenGammaTwoPoint.logDensity (meanY p) (Real.sqrt (varY p)) 0 y = _
  rw [UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_left rfl]
  rw [Real.log_sqrt (varY_pos hp).le,div_pow,Real.sq_sqrt (varY_pos hp).le]
  ring

theorem normal_logDensity_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ GenGamma.logDensity y (normalPar p)) (law p) := by
  let := law_isProbabilityMeasure hp
  simp_rw [normal_logDensity_eq hp]
  exact (integrable_const _).sub ((centered_square_integrable hp).div_const _)

theorem integral_normal_logDensity {p : Parameter} (hp : p ∈ domain) :
    (∫ y, GenGamma.logDensity y (normalPar p) ∂law p) = normalValue (varY p) := by
  let := law_isProbabilityMeasure hp
  simp_rw [normal_logDensity_eq hp]
  rw [integral_sub (integrable_const _) ((centered_square_integrable hp).div_const _)]
  simp only [integral_const,probReal_univ,one_smul,integral_div]
  change _ - varY p/(2*varY p) = _
  unfold normalValue
  field_simp [(varY_pos hp).ne']
  ring

theorem normalValue_lt_truth {p : Parameter} (hp : p ∈ domain) :
    normalValue (varY p) < ∫ y, logDensity y p ∂law p := by
  let q := normalPar p
  let f := fun y : ℝ ↦ Real.exp (logDensity y p)
  let L := fun y ↦ GenGamma.logDensity y q
  let r := fun y : ℝ ↦ Real.exp (L y)
  let F := fun y ↦ r y - f y - f y * (L y-logDensity y p)
  have hf (y : ℝ) : 0 < f y := Real.exp_pos _
  have hr (y : ℝ) : 0 < r y := Real.exp_pos _
  have hc1 : Continuous f := Real.continuous_exp.comp (continuous_logDensity p)
  have hcL : Continuous L := by
    change Continuous (fun y ↦ GenGamma.logDensity y (normalPar p))
    simp_rw [normal_logDensity_eq hp]
    fun_prop
  have hc2 : Continuous r := Real.continuous_exp.comp hcL
  have hF : Continuous F := (hc2.sub hc1).sub (hc1.mul (hcL.sub (continuous_logDensity p)))
  have hweight : Integrable (fun y ↦ f y*(L y-logDensity y p)) := by
    have h := (normal_logDensity_integrable hp).sub (integrable_logDensity_truth hp)
    rw [law_eq_withDensity hp, integrable_withDensity_iff_integrable_smul'
      ((measurable_logDensity p).exp.ennreal_ofReal)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simpa [f,L,q,ENNReal.toReal_ofReal (hf _).le,smul_eq_mul] using h
  have hf_i : Integrable f := integrable_exp_logDensity hp
  have hqprob := GenGamma.law_isProbabilityMeasure (normalPar_mem hp)
  have hnorm : (∫⁻ y, ENNReal.ofReal (r y)) = 1 := by
    have h := hqprob.measure_univ
    rw [GenGamma.law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
    exact h
  have hr_i : Integrable r :=
    (lintegral_ofReal_ne_top_iff_integrable hc2.aestronglyMeasurable
      (ae_of_all _ fun y ↦ (hr y).le)).mp (by rw [hnorm]; exact ENNReal.one_ne_top)
  have hr_int : (∫ y, r y) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (hr y).le)
      hc2.aestronglyMeasurable,hnorm]
    simp
  have he (y : ℝ) : F y = f y*(r y/f y-1-Real.log (r y/f y)) := by
    change r y-f y-f y*(L y-logDensity y p) = _
    rw [Real.log_div (hr y).ne' (hf y).ne']
    change _ = f y*(r y/f y-1-(Real.log (Real.exp (L y))-Real.log (Real.exp (logDensity y p))))
    rw [Real.log_exp,Real.log_exp]
    field_simp [(hf y).ne']
  have hn (y : ℝ) : 0 ≤ F y := by
    rw [he]
    exact mul_nonneg (hf y).le (sub_nonneg.mpr (Real.log_le_sub_one_of_pos (div_pos (hr y) (hf y))))
  obtain ⟨y,hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    have hh : (fun y ↦ GenGamma.logDensity y (chart p)) = fun y ↦ GenGamma.logDensity y q := by
      funext y
      rw [← logDensity_eq_chart hp]
      exact Real.exp_injective (h y)
    have heq := GenGamma.logDensity_identifiable (chart_mem hp) (normalPar_mem hp) hh
    have h2 := congrArg (fun v : Parameter ↦ v 2) heq
    exact (one_div_ne_zero (Real.sqrt_pos.mpr hp.1).ne') h2
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y/f y ≠ 1 := by
      intro h
      exact hy ((div_eq_iff (hf y).ne').mp h |>.trans (one_mul _) |>.symm)
    exact mul_pos (hf y) (sub_pos.mpr (Real.log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hr_i.sub hf_i).sub hweight)
    hn (x := y) hstrict.ne'
  have hI (g : ℝ → ℝ) : (∫ y, g y ∂law p) = ∫ y, f y*g y := by
    rw [law_eq_withDensity hp,integral_withDensity_eq_integral_toReal_smul
      ((measurable_logDensity p).exp.ennreal_ofReal)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    congr 1
    funext y
    simp [f,ENNReal.toReal_ofReal (hf y).le,smul_eq_mul]
  rw [show (∫ y, F y) = (∫ y, r y-f y)-∫ y, f y*(L y-logDensity y p) from
      integral_sub (hr_i.sub hf_i) hweight,
    integral_sub hr_i hf_i,hr_int,show (∫ y, f y)=1 from integral_exp_logDensity hp,
    ← hI,integral_sub (normal_logDensity_integrable hp) (integrable_logDensity_truth hp)] at hpos
  change 0 < 1-1-((∫ y, GenGamma.logDensity y (normalPar p) ∂law p) -
    ∫ y, logDensity y p ∂law p) at hpos
  rw [integral_normal_logDensity hp] at hpos
  linarith


/-- Global cubic lower Taylor polynomial of the exponential. -/
theorem exp_cubic_lower (x : ℝ) :
    1+x+x^2/2+x^3/6 ≤ Real.exp x := by
  let F (z : ℝ) := Real.exp z-1-z-z^2/2-z^3/6
  let G (z : ℝ) := Real.exp z-1-z-z^2/2
  have hF (z : ℝ) : HasDerivAt F (G z) z := by
    refine (((((Real.hasDerivAt_exp z).sub_const 1).sub (hasDerivAt_id z)).sub
      (((hasDerivAt_id z).pow 2).div_const 2)).sub
      (((hasDerivAt_id z).pow 3).div_const 6)).congr_deriv ?_
    dsimp [G]
    ring
  have hG (z : ℝ) : HasDerivAt G (Real.exp z-1-z) z := by
    refine ((((Real.hasDerivAt_exp z).sub_const 1).sub (hasDerivAt_id z)).sub
      (((hasDerivAt_id z).pow 2).div_const 2)).congr_deriv ?_
    simp only [id_eq]
    ring
  have hm : Monotone G := by
    apply monotone_of_deriv_nonneg (fun z ↦ (hG z).differentiableAt)
    intro z
    rw [(hG z).deriv]
    linarith [Real.add_one_le_exp z]
  have hG0 : G 0 = 0 := by norm_num [G]
  have hpos : MonotoneOn F (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun z _ ↦ (hF z).continuousAt.continuousWithinAt)
      (fun z _ ↦ (hF z).differentiableAt.differentiableWithinAt)
    intro z hz
    rw [(hF z).deriv,← hG0]
    exact hm (interior_subset hz : 0 ≤ z)
  have hneg : AntitoneOn F (Iic 0) := by
    apply antitoneOn_of_deriv_nonpos (convex_Iic _)
      (fun z _ ↦ (hF z).continuousAt.continuousWithinAt)
      (fun z _ ↦ (hF z).differentiableAt.differentiableWithinAt)
    intro z hz
    rw [(hF z).deriv,← hG0]
    exact hm (interior_subset hz : z ≤ 0)
  have hF0 : F 0 = 0 := by norm_num [F]
  have hx : 0 ≤ F x := by
    rcases le_total 0 x with h | h
    · simpa only [hF0] using hpos (show 0 ∈ Ici (0:ℝ) by simp) h h
    · simpa only [hF0] using hneg h (show 0 ∈ Iic (0:ℝ) by simp) h
  dsimp [F] at hx
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

/-- Sample centered moments (zero-size convention inherited from
the empirical mean). -/
def centeredMoment (sample : IIDSample P ν) (j n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample (fun y ↦ (y-empiricalMean sample id n ω)^j) n ω

theorem centeredMoment_two {sample : IIDSample P ν} {n : ℕ} (hn : 0 < n) (ω : Ω) :
    centeredMoment sample 2 n ω =
      empiricalMean sample (fun y : ℝ ↦ y^2) n ω-(empiricalMean sample id n ω)^2 := by
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  let m := empiricalMean sample id n ω
  change empiricalMean sample (fun y ↦ (y-m)^2) n ω = _
  have h (y : ℝ) : (y-m)^2 = y^2-(2*m)*y+m^2 := by ring
  simp_rw [h]
  unfold empiricalMean
  simp only [smul_eq_mul,id_eq,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  dsimp [m,empiricalMean]
  field_simp
  ring

theorem centeredMoment_three {sample : IIDSample P ν} {n : ℕ} (hn : 0 < n) (ω : Ω) :
    centeredMoment sample 3 n ω =
      empiricalMean sample (fun y : ℝ ↦ y^3) n ω -
        3*empiricalMean sample id n ω*empiricalMean sample (fun y : ℝ ↦ y^2) n ω +
        2*(empiricalMean sample id n ω)^3 := by
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  let m := empiricalMean sample id n ω
  change empiricalMean sample (fun y ↦ (y-m)^3) n ω = _
  have h (y : ℝ) : (y-m)^3 = y^3-(3*m)*y^2+(3*m^2)*y-m^3 := by ring
  simp_rw [h]
  unfold empiricalMean
  simp only [smul_eq_mul,id_eq,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  dsimp [m,empiricalMean]
  field_simp
  ring

theorem centered_mgf_lower (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (b : ℝ) :
    1+b^2/2*centeredMoment sample 2 n ω+b^3/6*centeredMoment sample 3 n ω ≤
      empiricalMean sample (fun y ↦ Real.exp (b*(y-empiricalMean sample id n ω))) n ω := by
  let m := empiricalMean sample id n ω
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he : empiricalMean sample (fun y ↦ 1+b*(y-m)+(b*(y-m))^2/2+(b*(y-m))^3/6) n ω
      ≤ empiricalMean sample (fun y ↦ Real.exp (b*(y-m))) n ω := by
    unfold empiricalMean
    exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun j _ ↦ exp_cubic_lower _) (by positivity)
  have heq : empiricalMean sample (fun y ↦ 1+b*(y-m)+(b*(y-m))^2/2+(b*(y-m))^3/6) n ω =
      1+b^2/2*centeredMoment sample 2 n ω+b^3/6*centeredMoment sample 3 n ω := by
    unfold m centeredMoment empiricalMean
    simp only [smul_eq_mul,id_eq,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
      nsmul_eq_mul,Finset.sum_sub_distrib,← Finset.mul_sum,mul_pow,div_eq_mul_inv,
      ← Finset.sum_mul]
    field_simp
    ring
  rw [heq] at he
  exact he


theorem varY_eq {p : Parameter} (hp : p ∈ domain) :
    varY p = (∫ y : ℝ, y^2 ∂law p) - (meanY p)^2 := by
  let := law_isProbabilityMeasure hp
  unfold varY
  simp_rw [show ∀ y : ℝ, (y-meanY p)^2=y^2-(2*meanY p)*y+meanY p^2 by
    intro y; ring]
  have h1 : Integrable (fun y : ℝ ↦ y) (law p) := by simpa using power_integrable hp 1
  have h2 := integral_add ((power_integrable hp 2).sub (h1.const_mul (2*meanY p)))
    (integrable_const ((meanY p)^2))
  change (∫ y, y^2-2*meanY p*y+(meanY p)^2 ∂law p) =
    (∫ y, y^2-2*meanY p*y ∂law p)+∫ _y : ℝ, (meanY p)^2 ∂law p at h2
  have h3 := integral_sub (power_integrable hp 2) (h1.const_mul (2*meanY p))
  change (∫ y, y^2-2*meanY p*y ∂law p) = _ at h3
  rw [h2,h3]
  simp only [integral_const,probReal_univ,one_smul]
  rw [show (∫ y : ℝ, (2*meanY p)*y ∂law p) = (2*meanY p)*(∫ y : ℝ, y ∂law p) from integral_const_mul _ _]
  change _ - (2*meanY p)*meanY p + meanY p^2 = _
  ring

theorem centeredMoment_limits {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ centeredMoment sample 2 n ω) atTop (𝓝 (varY p)) ∧
      Tendsto (fun n ↦ centeredMoment sample 3 n ω) atTop
        (𝓝 ((∫ y : ℝ, y^3 ∂law p)-3*meanY p*(∫ y : ℝ, y^2 ∂law p)+2*(meanY p)^3)) := by
  have h1 : Integrable (fun y : ℝ ↦ y) (law p) := by simpa using power_integrable hp 1
  filter_upwards [sample.empiricalMean_tendsto_ae measurable_id h1,
    sample.empiricalMean_tendsto_ae (by fun_prop : Measurable (fun y : ℝ ↦ y^2)) (power_integrable hp 2),
    sample.empiricalMean_tendsto_ae (by fun_prop : Measurable (fun y : ℝ ↦ y^3)) (power_integrable hp 3)]
    with ω h1 h2 h3
  constructor
  · rw [varY_eq hp]
    refine (h2.sub (h1.pow 2)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (centeredMoment_two (sample := sample) hn ω).symm
  · refine ((h3.sub ((h1.const_mul 3).mul h2)).add ((h1.pow 3).const_mul 2)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (centeredMoment_three (sample := sample) hn ω).symm

theorem mean_logDensity_le_normalValue {sample : IIDSample P ν} {n : ℕ} (hn : 0 < n)
    (ω : Ω) {q : Parameter} (hq : q ∈ domain) {v : ℝ} (hv : 0 < v)
    (hA : v*(q 1)^2/2 ≤ Real.log (empiricalMean sample
      (fun y ↦ Real.exp (q 1*(y-empiricalMean sample id n ω))) n ω)) :
    empiricalMean sample (fun y ↦ logDensity y q) n ω ≤ normalValue v := by
  have hk : 0 < q 0 := hq.1
  have hb : 0 < q 1 := hq.2.1
  have hprof := mean_logDensity_le_centered_profile sample hn ω hq
  dsimp only at hprof
  have hpeak := peak_le_normalization hq
  have h := Real.log_le_sub_one_of_pos (mul_pos (mul_pos hk (sq_pos_of_pos hb)) hv)
  rw [Real.log_mul (mul_pos hk (sq_pos_of_pos hb)).ne' hv.ne',
    Real.log_mul hk.ne' (sq_pos_of_pos hb).ne',Real.log_pow] at h
  rw [Real.log_mul hb.ne' (Real.sqrt_pos.mpr hk).ne',Real.log_sqrt hk.le] at hpeak
  have hmul := mul_le_mul_of_nonneg_left hA hk.le
  norm_num at h
  have hm : q 0 * (q 1)^2 * v / 2 ≤ q 0 * Real.log (empiricalMean sample
      (fun y ↦ Real.exp (q 1*(y-empiricalMean sample id n ω))) n ω) := by
    convert hmul using 1; ring
  unfold normalValue
  linarith only [hprof,hpeak,h,hm]


/-- The lognormal seam is uniformly noncompetitive at every strictly
positive transformed-gamma truth. The event uses only three empirical moments. -/
theorem excludes_small_power [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ ε > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | q 1 ≤ ε} δ := by
  let := law_isProbabilityMeasure hp
  let l := ∫ y, logDensity y p ∂law p
  let V := varY p
  have hV : 0 < V := varY_pos hp
  let d := l-normalValue V
  have hd : 0 < d := sub_pos.mpr (normalValue_lt_truth hp)
  let v₀ := V*Real.exp (-d)
  have hv₀ : 0 < v₀ := mul_pos hV (Real.exp_pos _)
  have hv₀V : v₀ < V := by
    have h := Real.exp_lt_one_iff.mpr (neg_neg_of_pos hd)
    simpa [v₀] using mul_lt_mul_of_pos_left h hV
  have hgap : normalValue v₀ < l := by
    have he : Real.log v₀ = Real.log V-d := by
      dsimp [v₀]
      rw [Real.log_mul hV.ne' (Real.exp_ne_zero _),Real.log_exp]
      ring
    have hnv : normalValue v₀ = normalValue V+d/2 := by
      unfold normalValue
      rw [he]
      ring
    rw [hnv]
    dsimp [d] at hd ⊢
    linarith
  let v₁ := (v₀+V)/2
  let v₂ := (v₀+v₁)/2
  have hv₁ : 0 < v₁ := by dsimp [v₁]; positivity
  have hv₂ : 0 < v₂ := by dsimp [v₂]; positivity
  have hv₁V : v₁ < V := by dsimp [v₁]; linarith
  have hv₂₁ : v₂ < v₁ := by dsimp [v₂,v₁]; linarith
  have hv₀₂ : v₀ < v₂ := by dsimp [v₂,v₁]; linarith
  let C₃ := (∫ y : ℝ, y^3 ∂law p)-3*meanY p*(∫ y : ℝ, y^2 ∂law p)+2*(meanY p)^3
  let M := |C₃|+1
  have hM : 0 < M := by dsimp [M]; positivity
  let ε := min 1 (min (3*(v₁-v₂)/M) ((v₂-v₀)/(v₀*v₂)))
  have hε : 0 < ε := lt_min one_pos (lt_min
    (div_pos (mul_pos (by norm_num) (sub_pos.mpr hv₂₁)) hM)
    (div_pos (sub_pos.mpr hv₀₂) (mul_pos hv₀ hv₂)))
  refine ⟨ε,hε,?_⟩
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ v₁ < centeredMoment sample 2 n ω ∧
    -M < centeredMoment sample 3 n ω}
  have mm {g : ℝ → ℝ} (hg : Measurable g) (n : ℕ) :
      AEMeasurable (empiricalMean sample g n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have h2 : AEMeasurable (centeredMoment sample 2 n) P := by
          change AEMeasurable (fun ω ↦ centeredMoment sample 2 n ω) P
          simp_rw [centeredMoment_two hn]
          exact (mm (by fun_prop : Measurable (fun y : ℝ ↦ y^2)) n).sub
            ((mm measurable_id n).pow_const 2)
        have h3 : AEMeasurable (centeredMoment sample 3 n) P := by
          change AEMeasurable (fun ω ↦ centeredMoment sample 3 n ω) P
          simp_rw [centeredMoment_three hn]
          exact ((mm (by fun_prop : Measurable (fun y : ℝ ↦ y^3)) n).sub
            (((mm measurable_id n).const_mul 3).mul
              (mm (by fun_prop : Measurable (fun y : ℝ ↦ y^2)) n))).add
            (((mm measurable_id n).pow_const 3).const_mul 2)
        have he : H n = {ω | v₁ < centeredMoment sample 2 n ω} ∩
            {ω | -M < centeredMoment sample 3 n ω} := by
          ext ω
          simp [H,hn]
        rw [he]
        exact (nullMeasurableSet_lt aemeasurable_const h2).inter
          (nullMeasurableSet_lt aemeasurable_const h3)
      · simp [H,hn]
    · filter_upwards [centeredMoment_limits hp sample] with ω hw
      have h1 := hw.1.eventually (Ioi_mem_nhds hv₁V)
      have hc : -M < C₃ := by dsimp [M]; linarith [neg_abs_le C₃]
      have h2 := hw.2.eventually (Ioi_mem_nhds hc)
      filter_upwards [eventually_gt_atTop (0:ℕ),h1,h2] with n hn h1n h2n
      exact ⟨hn,h1n,h2n⟩
  refine excludes_of_mean_bound sample (C := meanGap sample logDensity p)
    (t := fun y ↦ logDensity y p) (g := fun _ ↦ normalValue v₀)
    (measurable_logDensity p) (integrable_logDensity_truth hp) measurable_const
    (integrable_const _) (by simpa [l] using hgap) H hH ?_
  intro n ω hw q hq
  have hb : 0 < q 1 := hq.1.2.1
  let b := q 1
  have hb1 : b ≤ 1 := hq.2.trans (min_le_left _ _)
  have hb2 : b ≤ 3*(v₁-v₂)/M := hq.2.trans
    ((min_le_right _ _).trans (min_le_left _ _))
  have hb3 : b ≤ (v₂-v₀)/(v₀*v₂) := hq.2.trans
    ((min_le_right _ _).trans (min_le_right _ _))
  have hmom := centered_mgf_lower sample hw.1 ω b
  have h2 := mul_le_mul_of_nonneg_left hw.2.1.le (by positivity : 0 ≤ b^2/2)
  have h3 := mul_le_mul_of_nonneg_left hw.2.2.le (by positivity : 0 ≤ b^3/6)
  have hc := mul_le_mul_of_nonneg_right ((le_div_iff₀ hM).mp hb2) (sq_nonneg b)
  let Z := empiricalMean sample (fun y ↦ Real.exp (b*(y-empiricalMean sample id n ω))) n ω
  have hZ : 1+v₂*b^2/2 ≤ Z := by
    change _ ≤ Z at hmom
    nlinarith only [hmom,h2,h3,hc]
  have hZ0 : 0 < 1+v₂*b^2/2 := by positivity
  have hlog := Real.log_le_log hZ0 hZ
  have h := Real.log_le_sub_one_of_pos (inv_pos.mpr hZ0)
  rw [Real.log_inv] at h
  have hden : v₀*(1+v₂*b^2/2) ≤ v₂ := by
    have hb' := (le_div_iff₀ (mul_pos hv₀ hv₂)).mp hb3
    have hbsq := mul_le_mul_of_nonneg_left hb1 hb.le
    change b*b ≤ b*1 at hbsq
    have hbsq' := mul_le_mul_of_nonneg_right hbsq (mul_pos hv₀ hv₂).le
    have hc : v₀*v₂*b^2 ≤ v₂-v₀ := by
      calc
        _ = b*b*(v₀*v₂) := by ring
        _ ≤ b*1*(v₀*v₂) := hbsq'
        _ = b*(v₀*v₂) := by ring
        _ ≤ _ := hb'
    have hpos : 0 ≤ v₀*v₂*b^2 := by positivity
    nlinarith only [hc,hpos]
  have hL : v₀*b^2/2 ≤ Real.log Z := by
    have hden' := mul_le_mul_of_nonneg_right hden (by positivity : 0 ≤ b^2/2)
    have hh : v₀*b^2/2 ≤ 1-(1+v₂*b^2/2)⁻¹ := by
      rw [← one_div,one_sub_div hZ0.ne']
      apply (le_div_iff₀ hZ0).mpr
      nlinarith only [hden']
    linarith only [hh,h,hlog]
  have hbound := mean_logDensity_le_normalValue (sample := sample) hw.1 ω hq.1 hv₀ hL
  have he : empiricalMean sample (fun _ ↦ normalValue v₀) n ω = normalValue v₀ := by
    unfold empiricalMean
    simp [smul_eq_mul]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hw.1.ne']
  rw [he]
  unfold meanGap
  linarith


def box (k₀ K b₀ B a₀ A : ℝ) : Set Parameter :=
  {q | k₀ ≤ q 0 ∧ q 0 ≤ K ∧ b₀ ≤ q 1 ∧ q 1 ≤ B ∧ a₀ ≤ q 2 ∧ q 2 ≤ A}

theorem box_subset {k₀ K b₀ B a₀ A : ℝ} (hk₀ : 0 < k₀)
    (hb₀ : 0 < b₀) (ha₀ : 0 < a₀) :
    box k₀ K b₀ B a₀ A ⊆ domain := fun _q hq ↦
  ⟨hk₀.trans_le hq.1,hb₀.trans_le hq.2.2.1,ha₀.trans_le hq.2.2.2.2.1⟩

theorem box_compact {k₀ K b₀ B a₀ A : ℝ} (hk₀ : 0 < k₀) (hK : 0 < K)
    (hb₀ : 0 < b₀) (hB : 0 < B) (ha₀ : 0 < a₀) (hA : 0 < A) :
    IsCompact (box k₀ K b₀ B a₀ A) := by
  apply Metric.isCompact_iff_isClosed_bounded.mpr
  have hc (i : Fin 3) : Continuous (fun p : Parameter ↦ p i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  refine ⟨(isClosed_le continuous_const (hc 0)).inter
    ((isClosed_le (hc 0) continuous_const).inter
      ((isClosed_le continuous_const (hc 1)).inter
        ((isClosed_le (hc 1) continuous_const).inter
          ((isClosed_le continuous_const (hc 2)).inter
            (isClosed_le (hc 2) continuous_const))))),?_⟩
  apply (Metric.isBounded_iff_subset_closedBall (0:Parameter)).mpr
  refine ⟨K+B+A,?_⟩
  intro q hq
  have hq0 : 0 ≤ q 0 := hk₀.le.trans hq.1
  have hq1 : 0 ≤ q 1 := hb₀.le.trans hq.2.2.1
  have hq2 : 0 ≤ q 2 := ha₀.le.trans hq.2.2.2.2.1
  have h0 := pow_le_pow_left₀ hq0 hq.2.1 2
  have h1 := pow_le_pow_left₀ hq1 hq.2.2.2.1 2
  have h2 := pow_le_pow_left₀ hq2 hq.2.2.2.2.2 2
  rw [Metric.mem_closedBall,dist_zero_right]
  apply (pow_le_pow_iff_left₀ (norm_nonneg _) (by positivity : 0 ≤ K+B+A)
    (by decide : (2:ℕ) ≠ 0)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  nlinarith [mul_nonneg hK.le hB.le,mul_nonneg hK.le hA.le,mul_nonneg hB.le hA.le]

/-- Confinement over the entire all-free positive fit domain. -/
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ := by
  obtain ⟨b₀,hb₀,d₁,hd₁,h₁⟩ := excludes_small_power hp sample
  obtain ⟨B,hB,d₂,hd₂,h₂⟩ := excludes_large_power hp sample
  obtain ⟨k₀,hk₀,K,hK,d₃,hd₃,h₃⟩ := excludes_shape_extremes hp sample hb₀ hB
  obtain ⟨a₀,ha₀,A,hA,d₄,hd₄,h₄⟩ := excludes_scale_extremes hp sample hk₀ hK hb₀ hB
  refine ⟨box k₀ K b₀ B a₀ A,box_compact hk₀ hK hb₀ hB ha₀ hA,
    box_subset hk₀ hb₀ ha₀,min (min (min d₁ d₂) d₃) d₄,
    lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄,?_⟩
  apply (((h₁.union h₂).union h₃).union h₄).mono _ le_rfl
  intro q hq
  by_cases hsmall : q 1 ≤ b₀
  · exact Or.inl (Or.inl (Or.inl ⟨hq.1,hsmall⟩))
  by_cases hlarge : B ≤ q 1
  · exact Or.inl (Or.inl (Or.inr ⟨hq.1,hlarge⟩))
  have hb : b₀ ≤ q 1 := (lt_of_not_ge hsmall).le
  have hbu : q 1 ≤ B := (lt_of_not_ge hlarge).le
  by_cases hk : q 0 ≤ k₀ ∨ K ≤ q 0
  · exact Or.inl (Or.inr ⟨hq.1,hb,hbu,hk⟩)
  push Not at hk
  have ha : q 2 ≤ a₀ ∨ A ≤ q 2 := by
    by_contra! h
    exact hq.2 ⟨hk.1.le,hk.2.le,hb,hbu,h.1.le,h.2.le⟩
  exact Or.inr ⟨hq.1,hk.1.le,hk.2.le,hb,hbu,ha⟩

/-- Consistency also for near-maximizers whose mean log-likelihood slack
vanishes in probability. -/
theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKD,hE⟩ := confine hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  apply compact_excludes hp sample hK hKD
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

theorem consistent [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) : Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun _ _ ↦ 0) (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hfit
  apply hw
  refine ⟨hfit.1,?_⟩
  have h := hfit.2 hp
  unfold sampleLogLikelihood at h
  unfold meanGap empiricalMean
  simpa [smul_eq_mul,sub_nonpos] using
    mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)


end

end Asymptotics.TrGamma
