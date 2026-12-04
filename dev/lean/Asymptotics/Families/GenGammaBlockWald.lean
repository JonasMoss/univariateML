module

public import Asymptotics.Families.GenGammaEnvelope
import all UnivariateML.Family.Shape3GenGamma
import all Asymptotics.Families.GenGamma
import all Asymptotics.Families.EMGRegular
public import Asymptotics.Confine.Blocks
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.GenGamma

noncomputable def density (p : Parameter) (x : ℝ) : ℝ := exp (logDensity x p)
theorem density_pos (p : Parameter) (x : ℝ) : 0 < density p x := exp_pos _
theorem density_measurable (p : Parameter) : Measurable (density p) := (measurable_logDensity p).exp
theorem logDensity_continuous_data (p : Parameter) : Continuous (fun x ↦ logDensity x p) := by
  unfold logDensity UnivariateML.GenGammaTwoPoint.logDensity
  split <;> fun_prop
theorem density_continuous (p : Parameter) : Continuous (density p) := (logDensity_continuous_data p).rexp

theorem density_lintegral {p : Parameter} (hp : p ∈ domain) :
    (∫⁻ x, ENNReal.ofReal (density p x)) = 1 := by
  letI := law_isProbabilityMeasure hp
  have h : law p Set.univ = 1 := measure_univ
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  exact h

theorem density_integrable {p : Parameter} (hp : p ∈ domain) : Integrable (density p) :=
  (lintegral_ofReal_ne_top_iff_integrable (density_measurable p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ (density_pos p x).le)).mp (density_lintegral hp ▸ ENNReal.one_ne_top)

theorem density_normalized {p : Parameter} (hp : p ∈ domain) : ∫ x, density p x = 1 := by
  have h := ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
    (ae_of_all _ fun x ↦ (density_pos p x).le)
  rw [density_lintegral hp] at h
  exact (ENNReal.ofReal_eq_ofReal_iff (integral_nonneg fun x ↦ (density_pos p x).le) zero_le_one).mp
    (h.trans ENNReal.ofReal_one.symm)

theorem law_integral (p : Parameter) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, density p x*f x := by
  change (∫ x, f x ∂volume.withDensity (fun x ↦ ENNReal.ofReal (density p x))) = _
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [density,ENNReal.toReal_ofReal (le_of_lt (exp_pos _)),smul_eq_mul]

theorem density_peak {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    density p x ≤ exp (peak (p 2)-log (p 1)) := by
  unfold density logDensity
  rw [UnivariateML.Shape3GenGamma.log_density_eq (show 0 < p 1 from hp)]
  have h : UnivariateML.Shape3GenGamma.peak (p 2) = peak (p 2) := by
    unfold peak UnivariateML.Shape3GenGamma.peak
    by_cases hq : p 2=0 <;> simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,
      UnivariateML.Shape3GenGamma.stirlingError,UnivariateML.Shape3GenGamma.stirlingMain] <;> ring
  rw [h]
  exact exp_le_exp.mpr (by linarith [UnivariateML.Shape3GenGamma.loss_nonneg (p 2) ((x-p 0)/p 1)])

noncomputable def spike (t : ℝ) : ℝ := max 0 (-log t)
theorem spike_measurable : Measurable spike := by unfold spike; fun_prop
theorem spike_integrable : Integrable spike volume := by
  convert Asymptotics.EMGRegular.integrable_spike using 1
  rfl

theorem integrable_spike_prod {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) ((law p).prod (law p)) := by
  letI := law_isProbabilityMeasure hp
  let f := density p
  let K := exp (peak (p 2)-log (p 1))
  have hK (x : ℝ) : f x ≤ K := density_peak hp x
  have htranslate (x : ℝ) : Integrable (fun y ↦ K * spike (y - x)) :=
    (spike_integrable.comp_sub_right x).const_mul K
  have hsp (t : ℝ) : 0 ≤ spike t := le_max_left _ _
  have hdom (x y : ℝ) : ‖f y * spike (y - x)‖ ≤ K * spike (y - x) := by
    rw [Real.norm_of_nonneg (mul_nonneg (density_pos p y).le (hsp _))]
    exact mul_le_mul_of_nonneg_right (hK y) (hsp _)
  have hwi (x : ℝ) : Integrable (fun y ↦ f y * spike (y - x)) :=
    (htranslate x).mono' ((density_continuous p).measurable.mul
      (spike_measurable.comp (measurable_id.sub_const x))).aestronglyMeasurable
      (ae_of_all _ (hdom x))
  have hfi (x : ℝ) : Integrable (fun y ↦ spike (y - x)) (law p) := by
    change Integrable _ (volume.withDensity (fun x ↦ ENNReal.ofReal (density p x)))
    rw [integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [f, density,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul] using hwi x
  have hm : Measurable (fun x : ℝ × ℝ ↦ spike (x.2 - x.1)) :=
    spike_measurable.comp (measurable_snd.sub measurable_fst)
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨ae_of_all _ hfi, ?_⟩
  refine (integrable_const (K * ∫ y, spike y)).mono'
    hm.aestronglyMeasurable.norm.integral_prod_right' (ae_of_all _ fun x ↦ ?_)
  have he (y : ℝ) : ‖spike (y - x)‖ = spike (y - x) := Real.norm_of_nonneg (hsp _)
  simp_rw [he]
  rw [Real.norm_of_nonneg (integral_nonneg fun y ↦ hsp (y - x)), law_integral p]
  calc
    _ ≤ ∫ y, K * spike (y - x) := integral_mono (hwi x) (htranslate x) fun y ↦
      mul_le_mul_of_nonneg_right (hK y) (hsp _)
    _ = _ := by rw [integral_const_mul, integral_sub_right_eq_self]

noncomputable def pairUpper (A : ℝ) (x : Fin 2 → ℝ) : ℝ := A+2*spike (x 1-x 0)

theorem integrable_pairUpper {p : Parameter} (hp : p ∈ domain) (A : ℝ) :
    Integrable (pairUpper A) (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  have h := (integrable_const A).add ((integrable_spike_prod hp).const_mul 2)
  exact (measurePreserving_finTwoArrow (law p)).integrable_comp_of_integrable h

theorem law_noAtoms (p : Parameter) : NullSingletonClass (law p) := by
  rw [law]
  exact ⟨fun x ↦ (withDensity_absolutelyContinuous _ _) (measure_singleton x)⟩

theorem ae_pair_ne {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), x 0 ≠ x 1 := by
  letI := law_isProbabilityMeasure hp
  let _ := law_noAtoms p
  have he : ∀ᵐ x ∂(law p).prod (law p), x.1 ≠ x.2 := by
    have hm : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun (measurable_fst : Measurable (Prod.fst : ℝ × ℝ → ℝ)) measurable_snd).compl
    exact (Measure.ae_prod_iff_ae_ae hm).mpr (ae_of_all _ fun a ↦ by simpa [eq_comm] using (law p).ae_ne a)
  have h := MeasureTheory.measurePreserving_finTwoArrow (law p)
  apply ae_of_ae_map (p := fun x : ℝ × ℝ ↦ x.1 ≠ x.2) h.measurable.aemeasurable
  rwa [h.map_eq]

theorem pair_upper_bound {p : Parameter} (hp : p ∈ domain) {A : ℝ}
    (hA : ∀ q : Parameter, q ∈ domain → ∀ x y : ℝ, x ≠ y →
      logDensity x q+logDensity y q ≤ A-2*log |x-y|) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ q ∈ domain,
      finLogLikelihood logDensity x q ≤ pairUpper A x := by
  filter_upwards [ae_pair_ne hp] with x hx q hq
  have h := hA q hq (x 0) (x 1) hx
  rw [abs_sub_comm,Real.log_abs] at h
  simp only [finLogLikelihood,Fin.sum_univ_two,pairUpper,spike]
  linarith [le_max_right (0:ℝ) (-log (x 1-x 0))]

noncomputable def boundaryFilter (z : Fin 3 → EReal) : Filter Parameter :=
  comap compactify (𝓝 z) ⊓ 𝓟 domain

theorem eventually_domain (z : Fin 3 → EReal) : ∀ᶠ p in boundaryFilter z, p ∈ domain :=
  by exact Filter.mem_of_superset (mem_inf_iff.mpr ⟨univ,univ_mem,domain,mem_principal_self _,by simp⟩) fun _ h ↦ h

theorem coordinate_tendsto (z : Fin 3 → EReal) (i : Fin 3) :
    Tendsto (fun p : Parameter ↦ ((![p 0, p 1 * (1 + |p 2|), p 2] : Fin 3 → ℝ) i : EReal)) (boundaryFilter z) (𝓝 (z i)) := by
  have h : Tendsto compactify (boundaryFilter z) (𝓝 z) := tendsto_comap.mono_left inf_le_left
  exact (show Continuous (fun z : Fin 3 → EReal ↦ z i) from continuous_apply i).continuousAt.tendsto.comp h

theorem coordinate_finite (z : Fin 3 → EReal) (i : Fin 3) (r : ℝ) (hr : z i = (r:EReal)) :
    Tendsto (fun p : Parameter ↦ (![p 0, p 1 * (1 + |p 2|), p 2] : Fin 3 → ℝ) i) (boundaryFilter z) (𝓝 r) := by
  apply EReal.isOpenEmbedding_coe.isEmbedding.tendsto_nhds_iff.mpr
  simpa only [Function.comp_def,hr] using coordinate_tendsto z i

theorem coordinate_top (z : Fin 3 → EReal) (i : Fin 3) (hr : z i = ⊤) :
    Tendsto (fun p : Parameter ↦ (![p 0, p 1 * (1 + |p 2|), p 2] : Fin 3 → ℝ) i) (boundaryFilter z) atTop := by
  apply EReal.tendsto_coe_nhds_top_iff.mp
  rw [← hr]
  exact coordinate_tendsto z i

theorem coordinate_bot (z : Fin 3 → EReal) (i : Fin 3) (hr : z i = ⊥) :
    Tendsto (fun p : Parameter ↦ (![p 0, p 1 * (1 + |p 2|), p 2] : Fin 3 → ℝ) i) (boundaryFilter z) atBot := by
  apply EReal.tendsto_coe_nhds_bot_iff.mp
  rw [← hr]
  exact coordinate_tendsto z i

theorem boundary_nhds {z : Fin 3 → EReal} {P : Parameter → Prop}
    (h : ∀ᶠ q in boundaryFilter z, P q) :
    ∃ W ∈ 𝓝 z, ∀ q ∈ domain ∩ compactify ⁻¹' W, P q := by
  obtain ⟨V,hV,S,hS,hEq⟩ := mem_inf_iff.mp h
  obtain ⟨W,hW,hWV⟩ := mem_comap.mp hV
  refine ⟨W,hW,fun q hq ↦ ?_⟩
  have hqV := hWV hq.2
  have hqS := (mem_principal.mp hS) hq.1
  have hmem : q ∈ V ∩ S := ⟨hqV,hqS⟩
  rw [← hEq] at hmem
  exact hmem

theorem infinite_scale_escape (z : Fin 3 → EReal) (hz : z 1 = ⊤)
    (x : Fin 2 → ℝ) :
    Tendsto (fun p ↦ finLogLikelihood logDensity x p) (boundaryFilter z) atBot := by
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  have hd : Tendsto (fun p : Parameter ↦ p 1*(1+|p 2|)) (boundaryFilter z) atTop := by
    simpa using coordinate_top z 1 hz
  have hlog := Real.tendsto_log_atTop.comp hd
  apply tendsto_atBot.mpr
  intro b
  filter_upwards [eventually_domain z, hlog.eventually_ge_atTop (C + exp (-1)/2 - b/2)] with p hp h
  have h₀ := scaled_density_upper hC hp (x 0)
  have h₁ := scaled_density_upper hC hp (x 1)
  have hd0 : 0 < p 1*(1+|p 2|) := by have hs : 0 < p 1 := hp; positivity
  have hn (i : Fin 2) : 0 ≤ exp (-1)/2 * (|x i-p 0|/(p 1*(1+|p 2|))) := by positivity
  simp only [finLogLikelihood, Fin.sum_univ_two]
  dsimp [Function.comp_def] at h
  linarith [hn 0, hn 1]

theorem zero_scale_escape (z : Fin 3 → EReal) (hz : z 1 = (0:EReal))
    (x : Fin 2 → ℝ) (hx : x 0 ≠ x 1) :
    Tendsto (fun p ↦ finLogLikelihood logDensity x p) (boundaryFilter z) atBot := by
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  let c := exp (-1)/2
  let a := c*|x 0-x 1|/4
  have hc : 0 < c := half_pos (exp_pos _)
  have ha : 0 < a := by dsimp [a]; exact div_pos (mul_pos hc (abs_pos.mpr (sub_ne_zero.mpr hx))) (by norm_num)
  have hd : Tendsto (fun p : Parameter ↦ p 1*(1+|p 2|)) (boundaryFilter z) (𝓝 0) := by
    simpa using coordinate_finite z 1 0 hz
  apply tendsto_atBot.mpr
  intro b
  let M := |2*C+2*c-2*log a-2-b|+1
  have hM : 0 < M := by dsimp [M]; positivity
  have he := hd.eventually (gt_mem_nhds (show 0 < 2*a/M by positivity))
  filter_upwards [eventually_domain z, he] with p hp h
  let d := p 1*(1+|p 2|)
  have hd0 : 0 < d := by dsimp [d]; have hs : 0 < p 1 := hp; positivity
  change d < 2*a/M at h
  have hMd : M < 2*a/d := (lt_div_iff₀ hd0).mpr (by
    have hh := (lt_div_iff₀ hM).mp h
    linarith)
  have h₀ := scaled_density_upper hC hp (x 0)
  have h₁ := scaled_density_upper hC hp (x 1)
  change logDensity (x 0) p ≤ C-log d-c*(|x 0-p 0|/d-1) at h₀
  change logDensity (x 1) p ≤ C-log d-c*(|x 1-p 0|/d-1) at h₁
  have ht : |x 0-x 1| ≤ |x 0-p 0|+|x 1-p 0| := by
    convert abs_sub (x 0-p 0) (x 1-p 0) using 1
    ring
  have ht' := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right ht hd0.le) hc.le
  rw [add_div,mul_add,← mul_div_assoc] at ht'
  have hlog := log_le_sub_one_of_pos (div_pos ha hd0)
  rw [log_div ha.ne' hd0.ne'] at hlog
  have ha4 : c*|x 0-x 1| = 4*a := by dsimp [a]; ring
  rw [ha4] at ht'
  rw [mul_sub] at h₀ h₁
  have hM' : 2*C+2*c-2*log a-2-b < M := by dsimp [M]; linarith [le_abs_self (2*C+2*c-2*log a-2-b)]
  rw [mul_div_assoc] at hMd ht'
  simp only [finLogLikelihood, Fin.sum_univ_two]
  linarith

/-- Finite competitors need not have integrable log likelihood under the
truth. A square-root likelihood-ratio upper bound has a strict mean gap. -/
theorem finite_competitor_gap {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (hne : q ≠ p) :
    ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g (law p) ∧
      (∀ x, logDensity x q ≤ g x) ∧ (∫ x, g x ∂law p) < ∫ x, logDensity x p ∂law p := by
  letI := law_isProbabilityMeasure hp
  let r := fun x ↦ exp ((logDensity x q-logDensity x p)/2)
  have hr : Continuous r := (((logDensity_continuous_data q).sub (logDensity_continuous_data p)).div_const 2).rexp
  have hr0 (x : ℝ) : 0 < r x := exp_pos _
  let f := density p
  let F := fun x ↦ f x*(r x-1)^2
  have he (x : ℝ) : f x*r x^2 = density q x := by
    dsimp [f,r,density]
    rw [← exp_nat_mul, ← exp_add]
    congr 1
    ring
  have hbound (x : ℝ) : f x*r x ≤ (f x+density q x)/2 := by
    have hf := density_pos p x
    change 0 < f x at hf
    nlinarith [mul_nonneg hf.le (sq_nonneg (r x-1)), he x]
  have hweight : Integrable (fun x ↦ f x*r x) := by
    refine (((density_integrable hp).add (density_integrable hq)).div_const 2).mono'
      ((density_continuous p).mul hr).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    rw [Real.norm_of_nonneg (mul_nonneg (density_pos p x).le (hr0 x).le)]
    exact hbound x
  have hri : Integrable r (law p) := by
    change Integrable r (volume.withDensity (fun x ↦ ENNReal.ofReal (density p x)))
    rw [integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [f,density,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul] using hweight
  have hF : Continuous F := (density_continuous p).mul ((hr.sub continuous_const).pow 2)
  have hFe (x : ℝ) : F x = density q x+f x-2*(f x*r x) := by
    dsimp [F]
    nlinarith [he x]
  have hiF : Integrable F :=
    (((density_integrable hq).add (density_integrable hp)).sub (hweight.const_mul 2)).congr
      (ae_of_all _ fun x ↦ (hFe x).symm)
  have hnon (x : ℝ) : 0 ≤ F x := mul_nonneg (density_pos p x).le (sq_nonneg _)
  have hy : ∃ y, r y ≠ 1 := by
    by_contra! h
    apply hne
    apply logDensity_identifiable hq hp
    funext y
    have hh := h y
    dsimp [r] at hh
    have hh2 := congrArg log hh
    rw [log_exp,log_one] at hh2
    linarith
  obtain ⟨y,hy⟩ := hy
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF hiF hnon (x := y)
    (mul_pos (density_pos p y) (sq_pos_of_ne_zero (sub_ne_zero.mpr hy))).ne'
  simp_rw [hFe] at hpos
  change 0 < ∫ x, (density q + density p) x - 2*(f x*r x) at hpos
  rw [integral_sub ((density_integrable hq).add (density_integrable hp)) (hweight.const_mul 2),
    integral_add' (density_integrable hq) (density_integrable hp),density_normalized hp,density_normalized hq,
    integral_const_mul,← law_integral p] at hpos
  let g := fun x ↦ logDensity x p + 2*r x-2
  have hg : Integrable g (law p) :=
    ((integrable_logDensity_truth hp).add (hri.const_mul 2)).sub (integrable_const 2)
  refine ⟨g,((measurable_logDensity p).add (hr.measurable.const_mul 2)).sub measurable_const,hg,fun x ↦ ?_,?_⟩
  · have hh := log_le_sub_one_of_pos (hr0 x)
    dsimp [r] at hh
    rw [log_exp] at hh
    dsimp [g]
    linarith
  · change (∫ x, ((fun x ↦ logDensity x p) + fun x ↦ 2*r x) x-2 ∂law p) < _
    rw [integral_sub ((integrable_logDensity_truth hp).add (hri.const_mul 2)) (integrable_const 2),
      integral_add' (integrable_logDensity_truth hp) (hri.const_mul 2),integral_const_mul,integral_const]
    simp only [probReal_univ,one_smul]
    linarith

theorem location_escape (z : Fin 3 → EReal) {d₀ : ℝ} (hd : z 1 = (d₀:EReal))
    (hd₀ : 0 < d₀) (hm : z 0 = ⊤ ∨ z 0 = ⊥) (x : Fin 2 → ℝ) :
    Tendsto (fun p ↦ finLogLikelihood logDensity x p) (boundaryFilter z) atBot := by
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  let c := exp (-1)/2
  have hc : 0 < c := half_pos (exp_pos _)
  have hs : Tendsto (fun p : Parameter ↦ p 1*(1+|p 2|)) (boundaryFilter z) (𝓝 d₀) := by
    simpa using coordinate_finite z 1 d₀ hd
  apply tendsto_atBot.mpr
  intro b
  let M := (|2*C-2*log (d₀/2)+2*c-b|+1)/c
  have hM : 0 < M := by dsimp [M]; positivity
  have hfar : ∀ᶠ p in boundaryFilter z, M*(2*d₀) ≤ |x 0-p 0| := by
    rcases hm with hm|hm
    · filter_upwards [(coordinate_top z 0 hm).eventually_ge_atTop (x 0+M*(2*d₀))] with p hp
      change x 0+M*(2*d₀) ≤ p 0 at hp
      have hh : x 0 - p 0 ≤ 0 := by have := mul_nonneg hM.le (show 0 ≤ 2*d₀ by positivity); simpa using (show x 0-p 0 ≤ 0 by linarith)
      rw [abs_of_nonpos hh]
      linarith
    · filter_upwards [(coordinate_bot z 0 hm).eventually_le_atBot (x 0-M*(2*d₀))] with p hp
      change p 0 ≤ x 0-M*(2*d₀) at hp
      have hh : 0 ≤ x 0-p 0 := by have := mul_nonneg hM.le (show 0 ≤ 2*d₀ by positivity); linarith
      rw [abs_of_nonneg hh]
      linarith
  filter_upwards [eventually_domain z, hs.eventually (lt_mem_nhds (show d₀/2 < d₀ by linarith)),
    hs.eventually (gt_mem_nhds (show d₀ < 2*d₀ by linarith)),hfar] with p hp hlo hhi hfar
  let d := p 1*(1+|p 2|)
  have hd0 : 0 < d := by dsimp [d]; have hs : 0 < p 1 := hp; positivity
  change d₀/2 < d at hlo
  change d < 2*d₀ at hhi
  have hl := log_le_log (show 0 < d₀/2 by positivity) hlo.le
  have hM' : M ≤ |x 0-p 0|/d := (le_div_iff₀ hd0).mpr
    ((mul_le_mul_of_nonneg_left hhi.le hM.le).trans hfar)
  have h₀ := scaled_density_upper hC hp (x 0)
  have h₁ := scaled_density_upper hC hp (x 1)
  change logDensity (x 0) p ≤ C-log d-c*(|x 0-p 0|/d-1) at h₀
  change logDensity (x 1) p ≤ C-log d-c*(|x 1-p 0|/d-1) at h₁
  have hN : 0 ≤ c*(|x 1-p 0|/d) := by positivity
  have hMM : c*M = |2*C-2*log (d₀/2)+2*c-b|+1 := by dsimp [M]; field_simp
  have hh := mul_le_mul_of_nonneg_left hM' hc.le
  rw [mul_sub] at h₀ h₁
  simp only [finLogLikelihood,Fin.sum_univ_two]
  linarith [le_abs_self (2*C-2*log (d₀/2)+2*c-b)]

theorem log_upper {C : ℝ} (hC : ∀ q : ℝ, peak q+log (1+|q|) ≤ C)
    {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    logDensity x p ≤ C-log (p 1*(1+|p 2|)) := by
  have hh := density_peak hp x
  have h := exp_le_exp.mp hh
  have hs : 0 < p 1 := hp
  rw [log_mul hs.ne' (by positivity)]
  exact h.trans (by linarith [hC (p 2)])

theorem wall_log_upper {C : ℝ} (hC : ∀ q : ℝ, peak q+log (1+|q|) ≤ C)
    {p : Parameter} (hp : p ∈ domain) (x : ℝ) (h : 0 ≤ p 2*((x-p 0)/p 1)) :
    logDensity x p ≤ C-log (p 1*(1+|p 2|)) - ((x-p 0)/p 1)^2/2 := by
  have hs : 0 < p 1 := hp
  have hl : ((x-p 0)/p 1)^2/2 ≤ UnivariateML.Shape3GenGamma.loss (p 2) ((x-p 0)/p 1) := by
    by_cases hq : p 2 = 0
    · simp [UnivariateML.Shape3GenGamma.loss,hq]
    · rw [UnivariateML.Shape3GenGamma.loss,if_neg hq,le_div_iff₀ (sq_pos_of_ne_zero hq)]
      nlinarith [quadratic_le_exp_of_nonneg h]
  unfold logDensity
  rw [UnivariateML.Shape3GenGamma.log_density_eq hs,log_mul hs.ne' (by positivity)]
  have he : UnivariateML.Shape3GenGamma.peak (p 2) = peak (p 2) := by
    unfold peak UnivariateML.Shape3GenGamma.peak
    by_cases hq : p 2=0 <;> simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,
      UnivariateML.Shape3GenGamma.stirlingError,UnivariateML.Shape3GenGamma.stirlingMain] <;> ring
  rw [he]
  linarith [hC (p 2)]

theorem wall_escape (z : Fin 3 → EReal) {m d₀ : ℝ} (hm : z 0 = (m:EReal))
    (hd : z 1 = (d₀:EReal)) (hd₀ : 0 < d₀) (x : Fin 2 → ℝ)
    (hwall : (z 2 = ⊤ ∧ m < x 0) ∨ (z 2 = ⊥ ∧ x 0 < m)) :
    Tendsto (fun p ↦ finLogLikelihood logDensity x p) (boundaryFilter z) atBot := by
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  have hdm : Tendsto (fun p : Parameter ↦ p 1*(1+|p 2|)) (boundaryFilter z) (𝓝 d₀) := by
    simpa using coordinate_finite z 1 d₀ hd
  have hμ : Tendsto (fun p : Parameter ↦ p 0) (boundaryFilter z) (𝓝 m) := by
    simpa using coordinate_finite z 0 m hm
  apply tendsto_atBot.mpr
  intro b
  let M := |2*C-2*log (d₀/2)-b|+2
  have hM : 0 < M := by dsimp [M]; positivity
  let r := |x 0-m|/2
  have hr : 0 < r := by
    dsimp [r]
    exact half_pos (abs_pos.mpr (sub_ne_zero.mpr (by rcases hwall with ⟨_,h⟩|⟨_,h⟩; exact h.ne'; exact h.ne)))
  have hfar : ∀ᶠ p in boundaryFilter z,
      r ≤ |x 0-p 0| ∧ 0 ≤ p 2*(x 0-p 0) ∧ M*(2*d₀)/r ≤ |p 2| := by
    rcases hwall with ⟨ht,hx⟩|⟨ht,hx⟩
    · have hr' : r=(x 0-m)/2 := by dsimp [r]; rw [abs_of_pos (sub_pos.mpr hx)]
      filter_upwards [hμ.eventually (gt_mem_nhds (show m < x 0-r by rw [hr']; linarith)),
        (coordinate_top z 2 ht).eventually_ge_atTop (M*(2*d₀)/r)] with p hp hq
      change M*(2*d₀)/r ≤ p 2 at hq
      have hpos : 0 ≤ p 2 := (by positivity : 0 ≤ M*(2*d₀)/r).trans hq
      have hx' : 0 ≤ x 0-p 0 := by linarith
      exact ⟨by rw [abs_of_nonneg hx']; linarith, mul_nonneg hpos hx',by rwa [abs_of_nonneg hpos]⟩
    · have hr' : r=(m-x 0)/2 := by dsimp [r]; rw [abs_of_neg (sub_neg.mpr hx)]; ring
      filter_upwards [hμ.eventually (lt_mem_nhds (show x 0+r < m by rw [hr']; linarith)),
        (coordinate_bot z 2 ht).eventually_le_atBot (-(M*(2*d₀)/r))] with p hp hq
      change p 2 ≤ -(M*(2*d₀)/r) at hq
      have hneg : p 2 ≤ 0 := hq.trans (neg_nonpos.mpr (by positivity))
      have hx' : x 0-p 0 ≤ 0 := by linarith
      exact ⟨by rw [abs_of_nonpos hx']; linarith,mul_nonneg_of_nonpos_of_nonpos hneg hx',
        by rw [abs_of_nonpos hneg]; linarith⟩
  filter_upwards [eventually_domain z,hdm.eventually (lt_mem_nhds (show d₀/2 < d₀ by linarith)),
    hdm.eventually (gt_mem_nhds (show d₀ < 2*d₀ by linarith)),hfar] with p hp hlo hhi hfar
  have hs : 0 < p 1 := hp
  let d := p 1*(1+|p 2|)
  have hd0 : 0 < d := by dsimp [d]; positivity
  change d₀/2 < d at hlo
  change d < 2*d₀ at hhi
  have hl := log_le_log (show 0 < d₀/2 by positivity) hlo.le
  have hsign : 0 ≤ p 2*((x 0-p 0)/p 1) := by rw [← mul_div_assoc]; exact div_nonneg hfar.2.1 hs.le
  have hb := wall_log_upper hC hp (x 0) hsign
  have hb' := log_upper hC hp (x 1)
  have hMp : M*(2*d₀) ≤ |p 2| *r := (div_le_iff₀ hr).mp hfar.2.2
  have hMd : M*d ≤ |x 0-p 0| *(1+|p 2|) := calc
    _ ≤ M*(2*d₀) := mul_le_mul_of_nonneg_left hhi.le hM.le
    _ ≤ |p 2| *r := hMp
    _ ≤ |p 2| *|x 0-p 0| := mul_le_mul_of_nonneg_left hfar.1 (abs_nonneg _)
    _ ≤ _ := by nlinarith [abs_nonneg (x 0-p 0)]
  have habs : M ≤ |(x 0-p 0)/p 1| := by
    rw [abs_div,abs_of_pos hs,le_div_iff₀ hs]
    apply le_of_mul_le_mul_right ?_ (by positivity : 0 < 1+|p 2|)
    dsimp [d] at hMd
    nlinarith only [hMd]
  have hsq : M^2 ≤ ((x 0-p 0)/p 1)^2 := by
    rw [← sq_abs ((x 0-p 0)/p 1)]
    exact pow_le_pow_left₀ hM.le habs 2
  simp only [finLogLikelihood,Fin.sum_univ_two]
  change logDensity (x 0) p ≤ C-log d-((x 0-p 0)/p 1)^2/2 at hb
  change logDensity (x 1) p ≤ C-log d at hb'
  have hMM : 2*C-2*log (d₀/2)-b < M^2/2 := by
    dsimp [M]
    nlinarith [le_abs_self (2*C-2*log (d₀/2)-b),abs_nonneg (2*C-2*log (d₀/2)-b)]
  linarith

private theorem pair_measurable (w : Parameter) :
    Measurable (fun x : Fin 2 → ℝ ↦ finLogLikelihood logDensity x w) :=
  Finset.measurable_fun_sum _ fun i _ ↦ (measurable_logDensity w).comp (measurable_pi_apply i)

private theorem pair_continuousOn (x : Fin 2 → ℝ) :
    ContinuousOn (finLogLikelihood logDensity x) domain :=
  continuousOn_finsetSum _ fun i _ ↦ continuousOn_logDensity (x i)

private theorem pair_eval_integral {p : Parameter} (hp : p ∈ domain) {g : ℝ → ℝ}
    (hg : Measurable g) (i : Fin 2) :
    (∫ x : Fin 2 → ℝ, g (x i) ∂(Measure.pi fun _ : Fin 2 ↦ law p)) = ∫ x, g x ∂law p := by
  letI := law_isProbabilityMeasure hp
  let h := measurePreserving_eval (fun _ : Fin 2 ↦ law p) i
  have hh := integral_map (μ := Measure.pi fun _ : Fin 2 ↦ law p)
    (φ := Function.eval i) (f := g) h.measurable.aemeasurable hg.aestronglyMeasurable
  rw [h.map_eq] at hh
  exact hh.symm

private theorem pair_truth_integral {p : Parameter} (hp : p ∈ domain) :
    (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p)) =
      2 * ∫ x, logDensity x p ∂law p := by
  letI := law_isProbabilityMeasure hp
  simp only [finLogLikelihood,Fin.sum_univ_two]
  have hi (i : Fin 2) : Integrable (fun x : Fin 2 → ℝ ↦ logDensity (x i) p)
      (Measure.pi fun _ : Fin 2 ↦ law p) :=
    (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable
      (integrable_logDensity_truth hp)
  rw [integral_add (hi 0) (hi 1),pair_eval_integral hp (measurable_logDensity p) 0,
    pair_eval_integral hp (measurable_logDensity p) 1,two_mul]

private theorem zero_pair_envelope {p : Parameter} (hp : p ∈ domain) (z : Fin 3 → EReal)
    (h : ∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p),
      ∀ C : ℝ, ∃ W ∈ 𝓝 z, ∀ w ∈ domain ∩ compactify ⁻¹' W, finLogLikelihood logDensity x w ≤ C) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x w ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨A,hA⟩ := two_point_ceiling
  let C := (∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p))-1
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn (measurable_const (a := C)) (integrable_const C) (integrable_pairUpper hp A)
    (pair_upper_bound hp hA) _ (by simp [C])
  filter_upwards [h] with x hx ε hε
  obtain ⟨W,hW,hb⟩ := hx C
  exact ⟨W,hW,fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩

private theorem finite_pair_envelope {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (hne : w ≠ p) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ compactify w ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ v ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x v ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨A,hA⟩ := two_point_ceiling
  obtain ⟨g,hm,hi,hb,hgap⟩ := finite_competitor_gap hp hw hne
  let G (x : Fin 2 → ℝ) := g (x 0)+g (x 1)
  have hI (i : Fin 2) : Integrable (fun x : Fin 2 → ℝ ↦ g (x i)) (Measure.pi fun _ : Fin 2 ↦ law p) := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) i).integrable_comp_of_integrable hi
  have hG : Integrable G (Measure.pi fun _ : Fin 2 ↦ law p) := (hI 0).add (hI 1)
  have hGgap : (∫ x, G x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
      ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
    unfold G
    rw [integral_add (hI 0) (hI 1),pair_eval_integral hp hm 0,pair_eval_integral hp hm 1,pair_truth_integral hp]
    linarith
  apply exists_integrable_neighborhood_envelope (fun v _ ↦ pair_measurable v) pair_continuousOn
    ((hm.comp (measurable_pi_apply 0)).add (hm.comp (measurable_pi_apply 1))) hG
    (integrable_pairUpper hp A) (pair_upper_bound hp hA) _ hGgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  have hLE : finLogLikelihood logDensity x w ≤ G x := by
    simp only [finLogLikelihood,Fin.sum_univ_two,G]
    linarith [hb (x 0),hb (x 1)]
  have hlt : finLogLikelihood logDensity x w < G x+ε := by linarith
  have h := (pair_continuousOn x w hw).eventually_lt_const hlt
  obtain ⟨V,hV,hv⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp h
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hV
  obtain ⟨U,hU,hwU,hUsub⟩ := compactify_nhds w hr
  refine ⟨U,hU.mem_nhds hwU,fun v hv' ↦ ?_⟩
  exact (hv ⟨hsub (hUsub hv'),hv'.1⟩).le

private theorem law_open_pos {p : Parameter} {S : Set ℝ} (hS : IsOpen S) (hne : S.Nonempty) :
    0 < law p S := by
  change 0 < volume.withDensity (fun x ↦ ENNReal.ofReal (density p x)) S
  rw [withDensity_apply _ hS.measurableSet,setLIntegral_pos_iff (density_measurable p).ennreal_ofReal]
  have he : Function.support (fun x ↦ ENNReal.ofReal (density p x)) = univ := by
    ext x
    simp [(ENNReal.ofReal_pos.mpr (density_pos p x)).ne']
  rw [he,univ_inter]
  exact hS.measure_pos volume hne

private theorem wall_pair_envelope {p : Parameter} (hp : p ∈ domain) {z : Fin 3 → EReal}
    {m d : ℝ} (hm : z 0 = (m:EReal)) (hd : z 1 = (d:EReal)) (hd0 : 0 < d)
    (hq : z 2 = ⊤ ∨ z 2 = ⊥) :
    ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin 2 ↦ law p) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 2 ↦ law p), ∀ w ∈ domain ∩ compactify ⁻¹' U,
        finLogLikelihood logDensity x w ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin 2 ↦ law p)) <
        ∫ x, finLogLikelihood logDensity x p ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  classical
  letI := law_isProbabilityMeasure hp
  obtain ⟨B,hB⟩ := two_point_ceiling
  obtain ⟨K,hK⟩ := scaled_peak_bounded
  let ν := Measure.pi fun _ : Fin 2 ↦ law p
  let S : Set ℝ := if z 2 = ⊤ then Ioi m else Iio m
  have hS : IsOpen S := by unfold S; split <;> first | exact isOpen_Ioi | exact isOpen_Iio
  have hSn : S.Nonempty := by unfold S; split <;> first | exact nonempty_Ioi | exact nonempty_Iio
  let A : Set (Fin 2 → ℝ) := Function.eval 0 ⁻¹' S
  have hA : MeasurableSet A := (measurable_pi_apply 0) hS.measurableSet
  have hprob : 0 < ν.real A := by
    have h := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 0).measure_preimage hS.measurableSet.nullMeasurableSet
    change ν A = law p S at h
    rw [measureReal_def,h]
    exact ENNReal.toReal_pos (law_open_pos (p := p) hS hSn).ne' (measure_ne_top _ _)
  let C := 2*K-2*log (d/2)
  let target := ∫ x : Fin 2 → ℝ, finLogLikelihood logDensity x p ∂ν
  let D := (|C|+|target|+1)/(ν.real A)
  have hD : 0 < D := by dsimp [D]; positivity
  let floor (x : Fin 2 → ℝ) := C-D*A.indicator (fun _ ↦ (1:ℝ)) x
  have hf : Measurable floor := measurable_const.sub (measurable_const.mul (measurable_const.indicator hA))
  have hi := (integrable_const (1:ℝ) (μ := ν)).indicator hA
  have hfi : Integrable floor ν := (integrable_const C).sub (hi.const_mul D)
  have hfint : ∫ x, floor x ∂ν = C-D*ν.real A := by
    unfold floor
    rw [integral_sub (integrable_const C) (hi.const_mul D),integral_const,probReal_univ,one_smul,
      integral_const_mul,integral_indicator hA,integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,
      mul_one,← measureReal_def]
  have hgap : ∫ x, floor x ∂ν < target := by
    rw [hfint]
    have hh : D*ν.real A = |C|+|target|+1 := by dsimp [D]; field_simp [hprob.ne']
    rw [hh]
    linarith [le_abs_self C,neg_abs_le target]
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hf hfi (integrable_pairUpper hp B) (pair_upper_bound hp hB) _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  by_cases hx : x ∈ A
  · have hx' : (z 2 = ⊤ ∧ m < x 0) ∨ (z 2 = ⊥ ∧ x 0 < m) := by
      change x 0 ∈ S at hx
      by_cases ht : z 2 = ⊤
      · exact Or.inl ⟨ht,by simpa [S,ht] using hx⟩
      · exact Or.inr ⟨hq.resolve_left ht,by simpa [S,ht] using hx⟩
    apply boundary_nhds
    exact ((tendsto_atBot.mp (wall_escape z hm hd hd0 x hx')) (floor x)).mono fun w hw ↦
      hw.trans (le_add_of_nonneg_right hε.le)
  · have hh : floor x = C := by simp [floor,Set.indicator_of_notMem hx]
    apply boundary_nhds
    filter_upwards [eventually_domain z,(coordinate_finite z 1 d hd).eventually
      (lt_mem_nhds (show d/2 < d by linarith))] with w hw hwd
    change d/2 < w 1*(1+|w 2|) at hwd
    have hl := log_le_log (show 0 < d/2 by positivity) hwd.le
    have h₀ := log_upper hK hw (x 0)
    have h₁ := log_upper hK hw (x 1)
    simp only [finLogLikelihood,Fin.sum_univ_two,hh,C]
    linarith

/-- Full-domain block Wald condition at every interior generalized-gamma
truth, including the normal seam. -/
theorem blockWald {p : Parameter} (hp : p ∈ domain) :
    BlockWaldCondition (law p) 2 compactify domain p logDensity := by
  refine ⟨fun w _ ↦ measurable_logDensity w,integrable_block_truth hp 2,?_⟩
  intro z hz
  by_cases htop : z 1 = ⊤
  · exact zero_pair_envelope hp z (ae_of_all _ fun x C ↦
      boundary_nhds ((tendsto_atBot.mp (infinite_scale_escape z htop x)) C))
  by_cases hneg : z 1 < 0
  · apply zero_pair_envelope hp z
    exact ae_of_all _ fun x C ↦ by
      apply boundary_nhds
      filter_upwards [eventually_domain z,(coordinate_tendsto z 1).eventually_lt_const hneg] with w hw hn
      have hs : 0 < w 1 := hw
      change ((w 1*(1+|w 2|):ℝ):EReal) < 0 at hn
      exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr (by positivity)) hn)
  by_cases hzero : z 1 = 0
  · apply zero_pair_envelope hp z
    filter_upwards [ae_pair_ne hp] with x hx C
    exact boundary_nhds ((tendsto_atBot.mp (zero_scale_escape z hzero x hx)) C)
  have hdpos : 0 < z 1 := lt_of_le_of_ne (le_of_not_gt hneg) (Ne.symm hzero)
  have hd : z 1 = ((z 1).toReal:EReal) :=
    (EReal.coe_toReal htop (ne_bot_of_gt ((EReal.bot_lt_coe (0:ℝ)).trans hdpos))).symm
  have hd0 : 0 < (z 1).toReal := EReal.coe_pos.mp (hd ▸ hdpos)
  by_cases hm : z 0 = ⊤ ∨ z 0 = ⊥
  · exact zero_pair_envelope hp z (ae_of_all _ fun x C ↦
      boundary_nhds ((tendsto_atBot.mp (location_escape z hd hd0 hm x)) C))
  have hm0 : z 0 = ((z 0).toReal:EReal) := (EReal.coe_toReal (not_or.mp hm).1 (not_or.mp hm).2).symm
  by_cases hq : z 2 = ⊤ ∨ z 2 = ⊥
  · exact wall_pair_envelope hp hm0 hd hd0 hq
  have hq0 : z 2 = ((z 2).toReal:EReal) := (EReal.coe_toReal (not_or.mp hq).1 (not_or.mp hq).2).symm
  let w : Parameter := WithLp.toLp 2 ![(z 0).toReal,(z 1).toReal/(1+|(z 2).toReal|),(z 2).toReal]
  have hw : w ∈ domain := by change 0 < (z 1).toReal/(1+|(z 2).toReal|); positivity
  have he : compactify w = z := by
    funext i
    fin_cases i
    · exact hm0.symm
    · change (((z 1).toReal/(1+|(z 2).toReal|)*(1+|(z 2).toReal|):ℝ):EReal) = z 1
      rw [div_mul_cancel₀ _ (by positivity)]
      exact hd.symm
    · exact hq0.symm
  have hne : w ≠ p := fun h ↦ hz (he.symm.trans (congrArg compactify h))
  rw [← he]
  exact finite_pair_envelope hp hw hne

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p) {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨V,hV,hpV,hsub⟩ := compactify_nhds p hε
  let A := Vᶜ
  have hA : IsCompact A := hV.isClosed_compl.isCompact
  have hne (z : A) : (z : Fin 3 → EReal) ≠ compactify p := by
    intro h
    exact z.prop (h.symm ▸ hpV)
  have h (z : A) := (blockWald hp).separates _ (hne z)
  choose U g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ domain ∩ compactify ⁻¹' U i)
    (fun i _ ↦ excludes_of_block_envelope_block_truth sample (by decide : 0 < 2)
      (measurable_logDensity p) (integrable_block_truth hp 2) (hm i) (hi i) (hb i) (hg i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hqA : compactify q ∈ A := by
    intro h
    exact (not_lt_of_ge hq.2) (hsub ⟨hq.1,h⟩)
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hqA)
  obtain ⟨hif,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hif,hq.1,hiU⟩⟩

/-- Consistency of all measurable in-probability maximizing sequences on
the full domain, without any family-specific envelope hypotheses. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p :=
  consistent_of_blockWald hp (by decide : 0 < 2) (blockWald hp) sample m hmax

end Asymptotics.GenGamma
