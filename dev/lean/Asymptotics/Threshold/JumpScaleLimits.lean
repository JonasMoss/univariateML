module

public import Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.JumpJoint
import Mathlib.MeasureTheory.Measure.Lebesgue.Integral
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Monotone scale roots and mixed-rate endpoint limits -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ}

/-- Continuous binary functions preserve convergence in probability. -/
private theorem scale_measure_binary {A B : ℕ → Ω → ℝ} {a b : ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ a))
    (hB : TendstoInMeasure P B atTop (fun _ ↦ b))
    {f : ℝ × ℝ → ℝ} (hf : ContinuousAt f (a,b))
    (hm : ∀ n, AEStronglyMeasurable (fun ω ↦ f (A n ω,B n ω)) P) :
    TendstoInMeasure P (fun n ω ↦ f (A n ω,B n ω)) atTop (fun _ ↦ f (a,b)) := by
  apply (exists_seq_tendstoInMeasure_atTop_iff hm).2
  intro ns hns
  obtain ⟨ns',hns',ha⟩ := (hA.comp hns.tendsto_atTop).exists_seq_tendsto_ae
  obtain ⟨ns'',hns'',hb⟩ := (hB.comp (hns.comp hns').tendsto_atTop).exists_seq_tendsto_ae
  refine ⟨ns' ∘ ns'',hns'.comp hns'',?_⟩
  filter_upwards [ha,hb] with ω hωa hωb
  exact hf.tendsto.comp ((hωa.comp hns''.tendsto_atTop).prodMk_nhds hωb)

omit [IsProbabilityMeasure P] in
/-- Vanishing error on a vanishing-probability exceptional event. -/
private theorem scale_measure_congr_bad {A B : ℕ → Ω → ℝ} {a : ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ a))
    (hbad : Tendsto (fun n ↦ P {ω | A n ω ≠ B n ω}) atTop (𝓝 0)) :
    TendstoInMeasure P B atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_norm] at hA ⊢
  intro ε hε
  have hh := (hA ε hε).add hbad
  simp only [add_zero] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases h : A n ω = B n ω
  · left
    simpa [h] using hw
  · exact Or.inr h

omit [IsProbabilityMeasure P] in
/-- A deterministic bound shrinking with a consistent input transfers
convergence in probability to zero. -/
private theorem scale_measure_bound {A B : ℕ → Ω → ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0))
    (h : ∀ᶠ n in atTop, ∀ ω, ‖B n ω‖ ≤ ‖A n ω‖) :
    TendstoInMeasure P B atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hA ⊢
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hA ε hε)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [h] with n hn
  exact measure_mono fun ω hw ↦ by
    simp only [mem_ofPred_eq,sub_zero] at hw ⊢
    exact hw.trans (hn ω)

omit [IsProbabilityMeasure P] in
/-- Multiplication by a tight sequence preserves a vanishing error. -/
private theorem scale_tight_mul_zero {A B : ℕ → Ω → ℝ}
    (hA : BoundedInProbability P A)
    (hB : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ A n ω * B n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hB ⊢
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R,hR,hT⟩ := hA (η/2) hhalf
  have hc : 0 < ε/(R+1) := by positivity
  filter_upwards [hT,(hB _ hc).eventually (Iio_mem_nhds hhalf)] with n hn hb
  calc
    _ ≤ P ({ω | R < ‖A n ω‖} ∪ {ω | ε/(R+1) ≤ ‖B n ω-0‖}) := by
      apply measure_mono
      intro ω hw
      by_contra h
      have ha : ‖A n ω‖ ≤ R := le_of_not_gt (fun ha ↦ h (Or.inl ha))
      have hh : ‖B n ω‖ < ε/(R+1) := by
        apply lt_of_not_ge
        intro hB
        exact h (Or.inr (by simpa using hB))
      have he : ‖A n ω * B n ω‖ < ε := by
        rw [norm_mul]
        calc
          _ ≤ (R+1)*‖B n ω‖ := mul_le_mul_of_nonneg_right (by linarith) (norm_nonneg _)
          _ < ε := by nlinarith [(lt_div_iff₀ (show 0 < R+1 by positivity)).mp hh]
      exact (not_lt_of_ge (by simpa using hw)) he
    _ ≤ _ := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hn hb
    _ = η := ENNReal.add_halves η

omit [IsProbabilityMeasure P] in
private theorem scale_endpoint_consistent {b : ℕ → Ω → ℝ} {θ : ℝ}
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ))) :
    TendstoInMeasure P b atTop (fun _ ↦ θ) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,_,hR⟩ := hb η hη
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [hR, ht.eventually (eventually_gt_atTop (R/ε))] with n hn ht
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖b n ω-θ‖ at hw
  change R < ‖(n:ℝ)*(b n ω-θ)‖
  rw [norm_mul,Real.norm_of_nonneg (Nat.cast_nonneg _)]
  exact ((div_lt_iff₀ hε).mp ht).trans_le (mul_le_mul_of_nonneg_left hw (Nat.cast_nonneg _))

private theorem scale_plugin_mean (sample : IIDSample P Q) (g : ℝ → ℝ → ℝ)
    {θ : ℝ} {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) (hg : Measurable (fun p : ℝ × ℝ ↦ g p.1 p.2))
    (hi : Integrable (g θ) Q) {C : ℝ}
    (hC : 0 ≤ C) (hLip : ∀ e x, |g e x-g θ x| ≤ C*|e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      g (b n ω) (sample.obs i ω)) atTop (fun _ ↦ ∫ x, g θ x ∂Q) := by
  let A : ℕ → Ω → ℝ := fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (b n ω) (sample.obs i ω)
  let B := empiricalMean sample (g θ)
  have hgm : Measurable (g θ) := hg.comp (measurable_const.prodMk measurable_id)
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      ((hbm n).prodMk (sample.law i).aemeasurable)).const_mul _
  have hBm (n : ℕ) : AEMeasurable (B n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)
  have hB : TendstoInMeasure P B atTop (fun _ ↦ ∫ x, g θ x ∂Q) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (hBm n).aestronglyMeasurable)
      (sample.empiricalMean_tendsto_ae hgm hi)
  have hb' : TendstoInMeasure P (fun n ω ↦ C*(b n ω-θ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hb ⊢
    intro ε hε
    have h := hb (ε/(C+1)) (by positivity)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change ε ≤ ‖C*(b n ω-θ)-0‖ at hw
    simp only [sub_zero,norm_mul,Real.norm_of_nonneg hC] at hw
    change ε/(C+1) ≤ ‖b n ω-θ‖
    apply (div_le_iff₀ (show 0 < C+1 by positivity)).2
    nlinarith [norm_nonneg (b n ω-θ)]
  have hAB : TendstoInMeasure P (fun n ω ↦ A n ω-B n ω) atTop (fun _ ↦ 0) := by
    apply scale_measure_bound hb'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    intro ω
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    simp only [A,B,empiricalMean,smul_eq_mul,← mul_sub,← Finset.sum_sub_distrib,norm_mul,
      Real.norm_of_nonneg (inv_nonneg.mpr hn'.le),Real.norm_of_nonneg hC,Real.norm_eq_abs]
    calc
      _ ≤ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
          |g (b n ω) (sample.obs i ω)-g θ (sample.obs i ω)| :=
        mul_le_mul_of_nonneg_left (by simpa only [← Real.norm_eq_abs] using (norm_sum_le
          (Finset.range n) (fun i ↦ g (b n ω) (sample.obs i ω)-g θ (sample.obs i ω)))) (by positivity)
      _ ≤ (n:ℝ)⁻¹ * ∑ _i ∈ Finset.range n, C*|b n ω-θ| :=
        mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hLip _ _) (by positivity)
      _ = _ := by simp [Finset.sum_const,nsmul_eq_mul,hn'.ne']
  have h := scale_measure_binary hAB hB (f := fun p ↦ p.1+p.2) (by fun_prop)
    (fun n ↦ (((hAm n).sub (hBm n)).add (hBm n)).aestronglyMeasurable)
  simpa only [sub_add_cancel,zero_add] using h

private theorem fraction_measurable (a t : ℝ) :
    Measurable (fun p : ℝ × ℝ ↦ scaleFraction a ((p.2-p.1)^2) t) := by
  unfold scaleFraction
  fun_prop

private theorem fraction_Lp (a t θ : ℝ) (ha : 0 < a) (ht : 0 < t)
    [IsProbabilityMeasure Q] :
    MemLp (fun x ↦ scaleFraction a ((x-θ)^2) t) 2 Q :=
  memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun _ ↦ scaleFraction_bounds ha (sq_nonneg _) ht)
    ((fraction_measurable a t).comp (measurable_const.prodMk measurable_id)).aestronglyMeasurable 2

private theorem fraction_secant_product {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (hu : 0 ≤ u) :
    scaleFraction a z t - scaleFraction a z u =
      (u-t) * (scaleFraction a z u * (1-scaleFraction a z t)/t) := by
  by_cases h : z = 0
  · simp [h,scaleFraction]
  have h1 : 0 < a*t+z := by positivity
  have h2 : 0 < a*u+z := by have := lt_of_le_of_ne hz (Ne.symm h); positivity
  unfold scaleFraction
  field_simp
  ring

private theorem fraction_nonneg_bounds {a z u : ℝ} (ha : 0 < a) (hz : 0 ≤ z) (hu : 0 ≤ u) :
    0 ≤ scaleFraction a z u ∧ scaleFraction a z u ≤ 1 := by
  by_cases h : u = 0
  · subst u
    by_cases hz' : z = 0
    · simp [hz',scaleFraction]
    · simp [scaleFraction,hz']
  · exact scaleFraction_bounds ha hz (lt_of_le_of_ne hu (Ne.symm h))

private theorem fraction_secant_product_bound {a z t u : ℝ} (ha : 0 < a)
    (hz : 0 ≤ z) (ht : 0 < t) (hu : 0 ≤ u) :
    |scaleFraction a z u * (1-scaleFraction a z t)/t -
      scaleFraction a z t * (1-scaleFraction a z t)/t| ≤ |u-t|/(t*t) := by
  obtain ⟨hv,hv'⟩ := scaleFraction_bounds ha hz ht
  obtain ⟨hw,hw'⟩ := fraction_nonneg_bounds ha hz hu
  have hd : 0 ≤ scaleFraction a z u * (1-scaleFraction a z t) := by positivity
  have hd' : scaleFraction a z u * (1-scaleFraction a z t) ≤ 1 := by nlinarith
  have hdiff : |scaleFraction a z u-scaleFraction a z t| ≤ |u-t|/t := by
    rw [abs_sub_comm, fraction_secant_product ha hz ht hu, abs_mul,
      abs_of_nonneg (div_nonneg hd ht.le), ← mul_div_assoc]
    apply div_le_div_of_nonneg_right _ ht.le
    exact mul_le_of_le_one_right (abs_nonneg _) hd'
  rw [← sub_div,← sub_mul,abs_div,abs_mul,abs_of_pos ht,abs_of_nonneg (by linarith : 0 ≤ 1-scaleFraction a z t)]
  calc
    _ ≤ |scaleFraction a z u-scaleFraction a z t|/t := by
      apply div_le_div_of_nonneg_right _ ht.le
      exact mul_le_of_le_one_right (abs_nonneg _) (by linarith)
    _ ≤ (|u-t|/t)/t := div_le_div_of_nonneg_right hdiff ht.le
    _ = _ := by ring

private theorem scale_score_clt (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (h2 : MemLp g 2 Q) (hm : ∫ x, g x ∂Q = 0) :
    TendstoInDistribution (normalizedScore sample g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;Q].toNNReal) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let X : ℕ → Ω → ℝ := fun i ω ↦ g (sample.obs i ω)
  have hmean : (∫ ω, X 0 ω ∂P) = 0 :=
    ((sample.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hv : Var[X 0; P] = Var[g; Q] := by
    change Var[g ∘ sample.obs 0; P] = _
    rw [← variance_map hg.aemeasurable (sample.law 0).aemeasurable, (sample.law 0).map_eq]
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 Var[g;Q].toNNReal) := ⟨measurable_id.aemeasurable, by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((sample.law 0).memLp_comp h2)
    (sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg))
    (fun i ↦ (sample.identDistrib i 0).comp hg)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, X k ω -
      (n : ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,smul_eq_mul]

private theorem general_fraction_measurable (r : ℝ → ℝ) (hr : Measurable r) (a t : ℝ) :
    Measurable (fun p : ℝ × ℝ ↦ scaleFraction a (r (p.2-p.1)) t) := by
  unfold scaleFraction
  fun_prop

private theorem general_fraction_Lp (r : ℝ → ℝ) (hr : Measurable r) (hr0 : ∀ x, 0 ≤ r x)
    (a t θ : ℝ) (ha : 0 < a) (ht : 0 < t) [IsProbabilityMeasure Q] :
    MemLp (fun x ↦ scaleFraction a (r (x-θ)) t) 2 Q :=
  memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun _ ↦ scaleFraction_bounds ha (hr0 _) ht)
    ((general_fraction_measurable r hr a t).comp (measurable_const.prodMk measurable_id)).aestronglyMeasurable 2

private theorem general_fraction_crossing (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) {a t l θ : ℝ} (ha : 0 < a) (ht : 0 < t) (hl : 0 < l)
    (hlt : l < t) [IsProbabilityMeasure Q] (hpos : ∀ᵐ x ∂Q, 0 < r (x-θ)) :
    (∫ x, scaleFraction a (r (x-θ)) t ∂Q) <
      ∫ x, scaleFraction a (r (x-θ)) l ∂Q := by
  have hi := (general_fraction_Lp (Q:=Q) r hr hr0 a t θ ha ht).integrable (by norm_num)
  have hj := (general_fraction_Lp (Q:=Q) r hr hr0 a l θ ha hl).integrable (by norm_num)
  have h : ∀ᵐ x ∂Q, 0 < scaleFraction a (r (x-θ)) l -
      scaleFraction a (r (x-θ)) t := by
    filter_upwards [hpos] with x hx
    exact sub_pos.mpr (scaleFraction_strict ha hx hl hlt)
  have hI : 0 < ∫ x, scaleFraction a (r (x-θ)) l - scaleFraction a (r (x-θ)) t ∂Q := by
    apply (integral_pos_iff_support_of_nonneg_ae (h.mono fun x hx ↦ hx.le) (hj.sub hi)).2
    have he : Function.support (fun x ↦ scaleFraction a (r (x-θ)) l -
      scaleFraction a (r (x-θ)) t) =ᵐ[Q] univ :=
      ae_eq_univ.mpr (h.mono fun x hx ↦ hx.ne')
    rw [measure_congr he,measure_univ]
    norm_num
  rw [integral_sub hj hi] at hI
  linarith

private theorem general_fraction_plugin_mean (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) (sample : IIDSample P Q)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t)
    {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) {L : ℝ} (hL : 0 ≤ L)
    (hLip : ∀ e x, |scaleFraction a (r (x-e)) t-scaleFraction a (r (x-θ)) t| ≤ L * |e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      scaleFraction a (r (sample.obs i ω-b n ω)) t)
      atTop (fun _ ↦ ∫ x, scaleFraction a (r (x-θ)) t ∂Q) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact scale_plugin_mean sample (fun e x ↦ scaleFraction a (r (x-e)) t) hb hbm
    (general_fraction_measurable r hr a t)
    ((general_fraction_Lp r hr hr0 a t θ ha ht).integrable (by norm_num)) hL hLip

private theorem general_fraction_product_plugin_mean (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) (sample : IIDSample P Q)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t)
    {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) {L : ℝ} (hL : 0 ≤ L)
    (hLip : ∀ e x, |scaleFraction a (r (x-e)) t-scaleFraction a (r (x-θ)) t| ≤ L * |e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      scaleFraction a (r (sample.obs i ω-b n ω)) t *
      (1-scaleFraction a (r (sample.obs i ω-b n ω)) t)/t)
      atTop (fun _ ↦ ∫ x, scaleFraction a (r (x-θ)) t *
        (1-scaleFraction a (r (x-θ)) t)/t ∂Q) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let g := fun e x ↦ scaleFraction a (r (x-e)) t
  have hm : Measurable (fun p : ℝ × ℝ ↦ g p.1 p.2*(1-g p.1 p.2)/t) :=
    ((general_fraction_measurable r hr a t).mul (measurable_const.sub
      (general_fraction_measurable r hr a t))).div_const _
  have hLp := general_fraction_Lp (Q:=Q) r hr hr0 a t θ ha ht
  have hi : Integrable (fun x ↦ g θ x*(1-g θ x)/t) Q := by
    have h := (hLp.integrable (by norm_num)).sub hLp.integrable_sq
    convert h.div_const t using 1
    ext x
    dsimp [g]
    ring
  apply scale_plugin_mean sample (fun e x ↦ g e x*(1-g e x)/t) hb hbm hm hi
    (C := L/t) (by positivity)
  intro e x
  let A := g e x
  let B := g θ x
  have hA : 0 ≤ A ∧ A ≤ 1 := scaleFraction_bounds ha (hr0 _) ht
  have hB : 0 ≤ B ∧ B ≤ 1 := scaleFraction_bounds ha (hr0 _) ht
  have hh : |1-A-B| ≤ 1 := abs_le.mpr ⟨by linarith [hA.2,hB.2],by linarith [hA.1,hB.1]⟩
  change |A*(1-A)/t-B*(1-B)/t| ≤ L/t * |e-θ|
  rw [← sub_div,show A*(1-A)-B*(1-B) = (A-B)*(1-A-B) by ring,
    abs_div,abs_mul,abs_of_pos ht]
  calc
    _ ≤ |A-B|/t := div_le_div_of_nonneg_right
      (mul_le_of_le_one_right (abs_nonneg _) hh) ht.le
    _ ≤ (L * |e-θ|)/t := div_le_div_of_nonneg_right (hLip e x) ht.le
    _ = _ := by ring

/-- Monotone scale-root expansion in a positive chart. Both the squared
scale for half-t and the original scale for Pareto II are instances. -/
theorem scale_chart_root_linearization (sample : IIDSample P Q)
    (res : ℝ → ℝ) (hres : Measurable res) (hres0 : ∀ x, 0 ≤ res x)
    (chart invchart factor : ℝ → ℝ)
    (hcchart : Continuous chart) (hc_inv : Continuous invchart) (hfactor : Continuous factor)
    (hchart0 : ∀ s, 0 ≤ chart s) (hchart_pos : ∀ s > 0, 0 < chart s)
    (hinv : ∀ s > 0, invchart (chart s) = s)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (hfactor_pos : 0 < factor σ)
    (hchart_diff : ∀ s > 0, chart s-chart σ = (s-σ)*factor s)
    (hLip : ∀ t > 0, ∃ L ≥ 0, ∀ e x,
      |scaleFraction a (res (x-e)) t-scaleFraction a (res (x-θ)) t| ≤ L*|e-θ|)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, 0 < res (x-θ))
    (hmean : (∫ x, scaleFraction a (res (x-θ)) (chart σ) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a (res (x-θ)) (chart σ) *
      (1-scaleFraction a (res (x-θ)) (chart σ)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a (res (sample.obs i ω-b n ω))
        (chart (m.estimate n ω))) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ ((d/(chart σ))*factor σ)⁻¹ *
        (scaleFraction a (res (x-θ)) (chart σ)-c)) n ω) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let t := chart σ
  have ht : 0 < t := hchart_pos σ hσ
  obtain ⟨L,hL,hLipT⟩ := hLip t ht
  let M := m.estimate
  let u : ℕ → Ω → ℝ := fun n ω ↦ chart (M n ω)
  let z : (n : ℕ) → Ω → Fin n → ℝ := fun n ω i ↦ res (sample.obs i ω-b n ω)
  let v (n : ℕ) (ω : Ω) (i : ℕ) (s : ℝ) := scaleFraction a (res (sample.obs i ω-b n ω)) s
  have hbcons := scale_endpoint_consistent hb
  have hroot' : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧ (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)})
        atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hroot
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hm
    apply hw
    refine ⟨hchart_pos _ hm.1,fun i ↦ hres0 _,?_⟩
    rw [← hm.2]
    exact Fin.sum_univ_eq_sum_range (fun i ↦ scaleFraction a (res (sample.obs i ω-b n ω)) (u n ω)) n
  have huc : Consistent P u t := by
    apply scale_root_consistency_of_signs z u ha ht hroot'
    · intro l hl hlt
      refine ⟨∫ x, scaleFraction a (res (x-θ)) l ∂Q,?_,?_⟩
      · rw [← hmean]
        exact general_fraction_crossing res hres hres0 ha ht hl hlt hpos
      · obtain ⟨L',hL',hLip'⟩ := hLip l hl
        have h := general_fraction_plugin_mean res hres hres0 sample ha hl hbcons hbm hL' hLip'
        convert h using 2 with n
        ext ω
        rw [div_eq_inv_mul]
        congr 1
        exact Fin.sum_univ_eq_sum_range (fun i ↦ v n ω i l) n
    · intro r hr
      refine ⟨∫ x, scaleFraction a (res (x-θ)) r ∂Q,?_,?_⟩
      · rw [← hmean]
        exact general_fraction_crossing res hres hres0 ha (ht.trans hr) ht hr hpos
      · obtain ⟨L',hL',hLip'⟩ := hLip r (ht.trans hr)
        have h := general_fraction_plugin_mean res hres hres0 sample ha (ht.trans hr) hbcons hbm hL' hLip'
        convert h using 2 with n
        ext ω
        rw [div_eq_inv_mul]
        congr 1
        exact Fin.sum_univ_eq_sum_range (fun i ↦ v n ω i r) n
  have hum (n : ℕ) : AEMeasurable (u n) P := hcchart.measurable.comp_aemeasurable (m.measurable_estimate n).aemeasurable
  have hMc : Consistent P M σ := by
    have h := scale_measure_binary huc huc (f := fun p ↦ invchart p.1)
      (hc_inv.comp continuous_fst).continuousAt
      (fun n ↦ (hc_inv.measurable.comp_aemeasurable (hum n)).aestronglyMeasurable)
    rw [show invchart t = σ from hinv σ hσ] at h
    apply scale_measure_congr_bad h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hroot
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hh
    exact hw (hinv _ hh.1)
  let D : ℕ → Ω → ℝ := fun n ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
    v n ω i (u n ω)*(1-v n ω i t)/t
  let W : ℕ → Ω → ℝ := fun n ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
    v n ω i t*(1-v n ω i t)/t
  have hv (n i : ℕ) : AEMeasurable (fun ω ↦ v n ω i t) P :=
    (general_fraction_measurable res hres a t).comp_aemeasurable ((hbm n).prodMk (sample.law i).aemeasurable)
  have hvu (n i : ℕ) : AEMeasurable (fun ω ↦ v n ω i (u n ω)) P := by
    have hz' := hres.comp_aemeasurable ((sample.law i).aemeasurable.sub (hbm n))
    unfold v scaleFraction
    exact hz'.div (((hum n).const_mul a).add hz')
  have hDm (n : ℕ) : AEMeasurable (D n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((hvu n i).mul (aemeasurable_const.sub (hv n i))).div_const t).const_mul _
  have hWm (n : ℕ) : AEMeasurable (W n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((hv n i).mul (aemeasurable_const.sub (hv n i))).div_const t).const_mul _
  have hW : TendstoInMeasure P W atTop (fun _ ↦ d/t) := by
    have h := general_fraction_product_plugin_mean res hres hres0 sample ha ht hbcons hbm hL hLipT
    rw [integral_div,hmom] at h
    exact h
  have hdt : TendstoInMeasure P (fun n ω ↦ (u n ω-t)/(t*t)) atTop (fun _ ↦ 0) := by
    have h := scale_measure_binary huc huc (f := fun p ↦ (p.1-t)/(t*t)) (by fun_prop)
      (fun n ↦ (((hum n).sub_const t).div_const _).aestronglyMeasurable)
    simpa using h
  have hDW : TendstoInMeasure P (fun n ω ↦ D n ω-W n ω) atTop (fun _ ↦ 0) := by
    apply scale_measure_bound hdt
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    intro ω
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    simp only [D,W,← mul_sub,← Finset.sum_sub_distrib,norm_mul,
      Real.norm_of_nonneg (inv_nonneg.mpr hn'.le),Real.norm_eq_abs,abs_div,
      abs_of_pos (mul_pos ht ht)]
    calc
      _ ≤ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
          |v n ω i (u n ω)*(1-v n ω i t)/t-v n ω i t*(1-v n ω i t)/t| :=
        mul_le_mul_of_nonneg_left (by simpa only [← Real.norm_eq_abs] using
          (norm_sum_le (Finset.range n) (fun i ↦
            v n ω i (u n ω)*(1-v n ω i t)/t-v n ω i t*(1-v n ω i t)/t))) (by positivity)
      _ ≤ (n:ℝ)⁻¹ * ∑ _i ∈ Finset.range n, |u n ω-t|/(t*t) :=
        mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦
          fraction_secant_product_bound ha (hres0 _) ht (hchart0 _)) (by positivity)
      _ = _ := by simp [Finset.sum_const,nsmul_eq_mul,hn'.ne']
  have hD : TendstoInMeasure P D atTop (fun _ ↦ d/t) := by
    have h := scale_measure_binary hDW hW (f := fun p ↦ p.1+p.2) (by fun_prop)
      (fun n ↦ (((hDm n).sub (hWm n)).add (hWm n)).aestronglyMeasurable)
    simpa only [sub_add_cancel,zero_add] using h
  let C : ℕ → Ω → ℝ := fun n ω ↦ D n ω*factor (M n ω)
  let C0 := (d/t)*factor σ
  have hC0 : 0 < C0 := by dsimp [C0]; positivity
  have hCm (n : ℕ) : AEMeasurable (C n) P :=
    (hDm n).mul (hfactor.measurable.comp_aemeasurable (m.measurable_estimate n).aemeasurable)
  have hC : TendstoInMeasure P C atTop (fun _ ↦ C0) :=
    scale_measure_binary hD hMc (f := fun p ↦ p.1*factor p.2) (by fun_prop)
      (fun n ↦ (hCm n).aestronglyMeasurable)
  let K : ℕ → Ω → ℝ := fun n ω ↦ (C n ω)⁻¹
  let K0 := C0⁻¹
  have hK : TendstoInMeasure P K atTop (fun _ ↦ K0) := by
    have h := scale_measure_binary hC hC (f := fun p ↦ p.1⁻¹)
      (continuousAt_fst.inv₀ hC0.ne') (fun n ↦ (hCm n).inv.aestronglyMeasurable)
    exact h
  have hKm (n : ℕ) : AEMeasurable (K n) P := (hCm n).inv
  let g : ℝ → ℝ := fun x ↦ scaleFraction a (res (x-θ)) t-c
  let B := normalizedScore sample g
  let A : ℕ → Ω → ℝ := fun n ω ↦ (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n,
    (v n ω i t-scaleFraction a (res (sample.obs i ω-θ)) t)
  have hgm : Measurable g := ((general_fraction_measurable res hres a t).comp
    (measurable_const.prodMk measurable_id)).sub_const _
  have hLp := (general_fraction_Lp (Q:=Q) res hres hres0 a t θ ha ht).sub (memLp_const c)
  have hg0 : ∫ x, g x ∂Q = 0 := by
    dsimp [g]
    rw [integral_sub ((general_fraction_Lp (Q:=Q) res hres hres0 a t θ ha ht).integrable (by norm_num))
      (integrable_const _),hmean]
    simp
  have hBt := boundedInProbability_of_limit (scale_score_clt sample g hgm hLp hg0)
  have hBm (n : ℕ) : AEMeasurable (B n) P := by
    unfold B normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hv n i).sub
      (((general_fraction_measurable res hres a t).comp (measurable_const.prodMk measurable_id)).comp_aemeasurable
        (sample.law i).aemeasurable)).const_mul _
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) := by
    have h := jump_score_perturbation sample (fun e x ↦ scaleFraction a (res (x-e)) t)
      θ b (fun _ ↦ L) measurable_const (integrable_const _) (fun _ ↦ hL)
      (fun x e ↦ by rw [Real.norm_eq_abs,mul_comm]; exact hLipT e x) hb
    simpa only [A,v,smul_eq_mul] using h
  have hKdiff : TendstoInMeasure P (fun n ω ↦ K n ω-K0) atTop (fun _ ↦ 0) := by
    have h := scale_measure_binary hK hK (f := fun p ↦ p.1-K0) (by fun_prop)
      (fun n ↦ ((hKm n).sub_const K0).aestronglyMeasurable)
    simpa using h
  have hE1 := scale_tight_mul_zero hBt hKdiff
  have hE2 := scale_measure_binary hK hA (f := fun p ↦ p.1*p.2) (by fun_prop)
    (fun n ↦ ((hKm n).mul (hAm n)).aestronglyMeasurable)
  simp only [mul_zero] at hE2
  have hE := scale_measure_binary hE1 hE2 (f := fun p ↦ p.1+p.2) (by fun_prop)
    (fun n ↦ (((hBm n).mul ((hKm n).sub_const K0)).add
      ((hKm n).mul (hAm n))).aestronglyMeasurable)
  simp only [add_zero] at hE
  have hCbad : Tendsto (fun n ↦ P {ω | C n ω = 0}) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp hC) C0 hC0
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change C n ω = 0 at hw
    change C0 ≤ ‖C n ω-C0‖
    rw [hw,zero_sub,norm_neg,Real.norm_of_nonneg hC0.le]
  refine ⟨hMc,?_⟩
  apply scale_measure_congr_bad hE
  have hbad := hroot.add hCbad
  simp only [add_zero] at hbad
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra hh
  have hr : 0 < M n ω ∧ (∑ i ∈ Finset.range n, v n ω i (u n ω)) = (n:ℝ)*c :=
    not_not.mp (fun h ↦ hh (Or.inl h))
  have hCne : C n ω ≠ 0 := fun h ↦ hh (Or.inr h)
  have hsum : (∑ i ∈ Finset.range n, v n ω i t)- (n:ℝ)*c =
      (u n ω-t)* ∑ i ∈ Finset.range n, v n ω i (u n ω)*(1-v n ω i t)/t := by
    rw [← hr.2,← Finset.sum_sub_distrib,Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦ fraction_secant_product ha (hres0 _) ht (hchart0 _)
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
  have hsn := Real.sqrt_pos.mpr hn'
  have hAB : B n ω+A n ω = (Real.sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, v n ω i t)-(n:ℝ)*c) := by
    simp only [B,A,g,normalizedScore,smul_eq_mul,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  have hlin : rootNError M σ n ω = K n ω*(B n ω+A n ω) := by
    rw [hAB,hsum]
    have hc : C n ω = (n:ℝ)⁻¹ * (∑ i ∈ Finset.range n,
      v n ω i (u n ω)*(1-v n ω i t)/t)*factor (M n ω) := rfl
    rw [rootNError,smul_eq_mul]
    change _ = (C n ω)⁻¹ * _
    have hsq := Real.sq_sqrt hn'.le
    have he : Real.sqrt n*(M n ω-σ)*C n ω =
      (Real.sqrt (n:ℝ))⁻¹ * ((u n ω-t)*∑ i ∈ Finset.range n,
        v n ω i (u n ω)*(1-v n ω i t)/t) := by
      rw [hc,show u n ω-t = (M n ω-σ)*factor (M n ω) from hchart_diff _ hr.1]
      have hcoef : Real.sqrt (n:ℝ)*(n:ℝ)⁻¹ = (Real.sqrt (n:ℝ))⁻¹ := by
        field_simp
        exact hsq
      calc
        _ = (Real.sqrt (n:ℝ)*(n:ℝ)⁻¹) * ((M n ω-σ)*factor (M n ω) *
          ∑ i ∈ Finset.range n, v n ω i (u n ω)*(1-v n ω i t)/t) := by ring
        _ = _ := by rw [hcoef]
    calc
      _ = (C n ω)⁻¹ * (Real.sqrt n*(M n ω-σ)*C n ω) := by field_simp
      _ = _ := by rw [he]
  have hscore : normalizedScore sample (fun x ↦ K0*g x) n ω = K0*B n ω := by
    simp only [B,normalizedScore,smul_eq_mul,← Finset.mul_sum]
    ring
  apply hw
  change B n ω*(K n ω-K0)+K n ω*A n ω =
    rootNError M σ n ω-normalizedScore sample (fun x ↦ K0*g x) n ω
  rw [hlin,hscore]
  ring

/-- The squared-scale monotone root has the same influence expansion at
a known endpoint or at any rate-n tight plug-in endpoint. -/
theorem squared_scale_root_linearization (sample : IIDSample P Q)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, x ≠ θ)
    (hmean : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) *
      (1-scaleFraction a ((x-θ)^2) (σ^2)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ/(2*d)) *
        (scaleFraction a ((x-θ)^2) (σ^2)-c)) n ω) atTop (fun _ ↦ 0) := by
  have h := scale_chart_root_linearization sample (fun y ↦ y^2) (by fun_prop) (fun _ ↦ sq_nonneg _)
    (fun s ↦ s^2) Real.sqrt (fun s ↦ s+σ) (by fun_prop) Real.continuous_sqrt (by fun_prop)
    (fun _ ↦ sq_nonneg _) (fun _ hs ↦ sq_pos_of_pos hs)
    (fun s hs ↦ Real.sqrt_sq hs.le) ha hσ hd (by positivity)
    (fun s _ ↦ by ring)
    (fun t ht ↦ ⟨2*(1+(a*t)⁻¹),by positivity,fun e x ↦ by
      have h := scaleFraction_squared_lipschitz (y:=x-e) (v:=x-θ) ha ht
      rw [show x-e-(x-θ) = -(e-θ) by ring,abs_neg,mul_comm] at h
      exact h⟩)
    b hbm hb m (hpos.mono fun x hx ↦ sq_pos_of_ne_zero (sub_ne_zero.mpr hx)) hmean hmom hroot
  have he : ((d/σ^2)*(σ+σ))⁻¹ = σ/(2*d) := by field_simp; ring
  simpa only [he] using h

omit [IsProbabilityMeasure P] in
/-- Finite-sample maximization implies the held-shape scale equation
with probability tending to one, at any specified endpoint sequence. -/
theorem squared_scale_root_of_max {a k : ℝ} (ha : 0 < a) (hk : 0 < k)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        k*Real.log (1+(sample.obs i ω-b n ω)^2/(a*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*(1/(2*k)))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hm
  apply hw
  refine ⟨hm.1,?_⟩
  have h := scaleFraction_max_root (Finset.range n) (fun i ↦ (sample.obs i ω-b n ω)^2)
    (a:=a) (k:=k) (s:=m.estimate n ω) 2 ha hm.1 (fun i _ ↦ sq_nonneg _) hm.2
  simp only [Nat.cast_ofNat,Finset.card_range] at h
  have hk' : 0 < 2*k := by positivity
  -- Rewrite the root as a quotient by the positive multiplier.
  rw [mul_one_div]
  apply (eq_div_iff hk'.ne').2
  nlinarith

private theorem exp_positive_ae {α : ℝ} (hα : 0 < α) :
    ∀ᵐ y ∂expMeasure α, 0 < y := by
  let := isProbabilityMeasure_expMeasure hα
  rw [ae_iff]
  have hz : cdf (expMeasure α) 0 = 0 := by simp [cdf_expMeasure_eq hα]
  rw [cdf_eq_real,measureReal_def,ENNReal.toReal_eq_zero_iff] at hz
  rw [show {y : ℝ | ¬0 < y} = Iic 0 by ext y; simp]
  exact hz.resolve_right (measure_ne_top _ _)

private theorem exp_laplace_moment {α k : ℝ} (hα : 0 < α) (hk : 0 < k) :
    (∫ y, Real.exp (-k*y) ∂expMeasure α) = α/(α+k) := by
  change (∫ y, Real.exp (-k*y) ∂volume.withDensity (fun x ↦ ENNReal.ofReal (gammaPDFReal 1 α x))) = _
  rw [integral_withDensity_eq_integral_toReal_smul
    ((measurable_gammaPDFReal _ _).ennreal_ofReal) (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg zero_lt_one hα _),smul_eq_mul]
  have he (y : ℝ) : gammaPDFReal 1 α y * Real.exp (-k*y) =
      (Ici (0:ℝ)).indicator (fun y ↦ α*Real.exp (-(α+k)*y)) y := by
    by_cases hy : 0 ≤ y
    · rw [gammaPDFReal,ite_eq_left hy,indicator_of_mem hy]
      simp only [Real.rpow_one,Real.Gamma_one,div_one,sub_self,Real.rpow_zero,mul_one,mul_assoc,← Real.exp_add]
      congr 2
      ring
    · rw [gammaPDFReal,ite_eq_right hy,indicator_of_notMem (fun h ↦ hy h),zero_mul]
  simp_rw [he]
  rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,integral_const_mul,
    integral_exp_mul_Ioi (by linarith : -(α+k)<0)]
  simp only [mul_zero,Real.exp_zero,div_eq_mul_inv,inv_neg]
  ring

/-- Two estimators with the same influence expansion are root-n equivalent. -/
theorem jump_scale_expansions_equivalent (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (m₀ m₁ : EstimatorSequence Ω ℝ) (σ : ℝ)
    (h₀ : TendstoInMeasure P (fun n ω ↦ rootNError m₀.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0))
    (h₁ : TendstoInMeasure P (fun n ω ↦ rootNError m₁.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  have hscore (n : ℕ) : AEMeasurable (normalizedScore sample g n) P := by
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)
  have hmeas (m : EstimatorSequence Ω ℝ) (n : ℕ) :
      AEMeasurable (fun ω ↦ rootNError m.estimate σ n ω-normalizedScore sample g n ω) P :=
    (((m.measurable_estimate n).aemeasurable.sub_const σ).const_mul _).sub (hscore n)
  have h := scale_measure_binary h₁ h₀ (f := fun p ↦ p.1-p.2) (by fun_prop)
    (fun n ↦ ((hmeas m₁ n).sub (hmeas m₀ n)).aestronglyMeasurable)
  simp only [sub_zero] at h
  refine h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [rootNError,smul_eq_mul]
  ring

/-- Scalar CLT transfer for a measurable influence expansion. -/
theorem jump_scale_influence_marginal (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (h2 : MemLp g 2 Q) (hm : ∫ x, g x ∂Q = 0)
    (m : EstimatorSequence Ω ℝ) (σ : ℝ)
    (hexp : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;Q].toNNReal) :=
  limit_of_sub_tendstoInMeasure (scale_score_clt sample g hg h2 hm)
    (fun n ↦ ((m.measurable_estimate n).aemeasurable.sub_const σ).const_mul _) hexp

end Asymptotics.Threshold
end
