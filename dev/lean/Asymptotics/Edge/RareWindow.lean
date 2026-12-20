module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Distributions.Poisson.PoissonLimitThm
public import Mathlib.Probability.Independence.InfinitePi
public import Mathlib.Probability.Moments.Variance
import Mathlib.Probability.Independence.Integration
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Bounds
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.MeanInequalities
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false

/-! # Rare-window events and ordinary score products

`Threshold.scoreChar` is the characteristic factor of an ordinary
root-n score. A window event depends on all observations only through
marks that vanish off a rare set. The exact finite-n bound
`rare_window_mixed_bound` gives the product limit `rare_window_mixed_limit`
for any bounded multiplicative test whose rare-set oscillation vanishes. For
the characteristic factors of an L² score the oscillation is controlled by
the expected number of rare hits (`scoreChar_oscillation`), giving
`score_window_mixed`. -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

@[expose] noncomputable def scoreChar (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) : ℂ :=
  Complex.exp ((↑((Real.sqrt (n : ℝ))⁻¹ * ⟪s x, u⟫) : ℂ) * Complex.I)

theorem scoreChar_measurable (u : E) {s : ℝ → E} (hs : Measurable s) (n : ℕ) :
    Measurable (scoreChar u s n) := by unfold scoreChar; fun_prop

theorem scoreChar_norm (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) :
    ‖scoreChar u s n x‖ = 1 := by
  simp [scoreChar, Complex.norm_exp]

theorem scoreChar_bound (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) :
    ‖scoreChar u s n x - 1‖ ≤ (Real.sqrt (n : ℝ))⁻¹ * ‖u‖ * ‖s x‖ := by
  unfold scoreChar
  rw [mul_comm _ Complex.I]
  refine (Real.norm_exp_I_mul_ofReal_sub_one_le).trans ?_
  rw [norm_mul, Real.norm_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _))]
  calc
    _ ≤ (Real.sqrt (n : ℝ))⁻¹ * (‖s x‖ * ‖u‖) :=
      mul_le_mul_of_nonneg_left (norm_inner_le_norm _ _) (by positivity)
    _ = _ := by ring

theorem scoreChar_prod (sample : IIDSample P ν) (u : E) (s : ℝ → E)
    (n : ℕ) (ω : Ω) :
    (∏ i : Fin n, scoreChar u s n (sample.obs i ω)) =
      Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ) * Complex.I) := by
  rw [normalizedScore_eq_fin, finNormalizedScore, real_inner_smul_left, sum_inner]
  simp only [scoreChar, ← Complex.exp_sum, Finset.mul_sum, Complex.ofReal_sum,
    Complex.ofReal_mul, Finset.sum_mul]

theorem scoreChar_integrable [IsProbabilityMeasure ν] (u : E) {s : ℝ → E}
    (hs : Measurable s) (n : ℕ) : Integrable (scoreChar u s n) ν :=
  ⟨(scoreChar_measurable u hs n).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (ae_of_all _ fun x ↦ (scoreChar_norm u s n x).le)⟩

theorem scoreChar_unrestricted (sample : IIDSample P ν) (u : E) {s : ℝ → E}
    (hs : Measurable s) (n : ℕ) :
    (∫ x, scoreChar u s n x ∂ν)^n =
      ∫ ω, Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ)*Complex.I) ∂P := by
  simp_rw [← scoreChar_prod]
  rw [(sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable)
    (fun _ ↦ (scoreChar_measurable u hs n).aestronglyMeasurable)]
  have he (i : Fin n) : (∫ ω, scoreChar u s n (sample.obs i ω) ∂P) =
      ∫ x, scoreChar u s n x ∂ν :=
    (sample.law i).integral_comp (scoreChar_measurable u hs n).aestronglyMeasurable
  simp_rw [he]
  simp

theorem sqrt_inv_tendsto : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) := by
  apply Tendsto.inv_tendsto_atTop
  exact Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop

theorem scoreChar_mean_tendsto [IsProbabilityMeasure ν] (u : E) {s : ℝ → E}
    (hs : Measurable s) : Tendsto (fun n ↦ ∫ x, scoreChar u s n x ∂ν) atTop (𝓝 1) := by
  have h : Tendsto (fun n ↦ ∫ x, scoreChar u s n x ∂ν) atTop
      (𝓝 (∫ _ : ℝ, (1 : ℂ) ∂ν)) := by
    apply tendsto_integral_filter_of_norm_le_const
    · exact Eventually.of_forall fun n ↦ (scoreChar_measurable u hs n).aestronglyMeasurable
    · exact ⟨1, Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦ (scoreChar_norm u s n x).le⟩
    · apply ae_of_all
      intro x
      have h' := (sqrt_inv_tendsto.mul_const ⟪s x, u⟫)
      rw [zero_mul] at h'
      have hc := (Complex.continuous_ofReal.continuousAt.tendsto.comp h').mul_const Complex.I
      have he := Complex.continuous_exp.continuousAt.tendsto.comp hc
      simpa [scoreChar, Function.comp_def] using he
  simpa using h

end Asymptotics.Threshold

namespace Asymptotics.Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- The product of bounded complex marks from the first k observations,
with a threshold test on the sum over all n observations. -/
noncomputable def windowProduct (s : IIDSample P ν) (w : ℝ → ℝ) (g : ℝ → ℂ)
    (n k : ℕ) (t : ℝ) (ω : Ω) : ℂ :=
  {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)}.indicator
    (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω

theorem windowProduct_aemeasurable (s : IIDSample P ν) {w : ℝ → ℝ} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) (n k : ℕ) (t : ℝ) :
    AEMeasurable (windowProduct s w g n k t) P := by
  unfold windowProduct
  apply (Finset.aemeasurable_fun_prod _ fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable).indicator₀
  exact nullMeasurableSet_lt aemeasurable_const
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable)

theorem windowProduct_norm (s : IIDSample P ν) (w : ℝ → ℝ) (g : ℝ → ℂ)
    (hg : ∀ x, ‖g x‖ ≤ 1) (n k : ℕ) (t : ℝ) (ω : Ω) :
    ‖windowProduct s w g n k t ω‖ ≤ 1 := by
  unfold windowProduct
  by_cases h : ω ∈ {ω | t < ∑ i ∈ Finset.range n,w (s.obs i ω)}
  · rw [indicator_of_mem h,norm_prod]
    exact Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun i _ ↦ hg _)
  · rw [indicator_of_notMem h,norm_zero]; norm_num

/-- Removing coordinate k from the threshold event yields a function
independent of observation k, since the product uses only the prefix. -/
theorem removed_window_indep (s : IIDSample P ν) {w : ℝ → ℝ} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) {n k : ℕ} (hk : k < n) (t : ℝ) (a : ℂ) :
    IndepFun (fun ω ↦ g (s.obs k ω)-a)
      (fun ω ↦ {ω | t < ∑ i ∈ (Finset.range n).erase k, w (s.obs i ω)}.indicator
        (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω) P := by
  classical
  let S : Finset ℕ := {k}
  let T := (Finset.range n).erase k
  have hST : Disjoint S T := by simp [S,T]
  have hind := iIndepFun.indepFun_finset₀ S T hST s.independent
    (fun i ↦ (s.law i).aemeasurable)
  let j : S := ⟨k,Finset.mem_singleton_self k⟩
  let f : (S → ℝ) → ℂ := fun z ↦ g (z j)-a
  let h : (T → ℝ) → ℂ := fun z ↦
    if t < ∑ i : T, w (z i) then ∏ i : T, if (i:ℕ)<k then g (z i) else 1 else 0
  have hf : Measurable f := (hg.comp (measurable_pi_apply j)).sub_const _
  have hh : Measurable h := by
    unfold h
    apply Measurable.ite
    · exact measurableSet_lt measurable_const
        (Finset.measurable_fun_sum _ fun i _ ↦ hw.comp (measurable_pi_apply i))
    · apply Finset.measurable_fun_prod
      intro i _
      split_ifs <;> fun_prop
    · exact measurable_const
  have hcomp := hind.comp hf hh
  have he : (fun ω ↦ h (fun i : T ↦ s.obs i ω)) =
      fun ω ↦ {ω | t < ∑ i ∈ T, w (s.obs i ω)}.indicator
        (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω := by
    funext ω
    unfold h
    have hs : (∑ i : T, w (s.obs i ω)) = ∑ i ∈ T,w (s.obs i ω) := Finset.sum_coe_sort T (fun i : ℕ ↦ w (s.obs i ω))
    have hp : (∏ i : T, if (i:ℕ)<k then g (s.obs i ω) else 1) =
        ∏ i ∈ T, if i<k then g (s.obs i ω) else 1 := Finset.prod_coe_sort T (fun i : ℕ ↦ if i<k then g (s.obs i ω) else 1)
    dsimp only
    rw [hs,hp,← Finset.prod_filter]
    have he' : T.filter (fun i ↦ i<k) = Finset.range k := by
      ext i
      simp only [T,Finset.mem_filter,Finset.mem_erase,Finset.mem_range]
      omega
    rw [he']
    by_cases htest : t < ∑ i ∈ T, w (s.obs i ω)
    · rw [ite_eq_left htest,indicator_of_mem (show ω ∈ {ω | t < ∑ i ∈ T,w (s.obs i ω)} from htest)]
    · rw [ite_eq_right htest,indicator_of_notMem (show ω ∉ {ω | t < ∑ i ∈ T,w (s.obs i ω)} from htest)]
  exact he ▸ hcomp

/-- A finite-window event can be asymptotically independent of an iid
score product even when the event depends on all locations in the
window. Telescoping the prefix product gives the exact finite-n bound.
Only the single-observation discrepancy on the rare set enters. -/
theorem rare_window_mixed_bound (s : IIDSample P ν) (w : ℝ → ℝ) (g : ℝ → ℂ)
    (hw : Measurable w) (hg : Measurable g) (hg1 : ∀ x, ‖g x‖ ≤ 1)
    (B : Set ℝ) (hB : MeasurableSet B) (hzero : ∀ x ∉ B, w x = 0)
    (n : ℕ) (t : ℝ) :
    ‖(∫ ω in {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)},
        ∏ i ∈ Finset.range n, g (s.obs i ω) ∂P) -
      (P.real {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)} : ℂ) *
        (∫ x, g x ∂ν)^n‖ ≤
      (n:ℝ) * (∫ x in B, ‖g x-∫ y, g y ∂ν‖ ∂ν) := by
  classical
  let a := ∫ x, g x ∂ν
  let E : Set Ω := {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)}
  let F (k : ℕ) := windowProduct s w g n k t
  let I (k : ℕ) := ∫ ω, F k ω ∂P
  let δ := ∫ x in B, ‖g x-a‖ ∂ν
  have ha : ‖a‖ ≤ 1 := by
    have hh := norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ hg1)
    simpa [a] using hh
  have hgi : Integrable g ν :=
    ⟨hg.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hg1)⟩
  have hδ : 0 ≤ δ := integral_nonneg fun _ ↦ norm_nonneg _
  have hE : NullMeasurableSet E P :=
    nullMeasurableSet_lt aemeasurable_const
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable)
  have hF (k : ℕ) : Integrable (F k) P :=
    ⟨(windowProduct_aemeasurable s hw hg n k t).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (ae_of_all _ (windowProduct_norm s w g hg1 n k t))⟩
  have hstep (k : ℕ) (hk : k < n) : ‖I (k+1)-a*I k‖ ≤ δ := by
    let G (ω : Ω) := g (s.obs k ω)-a
    let E₀ : Set Ω := {ω | t < ∑ i ∈ (Finset.range n).erase k, w (s.obs i ω)}
    let F₀ (ω : Ω) := E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω
    have hGmeas : AEMeasurable G P :=
      (hg.comp_aemeasurable (s.law k).aemeasurable).sub_const _
    have hGi : Integrable G P :=
      ((s.law k).integrable_comp hgi).sub (integrable_const _)
    have hGbound (ω : Ω) : ‖G ω‖ ≤ 2 := (norm_sub_le _ _).trans (by linarith [hg1 (s.obs k ω)])
    have hE₀ : NullMeasurableSet E₀ P :=
      nullMeasurableSet_lt aemeasurable_const
        (Finset.aemeasurable_fun_sum _ fun i _ ↦ hw.comp_aemeasurable (s.law i).aemeasurable)
    have hF₀m : AEMeasurable F₀ P :=
      (Finset.aemeasurable_fun_prod _ fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable).indicator₀ hE₀
    have hF₀bound (ω : Ω) : ‖F₀ ω‖ ≤ 1 := by
      unfold F₀
      by_cases hω : ω ∈ E₀
      · rw [indicator_of_mem hω,norm_prod]
        exact Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun _ _ ↦ hg1 _)
      · rw [indicator_of_notMem hω,norm_zero]; norm_num
    have hF₀i : Integrable F₀ P :=
      ⟨hF₀m.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hF₀bound)⟩
    have hGzero : (∫ ω, G ω ∂P) = 0 := by
      change (∫ ω, (g ∘ s.obs k) ω - a ∂P) = 0
      rw [integral_sub ((s.law k).integrable_comp hgi) (integrable_const _),
        (s.law k).integral_comp hg.aestronglyMeasurable]
      simp [a]
    have hInd : IndepFun G F₀ P := removed_window_indep s hw hg hk t a
    have hzero' : (∫ ω, G ω*F₀ ω ∂P) = 0 := by
      rw [hInd.integral_fun_mul_eq_mul_integral hGmeas.aestronglyMeasurable hF₀m.aestronglyMeasurable,
        hGzero,zero_mul]
    have hGFin (l : ℕ) : Integrable (fun ω ↦ G ω*F l ω) P :=
      ⟨(hGmeas.mul (windowProduct_aemeasurable s hw hg n l t)).aestronglyMeasurable,
        HasFiniteIntegral.of_bounded (C:=2) (ae_of_all _ fun ω ↦ by
          rw [norm_mul]
          exact (mul_le_mul (hGbound ω) (windowProduct_norm s w g hg1 n l t ω)
            (norm_nonneg _) (by norm_num)).trans_eq (by ring))⟩
    have hGF₀i : Integrable (fun ω ↦ G ω*F₀ ω) P :=
      ⟨(hGmeas.mul hF₀m).aestronglyMeasurable,
        HasFiniteIntegral.of_bounded (C:=2) (ae_of_all _ fun ω ↦ by
          rw [norm_mul]
          exact (mul_le_mul (hGbound ω) (hF₀bound ω) (norm_nonneg _) (by norm_num)).trans_eq (by ring))⟩
    have hprod (ω : Ω) : F (k+1) ω = g (s.obs k ω)*F k ω := by
      change E.indicator (fun ω ↦ ∏ i ∈ Finset.range (k+1), g (s.obs i ω)) ω =
        g (s.obs k ω)*E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω
      by_cases hω : ω ∈ E
      · rw [indicator_of_mem hω,indicator_of_mem hω,Finset.prod_range_succ,mul_comm]
      · rw [indicator_of_notMem hω,indicator_of_notMem hω,mul_zero]
    have he : I (k+1)-a*I k = ∫ ω, G ω*(F k ω-F₀ ω) ∂P := by
      simp only [mul_sub]
      rw [integral_sub (hGFin k) hGF₀i,hzero',sub_zero]
      have hh : (fun ω ↦ G ω*F k ω) =
          fun ω ↦ F (k+1) ω-a*F k ω := by
        funext ω
        rw [hprod]
        dsimp [G]
        ring
      rw [hh,integral_sub (hF (k+1)) ((hF k).const_mul a),integral_const_mul]
    rw [he]
    have hdiff (ω : Ω) : ‖F k ω-F₀ ω‖ ≤ 1 := by
      change ‖E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω -
        E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω‖ ≤ 1
      by_cases h₁ : ω ∈ E <;> by_cases h₂ : ω ∈ E₀ <;>
        simp [h₁,h₂]
      all_goals exact Finset.prod_le_one₀ (fun _ _ ↦ norm_nonneg _) (fun _ _ ↦ hg1 _)
    have hdiff0 (ω : Ω) (hω : s.obs k ω ∉ B) : F k ω=F₀ ω := by
      have hsum : ∑ i ∈ Finset.range n, w (s.obs i ω) =
          ∑ i ∈ (Finset.range n).erase k, w (s.obs i ω) := by
        have hh := Finset.sum_erase_add (Finset.range n) (fun i ↦ w (s.obs i ω))
          (Finset.mem_range.mpr hk)
        rw [hzero _ hω,add_zero] at hh
        exact hh.symm
      change E.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω =
        E₀.indicator (fun ω ↦ ∏ i ∈ Finset.range k,g (s.obs i ω)) ω
      have heq : ω ∈ E ↔ ω ∈ E₀ := by
        change t < ∑ i ∈ Finset.range n,w (s.obs i ω) ↔ t < ∑ i ∈ (Finset.range n).erase k,w (s.obs i ω)
        rw [hsum]
      by_cases h : ω ∈ E
      · rw [indicator_of_mem h,indicator_of_mem (heq.mp h)]
      · rw [indicator_of_notMem h,indicator_of_notMem (fun h' ↦ h (heq.mpr h'))]
    have hbound (ω : Ω) : ‖G ω*(F k ω-F₀ ω)‖ ≤
        (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω := by
      by_cases hω : s.obs k ω ∈ B
      · rw [indicator_of_mem (show ω ∈ s.obs k ⁻¹' B from hω),norm_mul]
        calc _ ≤ ‖G ω‖*1 := mul_le_mul_of_nonneg_left (hdiff ω) (norm_nonneg _)
             _ = _ := mul_one _
      · rw [indicator_of_notMem (show ω ∉ s.obs k ⁻¹' B from hω),hdiff0 ω hω,sub_self,mul_zero,norm_zero]
    calc
      _ ≤ ∫ ω, ‖G ω*(F k ω-F₀ ω)‖ ∂P := norm_integral_le_integral_norm _
      _ ≤ ∫ ω, (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω ∂P := by
        apply integral_mono
        · have h := (hGFin k).sub hGF₀i
          simpa only [Pi.sub_apply,← mul_sub] using h.norm
        · exact hGi.norm.indicator₀ ((s.law k).aemeasurable.nullMeasurableSet_preimage hB)
        · exact hbound
      _ = δ := by
        have hh : (fun ω ↦ (s.obs k ⁻¹' B).indicator (fun ω ↦ ‖G ω‖) ω) =
            fun ω ↦ B.indicator (fun x ↦ ‖g x-a‖) (s.obs k ω) := by
          funext ω
          by_cases hω : s.obs k ω ∈ B <;> simp [G,hω]
        rw [hh]
        change (∫ ω, ((B.indicator (fun x ↦ ‖g x-a‖)) ∘ s.obs k) ω ∂P) = δ
        rw [(s.law k).integral_comp (((hg.sub_const a).norm.indicator hB).aestronglyMeasurable),
          integral_indicator hB]
  have hrec (k : ℕ) (hk : k ≤ n) : ‖I k-a^k*I 0‖ ≤ (k:ℝ)*δ := by
    induction k with
    | zero => simp
    | succ k ih =>
      have hkl : k < n := Nat.lt_of_succ_le hk
      have hp := ih hkl.le
      have h := hstep k hkl
      rw [pow_succ]
      calc
        _ = ‖(I (k+1)-a*I k)+a*(I k-a^k*I 0)‖ := by congr 1; ring
        _ ≤ ‖I (k+1)-a*I k‖+‖a*(I k-a^k*I 0)‖ := norm_add_le _ _
        _ ≤ δ+1*((k:ℝ)*δ) := by
          rw [norm_mul]
          exact add_le_add h (mul_le_mul ha hp (norm_nonneg _) (by norm_num))
        _ = _ := by push_cast; ring
  have hI0 : I 0 = (P.real E : ℂ) := by
    unfold I F windowProduct
    simp only [Finset.range_zero,Finset.prod_empty]
    rw [integral_indicator₀ hE,integral_const]
    simp [measureReal_def,Measure.restrict_apply_univ]
  have hn := hrec n le_rfl
  rw [hI0] at hn
  unfold I F windowProduct at hn
  rw [integral_indicator₀ hE,mul_comm (a^n)] at hn
  exact hn

/-- Limit form of `rare_window_mixed_bound`: a window event whose probability
converges is asymptotically independent of every mark product whose power
mean converges and whose oscillation on the rare sets is `o(1/n)`. -/
theorem rare_window_mixed_limit (s : IIDSample P ν) {w : ℕ → ℝ → ℝ} {g : ℕ → ℝ → ℂ}
    (hw : ∀ n, Measurable (w n)) (hg : ∀ n, Measurable (g n)) (hg1 : ∀ n x, ‖g n x‖ ≤ 1)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n))
    (hzero : ∀ᶠ n in atTop, ∀ x ∉ B n, w n x = 0)
    (hrare : Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in B n, ‖g n x - ∫ y, g n y ∂ν‖ ∂ν)
      atTop (𝓝 0))
    {c : ℂ} (hpow : Tendsto (fun n ↦ (∫ x, g n x ∂ν)^n) atTop (𝓝 c))
    (t : ℕ → ℝ) {q : ℝ}
    (hq : Tendsto (fun n ↦ P.real {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)})
      atTop (𝓝 q)) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)},
      ∏ i ∈ Finset.range n, g n (s.obs i ω) ∂P) atTop (𝓝 ((q:ℂ) * c)) := by
  apply tendsto_iff_norm_sub_tendsto_zero.2
  have hd := tendsto_iff_norm_sub_tendsto_zero.1
    (((Complex.continuous_ofReal.tendsto q).comp hq).mul hpow)
  have hlim := hrare.add hd
  rw [zero_add] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  filter_upwards [hzero] with n hn
  exact (norm_sub_le_norm_sub_add_norm_sub _ _ _).trans (add_le_add
    (rare_window_mixed_bound s (w n) (g n) (hw n) (hg n) (hg1 n) (B n) (hB n) hn n (t n)) le_rfl)

section Score

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

open RealInnerProductSpace in
/-- An L² score oscillates by `o(1/n)` on rare sets of bounded expected
hit count, at the ordinary normalization. -/
theorem scoreChar_oscillation {g : ℝ → E} (hg : Measurable g) (h2 : MemLp g 2 ν)
    {B : ℕ → Set ℝ} {k : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k)) (u : E) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n,
      ‖Threshold.scoreChar u g n x - ∫ y, Threshold.scoreChar u g n y ∂ν‖ ∂ν) atTop (𝓝 0) := by
  have hm : Tendsto (ν ∘ B) atTop (𝓝 0) := by
    have h := hp.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ))
    have hh := (ENNReal.continuous_ofReal.tendsto _).comp h
    rw [ENNReal.ofReal_zero] at hh
    refine hh.congr' ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp [measureReal_def, (Nat.cast_pos (α := ℝ)).mpr hn |>.ne']
  have hi : Integrable (fun x ↦ ‖g x‖^2) ν := h2.integrable_norm_pow (by decide)
  have hs := hi.tendsto_setIntegral_nhds_zero hm
  have hlim := ((Real.continuous_sqrt.continuousAt.tendsto.comp hp).mul_const ‖u‖).mul
    (Real.continuous_sqrt.continuousAt.tendsto.comp hs)
  simp only [Function.comp_apply, Real.sqrt_zero, mul_zero] at hlim
  have hmean := ((Threshold.scoreChar_mean_tendsto (ν := ν) u hg).sub
    (tendsto_const_nhds (x := (1 : ℂ)))).norm
  rw [sub_self, norm_zero] at hmean
  have ht := hlim.add (hp.mul hmean)
  rw [mul_zero, add_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _)
      (integral_nonneg fun _ ↦ norm_nonneg _)) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  let f := Threshold.scoreChar u g n
  let m := ∫ x, f x ∂ν
  let c := (Real.sqrt (n : ℝ))⁻¹ * ‖u‖
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hcs : (∫ x in B n, ‖g x‖ ∂ν) ≤ Real.sqrt (ν.real (B n)) *
      Real.sqrt (∫ x in B n, ‖g x‖^2 ∂ν) := by
    have h := integral_mul_le_Lp_mul_Lq_of_nonneg (μ := ν.restrict (B n))
      (p := 2) (q := 2) (f := fun _ : ℝ ↦ (1 : ℝ)) (g := fun x ↦ ‖g x‖)
      (by norm_num [Real.holderConjugate_iff])
      (ae_of_all _ fun _ ↦ zero_le_one) (ae_of_all _ fun _ ↦ norm_nonneg _)
      (memLp_const _) (by simpa using (h2.restrict (B n)).norm)
    simpa [Real.sqrt_eq_rpow, Real.rpow_natCast, measureReal_def, Measure.restrict_apply_univ]
      using h
  have hb : (∫ x in B n, ‖f x - m‖ ∂ν) ≤
      c * (∫ x in B n, ‖g x‖ ∂ν) + ν.real (B n) * ‖m - 1‖ := by
    have hj := ((h2.integrable (by norm_num)).norm.const_mul c).restrict (s := B n)
    rw [← integral_const_mul, ← smul_eq_mul, ← setIntegral_const,
      ← integral_add hj (integrable_const _)]
    refine integral_mono ((Threshold.scoreChar_integrable u hg n).sub (integrable_const m)).norm.restrict
      (hj.add (integrable_const _)) fun x ↦ ?_
    change ‖f x - m‖ ≤ c * ‖g x‖ + ‖m - 1‖
    rw [show f x - m = (f x - 1) - (m - 1) by ring]
    exact (norm_sub_le _ _).trans (add_le_add_left (Threshold.scoreChar_bound u g n x) _)
  have hc : 0 ≤ c := by unfold c; positivity
  have hle := mul_le_mul_of_nonneg_left
    (hb.trans (add_le_add_left (mul_le_mul_of_nonneg_left hcs hc) _)) hn'.le
  refine hle.trans_eq ?_
  rw [Real.sqrt_mul hn'.le]
  have he : (n : ℝ) * (Real.sqrt (n : ℝ))⁻¹ = Real.sqrt (n : ℝ) := by
    field_simp
    exact (Real.sq_sqrt hn'.le).symm
  dsimp only [c, m, f]
  rw [mul_add, ← mul_assoc, ← mul_assoc, ← mul_assoc, he]
  ring

open RealInnerProductSpace in
/-- Product limit of a rare-window event and a row-dependent score, given the
oscillation of its characters on the rare sets. -/
theorem score_window_rows (s : IIDSample P ν) {S : ℕ → ℝ → E} (hS : ∀ n, Measurable (S n))
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (S n) n) atTop id (fun _ ↦ P) Q)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n)) (u : E)
    (hosc : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n, ‖Threshold.scoreChar u (S n) n x -
      ∫ y, Threshold.scoreChar u (S n) n y ∂ν‖ ∂ν) atTop (𝓝 0))
    {w : ℕ → ℝ → ℝ} (hw : ∀ n, Measurable (w n))
    (hzero : ∀ᶠ n in atTop, ∀ x ∉ B n, w n x = 0) (t : ℕ → ℝ) {q : ℝ}
    (hq : Tendsto (fun n ↦ P.real {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)})
      atTop (𝓝 q)) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s (S n) n ω, u⟫ : ℂ) * Complex.I) ∂P)
      atTop (𝓝 ((q:ℂ) * charFun Q u)) := by
  have hc := hclt.tendsto_charFun u
  rw [Measure.map_id] at hc
  have hpow : Tendsto (fun n ↦ (∫ x, Threshold.scoreChar u (S n) n x ∂ν)^n) atTop
      (𝓝 (charFun Q u)) := by
    refine hc.congr fun n ↦ ?_
    rw [charFun_apply, integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    exact (Threshold.scoreChar_unrestricted s u (hS n) n).symm
  have h := rare_window_mixed_limit s hw (fun n ↦ Threshold.scoreChar_measurable u (hS n) n)
    (fun n x ↦ (Threshold.scoreChar_norm u (S n) n x).le) hB hzero hosc hpow t hq
  refine h.congr fun n ↦ setIntegral_congr_fun₀ ?_ fun ω _ ↦ ?_
  · exact nullMeasurableSet_lt aemeasurable_const
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hw n).comp_aemeasurable (s.law i).aemeasurable)
  · rw [← Fin.prod_univ_eq_prod_range (fun i ↦ Threshold.scoreChar u (S n) n (s.obs i ω)),
      Threshold.scoreChar_prod]

open RealInnerProductSpace in
/-- Product limit of a rare-window event and an L² score, given the
convergence of the event probabilities and of the expected rare hits. -/
theorem score_window_mixed (s : IIDSample P ν) {S : ℝ → E} (hS : Measurable S)
    (h2 : MemLp S 2 ν) {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n)) {k : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k))
    {w : ℕ → ℝ → ℝ} (hw : ∀ n, Measurable (w n))
    (hzero : ∀ᶠ n in atTop, ∀ x ∉ B n, w n x = 0) (t : ℕ → ℝ) {q : ℝ}
    (hq : Tendsto (fun n ↦ P.real {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)})
      atTop (𝓝 q)) (u : E) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s S n ω, u⟫ : ℂ) * Complex.I) ∂P)
      atTop (𝓝 ((q:ℂ) * charFun Q u)) :=
  score_window_rows s (S := fun _ ↦ S) (fun _ ↦ hS) hclt hB u
    (scoreChar_oscillation hS h2 hp u) hw hzero t hq

end Score

end Asymptotics.Endpoint

end
