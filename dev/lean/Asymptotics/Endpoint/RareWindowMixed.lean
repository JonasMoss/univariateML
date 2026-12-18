module

public import Asymptotics.Threshold.JumpJoint
public import Asymptotics.Threshold.Extreme
public import Mathlib.Probability.Distributions.Poisson.PoissonLimitThm
public import Mathlib.Probability.Independence.InfinitePi
public import Mathlib.Probability.Moments.Variance
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-! # Factorization of rare-window events and ordinary score products -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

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

end Asymptotics.Endpoint

end
