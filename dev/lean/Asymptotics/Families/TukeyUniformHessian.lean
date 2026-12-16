module

public import Asymptotics.Basic.OperatorLaw
public import Asymptotics.Families.TukeyHessianEntry
public import Asymptotics.Families.TukeyGradientHessian

set_option linter.style.header false

/-! # Uniform empirical Hessian convergence for regular Tukey shapes

The derivative of the ambient score at fixed data converges on the
localization ball to negative Fisher information in operator norm, after
averaging over the observations. The assertion covers the shape seam at zero.

## Deviations

The true parameter and the radius multiplier are fixed. Failure probabilities
are outer probabilities. The empirical Hessian is defined by total derivatives
even on exceptional samples where these need not be genuine derivatives.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {p : V}

noncomputable def meanHessian (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (q : V) :=
  empiricalMean s (fun x ↦ fderiv ℝ (fun z ↦ gradient z x) q) n ω

omit [IsProbabilityMeasure P] in
theorem meanHessian_entry (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) {q : V}
    (hs : 0 < q 1) (hl : q 2 < 1)
    (hx : ∀ i ∈ Finset.range n, ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = s.obs i ω)
    (v w : V) :
    ⟪meanHessian s n ω q w,v⟫_ℝ =
      empiricalMean s (fun x ↦ observedHessian v w x q) n ω := by
  simp only [meanHessian,empiricalMean,smul_apply,
    sum_apply,real_inner_smul_left,sum_inner,smul_eq_mul]
  congr 1
  apply Finset.sum_congr rfl
  intro i hi
  obtain ⟨u,hu,he⟩ := hx i hi
  rw [← he,gradient_hessian hs hl v w hu]

theorem uniform_hessian (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    (K : ℝ) (hK : 0 < K) (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ q : V, ‖q - p‖ ≤ K * logWindow n ∧
      ε ≤ ‖meanHessian s n ω q +
        Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ) (information p)‖}) atTop (𝓝 0) := by
  refine operator_law (d := 3) (P := P) (S := fun n ↦ {q : V | ‖q - p‖ ≤ K * logWindow n})
    (H := meanHessian s) (J := information p) ?_ ε hε
  intro i j η hη
  let v : V := EuclideanSpace.single i 1
  let w : V := EuclideanSpace.single j 1
  have hm := CurvatureControl.mean hs hl i j (curvature_control hs hl v w)
  have hlim := curvature_law hs hl s K hK v w η hη
  rw [hm] at hlim
  have hall := (support_window hs hl s K hK).add hlim
  rw [zero_add] at hall
  have hr : Tendsto (fun n ↦ K * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul K
  have he : ∀ᶠ q : V in 𝓝 p, 0 < q 1 ∧ q 2 < 1 :=
    ((PiLp.continuous_apply 2 _ 1).continuousAt.eventually (lt_mem_nhds hs)).and
      ((PiLp.continuous_apply 2 _ 2).continuousAt.eventually
        (gt_mem_nhds (show p 2 < 1 by linarith)))
  obtain ⟨δ,hδ,hball⟩ := Metric.eventually_nhds_iff.mp he
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr.eventually (gt_mem_nhds hδ)] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  rintro ω ⟨q,hq,hfail⟩
  change ‖q - p‖ ≤ K * logWindow n at hq
  apply or_iff_not_imp_left.mpr
  intro hgood
  have hgood' := not_not.mp hgood
  obtain ⟨hsq,hlq⟩ := hball (show dist q p < δ by rw [dist_eq_norm]; exact hq.trans_lt hn)
  have hx (a : ℕ) (ha : a ∈ Finset.range n) :
      ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = s.obs a ω := by
    obtain ⟨_,_,_,h⟩ := hgood' a ha
    obtain ⟨u,hu,huq,_⟩ := h q hq
    exact ⟨u,hu,huq⟩
  refine ⟨q,hq,?_⟩
  rw [sub_neg_eq_add,← meanHessian_entry s n ω hsq hlq hx v w]
  exact hfail

end Asymptotics.TukeyLambdaRegular.Seam
