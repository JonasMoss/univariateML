module

public import Asymptotics.Families.TailShell

set_option linter.style.header false

/-! # Uniform quadratic expansion on a bounded root-n window

A local likelihood with a shell tail bound already gives a relative
quadratic approximation. Restricting it to bounded rescaled increments
gives a uniform absolute error in probability. The entire window can
therefore be combined with a second, differently scaled experiment.

## Deviations

The result requires a shell tail bound and concerns bounded windows.
No maximization or consistency assumption enters.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal
namespace Asymptotics.Chaining

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem ShellTailLocalLikelihood.compact_expansion
    {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {p : InteriorPoint V} {ℓ : X → V → ℝ} {score : X → V} {J : V ≃L[ℝ] V}
    (H : ShellTailLocalLikelihood ν p ℓ score J) (s : IIDSample P ν) (ht : ShellTailBound s H)
    {M ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : V, ‖q - p.truth‖ ≤ M / sqrt (n : ℝ) ∧
      let a := sqrt (n : ℝ) • (q - p.truth)
      ε ≤ |(sampleLogLikelihood s ℓ n ω q - sampleLogLikelihood s ℓ n ω p.truth) -
        (⟪normalizedScore s score n ω, a⟫ - ⟪J a, a⟫ / 2)|}) atTop (𝓝 0) := by
  let e := ε / (4 * (1 + M^2))
  have he : 0 < e := by unfold e; positivity
  obtain ⟨b, hb, hm⟩ := H.mean_expansion e he
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨δ, hδ, hδ', hs⟩ := H.peeling s ht e he η hη
  have hr : Tendsto (fun n : ℕ ↦ M / sqrt (n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [eventually_gt_atTop 0, hr.eventually (gt_mem_nhds (lt_min hb hδ))]
    with n hn hrn
  refine lt_of_le_of_lt (measure_mono ?_) (hs n hn)
  rintro ω ⟨q, hq, hbad⟩ hw
  have hqδ := (hq.trans_lt (lt_min_iff.mp hrn).2).le
  have hu := H.relative_expansion s hn ω q he.le (hw _ hqδ)
    (hm _ (hqδ.trans hδ') (hq.trans_lt (lt_min_iff.mp hrn).1))
  have ha : ‖sqrt (n : ℝ) • (q - p.truth)‖ ≤ M := by
    rw [norm_smul, norm_of_nonneg (sqrt_nonneg _), mul_comm]
    exact (le_div_iff₀ (by positivity : 0 < sqrt (n : ℝ))).mp hq
  dsimp only at hu hbad
  have h₁ := mul_le_mul_of_nonneg_left (add_le_add_right
    (pow_le_pow_left₀ (norm_nonneg _) ha 2) (1 : ℝ)) (by positivity : 0 ≤ 2*e)
  have he' : 2 * e * (1 + M^2) = ε / 2 := by unfold e; field_simp; norm_num
  rw [he'] at h₁
  rw [← abs_neg, neg_sub, show ∀ x y z w : ℝ, (x-y)-(z-w) = (w-z)-(y-x) by intros; ring] at hbad
  linarith only [hu,h₁,hbad,hε]

end Asymptotics.Chaining
end
