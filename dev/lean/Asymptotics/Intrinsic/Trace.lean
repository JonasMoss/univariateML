module

public import Asymptotics.Intrinsic.Selector

set_option linter.style.header false

/-!
# Energy comparison for pointwise regular directions

## Deviations

The input is an upper bound for the integrated trace of finite differences.
Passing from gradients to these secants requires an additional argument.
The trace may include auxiliary directions. At points of zero limiting
energy we never assume pointwise convergence.
-/

@[expose] public section
open MeasureTheory Filter Topology
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}
local notation "L" => Lp ℝ 2 μ

/-- E and W are the full trace densities. Only one component of each
is singled out. Its target may vary with the direction of approach. -/
structure TraceComparison (μ : Measure X) (E : X → ℝ) (W : ℕ → X → ℝ)
    (u v : ℕ → Lp ℝ 2 μ) : Prop where
  energy : Integrable E μ
  secants : ∀ n, Integrable (W n) μ
  upper : ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
    (∫ x, W n x ∂μ) ≤ (∫ x, E x ∂μ) + η
  component : ∀ n, ∀ᵐ x ∂μ, u n x ^ 2 ≤ W n x ∧ v n x ^ 2 ≤ E x
  regular : ∀ᵐ x ∂μ, 0 < E x →
    Tendsto (fun n ↦ W n x) atTop (𝓝 (E x)) ∧
    Tendsto (fun n ↦ u n x - v n x) atTop (𝓝 0)

theorem TraceComparison.strong {E : X → ℝ} {W : ℕ → X → ℝ} {u v : ℕ → L}
    (h : TraceComparison μ E W u v) :
    Tendsto (fun n ↦ ‖u n - v n‖) atTop (𝓝 0) := by
  let D (n : ℕ) (x : X) := (u n x - v n x) ^ 2
  let R (n : ℕ) (x : X) := max (D n x + 2 * (E x - W n x)) 0
  have hi (n) : Integrable (D n) μ := ((Lp.memLp (u n)).sub (Lp.memLp (v n))).integrable_sq
  have hj (n) : Integrable (R n) μ :=
    ((hi n).add ((h.energy.sub (h.secants n)).const_mul 2)).sup (integrable_zero _ _ _)
  have hb (n) : ∀ᵐ x ∂μ, ‖R n x‖ ≤ 4 * E x := by
    filter_upwards [h.component n] with x hx
    unfold R D
    rw [Real.norm_of_nonneg (le_max_right _ _)]
    apply max_le
    · nlinarith [hx.1, hx.2, sq_nonneg (u n x + v n x)]
    · nlinarith [hx.2, sq_nonneg (v n x)]
  have hl : ∀ᵐ x ∂μ, Tendsto (fun n ↦ R n x) atTop (𝓝 0) := by
    filter_upwards [h.regular, ae_all_iff.mpr hb] with x hx hh
    by_cases hp : 0 < E x
    · obtain ⟨ha, hd⟩ := hx hp
      have ht := ((hd.pow 2).add (((tendsto_const_nhds (x := E x)).sub ha).const_mul 2)).max
        (tendsto_const_nhds (x := (0 : ℝ)))
      simpa [R, D] using ht
    · have heq (n) : R n x = 0 :=
        norm_le_zero_iff.mp ((hh n).trans (by linarith))
      simp only [heq]
      exact tendsto_const_nhds
  have ht : Tendsto (fun n ↦ ∫ x, R n x ∂μ) atTop (𝓝 0) := by
    simpa using tendsto_integral_of_dominated_convergence (fun x ↦ 4 * E x)
      (fun n ↦ (hj n).aestronglyMeasurable) (h.energy.const_mul 4) hb hl
  have heq (n) : ‖u n - v n‖ ^ 2 = ∫ x, D n x ∂μ := by
    rw [norm_sq_integral]
    apply integral_congr_ae
    filter_upwards [Lp.coeFn_sub (u n) (v n)] with x hx
    simp only [hx, Pi.sub_apply, D]
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  filter_upwards [h.upper (ε ^ 2 / 4) (by positivity),
    ht.eventually (gt_mem_nhds (show 0 < ε ^ 2 / 2 by positivity))] with n hn hr
  have he := integral_mono ((hi n).add ((h.energy.sub (h.secants n)).const_mul 2)) (hj n)
    (fun x ↦ le_max_left _ _)
  simp only [Pi.add_apply, Pi.sub_apply] at he
  have hg : Integrable (fun x ↦ E x - W n x) μ := h.energy.sub (h.secants n)
  rw [integral_add (hi n) (hg.const_mul 2), integral_const_mul,
    integral_sub h.energy (h.secants n)] at he
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (norm_nonneg _)]
  apply lt_of_pow_lt_pow_left₀ 2 hε.le
  rw [heq]
  linarith

variable {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]

/-- For any approaching trials and any fixed accuracy, a component of a
trace comparison approximates their chords. The rescaling constant can
depend on accuracy, but is bounded uniformly along the sequence. -/
def SecantEnergy (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection] : Prop :=
  ∀ (r : ℕ → ℝ) (q : ℕ → X → ℝ), (∀ n, 0 < r n) → Tendsto r atTop (𝓝 0) →
    (∀ n, q n ∈ Q ∧ hellingerSq μ p (q n) ≤ r n ^ 2) →
    ∀ δ : ℝ, 0 < δ →
    ∃ (E : X → ℝ) (W : ℕ → X → ℝ) (u w : ℕ → Lp ℝ 2 μ) (t : ℕ → ℝ) (M : ℝ),
      0 < M ∧ TraceComparison μ E W u w ∧
      ∀ᶠ n in atTop, w n ∈ T ∧ |t n| ≤ M * r n ∧
        ‖chord μ p (q n) - t n • u n‖ ≤ δ * r n

theorem SecantEnergy.normalSmall (h : SecantEnergy μ p Q T) : NormalSmall μ p Q T := by
  intro ε hε
  by_contra! hbad
  have ex (n : ℕ) := hbad (1 / ((n : ℝ) + 1)) (by positivity)
  choose r hr hr' q hq hd hw using ex
  have ht : Tendsto r atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      tendsto_one_div_add_atTop_nhds_zero_nat (fun n ↦ (hr n).le) hr'
  let δ := Real.sqrt ε / 2
  have hδ : 0 < δ := by unfold δ; positivity
  obtain ⟨E,W,u,z,t,M,hM,hc,he⟩ := h r q hr ht (fun n ↦ ⟨hq n,hd n⟩) δ hδ
  obtain ⟨n,⟨hz,hm,ha⟩,hb⟩ := (he.and (hc.strong.eventually
    (gt_mem_nhds (show 0 < δ / M by positivity)))).exists
  let y := chord μ p (q n)
  have hproj : ‖normalPart T y‖ ≤ ‖y - t n • z n‖ := by
    rw [normalPart, Submodule.starProjection_minimal]
    exact ciInf_le (f := fun x : T ↦ ‖y - x.val‖)
      ⟨0, by rintro _ ⟨x,rfl⟩; exact norm_nonneg _⟩ ⟨_, T.smul_mem _ hz⟩
  have herr : ‖t n • u n - t n • z n‖ ≤ δ * r n := by
    rw [← smul_sub, norm_smul, Real.norm_eq_abs]
    refine (mul_le_mul hm hb.le (norm_nonneg _) (mul_nonneg hM.le (hr n).le)).trans ?_
    exact le_of_eq (by field_simp)
  have hle := hproj.trans ((norm_sub_le_norm_sub_add_norm_sub y (t n • u n) _).trans
    (add_le_add ha herr))
  apply (not_le.mpr (hw n))
  refine (pow_le_pow_left₀ (norm_nonneg _) hle 2).trans ?_
  unfold δ
  rw [show Real.sqrt ε / 2 * r n + Real.sqrt ε / 2 * r n = Real.sqrt ε * r n by ring,
    mul_pow, Real.sq_sqrt hε.le]

theorem SecantEnergy.uniformFlat [LinearOrder X] [Nonempty X] {d : ℕ}
    (h : SecantEnergy μ p Q T) (hs : OrderedSelector μ p Q v d)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q) :
    UniformFlat μ p Q v :=
  hs.short.uniformFlat hp hn hq hv h.normalSmall

end Asymptotics.Intrinsic
end
