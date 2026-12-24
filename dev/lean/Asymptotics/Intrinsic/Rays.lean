module

public import Asymptotics.Intrinsic.ChartEnvelope

set_option linter.style.header false

/-!
# A ray criterion for the chart envelope

## Deviations

This route uses directional upper bounds along individual rays and local
L² Lipschitz control. A bound on the total gradient trace alone does not
directly give these directional bounds. No box data are required.
-/

@[expose] public section
open MeasureTheory Filter Topology Asymptotics
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {w : EuclideanSpace ℝ (Fin d) → Lp ℝ 2 μ}
  {A : EuclideanSpace ℝ (Fin d) →L[ℝ] Lp ℝ 2 μ} {f : EuclideanSpace ℝ (Fin d) → X → ℝ}

/-- The null set and the rate may both depend on the direction. -/
def RayUpper (w : V → Lp ℝ 2 μ) (A : V →L[ℝ] Lp ℝ 2 μ) : Prop :=
  ∀ v : V, ‖v‖ ≤ 1 → ∀ η : ℝ, 0 < η → ∀ᶠ t in 𝓝[>] (0 : ℝ),
    ‖t⁻¹ • (w (t • v) - w 0)‖ ^ 2 ≤ ‖A v‖ ^ 2 + η

theorem RayUpper.strong (hu : RayUpper w A) (hv : ∀ z, ⇑(w z) =ᵐ[μ] f z)
    {v : V} (h : ‖v‖ ≤ 1)
    (hp : ∀ᵐ x ∂μ, A v x ≠ 0 → HasDerivAt (fun t : ℝ ↦ f (t • v) x) (A v x) 0)
    {t : ℕ → ℝ} (ht : Tendsto t atTop (𝓝[>] 0)) :
    Tendsto (fun n ↦ ‖(t n)⁻¹ • (w (t n • v) - w 0) - A v‖) atTop (𝓝 0) := by
  let u := fun n ↦ (t n)⁻¹ • (w (t n • v) - w 0)
  have he : TraceComparison μ (fun x ↦ A v x ^ 2) (fun n x ↦ u n x ^ 2) u (fun _ ↦ A v) := by
    refine ⟨(Lp.memLp _).integrable_sq, fun n ↦ (Lp.memLp _).integrable_sq, ?_,
      fun _ ↦ Eventually.of_forall fun _ ↦ ⟨le_rfl,le_rfl⟩, ?_⟩
    · intro η hη
      filter_upwards [ht.eventually (hu v h η hη)] with n hn
      simpa only [← norm_sq_integral, u] using hn
    have hs (n) : ∀ᵐ x ∂μ, u n x = (f (t n • v) x - f 0 x) / t n := by
      filter_upwards [Lp.coeFn_smul (t n)⁻¹ (w (t n • v) - w 0),
        Lp.coeFn_sub (w (t n • v)) (w 0), hv (t n • v), hv 0] with x hx hy hz hw
      simp only [u, hx, Pi.smul_apply, hy, Pi.sub_apply, hz, hw, smul_eq_mul, div_eq_inv_mul]
    filter_upwards [hp, ae_all_iff.mpr hs] with x hx hs'
    intro hx'
    have hd := (hx (by intro e; simp [e] at hx')).hasFDerivAt
    have ht' := tendsto_nhdsWithin_iff.mp ht
    have hl := edge_regular hd ht'.1 (isBigO_zero t atTop) (isBigO_refl t atTop)
    have hh : Tendsto (fun n ↦ u n x - A v x) atTop (𝓝 0) := by
      refine hl.congr' ?_
      filter_upwards [ht'.2] with n hn
      have hn' : t n ≠ 0 := ne_of_gt hn
      simp [hs', hn', mul_div_cancel_left₀]
    exact ⟨by simpa using (hh.add_const (A v x)).pow 2, hh⟩
  exact he.strong

/-- Compactness upgrades separate limits without a common rate. -/
theorem uniform_of_rays {R : V → Lp ℝ 2 μ} (h0 : R 0 = 0)
    {B δ : ℝ} (hδ : 0 < δ)
    (hl : ∀ z y, ‖z‖ ≤ δ → ‖y‖ ≤ δ → ‖R z - R y‖ ≤ B * ‖z - y‖)
    (hr : ∀ v : V, ‖v‖ ≤ 1 → ∀ t : ℕ → ℝ, Tendsto t atTop (𝓝[>] 0) →
      Tendsto (fun n ↦ ‖(t n)⁻¹ • R (t n • v)‖) atTop (𝓝 0)) :
    ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ z, ‖z‖ ≤ ρ → ‖R z‖ ≤ ε * ‖z‖ := by
  intro ε hε
  by_contra! hbad
  choose x hx hgt using fun n : ℕ ↦ hbad (1 / ((n : ℝ) + 1)) (by positivity)
  have hp (n) : 0 < ‖x n‖ := norm_pos_iff.mpr (by
    intro e
    simpa [e,h0] using hgt n)
  let u := fun n ↦ ‖x n‖⁻¹ • x n
  have hu (n) : u n ∈ Metric.closedBall (0 : V) 1 := by
    simp [u, norm_smul, (hp n).ne']
  obtain ⟨v,hv,φ,hφ,hconv⟩ := (isCompact_closedBall (0 : V) 1).tendsto_subseq hu
  have hv' : ‖v‖ ≤ 1 := by simpa using hv
  let t := fun n ↦ ‖x (φ n)‖
  have ht : Tendsto t atTop (𝓝 0) :=
    (squeeze_zero (fun n ↦ (hp n).le) hx tendsto_one_div_add_atTop_nhds_zero_nat).comp
      hφ.tendsto_atTop
  have hr' := hr v hv' t (tendsto_nhdsWithin_iff.mpr
    ⟨ht,Eventually.of_forall fun n ↦ hp (φ n)⟩)
  have hd : Tendsto (fun n ↦ B * ‖u (φ n) - v‖ + ‖(t n)⁻¹ • R (t n • v)‖) atTop (𝓝 0) := by
    simpa using (((hconv.sub_const v).norm.const_mul B).add hr')
  obtain ⟨n,hn,hs⟩ := ((ht.eventually (gt_mem_nhds hδ)).and
    (hd.eventually (gt_mem_nhds hε))).exists
  have ht' : 0 < t n := hp _
  have hy : ‖t n • v‖ ≤ δ := by
    rw [norm_smul,Real.norm_of_nonneg ht'.le]
    exact (mul_le_of_le_one_right ht'.le hv').trans hn.le
  have he : x (φ n) - t n • v = t n • (u (φ n) - v) := by
    rw [smul_sub, show t n • u (φ n) = x (φ n) from smul_inv_smul₀ ht'.ne' _]
  have hb := (norm_le_norm_sub_add (R (x (φ n))) (R (t n • v))).trans
    (add_le_add_left (hl _ _ hn.le hy) _)
  rw [he, norm_smul, Real.norm_of_nonneg ht'.le] at hb
  apply not_le.mpr (hgt (φ n))
  refine hb.trans ?_
  rw [norm_smul, Real.norm_of_nonneg (inv_pos.mpr ht').le] at hs
  change _ ≤ ε * t n
  convert mul_le_mul_of_nonneg_right hs.le ht'.le using 1
  field_simp

/-- Jensen on the segment. The probability space may for instance be
the unit interval with its uniform law. -/
theorem rayUpper_of_energy [SFinite μ] {I : Type*} [MeasurableSpace I]
    (U : Measure I) [IsProbabilityMeasure U]
    (he : ∀ v : V, ‖v‖ ≤ 1 → ∀ η : ℝ, 0 < η → ∀ᶠ t in 𝓝[>] (0 : ℝ),
      ∃ g : I → X → ℝ, Measurable (Function.uncurry g) ∧
        Integrable (fun z ↦ g z.1 z.2 ^ 2) (U.prod μ) ∧
        (∀ᵐ x ∂μ, (t⁻¹ • (w (t • v) - w 0) : Lp ℝ 2 μ) x = ∫ s, g s x ∂U) ∧
        (∫ z, g z.1 z.2 ^ 2 ∂(U.prod μ)) ≤ ‖A v‖ ^ 2 + η) :
    RayUpper w A := by
  intro v hv η hη
  filter_upwards [he v hv η hη] with t ht
  obtain ⟨g,hm,hi,hf,hb⟩ := ht
  obtain ⟨_,hle⟩ := low_edge (P := U) (U := U) (g := g)
    (s := fun _ ↦ t⁻¹ • (w (t • v) - w 0)) hm hi measurePreserving_snd
    (Eventually.of_forall fun _ ↦ hf)
  exact hle.trans hb

/-- The one-sided ray test is necessary, even without the selector. -/
theorem rayUpper_of_derivative (hd : HasFDerivAt w A 0) : RayUpper w A := by
  intro v hv η hη
  have he : 0 < ‖A v‖ ^ 2 + η := by positivity
  have hpos : 0 < Real.sqrt (‖A v‖ ^ 2 + η) - ‖A v‖ := by
    apply sub_pos.mpr
    apply lt_of_pow_lt_pow_left₀ 2 (Real.sqrt_nonneg _)
    rw [Real.sq_sqrt he.le]
    linarith
  have ho := hasFDerivAt_iff_isLittleO_nhds_zero.mp hd
  have ht : Tendsto (fun t : ℝ ↦ t • v) (𝓝[>] 0) (𝓝 0) := by
    have hi : Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) :=
      tendsto_nhdsWithin_of_tendsto_nhds tendsto_id
    simpa using hi.smul_const v
  filter_upwards [ht.eventually (ho.bound hpos), self_mem_nhdsWithin] with t hn ht'
  have hp : 0 < t := ht'
  simp only [zero_add,map_smul,norm_smul,Real.norm_of_nonneg hp.le] at hn
  have hs := (norm_le_norm_sub_add (w (t • v) - w 0) (t • A v)).trans
    (add_le_add_left (hn.trans (mul_le_mul_of_nonneg_left
      (mul_le_of_le_one_right hp.le hv) hpos.le)) _)
  rw [norm_smul, Real.norm_of_nonneg hp.le] at hs
  rw [norm_smul, Real.norm_of_nonneg (inv_pos.mpr hp).le]
  have hb : t⁻¹ * ‖w (t • v) - w 0‖ ≤ Real.sqrt (‖A v‖ ^ 2 + η) := by
    rw [inv_mul_le_iff₀ hp]
    linarith
  exact (pow_le_pow_left₀ (by positivity) hb 2).trans_eq (Real.sq_sqrt he.le)

variable {B δ : ℝ}
  (hu : RayUpper w A) (hw : ∀ z, ⇑(w z) =ᵐ[μ] f z)
  (hp : ∀ v : EuclideanSpace ℝ (Fin d), ‖v‖ ≤ 1 →
    ∀ᵐ x ∂μ, A v x ≠ 0 → HasDerivAt (fun t : ℝ ↦ f (t • v) x) (A v x) 0)
  (hδ : 0 < δ)
  (hl : ∀ z y, ‖z‖ ≤ δ → ‖y‖ ≤ δ → ‖w z - w y‖ ≤ B * ‖z - y‖)

include hl in
private theorem remainder_lip :
    ∀ z y, ‖z‖ ≤ δ → ‖y‖ ≤ δ →
      ‖w z - w 0 - A z - (w y - w 0 - A y)‖ ≤ (B + ‖A‖) * ‖z - y‖ := by
  intro z y hz hy
  rw [show w z - w 0 - A z - (w y - w 0 - A y) = w z - w y - A (z-y) by rw [map_sub]; abel,
    add_mul]
  exact (norm_sub_le _ _).trans (add_le_add (hl z y hz hy) (A.le_opNorm _))

include hu hw hp hδ hl

theorem RayUpper.dqm :
    ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ z, ‖z‖ ≤ ρ →
      ‖w z - w 0 - A z‖ ≤ ε * ‖z‖ := by
  refine uniform_of_rays (R := fun z ↦ w z - w 0 - A z) (by simp) hδ
    (remainder_lip hl) ?_
  intro v hv t ht
  refine (hu.strong hw hv (hp v hv) ht).congr' ?_
  filter_upwards [(tendsto_nhdsWithin_iff.mp ht).2] with n hn
  simp only [smul_sub, map_smul, inv_smul_smul₀ (ne_of_gt hn)]

theorem RayUpper.differentiable : HasFDerivAt w A 0 := by
  rw [hasFDerivAt_iff_isLittleO_nhds_zero]
  apply Asymptotics.IsLittleO.of_bound
  intro ε hε
  obtain ⟨ρ,hρ,hh⟩ := hu.dqm hw hp hδ hl ε hε
  filter_upwards [Metric.closedBall_mem_nhds (0 : V) hρ] with x hx
  simpa only [zero_add] using hh x (by simpa using hx)

omit hu in
theorem rayUpper_iff_differentiable : RayUpper w A ↔ HasFDerivAt w A 0 :=
  ⟨fun h ↦ h.differentiable hw hp hδ hl, rayUpper_of_derivative⟩

theorem RayUpper.chartFlat [LinearOrder X] [Nonempty X] {F : V → X → ℝ}
    {K : ℕ} (hB : 0 ≤ B)
    (hv : ∀ z, ‖z‖ ≤ δ → ⇑(w z - w 0 - A z) =ᵐ[μ] F z)
    (hsel : ∀ r : ℝ, 0 < r → r ≤ δ → ∃ b : X → V, (∀ x, ‖b x‖ ≤ r) ∧
      (∀ j, FewLevels (fun x ↦ b x j) K) ∧
      ∀ᵐ x ∂μ, ContinuousOn (fun z ↦ |F z x|) (Set.range b) ∧
        ∀ z, ‖z‖ ≤ r → |F z x| ≤ |F (b x) x|) :
    ChartFlat μ F :=
  chartFlat_of_dqm (add_nonneg hB (norm_nonneg A)) hδ hv
    (hu.dqm hw hp hδ hl) (remainder_lip hl) hsel

end Asymptotics.Intrinsic
end
