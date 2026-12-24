module

public import Asymptotics.Intrinsic.Box
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# Maximize the raw chart remainder before projection

## Deviations

The chart is supplied with a uniform selector complexity bound, L²
differentiability at zero and local pairwise Lipschitz control. Coverage
of the entire local fitted class is required only for the transfer.
-/

@[expose] public section
open MeasureTheory TopologicalSpace RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "L" => Lp ℝ 2 μ
variable {F : EuclideanSpace ℝ (Fin d) → X → ℝ} {R : EuclideanSpace ℝ (Fin d) → Lp ℝ 2 μ}

section
variable [LinearOrder X] [Nonempty X]

/-- A maximal inequality for arbitrary actual versions of an L² family. -/
theorem chart_maximal {r a A : ℝ} (hr : 0 < r) (ha : 0 ≤ a) (hA : 0 ≤ A)
    (hv : ∀ h, ‖h‖ ≤ r → ⇑(R h) =ᵐ[μ] F h)
    (hu : ∀ h, ‖h‖ ≤ r → ‖R h‖ ≤ a)
    (hl : ∀ h k, ‖h‖ ≤ r → ‖k‖ ≤ r → ‖R h - R k‖ ≤ A * ‖h - k‖)
    {K : ℕ} {b : X → V} (hb : ∀ x, ‖b x‖ ≤ r)
    (hk : ∀ j, FewLevels (fun x ↦ b x j) K)
    (he : ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ |F h x|) (Set.range b) ∧
      ∀ h, ‖h‖ ≤ r → |F h x| ≤ |F (b x) x|) :
    ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) μ ∧
      (∫ x, B x ^ 2 ∂μ) ≤ a ^ 2 + 2 * a * (A * (d * (4 * K * r))) ∧
      ∀ᵐ x ∂μ, ∀ h, ‖h‖ ≤ r → |F h x| ≤ B x := by
  have : Nonempty ↥(Set.range b) := (Set.range_nonempty b).to_subtype
  obtain ⟨u,hu'⟩ := exists_dense_seq ↥(Set.range b)
  choose y hy using fun i ↦ (u i).property
  have hpath := selector_paths (z := R ∘ b) hr.le hA hb hk
    (fun x y ↦ hl _ _ (hb x) (hb y)) y
  obtain ⟨B,hi,hs,hdom⟩ := hpath.maximal ha (by positivity) (fun i ↦ hu _ (hb (y i)))
  refine ⟨B,hi,hs,?_⟩
  filter_upwards [he, hdom, ae_all_iff.mpr fun i ↦ hv _ (hb (y i))] with x hx hd hv'
  intro h hh
  refine (hx.2 h hh).trans ?_
  let f := fun z : ↥(Set.range b) ↦ |F z.val x|
  have hc : Continuous f := continuousOn_iff_continuous_domRestrict.mp hx.1
  apply hu'.induction_on (p := fun z ↦ f z ≤ B x) ⟨b x,x,rfl⟩ (isClosed_le hc continuous_const)
  intro i
  unfold f
  rw [← hy i, ← hv' i]
  exact hd i

end

/-- Uniform chart remainder estimate, in parameter radius. -/
def ChartFlat (μ : Measure X) (F : EuclideanSpace ℝ (Fin d) → X → ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) μ ∧ (∫ x, B x ^ 2 ∂μ) ≤ ε * r ^ 2 ∧
      ∀ᵐ x ∂μ, ∀ h, ‖h‖ ≤ r → |F h x| ≤ B x

theorem chartFlat_of_dqm [LinearOrder X] [Nonempty X] {A δ : ℝ} {K : ℕ}
    (hA : 0 ≤ A) (hδ : 0 < δ)
    (hv : ∀ h, ‖h‖ ≤ δ → ⇑(R h) =ᵐ[μ] F h)
    (hsmall : ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ h, ‖h‖ ≤ ρ → ‖R h‖ ≤ ε * ‖h‖)
    (hl : ∀ h k, ‖h‖ ≤ δ → ‖k‖ ≤ δ → ‖R h - R k‖ ≤ A * ‖h - k‖)
    (hsel : ∀ r : ℝ, 0 < r → r ≤ δ → ∃ b : X → V, (∀ x, ‖b x‖ ≤ r) ∧
      (∀ j, FewLevels (fun x ↦ b x j) K) ∧
      ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ |F h x|) (Set.range b) ∧
        ∀ h, ‖h‖ ≤ r → |F h x| ≤ |F (b x) x|) :
    ChartFlat μ F := by
  intro ε hε
  let C := A * (d * (4 * (K : ℝ)))
  have hc : 0 ≤ C := by unfold C; positivity
  let t := min 1 (ε / (1 + 2*C))
  have ht : 0 < t := by unfold t; positivity
  have ht' : t ^ 2 + 2 * t * C ≤ ε := by
    have h1 : t ≤ 1 := min_le_left _ _
    have h2 : t * (1 + 2*C) ≤ ε := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    nlinarith
  obtain ⟨ρ,hρ,hs⟩ := hsmall t ht
  refine ⟨min ρ δ, lt_min hρ hδ, fun r hr hr' ↦ ?_⟩
  obtain ⟨hrρ,hrδ⟩ := le_min_iff.mp hr'
  obtain ⟨b,hb,hk,he⟩ := hsel r hr hrδ
  obtain ⟨B,hi,hmean,hdom⟩ := chart_maximal hr (mul_pos ht hr).le hA
    (fun h hh ↦ hv h (hh.trans hrδ))
    (fun h hh ↦ (hs h (hh.trans hrρ)).trans (mul_le_mul_of_nonneg_left hh ht.le))
    (fun h k hh hk ↦ hl h k (hh.trans hrδ) (hk.trans hrδ)) hb hk he
  refine ⟨B,hi,hmean.trans ?_,hdom⟩
  exact le_trans (le_of_eq (by unfold C; ring)) (mul_le_mul_of_nonneg_right ht' (sq_nonneg r))

variable {p : X → ℝ} {Q : Set (X → ℝ)}
  {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]

/-- Projection can be taken after the envelope estimate. The chart need
only provide some tangent approximation and cover the local trials.
No definability of the projection coefficients is required. -/
theorem ChartFlat.project (hf : ChartFlat μ F) (eval : X → T →L[ℝ] ℝ)
    (hi : Integrable (fun x ↦ ‖eval x‖ ^ 2) μ)
    (hv : ∀ u : T, ⇑(u : Lp ℝ 2 μ) =ᵐ[μ] fun x ↦ eval x u)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    {M δ : ℝ} (hM : 0 < M) (hδ : 0 < δ)
    (cover : ∀ r : ℝ, 0 < r → r ≤ δ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∃ (h : V) (u : T), ‖h‖ ≤ M * r ∧
        F h = residual p q (fun x ↦ eval x u)) :
    UniformFlat μ p Q (fun q x ↦ eval x (T.orthogonalProjectionOnto (chord μ p q))) := by
  intro ε hε
  let B := ∫ x, ‖eval x‖ ^ 2 ∂μ
  have hb : 0 ≤ B := integral_nonneg fun _ ↦ sq_nonneg _
  let η := ε / ((2 + 2*B) * M ^ 2)
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨ρ,hρ,hflat⟩ := hf η hη
  refine ⟨min δ (ρ / M), lt_min hδ (by positivity), fun r hr hr' ↦ ?_⟩
  obtain ⟨hrδ,hrρ⟩ := le_min_iff.mp hr'
  obtain ⟨G,hg,he,hd⟩ := hflat (M*r) (by positivity)
    (by rw [mul_comm]; exact (le_div_iff₀ hM).mp hrρ)
  let b := η * (M*r) ^ 2
  have hb' : 0 ≤ b := by unfold b; positivity
  let D := fun x ↦ Real.sqrt (2 * G x ^ 2 + (2 * b) * ‖eval x‖ ^ 2)
  have hD (x) : D x ^ 2 = 2 * G x ^ 2 + (2 * b) * ‖eval x‖ ^ 2 :=
    Real.sq_sqrt (by positivity)
  refine ⟨D, ?_, ?_, ?_⟩
  · simp_rw [hD]
    exact (hg.const_mul 2).add (hi.const_mul _)
  · simp_rw [hD]
    rw [integral_add (hg.const_mul 2) (hi.const_mul _), integral_const_mul,
      integral_const_mul]
    refine (add_le_add (mul_le_mul_of_nonneg_left he (by norm_num : (0 : ℝ) ≤ 2))
      le_rfl).trans ?_
    change 2 * b + 2 * b * B ≤ ε * r ^ 2
    unfold b η
    field_simp
    exact le_of_eq (by ring)
  filter_upwards [hd] with x hx
  intro q hmem hdist
  obtain ⟨h,u,hh,hu⟩ := cover r hr hrδ q hmem hdist
  obtain ⟨hqi,hqn⟩ := hq q hmem
  let z := chord μ p q
  have herr : ‖z - (u : Lp ℝ 2 μ)‖ ^ 2 ≤ b := by
    rw [norm_sq_integral]
    refine (integral_mono_ae (Lp.memLp _).integrable_sq hg ?_).trans he
    filter_upwards [hd, Lp.coeFn_sub z (u : Lp ℝ 2 μ), chord_ae hp hn hqi hqn, hv u]
      with y hy hsub hch heval
    have hsq := pow_le_pow_left₀ (abs_nonneg _) (hy h hh) 2
    rw [hu, sq_abs] at hsq
    rw [hsub, Pi.sub_apply, heval]
    unfold z
    rw [hch]
    exact hsq
  let w := T.orthogonalProjectionOnto z
  have hw : ‖w - u‖ ^ 2 ≤ b := by
    have hle := T.norm_orthogonalProjectionOnto_apply_le (z - (u : Lp ℝ 2 μ))
    rw [map_sub, T.orthogonalProjectionOnto_mem_subspace_eq_self] at hle
    exact (pow_le_pow_left₀ (norm_nonneg _) hle 2).trans herr
  have hw' := pow_le_pow_left₀ (norm_nonneg _) ((eval x).le_opNorm (w-u)) 2
  rw [Real.norm_eq_abs, sq_abs, mul_pow, map_sub] at hw'
  have hw'' := hw'.trans (mul_le_mul_of_nonneg_left hw (sq_nonneg _))
  have hsq := pow_le_pow_left₀ (abs_nonneg _) (hx h hh) 2
  rw [sq_abs] at hsq
  have heq : residual p q (fun y ↦ eval y (T.orthogonalProjectionOnto (chord μ p q))) x =
      F h x - (eval x w - eval x u) := by
    rw [hu]
    unfold residual w z
    ring
  rw [heq]
  apply le_of_sq_le_sq _ (Real.sqrt_nonneg _)
  rw [sq_abs, hD]
  nlinarith only [hsq, hw'', sq_nonneg (F h x + (eval x w - eval x u))]

variable {Ω I : Type*} [MeasurableSpace Ω] [MeasurableSpace I]
    {P : Measure Ω} {U : Measure I}

/-- Thin boxes for the original chart. The target must equal the linear
prediction along the displacement, including its length. -/
def ChartBoxes (μ : Measure X) (P : Measure Ω) (U : Measure I)
    (w : V → Lp ℝ 2 μ) (A : V →L[ℝ] Lp ℝ 2 μ) (i : Fin d) : Prop :=
  ∀ h : ℕ → V, (∀ n, h n ≠ 0) → Tendsto h atTop (𝓝 0) → ∀ δ : ℝ, 0 < δ →
    ∃ (E : X → ℝ) (g : ℕ → Fin d → Ω → X → ℝ)
      (s : ℕ → Fin d → Ω → Lp ℝ 2 μ) (a : ℕ → Fin d → Lp ℝ 2 μ),
      GradientBox μ P U E g s a ∧ ∀ᶠ n in atTop, A (h n) = ‖h n‖ • a n i ∧
        ∀ y, ‖w (h n) - w 0 - ‖h n‖ • s n i y‖ ≤ δ * ‖h n‖

variable [SFinite μ] [IsProbabilityMeasure P] [IsProbabilityMeasure U]
    {w : EuclideanSpace ℝ (Fin d) → Lp ℝ 2 μ}
    {A : EuclideanSpace ℝ (Fin d) →L[ℝ] Lp ℝ 2 μ} {i : Fin d}

theorem ChartBoxes.dqm (h : ChartBoxes μ P U w A i) :
    ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ x, ‖x‖ ≤ ρ →
      ‖w x - w 0 - A x‖ ≤ ε * ‖x‖ := by
  intro ε hε
  by_contra! hbad
  choose x hx hgt using fun n : ℕ ↦ hbad (1 / ((n : ℝ) + 1)) (by positivity)
  have hx0 (n) : x n ≠ 0 := by
    intro he
    simpa [he] using hgt n
  have ht : Tendsto x atTop (𝓝 0) := squeeze_zero_norm hx
    tendsto_one_div_add_atTop_nhds_zero_nat
  obtain ⟨E,g,s,a,hbox,ha⟩ := h x hx0 ht (ε/2) (half_pos hε)
  obtain ⟨y,W,hc⟩ := hbox.select i
  obtain ⟨n,⟨he,hs⟩,hh⟩ := (ha.and (hc.strong.eventually (gt_mem_nhds (half_pos hε)))).exists
  apply (not_le.mpr (hgt n))
  rw [he]
  refine (norm_sub_le_norm_sub_add_norm_sub _ (‖x n‖ • s n i (y n)) _).trans ?_
  rw [← smul_sub, norm_smul, Real.norm_of_nonneg (norm_nonneg _)]
  refine (add_le_add (hs (y n)) (mul_le_mul_of_nonneg_left hh.le (norm_nonneg _))).trans ?_
  exact le_of_eq (by ring)

theorem ChartBoxes.differentiable (h : ChartBoxes μ P U w A i) :
    HasFDerivAt w A 0 := by
  rw [hasFDerivAt_iff_isLittleO_nhds_zero]
  apply Asymptotics.IsLittleO.of_bound
  intro ε hε
  obtain ⟨ρ,hρ,hh⟩ := h.dqm ε hε
  filter_upwards [Metric.closedBall_mem_nhds (0 : V) hρ] with x hx
  simpa only [zero_add] using hh x (by simpa using hx)

/-- The chart route from thin boxes and a tame selector to (U). -/
theorem ChartBoxes.chartFlat [LinearOrder X] [Nonempty X] (h : ChartBoxes μ P U w A i)
    {B δ : ℝ} {K : ℕ} (hB : 0 ≤ B) (hδ : 0 < δ)
    (hv : ∀ z, ‖z‖ ≤ δ → ⇑(w z - w 0 - A z) =ᵐ[μ] F z)
    (hl : ∀ z y, ‖z‖ ≤ δ → ‖y‖ ≤ δ → ‖w z - w y‖ ≤ B * ‖z - y‖)
    (hsel : ∀ r : ℝ, 0 < r → r ≤ δ → ∃ b : X → V, (∀ x, ‖b x‖ ≤ r) ∧
      (∀ j, FewLevels (fun x ↦ b x j) K) ∧
      ∀ᵐ x ∂μ, ContinuousOn (fun z ↦ |F z x|) (Set.range b) ∧
        ∀ z, ‖z‖ ≤ r → |F z x| ≤ |F (b x) x|) :
    ChartFlat μ F := by
  refine chartFlat_of_dqm (R := fun z ↦ w z - w 0 - A z)
    (add_nonneg hB (norm_nonneg A)) hδ hv h.dqm ?_ hsel
  intro z y hz hy
  rw [show w z - w 0 - A z - (w y - w 0 - A y) = w z - w y - A (z-y) by rw [map_sub]; abel,
    add_mul]
  exact (norm_sub_le _ _).trans (add_le_add (hl z y hz hy) (A.le_opNorm _))

end Asymptotics.Intrinsic
end
