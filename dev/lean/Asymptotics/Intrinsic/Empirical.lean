module

public import Asymptotics.Intrinsic.Gaussian
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# One local empirical condition for the intrinsic Gaussian limit

## Deviations

The residual expectation is supplied by integrable majorants on each ball.
This theorem uses law consistency for entry into a fixed small neighborhood.
It does not derive the majorants from a VC or definability assumption.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X} [IsProbabilityMeasure P]
    {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
variable {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}

/-- The scaled sum of centered iid observations preserves the second moment. -/
theorem scalar_energy (S : IIDSample P ν) {f : X → ℝ} (hm : Measurable f)
    (hi : MemLp f 2 ν) (hc : (∫ x, f x ∂ν) = 0) {n : ℕ} (hn : 0 < n) :
    (∫ ω, ((Real.sqrt n)⁻¹ * ∑ i ∈ Finset.range n, f (S.obs i ω)) ^ 2 ∂P) =
      ∫ x, f x ^ 2 ∂ν := by
  let Y (i : ℕ) := f ∘ S.obs i
  have hY (i : ℕ) : MemLp (Y i) 2 P := (S.law i).memLp_comp hi
  have hind : iIndepFun Y P := S.independent.comp (fun _ ↦ f) (fun _ ↦ hm)
  have hzero (i : ℕ) : (∫ ω, Y i ω ∂P) = 0 :=
    ((S.law i).integral_comp hi.aestronglyMeasurable).trans hc
  have hvar (i : ℕ) : variance (Y i) P = ∫ x, f x ^ 2 ∂ν := by
    rw [variance_of_integral_eq_zero (hY i).aemeasurable (hzero i)]
    exact (S.law i).integral_comp hi.integrable_sq.aestronglyMeasurable
  have hsum : MemLp (∑ i ∈ Finset.range n, Y i) 2 P :=
    memLp_finsetSum' (Finset.range n) fun i _ ↦ hY i
  have hz : (∫ ω, (∑ i ∈ Finset.range n, Y i) ω ∂P) = 0 := by
    simp only [Finset.sum_apply]
    rw [integral_finsetSum _ fun i _ ↦ (hY i).integrable one_le_two]
    simp [hzero]
  have hv := IndepFun.variance_sum (s := Finset.range n) (fun i _ ↦ hY i)
    (fun i _ j _ hij ↦ hind.indepFun hij)
  rw [variance_of_integral_eq_zero hsum.aemeasurable hz] at hv
  simp only [Finset.sum_apply, hvar, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at hv
  change (∫ ω, ((Real.sqrt n)⁻¹ * ∑ i ∈ Finset.range n, Y i ω) ^ 2 ∂P) = _
  simp_rw [mul_pow, integral_const_mul, hv, inv_pow, Real.sq_sqrt (Nat.cast_nonneg n)]
  rw [inv_mul_cancel_left₀ (by positivity : (n : ℝ) ≠ 0)]

theorem FlatModel.score_energy (H : FlatModel μ ν p Q s a T) (S : IIDSample P ν)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0) {n : ℕ} (hn : 0 < n) :
    (∫ ω, ‖normalizedScore S s n ω‖ ^ 2 ∂P) = ∫ x, ‖s x‖ ^ 2 ∂ν := by
  have coord (j : Fin d) : MemLp (fun x ↦ s x j) 2 ν := by
    have hcont : Continuous (fun x : V ↦ x j) := by fun_prop
    apply H.moment.norm.mono' (hcont.measurable.comp H.score).aestronglyMeasurable
    exact ae_of_all _ fun x ↦ PiLp.norm_apply_le (s x) j
  have proj (ω : Ω) (j : Fin d) : normalizedScore S s n ω j =
      (Real.sqrt n)⁻¹ * ∑ i ∈ Finset.range n, s (S.obs i ω) j := by
    simp [normalizedScore]
  have hi (j : Fin d) : Integrable (fun ω ↦ (normalizedScore S s n ω j) ^ 2) P := by
    have hv : MemLp (fun ω ↦ (Real.sqrt n)⁻¹ * ∑ i ∈ Finset.range n, s (S.obs i ω) j) 2 P :=
      (memLp_finsetSum (Finset.range n) (fun i _ ↦ (S.law i).memLp_comp (coord j))).const_mul
        (Real.sqrt n)⁻¹
    simpa only [proj] using hv.integrable_sq
  simp only [EuclideanSpace.norm_sq_eq, Real.norm_eq_abs, sq_abs]
  rw [integral_finsetSum _ (fun j _ ↦ hi j),
    integral_finsetSum _ (fun j _ ↦ (coord j).integrable_sq)]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  have hz : (∫ x, s x j ∂ν) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using hc (EuclideanSpace.single j 1)
  have hcont : Continuous (fun x : V ↦ x j) := by fun_prop
  simpa only [proj] using
    scalar_energy S (f := fun x ↦ s x j) (hcont.measurable.comp H.score) (coord j) hz hn


/-- Condition (E) in total-sum units. At radius r the expected supremum
of the centered remainder is o(√n r), uniformly for positive n. An
integrable majorant handles classes with nonmeasurable suprema. -/
def EmpiricalSmall (S : IIDSample P ν) (μ : Measure X) (p : X → ℝ)
    (Q : Set (X → ℝ)) (Z : ℕ → Ω → Lp ℝ 2 μ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∀ n : ℕ, 0 < n → ∃ B : Ω → ℝ, Integrable B P ∧ (∀ᵐ ω ∂P, 0 ≤ B ω) ∧
      (∫ ω, B ω ∂P) ≤ ε * (Real.sqrt n * r) ∧
      ∀ᵐ ω ∂P, ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
        |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q -
          ⟪Z n ω, scaled μ p n q⟫| ≤ B ω

variable {S : IIDSample P ν} {Z : ℕ → Ω → Lp ℝ 2 μ}

theorem majorant_probability {B : Ω → ℝ} {A : Set Ω} {b c : ℝ}
    (hi : Integrable B P) (hn : ∀ᵐ ω ∂P, 0 ≤ B ω)
    (ha : ∀ᵐ ω ∂P, ω ∈ A → b ≤ B ω) (hb : 0 < b)
    (hc : (∫ ω, B ω ∂P) ≤ b * c) : P.real A ≤ c := by
  apply le_of_mul_le_mul_left _ hb
  have hm := mul_meas_ge_le_integral_of_nonneg hn hi b
  refine le_trans (mul_le_mul_of_nonneg_left ?_ hb.le) (hm.trans hc)
  exact ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae ha)

/-- The linearization input on any subdomain of the original domain. -/
theorem EmpiricalSmall.linear (h : EmpiricalSmall S μ p Q Z)
    {D : Set (X → ℝ)} (hD : D ⊆ Q) (R ε η : ℝ) (hR : 0 < R) (he : 0 < ε) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω | ∃ q ∈ D, hellingerSq μ p q ≤ (R / Real.sqrt n) ^ 2 ∧
      ε ≤ |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q -
        ⟪Z n ω, scaled μ p n q⟫|} < η := by
  obtain ⟨ρ, hρ, hb⟩ := h (ε * (η / 2) / R) (by positivity)
  have hr : Tendsto (fun n : ℕ ↦ R / Real.sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [eventually_gt_atTop 0, hr.eventually (gt_mem_nhds hρ)] with n hn hr'
  have hs : 0 < Real.sqrt (n : ℝ) := by positivity
  obtain ⟨B, hi, hn', hm, hall⟩ := hb _ (div_pos hR hs) hr'.le n hn
  rw [mul_div_cancel₀ _ hs.ne', div_mul_cancel₀ _ hR.ne'] at hm
  refine lt_of_le_of_lt (majorant_probability hi hn' ?_ he hm) (half_lt_self hη)
  filter_upwards [hall] with ω hω
  rintro ⟨q, hq, hd, hf⟩
  exact hf.trans (hω q (hD hq) hd)


/-- A small fixed neighborhood suffices for *all* shell radii. The score
energy is constant in n, so no new moment hypothesis is needed. -/
theorem FlatModel.local_tail (H : FlatModel μ ν p Q s a T) (S : IIDSample P ν)
    (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (h : EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω))) :
    ∃ ρ C : ℝ, 0 < ρ ∧ 0 ≤ C ∧ ∀ᶠ n : ℕ in atTop, ∀ R : ℝ, 2 ≤ R →
      P {ω | ∃ q : {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2},
        n * hellingerSq μ p q.val ≤ 4 * R ^ 2 ∧
        R ^ 2 / 2 ≤ fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q.val} ≤
        ENNReal.ofReal (C / R) := by
  obtain ⟨ρ, hρ, hB⟩ := h 1 one_pos
  let m := ∫ x, ‖s x‖ ^ 2 ∂ν
  have hm : 0 ≤ m := integral_nonneg fun _ ↦ sq_nonneg _
  let C := 2 * (2 + 4 * (1 + m))
  refine ⟨ρ, C, hρ, by unfold C; positivity, ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  intro R hR
  have hR' : 0 < R := by linarith
  have hn' : 0 < (n : ℝ) := by positivity
  have hs := Real.sqrt_pos.mpr hn'
  let r := min ρ (2 * R / Real.sqrt n)
  have hr : 0 < r := by unfold r; positivity
  obtain ⟨B, hi, hnn, he, hall⟩ := hB r hr (min_le_left _ _) n hn
  have hbr : (∫ ω, B ω ∂P) ≤ 2 * R := by
    rw [one_mul] at he
    exact he.trans ((le_div_iff₀' hs).mp (min_le_right _ _))
  let W := normalizedScore S s n
  have hw : MemLp W 2 P :=
    (memLp_finsetSum (Finset.range n) (fun i _ ↦
      (S.law i).memLp_comp H.moment)).const_smul ((Real.sqrt n)⁻¹)
  have hw2 := (memLp_two_iff_integrable_sq_norm hw.aestronglyMeasurable).mp hw
  have hu : Integrable (fun ω ↦ 1 + ‖W ω‖ ^ 2) P := (integrable_const 1).add hw2
  have hU : Integrable (fun ω ↦ B ω + 4 * R * (1 + ‖W ω‖ ^ 2)) P :=
    hi.add (hu.const_mul _)
  rw [← ofReal_measureReal (μ := P)]
  apply ENNReal.ofReal_le_ofReal
  apply majorant_probability hU _ _ (show 0 < R ^ 2 / 2 by positivity)
  · have hu' : (∫ ω, 1 + ‖W ω‖ ^ 2 ∂P) = 1 + m := by
      rw [integral_add (integrable_const _) hw2, integral_const, probReal_univ, one_smul]
      exact congrArg (1 + ·) (H.score_energy S hc hn)
    have hmul : Integrable (fun ω ↦ 4 * R * (1 + ‖W ω‖ ^ 2)) P := hu.const_mul _
    rw [integral_add hi hmul, integral_const_mul, hu']
    rw [show R ^ 2 / 2 * (C / R) = 2 * R + 4 * R * (1 + m) by
      unfold C; field_simp]
    exact add_le_add_left hbr _
  · filter_upwards [hnn] with ω hb
    exact add_nonneg hb (by positivity)
  · filter_upwards [hall] with ω hω
    rintro ⟨q, hd, hhit⟩
    have hball : hellingerSq μ p q.val ≤ r ^ 2 := by
      have hsmall : hellingerSq μ p q.val ≤ (2 * R / Real.sqrt n) ^ 2 := by
        rw [div_pow, Real.sq_sqrt hn'.le, mul_pow]
        apply (le_div_iff₀' hn').mpr
        norm_num
        exact hd
      unfold r
      rcases le_total ρ (2 * R / Real.sqrt n) with hle | hle
      · rw [min_eq_left hle]; exact q.property.2
      · rw [min_eq_right hle]; exact hsmall
    have hnorm : ‖scaled μ p n q.val‖ ≤ 4 * R := by
      nlinarith only [H.scaled_sq n q.property.1, hd, hR, norm_nonneg (scaled μ p n q.val)]
    have hw' : ‖J (W ω)‖ ≤ 1 + ‖W ω‖ ^ 2 := by
      rw [J.norm_map]
      nlinarith [sq_nonneg (‖W ω‖ - 1)]
    have hinner := (real_inner_le_norm (J (W ω)) (scaled μ p n q.val)).trans
      (mul_le_mul hw' hnorm (norm_nonneg _) (by positivity))
    have hh := (abs_le.mp (hω q.val q.property.1 hball)).2
    unfold W at *
    linarith only [hh, hinner, hhit]

/-- The flat model conditions are inherited by arbitrary restrictions. -/
theorem FlatModel.restrict (H : FlatModel μ ν p Q s a T) {D : Set (X → ℝ)}
    (hD : D ⊆ Q) : FlatModel μ ν p D s a T := by
  refine ⟨H.law, H.truth, fun q hq ↦ H.trials q (hD hq), H.score, H.moment, H.isotropic,
    fun q hq ↦ H.representative q (hD hq), fun q hq ↦ H.isometry q (hD hq), ?_⟩
  intro ε he
  obtain ⟨ρ, hρ, hb⟩ := H.flat ε he
  refine ⟨ρ, hρ, fun r hr hrρ ↦ ?_⟩
  obtain ⟨B, hi, hm, hall⟩ := hb r hr hrρ
  exact ⟨B, hi, hm, hall.mono fun x hx q hq ↦ hx q (hD hq)⟩

/-- A bounded scaled chord is eventually inside every fixed Hellinger ball. -/
theorem FlatModel.reach_local (H : FlatModel μ ν p Q s a T)
    {ρ : ℝ} (hρ : 0 < ρ) {v : Lp ℝ 2 μ} {δ : ℝ}
    (h : ∀ᶠ n : ℕ in atTop, ∃ q ∈ Q, ‖scaled μ p n q - v‖ < δ) :
    ∀ᶠ n : ℕ in atTop, ∃ q ∈ {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2},
      ‖scaled μ p n q - v‖ < δ := by
  filter_upwards [h, eventually_gt_atTop 0, tendsto_natCast_atTop_atTop.eventually
    (eventually_ge_atTop ((δ + ‖v‖) ^ 2 / (4 * ρ ^ 2)))] with n hn hn' hlarge
  obtain ⟨q, hq, hv⟩ := hn
  refine ⟨q, ⟨hq, ?_⟩, hv⟩
  have hu := pow_le_pow_left₀ (norm_nonneg _) ((norm_le_norm_sub_add (scaled μ p n q) v).trans
    (add_le_add hv.le le_rfl)) 2
  rw [H.scaled_sq n hq] at hu
  apply le_of_mul_le_mul_left _ (show 0 < (n : ℝ) by positivity)
  linarith only [hu, (div_le_iff₀ (by positivity : 0 < 4 * ρ ^ 2)).mp hlarge]

/-- One local expected remainder bound replaces the two empirical inputs
of gaussian_limit. Law consistency permits the local restriction. -/
theorem FlatModel.gaussian_of_empirical [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hE : EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)))
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  obtain ⟨ρ, C, hρ, hC, ht⟩ := H.local_tail S J hc hE
  let D := {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2}
  have hd : D ⊆ Q := fun _ hq ↦ hq.1
  have hpD : p ∈ D := ⟨hp, by simp [hellingerSq, sq_nonneg]⟩
  refine (H.restrict hd).gaussian_limit S hpD J hc
    (fun u δ hδ ↦ H.reach_local hρ (hreach u δ hδ)) ⟨C, hC, ht⟩ (hE.linear hd) ?_ hm
  intro δ η hδ hη
  filter_upwards [hcons ρ _ hρ (half_pos hη), hf δ _ hδ (half_pos hη)] with n h1 h2
  let A := {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)}
  let B := {ω | ¬ Compares S p Q n ω (fit n ω) δ}
  refine lt_of_le_of_lt (le_trans (measureReal_mono ?_) (measureReal_union_le A B)) ?_
  · intro ω hbad
    by_cases hw : ω ∈ A
    · exact Or.inl hw
    exact Or.inr fun hq ↦ hbad ⟨⟨hq.1, le_of_not_gt hw⟩, hq.2.1,
      fun u hu ↦ hq.2.2 u (hd hu)⟩
  · change P.real A < η / 2 at h1
    change P.real B < η / 2 at h2
    linarith

/-- Observed residual before empirical centering. On the truth support
this equals the square-root residual divided by the true root, by
observed_residual. -/
noncomputable def scoreResidual (p q : X → ℝ) (s : X → V) (u : V) (x : X) : ℝ :=
  increment p q x - ⟪s x, u⟫

/-- For a frame aligned with the tangent projection, the process controlled
in (E) is exactly the centered sum of the observed residuals. -/
theorem FlatModel.centered_identity (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    {q : X → ℝ} (hq : q ∈ Q) (ha : J (a q) = T.starProjection (chord μ p q))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q -
      ⟪J (normalizedScore S s n ω), scaled μ p n q⟫ =
      (∑ i ∈ Finset.range n, scoreResidual p q s (a q) (S.obs i ω)) -
        n * (∫ x, scoreResidual p q s (a q) x ∂ν) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hproj (u : V) : ⟪J u, chord μ p q⟫ = ⟪u, a q⟫ := by
    have hh := T.starProjection_inner_eq_zero (chord μ p q) (J u) (hj u)
    rw [inner_sub_left, ← ha, J.inner_map_map, sub_eq_zero] at hh
    rw [real_inner_comm, hh, real_inner_comm]
  have hz : ⟪J (normalizedScore S s n ω), scaled μ p n q⟫ =
      ∑ i ∈ Finset.range n, ⟪s (S.obs i ω), a q⟫ := by
    rw [scaled, real_inner_smul_right, hproj, normalizedScore, real_inner_smul_left,
      sum_inner, mul_inv_cancel_left₀ (by positivity : Real.sqrt (n : ℝ) ≠ 0)]
  have hi : Integrable (increment p q) ν := by
    obtain ⟨hp, hpi, hpn, _⟩ := H.truth
    obtain ⟨hqm, hqi, hqn, _⟩ := H.trials q hq
    have hr : Integrable (LocalRootExtended.densityRatio p q) ν := by
      rw [H.law]
      exact LocalRootExtended.densityRatio_integrable hp hqm hpn hqn hpi hqi
    exact (hr.sub (integrable_const 1)).const_mul 2
  have hu : Integrable (fun x ↦ ⟪s x, a q⟫) ν := by
    have hcont : Continuous (fun x : V ↦ ⟪x, a q⟫) := continuous_id.inner continuous_const
    apply ((H.moment.integrable one_le_two).norm.mul_const ‖a q‖).mono'
      (hcont.measurable.comp H.score).aestronglyMeasurable
    exact ae_of_all _ fun _ ↦ abs_real_inner_le_norm _ _
  simp only [hz, fluctuation, Finset.card_range, scoreResidual, Finset.sum_sub_distrib,
    integral_sub hi hu, hc, sub_zero]
  rw [← H.law]
  ring

/-- Direct interface for a maximal inequality on centered residual sums. -/
theorem FlatModel.empirical_of_residual (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∀ n : ℕ, 0 < n → ∃ B : Ω → ℝ, Integrable B P ∧ (∀ᵐ ω ∂P, 0 ≤ B ω) ∧
        (∫ ω, B ω ∂P) ≤ ε * (Real.sqrt n * r) ∧
        ∀ᵐ ω ∂P, ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
          |(∑ i ∈ Finset.range n, scoreResidual p q s (a q) (S.obs i ω)) -
            n * (∫ x, scoreResidual p q s (a q) x ∂ν)| ≤ B ω) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  intro ε he
  obtain ⟨ρ, hρ, hb⟩ := h ε he
  refine ⟨ρ, hρ, fun r hr hrρ n hn ↦ ?_⟩
  obtain ⟨B, hi, hnn, hm, hall⟩ := hb r hr hrρ n hn
  refine ⟨B, hi, hnn, hm, ?_⟩
  filter_upwards [hall] with ω hω
  intro q hq hd
  rw [H.centered_identity S J hj hc hq (ha q hq) hn ω]
  exact hω q hq hd

end Asymptotics.Intrinsic
end
