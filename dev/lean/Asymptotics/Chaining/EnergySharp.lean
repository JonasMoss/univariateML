module

public import Asymptotics.Chaining.EnergyPeeling
import all Asymptotics.Chaining.Shell

set_option linter.style.header false

/-! # Uniform local likelihood loss from a shell bound

The bounded shell coefficient suffices to control the centered remainder
on a fixed ball. The population curvature then absorbs the score and
the quadratic part of the remainder.

## Deviations

The score norm is restricted to an arbitrary bounded set. Applications
can remove this restriction by tightness of the normalized score.
-/

public section
open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.Chaining

variable {d : ℕ}
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X}
    {p : InteriorPoint (EuclideanSpace ℝ (Fin d))}
    {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ}
    {score : X → (EuclideanSpace ℝ (Fin d))}
    {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

theorem PeelingLocalLikelihood.residual_bound
    (H : PeelingLocalLikelihood ν p ℓ score J) (s : IIDSample P ν)
    {D : ℝ → ℝ≥0} (hb : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ H.radius → D r ≤ L)
    (ht : ShellTailBound 2 s ℓ score p.truth H.radius D)
    {c : ℝ} (hc : 0 < c) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ h : (EuclideanSpace ℝ (Fin d)), ‖h‖^2 ≤ H.radius^2 / 2 ∧
        2*c * max M (n * ‖h‖^2) ≤ sqrt (n : ℝ) *
          |empiricalProcess s (shellResidual ℓ score p.truth) n h ω|} < η := by
  obtain ⟨C,hC,tail⟩ := ht
  obtain ⟨L,hL⟩ := hb
  have hρ := H.radius_pos
  refine energy_peeling (D := fun h : (EuclideanSpace ℝ (Fin d)) ↦ ‖h‖^2)
    (E := fun n ω h ↦ sqrt (n : ℝ) * |empiricalProcess s (shellResidual ℓ score p.truth) n h ω|)
    (b := H.radius^2) (by positivity) hc (C := C.toReal * (L : ℝ)^2 / c^2)
    (by positivity) ?_ hη
  intro n hn U hu hb
  have hu' := one_pos.trans_le hu
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  let r := sqrt (U/n)
  have hr : 0 < r := by unfold r; positivity
  have hr' : r ≤ H.radius := sqrt_le_iff.mpr ⟨hρ.le,hb⟩
  have ha : 0 < c * sqrt U := by positivity
  refine (measure_mono ?_).trans ((tail r hr hr' n _ ha).trans ?_)
  · rintro ω ⟨h,hh,he⟩ hw
    have hhr : ‖h‖ ≤ r := le_sqrt_of_sq_le hh
    let u : Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1 := ⟨r⁻¹ • h, by
      rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
        ← div_eq_inv_mul]
      exact (div_le_iff₀ hr).mpr (by simpa using hhr)⟩
    have hu : r • (u : (EuclideanSpace ℝ (Fin d))) = h := by
      change r • (r⁻¹ • h) = h
      rw [smul_smul, mul_inv_cancel₀ hr.ne', one_smul]
    have hscale : empiricalProcess s (shellClass ℓ score p.truth r) n u ω =
        empiricalProcess s (shellResidual ℓ score p.truth) n h ω / r := by
      simp only [empiricalProcess, shellClass, hu, integral_div, normalizedScore, smul_eq_mul,
        ← sub_div, ← Finset.sum_div]
      ring
    have hg := hw u
    rw [hscale, abs_div, abs_of_pos hr] at hg
    have hd := mul_lt_mul_of_pos_left ((div_lt_iff₀ hr).mp hg) (sqrt_pos.mpr hn')
    have heq : sqrt (n : ℝ) * (c * sqrt U * r) = c * U := by
      unfold r
      rw [sqrt_div hu'.le]
      field_simp
      rw [sq_sqrt hu'.le]
    exact (not_lt_of_ge he) (hd.trans_eq heq)
  · refine (ENNReal.div_le_div (mul_le_mul' le_rfl
      (pow_le_pow_left' (ENNReal.coe_le_coe.mpr (hL r hr hr')) 2)) le_rfl).trans_eq ?_
    rw [show C.toReal * (L : ℝ)^2 / c^2 / U =
      C.toReal * (L : ℝ)^2 / (c * sqrt U)^2 by rw [mul_pow,sq_sqrt hu'.le]; field_simp,
      ENNReal.ofReal_div_of_pos (by positivity), ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ENNReal.ofReal_toReal hC.ne, ENNReal.ofReal_pow (by positivity),
      ENNReal.ofReal_pow ha.le, ENNReal.ofReal_coe_nnreal]

theorem PeelingLocalLikelihood.local_upper
    (H : PeelingLocalLikelihood ν p ℓ score J) (sample : IIDSample P ν)
    {D : ℝ → ℝ≥0} (hb : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ H.radius → D r ≤ L)
    (ht : ShellTailBound 2 sample ℓ score p.truth H.radius D) :
    ∃ b k : ℝ, 0 < b ∧ 0 < k ∧ ∀ R : ℝ, ∀ η : ℝ≥0∞, 0 < η →
      ∃ K : ℝ, 0 ≤ K ∧ ∀ᶠ n : ℕ in atTop,
        P {w | ‖normalizedScore sample score n w‖ ≤ R ∧
          ∃ θ, ‖θ-p.truth‖^2 ≤ b ∧ K - k * (n * ‖θ-p.truth‖^2) ≤
            sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth} < η := by
  obtain ⟨k,hk,hpos⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] _)
    H.positive
  obtain ⟨δ,hδ,hm⟩ := H.mean_expansion (k/8) (by positivity)
  have hρ := H.radius_pos
  refine ⟨min (H.radius^2/2) (δ^2/2),k/8,by positivity,by positivity,?_⟩
  intro R η hη
  obtain ⟨N,hN,hG⟩ := H.residual_bound sample hb ht (show 0 < k/16 by positivity) hη
  refine ⟨2*R^2/k + k/8*N,by positivity,?_⟩
  filter_upwards [hG,eventually_gt_atTop 0] with n hgn hn
  refine lt_of_le_of_lt (measure_mono ?_) hgn
  rintro w ⟨hw,θ,hθ,hbad⟩
  obtain ⟨hρ',hδ'⟩ := le_min_iff.mp hθ
  refine ⟨θ-p.truth,hρ',le_of_not_gt fun hg ↦ ?_⟩
  let h : (EuclideanSpace ℝ (Fin d)) := θ-p.truth
  let s := Real.sqrt (n : ℝ)
  let a := s • h
  let u := normalizedScore sample score n w
  let M := ∫ x, shellResidual ℓ score p.truth h x ∂ν
  let G := empiricalProcess sample (shellResidual ℓ score p.truth) n h w
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hsum : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ⟪u,a⟫ + s*G + (n : ℝ)*M := by
    have he : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) θ - ℓ (sample.obs i w) p.truth) := by
        simp [sampleLogLikelihood, Finset.sum_sub_distrib]
    rw [he]
    have hex (x : X) : ℓ x θ - ℓ x p.truth = ⟪score x,h⟫ + shellResidual ℓ score p.truth h x := by
      simp [shellResidual, h, sub_add_cancel, add_comm p.truth]
    simp only [hex, Finset.sum_add_distrib, ← sum_inner]
    dsimp [u, a, G, empiricalProcess, normalizedScore, h, M]
    change _ = ⟪s⁻¹ • (∑ i ∈ Finset.range n, score (sample.obs i w)), s • (θ-p.truth)⟫ + _ + _
    rw [real_inner_smul_left, real_inner_smul_right]
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    field_simp
    ring
  have hnorm : ‖a‖ = s*‖h‖ := by simp [a, norm_smul, Real.norm_of_nonneg hs.le]
  have hmean : M ≤ -(3*k/8)*‖h‖^2 := by
    have he := hm h (by change ‖h‖^2 ≤ _ at hρ'; nlinarith)
      (by change ‖h‖^2 ≤ _ at hδ'; nlinarith)
    have hj : k*‖h‖^2 ≤ ⟪J h,h⟫ := hpos h
    unfold M
    linarith only [(abs_le.mp he).2,hj]
  have hu : ⟪u,a⟫ ≤ 2*R^2/k + k/8*(n*‖h‖^2) := by
    refine (real_inner_le_norm u a).trans
      ((mul_le_mul_of_nonneg_right hw (norm_nonneg a)).trans ?_)
    rw [show (n:ℝ)*‖h‖^2 = ‖a‖^2 by rw [hnorm,mul_pow,hs2]]
    field_simp
    linarith only [sq_nonneg (4*R-k*‖a‖)]
  have hgr : s*G < 2*(k/16)*(N+(n:ℝ)*‖h‖^2) :=
    (mul_le_mul_of_nonneg_left (le_abs_self G) hs.le).trans_lt
      (hg.trans_le (mul_le_mul_of_nonneg_left
        (max_le (le_add_of_nonneg_right (by positivity)) (le_add_of_nonneg_left hN.le))
        (by positivity)))
  change 2*R^2/k + k/8*N - k/8*(n*‖h‖^2) ≤ _ at hbad
  rw [hsum] at hbad
  linarith only [hbad,hu,hgr,mul_le_mul_of_nonneg_left hmean (Nat.cast_nonneg n)]

end Asymptotics.Chaining
end
