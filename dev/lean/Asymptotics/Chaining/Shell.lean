module

public import Asymptotics.Chaining.Local
public import Asymptotics.Chaining.NormalLocation
public import Asymptotics.Local.Near
public import Mathlib.Analysis.InnerProductSpace.Calculus
public import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner

set_option linter.style.header false

/-!
# Shell local likelihoods

A local likelihood whose first-order residual is controlled by peeling
(`PeelingLocalLikelihood` with `PeelingBound`) has the usual root-n limit.
`ShellLocalLikelihood k` adds moment-`k` shell fields (`ShellFields`), for
`k = 2, 4, 6` and dimension `d < k`, which supply the peeling bound by
chaining. A bespoke empirical-process argument can supply a
`ShellTailBound` instead.
-/

public section

open Metric Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The unnormalized first-order residual. -/
@[expose] noncomputable def shellResidual {X : Type*} (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ)
    (score : X → (EuclideanSpace ℝ (Fin d))) (θ h : (EuclideanSpace ℝ (Fin d))) (x : X) : ℝ :=
  ℓ x (θ + h) - ℓ x θ - ⟪score x, h⟫

/-- Only the direction, not the radius, is an index of the chained process. -/
@[expose] noncomputable def shellClass {X : Type*} (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ)
    (score : X → (EuclideanSpace ℝ (Fin d))) (θ : (EuclideanSpace ℝ (Fin d))) (r : ℝ) (u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1)) (x : X) : ℝ :=
  shellResidual ℓ score θ (r • (u : (EuclideanSpace ℝ (Fin d)))) x / r

/-- Local quadratic structure with a peeling-controlled residual. -/
structure PeelingLocalLikelihood {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint V) (ℓ : X → V → ℝ) (score : X → V) (J : V ≃L[ℝ] V) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  measurable_score : Measurable score
  score_lp : MemLp score 2 ν
  centered : ∀ v : V, (∫ x, ⟪score x, v⟫ ∂ν) = 0
  mean_expansion : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h : V,
    ‖h‖ ≤ radius → ‖h‖ < δ →
    |(∫ x, shellResidual ℓ score p.truth h x ∂ν) + ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  positive : ∀ x, x ≠ 0 → 0 < ⟪J x,x⟫

/-- Moment-`k` shell fields at `θ`: the rescaled residual class is
`L^k`, continuous in the direction, and `k`-th moment Lipschitz with a
factor vanishing at radius zero. -/
structure ShellFields (k : ℕ) {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (θ : V) (ℓ : X → V → ℝ) (score : X → V) where
  radius : ℝ
  radius_pos : 0 < radius
  lipschitz : ℝ → ℝ≥0
  bounded : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ radius → lipschitz r ≤ L
  vanishing : Tendsto lipschitz (𝓝[>] 0) (𝓝 0)
  measurable_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, Measurable (shellClass ℓ score θ r u)
  lp_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, MemLp (shellClass ℓ score θ r u) k ν
  continuous_shell : ∀ r, 0 < r → r ≤ radius → ∀ x,
    Continuous (fun u ↦ shellClass ℓ score θ r u x)
  lip_shell : ∀ r, 0 < r → r ≤ radius → ∀ s t,
    (∫ x, (shellClass ℓ score θ r s x - shellClass ℓ score θ r t x)^k ∂ν) ≤
      (lipschitz r : ℝ)^k * dist s t ^ k
  order : k = 2 ∨ k = 4 ∨ k = 6

/-- A peeling local likelihood whose peeling bound comes from moment-`k`
chaining of the shell class. -/
structure ShellLocalLikelihood (k : ℕ) {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint V) (ℓ : X → V → ℝ) (score : X → V) (J : V ≃L[ℝ] V)
    extends PeelingLocalLikelihood ν p ℓ score J, ShellFields k ν p.truth ℓ score

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {k : ℕ} {θ : EuclideanSpace ℝ (Fin d)} {p : InteriorPoint (EuclideanSpace ℝ (Fin d))}
    {ℓ : X → EuclideanSpace ℝ (Fin d) → ℝ} {score : X → EuclideanSpace ℝ (Fin d)}
    {J : EuclideanSpace ℝ (Fin d) ≃L[ℝ] EuclideanSpace ℝ (Fin d)}

/-- Eventual relative empirical remainder control, sufficient for the
local quadratic comparison. -/
@[expose] def PeelingBound (sample : IIDSample P ν) (H : PeelingLocalLikelihood ν p ℓ score J) :
    Prop :=
  ∀ ε>0, ∀ η : ℝ≥0∞, 0<η → ∃ δ>0, δ≤H.radius ∧
    ∀ᶠ n : ℕ in atTop, P {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖≤δ →
      Real.sqrt (n:ℝ)*|empiricalProcess sample (shellResidual ℓ score p.truth) n h w|≤
        ε*(1+‖Real.sqrt (n:ℝ) • h‖^2)}<η

/-- A moment-`k` Markov bound for the maximum over each rescaled ball of
radius at most `ρ`, obtained by chaining or by any other empirical-process
argument. -/
@[expose] def ShellTailBound (k : ℕ) (sample : IIDSample P ν) (ℓ : X → V → ℝ) (score : X → V)
    (θ : V) (ρ : ℝ) (L : ℝ → ℝ≥0) : Prop :=
  ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ ρ → ∀ n (a : ℝ), 0 < a →
    P {w | ¬ ∀ u, |empiricalProcess sample (shellClass ℓ score θ r) n u w| < a}
      ≤ C * (L r : ℝ≥0∞)^k / ENNReal.ofReal a ^ k

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Exact relative expansion of the negative likelihood difference in
root-n coordinates, with the empirical and population remainder terms
separated. -/
theorem shell_relative_expansion {T : V →L[ℝ] V}
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (q : V) {ε : ℝ} (_hε : 0 ≤ ε)
    (hstoch : Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score θ) n (q-θ) w| ≤ ε * (1 + ‖Real.sqrt (n : ℝ) • (q-θ)‖^2))
    (hmean : |(∫ x, shellResidual ℓ score θ (q-θ) x ∂ν) +
      ⟪T (q - θ), q - θ⟫ / 2| ≤ ε * ‖q - θ‖^2) :
    let a := Real.sqrt (n : ℝ) • (q-θ)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
      (⟪T a,a⟫/2 - ⟪u,a⟫)| ≤ (2*ε)*(1+‖a‖^2) := by
  dsimp only
  let h : V := q-θ
  let s := Real.sqrt (n : ℝ)
  let a := s • h
  let u := normalizedScore sample score n w
  let M := ∫ x, shellResidual ℓ score θ h x ∂ν
  let G := empiricalProcess sample (shellResidual ℓ score θ) n h w
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hsum : sampleLogLikelihood sample ℓ n w q - sampleLogLikelihood sample ℓ n w θ =
      ⟪u,a⟫ + s*G + (n : ℝ)*M := by
    have he : sampleLogLikelihood sample ℓ n w q - sampleLogLikelihood sample ℓ n w θ =
      ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) q - ℓ (sample.obs i w) θ) := by
        simp [sampleLogLikelihood, Finset.sum_sub_distrib]
    rw [he]
    have hex (x : X) : ℓ x q - ℓ x θ = ⟪score x,h⟫ + shellResidual ℓ score θ h x := by
      simp [shellResidual, h, sub_add_cancel, add_comm θ]
    simp only [hex, Finset.sum_add_distrib, ← sum_inner]
    dsimp [u, a, G, empiricalProcess, normalizedScore, h, M]
    change _ = ⟪s⁻¹ • (∑ i ∈ Finset.range n, score (sample.obs i w)), s • (q-θ)⟫ + _ + _
    rw [real_inner_smul_left, real_inner_smul_right]
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    field_simp
    ring
  have hnorm : ‖a‖ = s*‖h‖ := by simp [a, norm_smul, Real.norm_of_nonneg hs.le]
  have hquad : ⟪T a,a⟫ = (n : ℝ)*⟪T h,h⟫ := by
    dsimp [a]
    rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← pow_two, hs2]
  change |(sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
    (⟪T a,a⟫/2 - ⟪u,a⟫)| ≤ _
  have he : (sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
      (⟪T a,a⟫/2 - ⟪u,a⟫) = -(s*G + (n : ℝ)*(M+⟪T h,h⟫/2)) := by
    rw [hquad]
    linarith [hsum]
  rw [he, abs_neg]
  calc
    _ ≤ |s*G| + |(n : ℝ)*(M+⟪T h,h⟫/2)| := abs_add_le _ _
    _ ≤ ε*(1+‖a‖^2) + (n : ℝ)*(ε*‖h‖^2) := by
      simp only [abs_mul]
      rw [abs_of_nonneg hs.le, abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg n)]
      exact add_le_add hstoch
        (mul_le_mul_of_nonneg_left hmean (Nat.cast_nonneg _))
    _ ≤ (2*ε)*(1+‖a‖^2) := by rw [hnorm, mul_pow, hs2]; nlinarith

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- `shell_relative_expansion` at the truth of a peeling likelihood. -/
theorem PeelingLocalLikelihood.relative_expansion (_H : PeelingLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (θ : V) {ε : ℝ} (hε : 0 ≤ ε)
    (hstoch : Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n (θ-p.truth) w| ≤ ε * (1 + ‖Real.sqrt (n : ℝ) • (θ-p.truth)‖^2))
    (hmean : |(∫ x, shellResidual ℓ score p.truth (θ-p.truth) x ∂ν) +
      ⟪J (θ - p.truth), θ - p.truth⟫ / 2| ≤ ε * ‖θ - p.truth‖^2) :
    let a := Real.sqrt (n : ℝ) • (θ-p.truth)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ (2*ε)*(1+‖a‖^2) :=
  shell_relative_expansion (θ := p.truth) (T := (J : V →L[ℝ] V)) sample hn w θ hε hstoch hmean

theorem PeelingLocalLikelihood.near_mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    (H : PeelingLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) (hTail : PeelingBound sample H) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Asymptotics.NearLocal.NearMaximizes sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let K := Metric.closedBall p.truth H.radius
  let a := rootNError m.estimate p.truth
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore sample score n w)
  let A (n : ℕ) (w : Ω) (θ : V) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : V) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample score n w,v⟫
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound (J : V →L[ℝ] V) H.positive
  have hlin : TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨ε, hε, hcmp⟩ := shell_quadratic_comparison (d := d) hk hR ht
    have he2 : 0 < ε/4 := by positivity
    obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion (ε/4) he2
    obtain ⟨δ₂, hδ₂, hδ₂H, hstoch⟩ := hTail (ε/4) he2 (η/4) hη'
    let r := min H.radius (min δ₁ δ₂)
    have hr : 0 < r := lt_min H.radius_pos (lt_min hδ₁ hδ₂)
    have hrH : r ≤ H.radius := min_le_left _ _
    have hr₁ : r ≤ δ₁ := (min_le_right _ _).trans (min_le_left _ _)
    have hr₂ : r ≤ δ₂ := (min_le_right _ _).trans (min_le_right _ _)
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := (hmax (ε/2) (by positivity)).eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ),hstoch] with n hnR hnnear hnmax hnsqrt hn hstoch_n
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ (m.estimate n w ∈ p.domain ∧ ∀ q ∈ p.domain,
      sampleLogLikelihood sample ℓ n w q ≤
        sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2)}
    let F := {w | ¬ ∀ h : V, ‖h‖ ≤ δ₂ →
      Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
        (ε/4)*(1+‖Real.sqrt (n : ℝ) • h‖^2)}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : m.estimate n w ∈ p.domain ∧ ∀ q ∈ p.domain,
        sampleLogLikelihood sample ℓ n w q ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2 :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ h : V, ‖h‖ ≤ δ₂ →
          Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
          (ε/4)*(1+‖Real.sqrt (n : ℝ) • h‖^2) := not_not.mp fun h ↦ hbad (Or.inr h)
      let θb := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
      have hθb : dist θb p.truth < r := by
        rw [dist_eq_norm, show θb - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by dsimp [θb]; abel,
          norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
        apply (div_lt_iff₀ hs).mpr
        exact hb.trans (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hnsqrt)
      let θb' : K := ⟨θb, Metric.mem_closedBall.mpr (hθb.le.trans hrH)⟩
      have hbscale : Real.sqrt (n : ℝ) • (θb-p.truth) = b n w := by
        dsimp [θb]
        rw [add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
      have han : ‖m.estimate n w - p.truth‖ < r := by simpa [dist_eq_norm] using ha
      have hbn : ‖θb - p.truth‖ < r := by simpa [dist_eq_norm] using hθb
      have haexp := H.relative_expansion sample hn w (m.estimate n w) he2.le
        (hstochw _ (han.le.trans hr₂)) (hmean _ (han.le.trans hrH) (han.trans_le hr₁))
      have hbexp := H.relative_expansion sample hn w θb he2.le
        (hstochw _ (hbn.le.trans hr₂)) (hmean _ (hbn.le.trans hrH) (hbn.trans_le hr₁))
      rw [show 2*(ε/4) = ε/2 by ring] at haexp hbexp
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ (ε/2)*(1+‖a n w‖^2) at haexp
      dsimp only at hbexp
      rw [hbscale] at hbexp
      change |A n w θb - q n w (b n w)| ≤ (ε/2)*(1+‖b n w‖^2) at hbexp
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        quadratic_growth (J : V →L[ℝ] V) H.symmetric hpos (J.apply_symm_apply _) _
      have hAa : A n w (m.estimate n w)-ε/2 ≤ A n w θb := by
        have hh := hmaxw.2 θb (H.ball_subset θb'.property)
        change sampleLogLikelihood sample ℓ n w θb ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2 at hh
        dsimp [A]
        linarith
      have haexp' : |(A n w (m.estimate n w)-ε/2)-q n w (a n w)| ≤ ε*(1+‖a n w‖^2) := by
        rw [show A n w (m.estimate n w)-ε/2-q n w (a n w) =
          (A n w (m.estimate n w)-q n w (a n w)) + (-ε/2) by ring]
        refine (abs_add_le _ _).trans ?_
        rw [abs_div,abs_neg,abs_of_pos hε,abs_of_pos (by norm_num : (0:ℝ)<2)]
        nlinarith [mul_nonneg hε.le (sq_nonneg ‖a n w‖)]
      have hbexp' := hbexp.trans (by nlinarith [mul_nonneg hε.le (sq_nonneg ‖b n w‖)] :
        (ε/2)*(1+‖b n w‖^2) ≤ ε*(1+‖b n w‖^2))
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp' hbexp' hAa)
    calc
      _ ≤ P (((B ∪ C) ∪ D) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ D) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) hstoch_n
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  refine ⟨hlin, hcons, ?_⟩
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

/-- Exact maximizers are near-maximizers. -/
theorem PeelingLocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    (H : PeelingLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) (hTail : PeelingBound sample H) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  refine H.near_mle_limit sample hTail m hcons ?_ hCLT
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun _ ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1, fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

/-- Gaussian efficiency in the library's common vocabulary. The score
moments supply the inverse-information CLT, and the global consistency
argument may be any route (e.g. block Wald). -/
theorem PeelingLocalLikelihood.efficient_mle_limit
    (H : PeelingLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) (hTail : PeelingBound sample H) (m : EstimatorSequence Ω V)
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I :=
  moments.efficient_of_symm hI sample (H.mle_limit sample hTail m hcons hmax)

/-- The near-maximizer version of `PeelingLocalLikelihood.efficient_mle_limit`. -/
theorem PeelingLocalLikelihood.efficient_near_mle_limit
    (H : PeelingLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) (hTail : PeelingBound sample H) (m : EstimatorSequence Ω V)
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Asymptotics.NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I :=
  moments.efficient_of_symm hI sample (H.near_mle_limit sample hTail m hcons hmax)

/-- A single event controls all dyadic shells, including the innermost
ball of radius one on the root-n scale. The constant term in the bound
allows the innermost ball to be treated without dividing by its radius. -/
theorem ShellTailBound.peeling {sample : IIDSample P ν} {ρ : ℝ} {L : ℝ → ℝ≥0}
    (hT : ShellTailBound k sample ℓ score θ ρ L) (hk : k ≠ 0) (hρ : 0 < ρ)
    (hL : Tendsto L (𝓝[>] 0) (𝓝 0))
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, δ ≤ ρ ∧ ∀ n : ℕ, 0 < n →
      P {w | ¬ ∀ h : V, ‖h‖ ≤ δ →
        Real.sqrt (n : ℝ) * |empiricalProcess sample
          (shellResidual ℓ score θ) n h w| ≤
          ε * (1 + ‖Real.sqrt (n : ℝ) • h‖^2)} < η := by
  obtain ⟨C,hC,hbound⟩ := hT
  let a := ε/4
  have ha : 0 < a := by dsimp [a]; positivity
  let τ := ENNReal.ofReal a ^ k
  have hτ : τ ≠ 0 := pow_ne_zero _ (ENNReal.ofReal_pos.mpr ha).ne'
  have hτ' : τ ≠ ∞ := ENNReal.pow_ne_top ENNReal.ofReal_ne_top
  let F (l : ℝ≥0) : ℝ≥0∞ := C * (l : ℝ≥0∞)^k / τ
  have hFc : Continuous F := (ENNReal.continuous_div_const _ hτ).comp
    ((ENNReal.continuous_const_mul hC.ne).comp
      (by
        have h := ENNReal.continuous_coe.comp (continuous_pow k : Continuous (fun l : ℝ≥0 ↦ l^k))
        simpa only [Function.comp_def, ENNReal.coe_pow] using h))
  have hF0 : F 0 = 0 := by simp [F, zero_pow hk, hk]
  -- Choose a smaller deterministic bound than η/2, so summing preserves strictness.
  obtain ⟨ζ,hζ,hζη⟩ : ∃ ζ : ℝ≥0∞, 0 < ζ ∧ ζ * 2 < η := by
    by_cases h : η = ∞
    · exact ⟨1, by norm_num, by simp [h]⟩
    · refine ⟨η/4, ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩, ?_⟩
      calc
        η/4*2 = η/2 := by rw [div_eq_mul_inv, mul_assoc]; congr 1; rw [← ENNReal.div_eq_inv_mul]; rw [← ENNReal.coe_inv_two, ← ENNReal.coe_ofNat 2, ← ENNReal.coe_ofNat 4, ← ENNReal.coe_div (by norm_num), ENNReal.coe_inj]; apply NNReal.eq; norm_num
        _ < η := ENNReal.half_lt_self hη.ne' h
  have hsmall2 : ∀ᶠ r in 𝓝[>] (0 : ℝ), F (L r) < ζ :=
    (hFc.continuousAt.tendsto.comp hL).eventually
      (by rw [hF0]; exact Iio_mem_nhds hζ)
  obtain ⟨ρ',hρ',hρsmall⟩ := Metric.mem_nhdsWithin_iff.mp hsmall2
  let δ := min ρ (ρ'/2)
  have hδ : 0 < δ := lt_min hρ (by positivity)
  have hδH : δ ≤ ρ := min_le_left _ _
  have hsmall' (r : ℝ) (hr : 0 < r) (hrδ : r ≤ δ) : F (L r) < ζ :=
    hρsmall ⟨(by
      rw [Metric.mem_ball, Real.dist_eq, sub_zero, abs_of_pos hr]
      exact hrδ.trans_lt ((min_le_right _ _).trans_lt (by linarith))), hr⟩
  refine ⟨δ,hδ,hδH,?_⟩
  intro n hn
  let s := Real.sqrt (n : ℝ)
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  let r (j : ℕ) := min δ ((2:ℝ)^j / s)
  have hr (j : ℕ) : 0 < r j := lt_min hδ (by positivity)
  have hrδ (j : ℕ) : r j ≤ δ := min_le_left _ _
  let Bad (j : ℕ) : Set Ω := {w | ¬ ∀ u,
    |empiricalProcess sample (shellClass ℓ score θ (r j)) n u w| < a * 2^j}
  have hBad (j : ℕ) : P (Bad j) ≤ ζ * (2⁻¹ : ℝ≥0∞)^j := by
    have hb := hbound (r j) (hr j) ((hrδ j).trans hδH) n (a*2^j) (by positivity)
    have heq : ENNReal.ofReal (a*2^j) ^ k =
        τ * ((2 : ℝ≥0∞)^j)^k := by
      rw [ENNReal.ofReal_mul ha.le, ENNReal.ofReal_pow (by norm_num : (0:ℝ) ≤ 2), mul_pow]
      norm_num [τ]
    rw [heq, div_eq_mul_inv, ENNReal.mul_inv (by simp [hτ]) (by simp [hτ']) , ← mul_assoc, ← div_eq_mul_inv, ← div_eq_mul_inv] at hb
    change P (Bad j) ≤ F (L (r j)) / ((2 : ℝ≥0∞)^j)^k at hb
    refine hb.trans ?_
    simp only [div_eq_mul_inv, ENNReal.inv_pow]
    apply mul_le_mul' (hsmall' _ (hr j) (hrδ j)).le
    have hle : (2⁻¹ : ℝ≥0∞)^k ≤ 2⁻¹ :=
      pow_le_of_le_one (ENNReal.inv_pos.2 ENNReal.ofNat_ne_top).le (ENNReal.inv_le_one.2 one_le_two) hk
    rw [← pow_mul, mul_comm j, pow_mul]
    exact pow_le_pow_left' hle j
  have hunion : P (⋃ j, Bad j) < η := calc
    _ ≤ ∑' j, P (Bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ζ * (2⁻¹ : ℝ≥0∞)^j := tsum_le_tsum hBad
    _ = ζ * 2 := by rw [ENNReal.tsum_mul_left, ENNReal.tsum_geometric_two]
    _ < η := hζη
  apply lt_of_le_of_lt (measure_mono ?_) hunion
  intro w hw
  by_contra hnot
  have hgood (j : ℕ) : ∀ u, |empiricalProcess sample
      (shellClass ℓ score θ (r j)) n u w| < a*2^j := by
    exact not_not.mp (fun hh ↦ hnot (mem_iUnion.mpr ⟨j,hh⟩))
  push Not at hw
  obtain ⟨h,hh,hfail⟩ := hw
  let v := s * ‖h‖
  have hv : 0 ≤ v := by dsimp [v]; positivity
  have hj : ∃ j : ℕ, v ≤ (2:ℝ)^j ∧ (2:ℝ)^j ≤ 2 * max 1 v := by
    by_cases hsmall : v ≤ 1
    · exact ⟨0, by simpa, by simp; linarith [le_max_left (1:ℝ) v]⟩
    · obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near (le_of_not_ge hsmall) (by norm_num : (1:ℝ) < 2)
      refine ⟨j+1,hj'.le,?_⟩
      rw [pow_succ]
      linarith [hj.trans (le_max_right 1 v)]
  obtain ⟨j,hj,hj'⟩ := hj
  have hhr : ‖h‖ ≤ r j := le_min hh ((le_div_iff₀ hs).mpr (by simpa [v, mul_comm] using hj))
  let u : Metric.closedBall (0 : V) 1 := ⟨(r j)⁻¹ • h, by
    rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
      ← div_eq_inv_mul]
    exact (div_le_iff₀ (hr j)).mpr (by simpa using hhr)⟩
  have hu : r j • (u : V) = h := by
    change r j • ((r j)⁻¹ • h) = h
    rw [smul_smul, mul_inv_cancel₀ (hr j).ne', one_smul]
  have hscale : empiricalProcess sample (shellClass ℓ score θ (r j)) n u w =
      empiricalProcess sample (shellResidual ℓ score θ) n h w / r j := by
    simp only [empiricalProcess, shellClass, hu, integral_div, normalizedScore, smul_eq_mul,
      ← sub_div, ← Finset.sum_div]
    ring
  have hg := hgood j u
  rw [hscale, abs_div, abs_of_pos (hr j)] at hg
  have hg' := (div_lt_iff₀ (hr j)).mp hg
  have hrj : s * r j ≤ (2:ℝ)^j := by
    rw [mul_comm]
    exact (le_div_iff₀ hs).mp (min_le_right _ _)
  have hst := mul_le_mul_of_nonneg_left hg'.le hs.le
  have hst' : s * |empiricalProcess sample (shellResidual ℓ score θ) n h w| ≤
      a * ((2:ℝ)^j)^2 := by
    calc
      _ ≤ s * (a*2^j * r j) := hst
      _ = (a*2^j) * (s*r j) := by ring
      _ ≤ (a*2^j) * 2^j := mul_le_mul_of_nonneg_left hrj (by positivity)
      _ = _ := by ring
  have hsq := pow_le_pow_left₀ (by positivity : 0 ≤ (2:ℝ)^j) hj' 2
  have hmax : (max 1 v)^2 ≤ 1 + v^2 := by
    by_cases hv' : v ≤ 1
    · rw [max_eq_left hv']; nlinarith
    · rw [max_eq_right (le_of_not_ge hv')]; linarith
  apply (not_lt_of_ge ?_) hfail
  rw [norm_smul, Real.norm_of_nonneg hs.le]
  change _ ≤ ε * (1 + v^2)
  calc
    _ ≤ a * ((2:ℝ)^j)^2 := hst'
    _ ≤ a * (2*max 1 v)^2 := mul_le_mul_of_nonneg_left hsq ha.le
    _ = ε * (max 1 v)^2 := by dsimp [a]; ring
    _ ≤ _ := mul_le_mul_of_nonneg_left hmax he.le

/-- A shell tail bound with a vanishing factor gives the peeling bound. -/
theorem PeelingLocalLikelihood.peelingBound_of_tail (H : PeelingLocalLikelihood ν p ℓ score J)
    {sample : IIDSample P ν} {L : ℝ → ℝ≥0}
    (hT : ShellTailBound k sample ℓ score p.truth H.radius L) (hk : k ≠ 0)
    (hL : Tendsto L (𝓝[>] 0) (𝓝 0)) : PeelingBound sample H := by
  intro ε he η hη
  obtain ⟨δ, hδ, hδH, hB⟩ := hT.peeling hk H.radius_pos hL ε he η hη
  exact ⟨δ, hδ, hδH, (eventually_gt_atTop 0).mono hB⟩

/-- Moment-`k` chaining for the rescaled shell class, followed by Markov's
inequality for its maximum. The constant does not depend on the radius;
the vanishing Lipschitz factor stays outside it. -/
theorem ShellFields.tailBound (H : ShellFields k ν θ ℓ score)
    (hd : 0 < d) (hdk : d < k) (sample : IIDSample P ν) :
    ShellTailBound k sample ℓ score θ H.radius H.lipschitz := by
  have hke : Even k := by rcases H.order with rfl | rfl | rfl <;> decide
  have hk0 : k ≠ 0 := by omega
  let K := Metric.closedBall (0 : V) 1
  obtain ⟨c,hc,hcov⟩ := compact_subtype_coveringExponent hd (isCompact_closedBall (0 : V) 1)
  let β : ℝ≥0 := 1/8
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  have hdk' : (d : ℝ) < k := by exact_mod_cast hdk
  have hβ : 0 < β := by norm_num [β]
  have hβ' : (β : ℝ) < ((k : ℝ) - d) / k := by
    have hk6 : (k : ℝ) ≤ 6 := by
      exact_mod_cast (show k ≤ 6 by rcases H.order with h | h | h <;> omega)
    have hdk1 : (d : ℝ) + 1 ≤ k := by exact_mod_cast (show d + 1 ≤ k from hdk)
    rw [lt_div_iff₀ (hd'.trans hdk')]
    norm_num [β]
    linarith
  refine ⟨kolmogorovConst k * constL c d k k β, ENNReal.mul_lt_top ENNReal.coe_lt_top
    (constL_lt_top hc.ne hd' (hd'.trans hdk') hdk' hβ'), ?_⟩
  intro r hr hrH n a ha
  let f := shellClass ℓ score θ r
  let G := empiricalProcess sample f n
  let z : K := ⟨0, Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by
    have hfz (x : X) : f z x = 0 := by
      change shellResidual ℓ score θ (r • (0 : V)) x / r = 0
      simp [shellResidual]
    simp [G, empiricalProcess, normalizedScore, hfz]
  have hG := empiricalProcess_kolmogorov_pow H.order sample f
    (H.measurable_shell r hr hrH) (H.lp_shell r hr hrH) (H.lipschitz r) (H.lip_shell r hr hrH) n
  have hcont := empiricalProcess_continuous hke hk0 sample f (H.lp_shell r hr hrH)
    (H.lipschitz r) (H.lip_shell r hr hrH) (H.continuous_shell r hr hrH) n
  let B (w : Ω) := ⨆ u : K, ENNReal.ofReal |G u w| ^ k
  have hpoint (w : Ω) (u : K) : ENNReal.ofReal |G u w| ^ k = edist (G u w) (G z w) ^ (k : ℝ) := by
    simp [hz, edist_dist, ENNReal.rpow_natCast]
  have hmom : (∫⁻ w, B w ∂P) ≤
      (kolmogorovConst k * constL c d k k β : ℝ≥0∞) * (H.lipschitz r : ℝ≥0∞)^k := by
    have hdist (u : K) : edist u z ≤ (1 : ℝ≥0) := by
      rw [edist_dist]
      apply ENNReal.ofReal_le_iff_le_toReal (by simp) |>.mpr
      change dist (u : V) 0 ≤ 1
      exact u.property
    have hb := continuous_process_modulus_bound (p := k) hcov hd' hdk' hβ hG hcont 1
    calc
      _ ≤ (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ (1 : ℝ≥0)}),
          edist (G s w) (G t w) ^ (k : ℝ) ∂P) :=
        lintegral_mono fun w ↦ iSup_le fun u ↦
          le_iSup_of_le u (le_iSup_of_le ⟨z, hdist u⟩ (hpoint w u).le)
      _ ≤ _ := by
        convert hb using 1
        push_cast
        simp only [ENNReal.one_rpow, one_mul]
        ring
  obtain ⟨D,hD,hdense⟩ := TopologicalSpace.exists_countable_dense K
  let : Countable D := hD
  let B' (w : Ω) := ⨆ u : D, edist (G u w) (G z w) ^ (k : ℝ)
  have hm : AEMeasurable B' P := AEMeasurable.iSup fun u ↦ hG.aemeasurable_edist.pow_const _
  have he (w : Ω) : B w = B' w := by
    apply le_antisymm
    · let A : Set K := {u | edist (G u w) (G z w) ^ (k : ℝ) ≤ B' w}
      have hclosed : IsClosed A := isClosed_le
        (ENNReal.continuous_rpow_const.comp (continuous_edist.comp ((hcont w).prodMk continuous_const)))
        continuous_const
      have hsub : D ⊆ A := fun u hu ↦ le_iSup (fun v : D ↦ edist (G v w) (G z w) ^ (k : ℝ)) ⟨u,hu⟩
      have hcl := hclosed.closure_subset_iff.mpr hsub
      rw [hdense.closure_eq] at hcl
      exact iSup_le fun u ↦ (hpoint w u).le.trans (hcl (mem_univ u))
    · exact iSup_le fun u ↦ (hpoint w u).ge.trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ k) u)
  have hmB : AEMeasurable B P := hm.congr (ae_of_all _ fun w ↦ (he w).symm)
  calc
    _ ≤ P {w | ENNReal.ofReal a ^ k ≤ B w} := by
      apply measure_mono
      intro w hw
      push Not at hw
      obtain ⟨u,hu⟩ := hw
      exact (pow_le_pow_left' (ENNReal.ofReal_le_ofReal hu) k).trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ k) u)
    _ ≤ (∫⁻ w, B w ∂P) / ENNReal.ofReal a ^ k :=
      meas_ge_le_lintegral_div hmB (pow_ne_zero _ (ENNReal.ofReal_pos.mpr ha).ne')
        (ENNReal.pow_ne_top ENNReal.ofReal_ne_top)
    _ ≤ _ := ENNReal.div_le_div hmom le_rfl

/-- Shell fields give the dyadic peeling event of `ShellTailBound.peeling`. -/
theorem ShellFields.peeling (H : ShellFields k ν θ ℓ score)
    (hd : 0 < d) (hdk : d < k) (sample : IIDSample P ν)
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, δ ≤ H.radius ∧ ∀ n : ℕ, 0 < n →
      P {w | ¬ ∀ h : V, ‖h‖ ≤ δ →
        Real.sqrt (n : ℝ) * |empiricalProcess sample
          (shellResidual ℓ score θ) n h w| ≤
          ε * (1 + ‖Real.sqrt (n : ℝ) • h‖^2)} < η :=
  (H.tailBound hd hdk sample).peeling (by omega) H.radius_pos H.vanishing ε he η hη

/-- The peeling bound of a shell local likelihood, by chaining at order
`k > d`. Use it with the `PeelingLocalLikelihood` limit theorems, e.g.
`H.efficient_mle_limit sample (H.peelingBound hd hdk sample) ...`. -/
theorem ShellLocalLikelihood.peelingBound (H : ShellLocalLikelihood k ν p ℓ score J)
    (hd : 0 < d) (hdk : d < k) (sample : IIDSample P ν) :
    PeelingBound sample H.toPeelingLocalLikelihood :=
  H.toPeelingLocalLikelihood.peelingBound_of_tail (H.toShellFields.tailBound hd hdk sample)
    (by omega) H.vanishing

/-- The centered linear residual has a local Lipschitz envelope with
vanishing `k`-th moment. This hypothesis allows moving joins: the envelope
may be large on a crossing strip, as long as it vanishes almost everywhere
as the shell shrinks. -/
theorem shell_fields_of_residual_envelope (k : ℕ) (hk : k = 2 ∨ k = 4 ∨ k = 6)
    {ρ : ℝ} (hρ : 0<ρ) (ℓ : X → V → ℝ) (score : X → V)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hs : Measurable score)
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : MemLp B k ν)
    (Br : ℝ → X → ℝ)
    (hm : ∀ r, 0<r → r≤ρ → Measurable (Br r))
    (hnon : ∀ r x, 0≤Br r x)
    (hbound : ∀ r, 0<r → r≤ρ → ∀ x, Br r x≤|B x|)
    (hlim : ∀ᵐ x ∂ν, Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0))
    (hlip : ∀ r, 0<r → r≤ρ → ∀ x q q',
      q∈Metric.closedBall θ r → q'∈Metric.closedBall θ r →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤Br r x*‖q-q'‖) :
    ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∀ r, 0<r → r≤ρ →
        (∀ u, Measurable (shellClass ℓ score θ r u)) ∧
        (∀ u, MemLp (shellClass ℓ score θ r u) k ν) ∧
        (∀ x, Continuous (fun u ↦ shellClass ℓ score θ r u x)) ∧
        (∀ s t, (∫ x, (shellClass ℓ score θ r s x -
          shellClass ℓ score θ r t x)^k ∂ν) ≤ (L r : ℝ)^k * dist s t ^ k) := by
  have hke : Even k := by rcases hk with rfl | rfl | rfl <;> decide
  have hk0 : k ≠ 0 := by rcases hk with rfl | rfl | rfl <;> decide
  have hkinv : (k : ℝ)⁻¹ * k = 1 := inv_mul_cancel₀ (by exact_mod_cast hk0)
  let K := Metric.closedBall (0 : V) 1
  let z (r : ℝ) (u : K) := θ+r • (u : V)
  have hz (r : ℝ) (hr : 0<r) (u : K) : z r u∈Metric.closedBall θ r := by
    rw [Metric.mem_closedBall,dist_eq_norm]
    dsimp [z]
    rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg hr.le]
    have hu : ‖(u : V)‖≤1 := by
      have hu := Metric.mem_closedBall.mp u.property
      rwa [dist_zero_right] at hu
    simpa using mul_le_mul_of_nonneg_left hu hr.le
  have hBrLp (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) :
      MemLp (Br r) k ν :=
    hB.norm.mono' (hm r hr hrρ).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (hnon r x)]
        simpa only [Real.norm_eq_abs] using hbound r hr hrρ x)
  let Mk (r : ℝ) := ∫ x, Br r x ^ k ∂ν
  have hMknon (r : ℝ) : 0≤Mk r := integral_nonneg fun x ↦ pow_nonneg (hnon r x) k
  let L (r : ℝ) : ℝ≥0 := ⟨(Mk r)^((k:ℝ)⁻¹),Real.rpow_nonneg (hMknon r) _⟩
  have hL (r : ℝ) : (L r : ℝ)^k=Mk r := by
    change ((Mk r)^((k:ℝ)⁻¹))^k=_
    rw [← Real.rpow_natCast,← Real.rpow_mul (hMknon r),hkinv,Real.rpow_one]
  have hBk := integrable_pow_of_memLp hB.norm k le_rfl
  have hMkle (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) :
      Mk r ≤ ∫ x, |B x|^k ∂ν := by
    apply integral_mono (integrable_pow_of_memLp (hBrLp r hr hrρ) k le_rfl)
      (by simpa only [Real.norm_eq_abs] using hBk)
    intro x
    exact pow_le_pow_left₀ (hnon r x) (hbound r hr hrρ x) k
  have hevr : ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r ∧ r≤ρ := by
    apply Metric.mem_nhdsWithin_iff.mpr
    refine ⟨ρ,hρ,?_⟩
    intro r hr
    exact ⟨hr.2,(by simpa [Real.dist_eq,abs_of_pos (show 0<r from hr.2)] using hr.1 : r<ρ).le⟩
  have hMlim : Tendsto Mk (𝓝[>] 0) (𝓝 0) := by
    have hh := tendsto_integral_filter_of_dominated_convergence (μ := ν)
      (F := fun r x ↦ Br r x^k) (f := fun _ ↦ (0:ℝ)) (fun x ↦ |B x|^k)
      (hevr.mono fun r hr ↦ ((hm r hr.1 hr.2).pow_const k).aestronglyMeasurable)
      (hevr.mono fun r hr ↦ ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (pow_nonneg (hnon r x) k)]
        exact pow_le_pow_left₀ (hnon r x) (hbound r hr.1 hr.2 x) k)
      (by simpa only [Real.norm_eq_abs] using hBk)
      (hlim.mono fun x hx ↦ by simpa [zero_pow hk0] using hx.pow k)
    simpa [Mk] using hh
  have hLlim : Tendsto L (𝓝[>] 0) (𝓝 0) := by
    apply NNReal.tendsto_coe.mp
    change Tendsto (fun r ↦ Mk r^((k:ℝ)⁻¹)) (𝓝[>] 0) (𝓝 (0:ℝ))
    have hc := (Real.continuous_rpow_const (inv_nonneg.mpr (Nat.cast_nonneg k))).continuousAt
      (x := (0:ℝ))
    simpa [L,Function.comp_def,Real.zero_rpow (inv_ne_zero (Nat.cast_ne_zero.mpr hk0))]
      using hc.tendsto.comp hMlim
  let M : ℝ≥0 := ⟨(∫ x, |B x|^k ∂ν)^((k:ℝ)⁻¹),Real.rpow_nonneg
    (integral_nonneg fun x ↦ pow_nonneg (abs_nonneg _) k) _⟩
  have hM : (M:ℝ)^k=∫ x, |B x|^k ∂ν := by
    change ((∫ x, |B x|^k ∂ν)^((k:ℝ)⁻¹))^k=_
    rw [← Real.rpow_natCast,← Real.rpow_mul (integral_nonneg fun x ↦ pow_nonneg (abs_nonneg _) k),
      hkinv,Real.rpow_one]
  refine ⟨L,⟨M,fun r hr hrρ ↦ ?_⟩,hLlim,?_⟩
  · have hh : (L r : ℝ)^k≤(M:ℝ)^k := by rw [hL,hM]; exact hMkle r hr hrρ
    exact (pow_le_pow_iff_left₀ (L r).property M.property hk0).mp hh
  intro r hr hrρ
  let f := shellClass ℓ score θ r
  have hf (u : K) : Measurable (f u) := by
    unfold f shellClass shellResidual
    exact (((hℓ _).sub (hℓ _)).sub (hs.inner_const (𝕜 := ℝ) (c := r • (u : V)))).div_const _
  have hf0 (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by
    change shellResidual ℓ score θ (r • (0:V)) x/r=0
    simp [shellResidual]
  have hpt (s t : K) (x : X) : |f s x-f t x|≤Br r x*dist s t := by
    have he : f s x-f t x=(ℓ x (z r s)-ℓ x (z r t)-⟪score x,z r s-z r t⟫)/r := by
      simp [f,shellClass,shellResidual,z,inner_sub_right,← sub_div]
      ring
    rw [he,abs_div,abs_of_pos hr]
    apply (div_le_iff₀ hr).mpr
    have h := hlip r hr hrρ x (z r s) (z r t) (hz r hr s) (hz r hr t)
    have hdist : ‖z r s-z r t‖=r*dist s t := by
      dsimp [z]
      rw [add_sub_add_left_eq_sub,← smul_sub,norm_smul,Real.norm_of_nonneg hr.le]
      rfl
    rw [hdist] at h
    exact h.trans_eq (by ring)
  have hLp (u : K) : MemLp (f u) k ν := by
    refine (hBrLp r hr hrρ).mono' (hf u).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    have h := hpt u ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x
    rw [hf0,sub_zero] at h
    have hd : dist u (⟨0,Metric.mem_closedBall_self zero_le_one⟩ : K)≤1 := u.property
    rw [Real.norm_eq_abs]
    exact h.trans (by simpa using mul_le_mul_of_nonneg_left hd (hnon r x))
  refine ⟨hf,hLp,?_,?_⟩
  · intro x
    have hzm : Continuous (z r) := continuous_const.add (continuous_subtype_val.const_smul r)
    have hc := (hcont x).comp_continuous hzm
      (fun u ↦ Metric.closedBall_subset_closedBall hrρ (hz r hr u))
    exact ((hc.sub continuous_const).sub
      (continuous_const.inner (continuous_subtype_val.const_smul r))).div_const r
  · intro s t
    rw [hL]
    have hi := integrable_pow_of_memLp ((hLp s).sub (hLp t)) k le_rfl
    have hj := (integrable_pow_of_memLp (hBrLp r hr hrρ) k le_rfl).mul_const (dist s t^k)
    rw [← integral_mul_const]
    apply integral_mono hi hj
    intro x
    have h := pow_le_pow_left₀ (abs_nonneg _) (hpt s t x) k
    rw [hke.pow_abs, mul_pow] at h
    exact h

/-- Score continuity and an `L^k` envelope yield shell Lipschitz constants
tending to zero. Derivatives are only required within the convex ball. -/
theorem shell_fields_of_score (k : ℕ) (hk : k = 2 ∨ k = 4 ∨ k = 6)
    {ρ : ℝ} (hρ : 0 < ρ)
    (ℓ : X → V → ℝ) (S : X → V → V)
    (hℓ : ∀ z, Measurable (fun x ↦ ℓ x z))
    (hm : ∀ z, Measurable (fun x ↦ S x z))
    (hder : ∀ x z, z ∈ Metric.closedBall θ ρ →
      HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x z)) (Metric.closedBall θ ρ) z)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : MemLp B k ν)
    (henv : ∀ x z, z ∈ Metric.closedBall θ ρ → ‖S x z‖ ≤ B x) :
    ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0 < r → r ≤ ρ → L r ≤ M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∀ r, 0 < r → r ≤ ρ →
        (∀ u, Measurable (shellClass ℓ (fun x ↦ S x θ) θ r u)) ∧
        (∀ u, MemLp (shellClass ℓ (fun x ↦ S x θ) θ r u) k ν) ∧
        (∀ x, Continuous (fun u ↦ shellClass ℓ (fun x ↦ S x θ) θ r u x)) ∧
        (∀ s t, (∫ x, (shellClass ℓ (fun x ↦ S x θ) θ r s x -
          shellClass ℓ (fun x ↦ S x θ) θ r t x)^k ∂ν) ≤ (L r : ℝ)^k * dist s t ^ k) := by
  let K := Metric.closedBall (0 : V) 1
  have hθ : θ ∈ Metric.closedBall θ ρ := Metric.mem_closedBall_self hρ.le
  let z (r : ℝ) (u : K) := θ + r • (u : V)
  have hz (r : ℝ) (hr : 0 < r) (u : K) : z r u ∈ Metric.closedBall θ r := by
    rw [Metric.mem_closedBall, dist_eq_norm]
    dsimp [z]
    rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg hr.le]
    have hu : ‖(u : V)‖ ≤ 1 := by
      have hu := Metric.mem_closedBall.mp u.property
      rwa [dist_zero_right] at hu
    simpa using mul_le_mul_of_nonneg_left hu hr.le
  have hzρ (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (u : K) :
      z r u ∈ Metric.closedBall θ ρ := Metric.closedBall_subset_closedBall hrρ (hz r hr u)
  -- The residual envelope is the oscillation of the score over the ball.
  let A (r : ℝ) (x : X) : ℝ≥0∞ := ⨆ u : K, ENNReal.ofReal ‖S x (z r u) - S x θ‖
  let Br (r : ℝ) (x : X) : ℝ := (A r x).toReal
  have hBnon (x : X) : 0 ≤ B x := (norm_nonneg _).trans (henv x θ hθ)
  have hA (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) :
      A r x ≤ ENNReal.ofReal (2*B x) := by
    apply iSup_le
    intro u
    apply ENNReal.ofReal_le_ofReal
    have hh := norm_sub_le (S x (z r u)) (S x θ)
    linarith [henv x (z r u) (hzρ r hr hrρ u), henv x θ hθ]
  have hAfin (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) : A r x ≠ ∞ :=
    ((hA r hr hrρ x).trans_lt ENNReal.ofReal_lt_top).ne
  have hBr (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) : Br r x ≤ 2*B x := by
    have hh := ENNReal.toReal_mono ENNReal.ofReal_ne_top (hA r hr hrρ x)
    rw [ENNReal.toReal_ofReal (mul_nonneg (by norm_num) (hBnon x))] at hh
    exact hh
  have hBr_point (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) (q : V)
      (hq : q ∈ Metric.closedBall θ r) : ‖S x q - S x θ‖ ≤ Br r x := by
    let u : K := ⟨r⁻¹ • (q-θ), by
      rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
        ← div_eq_inv_mul, div_le_iff₀ hr, one_mul]
      simpa [Metric.mem_closedBall, dist_eq_norm] using hq⟩
    have he : z r u = q := by
      change θ + r • (r⁻¹ • (q-θ)) = q
      rw [smul_smul, mul_inv_cancel₀ hr.ne', one_smul]
      abel
    have hle := le_iSup (fun u : K ↦ ENNReal.ofReal ‖S x (z r u) - S x θ‖) u
    rw [he] at hle
    simpa [Br] using ENNReal.toReal_mono (hAfin r hr hrρ x) hle
  have hzm (r : ℝ) : Continuous (z r) := continuous_const.add (continuous_subtype_val.const_smul r)
  have hBrm (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) : Measurable (Br r) := by
    apply Measurable.ennreal_toReal
    have he : A r = ⨆ u : K, (fun x ↦ ENNReal.ofReal ‖S x (z r u) - S x θ‖) := by
      funext x; simp [A, iSup_apply]
    rw [he]
    apply measurable_iSup_of_lowerSemicontinuous
    · intro u
      exact ((hm (z r u)).sub (hm θ)).norm.ennreal_ofReal
    · intro x
      exact (ENNReal.continuous_ofReal.comp (((hc x).comp_continuous (hzm r)
        (hzρ r hr hrρ)).sub continuous_const).norm).lowerSemicontinuous
  have hBr_lim (x : X) : Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have hcx := (hc x θ hθ).tendsto
    have hnear := hcx.eventually (Metric.ball_mem_nhds (S x θ) (show 0 < ε/2 by positivity))
    obtain ⟨δ,hδ,hδsub⟩ := Metric.mem_nhdsWithin_iff.mp hnear
    have hev : ∀ᶠ r : ℝ in 𝓝[>] 0, r ∈ Metric.ball 0 (min ρ δ) ∩ Ioi 0 :=
      Metric.mem_nhdsWithin_iff.mpr ⟨min ρ δ, lt_min hρ hδ, subset_rfl⟩
    filter_upwards [hev] with r hr
    have hrpos : 0 < r := hr.2
    have hrr : r < min ρ δ := by simpa [Real.dist_eq, abs_of_pos hrpos] using hr.1
    have hrρ : r ≤ ρ := hrr.le.trans (min_le_left _ _)
    have hrδ : r < δ := hrr.trans_le (min_le_right _ _)
    have hbnd : A r x ≤ ENNReal.ofReal (ε/2) := by
      apply iSup_le
      intro u
      apply ENNReal.ofReal_le_ofReal
      have hzu : z r u ∈ Metric.ball θ δ := (Metric.mem_ball.mpr
        ((Metric.mem_closedBall.mp (hz r hrpos u)).trans_lt hrδ))
      have h := hδsub ⟨hzu, hzρ r hrpos hrρ u⟩
      exact (show dist (S x (z r u)) (S x θ) < ε/2 from h).le
    have hreal := ENNReal.toReal_mono ENNReal.ofReal_ne_top hbnd
    rw [ENNReal.toReal_ofReal (by positivity : 0 ≤ ε/2)] at hreal
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (ENNReal.toReal_nonneg (a := A r x))]
    exact hreal.trans_lt (by linarith)
  refine shell_fields_of_residual_envelope k hk hρ ℓ (fun x ↦ S x θ) hℓ (hm θ)
    (fun x q hq ↦ (hder x q hq).continuousWithinAt) (fun x ↦ 2 * B x) (hB.const_mul 2) Br hBrm
    (fun _ _ ↦ ENNReal.toReal_nonneg) (fun r hr hrρ x ↦ (hBr r hr hrρ x).trans (le_abs_self _))
    (ae_of_all _ hBr_lim) ?_
  -- Mean value inequality on the convex ball, against the derivative at `θ`.
  intro r hr hrρ x q q' hq hq'
  have h := (convex_closedBall θ r).norm_image_sub_le_of_norm_hasFDerivWithin_le'
    (fun y hy ↦ (hder x y (Metric.closedBall_subset_closedBall hrρ hy)).mono
      (Metric.closedBall_subset_closedBall hrρ)) (φ := innerSL ℝ (S x θ))
    (fun y hy ↦ by rw [← map_sub, innerSL_apply_norm]; exact hBr_point r hr hrρ x y hy) hq' hq
  rw [Real.norm_eq_abs, innerSL_apply_apply] at h
  exact h

namespace NormalLocation

local notation "W" => EuclideanSpace ℝ (Fin 1)

/-- The normal-location pilot discharges the shell fields by the general
score-envelope lemma, rather than the older normalized-quotient route. -/
noncomputable def shellLikelihood :
    ShellLocalLikelihood 4 (stdGaussian W) parameter logDensity id (ContinuousLinearEquiv.refl ℝ W) := by
  classical
  let S (x θ : W) := x - θ
  have hℓ (θ : W) : Measurable (fun x ↦ logDensity x θ) := by
    unfold logDensity
    fun_prop
  have hm (θ : W) : Measurable (fun x ↦ S x θ) := measurable_id.sub_const _
  have hd (x θ : W) : HasFDerivAt (logDensity x) (innerSL ℝ (S x θ)) θ := by
    have h := (((hasFDerivAt_const x θ).sub (hasFDerivAt_id θ)).norm_sq).const_smul (-1/2:ℝ)
    convert h using 1
    · funext y; simp [logDensity]; ring
    · ext y; simp [S]; ring
  have hc (x : W) : ContinuousOn (S x) (Metric.closedBall (0 : W) 1) :=
    (continuous_const.sub continuous_id).continuousOn
  let B (x : W) := ‖x‖+1
  have hB : MemLp B 4 (stdGaussian W) :=
    (IsGaussian.memLp_id (stdGaussian W) 4 (by simp)).norm.add (memLp_const _)
  have henv (x θ : W) (hθ : θ ∈ Metric.closedBall (0 : W) 1) : ‖S x θ‖ ≤ B x := by
    have h : ‖θ‖ ≤ 1 := by simpa using hθ
    exact (norm_sub_le x θ).trans (add_le_add_right h _)
  have hh := shell_fields_of_score (ν := stdGaussian W) 4 (by decide)
    (θ := (0 : W)) (ρ := 1) one_pos logDensity S hℓ hm
    (fun x θ _ ↦ (hd x θ).hasFDerivWithinAt) hc B hB henv
  have hS : (fun x : W ↦ S x 0) = id := by funext x; simp [S]
  rw [hS] at hh
  let L := Classical.choose hh
  have hbound := (Classical.choose_spec hh).1
  have hlim := (Classical.choose_spec hh).2.1
  have hfields := (Classical.choose_spec hh).2.2
  refine {
    radius := 1
    radius_pos := one_pos
    ball_subset := Set.subset_univ _
    measurable_score := measurable_id
    score_lp := IsGaussian.memLp_two_id
    centered := scoreMoments.centered
    lipschitz := L
    bounded := hbound
    vanishing := hlim
    measurable_shell := fun r hr hr' ↦ (hfields r hr hr').1
    lp_shell := fun r hr hr' ↦ (hfields r hr hr').2.1
    continuous_shell := fun r hr hr' ↦ (hfields r hr hr').2.2.1
    lip_shell := fun r hr hr' ↦ (hfields r hr hr').2.2.2
    order := by decide
    mean_expansion := ?_
    symmetric := fun x y ↦ real_inner_comm _ _
    positive := fun x hx ↦ ?_ }
  · intro ε he
    refine ⟨1, one_pos, fun h _ _ ↦ ?_⟩
    have hh (x : W) : shellResidual logDensity id parameter.truth h x = -‖h‖^2/2 := by
      simp [shellResidual, parameter, logDensity, norm_sub_sq_real]
      ring
    simp_rw [hh]
    rw [integral_const]
    simp
    have h : 0 ≤ ε*‖h‖^2 := by positivity
    convert h using 1 <;> norm_num <;> ring
  · simpa [real_inner_self_eq_norm_sq] using sq_pos_of_pos (norm_pos_iff.mpr hx)

theorem shell_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (stdGaussian W)) (m : EstimatorSequence Ω W)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate 0 n w -
      normalizedScore sample id n w) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate 0 ∧ Efficient P m.estimate 0 (1 : Matrix (Fin 1) (Fin 1) ℝ) := by
  have hI : (ContinuousLinearEquiv.refl ℝ W : W →L[ℝ] W) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (1 : Matrix (Fin 1) (Fin 1) ℝ) := by
    rw [map_one]
    rfl
  have h := shellLikelihood.efficient_mle_limit sample
    (shellLikelihood.peelingBound (by decide) (by decide) sample) m 1 scoreMoments hI
    (consistent sample m hmax) hmax
  simpa [parameter, inv_one, map_one, one_apply_eq_self] using h

end NormalLocation
end Asymptotics.Chaining
end
