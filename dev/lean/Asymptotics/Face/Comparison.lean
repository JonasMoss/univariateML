module

public import Asymptotics.Face.Quadratic
public import Asymptotics.Face.BoundProbability
import Asymptotics.Basic.RelativeArgmax

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # The cone local law, constrained Hjort–Pollard comparison and localization

`cone_law` is the one local-law statement on a closed convex set
containing zero, typically the tangent cone of the parameter domain: a
feasible point that nearly minimizes the limiting quadratic criterion is
asymptotically the information projection of the bounded linear term. The
unconstrained law is the case `C = univ`. A remainder provider (uniform
expansion on bounded sets here, a relative expansion elsewhere) only has to
supply the near-minimality. -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

/-- Uniform approximation on bounded feasible local parameters. -/
@[expose] def UniformExpansion (P : Measure Ω) (D : ℕ → Set E)
    (A : ℕ → Ω → E → ℝ) (J : E →L[ℝ] E) (U : ℕ → Ω → E) : Prop :=
  ∀ R ε : ℝ, 0 < ε →
    Tendsto (fun n ↦ P {ω | ∃ h ∈ D n, ‖h‖ ≤ R ∧
      ε ≤ |A n ω h - criterion J (U n ω) h|}) atTop (𝓝 0)

/-- Uniform recovery of bounded points of the limiting constraint. -/
@[expose] def Recovers (D : ℕ → Set E) (C : Set E) : Prop :=
  ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
    ∀ b ∈ C, ‖b‖ ≤ R → ∃ x ∈ D n, ‖x - b‖ < ε

omit [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] in
private theorem criterion_difference_le (J : E →L[ℝ] E) (z x b : E) :
    |criterion J z x - criterion J z b| ≤
      (‖J‖ * (‖x‖ + ‖b‖) / 2 + ‖z‖) * ‖x - b‖ := by
  have he : criterion J z x - criterion J z b =
      (⟪J (x - b), x⟫ + ⟪J b, x - b⟫) / 2 - ⟪z, x - b⟫ := by
    simp only [criterion, map_sub, inner_sub_left, inner_sub_right]
    ring
  rw [he]
  have h₁ := (abs_real_inner_le_norm (J (x - b)) x).trans
    (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _))
  have h₂ := (abs_real_inner_le_norm (J b) (x - b)).trans
    (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _))
  calc
    _ ≤ |(⟪J (x - b), x⟫ + ⟪J b, x - b⟫) / 2| + |⟪z, x - b⟫| := abs_sub _ _
    _ ≤ (|⟪J (x - b), x⟫| + |⟪J b, x - b⟫|) / 2 + ‖z‖ * ‖x - b‖ := by
      rw [abs_div, abs_of_nonneg (by norm_num : (0 : ℝ) ≤ 2)]
      exact add_le_add (div_le_div_of_nonneg_right (abs_add_le ..) (by norm_num))
        (abs_real_inner_le_norm _ _)
    _ ≤ _ := by
      calc
        _ ≤ (‖J‖ * ‖x - b‖ * ‖x‖ + ‖J‖ * ‖b‖ * ‖x - b‖) / 2 +
            ‖z‖ * ‖x - b‖ := by gcongr
        _ = _ := by ring

omit [MeasurableSpace E] [BorelSpace E] in
/-- The constrained optimum is at most the inverse curvature times the linear term. -/
theorem norm_argmax_le {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) (z : E) :
    ‖argmax hC h0 H z‖ ≤ H.curvature⁻¹ * ‖z‖ := by
  have hbase : argmax hC h0 H (0 : E) = 0 := by
    refine argmax_unique hc H (argmax_spec hC h0 H 0).1 h0 (argmax_spec hC h0 H 0).2 ?_
    refine isMinOn_iff.mpr fun x _ ↦ ?_
    simp only [criterion, map_zero, inner_zero_left, inner_zero_right, zero_div, sub_zero]
    nlinarith [H.lower x, H.positive, sq_nonneg ‖x‖]
  have h := (lipschitzWith_iff_dist_le_mul.mp (argmax_lipschitz hC hc h0 H)) z 0
  rw [hbase, dist_zero_right, dist_zero_right] at h
  exact h

omit [MeasurableSpace E] [BorelSpace E] in
/-- **Cone local law.** A feasible point that minimizes the limiting quadratic
criterion up to `ε (1 + ‖x‖²)` with high probability, for every `ε`, is
asymptotically the constrained optimum of a linear term bounded in probability. -/
theorem cone_law {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) {U x : ℕ → Ω → E}
    (hU : BoundedInProbability P U)
    (h : ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P, ‖U i.1 i.2‖ ≤ R →
      x i.1 i.2 ∈ C ∧ criterion J (U i.1 i.2) (x i.1 i.2) ≤
        criterion J (U i.1 i.2) (argmax hC h0 H (U i.1 i.2)) + ε * (1 + ‖x i.1 i.2‖ ^ 2)) :
    TendstoInMeasure P (fun n ω ↦ x n ω - argmax hC h0 H (U n ω)) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun n ω ↦ argmax hC h0 H (U n ω)) := by
    intro η hη
    obtain ⟨R, hR, ht⟩ := hU η hη
    refine ⟨H.curvature⁻¹ * R, mul_nonneg (inv_nonneg.mpr H.positive.le) hR, ?_⟩
    filter_upwards [ht] with n hn
    refine lt_of_le_of_lt (measure_mono fun ω (hω : H.curvature⁻¹ * R <
      ‖argmax hC h0 H (U n ω)‖) ↦ ?_) hn
    change R < ‖U n ω‖
    by_contra! hle
    exact hω.not_ge ((norm_argmax_le hC hc h0 H _).trans
      (mul_le_mul_of_nonneg_left hle (inv_nonneg.mpr H.positive.le)))
  refine tendsto_of_relative_growth H.positive hb fun R _ ε hε ↦ ?_
  filter_upwards [highProbability_of_bounded hU fun R' hR' ↦ h R' hR' ε hε] with i hi _
  have hg := growth hc H (argmax_spec hC h0 H (U i.1 i.2)).1 hi.1
    (argmax_spec hC h0 H (U i.1 i.2)).2
  linarith [hi.2]

/-- Constrained comparison for expanding domains. Localization can be supplied
by convexity or by a separate bound for the selected minimizers. -/
theorem compare {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) {D : ℕ → Set E}
    (hsub : ∀ n, D n ⊆ C) (hrecover : Recovers D C)
    {A : ℕ → Ω → E → ℝ} {U m : ℕ → Ω → E}
    (hU : BoundedInProbability P U) (hexp : UniformExpansion P D A J U)
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0))
    (hloc : BoundedInProbability P m) :
    TendstoInMeasure P (fun n ω ↦ m n ω - argmax hC h0 H (U n ω))
      atTop (fun _ ↦ 0) ∧
    TendstoInMeasure P (fun n ω ↦ A n ω (m n ω) -
      criterion J (U n ω) (argmax hC h0 H (U n ω))) atTop (fun _ ↦ 0) := by
  have hk := H.positive
  have key (ε : ℝ) (hε : 0 < ε) : ∀ᶠ i in highProbability P, m i.1 i.2 ∈ C ∧
      criterion J (U i.1 i.2) (m i.1 i.2) ≤
        criterion J (U i.1 i.2) (argmax hC h0 H (U i.1 i.2)) + ε ∧
      |A i.1 i.2 (m i.1 i.2) - criterion J (U i.1 i.2) (m i.1 i.2)| ≤ ε := by
    refine highProbability_of_bounded hU fun S hS ↦ ?_
    refine highProbability_of_bounded hloc fun T _ ↦ ?_
    let B := H.curvature⁻¹ * S
    let R := max T (B + 1)
    let L := ‖J‖ * (R + B) / 2 + S
    let r := min 1 (ε / 2 / (L + 1))
    have hB : 0 ≤ B := by positivity
    have hL : 0 ≤ L := by positivity
    have hr : 0 < r := lt_min one_pos (by positivity)
    have he : ∀ᶠ i in highProbability P, ¬ ∃ h ∈ D i.1, ‖h‖ ≤ R ∧
        ε / 4 ≤ |A i.1 i.2 h - criterion J (U i.1 i.2) h| :=
      highProbability_iff.mpr (by simpa only [not_not] using hexp R (ε / 4) (by positivity))
    have hm : ∀ᶠ i in highProbability P,
        m i.1 i.2 ∈ D i.1 ∧ IsMinOn (A i.1 i.2) (D i.1) (m i.1 i.2) :=
      highProbability_iff.mpr hmin
    filter_upwards [he, hm, highProbability_atTop P (hrecover B r hr)]
      with i he hm hrec hmT hUS
    let b := argmax hC h0 H (U i.1 i.2)
    have hbs : ‖b‖ ≤ B := (norm_argmax_le hC hc h0 H _).trans
      (mul_le_mul_of_nonneg_left hUS (inv_nonneg.mpr hk.le))
    obtain ⟨hb, hbmin⟩ := argmax_spec hC h0 H (U i.1 i.2)
    obtain ⟨w, hw, hwb⟩ := hrec b hb hbs
    have hwr : ‖w‖ ≤ R := calc
      ‖w‖ ≤ ‖w - b‖ + ‖b‖ := by simpa using norm_add_le (w - b) b
      _ ≤ 1 + B := add_le_add (hwb.le.trans (min_le_left _ _)) hbs
      _ ≤ R := by rw [add_comm]; exact le_max_right _ _
    have herr (q : E) (hq : q ∈ D i.1) (hqr : ‖q‖ ≤ R) :
        |A i.1 i.2 q - criterion J (U i.1 i.2) q| < ε / 4 :=
      lt_of_not_ge fun h ↦ he ⟨q, hq, hqr, h⟩
    have hclose : |criterion J (U i.1 i.2) w - criterion J (U i.1 i.2) b| ≤ ε / 2 := by
      have hcoef : ‖J‖ * (‖w‖ + ‖b‖) / 2 + ‖U i.1 i.2‖ ≤ L := by dsimp [L]; gcongr
      refine (criterion_difference_le J _ w b).trans
        ((mul_le_mul_of_nonneg_right hcoef (norm_nonneg _)).trans ?_)
      calc
        L * ‖w - b‖ ≤ (L + 1) * r := by gcongr; linarith
        _ ≤ ε / 2 := by
          rw [mul_comm]
          exact (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    have hy := herr _ hm.1 (hmT.trans (le_max_left _ _))
    have hle : A i.1 i.2 (m i.1 i.2) ≤ A i.1 i.2 w := hm.2 hw
    refine ⟨hsub _ hm.1, ?_, hy.le.trans (by linarith)⟩
    linarith [(abs_lt.mp hy).1, (abs_lt.mp (herr w hw hwr)).2, (abs_le.mp hclose).2]
  refine ⟨cone_law hC hc h0 H hU fun R _ ε hε ↦ (key ε hε).mono fun i hi _ ↦
    ⟨hi.1, ?_⟩, ?_⟩
  · linarith [hi.2.1, mul_nonneg hε.le (sq_nonneg ‖m i.1 i.2‖)]
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  have hv : ∀ᶠ i in highProbability P, |A i.1 i.2 (m i.1 i.2) -
      criterion J (U i.1 i.2) (argmax hC h0 H (U i.1 i.2))| < δ := by
    filter_upwards [key (δ / 4) (by positivity)] with i hi
    have hge := (argmax_spec hC h0 H (U i.1 i.2)).2 hi.1
    change criterion J (U i.1 i.2) (argmax hC h0 H (U i.1 i.2)) ≤
      criterion J (U i.1 i.2) (m i.1 i.2) at hge
    rw [abs_lt]
    constructor <;> linarith [abs_le.mp hi.2.2, hi.2.1]
  simpa only [not_lt, sub_zero, Real.norm_eq_abs] using highProbability_iff.mp hv

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

omit [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] in
/-- Localization by restricting a convex criterion to a feasible segment. -/
theorem bounded_of_convex {J : E →L[ℝ] E} (H : Information J) {D : ℕ → Set E}
    {A : ℕ → Ω → E → ℝ} {U m : ℕ → Ω → E}
    (hzero : ∀ n, 0 ∈ D n) (hA0 : ∀ n ω, A n ω 0 = 0)
    (hA : ∀ n ω, ConvexOn ℝ (D n) (A n ω))
    (hU : BoundedInProbability P U) (hexp : UniformExpansion P D A J U)
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0)) :
    BoundedInProbability P m := by
  intro η hη
  have hthird : 0 < η / 3 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨S, hS, htail⟩ := hU (η / 3) hthird
  let R := 1 + 4 * S / H.curvature
  have hs : 0 ≤ 4 * S / H.curvature := div_nonneg (by positivity) H.positive.le
  have hR : 0 < R := by dsimp [R]; linarith
  have hSR : 4 * S ≤ R * H.curvature := by
    apply (div_le_iff₀ H.positive).mp
    dsimp [R]
    linarith
  let e := H.curvature / 8
  have he : 0 < e := div_pos H.positive (by norm_num)
  refine ⟨R, hR.le, ?_⟩
  filter_upwards [htail, (hexp R e he).eventually (Iio_mem_nhds hthird),
    hmin.eventually (Iio_mem_nhds hthird)] with n hu hr hm
  let S₁ := {ω | S < ‖U n ω‖}
  let S₂ := {ω | ∃ h ∈ D n, ‖h‖ ≤ R ∧ e ≤ |A n ω h - criterion J (U n ω) h|}
  let S₃ := {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))}
  have hsub : {ω | R < ‖m n ω‖} ⊆ S₁ ∪ S₂ ∪ S₃ := by
    intro ω hw
    by_contra hn
    simp only [mem_union, not_or] at hn
    have hopt := not_not.mp hn.2
    have hloc := dist_lt_of_min_on_of_sphere_lt (hA n ω) (hzero n) hopt.1 hopt.2 hR ?_
    · exact (not_lt_of_ge hw.le) (by simpa using hloc)
    intro x hx hd
    have hnorm : ‖x‖ = R := by simpa [Metric.mem_sphere] using hx
    have he' := (abs_lt.mp (lt_of_not_ge (fun h ↦ hn.1.2 ⟨x, hd, hnorm.le, h⟩))).1
    have hq := H.lower x
    have hi := (real_inner_le_norm (U n ω) x).trans
      (mul_le_mul_of_nonneg_right (le_of_not_gt hn.1.1) (norm_nonneg _))
    rw [hnorm] at hq hi
    have hle := mul_le_mul_of_nonneg_right hSR hR.le
    have hR1 : 1 ≤ R := by dsimp [R]; linarith
    have hR2 : 1 ≤ R ^ 2 := by nlinarith
    have hp := mul_le_mul_of_nonneg_left hR2 H.positive.le
    rw [hA0]
    unfold criterion at he'
    dsimp [e] at he'
    have hle' : 4 * (S * R) ≤ H.curvature * R ^ 2 := by nlinarith [hle]
    nlinarith [H.positive]
  calc
    _ ≤ P (S₁ ∪ S₂ ∪ S₃) := measure_mono hsub
    _ ≤ P S₁ + P S₂ + P S₃ :=
      (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η := by
      have hsum := ENNReal.add_lt_add (ENNReal.add_lt_add hu hr) hm
      change P S₁ + P S₂ + P S₃ < η
      have eq : η / 3 + η / 3 + η / 3 = η := by
        calc
          _ = (η / 3) * 3 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact eq ▸ hsum

omit [MeasurableSpace E] [BorelSpace E] in
/-- Compactness upgrades increasing pointwise recovery to uniform recovery. -/
theorem recovers_closure_iUnion {D : ℕ → Set E} (hD : Monotone D) :
    Recovers D (closure (⋃ n, D n)) := by
  intro R ε hε
  let K := closure (⋃ n, D n) ∩ Metric.closedBall (0 : E) R
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left isClosed_closure
  have hp (b : E) (hb : b ∈ K) : ∃ x ∈ ⋃ n, D n, dist b x < ε / 2 := by
    exact Metric.mem_closure_iff.mp hb.1 _ (half_pos hε)
  let V (b : E) := Metric.ball b (ε / 2)
  obtain ⟨s, hs, hcover⟩ := hK.elim_nhds_subcover V
    (fun b _ ↦ Metric.ball_mem_nhds _ (half_pos hε))
  have hnear : ∀ᶠ n in atTop, ∀ b ∈ s, ∃ x ∈ D n, dist b x < ε / 2 := by
    refine (eventually_all_finset s).2 fun b hb ↦ ?_
    obtain ⟨x, hx, hd⟩ := hp b (hs b hb)
    obtain ⟨k, hk⟩ := mem_iUnion.mp hx
    filter_upwards [eventually_ge_atTop k] with n hn
    exact ⟨x, hD hn hk, hd⟩
  filter_upwards [hnear] with n hn b hb hr
  obtain ⟨y, hy, hby⟩ := mem_iUnion₂.mp (hcover ⟨hb, by simpa using hr⟩)
  obtain ⟨x, hx, hxy⟩ := hn y hy
  refine ⟨x, hx, ?_⟩
  rw [← dist_eq_norm, dist_comm x b]
  exact (dist_triangle b y x).trans_lt (by
    change dist b y < ε / 2 at hby
    linarith)

end Asymptotics.Face

end
