module

public import Asymptotics.Face.Quadratic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Constrained Hjort–Pollard comparison and localization -/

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
  let b (n : ℕ) (ω : Ω) := argmax hC h0 H (U n ω)
  have hbase : argmax hC h0 H (0 : E) = 0 := by
    obtain ⟨hb, hm⟩ := argmax_spec hC h0 H (0 : E)
    have hv := hm h0
    have hq := H.lower (argmax hC h0 H (0 : E))
    change criterion J 0 (argmax hC h0 H 0) ≤ criterion J 0 0 at hv
    simp only [criterion, inner_zero_left, sub_zero, map_zero,
      inner_zero_right, zero_div] at hv
    by_contra hn
    have hp := mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr hn))
    linarith
  have hbBound : ∀ n ω, ‖b n ω‖ ≤ H.curvature⁻¹ * ‖U n ω‖ := by
    intro n ω
    have h := (lipschitzWith_iff_dist_le_mul.mp (argmax_lipschitz hC hc h0 H)) (U n ω) 0
    rw [hbase, dist_zero_right, dist_zero_right] at h
    exact h
  have jointly (δ : ℝ) (hδ : 0 < δ) :
      Tendsto (fun n ↦ P {ω | δ ≤ ‖m n ω - b n ω‖ ∨
        δ ≤ |A n ω (m n ω) - criterion J (U n ω) (b n ω)|}) atTop (𝓝 0) := by
    apply tendsto_order.2
    refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
    intro η hη
    have hquarter : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨S, hS, hScore⟩ := hU (η / 4) hquarter
    obtain ⟨T, _, hEstimate⟩ := hloc (η / 4) hquarter
    let B := H.curvature⁻¹ * S
    let R := max T (B + 1)
    let e := min δ (H.curvature / 2 * δ ^ 2) / 4
    have he : 0 < e := div_pos (lt_min hδ (mul_pos (half_pos H.positive) (sq_pos_of_pos hδ)))
      (by norm_num)
    let L := ‖J‖ * (R + B) / 2 + S
    have hB : 0 ≤ B := mul_nonneg (inv_nonneg.mpr H.positive.le) hS
    have hR : 0 ≤ R := (by linarith : 0 ≤ B + 1).trans (le_max_right _ _)
    have hL : 0 ≤ L := by dsimp [L]; positivity
    let r := min 1 (e / (L + 1))
    have hr : 0 < r := lt_min one_pos (div_pos he (by positivity))
    filter_upwards [hScore, hEstimate, (hexp R e he).eventually (Iio_mem_nhds hquarter),
      hmin.eventually (Iio_mem_nhds hquarter), hrecover B r hr] with n hu hm hevent hopt hrec
    let S₁ := {ω | S < ‖U n ω‖}
    let S₂ := {ω | T < ‖m n ω‖}
    let S₃ := {ω | ∃ h ∈ D n, ‖h‖ ≤ R ∧ e ≤ |A n ω h - criterion J (U n ω) h|}
    let S₄ := {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))}
    have hs : {ω | δ ≤ ‖m n ω - b n ω‖ ∨
        δ ≤ |A n ω (m n ω) - criterion J (U n ω) (b n ω)|} ⊆ S₁ ∪ S₂ ∪ S₃ ∪ S₄ := by
      intro ω hbad
      by_contra hw
      simp only [mem_union, not_or] at hw
      have hUs : ‖U n ω‖ ≤ S := le_of_not_gt hw.1.1.1
      have hms : ‖m n ω‖ ≤ R := (le_of_not_gt hw.1.1.2).trans (le_max_left _ _)
      have hop := not_not.mp hw.2
      have hbs : ‖b n ω‖ ≤ B := (hbBound n ω).trans
        (mul_le_mul_of_nonneg_left hUs (inv_nonneg.mpr H.positive.le))
      obtain ⟨hb, hbmin⟩ := argmax_spec hC h0 H (U n ω)
      obtain ⟨x, hx, hxb⟩ := hrec _ hb hbs
      have hxr : ‖x‖ ≤ R := calc
        ‖x‖ ≤ ‖x - b n ω‖ + ‖b n ω‖ := by simpa using norm_add_le (x - b n ω) (b n ω)
        _ ≤ 1 + B := add_le_add (hxb.le.trans (min_le_left _ _)) hbs
        _ ≤ R := by rw [add_comm]; exact le_max_right _ _
      have herr (y : E) (hy : y ∈ D n) (hyr : ‖y‖ ≤ R) :
          |A n ω y - criterion J (U n ω) y| < e :=
        lt_of_not_ge fun h ↦ hw.1.2 ⟨y, hy, hyr, h⟩
      have hclose := criterion_difference_le J (U n ω) x (b n ω)
      have hclose' : |criterion J (U n ω) x - criterion J (U n ω) (b n ω)| ≤ e := by
        have hcoef : ‖J‖ * (‖x‖ + ‖b n ω‖) / 2 + ‖U n ω‖ ≤ L := by
          dsimp [L]; gcongr
        refine hclose.trans ((mul_le_mul_of_nonneg_right hcoef (norm_nonneg _)).trans ?_)
        calc
          L * ‖x - b n ω‖ ≤ (L + 1) * r := by gcongr; linarith
          _ ≤ e := by
            rw [mul_comm]
            exact (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
      have hmerr := abs_lt.mp (herr _ hop.1 hms)
      have hxerr := abs_lt.mp (herr _ hx hxr)
      have hab := (abs_le.mp hclose').2
      have hmle : A n ω (m n ω) ≤ A n ω x := hop.2 hx
      have hg := growth hc H hb (hsub n hop.1) hbmin
      have hdel : e ≤ δ / 4 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
      have hcur : e ≤ (H.curvature / 2 * δ ^ 2) / 4 :=
        div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
      rcases hbad with hbad | hbad
      · have hsquared : δ ^ 2 ≤ ‖m n ω - b n ω‖ ^ 2 := by gcongr
        have hmul := mul_le_mul_of_nonneg_left hsquared (half_pos H.positive).le
        change H.curvature / 2 * ‖m n ω - b n ω‖ ^ 2 ≤
          criterion J (U n ω) (m n ω) - criterion J (U n ω) (b n ω) at hg
        linarith
      · apply not_le_of_gt _ hbad
        apply abs_lt.mpr
        change H.curvature / 2 * ‖m n ω - b n ω‖ ^ 2 ≤
          criterion J (U n ω) (m n ω) - criterion J (U n ω) (b n ω) at hg
        have hn : 0 ≤ H.curvature / 2 * ‖m n ω - b n ω‖ ^ 2 := by
          exact mul_nonneg (half_pos H.positive).le (sq_nonneg _)
        constructor <;> linarith
    calc
      _ ≤ P (S₁ ∪ S₂ ∪ S₃ ∪ S₄) := measure_mono hs
      _ ≤ P S₁ + P S₂ + P S₃ + P S₄ :=
        (measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
      _ < η := by
        have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hu hm) hevent) hopt
        have eq : η / 4 + η / 4 + η / 4 + η / 4 = η := by
          calc
            _ = (η / 4) * 4 := by ring
            _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
        exact eq ▸ ht
  constructor <;> rw [tendstoInMeasure_iff_norm] <;> intro δ hδ
  · simp only [sub_zero]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (jointly δ hδ)
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_mono fun _ h ↦ Or.inl h)
  · simp only [sub_zero, Real.norm_eq_abs]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (jointly δ hδ)
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_mono fun _ h ↦ Or.inr h)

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
