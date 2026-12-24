module

public import Asymptotics.Intrinsic.Trace
public import Mathlib.MeasureTheory.Integral.Average

set_option linter.style.header false

/-!
# Picking low-energy secants from boxes

## Deviations

The geometry of the box is supplied by a probability space and a
measure-preserving line parametrization in each direction. We assume
the fundamental theorem of calculus along almost every such line.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Finset
namespace Asymptotics.Intrinsic

variable {X Ω I : Type*} [MeasurableSpace X] [MeasurableSpace Ω] [MeasurableSpace I]
    {μ : Measure X} [SFinite μ] {P : Measure Ω} {U : Measure I}
    [IsProbabilityMeasure P] [IsProbabilityMeasure U]

/-- A secant on at least one parallel edge costs no more than the
directional energy averaged over the box. -/
theorem low_edge {g : Ω → X → ℝ} {s : Ω → Lp ℝ 2 μ}
    (hg : Measurable (Function.uncurry g))
    (hi : Integrable (fun z ↦ g z.1 z.2 ^ 2) (P.prod μ))
    {line : Ω × I → Ω} (hl : MeasurePreserving line (P.prod U) P)
    (hft : ∀ᵐ y ∂P, ∀ᵐ x ∂μ, s y x = ∫ t, g (line (y, t)) x ∂U) :
    ∃ y, ‖s y‖ ^ 2 ≤ ∫ z, g z.1 z.2 ^ 2 ∂(P.prod μ) := by
  let F (y : Ω) := ∫ x, g y x ^ 2 ∂μ
  have hF : Integrable F P := hi.integral_prod_left
  have hG : Integrable (F ∘ line) (P.prod U) := hl.integrable_comp_of_integrable hF
  have hslice := Measure.ae_ae_of_ae_prod
    (hl.quasiMeasurePreserving.ae hi.prod_right_ae)
  have hall := hft.and (hslice.and hG.prod_right_ae)
  obtain ⟨y, hy, hle⟩ := exists_notMem_null_le_integral hG.integral_prod_left
    (ae_iff.mp hall)
  obtain ⟨hy1, hy2, hy3⟩ := not_not.mp hy
  let f := fun (t : I) x ↦ g (line (y, t)) x ^ 2
  have hfi : Integrable (Function.uncurry f) (U.prod μ) := by
    have hm : Measurable (Function.uncurry f) :=
      (hg.comp ((hl.measurable.comp (measurable_const.prodMk measurable_fst)).prodMk
        measurable_snd)).pow_const 2
    apply (integrable_prod_iff hm.aestronglyMeasurable).mpr
    refine ⟨hy2, ?_⟩
    simpa only [Function.uncurry, f, Real.norm_eq_abs, abs_pow, sq_abs] using
      (show Integrable (fun t ↦ ∫ x, f t x ∂μ) U from hy3)
  refine ⟨y, ?_⟩
  rw [norm_sq_integral, integral_prod _ hi]
  refine le_trans ?_ (hle.trans_eq ?_)
  · change _ ≤ ∫ t, ∫ x, f t x ∂μ ∂U
    rw [integral_integral_swap hfi]
    apply integral_mono_ae (Lp.memLp _).integrable_sq hfi.integral_prod_right
    filter_upwards [hy1, hfi.prod_left_ae] with x hx ht
    have hm : Measurable (fun t ↦ g (line (y, t)) x) :=
      hg.comp ((hl.measurable.comp (measurable_const.prodMk measurable_id)).prodMk
        measurable_const)
    have h2 := (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr ht
    have hv := variance_nonneg (fun t ↦ g (line (y, t)) x) U
    rw [variance_eq_sub h2] at hv
    rw [hx]
    exact sub_nonneg.mp hv
  · rw [← integral_prod _ hG]
    exact hl.hasLaw.integral_comp hF.aestronglyMeasurable

theorem squared_limit {a b : ℕ → ℝ} {E : ℝ}
    (he : ∀ n, b n ^ 2 ≤ E) (h : Tendsto (fun n ↦ a n - b n) atTop (𝓝 0)) :
    Tendsto (fun n ↦ a n ^ 2 - b n ^ 2) atTop (𝓝 0) := by
  have hh (n) : |b n| ≤ Real.sqrt E := by
    apply le_of_sq_le_sq _ (Real.sqrt_nonneg _)
    rw [sq_abs, Real.sq_sqrt ((sq_nonneg _).trans (he n))]
    exact he n
  have ht : Tendsto (fun n ↦ (a n - b n) ^ 2 + 2 * Real.sqrt E * |a n - b n|)
      atTop (𝓝 0) := by
    simpa using (h.pow 2).add (h.abs.const_mul (2 * Real.sqrt E))
  apply squeeze_zero_norm (fun n ↦ ?_) ht
  rw [Real.norm_eq_abs, show a n ^ 2 - b n ^ 2 =
    (a n - b n) ^ 2 + 2 * b n * (a n - b n) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_pow, sq_abs, abs_mul, abs_mul, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (hh n) (by norm_num)) (abs_nonneg _))

variable {d : ℕ}

/-- The column labels may rotate with n. A random point y indexes a line
parallel to column j. Refreshing the coordinate on that line preserves P.
The null exception in regularity may depend on the chosen sequence. -/
structure GradientBox (μ : Measure X) (P : Measure Ω) (U : Measure I)
    (E : X → ℝ) (g : ℕ → Fin d → Ω → X → ℝ)
    (s : ℕ → Fin d → Ω → Lp ℝ 2 μ) (a : ℕ → Fin d → Lp ℝ 2 μ) : Prop where
  energy : Integrable E μ
  frame : ∀ n, ∀ᵐ x ∂μ, (∑ j, a n j x ^ 2) = E x
  measurable : ∀ n j, Measurable (Function.uncurry (g n j))
  square : ∀ n j, Integrable (fun z ↦ g n j z.1 z.2 ^ 2) (P.prod μ)
  upper : ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
    (∑ j, ∫ z, g n j z.1 z.2 ^ 2 ∂(P.prod μ)) ≤ (∫ x, E x ∂μ) + η
  lines : ∀ n j, ∃ line : Ω × I → Ω, MeasurePreserving line (P.prod U) P ∧
    ∀ᵐ y ∂P, ∀ᵐ x ∂μ, s n j y x = ∫ t, g n j (line (y, t)) x ∂U
  regular : ∀ j (y : ℕ → Ω), ∀ᵐ x ∂μ, 0 < E x →
    Tendsto (fun n ↦ s n j (y n) x - a n j x) atTop (𝓝 0)

variable {E : X → ℝ} {g : ℕ → Fin d → Ω → X → ℝ}
    {s : ℕ → Fin d → Ω → Lp ℝ 2 μ} {a : ℕ → Fin d → Lp ℝ 2 μ}

theorem GradientBox.select (h : GradientBox μ P U E g s a) (i : Fin d) :
    ∃ (y : ℕ → Ω) (W : ℕ → X → ℝ),
      TraceComparison μ E W (fun n ↦ s n i (y n)) (fun n ↦ a n i) := by
  have hchoice (n) (j) : ∃ y, ‖s n j y‖ ^ 2 ≤ ∫ z, g n j z.1 z.2 ^ 2 ∂(P.prod μ) := by
    obtain ⟨line, hl, hft⟩ := h.lines n j
    exact low_edge (h.measurable n j) (h.square n j) hl hft
  choose y hy using hchoice
  let u (n : ℕ) (j : Fin d) := s n j (y n j)
  let W (n : ℕ) (x : X) := ∑ j, u n j x ^ 2
  have hle (z : Fin d → Lp ℝ 2 μ) (x) (j) : z j x ^ 2 ≤ ∑ k, z k x ^ 2 :=
    single_le_sum (fun k _ ↦ sq_nonneg (z k x)) (mem_univ j)
  refine ⟨fun n ↦ y n i, W, h.energy, ?_, ?_, ?_, ?_⟩
  · intro n
    exact integrable_finsetSum _ fun j _ ↦ (Lp.memLp (u n j)).integrable_sq
  · intro η hη
    filter_upwards [h.upper η hη] with n hn
    unfold W
    rw [integral_finsetSum _ fun j _ ↦ (Lp.memLp (u n j)).integrable_sq]
    refine le_trans (sum_le_sum fun j _ ↦ ?_) hn
    rw [← norm_sq_integral]
    exact hy n j
  · intro n
    filter_upwards [h.frame n] with x hx
    exact ⟨hle (u n) x i, (hle (a n) x i).trans hx.le⟩
  filter_upwards [ae_all_iff.mpr h.frame, ae_all_iff.mpr fun j ↦
    h.regular j (fun n ↦ y n j)] with x hx hreg
  intro hp
  refine ⟨?_, hreg i hp⟩
  have hj (j : Fin d) : Tendsto (fun n ↦ u n j x ^ 2 - a n j x ^ 2) atTop (𝓝 0) :=
    squared_limit (fun n ↦ (hle (a n) x j).trans (hx n).le) (hreg j hp)
  have ht := tendsto_finsetSum univ (fun j _ ↦ hj j)
  simp only [sum_sub_distrib, hx, sum_const_zero] at ht
  simpa only [sub_add_cancel, zero_add, W] using ht.add_const (E x)

variable {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]

/-- A thin box along a displacement. Only column i must approximate the
target chord, uniformly in the choice of the parallel edge. -/
def BoxTest (μ : Measure X) (P : Measure Ω) (U : Measure I) (p : X → ℝ)
    (Q : Set (X → ℝ)) (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection]
    {d : ℕ} (i : Fin d) : Prop :=
  ∀ (r : ℕ → ℝ) (q : ℕ → X → ℝ), (∀ n, 0 < r n) → Tendsto r atTop (𝓝 0) →
    (∀ n, q n ∈ Q ∧ hellingerSq μ p (q n) ≤ r n ^ 2) →
    ∀ δ : ℝ, 0 < δ →
    ∃ (E : X → ℝ) (g : ℕ → Fin d → Ω → X → ℝ)
      (s : ℕ → Fin d → Ω → Lp ℝ 2 μ) (a : ℕ → Fin d → Lp ℝ 2 μ) (t : ℕ → ℝ) (M : ℝ),
      0 < M ∧ GradientBox μ P U E g s a ∧
      ∀ᶠ n in atTop, a n i ∈ T ∧ |t n| ≤ M * r n ∧
        ∀ y, ‖chord μ p (q n) - t n • s n i y‖ ≤ δ * r n

theorem BoxTest.secantEnergy {i : Fin d} (h : BoxTest μ P U p Q T i) :
    SecantEnergy μ p Q T := by
  intro r q hr ht hq δ hδ
  obtain ⟨F,G,S,A,t,M,hM,hbox,he⟩ := h r q hr ht hq δ hδ
  obtain ⟨y,W,hw⟩ := hbox.select i
  refine ⟨F,W,_,_,t,M,hM,hw,?_⟩
  filter_upwards [he] with n hn
  exact ⟨hn.1, hn.2.1, hn.2.2 (y n)⟩

open Asymptotics

/-- Ordinary differentiability at zero controls shifted secants whenever
both endpoints are O(edge length). No nearby derivative limit is used. -/
theorem edge_regular {V : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]
    {F : V → ℝ} {A : V →L[ℝ] ℝ} (hf : HasFDerivAt F A 0)
    {b c : ℕ → V} {l : ℕ → ℝ} (hl : Tendsto l atTop (𝓝 0))
    (hb : b =O[atTop] l) (hc : c =O[atTop] l) :
    Tendsto (fun n ↦ (F (c n) - F (b n)) / l n - A (c n - b n) / l n) atTop (𝓝 0) := by
  have hh : (fun x ↦ F x - F 0 - A x) =o[𝓝 0] fun x ↦ x := by
    simpa only [zero_add] using hasFDerivAt_iff_isLittleO_nhds_zero.mp hf
  have h1 := ((hh.comp_tendsto (hc.trans_tendsto hl)).trans_isBigO hc).tendsto_div_nhds_zero
  have h2 := ((hh.comp_tendsto (hb.trans_tendsto hl)).trans_isBigO hb).tendsto_div_nhds_zero
  have hlim := h1.sub h2
  rw [sub_zero] at hlim
  refine hlim.congr' (Eventually.of_forall fun n ↦ ?_)
  simp only [Function.comp_apply, map_sub]
  ring

omit [MeasurableSpace Ω] [SFinite μ] [IsProbabilityMeasure P] in
/-- A common differentiability set suffices even though the L² versions
of individual edge slopes can have different null exceptions. -/
theorem regular_of_derivative {V : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]
    {F : V → X → ℝ} {A : X → V →L[ℝ] ℝ}
    (hf : ∀ᵐ x ∂μ, 0 < E x → HasFDerivAt (fun h ↦ F h x) (A x) 0)
    {b c : ℕ → Fin d → Ω → V} {l : ℕ → Fin d → ℝ}
    (hl : ∀ j, Tendsto (fun n ↦ l n j) atTop (𝓝 0))
    (hb : ∀ j (y : ℕ → Ω), (fun n ↦ b n j (y n)) =O[atTop] fun n ↦ l n j)
    (hc : ∀ j (y : ℕ → Ω), (fun n ↦ c n j (y n)) =O[atTop] fun n ↦ l n j)
    (hs : ∀ n j y, ∀ᵐ x ∂μ, s n j y x =
      (F (c n j y) x - F (b n j y) x) / l n j)
    (ha : ∀ n j y, ∀ᵐ x ∂μ, a n j x = A x (c n j y - b n j y) / l n j) :
    ∀ j (y : ℕ → Ω), ∀ᵐ x ∂μ, 0 < E x →
      Tendsto (fun n ↦ s n j (y n) x - a n j x) atTop (𝓝 0) := by
  intro j y
  filter_upwards [hf, ae_all_iff.mpr fun n ↦ hs n j (y n),
    ae_all_iff.mpr fun n ↦ ha n j (y n)] with x hx h1 h2
  intro hp
  simp_rw [h1, h2]
  exact edge_regular (hx hp) (hl j) (hb j y) (hc j y)

theorem BoxTest.uniformFlat [LinearOrder X] [Nonempty X] {i : Fin d}
    {v : (X → ℝ) → X → ℝ} {k : ℕ}
    (h : BoxTest μ P U p Q T i) (hs : OrderedSelector μ p Q v k)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q) :
    UniformFlat μ p Q v :=
  h.secantEnergy.uniformFlat hs hp hn hq hv

/-- An essential upper bound at random box points suffices for the
integrated upper bound, using the full trace before averaging. -/
theorem gradient_upper
    (hi : ∀ n j, Integrable (fun z ↦ g n j z.1 z.2 ^ 2) (P.prod μ))
    (he : ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop, ∀ᵐ y ∂P,
      (∑ j, ∫ x, g n j y x ^ 2 ∂μ) ≤ (∫ x, E x ∂μ) + η) :
    ∀ η : ℝ, 0 < η → ∀ᶠ n in atTop,
      (∑ j, ∫ z, g n j z.1 z.2 ^ 2 ∂(P.prod μ)) ≤ (∫ x, E x ∂μ) + η := by
  intro η hη
  filter_upwards [he η hη] with n hn
  let F (j : Fin d) (y : Ω) := ∫ x, g n j y x ^ 2 ∂μ
  have hf (j) : Integrable (F j) P := (hi n j).integral_prod_left
  have hEq (j) : (∫ z, g n j z.1 z.2 ^ 2 ∂(P.prod μ)) = ∫ y, F j y ∂P :=
    integral_prod _ (hi n j)
  simp_rw [hEq]
  rw [← integral_finsetSum _ fun j _ ↦ hf j]
  have hh := integral_mono_ae (integrable_finsetSum _ fun j _ ↦ hf j)
    (integrable_const ((∫ x, E x ∂μ) + η)) hn
  simpa only [integral_const, probReal_univ, one_smul] using hh

omit [SFinite μ] in
/-- Moving both endpoints of a chord by at most b changes its increment
by at most twice the Lipschitz constant times b. -/
theorem shifted_secant {V : Type*} [NormedAddCommGroup V] {A b : ℝ}
    (w : V → Lp ℝ 2 μ) (D : Set V) (ha : 0 ≤ A)
    (hl : ∀ x ∈ D, ∀ y ∈ D, ‖w x - w y‖ ≤ A * ‖x - y‖)
    {x y z : V} (hx : x ∈ D) (hy : y ∈ D) (hxz : x + z ∈ D) (hyz : y + z ∈ D)
    (hz : ‖z‖ ≤ b) :
    ‖(w x - w y) - (w (x + z) - w (y + z))‖ ≤ 2 * A * b := by
  have h1 := hl (x+z) hxz x hx
  have h2 := hl (y+z) hyz y hy
  rw [add_sub_cancel_left, norm_sub_rev] at h1 h2
  rw [show w x - w y - (w (x + z) - w (y + z)) =
    (w x - w (x+z)) - (w y - w (y+z)) by abel]
  refine (norm_sub_le _ _).trans ((add_le_add h1 h2).trans ?_)
  linarith [mul_le_mul_of_nonneg_left hz ha]

end Asymptotics.Intrinsic
end
