module

public import Asymptotics.Convex.RandomDomain
public import Asymptotics.Basic.Limit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two endpoints and a regular direction

At each fixed local trial, the comparison likelihood ratio is a product
of two nonnegative endpoint factors and a regular exponential. Each
endpoint can vanish, with a random set of positive trials. Pointwise
errors suffice. The chart can enforce constraints before optimization.
The optimized log likelihood and every successful choice converge jointly.

## Deviations

The input statistics must converge jointly. The comparison factors are
continuous in those statistics at fixed trials. For inputs available only
as finite-dimensional laws, use `RandomDomain.law` directly. Concavity on
a neighborhood containing the selected fit, measurability of the report
and unique interior attainment for the limit are required.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Edge.TwoEndpoint

/-- A continuous criterion with a unique interior maximum. -/
structure Peak {E : Type*} [TopologicalSpace E] (S : Set E) (F : E → ℝ) (b : E) : Prop where
  isOpen : IsOpen S
  cont : ContinuousOn F S
  mem : b ∈ S
  strict : ∀ x ∈ S, x ≠ b → F x < F b

section Geometry

variable {E H : Type*} [TopologicalSpace E] [TopologicalSpace H]
  {S : Set E} {F : E → ℝ} {b : E} {T : Set H} {G : H → ℝ} {c : H}

theorem Peak.le (h : Peak S F b) {x : E} (hx : x ∈ S) : F x ≤ F b := by
  rcases eq_or_ne x b with rfl | hne
  · exact le_rfl
  exact (h.strict x hx hne).le

/-- Separate endpoints, or a constrained endpoint block paired with a
regular nuisance coordinate. No independence is needed for optimization. -/
theorem Peak.prod (h : Peak S F b) (k : Peak T G c) :
    Peak (S ×ˢ T) (fun x ↦ F x.1 + G x.2) (b,c) := by
  refine ⟨h.isOpen.prod k.isOpen,
    (h.cont.comp continuous_fst.continuousOn
      (show MapsTo Prod.fst (S ×ˢ T) S from fun _ hx ↦ hx.1)).add
      (k.cont.comp continuous_snd.continuousOn
      (show MapsTo Prod.snd (S ×ˢ T) T from fun _ hx ↦ hx.2)), ⟨h.mem,k.mem⟩, ?_⟩
  intro x hx hne
  by_cases he : x.1 = b
  · exact add_lt_add_of_le_of_lt (h.le hx.1)
      (k.strict _ hx.2 (fun hh ↦ hne (Prod.ext he hh)))
  exact add_lt_add_of_lt_of_le (h.strict _ hx.1 he) (k.le hx.2)

noncomputable def quadratic (J W t : ℝ) := W*t - J*t^2/2

theorem gaussian {J : ℝ} (hJ : 0 < J) (W : ℝ) :
    Peak univ (quadratic J W) (W/J) := by
  refine ⟨isOpen_univ, by unfold quadratic; fun_prop, mem_univ _, ?_⟩
  intro t _ ht
  have h : 0 < J * (t - W/J)^2 / 2 := by
    have := sq_pos_of_ne_zero (sub_ne_zero.mpr ht)
    positivity
  have he : quadratic J W (W/J) - quadratic J W t = J * (t - W/J)^2 / 2 := by
    unfold quadratic
    field_simp
    ring
  exact sub_pos.mp (he.symm ▸ h)

/-- A line of slope c includes equal displacements (1) and location
alone (-1). The endpoint information constants can differ. -/
theorem gaussian_line {I J : ℝ} (hI : 0 < I) (hJ : 0 < J) (c X Y : ℝ) :
    Peak univ (fun t ↦ quadratic I X (c*t) + quadratic J Y t)
      ((c*X+Y)/(c^2*I+J)) := by
  rw [show (fun t ↦ quadratic I X (c*t) + quadratic J Y t) =
    quadratic (c^2*I+J) (c*X+Y) by funext t; unfold quadratic; ring]
  exact gaussian (by positivity) _

end Geometry

section Law

variable {Ω Ξ H E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [TopologicalSpace H] [MeasurableSpace H] [OpensMeasurableSpace H]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

omit [IsProbabilityMeasure P] in
/-- Fixed-trial errors give a vector error, including the empty list. -/
theorem finite_error {m : ℕ} {e : ℕ → Ω → Fin m → ℝ}
    (he : ∀ i, TendstoInMeasure P (fun n ω ↦ e n ω i) atTop 0) :
    TendstoInMeasure P e atTop 0 := by
  rw [tendstoInMeasure_iff_norm]
  simp only [Pi.zero_apply, sub_zero]
  intro δ hd
  let B (n : ℕ) (i : Fin m) := {ω | δ ≤ ‖e n ω i‖}
  have hlim : Tendsto (fun n ↦ ∑ i, P (B n i)) atTop (𝓝 0) := by
    have hi (i : Fin m) : Tendsto (fun n ↦ P (B n i)) atTop (𝓝 0) := by
      simpa only [Pi.zero_apply, sub_zero] using (tendstoInMeasure_iff_norm.mp (he i)) δ hd
    simpa only [Finset.sum_const_zero] using
      tendsto_finsetSum (Finset.univ : Finset (Fin m)) (fun i _ ↦ hi i)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono ?_) (measure_iUnion_fintype_le P (B n)))
  intro ω hω
  by_contra h
  exact (not_lt_of_ge (show δ ≤ ‖e n ω‖ from hω))
    ((pi_norm_lt_iff hd).mpr fun i ↦ lt_of_not_ge fun hi ↦ h (mem_iUnion.mpr ⟨i,hi⟩))

open scoped ENNReal in
omit [IsProbabilityMeasure P] in
/-- Transfer a log-contrast error to a likelihood-ratio error. On a
jointly infeasible trial both factors vanish, so take e = 0. There is no
need to bound the logarithm near the random support boundary. -/
theorem ratio_error {Y X : ℕ → Ω → ℝ} (hx : BoundedInProbability P X)
    (he : ∀ δ : ℝ, 0 < δ → Tendsto (fun n ↦ P {ω | ¬ ∃ e : ℝ, |e| < δ ∧
      Y n ω = X n ω * Real.exp e}) atTop (𝓝 0)) :
    TendstoInMeasure P (Y - X) atTop 0 := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.mpr
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨K,hK,ht⟩ := hx _ hhalf
  have hc : ContinuousAt (fun x : ℝ ↦ K * |Real.exp x - 1|) 0 := by fun_prop
  obtain ⟨δ,hδ,hd⟩ := Metric.continuousAt_iff.mp hc ε hε
  filter_upwards [ht,(he δ hδ).eventually (gt_mem_nhds hhalf)] with n hn hn'
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _))
    (show _ < η from (ENNReal.add_lt_add hn hn').trans_eq (ENNReal.add_halves η))
  intro ω hω
  by_contra h
  have hk : |X n ω| ≤ K := by
    rw [← Real.norm_eq_abs]
    exact le_of_not_gt fun h' ↦ h (Or.inl h')
  obtain ⟨e,he',hy⟩ : ∃ e : ℝ, |e| < δ ∧ Y n ω = X n ω * Real.exp e :=
    not_not.mp fun h' ↦ h (Or.inr h')
  have hh := hd (show dist e 0 < δ by simpa [Real.dist_eq] using he')
  simp only [Real.exp_zero, sub_self, abs_zero, mul_zero, dist_zero_right, Real.norm_eq_abs,
    abs_mul, abs_abs, abs_of_nonneg hK] at hh
  simp only [mem_ofPred_eq, Pi.sub_apply, Pi.zero_apply, sub_zero, Real.norm_eq_abs, hy,
    ← mul_sub_one, abs_mul] at hω
  exact hh.not_ge (hω.trans (mul_le_mul_of_nonneg_right hk (abs_nonneg _)))

open RandomDomain in
/-- Two-endpoint likelihood theorem. The left and right factors are
likelihood ratios, the last term a log contrast (zero if absent).
Infeasibility on either side is represented by a zero factor. -/
theorem law {X : ℕ → Ω → H} {Z : Ξ → H}
    (hx : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    {L R U : E → H → ℝ} (hl : ∀ t, Continuous (L t))
    (hr : ∀ t, Continuous (R t)) (hu : ∀ t, Continuous (U t))
    {D : ℕ → Ω → Set E} {S : Ξ → Set E} {f : ℕ → Ω → E → ℝ} {F : Ξ → E → ℝ}
    {a : ℕ → Ω → E} {b : Ξ → E}
    (hm : ∀ n t, AEMeasurable (fun ω ↦ ratio (D n ω) (f n ω) t) P)
    (he : ∀ t, TendstoInMeasure P (fun n ω ↦ ratio (D n ω) (f n ω) t -
      L t (X n ω) * R t (X n ω) * Real.exp (U t (X n ω))) atTop 0)
    (hid : ∀ z t, L t (Z z) * R t (Z z) * Real.exp (U t (Z z)) = ratio (S z) (F z) t)
    (ha : ∀ n, AEMeasurable (fun ω ↦ (a n ω, f n ω (a n ω))) P)
    (hb : AEMeasurable (fun z ↦ (b z, F z (b z))) Q)
    (hs : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D n ω) (f n ω) ∧
      a n ω ∈ D n ω ∧ IsMaxOn (f n ω) (D n ω) (a n ω))}) atTop (𝓝 0))
    (hp : ∀ᵐ z ∂Q, Peak (S z) (F z) (b z)) :
    TendstoInDistribution (fun n ω ↦ (a n ω, f n ω (a n ω))) atTop
      (fun z ↦ (b z, F z (b z))) (fun _ ↦ P) Q := by
  refine RandomDomain.law ?_ ha hb hs
    (hp.mono fun _ h ↦ ⟨h.isOpen,h.cont,h.mem,h.strict⟩)
  intro m t
  let g (x : H) (i : Fin m) := L (t i) x * R (t i) x * Real.exp (U (t i) x)
  have hg : Continuous g := continuous_pi fun i ↦
    ((hl _).mul (hr _)).mul (Real.continuous_exp.comp (hu _))
  have ht := hx.continuous_comp hg
  rw [show g ∘ Z = fun z i ↦ ratio (S z) (F z) (t i) by funext z i; exact hid _ _] at ht
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ ht ?_
    (fun n ↦ AEMeasurable.of_eval fun i ↦ hm n (t i))
  exact finite_error fun i ↦ he (t i)

end Law
end Asymptotics.Edge.TwoEndpoint
