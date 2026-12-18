module

public import Asymptotics.Edge.Joint
public import Asymptotics.Edge.TwoEndpoint
import Mathlib.Topology.Algebra.Order.LiminfLimsup
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From three marginal laws to a global two-endpoint fit

Each finite list of trials can have its own arrays. Two endpoint factors
and a nuisance contrast are continuous transforms of separate sums over
the same sample. Mixed moments remove the dependence between the three
blocks in the limit. The chosen fit need not be a function of the sums.

## Deviations

The marginal array limits, mixed moment conditions, pointwise approximation,
local concavity containing the fit and limit peak are hypotheses. A fixed
regular block can be represented by zero rows. The approximation is in
likelihood ratios, so it also covers trials excluded by the support.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Edge.TwoEndpoint
open Joint RandomDomain

variable {Ω Ξ : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} {Q : Measure Ξ} {ν : Measure ℝ}
  [IsProbabilityMeasure P] [IsProbabilityMeasure Q] [IsProbabilityMeasure ν]

/-- A finite list of trial ratios represented by three asymptotically
separate sums. Their spaces, marginal laws and transforms may all depend
on the list. The identification is under the *product* of the marginal
limit laws, and requires no joint weak convergence premise. -/
inductive FromRows (s : IIDSample P ν) {m : ℕ}
    (Y : ℕ → Ω → Fin m → ℝ) (Z : Ξ → Fin m → ℝ) (Q : Measure Ξ) : Prop where
  | mk {A B C : Type}
      [NormedAddCommGroup A] [NormedSpace ℝ A] [MeasurableSpace A] [BorelSpace A]
      [CompleteSpace A] [SecondCountableTopology A]
      [NormedAddCommGroup B] [NormedSpace ℝ B] [MeasurableSpace B] [BorelSpace B]
      [CompleteSpace B] [SecondCountableTopology B]
      [NormedAddCommGroup C] [NormedSpace ℝ C] [MeasurableSpace C] [BorelSpace C]
      [CompleteSpace C] [SecondCountableTopology C]
      {M : Measure A} {N : Measure B} {T : Measure C}
      [IsProbabilityMeasure M] [IsProbabilityMeasure N] [IsProbabilityMeasure T]
      {f : ℕ → ℝ → A} {g : ℕ → ℝ → B} {h : ℕ → ℝ → C}
      (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n)) (hh : ∀ n, Measurable (h n))
      (hfg : Separated ν f g) (hfh : Separated ν f h) (hgh : Separated ν g h)
      (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) M)
      (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) N)
      (hZ : TendstoInDistribution (rows s h) atTop id (fun _ ↦ P) T)
      {L : Fin m → A → ℝ} {R : Fin m → B → ℝ} {U : Fin m → C → ℝ}
      (hl : ∀ i, Continuous (L i)) (hr : ∀ i, Continuous (R i)) (hu : ∀ i, Continuous (U i))
      (he : ∀ i, TendstoInMeasure P (fun n ω ↦ Y n ω i -
        L i (rows s f n ω) * R i (rows s g n ω) * Real.exp (U i (rows s h n ω))) atTop 0)
      (hid : IdentDistrib (fun x : A × B × C ↦ fun i ↦
        L i x.1 * R i x.2.1 * Real.exp (U i x.2.2)) Z (M.prod (N.prod T)) Q) :
      FromRows s Y Z Q

theorem FromRows.limit {s : IIDSample P ν} {m : ℕ}
    {Y : ℕ → Ω → Fin m → ℝ} {Z : Ξ → Fin m → ℝ} (H : FromRows s Y Z Q)
    (hm : ∀ n, AEMeasurable (Y n) P) :
    TendstoInDistribution Y atTop Z (fun _ ↦ P) Q := by
  cases H with
  | mk hf hg hh hfg hfh hgh hX hY hZ hl hr hu he hid =>
    have ht := two_endpoints_score s hf hg hh hfg hfh hgh hX hY hZ
    have hd := ht.continuous_comp (continuous_pi fun i ↦
      ((hl i |>.comp continuous_fst).mul (hr i |>.comp continuous_snd.fst)).mul
        (Real.continuous_exp.comp (hu i |>.comp continuous_snd.snd)))
    have hw := tendstoInDistribution_of_tendstoInMeasure_sub Y _ hd
      (finite_error fun i ↦ he i) hm
    refine ⟨hm, hid.aemeasurable_snd, ?_⟩
    convert hw.tendsto using 2
    exact congrArg nhds (ProbabilityMeasure.toMeasure_injective hid.map_eq.symm)

/-- Marginal experiments suffice for the joint estimator and optimized
log likelihood. There is no rate-tightness or process-tightness premise. -/
theorem law_of_rows {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
    (s : IIDSample P ν)
    {D : ℕ → Ω → Set E} {S : Ξ → Set E} {f : ℕ → Ω → E → ℝ} {F : Ξ → E → ℝ}
    {a : ℕ → Ω → E} {b : Ξ → E}
    (hm : ∀ n t, AEMeasurable (fun ω ↦ ratio (D n ω) (f n ω) t) P)
    (hr : ∀ (m : ℕ) (t : Fin m → E), FromRows s
      (fun n ω i ↦ ratio (D n ω) (f n ω) (t i)) (fun z i ↦ ratio (S z) (F z) (t i)) Q)
    (ha : ∀ n, AEMeasurable (fun ω ↦ (a n ω, f n ω (a n ω))) P)
    (hb : AEMeasurable (fun z ↦ (b z, F z (b z))) Q)
    (hs : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D n ω) (f n ω) ∧
      a n ω ∈ D n ω ∧ IsMaxOn (f n ω) (D n ω) (a n ω))}) atTop (𝓝 0))
    (hp : ∀ᵐ z ∂Q, Peak (S z) (F z) (b z)) :
    TendstoInDistribution (fun n ω ↦ (a n ω, f n ω (a n ω))) atTop
      (fun z ↦ (b z, F z (b z))) (fun _ ↦ P) Q :=
  RandomDomain.law (fun m t ↦ (hr m t).limit fun n ↦
    AEMeasurable.of_eval fun i ↦ hm n (t i)) ha hb hs
      (hp.mono fun _ h ↦ ⟨h.isOpen,h.cont,h.mem,h.strict⟩)

open scoped ENNReal

/-- Recover a finite-dimensional law when the row representation can
fail on rare events, e.g. clipping close to a support contact. The cutoff
can depend on the list and on the tolerated probability of failure. -/
theorem limit_of_truncated_rows {m : ℕ} (s : IIDSample P ν)
    {Y : ℕ → Ω → Fin m → ℝ} {Z : Ξ → Fin m → ℝ}
    (hm : ∀ n, AEMeasurable (Y n) P) (hz : AEMeasurable Z Q)
    (hr : ∀ ε : ℝ≥0∞, 0 < ε → ∃ (A : ℕ → Ω → Fin m → ℝ) (B : Ξ → Fin m → ℝ),
      FromRows s A B Q ∧ (∀ n, AEMeasurable (A n) P) ∧
      (∀ᶠ n in atTop, P {ω | A n ω ≠ Y n ω} ≤ ε) ∧ Q {z | B z ≠ Z z} ≤ ε) :
    TendstoInDistribution Y atTop Z (fun _ ↦ P) Q := by
  apply winner_of_windows hm hz
  intro ε hε F hF
  obtain ⟨A,B,h,hA,hp,hq⟩ := hr ε hε
  have ht := h.limit hA
  have hi : (Q.map B) F ≤ Q {z | Z z ∈ F} + ε := by
    rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit hF.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hq)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro z hB
    exact or_iff_not_imp_right.mpr fun hne ↦ show Z z ∈ F from
      (not_not.mp hne : B z = Z z) ▸
      (show B z ∈ F from hB)
  have hs : ∀ᶠ n in atTop, P {ω | Y n ω ∈ F} ≤ (P.map (A n)) F + ε := by
    filter_upwards [hp] with n hn
    rw [Measure.map_apply_of_aemeasurable (hA n) hF.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hn)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hY
    exact or_iff_not_imp_right.mpr fun hne ↦ show A n ω ∈ F from
      (not_not.mp hne : A n ω = Y n ω).symm ▸
      (show Y n ω ∈ F from hY)
  have hlim := limsup_le_limsup hs
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at hlim
  exact hlim.trans (add_le_add
    ((ProbabilityMeasure.limsup_measure_closed_le_of_tendsto ht.tendsto hF).trans hi) le_rfl)

end Asymptotics.Edge.TwoEndpoint
