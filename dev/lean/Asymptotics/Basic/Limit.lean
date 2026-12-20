module

public import Asymptotics.Basic.Model
public import Mathlib.MeasureTheory.Measure.Portmanteau
public import Mathlib.Probability.CentralLimitTheorem
public import Mathlib.Probability.CramerWold
public import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
public import Mathlib.MeasureTheory.Measure.Prokhorov

set_option linter.style.header false

/-! # Limit laws for regular estimation

Slutsky's theorem is available as
`MeasureTheory.TendstoInDistribution.add_of_tendstoInMeasure_const`.
The vector CLT uses scalar projections, including those of zero variance.
-/

public section

open Set Topology MeasureTheory ProbabilityTheory Filter RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics

section Tightness

variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E]

/-- A sequence is eventually bounded in probability. -/
@[expose] def BoundedInProbability {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) (X : ℕ → Ω → E) : Prop :=
  ∀ η : ℝ≥0∞, 0 < η → ∃ R : ℝ, 0 ≤ R ∧
    ∀ᶠ n in atTop, P {ω | R < ‖X n ω‖} < η

theorem exists_eventually_norm_tail {X : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ r : ℝ, 0 ≤ r ∧ ∀ᶠ n in atTop, P {ω | r ≤ ‖X n ω‖} < η := by
  let C (n : ℕ) : Set E := {x | (n : ℝ) ≤ ‖x‖}
  have hc (n : ℕ) : IsClosed (C n) := isClosed_le continuous_const continuous_norm
  have hi : (⋂ n, C n) = ∅ := by
    ext x
    simp only [mem_iInter, mem_empty_iff_false, iff_false]
    obtain ⟨n, hn⟩ := exists_nat_gt ‖x‖
    exact fun hx ↦ (not_le_of_gt hn) (hx n)
  have ht : Tendsto (fun n ↦ (Q.map Z) (C n)) atTop (𝓝 0) := by
    have ht := tendsto_measure_iInter_atTop (μ := Q.map Z)
      (fun n ↦ (hc n).measurableSet.nullMeasurableSet)
      (show Antitone C from fun n m hnm x hx ↦
        show (n : ℝ) ≤ ‖x‖ from (Nat.cast_le.mpr hnm).trans hx)
      ⟨0, measure_ne_top _ _⟩
    simpa [hi, Function.comp_def] using ht
  obtain ⟨r, hr⟩ := (ht.eventually (Iio_mem_nhds hη)).exists
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto (hc r)
  refine ⟨r, Nat.cast_nonneg _, ?_⟩
  have he := eventually_lt_of_limsup_lt (hlim.trans_lt hr)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (X n)) (C r)) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change (P.map (X n)) (C r) < η at hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) (hc r).measurableSet] at hn
  exact hn

theorem boundedInProbability_of_limit {X : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q) : BoundedInProbability P X := by
  intro η hη
  obtain ⟨r, hr, ht⟩ := exists_eventually_norm_tail h hη
  refine ⟨r, hr, ?_⟩
  filter_upwards [ht] with n hn
  exact (measure_mono (fun _ h ↦ (show r < ‖X n _‖ from h).le)).trans_lt hn

variable [NormedSpace ℝ E]

theorem consistent_of_rootN_limit {m : EstimatorSequence Ω E} {x : E} {Z : Ω' → E}
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    Consistent P m.estimate x := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨r, _, hr⟩ := boundedInProbability_of_limit h η hη
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr, hs.eventually (eventually_gt_atTop (r / ε))] with n hn hs
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖m.estimate n ω - x‖ at hw
  change r < ‖rootNError m.estimate x n ω‖
  rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hs).trans_le
    (mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg _))

omit [NormedSpace ℝ E] in
/-- Transfer a limit in distribution through a vanishing linearization error. -/
theorem limit_of_sub_tendstoInMeasure [SecondCountableTopology E] {a b : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P)
    (he : TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0)) :
    TendstoInDistribution a atTop Z (fun _ ↦ P) Q := by
  have hs := h.add_of_tendstoInMeasure_const he
    (fun n ↦ (ha n).sub (h.forall_aemeasurable n))
  exact hs.congr (fun n ↦ ae_of_all P fun ω ↦ by
    change b n ω + (a n ω - b n ω) = a n ω
    abel)
    (ae_of_all Q fun ω ↦ add_zero (Z ω))

end Tightness

variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Finite-variance vector CLT. The centered Gaussian limit is characterized by
the variances of all its linear projections. -/
theorem iid_vector_clt {X : ℕ → Ω → E} {Z : Ω' → E}
    (hind : iIndepFun X P) (hiid : ∀ n, IdentDistrib (X n) (X 0) P P)
    (hZ : HasGaussianLaw Z Q)
    (h₂ : ∀ t : E, MemLp (fun ω ↦ ⟪X 0 ω, t⟫) 2 P)
    (hmean : ∀ t : E, (∫ ω, ⟪X 0 ω, t⟫ ∂P) = 0)
    (hZmean : ∀ t : E, (∫ ω, ⟪Z ω, t⟫ ∂Q) = 0)
    (hvar : ∀ t : E, Var[fun ω ↦ ⟪Z ω, t⟫; Q] = Var[fun ω ↦ ⟪X 0 ω, t⟫; P]) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, X i ω)
      atTop Z (fun _ ↦ P) Q := by
  apply TendstoInDistribution.of_inner hZ.aemeasurable
  · intro n
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hiid i).aemeasurable_fst).const_smul _
  intro t
  let L : E →L[ℝ] ℝ := innerSL ℝ t
  have hL (x : E) : L x = ⟪x, t⟫ := real_inner_comm x t
  have hLm : Measurable L := L.continuous.measurable
  have hG : HasGaussianLaw (L ∘ Z) Q := hZ.map_of_measurable L hLm
  have hY : HasLaw (fun ω ↦ ⟪Z ω, t⟫)
      (gaussianReal 0 Var[fun ω ↦ ⟪X 0 ω, t⟫; P].toNNReal) Q := by
    have he : (L ∘ Z) = (fun ω ↦ ⟪Z ω, t⟫) := funext fun ω ↦ hL _
    refine ⟨?_, ?_⟩
    · rw [← he]
      exact hG.aemeasurable
    · rw [← he, hG.map_eq_gaussianReal, he, hZmean t, hvar t]
  have hproj : Measurable (fun x : E ↦ ⟪x, t⟫) := by fun_prop
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (X := fun n ω ↦ ⟪X n ω, t⟫) hY (h₂ t)
    (hind.comp (fun _ (x : E) ↦ ⟪x, t⟫) (fun _ ↦ hproj))
    (fun n ↦ (hiid n).comp hproj)
  rw [hmean t] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all Q fun _ ↦ rfl)
  simp [inner_smul_left, sum_inner]

/-- Coordinatewise vanishing errors give a vanishing pair error. -/
theorem pair_small {Ω A B : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [NormedAddCommGroup A] [NormedAddCommGroup B] {a : ℕ → Ω → A} {b : ℕ → Ω → B}
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ (a n ω,b n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at ha hb ⊢
  intro ε he
  have h := (ha ε he).add (hb ε he)
  simp only [sub_zero,zero_add] at h ⊢
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  simp only [Prod.norm_def,le_max_iff,Set.ofPred_or]
  exact measure_union_le _ _

/-- Convergent marginal laws make the laws of the pairs tight. -/
theorem pair_tight {Ω E F : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] [PseudoMetricSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [SecondCountableTopology E] [CompleteSpace E] [PseudoMetricSpace F] [MeasurableSpace F]
    [OpensMeasurableSpace F] [SecondCountableTopology F] [CompleteSpace F]
    {X : ℕ → Ω → E} {Y : ℕ → Ω → F} {Q : Measure E} {R : Measure F}
    [IsProbabilityMeasure Q] [IsProbabilityMeasure R]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution Y atTop id (fun _ ↦ P) R) :
    IsTightMeasureSet (range fun n ↦ P.map (fun w ↦ (X n w, Y n w))) := by
  have hm n := (hX.forall_aemeasurable n).prodMk (hY.forall_aemeasurable n)
  apply IsTightMeasureSet.prodMk
  · apply IsTightMeasureSet.subset
      (isTightMeasureSet_of_isCompact_closure hX.tendsto.isCompact_insert_range.closure)
    rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
    refine ⟨_, Or.inr ⟨n, rfl⟩, ?_⟩
    symm
    change (P.map (fun w ↦ (X n w, Y n w))).map Prod.fst = _
    rw [AEMeasurable.map_map_of_aemeasurable measurable_fst.aemeasurable (hm n)]
    rfl
  · apply IsTightMeasureSet.subset
      (isTightMeasureSet_of_isCompact_closure hY.tendsto.isCompact_insert_range.closure)
    rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
    refine ⟨_, Or.inr ⟨n, rfl⟩, ?_⟩
    symm
    change (P.map (fun w ↦ (X n w, Y n w))).map Prod.snd = _
    rw [AEMeasurable.map_map_of_aemeasurable measurable_snd.aemeasurable (hm n)]
    rfl

end Asymptotics

end
