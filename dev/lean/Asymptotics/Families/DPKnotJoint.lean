module

public import Asymptotics.Families.DPKnotUniqueSample
public import Asymptotics.Families.LeftEMGEdgeJoint

set_option linter.style.header false

/-!
# Double Pareto knot selection jointly with the regular score

The knot reports for a sample of size `n + 1` stabilize on the infinite
spacing coupling. Apply mixing convergence to both reports together.
The surviving rate score then has an independent Gaussian limit.

## Deviations

The score here uses the standardized exponential sample. Recovering the
surviving rate from this score requires the additional profile expansion.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.DPKnot

/-- The integer rank embeds continuously into the discrete additive group
of integers. Decoding is continuous even away from the embedded reports. -/
private abbrev SignedReport := ℤ × ℝ × ℝ × ℝ

private def encode : Report → SignedReport := Prod.map Nat.cast id
private def decode : SignedReport → Report := Prod.map Int.toNat id

private theorem encode_cont : Continuous encode :=
  (continuous_of_discreteTopology : Continuous (Nat.cast : ℕ → ℤ)).prodMap continuous_id

private theorem decode_cont : Continuous decode :=
  (continuous_of_discreteTopology : Continuous Int.toNat).prodMap continuous_id

private theorem decode_encode (r : Report) : decode (encode r) = r := by
  simp [encode, decode, Prod.map]

/-- Both free and held reports share their entire limiting edge experiment
and are jointly independent of the limiting score. -/
theorem joint_spacing_law :
    TendstoInDistribution (fun n w ↦ (sampleReports n w, -LeftGammaJointRace.bulk (n + 1) w))
      atTop (fun p : (ℕ → ℝ) × ℝ ↦ ((limitReport p.1, limitReport p.1), p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  let A := fun n w ↦ Prod.map encode encode (sampleReports (n - 1) w)
  let Y := fun w ↦ Prod.map encode encode (limitReport w, limitReport w)
  have henc := encode_cont.prodMap encode_cont
  have hY : Measurable Y :=
    henc.measurable.comp (measurable_limitReport.prodMk measurable_limitReport)
  have hA (n) : AEMeasurable (A n) stdExpSpace :=
    (henc.measurable.comp (measurable_sampleReports (n - 1))).aemeasurable
  have hlim : ∀ᵐ w ∂stdExpSpace, Tendsto (fun n ↦ A n w) atTop (𝓝 (Y w)) := by
    filter_upwards [ae_joint_recovery] with w hw
    have h : Tendsto (fun n ↦ sampleReports n w) atTop (𝓝 (limitReport w, limitReport w)) :=
      hw _ _ (fun n ↦ finite_pick_wins freeScore n (spacings w))
        (fun n ↦ finite_pick_wins heldScore n (spacings w))
    exact (henc.tendsto _).comp (h.comp (tendsto_sub_atTop_nat 1))
  have h := (LeftEMGEdgeJoint.joint_moving hY hA hlim).continuous_comp
    ((decode_cont.prodMap decode_cont).prodMap (continuous_id : Continuous (id : ℝ → ℝ)))
  have hu : Tendsto (fun n : ℕ ↦ n + 1) atTop atTop :=
    tendsto_atTop.mpr fun k ↦ (eventually_ge_atTop k).mono fun n hn ↦ hn.trans (Nat.le_succ n)
  have hs : TendstoInDistribution
      (fun n w ↦ (Prod.map decode decode (A (n + 1) w), -LeftGammaJointRace.bulk (n + 1) w))
      atTop (fun p : (ℕ → ℝ) × ℝ ↦ (Prod.map decode decode (Y p.1), p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) :=
    ⟨fun n ↦ h.forall_aemeasurable (n + 1), h.aemeasurable_limit, h.tendsto.comp hu⟩
  apply hs.congr
  · intro n
    refine ae_of_all _ fun w ↦ Prod.ext ?_ rfl
    simp [A, Prod.map, decode_encode]
  · refine ae_of_all _ fun p ↦ Prod.ext ?_ rfl
    simp [Y, Prod.map, decode_encode]

/-- Transfer the joint law through the exact finite-dimensional spacing
representation. The same `n + 1` observations determine both reports and
the regular score. -/
theorem joint_iid_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) :
    TendstoInDistribution
      (fun n ω ↦ (orderedReports s n ω, -LeftGammaJointRace.bulk (n + 1) (samplePath s n ω)))
      atTop (fun p : (ℕ → ℝ) × ℝ ↦ ((limitReport p.1, limitReport p.1), p.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have he (n : ℕ) : IdentDistrib
      (fun ω ↦ (orderedReports s n ω, -LeftGammaJointRace.bulk (n + 1) (samplePath s n ω)))
      (fun w ↦ (sampleReports n w, -LeftGammaJointRace.bulk (n + 1) w)) P stdExpSpace := by
    refine iid_transfer s n ((measurable_sampleReports n).prodMk
      (LeftGammaJointRace.bulk_meas (n + 1)).neg) ?_
    intro x y h
    refine Prod.ext (reports_congr h) ?_
    have hs : (∑ i ∈ Finset.range (n + 1), x i) = ∑ i ∈ Finset.range (n + 1), y i :=
      Finset.sum_congr rfl fun i hi ↦ h i (Finset.mem_range.mp hi)
    simp only [LeftGammaJointRace.bulk, hs, Pi.neg_apply]
  refine ⟨fun n ↦ (he n).aemeasurable_fst, joint_spacing_law.aemeasurable_limit,
    joint_spacing_law.tendsto.congr' ?_⟩
  exact Eventually.of_forall fun n ↦ Subtype.ext (he n).map_eq.symm

theorem spacing_sum (n : ℕ) (w : ℕ → ℝ) :
    (∑ i ∈ Finset.range (n + 1), w i) = w 0 + mass (spacings w) n := by
  rw [Finset.sum_range_succ', add_comm]
  rfl

/-- The score on the spacing coupling is exactly the centered negative
sum of the original standardized log distances. -/
theorem score_sum {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (expMeasure 1)) (n : ℕ) (ω : Ω) :
    -LeftGammaJointRace.bulk (n + 1) (samplePath s n ω) =
      (Real.sqrt (n + 1 : ℕ))⁻¹ * (↑(n + 1 : ℕ) - ∑ i : Fin (n + 1), s.obs i ω) := by
  let x := fun i : Fin (n + 1) ↦ s.obs i ω
  have hy : OrderedArrivals.ordered s (n + 1) ω = x ∘ Tuple.sort x := by
    funext i
    exact TauCeti.orderStatistic_def i x
  have hs : samplePath s n ω = code (x ∘ Tuple.sort x) := by
    rw [samplePath, hy]
    rfl
  rw [LeftGammaJointRace.bulk, spacing_sum, hs, code_sum]
  simp only [Function.comp_apply, Equiv.sum_comp (Tuple.sort x) x,
    ← mul_neg, neg_sub]
  rfl

end Asymptotics.DPKnot

end
