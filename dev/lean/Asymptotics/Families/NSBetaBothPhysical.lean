module

public import Asymptotics.Families.NSBetaBothGlobal

set_option linter.style.header false

/-!
# Two free endpoints of a nonstandard beta sample in physical units

The estimator optimizes the dossier log likelihood over all ordered
endpoint pairs. Standardization preserves all maximizers simultaneously
because it changes the log likelihood by a common finite term, even for
competitors with zero likelihood. Its inverse returns the physical
endpoints and transports the entire information matrix.

## Deviations

Both beta shapes are held above two. The theorem gives existence and
uniqueness with probability tending to one and the joint Gaussian limit
for every sequence exactly maximizing on events of such probability.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaBoth

open NSBetaJoint
local notation "F" => EuclideanSpace ℝ (Fin 2)

noncomputable def physicalLog (a b x : ℝ) (z : F) : EReal :=
  if z 0 < x ∧ x < z 1 then
    (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x) (z 0) (z 1) (a, b) : EReal)
  else ⊥

private noncomputable def undo (l w : ℝ) (z : F) : F :=
  WithLp.toLp 2 (fun i ↦ (z i - l) / w)

private theorem measurable_undo (l w : ℝ) : Measurable (undo l w) := by
  apply Continuous.measurable
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  exact ((PiLp.continuous_apply 2 _ i).sub continuous_const).div_const _

private theorem report_apply (l w : ℝ) (z : F) (i : Fin 2) :
    reportedMap l w endpoints z i = l + w * z i := by
  change (if (endpoints i).val < 2 then _ else _) = _
  exact ite_eq_left i.isLt

private theorem report_undo (l : ℝ) {w : ℝ} (hw : 0 < w) (z : F) :
    reportedMap l w endpoints (undo l w z) = z := by
  ext i
  rw [report_apply]
  change l + w * ((z i - l) / w) = z i
  rw [mul_div_cancel₀ _ hw.ne', add_sub_cancel]

private theorem mem_report (l : ℝ) {w : ℝ} (hw : 0 < w) (z : F) :
    reportedMap l w endpoints z ∈ region ↔ z ∈ region := by
  simp only [region, mem_ofPred_eq, report_apply, add_lt_add_iff_left, mul_lt_mul_iff_right₀ hw]

variable {a b l w : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem physicalLog_eq (ha : 2 < a) (hb : 2 < b) (l : ℝ) (hw : 0 < w)
    (y : ℝ) {z : F} (hz : z ∈ region) :
    physicalLog a b (l + w * sigmoid y) (reportedMap l w endpoints z) =
      criterion a b y z + ((-log w : ℝ) : EReal) := by
  have h := dossier_fitLog (chart_mem ha hb hz) l w y hw
  rw [chart_eq] at h
  rw [criterion, ← h]
  simp only [physicalLog, report_apply, add_lt_add_iff_left, mul_lt_mul_iff_right₀ hw]
  rfl

private theorem lift (ha : 2 < a) (hb : 2 < b) (l : ℝ) (hw : 0 < w)
    (s : IIDSample P ((betaMeasure a b).map (fun x ↦ l + w * x))) :
    ∃ v : IIDSample P (law a b), ∀ᵐ ω ∂P, ∀ n z,
      (z ∈ region ∧ IsMaxOn (extendedTotal v (criterion a b) n ω) region z) ↔
      (reportedMap l w endpoints z ∈ region ∧
        IsMaxOn (extendedTotal s (physicalLog a b) n ω) region (reportedMap l w endpoints z)) := by
  have hf : Measurable (fun y ↦ l + w * sigmoid y) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ -log (((x - l) / w)⁻¹ - 1)) := by fun_prop
  have hinv : Function.LeftInverse (fun x ↦ -log (((x - l) / w)⁻¹ - 1))
      (fun y ↦ l + w * sigmoid y) := by
    intro y
    simp only [add_sub_cancel_left, mul_div_cancel_left₀ _ hw.ne', sigmoid_def, inv_inv,
      add_sub_cancel_left, log_exp, neg_neg]
  have hmap : (betaMeasure a b).map (fun x ↦ l + w * x) =
      (law a b).map (fun y ↦ l + w * sigmoid y) := by
    rw [← sigmoid_pushforward a b (by linarith) (by linarith),
      Measure.map_map (by fun_prop) continuous_sigmoid.measurable]
    rfl
  obtain ⟨v, hv⟩ := IIDSample.lift_map hf hg hinv hmap s
  refine ⟨v, ?_⟩
  filter_upwards [hv] with ω hω
  intro n z
  have hs (u : F) (hu : u ∈ region) :
      extendedTotal s (physicalLog a b) n ω (reportedMap l w endpoints u) =
        extendedTotal v (criterion a b) n ω u + ((∑ _i ∈ Finset.range n, -log w : ℝ) : EReal) := by
    rw [Frechet.coe_sum_ereal]
    simp only [extendedTotal, ← hω, fun y ↦ physicalLog_eq ha hb l hw y hu, Finset.sum_add_distrib]
  rw [mem_report l hw]
  apply and_congr_right
  intro hz
  constructor
  · intro hm u hu
    let r := undo l w u
    have he : reportedMap l w endpoints r = u := report_undo l hw u
    have hr := (mem_report l hw r).mp (he.symm ▸ hu)
    change extendedTotal s (physicalLog a b) n ω u ≤ _
    rw [← he, hs r hr, hs z hz]
    exact add_le_add_left (hm hr) _
  · intro hm u hu
    have h := hm ((mem_report l hw u).mpr hu)
    change extendedTotal s (physicalLog a b) n ω (reportedMap l w endpoints u) ≤ _ at h
    rw [hs u hu, hs z hz] at h
    exact (EReal.addLECancellable_coe _).add_le_add_iff_right.mp h

/-- The free block is in the order (minimum, maximum). The Jacobian
scales both errors by the true width, preserving their covariance. -/
theorem physical_limit [IsProbabilityMeasure P] (ha : 2 < a) (hb : 2 < b)
    (l : ℝ) (hw : 0 < w) (s : IIDSample P ((betaMeasure a b).map (fun x ↦ l + w * x))) :
    let L := extendedTotal s (physicalLog a b)
    Tendsto (fun n ↦ P {ω | ¬ ∃! z, z ∈ region ∧ IsMaxOn (L n ω) region z}) atTop (𝓝 0) ∧
    (∃ m, ExactMaximum P L region m) ∧
    ∀ m, ExactMaximum P L region m →
      Efficient P m.estimate !₂[l, l + w]
        (Reparam.targetInformation (reportedJacobian w endpoints)
          ((information a b).submatrix endpoints endpoints)) := by
  intro L
  obtain ⟨v, hv⟩ := lift ha hb l hw s
  obtain ⟨hu, ⟨m, hm⟩, hlim⟩ := global_limit ha hb v
  let f := reportedMap l w endpoints
  have hf : Measurable f := (reportedMap_continuous _ _ _).measurable
  have htransport (u : EstimatorSequence Ω F) :
      ExactMaximum P (extendedTotal v (criterion a b)) region u ↔
        ExactMaximum P L region
          ⟨fun n ↦ f ∘ u.estimate n, fun n ↦ hf.comp (u.measurable_estimate n)⟩ := by
    unfold ExactMaximum
    have he (n : ℕ) :
        P {ω | ¬ (u.estimate n ω ∈ region ∧
          IsMaxOn (extendedTotal v (criterion a b) n ω) region (u.estimate n ω))} =
        P {ω | ¬ (f (u.estimate n ω) ∈ region ∧
          IsMaxOn (L n ω) region (f (u.estimate n ω)))} := by
      apply measure_congr
      filter_upwards [hv] with ω hω
      exact not_congr (hω n (u.estimate n ω))
    simp_rw [he]
    rfl
  refine ⟨?_, ⟨_, (htransport m).mp hm⟩, ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu (fun _ ↦ bot_le)
    intro n
    apply measure_mono_ae
    filter_upwards [hv] with ω hω
    intro h hn
    obtain ⟨z, hz, he⟩ := hn
    apply h
    refine ⟨f z, (hω n z).mp hz, ?_⟩
    intro y hy
    have hy' := (hω n (undo l w y)).mpr (by rw [report_undo l hw]; exact hy)
    exact (report_undo l hw y).symm.trans (congrArg f (he _ hy'))
  intro r hr
  let u : EstimatorSequence Ω F :=
    ⟨fun n ↦ undo l w ∘ r.estimate n, fun n ↦ (measurable_undo l w).comp (r.measurable_estimate n)⟩
  have hre : (fun n ↦ f ∘ u.estimate n) = r.estimate :=
    funext fun _ ↦ funext fun _ ↦ report_undo l hw _
  have hfit := (htransport u).mpr (by
    have e (n : ℕ) : f ∘ u.estimate n = r.estimate n := congrFun hre n
    simpa only [ExactMaximum, e] using hr)
  have h := Reparam.efficient_map
    (reportedMap_deriv l w endpoints _) hf (reportedJacobian_isUnit hw endpoints) (hlim u hfit)
  have ht : f (Held.freeTruth endpoints (truth a b)) = !₂[l, l + w] := by
    ext i
    unfold f
    rw [report_apply]
    fin_cases i
    · change l + w * 0 = l
      ring
    · change l + w * 1 = l + w
      ring
  rw [← hre, ← ht]
  exact h

end Asymptotics.NSBetaBoth
end
