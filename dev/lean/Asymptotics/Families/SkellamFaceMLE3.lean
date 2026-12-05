module

public import Asymptotics.Families.SkellamCells3
public import Asymptotics.Families.SkellamJoint3
import all UnivariateML.Family.Discrete3Skellam

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
open UnivariateML.Discrete3Skellam

namespace Asymptotics.SkellamLeakage

def orientedCount (positive : Bool) (x : ℕ) : ℤ :=
  if positive then x else -(x:ℤ)

def selectedAxis (positive : Bool) (d : ℝ) : ℝ×ℝ :=
  if positive then (d,0) else (0,d)

def activeRate (positive : Bool) (p : ℝ×ℝ) : ℝ :=
  if positive then p.1 else p.2

def oppositeRate (positive : Bool) (p : ℝ×ℝ) : ℝ :=
  if positive then p.2 else p.1

private theorem active_selected (positive : Bool) (d : ℝ) :
    activeRate positive (selectedAxis positive d)=d := by cases positive <;> rfl

private theorem opposite_selected (positive : Bool) (d : ℝ) :
    oppositeRate positive (selectedAxis positive d)=0 := by cases positive <;> rfl

private theorem active_measurable (positive : Bool) : Measurable (activeRate positive) := by
  cases positive
  · exact measurable_snd
  · exact measurable_fst

/-- Probability-level stitching of the global face selection and the
positive-rate CLT. The fit may fail to maximize on events of vanishing
probability; no rate is assumed for those events. -/
theorem allFree_face_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (positive : Bool) (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r))
    (est : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (est.estimate n ω∈domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ orientedCount positive (s.obs i ω))) domain (est.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | oppositeRate positive (est.estimate n ω)≠0}) atTop (𝓝 0) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*(activeRate positive (est.estimate n ω)-(r:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 r) := by
  let mean (n : ℕ) (ω : Ω) := UnivariateML.Discrete.avg (fun i : Fin n ↦ s.obs i ω)
  let G (n : ℕ) : Set Ω := {ω | ∀ p∈domain,
      IsMaxOn (likelihood (fun i : Fin n ↦ orientedCount positive (s.obs i ω))) domain p ↔
        p=selectedAxis positive (mean n ω)}
  have hGe : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω∈G n := by
    cases positive
    · filter_upwards [allFree_negative_face_exact r hr s] with ω hω
      filter_upwards [hω] with n hn
      exact hn.2.2
    · filter_upwards [allFree_positive_face_exact r hr s] with ω hω
      filter_upwards [hω] with n hn
      exact hn.2.2
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    let H : Set (Fin n→ℕ) := {x | ∀ p∈domain,
      IsMaxOn (likelihood (fun i : Fin n ↦ orientedCount positive (x i))) domain p ↔
        p=selectedAxis positive (UnivariateML.Discrete.avg x)}
    have he : G n=(fun ω (i : Fin n) ↦ s.obs i ω) ⁻¹' H := rfl
    rw [he]
    exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage MeasurableSet.of_discrete
  have hsame : ∀ᵐ ω ∂P,∀ n,(ω∈toMeasurable P (G n))↔(ω∈G n) :=
    ae_all_iff.mpr fun n ↦ (hG n).toMeasurable_ae_eq
  have hGe' : ∀ᵐ ω ∂P,∀ᶠ n in atTop,ω∈toMeasurable P (G n) := by
    filter_upwards [hsame,hGe] with ω hs hg
    filter_upwards [hg] with n hn
    exact (hs n).2 hn
  have hg' := tendsto_measure_compl_of_ae_eventually (fun n ↦ measurableSet_toMeasurable P (G n)) hGe'
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) :=
    hg'.congr fun n ↦ measure_congr (hG n).toMeasurable_ae_eq.compl
  let B (n : ℕ) : Set Ω := {ω | ¬ (est.estimate n ω∈domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ orientedCount positive (s.obs i ω))) domain (est.estimate n ω))}
  have hsum : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)) atTop (𝓝 0) := by
    simpa [B] using hg.add hfit
  have hmatch (n : ℕ) (ω : Ω) (hg : ω∈G n) (hb : ω∉B n) :
      est.estimate n ω=selectedAxis positive (mean n ω) := by
    have h := not_not.mp hb
    exact (hg _ h.1).1 h.2
  constructor
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ (measure_mono (t:=(G n)ᶜ∪B n) (fun ω hw ↦ by
      by_contra h
      have he := hmatch n ω (not_not.mp (fun hn ↦ h (Or.inl hn))) (fun hn ↦ h (Or.inr hn))
      exact hw (he ▸ opposite_selected positive _))).trans (measure_union_le _ _)
  · let X (n : ℕ) (ω : Ω) := (Real.sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n,(s.obs i ω:ℝ))-(n:ℝ)*(r:ℝ))
    let Y (n : ℕ) (ω : Ω) := Real.sqrt (n:ℝ)*(activeRate positive (est.estimate n ω)-(r:ℝ))
    have hX : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 r) := poisson_mean_clt r s
    have hY (n : ℕ) : AEMeasurable (Y n) P :=
      (((active_measurable positive).comp (est.measurable_estimate n)).sub measurable_const |>.const_mul _).aemeasurable
    have hsame (n : ℕ) (ω : Ω) (h : est.estimate n ω=selectedAxis positive (mean n ω)) :
        Y n ω=X n ω := by
      unfold X Y
      rw [h,active_selected]
      unfold mean UnivariateML.Discrete.avg
      rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ (s.obs i ω:ℝ))]
      by_cases hn : n=0
      · simp [hn]
      · have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
        have hs := Real.sq_sqrt hnR.le
        have hs0 : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnR
        field_simp [hnR.ne',hs0.ne']
        rw [hs]
    apply tendstoInDistribution_of_tendstoInMeasure_sub Y id hX ?_ hY
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ (measure_mono (t:=(G n)ᶜ∪B n) (fun ω hw ↦ by
      by_contra h
      have he := hsame n ω (hmatch n ω (not_not.mp (fun hn ↦ h (Or.inl hn))) (fun hn ↦ h (Or.inr hn)))
      change ε≤‖Y n ω-X n ω-0‖ at hw
      simp [he,hε.not_ge] at hw)).trans (measure_union_le _ _)

end Asymptotics.SkellamLeakage
end
