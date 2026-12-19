module

public import Asymptotics.Families.GB2EdgeBoxes
public import Asymptotics.Basic.SigmaCompactSelection

set_option linter.style.header false

/-! # A measurable global GB2 chart fit whenever attained

All fixed competing likelihoods are continuous in the centered sample.
Intersecting the closed comparison sets gives a sigma-compact graph and
hence a measurable choice, allowing ties. Upper and lower exponential
contacts are profiled at the extreme observations.

## Deviations

The graph describes samples where a chart member maximizes over the
listed standardized closure. Outside that projection the choice may
be arbitrary. No uniqueness of the finite sample maximizer is needed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {n : ℕ}

def lastIndex (hn : 0 < n) : Fin n := ⟨n-1,by omega⟩

/-- The sample starts at zero and ends at its maximum. The selected
chart trial beats all chart members and both opposite orientations. -/
def Best (hn : 0 < n) (z : Fin n → ℝ) (a : Code) : Prop :=
  z ⟨0,hn⟩ = 0 ∧ (∀ i, 0 ≤ z i ∧ z i ≤ z (lastIndex hn)) ∧
  (∀ b, codedScore z b ≤ codedScore z a) ∧
  (∀ g, Reverse g → (∑ i, g (z i)) ≤ codedScore z a) ∧
  ∀ r : ℝ, 0 < r → (∑ i, (log r - r * (z (lastIndex hn) - z i))) ≤ codedScore z a

variable {hn : 0 < n} {z : Fin n → ℝ} {a : Code}

theorem Best.chart (h : Best hn z a) (r : ℝ) (hr : 0 < r) (q : Option Trial) :
    chartScore z r q ≤ codedScore z a := by
  obtain ⟨b,hb,hq⟩ := code_surjective hr q
  simpa only [codedScore,hb,hq] using h.2.2.1 b

theorem Best.lower (h : Best hn z a) {r c : ℝ} (hr : 0 < r) (hc : ∀ i, c ≤ z i) :
    (∑ i, (log r - r * (z i - c))) ≤ codedScore z a := by
  have he := (hc ⟨0,hn⟩).trans_eq h.1
  apply le_trans _ (h.chart _ hr none)
  rw [chartScore]
  apply Finset.sum_le_sum
  intro i _
  exact sub_le_sub_left (mul_le_mul_of_nonneg_left (by linarith only [he]) hr.le) _

theorem Best.upper (h : Best hn z a) {r c : ℝ} (hr : 0 < r) (hc : ∀ i, z i ≤ c) :
    (∑ i, (log r - r * (c - z i))) ≤ codedScore z a := by
  apply le_trans _ (h.2.2.2.2 r hr)
  apply Finset.sum_le_sum
  intro i _
  exact sub_le_sub_left (mul_le_mul_of_nonneg_left (sub_le_sub_right (hc _) _) hr.le) _

theorem best_closed (hn : 0 < n) :
    IsClosed {p : (Fin n → ℝ) × Code | Best hn p.1 p.2} := by
  have hf : Continuous (fun p : (Fin n → ℝ) × Code ↦ codedScore p.1 p.2) :=
    codedScore_continuous hn
  unfold Best
  simp only [ofPred_and,ofPred_forall]
  refine (isClosed_eq (by fun_prop) continuous_const).inter
    ((isClosed_iInter fun i ↦ (isClosed_le continuous_const (by fun_prop)).inter
      (isClosed_le (by fun_prop) (by fun_prop))).inter
        ((isClosed_iInter fun b ↦ isClosed_le ?_ hf).inter
          ((isClosed_iInter fun g ↦ isClosed_iInter fun hg ↦ isClosed_le ?_ hf).inter
            (isClosed_iInter fun r ↦ isClosed_iInter fun hr ↦ isClosed_le ?_ hf))))
  · exact (codedScore_continuous hn).comp (continuous_fst.prodMk continuous_const)
  · obtain ⟨_,C,B,D,A,d,_,_,he⟩ := hg
    simp_rw [he]
    fun_prop
  · fun_prop

def success (hn : 0 < n) := {z : Fin n → ℝ | ∃ a, Best hn z a}

theorem success_measurable (hn : 0 < n) : MeasurableSet (success hn) :=
  SigmaCompactSelection.measurable_projection
    (isSigmaCompact_univ.of_isClosed_subset (best_closed hn) (subset_univ _))

theorem select_best (hn : 0 < n) :
    ∃ f : (Fin n → ℝ) → Code, Measurable f ∧ ∀ z ∈ success hn, Best hn z (f z) :=
  SigmaCompactSelection.selector
    (isSigmaCompact_univ.of_isClosed_subset (best_closed hn) (subset_univ _))

def centered (hn : 0 < n) (y : Fin n → ℝ) := fun i ↦ y i - y ⟨0,hn⟩

theorem centered_continuous (hn : 0 < n) : Continuous (centered hn) := by
  unfold centered
  fun_prop

/-- A measurable report of the fit, with the gain over the fitted hard law. -/
def record (hn : 0 < n) (y : Fin n → ℝ) (a : Code) : Statistic :=
  let z := centered hn y
  (n*y ⟨0,hn⟩,report a.rate (fun t ↦ chartScore z a.rate t -
    chartScore z (n / ∑ i, z i) none) a.trial,a.rate)

theorem record_measurable (hn : 0 < n) :
    Measurable (Function.uncurry (record hn)) := by
  let Z (x : (Fin n → ℝ) × Code) := centered hn x.1
  let gain (x : (Fin n → ℝ) × Code) := codedScore (Z x) x.2 -
    chartScore (Z x) (n / ∑ i, Z x i) none
  have hz : Measurable Z := (centered_continuous hn).measurable.comp measurable_fst
  have hg : Measurable gain := by
    apply ((codedScore_continuous hn).measurable.comp (hz.prodMk measurable_snd)).sub
    simp only [chartScore]
    fun_prop
  have he : Function.uncurry (record hn) = fun x : (Fin n → ℝ) × Code ↦
      (n*x.1 ⟨0,hn⟩,report x.2.rate (fun _ ↦ gain x) x.2.trial,x.2.rate) := by
    funext x
    simp only [Function.uncurry,record,gain,Z,codedScore]
    cases x.2.trial <;> rfl
  rw [he]
  simp only [Code.trial,apply_ite (report _ _)]
  simp only [Code.rate,report,soft]
  refine Measurable.prodMk (by fun_prop) (Measurable.prodMk ?_ (by fun_prop))
  exact Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
    (by fun_prop) (by fun_prop)

end
end Asymptotics.GB2Edge
end
