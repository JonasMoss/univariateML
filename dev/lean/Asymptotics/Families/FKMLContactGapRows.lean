module

public import Asymptotics.Families.FKMLContactGapScore
public import Asymptotics.Edge.Joint
import Mathlib.Tactic

set_option linter.style.header false

/-! # A contact gap independent of a limiting row sum

Issue #142. Scalar projections handle product spaces with the maximum norm.
The row sum can include singular scores and truncated likelihood records.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real BoundedContinuousFunction
open Asymptotics.FKMLFractional Asymptotics.Threshold Asymptotics.Edge.Joint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r : ℝ}
  {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
  [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E] {Q : Measure E}
  [IsProbabilityMeasure Q]

def spacing (r : ℝ) (n : ℕ) (w : Ω) := (n:ℝ)*sampleMin (leftGaps s 1 r) n w

def contactLaw := expMeasure (1/2)

instance : IsProbabilityMeasure contactLaw :=
  isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))

variable {F : ℕ → ℝ → E} (hf : ∀ n, Measurable (F n))
  (hc : TendstoInDistribution (rows s F) atTop id (fun _ ↦ P) Q)
  (ho : ∀ t (L : StrongDual ℝ E), Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in window r t n,
      ‖phase (L (F n x)) - ∫ y, phase (L (F n y)) ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0))

include hf hc ho in
omit [CompleteSpace E] [SecondCountableTopology E] in
private theorem projected (hr : r ∈ Icc (-1:ℝ) 1) (M : StrongDual ℝ E) :
    let := (Measure.isProbabilityMeasure_map_iff (μ:=Q) M.continuous.measurable.aemeasurable).mpr inferInstance
    TendstoInDistribution (fun n w ↦ (spacing s r n w,M (rows s F n w)))
      atTop id (fun _ ↦ P) (contactLaw.prod (Q.map M)) := by
  let := (Measure.isProbabilityMeasure_map_iff (μ:=Q) M.continuous.measurable.aemeasurable).mpr inferInstance
  let S (n : ℕ) (x : ℝ) := √(n:ℝ) * M (F n x)
  have he : (fun n ↦ normalizedScore s (S n) n) = fun n w ↦ M (rows s F n w) := by
    funext n w
    by_cases hn : n = 0
    · simp [hn,normalizedScore,rows]
    simp only [normalizedScore,S,rows,map_sum,smul_eq_mul,← Finset.mul_sum,
      inv_mul_cancel_left₀ (by positivity : √(n:ℝ) ≠ 0)]
  have hS (n) : Measurable (S n) := measurable_const.mul (M.continuous.measurable.comp (hf n))
  have hclt : TendstoInDistribution (fun n ↦ normalizedScore s (S n) n)
      atTop id (fun _ ↦ P) (Q.map M) := by
    rw [he]
    have h := hc.continuous_comp M.continuous
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    convert h.tendsto using 2
    simp [Function.comp_def]
  have hosc (t u : ℝ) : Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in window r t n,
      ‖scoreChar u (S n) n x - ∫ y, scoreChar u (S n) n y ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0) := by
    apply (ho t (u • M)).congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have ha (x : ℝ) : scoreChar u (S n) n x = phase ((u • M) (F n x)) := by
      simp only [scoreChar,phase,Real.inner_apply,S,show (u • M) (F n x) = u * M (F n x) by rfl]
      rw [mul_assoc,inv_mul_cancel_left₀ (by positivity),mul_comm Complex.I,mul_comm u]
    simp_rw [ha]
  have h := gap_rows s hr hS hclt hosc
  simp only [show ∀ n w, normalizedScore s (S n) n w = M (rows s F n w) from
    fun n w ↦ congrFun (congrFun he n) w] at h
  exact h

include hf hc ho in
theorem gap_joint (hr : r ∈ Icc (-1:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (spacing s r n w,rows s F n w))
      atTop id (fun _ ↦ P) (contactLaw.prod Q) := by
  have hx : TendstoInDistribution (spacing s r) atTop id (fun _ ↦ P) contactLaw :=
    gap_limit s hr
  apply joint_of_dual hx hc
  intro L
  let A := L.comp (ContinuousLinearMap.inl ℝ ℝ E)
  let M := L.comp (ContinuousLinearMap.inr ℝ ℝ E)
  let D : StrongDual ℝ (ℝ × ℝ) := A.coprod (ContinuousLinearMap.id ℝ ℝ)
  let xy : (ℝ × E) → ℝ × ℝ := Prod.map id M
  have hm : Measurable xy := measurable_id.prodMap M.continuous.measurable
  have he (x : ℝ × E) : D (xy x) = L x := by
    change A x.1 + M x.2 = L x
    exact L.comp_inl_add_comp_inr x
  have h := (projected s hf hc ho hr M)
  have hu := (ProbabilityMeasure.tendsto_iff_forall_integral_rclike_tendsto ℂ).mp h.tendsto
    (probCharDual D)
  have eq (μ : Measure (ℝ × E)) : charFunDual (μ.map xy) D = charFunDual μ L := by
    rw [charFunDual_apply,charFunDual_apply,integral_map hm.aemeasurable (by fun_prop)]
    simp only [he]
  have hxy : (contactLaw.prod Q).map xy = contactLaw.prod (Q.map M) := by
    rw [← Measure.map_prod_map _ _ measurable_id M.continuous.measurable,Measure.map_id]
  change Tendsto (fun n ↦ charFunDual (P.map (fun w ↦ (spacing s r n w,M (rows s F n w)))) D)
    atTop (𝓝 (charFunDual ((contactLaw.prod (Q.map M)).map id) D)) at hu
  rw [Measure.map_id,← hxy,eq] at hu
  apply hu.congr
  intro n
  rw [← eq,AEMeasurable.map_map_of_aemeasurable hm.aemeasurable
    ((hx.forall_aemeasurable n).prodMk (hc.forall_aemeasurable n))]
  rfl

end Asymptotics.FKMLContact
