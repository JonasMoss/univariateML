module

public import Asymptotics.Families.NIGCauchyTransport
public import Asymptotics.Families.NIGCauchyContrast
import all Asymptotics.Families.NIGSideReport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint reports for the Cauchy experiment

Any measurable report symmetric in the observations can be evaluated
on the ordered race with the coupled choices of both fits.

## Deviations

The standardized coordinates use location then scale. Weak convergence
on the race is a hypothesis of this transfer step.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy

abbrev Report := ℝ × V × V × (ℝ × ℝ) × ℝ × ℝ

noncomputable def regular (n : ℕ) (q : Param) := √(n:ℝ) • (base q - center)

theorem regular_continuous (n : ℕ) : Continuous (regular n) :=
  (continuous_const (y := √(n:ℝ))).smul (base_continuous.sub (continuous_const (y := center)))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (cauchyMeasure 0 1)} {Ξ : Type*} [MeasurableSpace Ξ]
  {Q : Measure Ξ} [IsProbabilityMeasure Q]

theorem Coupled.transfer_limit {B E : Type*} [MeasurableSpace B] [TopologicalSpace E]
    [MeasurableSpace E] [OpensMeasurableSpace E] {m : ℕ → Ω → B} {W : ℕ → Z → B}
    (h : Coupled s m W) {F : ∀ n, (Fin n → ℝ) → B → E}
    (hm : ∀ n, Measurable (Function.uncurry (F n)))
    (hp : ∀ n (σ : Equiv.Perm (Fin n)) y q, F n (y ∘ σ) q = F n y q)
    {L : Ξ → E}
    (ht : TendstoInDistribution (fun n z ↦ F n (obs n z.1) (W n z)) atTop L (fun _ ↦ R) Q) :
    TendstoInDistribution (fun n ω ↦ F n (data s n ω) (m n ω)) atTop L (fun _ ↦ P) Q := by
  refine ⟨fun n ↦ (hm n).comp_aemeasurable
    ((aemeasurable_data s n).prodMk (h.original n).aemeasurable), ht.aemeasurable_limit, ?_⟩
  exact ht.tendsto.congr fun n ↦ Subtype.ext (h.map_eq (f := F n) (hm n) (hp n))

noncomputable def report {n : ℕ} (y : Fin n → ℝ) (a : Param × Param) : Report :=
  (mean y, regular n a.1, regular n a.2, scaled n a.1,
    gain y a.1 - gain y a.2, 2 * gain y a.1)

private theorem gain_measurable (n : ℕ) :
    Measurable (Function.uncurry (gain (n := n))) := by
  unfold Function.uncurry gain
  refine Measurable.sub (Finset.measurable_fun_sum _ fun i _ ↦ ?_)
    (Finset.measurable_fun_sum _ fun i _ ↦ ?_)
  · exact NIGSide.log_measurable.comp
      (f := fun z : (Fin n → ℝ) × Param ↦ (z.1 i, z.2)) (by fun_prop)
  · exact NIGSide.log_measurable.comp
      (f := fun z : (Fin n → ℝ) × Param ↦ (z.1 i, truth)) (by fun_prop)

theorem report_measurable (n : ℕ) : Measurable (Function.uncurry (report (n := n))) := by
  have hf : Measurable (fun z : (Fin n → ℝ) × Param × Param ↦ gain z.1 z.2.1) :=
    (gain_measurable n).comp
      (f := fun z : (Fin n → ℝ) × Param × Param ↦ (z.1,z.2.1)) (by fun_prop)
  have hb : Measurable (fun z : (Fin n → ℝ) × Param × Param ↦ gain z.1 z.2.2) :=
    (gain_measurable n).comp
      (f := fun z : (Fin n → ℝ) × Param × Param ↦ (z.1,z.2.2)) (by fun_prop)
  have hr := (regular_continuous n).measurable
  refine Measurable.prodMk ?_ ((hr.comp measurable_snd.fst).prodMk
    ((hr.comp measurable_snd.snd).prodMk (Measurable.prodMk ?_
      ((hf.sub hb).prodMk (measurable_const.mul hf)))))
  · unfold mean
    fun_prop
  · unfold scaled
    fun_prop

theorem report_perm {n : ℕ} (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (a : Param × Param) :
    report (y ∘ σ) a = report y a := by
  have he (r : Param) : (∑ i, NIGDistinctEscape.nigLog ((y ∘ σ) i) r) =
      ∑ i, NIGDistinctEscape.nigLog (y i) r :=
    Equiv.sum_comp σ (fun i ↦ NIGDistinctEscape.nigLog (y i) r)
  have hm : mean (y ∘ σ) = mean y := congrArg (· / (n:ℝ)) (Equiv.sum_comp σ y)
  simp only [report, hm, gain, he]

variable {m : ℕ → Ω → Param × Param} {W : ℕ → Z → Param × Param}

theorem Coupled.limit (h : Coupled s m W) {L : Ξ → Report}
    (ht : TendstoInDistribution (fun n z ↦ report (obs n z.1) (W n z)) atTop L (fun _ ↦ R) Q) :
    TendstoInDistribution (fun n ω ↦ report (data s n ω) (m n ω)) atTop L (fun _ ↦ P) Q :=
  h.transfer_limit (F := fun _ ↦ report) report_measurable (fun _ ↦ report_perm) ht

end Asymptotics.NIGCauchy
