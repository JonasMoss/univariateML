module

public import Asymptotics.Families.FKMLMixedRecovery
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional joint global MLE limit in the mixed FKML regions

## Deviations
Issue #114. Location is free. The endpoint needs SmallDrift and the
central coordinates need CentralBound at the fitted endpoint. No
tightness assumption on the rescaled global fit is imposed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {q : Chart} {σ a b : Option ℝ} {Q : ℕ → Ω → Chart}

def block (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  vector (orient d q) (orient d (Q n w)) n

theorem block_measurable (d : Bool) (q : Chart) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (block d q Q n) P := by
  unfold block vector
  refine (aemeasurable_const (b := √(n : ℝ))).smul ?_
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp_aemeasurable
  apply AEMeasurable.of_eval
  intro i
  cases d <;> fin_cases i <;> simp only [orient, Bool.false_eq_true, ↓reduceIte,
    Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val, Fin.reduceFinMk] <;> fun_prop

/-- One-sided relative error bound for the likelihood contrast between
the fit and bounded trials at exactly its fractional endpoint. -/
def CentralBound (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (σ a b : Option ℝ) (Q : ℕ → Ω → Chart) : Prop :=
  ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
    let x := orient d q
    let L := extendedTotal (FKMLRegular.observed s hq) logE i.1 i.2
    let B := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info x.2.1 x.2.2)) (central s d q i.1 i.2)
    let u := block d q Q i.1 i.2
    ∀ z ∈ domain ∩ holds none σ a b,
      lower (orient d z) = lower (orient d (Q i.1 i.2)) →
      let v := vector x (orient d z) i.1
      ‖v‖ ≤ R → ∃ l m : ℝ, L (Q i.1 i.2) = ↑l ∧ L z = ↑m ∧
        l - m ≤ B v - B u + ε * (1 + ‖u‖ ^ 2)

variable [IsProbabilityMeasure P]

theorem central_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq σ a b Q)
    (hc : CentralBound s d hq σ a b Q) :
    TendstoInMeasure P (fun n w ↦ block d q Q n w -
      optimizer ht hr (free d σ a b) (central s d q n w)) atTop (fun _ ↦ 0) := by
  let H := matrixInformation (moments ht hr).posDef
  let f := free d σ a b
  let v := fun n w ↦ optimizer ht hr f (central s d q n w)
  have hp : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ f) (cone_convex _ _ f) (cone_zero _ _ f) H).continuous
  have hv := ((moments ht hr).clt (fromSide s d)).continuous_comp hp
  have hT : BoundedInProbability P v := boundedInProbability_of_limit hv
  apply tendsto_of_relative_growth H.positive hT
  intro R hR ε he
  refine highProbability_of_ae_imp (hc R hR ε he) ?_ ?_
  · intro n
    have h₁ := block_measurable d q hm n
    have h₂ : AEMeasurable (v n) P := hv.forall_aemeasurable n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le h₂.norm aemeasurable_const).compl.union
      (nullMeasurableSet_le (by fun_prop) (by fun_prop))
  filter_upwards [hf] with w hw
  filter_upwards [hw, recover d hq hk ht hr R] with n hn hrec hcomp hR'
  have hu := vector_mem d hq hk hn.1 n
  obtain ⟨hmem, hmin⟩ := optimizer_spec ht hr f (central s d q n w)
  obtain ⟨z, hz, hl, hz'⟩ := hrec (Q n w) _ hmem hR'
  obtain ⟨l, m, h₁, h₂, hle⟩ := hcomp z hz hl (by rw [hz']; exact hR')
  have hmax := isMaxOn_iff.mp hn.2 z hz
  rw [h₁, h₂, EReal.coe_le_coe_iff] at hmax
  rw [hz'] at hle
  apply (growth (cone_convex _ _ f) H hmem hu hmin).trans
  unfold block at hle ⊢
  linarith only [hmax, hle]

/-- Joint law for the actual scaled endpoint and central coordinates. -/
theorem joint_mle (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq σ a b Q)
    (hd : SmallDrift s d q Q) (hc : CentralBound s d hq σ a b Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, block d q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr (free d σ a b) z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have h := global_peak s d hq ht hr hk hm hf hd
  unfold PeakLaw at h
  have hp : Continuous (optimizer ht hr (free d σ a b)) :=
    (argmax_lipschitz (cone_closed _ _ _) (cone_convex _ _ _) (cone_zero _ _ _)
      (matrixInformation (moments ht hr).posDef)).continuous
  have hj := h.continuous_comp (continuous_fst.fst.prodMk (hp.comp continuous_snd))
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦
    (shift_measurable d q hm n).prodMk (block_measurable d q hm n)) ?_
  have he := central_comparison s d hq ht hr hk hm hf hc
  have h0 : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  simpa only [Function.comp_def, Prod.mk_sub_mk, sub_self] using pair_small h0 he

end Asymptotics.FKMLMixed
