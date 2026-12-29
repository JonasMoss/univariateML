module

public import Asymptotics.Families.FKMLContactGapFractional
public import Asymptotics.Families.FKMLContactLocScaleTransfer
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint FKML location and scale with a fractional endpoint opposite a contact

Issue #142. The exact opposite displacement includes the contact spacing.
At the fractional scale its spacing term vanishes, while the contact
statistic retains its independent exponential limit.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)
    {Q : ℕ → Ω → Chart}

def locScaleShift (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (n:ℝ)^t * (t * sampleMin (leftGaps s 1 t) n w + (1+t)*((Q n w).1.2-1))

include ht in
private theorem fractional_spacing_shift (hm : ∀ n, AEMeasurable (Q n) P)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (locScaleShift s t Q i.1 i.2) ε) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,locScaleShift s t Q n w))
      atTop (fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have hx (n : ℕ) : AEMeasurable (locScaleShift s t Q n) P :=
    aemeasurable_const.mul ((aemeasurable_const.mul (aemeasurable_sampleMin _ n)).add
      (aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const)))
  have h := fractional_transfer s ht measurable_const (memLp_const _) (null_score s) hx hY
  let F := fun x : (ℝ × ℝ) × ℝ × ℝ ↦ (x.2.1,x.1.1)
  have hl := h.continuous_comp (show Continuous F by unfold F; fun_prop)
  let L := fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1)
  have e : (F ∘ fun z : PoissonSpace × ℝ × ℝ ↦
      (FKMLJoint.peak (1/t) z.1,z.2)) = L ∘ Prod.map id Prod.fst := rfl
  have hp : Measure.map (Prod.map id (@Prod.fst ℝ ℝ))
      ((poissonLaw (1/t)).prod (contactLaw.prod (Measure.dirac (0:ℝ)))) =
      (poissonLaw (1/t)).prod contactLaw := by
    rw [← Measure.map_prod_map _ _ measurable_id measurable_fst]
    simp [Measure.map_fst_prod]
  have hL : AEMeasurable L ((poissonLaw (1/t)).prod contactLaw) :=
    measurable_snd.aemeasurable.prodMk
      (((peak_measurable (exponent ht).1 (exponent ht).2).comp_quasiMeasurePreserving
        Measure.quasiMeasurePreserving_fst).fst)
  refine ⟨hl.forall_aemeasurable,hL,?_⟩
  refine Tendsto.mono_right hl.tendsto (le_of_eq ?_)
  congr 1
  apply Subtype.ext
  change Measure.map (F ∘ _) _ = Measure.map L _
  rw [e,← AEMeasurable.map_map_of_aemeasurable _ (measurable_id.prodMap measurable_fst).aemeasurable,hp]
  rwa [hp]

include ht in
theorem fractional_loc_scale_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScale Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (locScaleShift s t Q i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).1.1-1),(n:ℝ)^t*((Q n w).1.2-1))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1/(1+t),poissonRoot (1/t) z.1/(1+t)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have ha : Tendsto (fun n : ℕ ↦ (n:ℝ)^t / n) atTop (𝓝 0) := by
    apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn : (0:ℝ)<n),rpow_one]
  refine loc_scale_transfer s ⟨by linarith [ht.1],ht.2⟩ (a:=fun n ↦ (n:ℝ)^t)
    (Z:=fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1/(1+t))) hm h ha ?_
  have he : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)^t / n) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ ha)
  have hc := (fractional_spacing_shift s ht hm hY).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × ℝ ↦ (x.1.1,(x.1.2-t*x.2*x.1.1)/(1+t))) by fun_prop)
    he (fun _ ↦ aemeasurable_const)
  refine hc.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ by simp)
  have ht0 : 0 < t := by linarith [ht.1]
  simp only [spacing,locScaleShift,Prod.mk.injEq,true_and]
  by_cases hn : (n:ℝ) = 0
  · simp [hn,zero_rpow ht0.ne']
  field_simp
  ring

include ht in
theorem fractional_loc_scale_right_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScale Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps (orientedRight s) 1 t) i.1 i.2
        (locScaleShift (orientedRight s) t (FKMLTransition.reflected Q) i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2)),
      (n:ℝ)^t*((Q n w).1.1-1),(n:ℝ)^t*((Q n w).1.2-1))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-(poissonRoot (1/t) z.1/(1+t)),poissonRoot (1/t) z.1/(1+t)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have hl := fractional_loc_scale_of_accurate (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hY
  refine (hl.continuous_comp
    (show Continuous (fun x : ℝ × ℝ × ℝ ↦ (x.1,-x.2.1,x.2.2)) by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,FKMLTransition.reflected,FKMLTransition.reflectChart,sub_add_eq_sub_sub]
  congr 2
  ring

end Asymptotics.FKMLContact
