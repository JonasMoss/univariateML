module

public import Asymptotics.Families.FKMLContactLocOpposite
public import Asymptotics.Families.FKMLContactGapFractional
public import Asymptotics.Families.FKMLContactGapCritical
import all Asymptotics.Families.FKMLContactRegularCriticalTrial
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Location and the free shape opposite an FKML contact

Issue #142. Transfer the critical and fractional opposite-endpoint limits
through the exact nonlinear displacement, retaining the contact spacing.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

private theorem opposite_transfer {a : ℕ → ℝ} {Z : Ω' → ℝ × ℝ}
    (ht : t ∈ Ioo (0:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q)
    (ha : Tendsto (fun n : ℕ ↦ a n/(n:ℝ)) atTop (𝓝 0))
    (hl : TendstoInDistribution (fun n w ↦ (spacing s t n w,a n * oppositeShift s t Q n w))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),a n*((Q n w).2.2-t)))
      atTop (fun z ↦ ((Z z).1,-(Z z).2*t)) (fun _ ↦ P) ν := by
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hf := fit_tendsto s ⟨hr.1,hr.2.le⟩ h
  have hu (n : ℕ) : AEMeasurable (fun w ↦ (a n/(n:ℝ),(Q n w).2.2)) P :=
    aemeasurable_const.prodMk (hm n).snd.snd
  have hc : TendstoInMeasure P (fun n w ↦ (a n/(n:ℝ),(Q n w).2.2)) atTop (fun _ ↦ (0,t)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hu n).aestronglyMeasurable)
    filter_upwards [hf] with w hw using ha.prodMk_nhds hw.snd_nhds.snd_nhds
  have hj := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × ℝ × ℝ ↦
      (x.1.1,(t*x.2.1*x.1.1-x.1.2)*x.2.2)) by fun_prop) hc hu
  have hx (n : ℕ) : AEMeasurable (fun w ↦ ((n:ℝ)*((Q n w).1.1-1),a n*((Q n w).2.2-t))) P :=
    (aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)).prodMk
      (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const))
  refine (limit_of_sub_tendstoInMeasure hj hx ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ by simp)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hx n).sub (hj.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [loc_opposite_pin s hr h,hf,h] with w hp hw hh
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := hw.snd_nhds.snd_nhds
  apply tendsto_const_nhds.congr'
  filter_upwards [hp,hb.eventually_const_lt ht.1,eventually_ge_atTop 3] with n hn hb' hn'
  have hs := (hh n hn').1.2.2.1 rfl
  rw [hs] at hn
  have hn0 : 0 < (n:ℝ) := by exact_mod_cast (show 0 < n by omega)
  symm
  apply sub_eq_zero.mpr
  simp only [spacing,oppositeShift,← hn,Prod.mk.injEq,true_and]
  field_simp
  ring

omit [IsProbabilityMeasure P] in
private theorem shift_meas (hm : ∀ n, AEMeasurable (Q n) P) (t : ℝ) (n : ℕ) :
    AEMeasurable (oppositeShift s t Q n) P :=
  ((aemeasurable_const.mul (aemeasurable_sampleMin _ n)).add
    (aemeasurable_const.div (hm n).snd.snd)).sub aemeasurable_const

local notation "c" => (1/2:ℝ)

theorem critical_loc_opposite_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locOpposite Q)
    (he : TendstoInMeasure P (fun n w ↦ criticalRate n * oppositeShift s c Q n w -
      FKMLCritical.reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),
      criticalRate n*((Q n w).2.2-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  refine opposite_transfer s (Z := id) (by constructor <;> norm_num) hm h
    CriticalScale.rate_ratio ?_
  have hl := critical_limit s
  have hx (n : ℕ) : AEMeasurable (fun w ↦ (spacing s c n w,criticalRate n*oppositeShift s c Q n w)) P :=
    (hl.forall_aemeasurable n).fst.prodMk (aemeasurable_const.mul (shift_meas s hm c n))
  refine limit_of_sub_tendstoInMeasure hl hx ?_
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  simpa only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,
    max_eq_right (norm_nonneg _)] using he ε hε

theorem critical_loc_opposite_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c locOpposite Q)
    (he : TendstoInMeasure P (fun n w ↦ criticalRate n *
      oppositeShift (orientedRight s) c (FKMLTransition.reflected Q) n w -
      FKMLCritical.reference (rightGaps (orientedRight s) 1 c) n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),
      criticalRate n*((Q n w).2.1-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  refine (critical_loc_opposite_of_error (orientedRight s) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h) he).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart]
  congr 2
  ring

variable (ht : t ∈ Ioo (1/2:ℝ) 1)

include ht in
theorem accurate_spacing_shift {Y : ℕ → Ω → ℝ} (hx : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (Y i.1 i.2) ε) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,Y n w))
      atTop (fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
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
theorem fractional_loc_opposite_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t * oppositeShift s t Q i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),
      (n:ℝ)^t*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have ha : Tendsto (fun n : ℕ ↦ (n:ℝ)^t / n) atTop (𝓝 0) := by
    apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn : (0:ℝ)<n),rpow_one]
  refine opposite_transfer s (a := fun n ↦ (n:ℝ)^t)
    (Z := fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
    ⟨by linarith [ht.1],ht.2⟩ hm h ha ?_
  exact accurate_spacing_shift s ht (fun n ↦ aemeasurable_const.mul (shift_meas s hm t n)) hY

include ht in
theorem fractional_loc_opposite_right_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locOpposite Q)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps (orientedRight s) 1 t) i.1 i.2
        ((i.1:ℝ)^t * oppositeShift (orientedRight s) t (FKMLTransition.reflected Q) i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),
      (n:ℝ)^t*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  refine (fractional_loc_opposite_of_accurate (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hY).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart]
  congr 2
  ring

end Asymptotics.FKMLContact
