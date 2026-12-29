module

public import Asymptotics.Families.FKMLJointJacobian
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Continuity of the fixed-endpoint trial quantile and score derivative

Comparing the quantile equation at two fixed interior probabilities
traps the solution throughout a neighborhood of the trial shapes
and observation. Composition then gives continuity of the derivative.

## Deviations
The span is fixed and positive and both shapes are in (1/3, 1).
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {a b t r l d : ℝ}

theorem trial_cont (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hl : 0 < l) (hd : d ∈ Ioo 0 l) :
    ContinuousAt (fun x : Pair × ℝ ↦ trialProb l x.2 x.1.1 x.1.2) ((a,b),d) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  obtain ⟨hp,he⟩ := trial_eq ha0 hb0 hl hd
  let A := fun x : Pair × ℝ ↦ (1+x.1.1/x.1.2)*x.2/l
  have hA : ContinuousAt A ((a,b),d) := by unfold A; fun_prop (disch := simp [hb0.ne'])
  have h1 : Continuous (fun x : Pair × ℝ ↦ x.1.1) := by fun_prop
  have h2 : Continuous (fun x : Pair × ℝ ↦ x.1.2) := by fun_prop
  have h3 : Continuous (fun x : Pair × ℝ ↦ x.2) := by fun_prop
  have hh : ∀ᶠ x : Pair × ℝ in 𝓝 ((a,b),d), 0 < x.1.1 ∧ 0 < x.1.2 ∧ x.2 ∈ Ioo 0 l :=
    (h1.continuousAt.eventually (lt_mem_nhds ha0)).and
      ((h2.continuousAt.eventually (lt_mem_nhds hb0)).and
        (h3.continuousAt.eventually (Ioo_mem_nhds hd.1 hd.2)))
  have hg (v : ℝ) (hv : v ∈ Ioo (0:ℝ) 1) :
      ContinuousAt (fun x : Pair × ℝ ↦ gap x.1.1 x.1.2 v) ((a,b),d) := by
    have h : ContinuousAt (fun x : Pair × ℝ ↦ v^x.1.1 +
        x.1.1*((1-(1-v)^x.1.2)/x.1.2)) ((a,b),d) := by
      have hv0 := hv.1
      have hv1 := sub_pos.mpr hv.2
      fun_prop (disch := simp only; positivity)
    refine h.congr ?_
    filter_upwards [hh] with x hx
    simp [gap,FKMLWindows.opposite,hx.2.1.ne']
  rw [ContinuousAt,tendsto_order]
  constructor
  · intro u hu
    obtain ⟨v,hv,hv'⟩ := exists_between (max_lt hu hp.1)
    have hv1 : v ∈ Ioo (0:ℝ) 1 := ⟨(max_lt_iff.mp hv).2,hv'.trans hp.2⟩
    have h : gap a b v < A ((a,b),d) := ((gap_strictMonoOn ha0 b) hv1 hp hv').trans_eq he
    filter_upwards [hh,(hg v hv1).eventually_lt hA h] with x hx hx'
    exact (max_lt_iff.mp hv).1.trans ((gap_lt_iff hx.1 x.1.2 hv1 _).mp hx')
  · intro u hu
    obtain ⟨v,hv,hv'⟩ := exists_between (lt_min hu hp.2)
    have hv1 : v ∈ Ioo (0:ℝ) 1 := ⟨hp.1.trans hv,(lt_min_iff.mp hv').2⟩
    have h : A ((a,b),d) < gap a b v := he.symm.trans_lt (gap_strictMonoOn ha0 b hp hv1 hv)
    filter_upwards [hh,hA.eventually_lt (hg v hv1) h] with x hx hx'
    obtain ⟨hq,hg'⟩ := trial_eq hx.1 hx.2.1 hl hx.2.2
    exact (((gap_strictMonoOn hx.1 x.1.2).lt_iff_lt hq hv1).mp
      (hg'.trans_lt hx')).trans (lt_min_iff.mp hv').1

def evalH (t r : ℝ) (x : Pair × Pair) (u : ℝ) :=
  H x.1.1 x.1.2 (trialProb (1+t/r) (gap t r (inside u)) x.1.1 x.1.2) x.2

private theorem H_joint (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (v : Pair) :
    ContinuousAt (fun x : (Pair × ℝ) × Pair ↦ H x.1.1.1 x.1.1.2 x.1.2 x.2) (((a,b),p),v) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hp0 := hp.1
  have hq := sub_pos.mpr hp.2
  have hd : ContinuousAt (fun x : (Pair × ℝ) × Pair ↦ fderiv ℝ raw x.1) (((a,b),p),v) :=
    ((raw_smooth ha hb hp).continuousAt_fderiv one_ne_zero).comp_of_eq
      (continuous_fst.continuousAt (x := (((a,b),p),v))) rfl
  apply hd.clm_apply (g := fun x : (Pair × ℝ) × Pair ↦
    (x.2,project x.2 (displacement x.1.1.1 x.1.1.2 x.1.2)))
  apply ContDiffAt.continuousAt (𝕜 := ℝ) (n := 1)
  unfold project displacement flux numerator jac
  fun_prop (disch := simp only [sub_sub_cancel]; positivity)

theorem evalH_cont (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) {x : Pair × Pair}
    (ha : x.1.1 ∈ ShapeRange) (hb : x.1.2 ∈ ShapeRange) (u : ℝ) :
    ContinuousAt (fun y ↦ evalH t r y u) x := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < x.1.1 := by linarith [ha.1]
  have hb0 : 0 < x.1.2 := by linarith [hb.1]
  have hl : 0 < 1+t/r := by positivity
  have hd := gap_inside ht0 hr0 (inside_mem u)
  have hc := (trial_cont ha hb hl hd).comp_of_eq
    (show ContinuousAt (fun y : Pair × Pair ↦ (y.1,gap t r (inside u))) x by fun_prop) rfl
  exact (H_joint ha hb (trial_eq ha0 hb0 hl hd).1 x.2).comp_of_eq
    ((continuous_fst.continuousAt.prodMk hc).prodMk continuous_snd.continuousAt) rfl

theorem evalH_measurable (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) {x : Pair × Pair}
    (ha : x.1.1 ∈ ShapeRange) (hb : x.1.2 ∈ ShapeRange) : Measurable (evalH t r x) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < x.1.1 := by linarith [ha.1]
  have hb0 : 0 < x.1.2 := by linarith [hb.1]
  have hl : 0 < 1+t/r := by positivity
  let f (p : ℝ) := H x.1.1 x.1.2 p x.2
  let g (u : ℝ) := trialProb (1+t/r) (gap t r (inside u)) x.1.1 x.1.2
  have hc : ContinuousOn f (Ioo (0:ℝ) 1) := by
    intro p hp
    exact ((cont_H ha hb hp x.2).comp
      (show ContinuousAt (fun y : ℝ ↦ (x.1,y)) p by fun_prop)).continuousWithinAt
  have hg : Measurable g := by
    have hm : Monotone (cdfGap x.1.1 x.1.2) :=
      fun _ _ h ↦ MeasureTheory.measureReal_mono (Iic_subset_Iic.mpr h)
    exact hm.measurable.comp
      ((((measurable_gap t r).comp measurable_inside).const_mul _).div_const _)
  have hi (u : ℝ) : g u ∈ Ioo (0:ℝ) 1 :=
    (trial_eq ha0 hb0 hl (gap_inside ht0 hr0 (inside_mem u))).1
  exact (continuousOn_iff_continuous_domRestrict.mp hc).measurable.comp (hg.subtype_mk (h := hi))

end Asymptotics.FKMLJoint
