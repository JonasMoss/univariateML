module

public import Asymptotics.Families.FKMLTransitionTrial
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # A physical likelihood competitor from the separated optimizer

Issue #142. We retain the exact shape gain and fixed-shape likelihood.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {f : Free} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) {n : ℕ} {w : Ω} {p : Coordinates}

def fixedChart (t : ℝ) (n : ℕ) (p : Coordinates) : Chart :=
  ((p.1.1/criticalRate n,p.1.2/(n:ℝ)^t),c,t)

def OnSupport (t : ℝ) (n : ℕ) (w : Ω) (z : Chart) :=
  ∀ j < n, distance c t (s.obs j w) z ∈ Ioo 0 (spanUnits c t z)

private theorem finite_sum {z : Chart} (hs : OnSupport s t n w z) :
    likelihood s c t n w z = ↑(∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) z)) := by
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  refine Finset.sum_congr rfl fun j hj ↦ ite_eq_right ?_
  have h := hs j (Finset.mem_range.mp hj)
  rw [mem_Ioo,distance] at h
  unfold densityAt
  dsimp only
  rw [ite_eq_left h]
  exact (exp_pos _).ne'

include ht in
theorem supported_trial (hn : 1 < n) (hp : p ∈ feasible s (shapes t f) t n w)
    {z : Chart} (he : z.1 = (fixedChart t n p).1) : OnSupport s t n w z := by
  have ht0 : 0 < t := by linarith [ht.1]
  intro j hj
  have pos {a d x : ℝ} (ha : 0 < a) (hx : 0 < a*d+x) : 0 < d+x/a := by
    rw [← mul_pos_iff_of_pos_left ha,mul_add,mul_div_cancel₀ _ ha.ne']
    exact hx
  have hl := pos (FKMLDouble.rate_pos hn) (hp.1.1 j hj)
  have hr := hp.1.2 j hj
  rw [rate] at hr
  have hn0 : 0 < n := by omega
  have hr' := pos (by positivity : 0 < (n:ℝ)^t) hr
  let x := inside (s.obs j w)
  have hL : 0 < gap c t x + z.1.1 := by rw [he]; exact hl
  have hR : 0 < gap t c (1-x) + z.1.2 := by rw [he]; exact hr'
  have h := Gain.span_eq (by norm_num : 0 < c) ht0 x z.1.2 z.1.1
  unfold Gain.span at h
  refine ⟨hL,?_⟩
  change gap c t x + z.1.1 < 1 + c/t + z.1.1 + c/t*z.1.2
  linarith only [h,mul_pos (by positivity : 0 < c/t) hR]

theorem trial_likelihood (hn : 1 < n) (hp : p ∈ feasible s (shapes t f) t n w)
    (hz : Regular t (assemble ht hf (rates t n) p)) :
    let q := trial ht hf n p
    let z := toChart c t q
    OnSupport s t n w z ∧
      extendedTotal (leftGaps s c t) logE n w q =
        ↑((∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (fixedChart t n p))) +
          shapeGain s c t n w z) := by
  let q := trial ht hf n p
  let z := toChart c t q
  have ht0 : 0 < t := by linarith [ht.1]
  have he : z.1 = (fixedChart t n p).1 :=
    (congrArg Prod.fst (encode_decode ht0 hz)).trans (assemble_fst ht hf (by omega) p)
  have hs := supported_trial s ht hn hp he
  have hd {a b : ℝ} (ha : 0 < a) (hb : a < b) : a/b ∈ Ioo (0:ℝ) 1 :=
    ⟨div_pos ha (ha.trans hb),(div_lt_one (ha.trans hb)).mpr hb⟩
  have hl : q.2.1 ∈ Ioo (0:ℝ) 1 := hd hz.1 hz.bounds.1
  have hσ := hz.1
  have hr : q.2.2 ∈ Ioo (0:ℝ) 1 := hd (by positivity) hz.bounds.2
  have hm : z ∈ localSet c t := by
    have h := hs 0 (by omega)
    exact ⟨hl,hr,h.1.trans h.2⟩
  have hu : extendedTotal (leftGaps s c t) logE n w q = likelihood s c t n w z := by
    rw [← likelihood_fromChart s hm]
    unfold z
    rw [fromChart_toChart (by norm_num) ht0 hl.1 hr.1]
  have hx : shapePath c t z 0 = fixedChart t n p := by simp [shapePath,he,fixedChart]
  refine ⟨hs,?_⟩
  rw [hu,finite_sum s hs,shapeGain,show (toChart c t (trial ht hf n p)) = z from rfl,hx]
  congr 1
  ring

variable [IsProbabilityMeasure P]

/-- Every held maximizer dominates a finite physical likelihood with the
separated optimal endpoints and a root-n shape error within ε of the projection. -/
theorem candidate_bound {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let p := (project ht (shapes t f) (both s ht i.1 i.2)).1
      let q := trial ht hf i.1 p
      let z := toChart c t q
      let L := extendedTotal (leftGaps s c t) logE i.1 i.2
      q ∈ holds t f ∧ OnSupport s t i.1 i.2 z ∧ z.1 = (fixedChart t i.1 p).1 ∧
      ‖shapeShift c t i.1 q - p.2‖ < ε ∧
      ∀ Q, IsMaxOn L (holds t f) Q →
        ↑((∑ j ∈ Finset.range i.1, log (densityAt c t (s.obs j i.2) (fixedChart t i.1 p))) +
          shapeGain s c t i.1 i.2 z) ≤ L Q := by
  have hb := boundedInProbability_of_limit
    ((project_limit s ht (shapes t f)).continuous_comp continuous_fst)
  apply highProbability_of_bounded hb
  intro R _
  filter_upwards [highProbability_atTop P (trial_window ht hf R hε),
    highProbability_atTop P (eventually_gt_atTop 1),project_max s ht (shapes t f)]
    with i hw hn hm hR
  let p := (project ht (shapes t f) (both s ht i.1 i.2)).1
  obtain ⟨hz,hq,he,hs⟩ := hw p hm.1.2 hR
  obtain ⟨hu,hl⟩ := trial_likelihood s ht hf hn hm.1 hz
  exact ⟨hq,hu,he,hs,fun Q hQ ↦ hl.ge.trans (hQ hq)⟩

def physicalCoords (t : ℝ) (n : ℕ) (q : Chart) : Coordinates :=
  ((criticalRate n * (toChart c t q).1.1,(n:ℝ)^t * (toChart c t q).1.2),
    shapeShift c t n q)

def candidate (n : ℕ) (w : Ω) :=
  trial ht hf n (project ht (shapes t f) (both s ht n w)).1

/-- The physical candidate attains the joint parameter limit of the separated experiment. -/
theorem candidate_limit :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (candidate s ht hf n w)) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) := by
  have h := (project_limit s ht (shapes t f)).continuous_comp continuous_fst
  refine limit_of_sub_tendstoInMeasure h ?_ ?_
  · intro n
    have hm : Measurable (fun p : Coordinates ↦ physicalCoords t n (trial ht hf n p)) := by
      have ha : Continuous (assemble ht hf (rates t n)) := by unfold assemble correction; fun_prop
      have hd : Measurable (decode t) := by unfold decode width sigma loc; fun_prop
      have hu : Continuous (shapeShift c t n) := by unfold shapeShift vec; fun_prop
      have hx := (measurable_toChart c t).comp (hd.comp ha.measurable)
      exact ((measurable_const.mul hx.fst.fst).prodMk
        (measurable_const.mul hx.fst.snd)).prodMk (hu.measurable.comp (hd.comp ha.measurable))
    exact hm.comp_aemeasurable (h.forall_aemeasurable n)
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  suffices ∀ᶠ i in highProbability P,
      ‖physicalCoords t i.1 (candidate s ht hf i.1 i.2) -
        (project ht (shapes t f) (both s ht i.1 i.2)).1‖ < δ by
    simpa only [sub_zero,not_lt,Function.comp_apply] using highProbability_iff.mp this
  filter_upwards [candidate_bound s ht hf hd,highProbability_atTop P (eventually_gt_atTop 1)]
    with i hi hn
  let x := (project ht (shapes t f) (both s ht i.1 i.2)).1
  let q := candidate s ht hf i.1 i.2
  have he : (toChart c t q).1 = (fixedChart t i.1 x).1 := hi.2.2.1
  have hn0 : 0 < i.1 := by omega
  have hfirst : (physicalCoords t i.1 q).1 = x.1 := by
    simp only [physicalCoords,he,fixedChart,mul_div_cancel₀ _ (FKMLDouble.rate_pos hn).ne',
      mul_div_cancel₀ _ (by positivity : (i.1:ℝ)^t ≠ 0),Prod.mk.eta]
  change ‖physicalCoords t i.1 q - x‖ < δ
  rw [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,hfirst,sub_self,norm_zero,max_lt_iff]
  exact ⟨hd,hi.2.2.2.1⟩

end Asymptotics.FKMLTransition
