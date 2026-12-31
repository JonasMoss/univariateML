module

public import Asymptotics.Families.FKMLTransitionFit
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transfer from likelihood bounds to global FKML transition laws

Issue #142. Two one-sided bounds remain hypotheses. The upper bound
may spend half the loss of the separated criterion. No rate for the
maximizing selection is assumed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {f : Free} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) {Q : ℕ → Ω → Chart}

def baseline (t : ℝ) (n : ℕ) (w : Ω) :=
  ∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (truth c t))

def logGain (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (toChart c t q))) - baseline s t n w

def LowerBound : Prop :=
  ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
    let p := optimum s ht (shapes t f) i.1 i.2
    (↑(baseline s t i.1 i.2 + value s t i.1 i.2 p - ε) : EReal) ≤
      logTotal s t i.1 i.2 (trial ht hf i.1 p)

def UpperBound (Q : ℕ → Ω → Chart) : Prop :=
  ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
    let p := optimum s ht (shapes t f) i.1 i.2
    let q := Q i.1 i.2
    logGain s t i.1 i.2 q ≤
      (value s t i.1 i.2 p + value s t i.1 i.2 (coords ht hf i.1 q))/2 + ε

theorem compare (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hl : LowerBound s ht hf) (hu : UpperBound s ht hf Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let p := optimum s ht (shapes t f) i.1 i.2
      let q := Q i.1 i.2
      let x := coords ht hf i.1 q
      x ∈ feasible s (shapes t f) t i.1 i.2 ∧
      value s t i.1 i.2 p - value s t i.1 i.2 x < ε ∧
      |logGain s t i.1 i.2 q - (project ht (shapes t f) (both s ht i.1 i.2)).2| < ε := by
  have he' : 0 < ε/8 := by positivity
  filter_upwards [fit_event s ht hf hm h,candidate_bound s ht hf one_pos,
    project_max s ht (shapes t f),hl _ he',hu _ he'] with i hx hc hp ha hb
  let p := optimum s ht (shapes t f) i.1 i.2
  let q := Q i.1 i.2
  let x := coords ht hf i.1 q
  let L := value s t i.1 i.2
  have hmax : L x ≤ L p := hp.2.1 hx.1
  have hle := ha.trans (hx.2.2.2 hc.1)
  rw [hx.2.2.1,EReal.coe_le_coe_iff] at hle
  have hd : L p - ε/8 ≤ logGain s t i.1 i.2 q := by
    unfold logGain
    rw [le_sub_iff_add_le]
    exact (show L p - ε/8 + baseline s t i.1 i.2 =
      baseline s t i.1 i.2 + L p - ε/8 by ring).le.trans hle
  change logGain s t i.1 i.2 q ≤ (L p + L x)/2 + ε/8 at hb
  refine ⟨hx.1,show L p - L x < ε by linarith only [hd,hb,he],?_⟩
  rw [← hp.2.2,abs_lt]
  change -ε < logGain s t i.1 i.2 q - L p ∧ logGain s t i.1 i.2 q - L p < ε
  constructor <;> linarith only [hd,hb,he,hmax]

theorem tracking (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hl : LowerBound s ht hf) (hu : UpperBound s ht hf Q) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P,
      ‖physicalCoords t i.1 (Q i.1 i.2) - optimum s ht (shapes t f) i.1 i.2‖ < δ := by
  let A := fun n w ↦ ({coords ht hf n (Q n w)} : Set Coordinates)
  have hs := separation s ht (shapes t f) (A := A) (by
    intro ε he
    filter_upwards [compare s ht hf hm h hl hu he] with i hi p hp
    obtain rfl : p = coords ht hf i.1 (Q i.1 i.2) := hp
    exact ⟨hi.1,hi.2.1⟩) (half_pos hd)
  apply highProbability_of_bounded (boundedInProbability_of_limit
    ((project_limit s ht (shapes t f)).continuous_comp continuous_fst))
  intro R _
  filter_upwards [hs,fit_event s ht hf hm h,
    highProbability_atTop P (trial_window ht hf (δ/2+R) (half_pos hd))] with i hi hx hw hb
  let p := optimum s ht (shapes t f) i.1 i.2
  let q := Q i.1 i.2
  let x := coords ht hf i.1 q
  have hxp : ‖x-p‖ < δ/2 := hi x rfl
  have hR : ‖x‖ ≤ δ/2+R := (norm_le_norm_sub_add x p).trans (add_le_add hxp.le hb)
  have ht' : trial ht hf i.1 x = q := hx.2.1
  have hh := (hw x hx.1.2 hR).2.2.2
  rw [ht'] at hh
  have hy : ‖physicalCoords t i.1 q - x‖ < δ/2 := by
    rw [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
      show (physicalCoords t i.1 q).1 = x.1 from rfl,sub_self,norm_zero,max_lt_iff]
    exact ⟨half_pos hd,hh⟩
  have htri := dist_triangle (physicalCoords t i.1 q) x p
  simp only [dist_eq_norm] at htri
  exact htri.trans_lt
    ((add_lt_add hy hxp).trans_eq (add_halves δ))

theorem limit_of_bounds (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hl : LowerBound s ht hf) (hu : UpperBound s ht hf Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (Q n w)) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) := by
  refine limit_of_sub_tendstoInMeasure
    ((project_limit s ht (shapes t f)).continuous_comp continuous_fst) ?_ ?_
  · intro n
    have hx := (measurable_toChart c t).comp_aemeasurable (hm n)
    have hv : Continuous (shapeShift c t n) := by unfold shapeShift vec; fun_prop
    exact ((aemeasurable_const.mul hx.fst.fst).prodMk
      (aemeasurable_const.mul hx.fst.snd)).prodMk (hv.measurable.comp_aemeasurable (hm n))
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  simpa only [sub_zero,not_lt,Function.comp_apply,optimum] using
    highProbability_iff.mp (tracking s ht hf hm h hl hu hd)

end Asymptotics.FKMLTransition
