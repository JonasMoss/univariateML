module

public import Asymptotics.Families.FKMLCoefficientRecovery
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two free coefficients in the CC and CF experiments

Issue #142. When the Gaussian block vanishes, invert the two endpoint
equations on the free coordinates. For CF the fractional displacement
alone determines location or scale when the critical shape is the only
other free coefficient. Retain that faster rate.

## Deviations
Here the left shape is critical. Reflection is applied after inversion.
Each pair also covers its singleton submodels.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLUnits

local notation "c" => (1/2 : ℝ)

inductive Pair where
  | locScale | locLeft | locRight | scaleLeft | scaleRight | shapes

namespace Pair

def holds (t : ℝ) (q : Chart) : Pair → Prop
  | locScale => q.2.1 = c ∧ q.2.2 = t
  | locLeft => q.1.2 = c ∧ q.2.2 = t
  | locRight => q.1.2 = c ∧ q.2.1 = c
  | scaleLeft => q.1.1 = 1 ∧ q.2.2 = t
  | scaleRight => q.1.1 = 1 ∧ q.2.1 = c
  | shapes => q.1.1 = 1 ∧ q.1.2 = c

/-- Rates for location, scale, left shape and right shape, before reflection. -/
def rates (r : ℝ × ℝ) : Pair → Chart
  | locLeft => ((r.2,r.1),r.1,r.1)
  | scaleLeft => ((r.1,r.2),r.1,r.1)
  | shapes => ((r.1,r.1),r.1,r.2)
  | _ => ((r.1,r.1),r.1,r.1)

/-- `v` consists of the rate ratio and the two fitted shape-to-scale ratios. -/
def solve (t : ℝ) (z : ℝ × ℝ) (v : ℝ × ℝ × ℝ) (k : Pair) : Chart :=
  let x := c*z.1
  let y := c*z.2
  let e := v.1
  let A := v.2.1
  let B := v.2.2
  match k with
  | locScale => (((e*y-x)/(c+t),(t*x+c*e*y)/(c+t)),0,0)
  | locLeft => ((y/t,0),-A*(x+c*e*y/t),0)
  | locRight => ((-x/c,0),0,-B*(t*x/c+e*y))
  | scaleLeft => ((0,y),A*(e*y-x),0)
  | scaleRight => ((0,x),0,B*(x-e*y))
  | shapes => ((0,0),-A*x,-B*y)

def factors (r : ℝ × ℝ) (q : Chart) := (r.1/r.2,q.2.1/q.1.2,q.2.2/q.1.2)

variable {t : ℝ} {q : Chart} {r : ℝ × ℝ} (k : Pair)

theorem solve_eq (ht : 0 < t) (hr : r.2 ≠ 0) (hs : q.1.2 ≠ 0)
    (ha : q.2.1 ≠ 0) (hb : q.2.2 ≠ 0) (hk : k.holds t q) :
    k.solve t (coordinates c t r 0 q).1 (factors r q) =
      errors (k.rates r) (trueParam c t) q := by
  cases k <;> simp only [holds] at hk <;>
    simp only [solve,coordinates,toChart,errors,rates,factors,trueParam,hk.1,hk.2,
      Prod.mk.injEq,sub_self,mul_zero,and_true,true_and] <;>
    repeat' apply And.intro
  all_goals first | (field_simp; ring) | ring

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure Ω'} [IsProbabilityMeasure μ]
    {Q : ℕ → Ω → Chart} {Y : Ω' → ℝ × ℝ} {R : ℕ → ℝ × ℝ} {l : ℝ}

theorem solve_limit (ht : 0 < t)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ Q n w) atTop (𝓝 (trueParam c t)))
    (hk : ∀ᵐ w ∂P, ∀ᶠ n in atTop, k.holds t (Q n w))
    (hr : ∀ᶠ n in atTop, (R n).2 ≠ 0)
    (hl : Tendsto (fun n ↦ (R n).1 / (R n).2) atTop (𝓝 l))
    (h : TendstoInDistribution (fun n w ↦ (coordinates c t (R n) 0 (Q n w)).1)
      atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ ((coordinates c t (R n) 0 (Q n w)).1,
      errors (k.rates (R n)) (trueParam c t) (Q n w))) atTop
      (fun z ↦ (Y z,k.solve t (Y z) (l,c/c,t/c))) (fun _ ↦ P) μ := by
  have hc' : 0 < c := by norm_num
  have hm' (n : ℕ) : AEMeasurable (fun w ↦ factors (R n) (Q n w)) P := by
    have := hm n
    unfold factors
    fun_prop
  have hv : TendstoInMeasure P (fun n w ↦ factors (R n) (Q n w)) atTop
      (fun _ ↦ (l,c/c,t/c)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm' n).aestronglyMeasurable)
    filter_upwards [hc] with w hw
    have hs := hw.fst_nhds.snd_nhds
    exact hl.prodMk_nhds ((hw.snd_nhds.fst_nhds.div hs hc'.ne').prodMk_nhds
      (hw.snd_nhds.snd_nhds.div hs hc'.ne'))
  have hg : Continuous (fun z : (ℝ × ℝ) × ℝ × ℝ × ℝ ↦ (z.1,k.solve t z.1 z.2)) := by
    cases k <;> unfold solve <;> fun_prop
  have H := h.continuous_comp_prodMk_of_tendstoInMeasure_const hg hv hm'
  have hm'' (n : ℕ) : AEMeasurable (fun w ↦ ((coordinates c t (R n) 0 (Q n w)).1,
      errors (k.rates (R n)) (trueParam c t) (Q n w))) P := by
    have he : Continuous (errors (k.rates (R n)) (trueParam c t)) := by unfold errors; fun_prop
    exact (h.forall_aemeasurable n).prodMk (he.measurable.comp_aemeasurable (hm n))
  refine limit_of_sub_tendstoInMeasure H hm'' ?_
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hm'' n).sub (H.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc,hk] with w hw hw'
  apply tendsto_const_nhds.congr'
  filter_upwards [hr,hw',hw.fst_nhds.snd_nhds.eventually (Ioi_mem_nhds hc'),
    hw.snd_nhds.fst_nhds.eventually (Ioi_mem_nhds hc'),
    hw.snd_nhds.snd_nhds.eventually (Ioi_mem_nhds ht)] with n hn hq hs ha hb
  simp only [k.solve_eq (q := Q n w) ht hn (ne_of_gt hs) (ne_of_gt ha) (ne_of_gt hb) hq,sub_self]

end Pair
end Asymptotics.FKMLUnits
