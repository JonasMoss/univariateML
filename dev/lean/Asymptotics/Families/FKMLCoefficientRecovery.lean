module

public import Asymptotics.Families.FKMLUnits
public import Asymptotics.Families.FKMLGlobalBridge
public import Asymptotics.Basic.Limit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Recovering original FKML coefficients from two endpoint displacements

Issue #142. Keep both fast displacements in the joint law. Solve two
linear equations for the errors of location and scale. Their right sides
use the fitted ratios of scale to shape, so the equations are exact.
The ratios converge to constants by consistency.

## Deviations
Both true shapes must be positive. The theorem permits different endpoint
rates and uses a common rate for the coefficient vector.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLUnits

/-- Canonical gap units are σ/a on the left and σ/b on the right. -/
def coordinates (a b : ℝ) (r : ℝ × ℝ) (w : ℝ) (q : Chart) : Chart :=
  let z := (toChart a b q).1
  ((r.1*z.1,r.2*z.2),w*(q.2.1-a),w*(q.2.2-b))

def coefficients (w : ℝ) (p q : Chart) := errors ((w,w),w,w) p q

def auxiliary (r : ℝ × ℝ) (w : ℝ) (q : Chart) : Chart :=
  ((w/r.1,w/r.2),q.1.2/q.2.1,q.1.2/q.2.2)

/-- If `u = Δσ - a Δμ` and `v = Δσ + b Δμ`, invert that system. -/
def recover (a b : ℝ) (z x : Chart) : Chart :=
  let u := a*x.1.1*z.1.1 + x.2.1*z.2.1
  let v := a*x.1.2*z.1.2 + x.2.2*z.2.2
  (((v-u)/(a+b),(b*u+a*v)/(a+b)),z.2)

variable {a b : ℝ} {r : ℝ × ℝ} {q : Chart}

theorem recover_eq (ha : 0 < a) (hb : 0 < b) (hr : r.1 ≠ 0) (hs : r.2 ≠ 0)
    (hq : q.2.1 ≠ 0) (hq' : q.2.2 ≠ 0) (w : ℝ) :
    recover a b (coordinates a b r w q) (auxiliary r w q) =
      coefficients w (trueParam a b) q := by
  have hu : a*(w/r.1)*(r.1*(toChart a b q).1.1) + q.1.2/q.2.1*(w*(q.2.1-a)) =
      w*(q.1.2-a) - a*(w*(q.1.1-1)) := by
    simp only [toChart]
    field_simp
    ring
  have hv : a*(w/r.2)*(r.2*(toChart a b q).1.2) + q.1.2/q.2.2*(w*(q.2.2-b)) =
      w*(q.1.2-a) + b*(w*(q.1.1-1)) := by
    simp only [toChart]
    field_simp
    ring
  simp only [recover,coordinates,auxiliary,hu,hv,coefficients,errors,trueParam,
    Prod.mk.injEq,and_true]
  constructor <;> field_simp <;> ring

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure Ω'} [IsProbabilityMeasure μ]
    {Q : ℕ → Ω → Chart} {Y : Ω' → Chart} {R : ℕ → ℝ × ℝ} {W : ℕ → ℝ}

/-- Keep the endpoint coordinates jointly with all four coefficient errors.
For a root-n block next to two faster endpoints, `l = (0,0)`. -/
theorem recover_limit (ha : 0 < a) (hb : 0 < b)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ Q n w) atTop (𝓝 (trueParam a b)))
    (hr : ∀ᶠ n in atTop, (R n).1 ≠ 0 ∧ (R n).2 ≠ 0)
    {l : ℝ × ℝ} (hl : Tendsto (fun n ↦ (W n / (R n).1, W n / (R n).2)) atTop (𝓝 l))
    (h : TendstoInDistribution (fun n w ↦ coordinates a b (R n) (W n) (Q n w))
      atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ ((coordinates a b (R n) (W n) (Q n w)).1,
      coefficients (W n) (trueParam a b) (Q n w))) atTop
      (fun z ↦ ((Y z).1,recover a b (Y z) (l,a/a,a/b))) (fun _ ↦ P) μ := by
  have hm' (n : ℕ) : AEMeasurable (fun w ↦ auxiliary (R n) (W n) (Q n w)) P := by
    have := hm n
    unfold auxiliary
    fun_prop
  have haux : TendstoInMeasure P (fun n w ↦ auxiliary (R n) (W n) (Q n w)) atTop
      (fun _ ↦ (l,a/a,a/b)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm' n).aestronglyMeasurable)
    filter_upwards [hc] with w hw
    have hs := hw.fst_nhds.snd_nhds
    exact hl.prodMk_nhds ((hs.div hw.snd_nhds.fst_nhds ha.ne').prodMk_nhds
      (hs.div hw.snd_nhds.snd_nhds hb.ne'))
  have hg : Continuous (fun z : Chart × Chart ↦ (z.1.1,recover a b z.1 z.2)) := by
    unfold recover
    fun_prop
  have H := h.continuous_comp_prodMk_of_tendstoInMeasure_const hg haux hm'
  have hm'' (n : ℕ) : AEMeasurable (fun w ↦ ((coordinates a b (R n) (W n) (Q n w)).1,
      coefficients (W n) (trueParam a b) (Q n w))) P := by
    have hme : Continuous (coefficients (W n) (trueParam a b)) := by
      unfold coefficients errors
      fun_prop
    exact (h.forall_aemeasurable n).fst.prodMk (hme.measurable.comp_aemeasurable (hm n))
  refine limit_of_sub_tendstoInMeasure H hm'' ?_
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hm'' n).sub (H.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hr,hw.snd_nhds.fst_nhds.eventually (Ioi_mem_nhds ha),
    hw.snd_nhds.snd_nhds.eventually (Ioi_mem_nhds hb)] with n hn h₁ h₂
  simp only [recover_eq (q := Q n w) ha hb hn.1 hn.2 (ne_of_gt h₁) (ne_of_gt h₂),sub_self]

end Asymptotics.FKMLUnits
