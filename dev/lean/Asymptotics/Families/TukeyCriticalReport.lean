module

public import Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyCriticalChart
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyCriticalWindow
import all Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyJointReport
import Asymptotics.Endpoint.GPDCritical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical Tukey distances, coefficients and likelihood gain

Return the two outward shifts, location and radius, shape and scale,
the faster scale minus shape contrast, and twice the log gain. All
lengths are expressed in units of the true support radius.

## Deviations

The reported radius is totalized by real division outside the chart.
The identities and convergence use positive fitted shape on the
eventual successful samples.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Critical

variable {k n : ℕ} {e : Fin k ↪ Fin 3} {q z : E}

abbrev Result := E × E × ℝ × ℝ

def pack (c d u v w gain : ℝ) : Result := ((d-c,d+c,c),(d,u,v),w,2*gain)

def statistic (e : Fin k ↪ Fin 3) (p : V) (n : ℕ) (w : V) (gain : ℝ) : Result :=
  pack (criticalRate n*((w 0-p 0)/radius p)) (criticalRate n*(radius w/radius p-1))
    ((if 1 ∈ range e then √(n : ℝ) else criticalRate n)*(w 2-p 2))
    (√(n : ℝ)*((w 1-p 1)/radius p)) (criticalRate n*(w 1/radius p-w 2)) gain

def assemble (e : Fin k ↪ Fin 3) (x : E) (t ratio gain : ℝ) : Result :=
  let d := (x.1+x.2.1)/2
  pack ((x.2.1-x.1)/2) d (if 1 ∈ range e then x.2.2 else -(t*d))
    (x.2.2+ratio*(t*d)) (t*d) gain

theorem assemble_cont (e : Fin k ↪ Fin 3) :
    Continuous (fun a : E × E ↦ assemble e a.1 a.2.1 a.2.2.1 a.2.2.2) := by
  by_cases h : 1 ∈ range e <;> simp only [assemble,pack,h,↓reduceIte] <;> fun_prop

theorem statistic_eq {p : V} (hp : 0 < p 1) (hs : p 2 = 1 / 2) (hn : 0 < n)
    (hr : 0 < criticalRate n) (ha : 0 < slope n z) (ht : 0 < (trial e n z).1)
    (gain : ℝ) :
    statistic e p n (report p (trial e n z)) gain =
      assemble e (shift e n z) (trial e n z).1 (√(n : ℝ)/criticalRate n) gain := by
  let a := slope n z
  let t := (trial e n z).1
  let w := report p (trial e n z)
  let d := ((shift e n z).1+(shift e n z).2.1)/2
  have hb : 0 < radius p := div_pos hp (by linarith)
  have he : a * (2*criticalRate n) = 2*criticalRate n-(z.1+z.2.1) := by
    unfold a slope
    field_simp
  have hd : criticalRate n*(1/a-1) = d := by
    change criticalRate n*(1/a-1) = (z.1/a+z.2.1/a)/2
    change 0 < a at ha
    field_simp
    linarith
  have hc : criticalRate n*((w 0-p 0)/radius p) = ((shift e n z).2.1-(shift e n z).1)/2 := by
    change criticalRate n*((p 0 + radius p * ((1-z.1/criticalRate n)/a-1)-p 0)/radius p) =
      (z.2.1/a-z.1/a)/2
    change 0 < a at ha
    field_simp
    linarith [congrArg (radius p * ·) he]
  have hd' : criticalRate n*(radius w/radius p-1) = d := by
    change criticalRate n*(radius p*(t/a)/t/radius p-1) = d
    change 0 < t at ht
    rw [← hd]
    field_simp
  have hw : w 1/radius p-t = t*(1/a-1) := by
    change radius p*(t/a)/radius p-t = _
    field_simp
  have hw' : criticalRate n*(w 1/radius p-w 2) = t*d := by
    change criticalRate n*(w 1/radius p-t) = _
    rw [hw,← hd]
    ring
  have hu : √(n : ℝ)*(t-p 2) = (shift e n z).2.2 := by
    by_cases h : 1 ∈ range e
    · simp only [hs,t,trial,shift,h,↓reduceIte]
      field_simp
      ring
    · simp only [hs,t,trial,shift,h,↓reduceIte,slope]
      ring
  have hv : √(n : ℝ)*((w 1-p 1)/radius p) = (shift e n z).2.2 +
      √(n : ℝ)/criticalRate n*(t*d) := by
    have h0 : p 1 / radius p = p 2 := by
      unfold radius
      field_simp
    rw [sub_div,h0,← hu,← hw']
    change _ = _ + _ * (criticalRate n*(w 1/radius p-t))
    field_simp
    ring
  have hl : (if 1 ∈ range e then √(n : ℝ) else criticalRate n)*(w 2-p 2) =
      if 1 ∈ range e then (shift e n z).2.2 else -(t*d) := by
    by_cases h : 1 ∈ range e
    · simpa only [h,↓reduceIte] using! hu
    · have hta : t = 1/2*a := by simp [t,a,trial,h]
      change (if 1 ∈ range e then √(n : ℝ) else criticalRate n)*(t-p 2) = _
      simp only [h,↓reduceIte,hta,hs,← hd]
      change 0 < a at ha
      field_simp
      ring
  change statistic e p n w gain = _
  unfold statistic
  rw [hc,hd',hl,hv,hw']
  rfl

def limit (e : Fin k ↪ Fin 3) (g : E) : Result :=
  assemble e (peak e g) (1/2) 0 (quad g (peak e g))

theorem limit_cont (e : Fin k ↪ Fin 3) : Continuous (limit e) := by
  have h := peak_cont e
  apply (assemble_cont e).comp (f := fun g ↦ (peak e g,1/2,0,quad g (peak e g)))
  unfold quad
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {r : ℝ} (hp : 0 < p 1) (hs : p 2 = 1 / 2) (s : IIDSample P (law p))
  (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))

def estimates (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) : Result :=
  statistic e p n (slice e p (m.estimate n ω)) (Seam.reportedGain e s m n ω)

private theorem statistic_measurable (e : Fin k ↪ Fin 3) (p : V) (n : ℕ) :
    Measurable (fun x : V × ℝ ↦ statistic e p n x.1 x.2) := by
    have h (i : Fin 3) : Measurable (fun x : V × ℝ ↦ x.1 i) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).measurable.comp measurable_fst
    have hd := (((h 1).div (h 2)).div_const (radius p) |>.sub_const 1).const_mul (criticalRate n)
    have hl := (((h 0).sub_const (p 0)).div_const (radius p)).const_mul (criticalRate n)
    have hu := ((h 2).sub_const (p 2)).const_mul
      (if 1 ∈ range e then √(n : ℝ) else criticalRate n)
    have hv := (((h 1).sub_const (p 1)).div_const (radius p)).const_mul (√(n : ℝ))
    have hw := (((h 1).div_const (radius p)).sub (h 2)).const_mul (criticalRate n)
    have hy : Measurable (fun x : V × ℝ ↦ 2*x.2) := measurable_snd.const_mul 2
    unfold statistic pack
    exact ((hd.sub hl).prodMk ((hd.add hl).prodMk hl)).prodMk
      ((hd.prodMk (hu.prodMk hv)).prodMk (hw.prodMk hy))

theorem estimates_measurable (e : Fin k ↪ Fin 3) (hw : p ∈ wideDomain) (n : ℕ) :
    AEMeasurable (estimates s m e n) P := by
  have hc : Continuous (slice e p) :=
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).continuous
  have hm := hc.measurable.comp (m.measurable_estimate n)
  have hg := Seam.reportedGain_measurable e s m hw n
  let y : Ω → V × ℝ := fun ω ↦ (slice e p (m.estimate n ω),Seam.reportedGain e s m n ω)
  have hy : AEMeasurable y P := hm.aemeasurable.prodMk hg
  change AEMeasurable ((fun x : V × ℝ ↦ statistic e p n x.1 x.2) ∘ y) P
  exact (statistic_measurable e p n).comp_aemeasurable hy

theorem estimates_limit (he : 2 ∈ range e) (hr : 0 < r) {K N : ℕ → ℕ} {ω : ℕ → Ω} {g : E}
    (hK : Tendsto K atTop atTop) (hN : Tendsto N atTop atTop)
    (hg : ∀ j, Success hp hs s m e r (K j) (N j) (ω j))
    (hsco : Tendsto (fun j ↦ score (standard hp hs s) (N j) (ω j)) atTop (𝓝 g)) :
    Tendsto (fun j ↦ estimates s m e (N j) (ω j)) atTop (𝓝 (limit e g)) := by
  obtain ⟨ha,hv,hq⟩ := fit_limit hp hs s m he hr hK hN hg hsco
  have hx := shift_limit hN ha (peak_mem e g)
  have ht := (trial_limit e hN ha).fst_nhds
  have hy := hx.prodMk_nhds (ht.prodMk_nhds ((GPDJoint.critical_sqrt_ratio.comp hN).prodMk_nhds hv))
  refine (((assemble_cont e).tendsto _).comp hy).congr' ?_
  filter_upwards [hq,hN.eventually (eventually_gt_atTop 0),
    (criticalRate_atTop.comp hN).eventually (eventually_gt_atTop 0),
    (slope_limit hN ha).eventually (lt_mem_nhds zero_lt_one),
    ht.eventually (lt_mem_nhds (show 0 < (truth (1/2)).1 by norm_num [truth]))]
      with j hj hn hR ha' ht'
  exact (statistic_eq hp hs hn hR ha' ht' _).symm.trans
    (congrArg (fun w ↦ statistic e p (N j) w (Seam.reportedGain e s m (N j) (ω j))) hj)

end Asymptotics.TukeyLambdaRegular.Joint.Critical
