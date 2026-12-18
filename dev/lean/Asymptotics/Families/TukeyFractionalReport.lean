module

public import Asymptotics.Families.TukeyFractionalFit
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyGainMeasurable
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeySubuniformEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional global fits in the original parameterization

Use the same reporting map as at the critical exponent. The physical
endpoint shifts differ from the affine coordinates by the reciprocal
slope and the regular scale correction vanishes.

## Deviations

The endpoint rate is n to the power of the fixed true shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

open Critical (pack assemble Result assemble_cont)

variable {z : E}

def shift (e : Fin k ↪ Fin 3) (l : ℝ) (n : ℕ) (z : E) : E :=
  (z.1 / slope l n z,z.2.1 / slope l n z,if 1 ∈ range e then z.2.2 else
    -(√(n : ℝ) / rate l n) * l * ((z.1 + z.2.1) / 2))

theorem shift_limit (hl : 1 / 2 < l) {N : ℕ → ℕ} {Z : ℕ → E}
    (hN : Tendsto N atTop atTop) (hZ : Tendsto Z atTop (𝓝 z))
    (hz : z ∈ plane e) : Tendsto (fun j ↦ shift e l (N j) (Z j)) atTop (𝓝 z) := by
  have ha := slope_limit (by linarith : 0 < l) hN hZ
  refine Tendsto.prodMk_nhds ?_ (Tendsto.prodMk_nhds ?_ ?_)
  · simpa [shift] using! hZ.fst_nhds.div ha one_ne_zero
  · simpa [shift] using! hZ.snd_nhds.fst_nhds.div ha one_ne_zero
  · by_cases h : 1 ∈ range e
    · simpa [shift,h] using hZ.snd_nhds.snd_nhds
    · simpa [shift,h,hz.2.1 h,Function.comp_def] using
        (((sqrt_ratio hl).comp hN).neg.mul_const l).mul
          ((hZ.fst_nhds.add hZ.snd_nhds.fst_nhds).div_const 2)

def statistic (e : Fin k ↪ Fin 3) (p : V) (n : ℕ) (w : V) (gain : ℝ) : Result :=
  pack (rate (p 2) n*((w 0-p 0)/radius p)) (rate (p 2) n*(radius w/radius p-1))
    ((if 1 ∈ range e then √(n : ℝ) else rate (p 2) n)*(w 2-p 2))
    (√(n : ℝ)*((w 1-p 1)/radius p)) (rate (p 2) n*(w 1/radius p-w 2)) gain

theorem statistic_eq {p : V} (hp : 0 < p 1) (hs : 0 < p 2) (hn : 0 < n)
    (hr : 0 < rate (p 2) n) (ha : 0 < slope (p 2) n z) (ht : 0 < (chart e (p 2) n z).1)
    (gain : ℝ) :
    statistic e p n (report p (chart e (p 2) n z)) gain =
      assemble e (shift e (p 2) n z) (chart e (p 2) n z).1 (√(n : ℝ)/rate (p 2) n) gain := by
  let a := slope (p 2) n z
  let t := (chart e (p 2) n z).1
  let w := report p (chart e (p 2) n z)
  let d := ((shift e (p 2) n z).1+(shift e (p 2) n z).2.1)/2
  have hb : 0 < radius p := div_pos hp (by linarith)
  have he : a * (2*rate (p 2) n) = 2*rate (p 2) n-(z.1+z.2.1) := by
    unfold a slope
    field_simp
  have hd : rate (p 2) n*(1/a-1) = d := by
    change rate (p 2) n*(1/a-1) = (z.1/a+z.2.1/a)/2
    change 0 < a at ha
    field_simp
    linarith
  have hc : rate (p 2) n*((w 0-p 0)/radius p) =
      ((shift e (p 2) n z).2.1-(shift e (p 2) n z).1)/2 := by
    change rate (p 2) n*((p 0 + radius p * ((1-z.1/rate (p 2) n)/a-1)-p 0)/radius p) =
      (z.2.1/a-z.1/a)/2
    change 0 < a at ha
    field_simp
    linarith [congrArg (radius p * ·) he]
  have hd' : rate (p 2) n*(radius w/radius p-1) = d := by
    change rate (p 2) n*(radius p*(t/a)/t/radius p-1) = d
    change 0 < t at ht
    rw [← hd]
    field_simp
  have hw : w 1/radius p-t = t*(1/a-1) := by
    change radius p*(t/a)/radius p-t = _
    field_simp
  have hw' : rate (p 2) n*(w 1/radius p-w 2) = t*d := by
    change rate (p 2) n*(w 1/radius p-t) = _
    rw [hw,← hd]
    ring
  have hu : √(n : ℝ)*(t-p 2) = (shift e (p 2) n z).2.2 := by
    by_cases h : 1 ∈ range e
    · simp only [t,chart,shift,h,↓reduceIte]
      field_simp
      ring
    · simp only [t,chart,shift,h,↓reduceIte,slope]
      ring
  have hv : √(n : ℝ)*((w 1-p 1)/radius p) = (shift e (p 2) n z).2.2 +
      √(n : ℝ)/rate (p 2) n*(t*d) := by
    have h0 : p 1 / radius p = p 2 := by
      unfold radius
      field_simp
    rw [sub_div,h0,← hu,← hw']
    change _ = _ + _ * (rate (p 2) n*(w 1/radius p-t))
    field_simp
    ring
  have hl : (if 1 ∈ range e then √(n : ℝ) else rate (p 2) n)*(w 2-p 2) =
      if 1 ∈ range e then (shift e (p 2) n z).2.2 else -(t*d) := by
    by_cases h : 1 ∈ range e
    · simpa only [h,↓reduceIte] using! hu
    · have hta : t = p 2*a := by simp [t,a,chart,h]
      change (if 1 ∈ range e then √(n : ℝ) else rate (p 2) n)*(t-p 2) = _
      simp only [h,↓reduceIte,hta,← hd]
      change 0 < a at ha
      field_simp
      ring
  change statistic e p n w gain = _
  unfold statistic
  rw [hc,hd',hl,hv,hw']
  rfl

def limit (e : Fin k ↪ Fin 3) (h0 : 0 < l) : Space → Result :=
  (fun a : E × E ↦ assemble e a.1 a.2.1 a.2.2.1 a.2.2.2) ∘
    (fun w ↦ (peak e h0 w,l,(0:ℝ),value h0 w (peak e h0 w)))

theorem limit_measurable (e : Fin k ↪ Fin 3) (hl : 1 / 2 < l) (h1 : l < 1) :
    let h0 : 0 < l := by linarith
    AEMeasurable (limit e h0) (experiment h0) := by
  intro h0
  unfold limit
  apply (assemble_cont e).measurable.comp_aemeasurable
  apply AEMeasurable.prodMk (peak_measurable e h0).aemeasurable
  apply AEMeasurable.prodMk aemeasurable_const
  exact aemeasurable_const.prodMk (height_measurable e hl h1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {r : ℝ}
  (hp : 0 < p 1) (h0 : 0 < p 2) (h1 : p 2 < 1) (s : IIDSample P (law p))
  (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))

def estimates (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) : Result :=
  statistic e p n (slice e p (m.estimate n ω)) (Seam.reportedGain e s m n ω)

private theorem statistic_measurable (e : Fin k ↪ Fin 3) (p : V) (n : ℕ) :
    Measurable (fun x : V × ℝ ↦ statistic e p n x.1 x.2) := by
    have h (i : Fin 3) : Measurable (fun x : V × ℝ ↦ x.1 i) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).measurable.comp measurable_fst
    have hd := (((h 1).div (h 2)).div_const (radius p) |>.sub_const 1).const_mul (rate (p 2) n)
    have hl := (((h 0).sub_const (p 0)).div_const (radius p)).const_mul (rate (p 2) n)
    have hu := ((h 2).sub_const (p 2)).const_mul
      (if 1 ∈ range e then √(n : ℝ) else rate (p 2) n)
    have hv := (((h 1).sub_const (p 1)).div_const (radius p)).const_mul (√(n : ℝ))
    have hw := (((h 1).div_const (radius p)).sub (h 2)).const_mul (rate (p 2) n)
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


include hp h0 h1 in
theorem estimates_limit (hl : 1 / 2 < p 2) (he : 1 ∈ range e ∨ 2 ∈ range e) (hr : 0 < r)
    {t : ℕ → plane e} (ht : RandomDomain.Surrounds t) {w : Space}
    (hb : Peak (support e (p 2) w) (fun x ↦ value h0 w x.val)
      ⟨peak e h0 w, peak_mem e h0 w⟩)
    {N : ℕ → ℕ} {ω : ℕ → Ω} (hN : Tendsto N atTop atTop)
    (hg : ∀ j, Success s m e r (N j) (ω j))
    (hv : ∀ i, Tendsto (fun j ↦ test (normalized hp h0 h1 s) e (N j) (ω j) (t i))
      atTop (𝓝 (target h0 e w (t i)))) :
    Tendsto (fun j ↦ estimates s m e (N j) (ω j)) atTop (𝓝 (limit e h0 w)) := by
  have H := fit_limit hp h0 h1 s m he hr ht hb hN hg hv
  have ha := H.fst_nhds
  have hx := shift_limit hl hN ha (peak_mem e h0 w)
  have ht' := (chart_limit e h0 hN ha).fst_nhds
  have hy := hx.prodMk_nhds (ht'.prodMk_nhds (((sqrt_ratio hl).comp hN).prodMk_nhds H.snd_nhds))
  refine (((assemble_cont e).tendsto _).comp hy).congr' ?_
  filter_upwards [(slope_limit h0 hN ha).eventually (lt_mem_nhds zero_lt_one),
    ht'.eventually (lt_mem_nhds (show 0 < (truth (p 2)).1 from h0))] with j hj htj
  have hn := (hg j).pos
  have heq := ((hg j).select.inside _ (hg j).global).1
  rw [← fit_eq h0 s m (hg j)] at heq
  exact (statistic_eq (e := e) hp h0 hn (rate_pos h0 hn) hj htj _).symm.trans
    (congrArg (fun y ↦ statistic e p (N j) y (Seam.reportedGain e s m (N j) (ω j))) heq)

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
