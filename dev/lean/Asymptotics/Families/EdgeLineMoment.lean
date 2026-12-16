module

public import Asymptotics.Families.EdgeLineFit
public import Asymptotics.Families.EdgeSDRoot
public import Asymptotics.Families.EdgeSD
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # One held moment with free shape

Widths and join are measured in units of the true broad width. Holding
the mean fixes a linear combination of the join and the difference of
the widths. Holding the SD fixes a quadratic form in both widths. Dividing
each width by the ratio of the true and fitted half-law SDs reduces the
latter equation to the fixed-shape quadratic.

## Deviations

The charts apply locally around the half law. The SD restriction retains
every positive root away from this neighborhood. It requires the fitted
shape to lie above the threshold for finite variance.
-/

@[expose] public section

open Real MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

noncomputable def powerHalf (u : ℝ) := halfLaw (power (powerScale u) u) (powerScale u)
noncomputable def studentHalf (u : ℝ) := halfLaw (student (studentScale u) u) (studentScale u)

noncomputable def halfMean (μ : ℝ → Measure ℝ) (u : ℝ) := ∫ x, x ∂μ u
noncomputable def halfSecond (μ : ℝ → Measure ℝ) (u : ℝ) := ∫ x, x ^ 2 ∂μ u
noncomputable def halfVar (μ : ℝ → Measure ℝ) (u : ℝ) := halfSecond μ u - halfMean μ u ^ 2

def lineMean (μ : ℝ → Measure ℝ) (v d a : ℝ) (z : JointParam) : Prop :=
  d + halfMean μ (z 1) * (exp (z 0) - a) = halfMean μ v

def lineSD (μ : ℝ → Measure ℝ) (m v _d a : ℝ) (z : JointParam) : Prop :=
  m < z 1 ∧ halfVar μ (z 1) * (exp (z 0) - a) ^ 2 +
    halfSecond μ (z 1) * a * exp (z 0) = halfVar μ v

noncomputable def meanWidth (μ : ℝ → Measure ℝ) (v : ℝ) (p : LinePoint) :=
  p.1.2 + (halfMean μ v - p.1.1) / halfMean μ p.2

noncomputable def meanGraph (μ : ℝ → Measure ℝ) (v : ℝ) (p : LinePoint) :=
  log (meanWidth μ v p)

noncomputable def sdAdjust (μ : ℝ → Measure ℝ) (v u : ℝ) :=
  sqrt (halfVar μ v / halfVar μ u)

noncomputable def sdWidth (μ : ℝ → Measure ℝ) (v : ℝ) (p : LinePoint) :=
  let t := sdAdjust μ v p.2
  t * sdRoot (sdRatio (μ p.2)) (p.1.2 / t)

noncomputable def sdGraph (μ : ℝ → Measure ℝ) (v : ℝ) (p : LinePoint) :=
  log (sdWidth μ v p)

variable {μ : ℝ → Measure ℝ} {m v : ℝ}

private theorem lineChart_of_width {S : ℝ → ℝ → JointParam → Prop} {F : LinePoint → ℝ}
    (h₀ : F ((0, 0), v) = 1) (hc : ContDiffAt ℝ 2 F ((0, 0), v))
    (h : ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint v).truth),
      0 ≤ p.1.2 → (S p.1.1 p.1.2 p.2 ↔ exp (p.2 0) = F (p.1, p.2 1))) :
    LineChart v S (fun p ↦ log (F p)) := by
  refine ⟨by simp [h₀], hc.log (by rw [h₀]; exact one_ne_zero), ?_⟩
  have ht : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ (p.1, p.2 1))
      (𝓝 ((0, 0), (jointPoint v).truth)) (𝓝 ((0, 0), v)) :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ (p.1, p.2 1)) by fun_prop).continuousAt
  filter_upwards [h, (hc.continuousAt.tendsto.comp ht).eventually
    (lt_mem_nhds (show 0 < F ((0, 0), v) by rw [h₀]; exact one_pos))] with p hp hh
  intro ha
  rw [hp ha]
  constructor
  · intro he
    rw [← he, log_exp]
  · intro he
    rw [he, exp_log (show 0 < F (p.1, p.2 1) from hh)]

theorem mean_line_chart (hp : 0 < halfMean μ v) (hc : ContDiffAt ℝ 2 (halfMean μ) v) :
    LineChart v (lineMean μ v) (meanGraph μ v) := by
  apply lineChart_of_width (F := meanWidth μ v)
  · simp [meanWidth, hp.ne']
  · have hs := hc.comp ((0, 0), v) (f := Prod.snd (α := ℝ × ℝ)) (by fun_prop)
    exact ContDiffAt.add (by fun_prop) (ContDiffAt.div (by fun_prop) hs hp.ne')
  have ht : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ p.2 1)
      (𝓝 ((0, 0), (jointPoint v).truth)) (𝓝 v) :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ p.2 1) by fun_prop).continuousAt
  filter_upwards [(hc.continuousAt.tendsto.comp ht).eventually (lt_mem_nhds hp)] with p hu
  intro _
  have hh : 0 < halfMean μ (p.2 1) := hu
  unfold lineMean meanWidth
  rw [add_comm p.1.2, ← sub_eq_iff_eq_add, eq_div_iff hh.ne']
  constructor <;> intro he <;> linarith only [he]

private theorem sd_adjust_iff {g J t a b : ℝ} (hg : 0 < g)
    (ha : 0 ≤ a) (hat : a < t) (hb : 0 < b) :
    g * (b - a) ^ 2 + J * a * b = g * t ^ 2 ↔
      b = t * sdRoot (J / g - 2) (a / t) := by
  have ht := ha.trans_lt hat
  have ha' : a / t < 1 := (div_lt_one ht).mpr hat
  rw [mul_comm t, ← div_eq_iff ht.ne', ← sdRoot_local (div_nonneg ha ht.le) ha'
    (div_pos hb ht)]
  change _ ↔ SDQuad (J / g - 2) (a / t) (b / t)
  rw [sdQuad_iff hg, ← sub_div]
  field_simp

theorem sd_line_chart (hv : m < v) (hp : 0 < halfVar μ v)
    (hc : ContDiffAt ℝ 2 (halfVar μ) v) (hj : ContDiffAt ℝ 2 (halfSecond μ) v) :
    LineChart v (lineSD μ m v) (sdGraph μ v) := by
  have ht₀ : sdAdjust μ v v = 1 := by simp [sdAdjust, hp.ne']
  have ht : ContDiffAt ℝ 2 (sdAdjust μ v) v :=
    (contDiffAt_const.div hc hp.ne').sqrt (by simp [hp.ne'])
  apply lineChart_of_width (F := sdWidth μ v)
  · simp [sdWidth, ht₀]
  · have hq : ContDiffAt ℝ 2 (fun u ↦ sdRatio (μ u)) v :=
      (hj.div hc hp.ne').sub contDiffAt_const
    have hq' : ContDiffAt ℝ 2 (fun p : LinePoint ↦ sdRatio (μ p.2)) ((0, 0), v) :=
      hq.comp ((0, 0), v) (f := Prod.snd (α := ℝ × ℝ)) (by fun_prop)
    have ht' : ContDiffAt ℝ 2 (fun p : LinePoint ↦ sdAdjust μ v p.2) ((0, 0), v) :=
      ht.comp ((0, 0), v) (f := Prod.snd (α := ℝ × ℝ)) (by fun_prop)
    have ha : ContDiffAt ℝ 2 (fun p : LinePoint ↦ p.1.2 / sdAdjust μ v p.2) ((0, 0), v) :=
      ContDiffAt.div (by fun_prop) ht' (by simp [ht₀])
    unfold sdWidth sdRoot
    have h := hq'.div_const 2
    exact ht'.mul (((contDiffAt_const.add (((h.pow 2).sub contDiffAt_const).mul
      (ha.pow 2))).sqrt (by simp)).sub (h.mul ha))
  have hu : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ p.2 1)
      (𝓝 ((0, 0), (jointPoint v).truth)) (𝓝 v) :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ p.2 1) by fun_prop).continuousAt
  have ha : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ p.1.2)
      (𝓝 ((0, 0), (jointPoint v).truth)) (𝓝 0) := continuous_fst.snd.continuousAt
  filter_upwards [hu.eventually (lt_mem_nhds hv),
    (hc.continuousAt.tendsto.comp hu).eventually (lt_mem_nhds hp),
    ha.eventually_lt (ht.continuousAt.tendsto.comp hu) (by rw [ht₀]; exact one_pos)]
    with p hshape hvar hat
  intro hn
  have hg : 0 < halfVar μ (p.2 1) := hvar
  have hlt : p.1.2 < sdAdjust μ v (p.2 1) := hat
  have he : halfVar μ (p.2 1) * sdAdjust μ v (p.2 1) ^ 2 = halfVar μ v := by
    rw [sdAdjust, sq_sqrt (div_nonneg hp.le hg.le), mul_div_cancel₀ _ hg.ne']
  rw [lineSD, and_iff_right hshape, ← he, sd_adjust_iff hg hn hlt (exp_pos _)]
  rfl

end Asymptotics.ThinEdge
