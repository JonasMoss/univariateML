module

public import Asymptotics.Families.TukeyAliasProfile
public import Asymptotics.Families.TukeyAliasClearance
public import Asymptotics.Basic.ClosedGraphTransfer

set_option linter.style.header false

/-!
# From profile comparisons and endpoint scores to the joint uniform limit

## Deviations

The hypotheses still require estimates at the fitted point and a
lower trial. This theorem does not assume uniqueness or prove these
estimates for the global Tukey maximizer.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem score_ne : ∀ᵐ z ∂source, z.2 ≠ 0 := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 from one_pos)
  have hh : ∀ᵐ z ∂normal, z ≠ 0 := by
    rw [ae_iff]
    simp
  exact Measure.quasiMeasurePreserving_snd.ae hh

/-- The leading quadratic problem, including the exact branch indicator. -/
def projected (x : Input) : Input × ℝ × ℝ × ℝ :=
  (x, peak x.2, height x.2, if x.2 ≤ 0 then 1 else 0)

theorem projected_measurable : Measurable projected := by
  unfold projected peak height
  exact measurable_id.prodMk (by
    refine Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop) ?_)
    exact Measurable.ite (measurableSet_le measurable_snd measurable_const)
      measurable_const measurable_const)

theorem projected_limit (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (fun n ↦ projected ∘ input s n) atTop (projected ∘ scaleGaps)
      (fun _ ↦ P) source := by
  have hj := joint s
  apply limit_of_successful_sequences (D := fun _ _ ↦ True) hj
    (fun n ↦ projected_measurable.comp_aemeasurable (hj.forall_aemeasurable n))
    (projected_measurable.comp_aemeasurable hj.aemeasurable_limit) (by simp)
  filter_upwards [score_ne] with z hz u ω _ _ hx
  refine Tendsto.comp (g := projected) ?_ hx
  change ContinuousAt projected (scaleGaps z)
  apply ContinuousAt.congr (f := fun x : Input ↦
    (x, peak x.2, height x.2, if z.2 ≤ 0 then (1 : ℝ) else 0))
  · unfold peak height
    fun_prop (disch := exact info_pos.ne')
  · have hs := continuousAt_snd (p := scaleGaps z)
    rcases lt_or_gt_of_ne hz with h | h
    · filter_upwards [hs.eventually (gt_mem_nhds h)] with x hx'
      simp [projected, h.le, (show x.2 < 0 from hx').le]
    · filter_upwards [hs.eventually (lt_mem_nhds h)] with x hx'
      simp [projected, h.not_ge, (show 0 < x.2 from hx').not_ge]

def group (held : Bool) (a b : ℝ) := if held then min a b else a
def size (held : Bool) : ℝ := if held then 2 else 1

theorem size_pos (held : Bool) : 0 < size held := by cases held <;> norm_num [size]

/-- t is physical clearance divided by true halfwidth, b the fitted
halfwidth divided by true halfwidth. The uniform branch has zero clearance. -/
structure Balance (k r e l b t : ℝ) : Prop where
  contact : l = 1 → t = 0
  interior : l < 1 → t / b ∈ Ioo (0 : ℝ) 2
  derivative : l < 1 → |slope l (t / b) / r^2 - k / 2| ≤ e

structure Fit where
  shape : ℝ
  twiceGain : ℝ
  radius : ℝ
  clearL : ℝ
  clearR : ℝ

structure Bounds (held : Bool) (z r e : ℝ) (f : Fit) : Prop where
  shape : f.shape ∈ Ioc (0 : ℝ) 1
  radius : |f.radius - 1| ≤ e
  profile : Comparison z e (r * (1 - f.shape)) f.twiceGain
  left : Balance (size held) r e f.shape f.radius f.clearL
  right : Balance (size held) r e f.shape f.radius f.clearR

private theorem squeeze_error {e y : ℕ → ℝ} {a : ℝ} (he : Tendsto e atTop (𝓝 0))
    (hy : ∀ᶠ j in atTop, |y j - a| ≤ e j) : Tendsto y atTop (𝓝 a) := by
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  filter_upwards [hy, he.eventually (gt_mem_nhds hε)] with j hj hj'
  rw [Real.dist_eq]
  exact hj.trans_lt hj'

theorem clearance {r e l b t : ℕ → ℝ} {v k : ℝ} (hk : 0 < k)
    (hr : Tendsto r atTop atTop) (he : Tendsto e atTop (𝓝 0))
    (hl : ∀ᶠ j in atTop, l j ∈ Ioo (0 : ℝ) 1) (hb : Tendsto b atTop (𝓝 1))
    (hv : Tendsto (fun j ↦ r j * (1 - l j)) atTop (𝓝 v)) (hv' : 0 < v)
    (h : ∀ j, Balance k (r j) (e j) (l j) (b j) (t j)) :
    Tendsto (fun j ↦ r j ^ 3 * t j) atTop (𝓝 (v / k)) := by
  have hu := invert hr hv hv' hl hk (y := fun j ↦ t j / b j)
    (hl.mono fun j hj ↦ (h j).interior hj.2)
    (squeeze_error he (hl.mono fun j hj ↦ (h j).derivative hj.2))
  have ht := hu.mul hb
  rw [mul_one] at ht
  refine ht.congr' ?_
  filter_upwards [hb.eventually (lt_mem_nhds one_pos)] with j hj
  field_simp

/-- Inputs, root-n inward shape, twice the gain, exact uniform indicator,
n-scaled outward displacements and n^(3/2)-scaled clearances. -/
abbrev Report := Input × ℝ × ℝ × ℝ × (ℝ × ℝ) × (ℝ × ℝ)

def report (held : Bool) (x : Input) (r : ℝ) (f : Fit) : Report :=
  (x, r * (1 - f.shape), f.twiceGain, if f.shape = 1 then 1 else 0,
    (r^2 * f.clearL - group held x.1.1 x.1.2, r^2 * f.clearR - group held x.1.2 x.1.1),
    (r^3 * f.clearL, r^3 * f.clearR))

def target (held : Bool) (x : Input) : Report :=
  (x, peak x.2, height x.2, if x.2 ≤ 0 then 1 else 0,
    (-group held x.1.1 x.1.2, -group held x.1.2 x.1.1),
    (peak x.2 / size held, peak x.2 / size held))

theorem target_measurable (held : Bool) : Measurable (target held) := by
  have hi : Measurable (fun x : Input ↦ if x.2 ≤ 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_le measurable_snd measurable_const)
      measurable_const measurable_const
  unfold target group peak height
  cases held <;> simp only [Bool.false_eq_true, ite_false, ite_true] <;> fun_prop


theorem stable (held : Bool) {x : ℕ → Input} {z : Input} {r e : ℕ → ℝ} {f : ℕ → Fit}
    (hz : z.2 ≠ 0) (hx : Tendsto x atTop (𝓝 z)) (hr : Tendsto r atTop atTop)
    (he : Tendsto e atTop (𝓝 0)) (h : ∀ j, Bounds held (x j).2 (r j) (e j) (f j)) :
    Tendsto (fun j ↦ report held (x j) (r j) (f j)) atTop (𝓝 (target held z)) := by
  have hb : Tendsto (fun j ↦ (f j).radius) atTop (𝓝 1) :=
    squeeze_error he (Eventually.of_forall fun j ↦ (h j).radius)
  obtain ⟨hv, hd⟩ := shape_gain hx.snd_nhds he
    (Eventually.of_forall fun j ↦ (h j).profile)
  have hp := hr.eventually (eventually_gt_atTop (0 : ℝ))
  have hu : ∀ᶠ j in atTop, (f j).shape = 1 ↔ z.2 ≤ 0 := by
    rcases lt_or_gt_of_ne hz with hn | hn
    · have ht := hx.snd_nhds.add he
      rw [add_zero] at ht
      filter_upwards [hp, he.eventually (gt_mem_nhds info_pos),
        ht.eventually (gt_mem_nhds hn)] with j hj hi hj'
      have hzero := (h j).profile.zero hi hj'
      exact iff_of_true (sub_eq_zero.mp ((mul_eq_zero.mp hzero).resolve_left hj.ne')).symm hn.le
    · have hpos : 0 < peak z.2 := div_pos (lt_max_of_lt_left hn) info_pos
      filter_upwards [hv.eventually (lt_mem_nhds hpos)] with j hj
      exact iff_of_false (fun h' ↦ by simp [h'] at hj) hn.not_ge
  have hi : Tendsto (fun j ↦ if (f j).shape = 1 then (1 : ℝ) else 0) atTop
      (𝓝 (if z.2 ≤ 0 then 1 else 0)) := by
    exact tendsto_const_nhds.congr' (hu.mono fun j hj ↦ by simp only [hj])
  have gap (t : ℕ → ℝ) (ht : ∀ j, Balance (size held) (r j) (e j)
      (f j).shape (f j).radius (t j)) :
      Tendsto (fun j ↦ r j ^ 3 * t j) atTop (𝓝 (peak z.2 / size held)) := by
    rcases lt_or_gt_of_ne hz with hn | hn
    · simp only [peak, max_eq_right hn.le, zero_div]
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [hu] with j hj
      rw [(ht j).contact (hj.mpr hn.le), mul_zero]
    · have hl : ∀ᶠ j in atTop, (f j).shape ∈ Ioo (0 : ℝ) 1 := by
        filter_upwards [hu] with j hj
        exact ⟨(h j).shape.1, lt_of_le_of_ne (h j).shape.2 (mt hj.mp hn.not_ge)⟩
      exact clearance (size_pos held) hr he hl hb hv
        (div_pos (lt_max_of_lt_left hn) info_pos) ht
  have hL := gap _ fun j ↦ (h j).left
  have hR := gap _ fun j ↦ (h j).right
  have hshift (t : ℕ → ℝ)
      (ht : Tendsto (fun j ↦ r j ^ 3 * t j) atTop (𝓝 (peak z.2 / size held)))
      {d : ℕ → ℝ} {a : ℝ} (ha : Tendsto d atTop (𝓝 a)) :
      Tendsto (fun j ↦ r j ^ 2 * t j - d j) atTop (𝓝 (-a)) := by
    have hh := (ht.div_atTop hr).sub ha
    rw [zero_sub] at hh
    refine hh.congr' ?_
    filter_upwards [hp] with j hj
    field_simp
  have hg {d g : ℕ → ℝ} {a b : ℝ} (ha : Tendsto d atTop (𝓝 a))
      (hb' : Tendsto g atTop (𝓝 b)) :
      Tendsto (fun j ↦ group held (d j) (g j)) atTop (𝓝 (group held a b)) := by
    cases held
    · exact ha
    · exact ha.min hb'
  have hs := (hshift _ hL (hg hx.fst_nhds.fst_nhds hx.fst_nhds.snd_nhds)).prodMk_nhds
    (hshift _ hR (hg hx.fst_nhds.snd_nhds hx.fst_nhds.fst_nhds))
  exact hx.prodMk_nhds (hv.prodMk_nhds (hd.prodMk_nhds (hi.prodMk_nhds
    (hs.prodMk_nhds (hL.prodMk_nhds hR)))))

/-- Joint transfer, including the discontinuous exact-selection flag.
The hypothesis is a probability bound for the profile and score estimates. -/
theorem transfer (held : Bool) (s : IIDSample P (uniformLaw 0 1))
    {f : ℕ → Ω → Fit} {e : ℕ → ℝ} (he : Tendsto e atTop (𝓝 0))
    (hm : ∀ n, AEMeasurable (fun ω ↦ report held (input s n ω) (√n) (f n ω)) P)
    (hc : Tendsto (fun n ↦ P {ω | ¬ Bounds held (normalizedScore s score n ω)
      (√n) (e n) (f n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ report held (input s n ω) (√n) (f n ω))
      atTop (target held ∘ scaleGaps) (fun _ ↦ P) source := by
  have hj := joint s
  apply limit_of_successful_sequences hj hm
    ((target_measurable held).comp_aemeasurable hj.aemeasurable_limit) hc
  filter_upwards [score_ne] with z hz u ω hu hd hx
  exact stable held (z := scaleGaps z) (f := fun j ↦ f (u j) (ω j)) hz hx
    (Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hu)) (he.comp hu) hd

end Asymptotics.TukeyLambdaRegular.Alias
end
end
