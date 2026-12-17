module
public import Asymptotics.Families.EMGNormalSampleDefs
public import Asymptotics.Families.NormalFaceFit
import all Asymptotics.Families.EMGRegular
set_option linter.style.header false

/-! # Global localization of EMG fits at normal truth

The coordinates are the total mean, total standard deviation and
exponential scale divided by the total standard deviation. An exact
identity expresses the finite likelihood through the normal model at
the same first two moments and a one-dimensional correction. Every
finite parameter competitive with the truth must enter this chart.

## Deviations

The observations are standardized by the true normal mean and standard
deviation. The comparison omits the common normalizing constant.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalChart
open EMGRegular LeftEMGNormalConfine EMGNormalSample NormalFaceFit
open LeftEMGNormalMgf (matched)
open UnivariateML.SkewLSGaussian (Φ)

variable {n : ℕ} {s t : ℝ}

noncomputable def par (m s t : ℝ) : Parameter :=
  LeftEMGNormalMgf.par (m - s*t) (s * √(1 - t^2)) (s*t)⁻¹

noncomputable def finite (x : Fin n → ℝ) (p : Parameter) :=
  avg (fun i ↦ logDensity (x i) p) + log (2*π) / 2

theorem par_mem (m : ℝ) (hs : 0 < s) (ht : 0 < t) (ht1 : t < 1) :
    par m s t ∈ domain :=
  LeftEMGNormalMgf.par_mem (mul_pos hs (sqrt_pos.mpr (by nlinarith)))
    (inv_pos.mpr (mul_pos hs ht))

theorem affine (m : ℝ) (hs : 0 < s) (ht : 0 < t) (ht1 : t < 1) (x : ℝ) :
    logDensity x (par m s t) = logDensity ((x-m)/s) (matched t) - log s := by
  have hv : 0 < √(1 - t^2) := sqrt_pos.mpr (by nlinarith)
  have hm : matched t ∈ domain := LeftEMGNormalMgf.par_mem hv (inv_pos.mpr ht)
  rw [logDensity_formula (par_mem m hs ht ht1), logDensity_formula hm]
  let v := √(1 - t^2)
  change log (s*t)⁻¹ + ((s*t)⁻¹*(s*v))^2/2 - (s*t)⁻¹*(x-(m-s*t)) +
      log (Φ ((x-(m-s*t))/(s*v)-(s*t)⁻¹*(s*v))) =
      log t⁻¹ + (t⁻¹*v)^2/2 - t⁻¹*((x-m)/s - -t) +
      log (Φ (((x-m)/s - -t)/v-t⁻¹*v)) - log s
  rw [log_inv, log_mul hs.ne' ht.ne', log_inv, show (s*t)⁻¹*(s*v) = t⁻¹*v by field_simp,
      show (x-(m-s*t))/(s*v) = ((x-m)/s - -t)/v by field_simp; ring]
  field_simp
  ring

theorem identity (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) (hs : 0 < s)
    (ht : 0 < t) (ht1 : t < 1) :
    finite x (par m s t) = normal x m s + gain x m s t := by
  have e : (fun i ↦ logDensity (x i) (par m s t)) = fun i ↦
      (truthLog ((x i-m)/s) - log s) +
        (logDensity ((x i-m)/s) (matched t) - truthLog ((x i-m)/s)) := by
    funext i
    rw [affine m hs ht ht1]
    ring
  have H : avg (fun i ↦ truthLog ((x i-m)/s) - log s) =
      -log (2*π) / 2 + normal x m s := average hn x m s _
  unfold finite
  rw [e, avg_add, H]
  unfold avg gain
  ring

noncomputable def total (p : Parameter) := p 0 + (p 2)⁻¹
noncomputable def scaleOf (p : Parameter) := √((p 1)^2 + ((p 2)⁻¹)^2)
noncomputable def fraction (p : Parameter) := (p 2)⁻¹ / scaleOf p

theorem recover {p : Parameter} (hp : p ∈ domain) :
    0 < scaleOf p ∧ 0 < fraction p ∧ fraction p < 1 ∧
      p = par (total p) (scaleOf p) (fraction p) := by
  have hu : 0 < (p 2)⁻¹ := inv_pos.mpr hp.2
  have hv : 0 < p 1 := hp.1
  have hs : 0 < scaleOf p := by unfold scaleOf; positivity
  have hs2 : (scaleOf p)^2 = (p 1)^2 + ((p 2)⁻¹)^2 := sq_sqrt (by positivity)
  have hf : fraction p < 1 := by
    unfold fraction
    rw [div_lt_iff₀ hs]
    nlinarith
  refine ⟨hs, div_pos hu hs, hf, ?_⟩
  have hx : scaleOf p * fraction p = (p 2)⁻¹ := mul_div_cancel₀ _ hs.ne'
  ext i
  fin_cases i
  · change p 0 = p 0 + (p 2)⁻¹ - scaleOf p * fraction p
    rw [hx]
    ring
  · change p 1 = scaleOf p * √(1 - (fraction p)^2)
    have hw : 0 < fraction p := div_pos hu hs
    have hv' : 0 < 1 - (fraction p)^2 := by nlinarith
    have eq : (scaleOf p * √(1 - (fraction p)^2))^2 = (p 1)^2 := by
      rw [mul_pow, sq_sqrt hv'.le, mul_sub, ← mul_pow, hx, hs2]
      ring
    nlinarith [mul_pos hs (sqrt_pos.mpr hv')]
  · change p 2 = (scaleOf p * fraction p)⁻¹
    rw [hx, inv_inv]

private theorem collar {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ p in boundaryFilter normalPoint,
      |total p| ≤ δ ∧ |scaleOf p - 1| ≤ δ ∧ fraction p ≤ δ := by
  have h0 := coordinate_finite normalPoint 0 0 (by simp [normalPoint])
  have h1 := coordinate_finite normalPoint 1 1 (by simp [normalPoint])
  have h2 : Tendsto (fun p : Parameter ↦ (p 2)⁻¹) (boundaryFilter normalPoint) (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (coordinate_top normalPoint 2 (by simp [normalPoint]))
  have hm : Tendsto total (boundaryFilter normalPoint) (𝓝 0) := by
    simpa only [zero_add, total] using! h0.add h2
  have hs : Tendsto scaleOf (boundaryFilter normalPoint) (𝓝 1) := by
    simpa only [one_pow, zero_pow (by decide : (2 : ℕ) ≠ 0), add_zero, sqrt_one] using!
      ((h1.pow 2).add (h2.pow 2)).sqrt
  have ht : Tendsto fraction (boundaryFilter normalPoint) (𝓝 0) := by
    simpa only [zero_div, fraction] using! h2.div hs one_ne_zero
  have ha := hm.abs
  have hb := (hs.sub_const 1).abs
  rw [abs_zero] at ha
  rw [sub_self, abs_zero] at hb
  filter_upwards [ha.eventually (gt_mem_nhds hδ), hb.eventually (gt_mem_nhds hδ),
    ht.eventually (gt_mem_nhds hδ)] with p hp hq hr using ⟨hp.le, hq.le, hr.le⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Simultaneous confinement of every competitive finite parameter. -/
theorem confine (sample : IIDSample P (gaussianReal 0 1)) {δ : ℝ} (hδ : 0 < δ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n →
      let x := fun i : Fin n ↦ sample.obs i ω
      ∀ p ∈ domain, normal x 0 1 ≤ finite x p →
        ∃ m s t, |m| ≤ δ ∧ |s - 1| ≤ δ ∧ 0 < s ∧ 0 < t ∧ t ≤ δ ∧ t < 1 ∧
          p = par m s t := by
  obtain ⟨W,hW,hc⟩ := boundary_nhds (collar hδ)
  obtain ⟨U,hU,ho,h0⟩ := mem_nhds_iff.mp hW
  obtain ⟨c,hc0,G,hG,hB⟩ := excludes_outside sample ho h0
  refine ⟨G,hG,?_⟩
  intro n ω hω hn x p hp hfit
  have hu : compactify p ∈ U := by
    by_contra hout
    have hgap := hB n ω hω (some p) ⟨p,hp,rfl,hout⟩
    simp only [meanGap, empiricalMean, LeftEMGNormalConfine.compare, smul_eq_mul,
      ← Fin.sum_univ_eq_sum_range] at hgap
    have he : avg (fun i ↦ truthLog (x i)) = -log (2*π) / 2 + normal x 0 1 := by
      simpa [avg, truthLog] using average hn x 0 1 (-log (2*π) / 2)
    unfold finite at hfit
    unfold avg at hfit he
    simp only [x, div_eq_mul_inv] at hfit he
    linarith only [hc0, hgap, hfit, he]
  obtain ⟨hm,hs,ht⟩ := hc p ⟨hp,hU hu⟩
  obtain ⟨hs0,ht0,ht1,he⟩ := recover hp
  exact ⟨_,_,_,hm,hs,hs0,ht0,ht,ht1,he⟩

end Asymptotics.EMGNormalChart
