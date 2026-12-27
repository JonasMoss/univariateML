module

public import Asymptotics.Families.FKMLFastDerivative
public import Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLFastDerivative
import all Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Second derivative of FKML transport in a fast shape direction

## Deviations
Issue #114. The right shape stays fixed. The derivative is in a
straight ambient direction with unit left shape component.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {p : ℝ} {v : ScoreSpace}

private def rescaleDir (v : ScoreSpace) (s : ℝ) : ScoreSpace :=
  WithLp.toLp 2 ![v 0 / exp (s * v 1), v 1, v 2, v 3]

private theorem move_rescale (q : Chart) (v : ScoreSpace) (s x : ℝ) :
    move (move q (s • v)) (x • rescaleDir v s) = move q ((s + x) • v) := by
  have he := (exp_pos (s * v 1)).ne'
  simp [move, rescaleDir, add_mul, exp_add]
  constructor
  · constructor
    · field_simp
      ring
    ring
  constructor <;> ring

private theorem transported_dir (hs : 0 < q.1.2) {s : ℝ}
    (h : AnalyticAt ℝ (transport q) (s • v, p))
    (hu : transport q (s • v, p) ∈ Ioo (0 : ℝ) 1)
    (he : physical (move q (s • v)) (transport q (s • v, p)) = physical q p) :
    direction (v, 0) (transport q) (s • v, p) =
      let z := move q (s • v)
      let u := transport q (s • v, p)
      speed z.2.1 z.2.2 u (rescaleDir v s) * displacement z.2.1 z.2.2 u := by
  let z := move q (s • v)
  let u := transport q (s • v, p)
  let w := rescaleDir v s
  have hz : 0 < z.1.2 := mul_pos hs (exp_pos _)
  obtain ⟨ha, _, hloc⟩ := transport_local hz hu
  have hx : HasDerivAt (fun x : ℝ ↦ (s + x) • v) v 0 :=
    (((hasDerivAt_id' (0 : ℝ)).const_add s).smul_const v).congr_deriv (by simp)
  have hq := h.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0
    (hx.prodMk (hasDerivAt_const _ p)) (by simp)
  have hw := line_deriv ha w
  rw [transport_speed hz hu] at hw
  have hc : Tendsto (fun x : ℝ ↦ (x • w, u)) (𝓝 0) (𝓝 ((0 : ScoreSpace), u)) := by
    simpa using (show Continuous (fun x : ℝ ↦ (x • w, u)) by fun_prop).tendsto 0
  apply hq.unique
  apply hw.congr_of_eventuallyEq
  filter_upwards [hc.eventually hloc] with x hx'
  apply transport_eq hs hx'.1
  rw [← move_rescale]
  exact hx'.2.trans he

private theorem density_displacement (hs : 0 < q.1.2) {s : ℝ}
    (hu : transport q (s • v, p) ∈ Ioo (0 : ℝ) 1)
    (he : physical (move q (s • v)) (transport q (s • v, p)) = physical q p) :
    let z := move q (s • v)
    let u := transport q (s • v, p)
    displacement z.2.1 z.2.2 u = -z.1.2 * exp (logAt q p (s • v)) := by
  intro z u
  have hz : 0 < z.1.2 := mul_pos hs (exp_pos _)
  have hD := slopeQ_pos z.2.1 z.2.2 hu
  rw [logAt, ← he, density_formula hz hu]
  change displacement z.2.1 z.2.2 u = -z.1.2 * exp (log (z.1.2 * slopeQ z.2.1 z.2.2 u)⁻¹)
  rw [exp_log (by positivity)]
  change -(slopeQ z.2.1 z.2.2 u)⁻¹ = _
  field_simp

private def numerator (q : Chart) (p : ℝ) (v : ScoreSpace) (s : ℝ) :=
  v 0 + v 1 * (quantile q.2.1 q.2.2 p - s * v 0) +
    exp (s * v 1) * velocity (q.2.1 + s) (transport q (s • v, p))

private theorem dir_eq (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (ha : v 2 = 1) (hb : v 3 = 0) :
    ∀ᶠ s in 𝓝 (0 : ℝ), direction (v, 0) (transport q) (s • v, p) =
      numerator q p v s * (-q.1.2 * exp (logAt q p (s • v))) := by
  have hc : Tendsto (fun s : ℝ ↦ (s • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun s : ℝ ↦ (s • v, p)) by fun_prop).tendsto 0
  obtain ⟨hA, _, hloc⟩ := transport_local hs hp
  filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds hA),
    hc.eventually hloc] with s hh hu
  rw [transported_dir hs hh hu.1 hu.2]
  dsimp only
  rw [density_displacement hs hu.1 hu.2]
  have he : exp (s * v 1) * quantile (q.2.1 + s) q.2.2 (transport q (s • v, p)) =
      quantile q.2.1 q.2.2 p - s * v 0 := by
    apply mul_left_cancel₀ hs.ne'
    have h := hu.2
    simp only [move, physical, PiLp.smul_apply, smul_eq_mul, ha, hb, mul_one, mul_zero,
      add_zero] at h
    unfold quantile
    linarith only [h]
  simp [numerator, move, speed, rescaleDir, ha, hb, ← he]
  field_simp

private theorem num_deriv (hs : 0 < q.1.2) (ht : 0 < q.2.1) (hp : p ∈ Ioo (0 : ℝ) 1)
    (v : ScoreSpace) :
    HasDerivAt (numerator q p v)
      (-v 1 * v 0 + v 1 * velocity q.2.1 p + acceleration q.2.1 p +
        p ^ (q.2.1 - 1) * log p * (speed q.2.1 q.2.2 p v * displacement q.2.1 q.2.2 p)) 0 := by
  obtain ⟨hA, hz, _⟩ := transport_local hs hp
  have hg := line_deriv hA v
  rw [transport_speed hs hp] at hg
  let U := fun s : ℝ ↦ transport q ((s - q.2.1) • v, p)
  have hu : U q.2.1 = p := by simp [U, hz]
  have hd : HasDerivAt U (speed q.2.1 q.2.2 p v * displacement q.2.1 q.2.2 p) q.2.1 :=
    (hg.comp_of_eq q.2.1 ((hasDerivAt_id' _).sub_const q.2.1) (by simp)).congr_deriv (by simp)
  have hv := (velocity_path ht (show U q.2.1 ∈ Ioo (0 : ℝ) 1 by rwa [hu]) hd).comp_of_eq (0 : ℝ)
    ((hasDerivAt_id' _).const_add q.2.1) (by simp)
  rw [hu] at hv
  have h₁ := ((((hasDerivAt_id' (0 : ℝ)).mul_const (v 0)).const_sub
    (quantile q.2.1 q.2.2 p)).const_mul (v 1)).const_add (v 0)
  have h₂ := ((hasDerivAt_id' (0 : ℝ)).mul_const (v 1)).exp.mul hv
  convert h₁.add h₂ using 1
  · funext s
    simp [numerator, U]
  simp [U, hz]
  ring

theorem fast_flux_formula (hs : 0 < q.1.2) (ht : 0 < q.2.1) (hp : p ∈ Ioo (0 : ℝ) 1)
    (ha : v 2 = 1) (hb : v 3 = 0) :
    let a := q.2.1
    let b := q.2.2
    let D := displacement a b p
    let W := speed a b p v
    FKMLRegular.flux q v p = D * ((-v 1 * v 0 + v 1 * velocity a p + acceleration a p) +
      2 * (W * log p) * (p ^ (a - 1) * D) + W ^ 2 * locationScore a b p - v 1 * W) := by
  have hA := (transport_local hs hp).1
  have hz := (transport_local hs hp).2.1
  have h₁ := line_deriv (analytic_direction hA (v, 0)) v
  have h₂ := (num_deriv hs ht hp v).mul ((logAt_deriv hs hp v).exp.const_mul (-q.1.2))
  have he := h₁.unique (h₂.congr_of_eventuallyEq (dir_eq hs hp ha hb))
  have hd : -q.1.2 * exp (logAt q p 0) = displacement q.2.1 q.2.2 p := by
    have h := density_displacement (p := p) (v := v) (s := 0) hs
      (by simpa [hz] using hp) (by simp [hz])
    simpa [hz] using h.symm
  dsimp only
  rw [FKMLRegular.flux, he]
  simp only [zero_smul, ← mul_assoc (-q.1.2), hd, numerator, hz, zero_mul, sub_zero, add_zero,
    exp_zero, one_mul, vector_inner, fullScore, projection, scaleScore, leftScore, ha, hb, speed]
  ring

end Asymptotics.FKMLMixed
