module

public import Asymptotics.Families.FKMLPivotInfoFlux
public import Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLPivotInfoFlux
import all Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Second transport derivative in arbitrary FKML directions

## Deviations
Issue #114. This identity is pointwise in the interior. It covers zero
slow shape by differentiating the analytic quantile in both arguments.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {p : ℝ} {v : ScoreSpace}

private theorem velocity_joint {a : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (fun z : ℝ × ℝ ↦ velocity z.1 z.2) (a, p) := by
  let F := fun z : ℝ × ℝ ↦ -tail z.1 z.2
  have h : AnalyticAt ℝ F (a, p) :=
    (tail_analytic analyticAt_fst analyticAt_snd hp.1).neg
  let e : ℝ × ℝ := (1, 0)
  have h' := ((ContinuousLinearMap.apply ℝ ℝ e).analyticAt _).comp (x := (a, p)) h.fderiv
  apply AnalyticAt.differentiableAt
  apply h'.congr
  have hp' : ∀ᶠ z : ℝ × ℝ in 𝓝 (a, p), z.2 ∈ Ioo (0 : ℝ) 1 :=
    continuousAt_snd.eventually (Ioo_mem_nhds hp.1 hp.2)
  filter_upwards [hp', (isOpen_analyticAt ℝ F).mem_nhds h] with z hz hF
  have he : HasDerivAt (fun x : ℝ ↦ (x, z.2)) e z.1 :=
    (hasDerivAt_id' _).prodMk (hasDerivAt_const _ _)
  exact (hF.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq z.1 he rfl).unique
    (shape_deriv ⟨hz.1, hz.2.le⟩ z.1)

private theorem velocity_along {a x y : ℝ} {U : ℝ → ℝ}
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : U 0 = p) (hU : HasDerivAt U y 0) :
    HasDerivAt (fun s : ℝ ↦ velocity (a + s * x) (U s))
      (x * acceleration a p + y * (p ^ (a - 1) * log p)) 0 := by
  let F := fun z : ℝ × ℝ ↦ velocity z.1 z.2
  have h := (velocity_joint (a := a) hp).hasFDerivAt
  have ha : fderiv ℝ F (a, p) (1, 0) = acceleration a p :=
    (h.comp_hasDerivAt_of_eq a ((hasDerivAt_id' a).prodMk (hasDerivAt_const a p)) rfl).unique
      (velocity_shape_deriv ⟨hp.1, hp.2.le⟩ a)
  have hb : fderiv ℝ F (a, p) (0, 1) = p ^ (a - 1) * log p :=
    (h.comp_hasDerivAt_of_eq p ((hasDerivAt_const p a).prodMk (hasDerivAt_id' p)) rfl).unique
      (velocity_deriv ⟨hp.1, hp.2.le⟩ a)
  have hx : HasDerivAt (fun s : ℝ ↦ a + s * x) x 0 :=
    (((hasDerivAt_id' _).mul_const x).const_add a).congr_deriv (by simp)
  apply (h.comp_hasDerivAt_of_eq 0 (hx.prodMk hU) (by simp [hu])).congr_deriv
  change fderiv ℝ F (a, p) (x, y) = _
  rw [show (x, y) = x • ((1, 0) : ℝ × ℝ) + y • ((0, 1) : ℝ × ℝ) by simp,
    map_add, map_smul, map_smul, ha, hb, smul_eq_mul, smul_eq_mul]

private def multiNum (q : Chart) (p : ℝ) (v : ScoreSpace) (s : ℝ) :=
  v 0 + v 1 * (quantile q.2.1 q.2.2 p - s * v 0) +
    exp (s * v 1) * (v 2 * velocity (q.2.1 + s * v 2) (transport q (s • v, p)) -
      v 3 * velocity (q.2.2 + s * v 3) (1 - transport q (s • v, p)))

private theorem multi_dir (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ s in 𝓝 (0 : ℝ), direction (v, 0) (transport q) (s • v, p) =
      multiNum q p v s * (-q.1.2 * exp (logAt q p (s • v))) := by
  have hc : Tendsto (fun s : ℝ ↦ (s • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun s : ℝ ↦ (s • v, p)) by fun_prop).tendsto 0
  obtain ⟨hA, _, hloc⟩ := transport_local hs hp
  filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds hA),
    hc.eventually hloc] with s hh hu
  rw [transported_dir hs hh hu.1 hu.2]
  dsimp only
  rw [density_displacement hs hu.1 hu.2]
  have he : exp (s * v 1) * quantile (q.2.1 + s * v 2) (q.2.2 + s * v 3) (transport q (s • v, p)) =
      quantile q.2.1 q.2.2 p - s * v 0 := by
    apply mul_left_cancel₀ hs.ne'
    have h := hu.2
    simp only [move, physical, PiLp.smul_apply, smul_eq_mul] at h
    unfold quantile
    linarith only [h]
  simp [multiNum, move, speed, rescaleDir, ← he]
  field_simp
  ring

set_option maxHeartbeats 800000 in
theorem multi_flux_formula (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    let a := q.2.1
    let b := q.2.2
    let D := displacement a b p
    let W := speed a b p v
    FKMLRegular.flux q v p = D * ((-v 1 * v 0 +
      v 1 * (v 2 * velocity a p - v 3 * velocity b (1 - p)) +
      (v 2 ^ 2 * acceleration a p - v 3 ^ 2 * acceleration b (1 - p))) +
      2 * v 2 * ((W * log p) * (p ^ (a - 1) * D)) +
      2 * v 3 * ((W * log (1 - p)) * ((1 - p) ^ (b - 1) * D)) +
      W ^ 2 * locationScore a b p - v 1 * W) := by
  obtain ⟨hA, hz, _⟩ := transport_local hs hp
  have hg := line_deriv hA v
  rw [transport_speed hs hp] at hg
  have hL := velocity_along (a := q.2.1) (x := v 2) hp (by simp [hz]) hg
  have hR := velocity_along (a := q.2.2) (x := v 3)
    (show 1 - p ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩)
    (by simp [hz]) (hg.const_sub 1)
  have h₁ := ((((hasDerivAt_id' (0 : ℝ)).mul_const (v 0)).const_sub
    (quantile q.2.1 q.2.2 p)).const_mul (v 1)).const_add (v 0)
  have h₂ := ((hasDerivAt_id' (0 : ℝ)).mul_const (v 1)).exp.mul
    ((hL.const_mul (v 2)).sub (hR.const_mul (v 3)))
  have hd' := (h₁.add h₂).mul ((logAt_deriv hs hp v).exp.const_mul (-q.1.2))
  have he := (line_deriv (analytic_direction hA (v, 0)) v).unique
    (hd'.congr_of_eventuallyEq (multi_dir hs hp))
  have hd : -q.1.2 * exp (logAt q p 0) = displacement q.2.1 q.2.2 p := by
    have h := density_displacement (p := p) (v := v) (s := 0) hs
      (by simpa [hz] using hp) (by simp [hz])
    simpa [hz] using h.symm
  have hl : locationScore q.2.2 q.2.1 (1 - p) = -locationScore q.2.1 q.2.2 p := by
    simp [locationScore]
  have hr : displacement q.2.2 q.2.1 (1 - p) = displacement q.2.1 q.2.2 p := by
    simp [displacement, add_comm]
  dsimp only
  rw [FKMLRegular.flux, he]
  simp only [Pi.add_apply, Pi.mul_apply, Pi.sub_apply, zero_smul, ← mul_assoc (-q.1.2), hd,
    hz, zero_mul, sub_zero, add_zero, exp_zero, one_mul, vector_inner, fullScore, projection,
    scaleScore, rightScore, leftScore, hl, hr, speed]
  ring

end Asymptotics.FKMLMixed
