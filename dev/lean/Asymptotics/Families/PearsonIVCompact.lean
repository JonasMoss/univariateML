module

public import Asymptotics.Families.PearsonIVPartition
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A compact parameterization of the observation in the Pearson IV residual

Write y for the observation standardized at the truth. Removing
−m log(1+y²) leaves a function of just three bounded statistics of y.
The quadratic ratio and the denominator of the arctangent difference
are both one at the truth, even on the whole bounding box.

## Deviations

The identity is local in parameter space. It only uses the principal
branch of the arctangent where the addition formula is valid.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

abbrev Box := ℝ × ℝ × ℝ

def point (y : ℝ) : Box := ((1+y^2)⁻¹, y/(1+y^2), arctan y)

def box : Set Box := Icc (0:ℝ) 1 ×ˢ Icc (-1:ℝ) 1 ×ˢ Icc (-(π/2)) (π/2)

theorem compact_box : IsCompact box := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)

theorem point_mem (y : ℝ) : point y ∈ box := by
  have hy : 0 < 1+y^2 := by positivity
  exact ⟨⟨(inv_pos.mpr hy).le, inv_le_one_of_one_le₀ (by nlinarith)⟩,
    ⟨(le_div_iff₀ hy).mpr (by nlinarith [sq_nonneg (y+1)]),
      (div_le_iff₀ hy).mpr (by nlinarith [sq_nonneg (y-1)])⟩,
    (arctan_mem_Ioo y).1.le, (arctan_mem_Ioo y).2.le⟩

def ratio (p : V) (w : Box) (q : V) :=
  w.1 + ((p 0 - q 0)^2 * w.1 + 2*(p 0 - q 0)*p 1*w.2.1 +
    (p 1)^2*(1-w.1))/(q 1)^2

def cross (p : V) (w : Box) (q : V) :=
  q 1*w.1 + (p 0 - q 0)*w.2.1 + p 1*(1-w.1)

def angular (p : V) (w : Box) (q : V) :=
  (p 0 - q 0)*w.1 + (p 1 - q 1)*w.2.1

def residual (p : V) (w : Box) (q : V) :=
  -log (ratio p w q) * q 2 - (w.2.2 + arctan (angular p w q / cross p w q)) * q 3 -
    (log (q 1) + log (normalizer (q 2) (q 3)))

def std (p : V) (x : ℝ) := (x - p 0) / p 1

variable {p q : V} {w : Box}

theorem cross_self (p : V) (w : Box) : cross p w p = p 1 := by unfold cross; ring

theorem ratio_self (hp : p ∈ proper) (w : Box) : ratio p w p = 1 := by
  have hs := hp.1
  unfold ratio
  field_simp
  ring

theorem decompose (hp : p ∈ proper) (hq : q ∈ proper) (x : ℝ)
    (hc : 0 < cross p (point (std p x)) q) :
    L x q = residual p (point (std p x)) q - tailLog (std p x) * q 2 := by
  let y := std p x
  let z := std q x
  have h : q 1 * z = p 0 - q 0 + p 1 * y := by
    unfold y z std
    rw [mul_div_cancel₀ _ hp.1.ne', mul_div_cancel₀ _ hq.1.ne']
    ring
  have hy : 0 < 1 + y^2 := by positivity
  have hs := hq.1
  have he : ratio p (point y) q = (1+z^2)/(1+y^2) := by
    dsimp [ratio, point]
    field_simp
    linear_combination - (q 1 * z + (p 0 - q 0 + p 1 * y)) * h
  have hd : cross p (point y) q = q 1 * (1+z*y)/(1+y^2) := by
    dsimp [cross, point]
    field_simp
    linear_combination - y * h
  have hn : angular p (point y) q = q 1 * (z-y)/(1+y^2) := by
    dsimp [angular, point]
    field_simp
    linear_combination - h
  change 0 < cross p (point y) q at hc
  rw [hd] at hc
  rw [lt_div_iff₀ hy, zero_mul] at hc
  have hz := pos_of_mul_pos_right hc hs.le
  have ha : arctan z - arctan y =
      arctan (angular p (point y) q / cross p (point y) q) := by
    rw [sub_eq_add_neg, ← arctan_neg, arctan_add (by linarith : z * -y < 1), hn, hd]
    congr 1
    rw [show 1 - z * -y = 1 + z * y by ring]
    field_simp
    ring
  unfold L logDensity tilt
  change -log (1+z^2) * q 2 - arctan z * q 3 - _ =
    residual p (point y) q - tailLog y * q 2
  rw [residual, he, log_div (by positivity) hy.ne', ← ha]
  change _ = -_ * q 2 - (arctan y + _) * q 3 - _ - _
  unfold tailLog
  ring

theorem residual_smooth (p : V) (hq : q ∈ proper)
    (hr : 0 < ratio p w q) (hc : 0 < cross p w q) :
    ContDiffAt ℝ 2 (Function.uncurry (residual p)) (w, q) := by
  have hs := hq.1
  have hp' (j : Fin 4) : ContDiffAt ℝ 2 (fun z : Box × V ↦ z.2 j) (w,q) :=
    (EuclideanSpace.proj j : V →L[ℝ] ℝ).contDiff.contDiffAt.comp _ contDiffAt_snd
  have h0 := hp' 0
  have h4 := hp' 1
  have h1 : ContDiffAt ℝ 2 (Function.uncurry (ratio p)) (w, q) := by
    unfold Function.uncurry ratio
    fun_prop (disch := positivity)
  have h2 : ContDiffAt ℝ 2 (Function.uncurry (cross p)) (w, q) := by
    unfold Function.uncurry cross
    fun_prop
  have h3 : ContDiffAt ℝ 2 (Function.uncurry (angular p)) (w, q) := by
    unfold Function.uncurry angular
    fun_prop
  have h5 := ((partition_smooth hq.2).log (normalizer_pos hq.2 _).ne').comp
    (w,q) (contDiffAt_snd (𝕜 := ℝ))
  exact (((h1.log hr.ne').neg.mul (hp' 2)).sub
    (((show ContDiffAt ℝ 2 (fun z : Box × V ↦ z.1.2.2) (w,q) by fun_prop).add
      (contDiff_arctan.contDiffAt.comp _ (h3.div h2 hc.ne'))).mul (hp' 3))).sub
      ((h4.log hs.ne').add h5)

theorem smooth_L (hp : p ∈ proper) (x : ℝ) :
    ContDiffAt ℝ 2 (Function.uncurry L) (x, p) := by
  have hs := hp.1
  have hp' (j : Fin 4) : ContDiffAt ℝ 2 (fun z : ℝ × V ↦ z.2 j) (x,p) :=
    (EuclideanSpace.proj j : V →L[ℝ] ℝ).contDiff.contDiffAt.comp _ contDiffAt_snd
  have h0 := hp' 0
  have h3 := hp' 1
  have h1 : ContDiffAt ℝ 2 (fun z : ℝ × V ↦ (z.1 - z.2 0) / z.2 1) (x,p) := by
    exact (contDiffAt_fst.sub h0).div h3 hs.ne'
  have h2 := (contDiff_arctan (n := 2)).contDiffAt.comp _ h1
  have h4 := ((partition_smooth hp.2).log (normalizer_pos hp.2 _).ne').comp
    (x,p) (contDiffAt_snd (𝕜 := ℝ))
  have h5 := (((contDiffAt_const (c := (1:ℝ))).add (h1.pow 2)).log (by dsimp; positivity)).neg
  exact ((h5.mul (hp' 2)).sub (h2.mul (hp' 3))).sub ((h3.log hs.ne').add h4)

end
end Asymptotics.PearsonIV.Mixed
end
