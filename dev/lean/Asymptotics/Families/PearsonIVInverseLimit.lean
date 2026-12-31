module

public import Asymptotics.Families.PearsonIVInversePartition
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverse gamma laws as Pearson IV likelihood limits

The signed residual is y = e(x−μ) with |e| = 1. Scale d w and
skew −e/d approach the oriented inverse gamma model at positive w.
When w also tends to zero, each central observation must instead be
compared in width units. The residual factor retains the exact
multiplicity margin after removing that power of w.

## Deviations

The endpoint likelihood and its own collapsing limit are compared
as products, so that failure of the support constraint is represented
by zero. The power m is held throughout.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {ι : Type*} {l : Filter ι} {n : ℕ} {x : Fin n → ℝ}
variable {m e d w μ t h a : ℝ}

def vDensity (m w y : ℝ) := endpoint m w y / Z₀ m * exp ((2 * m - 1) * log w)

def Vlike (x : Fin n → ℝ) (t e m w : ℝ) := ∏ i, vDensity m w (e * (x i - t))

theorem vDensity_pos (hm : 1 / 2 < m) (w y : ℝ) : 0 < vDensity m w y ↔ 0 < y := by
  have hz := Z₀_pos hm
  unfold vDensity endpoint
  split
  · exact iff_of_true (by positivity) (by assumption)
  simp [show ¬ 0 < y by assumption]

theorem density (hm : 1 / 2 < m) (he : |e| = 1) (hd : 0 < d) (hw : 0 < w)
    (μ x : ℝ) :
    exp (logDensity μ (d * w) m (-e / d) x) =
      factor m d w (e * (x - μ)) / Z m d * exp ((2*m-1)*log w) := by
  have hn := normalizer_pos hm (-e/d)
  rw [factor, gap, Z_eq hd he, ← exp_log (mul_pos hd hn), ← exp_add,
    ← exp_sub, ← exp_add, log_mul hd.ne' hn.ne', logDensity, tilt,
    Collapse.log_quadratic (mul_pos hd hw), log_mul hd.ne' hw.ne']
  congr 1
  rcases eq_or_eq_neg_of_abs_eq (he.trans abs_one.symm) with rfl | rfl <;> rw [abs_one]
  · rw [one_mul]
    ring
  rw [neg_one_mul, neg_sq, neg_div (d * w), arctan_neg]
  ring

theorem limit (hm : 1 / 2 < m) (he : |e| = 1) {D W M : ι → ℝ}
    (hd : Tendsto D l (𝓝[>] 0)) (hw : Tendsto W l (𝓝 w))
    (hp : ∀ᶠ i in l, 0 < W i) (hw' : 0 < w) (hμ : Tendsto M l (𝓝 t))
    (x : Fin n → ℝ) :
    Tendsto (fun i ↦ exp (logLik x (M i) (D i * W i) m (-e / D i))) l
      (𝓝 (Vlike x t e m w)) := by
  unfold Vlike
  simp only [logLik,Real.exp_sum]
  apply tendsto_finsetProd
  intro j _
  have hy := (hμ.const_sub (x j)).const_mul e
  have hh := factor_limit hd hw hp hy (fun _ ↦ hw') m
  have hz := (Z_limit hm).comp hd
  have hr := ((hh.div hz (Z₀_pos hm).ne').mul (((hw.log hw'.ne').const_mul (2*m-1)).rexp))
  apply hr.congr'
  filter_upwards [hd.eventually self_mem_nhdsWithin, hp] with i hi hj
  exact (density hm he hi hj _ _).symm


end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
