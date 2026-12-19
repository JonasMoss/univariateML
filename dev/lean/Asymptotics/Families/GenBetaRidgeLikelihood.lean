module

public import Asymptotics.Families.GenBetaRidgeBasic

set_option linter.style.header false

/-! # Fixed-power likelihood on the generalized beta ridge

At fixed positive power the change from rate and upper shape to the
two beta shapes is linear and injective. The exact Jensen gap therefore
comes from the log beta function. A second identity separates both
empirical scores from the deterministic change of the normalizer.

## Deviations

The physical density identity uses positive log distances. The algebraic
gain decomposition holds for all inputs, while concavity concerns the
positive parameter quadrant and requires fixed power.
-/

public section
open Real Set
namespace Asymptotics.GenBetaRidge

open UnivariateML.Beta (logBeta logBeta_strictConvex)
open GenBetaSuperunitShape (physicalLog physicalLog_eq)
variable {n : ℕ} {a l q y : ℝ}

theorem point_eq (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) (y : ℝ) :
    point a l q y = log a - logBeta (l / a, q) - l * y + (q - 1) * kernel (a * y) := by
  have hp := div_pos hl ha
  have hgp := (Gamma_pos_of_pos hp).ne'
  have hgq := (Gamma_pos_of_pos hq).ne'
  have hsum := (Gamma_pos_of_pos (add_pos hp hq)).ne'
  simp only [point, partition, logBeta, UnivariateML.Beta.normalizer]
  rw [add_comm q, add_comm 1, Gamma_add_one hp.ne', log_mul hp.ne' hgp,
    log_div hl.ne' ha.ne', log_div (mul_ne_zero hgp hgq) hsum, log_mul hgp hgq]
  ring

theorem point_physical (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) (hy : 0 < y) :
    point a l q y = physicalLog (WithLp.toLp 2 ![a, l / a, q]) y := by
  rw [point_eq ha hl hq, physicalLog_eq _ hy]
  simp [GenBetaConditionalAllFreeShape.gapLog, kernel, mul_div_cancel₀ _ ha.ne']

theorem gain_split (x : Fin n → ℝ) (a u v : ℝ) :
    gain x a (1 + u) (1 + v) = u * rateSum x + v * shapeSum x a +
      n * (log (1 + u) - u + partition ((1 + u) * (1 / a)) (1 + v) - v * center (1 / a)) := by
  have hc (d : ℝ) : n * d = ∑ _ : Fin n, d := by simp
  rw [hc]
  simp only [gain, rateSum, shapeSum, Finset.mul_sum, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  rw [point, mul_one_div]
  ring

private abbrev quadrant := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)

private theorem beta_mem (ha : 0 < a) {z : ℝ × ℝ} (hz : z ∈ quadrant) :
    (z.1 / a, z.2) ∈ UnivariateML.Beta.domain := ⟨div_pos hz.1 ha, hz.2⟩

private theorem gain_chord (x : Fin n → ℝ) (ha : 0 < a)
    {z w : ℝ × ℝ} (hz : z ∈ quadrant) (hw : w ∈ quadrant)
    {b d : ℝ} (hb : 0 ≤ b) (hd : 0 ≤ d) (hbd : b + d = 1) :
    gain x a (b • z + d • w).1 (b • z + d • w).2 -
      (b * gain x a z.1 z.2 + d * gain x a w.1 w.2) =
      n * (b * logBeta (z.1 / a, z.2) + d * logBeta (w.1 / a, w.2) -
        logBeta (b • (z.1 / a, z.2) + d • (w.1 / a, w.2))) := by
  have ht : b • z + d • w ∈ quadrant :=
    ((convex_Ioi (0 : ℝ)).prod (convex_Ioi (0 : ℝ))) hz hw hb hd hbd
  have hc (k : ℝ) : n * k = ∑ _ : Fin n, k := by simp
  rw [hc]
  simp only [gain, Finset.mul_sum, ← Finset.sum_add_distrib, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro j _
  rw [point_eq ha ht.1 ht.2, point_eq ha hz.1 hz.2, point_eq ha hw.1 hw.2]
  have he : ((b • z + d • w).1 / a, (b • z + d • w).2) =
      b • (z.1 / a, z.2) + d • (w.1 / a, w.2) := by
    ext <;> simp [add_div, mul_div_assoc]
  rw [he]
  simp only [Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd, smul_eq_mul]
  linarith only [congrArg (fun t ↦ t * (log a - kernel (a * x j) + x j)) hbd]

theorem gain_concave (x : Fin n → ℝ) (ha : 0 < a) :
    ConcaveOn ℝ (Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)) (fun z : ℝ × ℝ ↦ gain x a z.1 z.2) := by
  refine ⟨(convex_Ioi _).prod (convex_Ioi _), ?_⟩
  intro z hz w hw b d hb hd hbd
  apply sub_nonneg.mp
  rw [smul_eq_mul, smul_eq_mul, gain_chord x ha hz hw hb hd hbd]
  exact mul_nonneg (Nat.cast_nonneg _) (sub_nonneg.mpr
    (logBeta_strictConvex.convexOn.2 (beta_mem ha hz) (beta_mem ha hw) hb hd hbd))

theorem gain_strictConcave (hn : 0 < n) (x : Fin n → ℝ) (ha : 0 < a) :
    StrictConcaveOn ℝ (Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)) (fun z : ℝ × ℝ ↦ gain x a z.1 z.2) := by
  refine ⟨(convex_Ioi _).prod (convex_Ioi _), ?_⟩
  intro z hz w hw hne b d hb hd hbd
  have he : (z.1 / a, z.2) ≠ (w.1 / a, w.2) := by
    intro h
    obtain ⟨h₁, h₂⟩ := Prod.mk.inj h
    exact hne (Prod.ext ((div_left_inj₀ ha.ne').mp h₁) h₂)
  apply sub_pos.mp
  rw [smul_eq_mul, smul_eq_mul, gain_chord x ha hz hw hb.le hd.le hbd]
  exact mul_pos (Nat.cast_pos.mpr hn) (sub_pos.mpr
    (logBeta_strictConvex.2 (beta_mem ha hz) (beta_mem ha hw) he hb hd hbd))

end Asymptotics.GenBetaRidge
end
