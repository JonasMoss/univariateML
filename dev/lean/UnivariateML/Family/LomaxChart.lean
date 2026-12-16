module

public import UnivariateML.Family.LomaxScale
public import UnivariateML.Generic.LocalSection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Prescribing Lomax profile heights and scores

A chart gives a differentiable choice of a sample and rates as the heights
and scores vary locally. The rates are in descending order. Each fixed
witness rate lies below its candidate and above every later candidate.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open Real Lomax LomaxTwoPoint LomaxExpand Filter Topology

noncomputable section

abbrev Target (k : ℕ) := Fin k → ℝ × ℝ

variable {n k : ℕ}

structure Chart (n k : ℕ) where
  hn : 0 < n
  x : Target k → Fin n → ℝ
  r : Target k → Fin k → ℝ
  v : Fin k → ℝ
  xs : ContDiffAt ℝ 1 x 0
  rs : ContDiffAt ℝ 1 r 0
  valid : ∀ᶠ y in 𝓝 (0 : Target k), (∀ i, 0 < x y i) ∧
    (Finset.univ.image (x y)).card = k + 1 ∧ ∀ i, residual (x y) (r y i) = y i
  sep : ∀ i, 0 < v i ∧ v i < r 0 i
  ord : ∀ i j, i < j → r 0 j < v i
  low : ∀ i, F (x 0) (v i) < 0

theorem Chart.pos (a : Chart n k) : ∀ i, 0 < a.x 0 i := a.valid.self_of_nhds.1

theorem Chart.rpos (a : Chart n k) (i : Fin k) : 0 < a.r 0 i :=
  (a.sep i).1.trans (a.sep i).2

theorem old_eq (hn : 0 < n) (N : ℕ) (x : Fin n → ℝ) (h r : ℝ) :
    old (path N) x h r = residual (grow N x (tiny (path N) h)) r := by
  have hm := avg_grow hn N x (tiny (path N) h) id
  simp only [id_eq] at hm
  unfold old residual F Ar U mean
  rw [hm, avg_grow hn N x _ (fun t ↦ log (1 + r * t)),
    avg_grow hn N x _ (fun t ↦ (1 + r * t)⁻¹)]
  rfl

@[simp] theorem old_zero (x : Fin n → ℝ) (h r : ℝ) :
    old 0 x h r = residual x r := by
  simp [old, mean, residual, F]

theorem path_tendsto : Tendsto path atTop (𝓝 0) := by
  have h : Tendsto (fun N : ℕ ↦ (N : ℝ) + 1) atTop atTop :=
    tendsto_natCast_atTop_atTop.atTop_add (tendsto_const_nhds (x := (1 : ℝ)))
  have hl := tendsto_log_atTop.comp h
  have hd := isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp hl
  simp only [Function.comp_def, id_eq, div_eq_inv_mul] at hd
  exact h.inv_tendsto_atTop.prodMk_nhds (hl.inv_tendsto_atTop.prodMk_nhds hd)

theorem tiny_pos {N : ℕ} (hN : 0 < N) {h : ℝ} (hc : (path N).1 < c (path N) h) :
    0 < tiny (path N) h := by
  have hε : 0 < (path N).1 := by simp only [path]; positivity
  have hu : 0 < (path N).2.1 :=
    inv_pos.mpr (log_pos (lt_add_of_pos_left _ (by positivity)))
  exact expNegInvGlue.pos_of_pos (div_pos (mul_pos hε hu) (hε.trans hc))

theorem w_pos {N : ℕ} (hN : 0 < N) {h b : ℝ} (hb : 0 < b)
    (hc : (path N).1 < c (path N) h) : 0 < w (path N) h b := by
  have hε : 0 < (path N).1 := by simp only [path]; positivity
  have hu : 0 < (path N).2.1 :=
    inv_pos.mpr (log_pos (lt_add_of_pos_left _ (by positivity)))
  exact div_pos (mul_pos (mul_pos (tiny_pos hN hc) hu) hb) (hε.trans hc)

end

end UnivariateML.LomaxScale
