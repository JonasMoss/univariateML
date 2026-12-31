module

public import UnivariateML.Family.Beta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two-corner beta certificates

Clamp an optimum to the rectangle. Concavity makes the derivative toward
the optimum nonnegative. Digamma monotonicity propagates each corner sign
along its face, so any nonzero displacement makes that derivative negative.

## Deviations

The result localizes an existing optimum. A held coordinate must already
lie in its given interval. Only strict signs certify free coordinates.
-/

@[expose] public section
noncomputable section
namespace UnivariateML.Beta
open Real Set Filter
open scoped Topology
variable {n : ℕ}

def score (u a b : ℝ) := Gamma.digamma (a + b) - Gamma.digamma a + u

private theorem direction (x : Fin n → ℝ) (hn : 0 < n) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (r s : ℝ) :
    HasDerivAt (fun t ↦ logLik x (a + t * r, b + t * s))
      (n * (r * score (Gamma.avgLog x) a b +
        s * score (Gamma.avgLog (fun i ↦ 1 - x i)) b a)) 0 := by
  let A := fun t : ℝ ↦ a + t * r
  let B := fun t : ℝ ↦ b + t * s
  have da : HasDerivAt A r 0 := by
    unfold A
    simpa using ((hasDerivAt_id' (0:ℝ)).mul_const r).const_add a
  have db : HasDerivAt B s 0 := by
    unfold B
    simpa using ((hasDerivAt_id' (0:ℝ)).mul_const s).const_add b
  have pa : 0 < A 0 := by simpa [A]
  have pb : 0 < B 0 := by simpa [B]
  have d := (((da.sub_const 1).mul_const (∑ i, log (x i))).add
    ((db.sub_const 1).mul_const (∑ i, log (1 - x i)))).sub
    ((((Gamma.hasDerivAt_logGamma pa).comp 0 da).add
      ((Gamma.hasDerivAt_logGamma pb).comp 0 db) |>.sub
      ((Gamma.hasDerivAt_logGamma (add_pos pa pb)).comp 0 (da.add db))).const_mul (n:ℝ))
  convert d.congr_of_eventuallyEq (f₁ := fun t ↦ logLik x (A t,B t)) ?_ using 1
  · have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    simp only [score, Gamma.avgLog, Gamma.avg, A, B, zero_mul, add_zero, add_comm b a]
    field_simp
    ring
  · filter_upwards [da.continuousAt.eventually (lt_mem_nhds pa),
      db.continuousAt.eventually (lt_mem_nhds pb)] with t ht hu
    have ha' := Real.Gamma_pos_of_pos (show 0 < A t from ht)
    have hb' := Real.Gamma_pos_of_pos (show 0 < B t from hu)
    simp only [logLik, logBeta, normalizer, Function.comp_apply, Pi.add_apply, Pi.sub_apply,
      log_div (mul_pos ha' hb').ne' (Real.Gamma_pos_of_pos (add_pos ht hu)).ne',
      log_mul ha'.ne' hb'.ne']

def clip (l h a : ℝ) := max l (min h a)

private theorem inside {l h : ℝ} (lh : l ≤ h) (a : ℝ) : clip l h a ∈ Icc l h :=
  ⟨le_max_left .., max_le lh (min_le_left ..)⟩

def Axis (u l h v w a : ℝ) :=
  a ∈ Icc l h ∨ (0 < score u l v ∧ score u h w < 0)

private theorem charge {u l h v w a b : ℝ} (hl : 0 < l) (hv : 0 < v)
    (lh : l ≤ h) (hb : b ∈ Icc v w) (ok : Axis u l h v w a) :
    let d := (a - clip l h a) * score u (clip l h a) b
    d ≤ 0 ∧ (0 ≤ d → a ∈ Icc l h) := by
  by_cases hx : a ∈ Icc l h
  · simp [clip, min_eq_right hx.2, max_eq_right hx.1, hx]
  obtain ⟨lo, hi⟩ := Or.resolve_left ok hx
  have mono := Gamma.digamma_strictMono.monotoneOn
  have bp := hv.trans_le hb.1
  rcases lt_or_ge a l with al | al
  · have m := mono (show l + v ∈ Ioi (0:ℝ) from add_pos hl hv)
      (add_pos hl bp) (add_le_add_right hb.1 l)
    have p : 0 < score u l b := by unfold score at *; linarith
    have d := mul_neg_of_neg_of_pos (sub_neg.mpr al) p
    simp only [clip, min_eq_right (al.le.trans lh), max_eq_left al.le]
    exact ⟨d.le, fun hd ↦ (d.not_ge hd).elim⟩
  · have ah : h < a := lt_of_not_ge fun le ↦ hx ⟨al, le⟩
    have hp := hl.trans_le lh
    have m := mono (show h + b ∈ Ioi (0:ℝ) from add_pos hp bp)
      (add_pos hp (bp.trans_le hb.2)) (add_le_add_right hb.2 h)
    have p : score u h b < 0 := by unfold score at *; linarith
    have d := mul_neg_of_pos_of_neg (sub_pos.mpr ah) p
    simp only [clip, min_eq_left ah.le, max_eq_right lh]
    exact ⟨d.le, fun hd ↦ (d.not_ge hd).elim⟩

theorem rectangle {x : Fin n → ℝ} (hn : 0 < n) {l h v w a b : ℝ}
    (hl : 0 < l) (hv : 0 < v) (lh : l ≤ h) (vw : v ≤ w)
    (hp : (a, b) ∈ domain)
    (ha : Axis (Gamma.avgLog x) l h v w a)
    (hb : Axis (Gamma.avgLog (fun i ↦ 1 - x i)) v w l h b)
    (hm : logLik x (clip l h a, clip v w b) ≤ logLik x (a, b)) :
    a ∈ Icc l h ∧ b ∈ Icc v w := by
  let c := clip l h a
  let d := clip v w b
  have hc : 0 < c := hl.trans_le (inside lh a).1
  have hd : 0 < d := hv.trans_le (inside vw b).1
  have ht := (direction x hn hc hd (a - c) (b - d)).tendsto_slope_zero_right
  have pos := ge_of_tendsto ht (b := 0) (by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (gt_mem_nhds zero_lt_one)] with t (ht : 0 < t) (ht' : t < 1)
    simp only [smul_eq_mul, zero_add, zero_mul, add_zero]
    apply mul_nonneg (inv_nonneg.mpr ht.le)
    apply sub_nonneg.mpr
    have hq := (logLik_strictConcave hn x).concaveOn.2
      (show (c, d) ∈ domain from ⟨hc, hd⟩) hp (sub_nonneg.mpr ht'.le) ht.le (by ring)
    rw [show (1 - t) • (c, d) + t • (a, b) = (c + t * (a - c), d + t * (b - d)) by
      ext <;> simp <;> ring] at hq
    simp only [smul_eq_mul] at hq
    apply le_trans _ hq
    change logLik x (c, d) ≤ logLik x (a, b) at hm
    nlinarith [mul_le_mul_of_nonneg_left hm ht.le])
  have hsum := nonneg_of_mul_nonneg_right pos (show (0:ℝ) < n by exact_mod_cast hn)
  have A := charge hl hv lh (inside vw b) ha
  have B := charge hv hl vw (inside lh a) hb
  dsimp [c, d] at hsum
  exact ⟨A.2 (by linarith [B.1]), B.2 (by linarith [A.1])⟩

end UnivariateML.Beta
