module

public import Asymptotics.Families.GB2EdgeAxisFlags
public import Asymptotics.Families.GB2EdgeGammaSum
public import Asymptotics.Families.GB2EdgeSeries
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Three moment equations for stationary gamma-axis winners

In coordinates given by the contact in width units and the reciprocal
width, a gamma-axis trial has a linear contact reward less a sum of
exponentials. Tangential stationarity supplies two moment equations.
A zero inward secant limit supplies the remaining quadratic equation.

## Deviations

The statement is a necessary condition on an arrival path. Excluding
such paths almost surely is a separate argument.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def gammaC := area (penalty 1 0)

private def objective (E : Path) (a t : ℝ) :=
  (a + gammaC) / t - ∑' i, v E a t i

private theorem objective_eq (E : Path) (a t : ℝ) :
    objective E a t = score E (1 / t) 1 0 a := by
  unfold objective score gammaC
  rw [one_div, inv_mul_eq_div]
  congr 1
  apply tsum_congr
  intro i
  simp [v, penalty, div_inv_eq_mul, neg_sub]

private theorem tangency {E : Path} {a t : ℝ} (ht : 0 < t)
    (hm : ∀ b s, 0 < s → objective E b s ≤ objective E a t)
    (hv : Summable (v E a t))
    (hg : Summable (fun i ↦ (E i - E 0) * v E a t i))
    (hd : HasDerivAt (fun s ↦ ∑' i, v E a s i) (-(∑' i, (E i - E 0) * v E a t i)) t) :
    (∑' i, v E a t i) = 1 / t ∧
    (∑' i, v E a t i * log (v E a t i)) = -gammaC / t := by
  have ha : IsLocalMax (fun b ↦ objective E b t) a := .of_forall fun b ↦ hm b t ht
  have htm : IsLocalMax (objective E a) t := by
    filter_upwards [lt_mem_nhds ht] with s hs
    exact hm a s hs
  have hs : HasDerivAt (fun b ↦ ∑' i, v E b t i) (∑' i, v E a t i) a := by
    have he (b : ℝ) : (∑' i, v E b t i) = exp b * ∑' i, exp (-((E i - E 0)*t)) := by
      simp only [v, sub_eq_add_neg, exp_add, tsum_mul_left]
    simp_rw [he]
    exact (hasDerivAt_exp a).mul_const _
  have hfirst : (∑' i, v E a t i) = 1 / t :=
    (sub_eq_zero.mp (ha.hasDerivAt_eq_zero
      ((((hasDerivAt_id' a).add_const gammaC).div_const t).sub hs))).symm
  have hsecond : (∑' i, (E i - E 0) * v E a t i) = (a + gammaC) / t ^ 2 := by
    have h := htm.hasDerivAt_eq_zero
      (((hasDerivAt_const t (a + gammaC)).div (hasDerivAt_id' t) ht.ne').sub hd)
    simp only [zero_mul, mul_one, zero_sub, neg_div] at h
    linarith
  refine ⟨hfirst,?_⟩
  have he (i : ℕ) : v E a t i * log (v E a t i) =
      a * v E a t i - t * ((E i - E 0) * v E a t i) := by
    unfold v
    rw [log_exp]
    ring
  simp_rw [he]
  rw [(hv.mul_left a).tsum_sub (hg.mul_left t), tsum_mul_left, tsum_mul_left, hfirst, hsecond]
  field_simp
  ring

private theorem second_moment {E : Path} {w a : ℝ} (hw : 0 < w)
    (hs : inward E w (w * a) = 0)
    (hv : Summable (v E a (1 / w)))
    (hv2 : Summable (fun i ↦ (v E a (1 / w) i) ^ 2))
    (hfirst : (∑' i, v E a (1 / w) i) = 1 / (1 / w)) :
    (∑' i, (v E a (1 / w) i) ^ 2) = 1 / (1 / w) := by
  have he (i : ℕ) : gammaV E w (w * a) i = v E a (1 / w) i := by
    unfold gammaV v
    congr 1
    field_simp
    ring
  unfold inward at hs
  simp_rw [he] at hs
  rw [tsum_div_const, hv.tsum_add (hv2.div_const 2), tsum_div_const, hfirst] at hs
  rw [one_div_one_div] at hs ⊢
  have h := (div_eq_iff hw.ne').mp (show
      (w + (∑' i, (v E a (1 / w) i) ^ 2) / 2) / w = 3 / 2 by linarith only [hs])
  linarith only [h]

theorem moment_eq {E : Path} {q : Trial} (h : Arrival E) (hk : q.k = 0)
    (hq : Wins (limit E) (some q)) (hs : inward E q.w (q.w * q.b) = 0) :
    let a := q.b
    let t := 1 / q.w
    (∑' i, v E a t i) = 1 / t ∧ (∑' i, (v E a t i) ^ 2) = 1 / t ∧
      (∑' i, v E a t i * log (v E a t i)) = -gammaC / t := by
  have hu : q.u = 1 := by simpa only [hk, add_zero] using q.unit
  have ht := one_div_pos.mpr q.pos
  have hm (b s : ℝ) (hpos : 0 < s) : objective E b s ≤ objective E q.b (1 / q.w) := by
    rw [objective_eq, objective_eq, one_div_one_div]
    have hh := hq (some ⟨1 / s,1,0,b,one_div_pos.mpr hpos,zero_le_one,le_rfl,add_zero _⟩)
    simpa only [limit, hu, hk] using hh
  have hv := v_summable h q.b ht
  obtain ⟨hfirst,hlog⟩ := tangency ht hm hv (v_gap_summable h q.b ht) (v_hasDerivAt h q.b ht)
  exact ⟨hfirst,second_moment q.pos hs hv (v_sq_summable h q.b ht) hfirst,hlog⟩

end
end Asymptotics.GB2Edge
end
