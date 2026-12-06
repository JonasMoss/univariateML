module
public import Mathlib.Analysis.SpecialFunctions.Pow.Real
import Asymptotics.Special.Binet
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2PhysicalTail

/-- A physical endpoint mark is expressed in units of the full
uniform interval. For a point beyond the bounded local displacement
window, the one-sided power is bounded by an exponential with the
effective edge temperature. This bound is uniform even when the
width fraction tends to zero, and includes crossing the join
(the positive part then vanishes). -/
theorem physical_tail_bound {N w t R y d D : ℝ}
    (hN : 0<N) (hw : 0<w) (ht : 0<t) (hR : 0<R)
    (hwt : w*t≤R) (hd : -D≤d) (hy : D≤y) :
    (max (1-(y+d)/(N*w)) 0)^(N/t) ≤ exp (-(y-D)/R) := by
  have hnw := mul_pos hN hw
  have hbase : max (1-(y+d)/(N*w)) 0≤exp (-(y+d)/(N*w)) := by
    apply max_le
    · have h := add_one_le_exp (-(y+d)/(N*w))
      simpa only [neg_div,sub_eq_add_neg,add_comm] using h
    · positivity
  calc
    _ ≤ (exp (-(y+d)/(N*w)))^(N/t) :=
      rpow_le_rpow (le_max_right _ _) hbase (div_nonneg hN.le ht.le)
    _ = exp (-(y+d)/(w*t)) := by
      rw [←exp_mul]
      congr 1
      field_simp [hN.ne',hw.ne',ht.ne']
    _ ≤ exp (-(y-D)/R) := by
      apply exp_le_exp.mpr
      rw [neg_div,neg_div]
      apply neg_le_neg
      calc
        (y-D)/R ≤ (y-D)/(w*t) :=
          div_le_div_of_nonneg_left (sub_nonneg.mpr hy) (mul_pos hw ht) hwt
        _ ≤ (y+d)/(w*t) :=
          div_le_div_of_nonneg_right (by linarith) (mul_nonneg hw.le ht.le)

/-- A fixed positive inward violation cannot disappear by shrinking
one side's width fraction. The lower bound diverges as the effective
temperature tends to zero. -/
theorem hard_edge_violation {N w t s : ℝ}
    (hN : 0<N) (hw : 0<w) (ht : 0<t) (hNt : t≤N) (hs : 0<s) :
    1+s/(w*t)≤(max (1+s/(N*w)) 0)^(N/t) := by
  have hfrac : 0≤s/(N*w) := by positivity
  rw [max_eq_left (by linarith : 0≤1+s/(N*w))]
  have hp : 1≤N/t := (le_div_iff₀ ht).2 (by simpa using hNt)
  have h := one_add_mul_self_le_rpow_one_add (show -1≤s/(N*w) by linarith) hp
  have he : (N/t)*(s/(N*w))=s/(w*t) := by
    field_simp [hN.ne',hw.ne',ht.ne']
  simpa [he,mul_comm] using h

/-- Exact split of the asymmetric kernel power into its two
one-sided terms. There is no exception for an observation on the
moving join. -/
theorem split_power {w W v z : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) (hW : 0<W) (hv : 0<v) :
    ((max (-z) 0/w+max z 0/(1-w))/W)^v =
      (max (-z) 0/(w*W))^v+(max z 0/((1-w)*W))^v := by
  by_cases hz : 0≤z
  · rw [max_eq_right (neg_nonpos.mpr hz),max_eq_left hz]
    simp [zero_rpow hv.ne',div_div]
  · have hz' : z≤0 := le_of_not_ge hz
    rw [max_eq_left (neg_nonneg.mpr hz'),max_eq_right hz']
    simp [zero_rpow hv.ne',div_div]

/-- Positive effective temperature: the actual physical edge power
of a converging mark converges to the Poisson exponential kernel.
The width fraction and total temperature may both vary. -/
theorem physical_mark_limit {u w t : ℕ→ℝ} {U W T : ℝ}
    (hu : Tendsto u atTop (𝓝 U)) (hw : Tendsto w atTop (𝓝 W))
    (ht : Tendsto t atTop (𝓝 T)) (hW : 0<W) (hT : 0<T) :
    Tendsto (fun n : ℕ ↦ (max (1-u n/((n:ℝ)*w n)) 0)^((n:ℝ)/t n))
      atTop (𝓝 (exp (-U/(W*T)))) := by
  let r (n : ℕ) := -u n/((n:ℝ)*w n)
  have hr : Tendsto r atTop (𝓝 0) := by
    have h := ((hu.neg.div hw hW.ne').mul
      (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))))
    simpa [r,div_eq_mul_inv,mul_assoc,mul_left_comm,mul_comm] using h
  have hQ : Tendsto (fun n ↦ Binet.logQuot (r n)) atTop (𝓝 1) := by
    have h := (Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp hr
    simpa [Binet.logQuot_zero,Function.comp_def] using h
  have hratio := hu.neg.div (hw.mul ht) (mul_ne_zero hW.ne' hT.ne')
  have H := (Real.continuous_exp.continuousAt.tendsto.comp (hratio.mul hQ))
  simp only [mul_one,Function.comp_def] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ),hw.eventually (Ioi_mem_nhds hW),
    ht.eventually (Ioi_mem_nhds hT),hr.eventually (Ioi_mem_nhds (show (-1:ℝ)<0 by norm_num))] with n hn hWn hTn hrn
  have hN : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hWn' : 0<w n := hWn
  have hTn' : 0<t n := hTn
  have hrn' : 0<1+r n := by linarith only [show -1<r n from hrn]
  have he : log (1+r n)=r n*Binet.logQuot (r n) := by
    by_cases hz : r n=0
    · simp [hz]
    · rw [Binet.logQuot_formula hz]
      field_simp [hz]
  have hbase : 1-u n/((n:ℝ)*w n)=1+r n := by simp [r,neg_div,sub_eq_add_neg]
  rw [hbase,max_eq_left hrn'.le,rpow_def_of_pos hrn',he]
  congr 1
  dsimp [r]
  field_simp [hN.ne',hWn'.ne',hTn'.ne']
  <;> ring

#print axioms physical_mark_limit
#print axioms split_power
#print axioms hard_edge_violation
#print axioms physical_tail_bound
end Asymptotics.Rate2PhysicalTail
