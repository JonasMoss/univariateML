module

public import Asymptotics.Families.ParetoClanUnitEndpointProfile
public import Asymptotics.Families.ParetoClanConditionalUnitContrast

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.ParetoClanUnitJointContrast
local notation "V" => GB2.Parameter

noncomputable def smooth (q : V) (d : ℝ) :=
  log (1+(q 3)^(-(q 0))*d^(q 0))

noncomputable def edgeConst (q : V) :=
  log (ParetoClanEdge.coefficient (q 3) (q 0) (q 1) (q 2))

noncomputable def edgeDelta (q : V) := q 0*q 1-1

noncomputable def physicalLog (q : V) (d : ℝ) :=
  log (ParetoClanMoving.density 0 (q 3) (q 0) (q 1) (q 2) d)

theorem physicalLog_eq {q : V} (hq : q∈GB2.domain) {d : ℝ} (hd : 0<d) :
    physicalLog q d=edgeConst q+edgeDelta q*log d-(q 1+q 2)*smooth q d := by
  unfold physicalLog edgeConst edgeDelta smooth
  rw [ParetoClanEdge.positive_gap_formula hq.2.2.2 hd,sub_zero]
  have hC : 0<ParetoClanEdge.coefficient (q 3) (q 0) (q 1) (q 2) := exp_pos _
  have hbase : 0<1+(q 3)^(-(q 0))*d^(q 0) := by positivity [hq.2.2.2]
  rw [log_div (mul_pos hC (rpow_pos_of_pos hd _)).ne' (rpow_pos_of_pos hbase _).ne',
    log_mul hC.ne' (rpow_pos_of_pos hd _).ne',log_rpow hd,log_rpow hbase]
  ring

theorem smooth_nonneg {q : V} (hq : q∈GB2.domain) {d : ℝ} (hd : 0≤d) :
    0≤smooth q d := by
  unfold smooth
  exact log_nonneg (by linarith [mul_nonneg (rpow_nonneg hq.2.2.2.le (-(q 0))) (rpow_nonneg hd (q 0))])

theorem smooth_mono {q : V} (hq : q∈GB2.domain) {x y : ℝ} (hx : 0<x) (hxy : x≤y) :
    smooth q x≤smooth q y := by
  unfold smooth
  exact log_le_log (by positivity [hq.2.2.2]) (add_le_add_right
    (mul_le_mul_of_nonneg_left (rpow_le_rpow hx.le hxy hq.1.le) (rpow_nonneg hq.2.2.2.le _)) _)

theorem smooth_shift_bound {q : V} (hq : q∈GB2.domain) {x y : ℝ} (hx : 0<x) (hxy : x≤y) :
    smooth q y-smooth q x≤q 0*(log y-log x) := by
  have hy := hx.trans_le hxy
  let a := (q 3)^(-(q 0))
  let R := (y/x)^(q 0)
  have hR : 1≤R := one_le_rpow ((le_div_iff₀ hx).mpr (by simpa using hxy)) hq.1.le
  have he : R*x^(q 0)=y^(q 0) := by
    dsimp [R]
    rw [div_rpow hy.le hx.le,div_mul_cancel₀ _ (rpow_pos_of_pos hx _).ne']
  have hA : 1+a*y^(q 0)≤R*(1+a*x^(q 0)) := by
    rw [mul_add,mul_one,show R*(a*x^(q 0))=a*(R*x^(q 0)) by ring,he]
    linarith
  have hB : 0<1+a*y^(q 0) := by positivity [hq.2.2.2]
  have hC : 0<1+a*x^(q 0) := by positivity [hq.2.2.2]
  have H := log_le_log hB hA
  rw [log_mul (by linarith : R≠0) hC.ne'] at H
  have hlog : log R=q 0*(log y-log x) := by
    dsimp [R]
    rw [log_rpow (div_pos hy hx),log_div hy.ne' hx.ne']
  rw [hlog] at H
  change log (1+a*y^(q 0))-log (1+a*x^(q 0))≤_
  linarith

noncomputable def retained (q : V) {n : ℕ} (d : Fin n→ℝ) (j : Fin n) :=
  ∑ i∈Finset.univ.erase j,physicalLog q (d i)

noncomputable def full (q : V) {n : ℕ} (d : Fin n→ℝ) (t : ℝ) :=
  ∑ i : Fin n,physicalLog q (d i+t)

/-- The exact profile identity isolates the one undeleted singular
observation and the smooth loss. -/
theorem full_identity {q : V} (hq : q∈GB2.domain) {n : ℕ} (d : Fin n→ℝ) (j : Fin n)
    (hj : d j=0) (hd : ∀ i,i≠j→0<d i) {t : ℝ} (ht : 0<t) :
    full q d t=retained q d j+edgeConst q+edgeDelta q*log t+
      edgeDelta q*(∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i)))-
      (q 1+q 2)*(smooth q t+∑ i∈Finset.univ.erase j,(smooth q (d i+t)-smooth q (d i))) := by
  have hsum := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ physicalLog q (d i+t)) (Finset.mem_univ j)
  unfold full retained
  rw [← hsum,hj,zero_add,physicalLog_eq hq ht]
  have H : (∑ i∈Finset.univ.erase j,physicalLog q (d i+t))=
      (∑ i∈Finset.univ.erase j,(physicalLog q (d i)+
        edgeDelta q*(log (d i+t)-log (d i))-(q 1+q 2)*(smooth q (d i+t)-smooth q (d i)))) := by
    apply Finset.sum_congr rfl
    intro i hi
    have hi' := hd i (Finset.mem_erase.mp hi).1
    rw [physicalLog_eq hq (add_pos hi' ht),physicalLog_eq hq hi']
    ring
  rw [H,Finset.sum_sub_distrib,Finset.sum_add_distrib,mul_add,Finset.mul_sum,Finset.mul_sum]
  ring

/-- An upper contrast bound valid down to arbitrarily small contact
clearance. The dropped smooth term is nonnegative. -/
theorem full_upper {q : V} (hq : q∈GB2.domain) (hδ : 0≤edgeDelta q)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) (hj : d j=0) (hd : ∀ i,i≠j→0<d i)
    {t T : ℝ} (ht : 0<t) (htT : t≤T) (hT : T≤1) :
    full q d t≤retained q d j+edgeConst q+
      edgeDelta q*(∑ i∈Finset.univ.erase j,(log (d i+T)-log (d i))) := by
  rw [full_identity hq d j hj hd ht]
  have hlogs : (∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i)))≤
      ∑ i∈Finset.univ.erase j,(log (d i+T)-log (d i)) := by
    apply Finset.sum_le_sum
    intro i hi
    exact sub_le_sub_right (log_le_log (add_pos (hd i (Finset.mem_erase.mp hi).1) ht) (by linarith)) _
  have hsm : 0≤smooth q t+∑ i∈Finset.univ.erase j,(smooth q (d i+t)-smooth q (d i)) :=
    add_nonneg (smooth_nonneg hq ht.le) (Finset.sum_nonneg fun i hi ↦ sub_nonneg.mpr
      (smooth_mono hq (hd i (Finset.mem_erase.mp hi).1) (by linarith)))
  linarith [mul_nonpos_of_nonneg_of_nonpos hδ (log_nonpos ht.le (htT.trans hT)),
    mul_le_mul_of_nonneg_left hlogs hδ,mul_nonneg (add_nonneg hq.2.1.le hq.2.2.1.le) hsm]

/-- At a small positive clearance the only adverse extra terms are the
contact log and a smooth loss controlled by the retained log shift. -/
theorem full_lower {q : V} (hq : q∈GB2.domain) (hδ : 0≤edgeDelta q)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) (hj : d j=0) (hd : ∀ i,i≠j→0<d i)
    {t : ℝ} (ht : 0<t) :
    retained q d j+edgeConst q+edgeDelta q*log t-
      (q 1+q 2)*(smooth q t+q 0*(∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i))))≤full q d t := by
  rw [full_identity hq d j hj hd ht]
  have hlogs : 0≤∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i)) :=
    Finset.sum_nonneg fun i hi ↦ sub_nonneg.mpr (log_le_log (hd i (Finset.mem_erase.mp hi).1) (by linarith))
  have hsm : (∑ i∈Finset.univ.erase j,(smooth q (d i+t)-smooth q (d i)))≤
      q 0*(∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i))) := by
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun i hi ↦ smooth_shift_bound hq (hd i (Finset.mem_erase.mp hi).1) (by linarith)
  linarith [mul_nonneg hδ hlogs,mul_le_mul_of_nonneg_left
    (add_le_add_left hsm (smooth q t)) (add_nonneg hq.2.1.le hq.2.2.1.le)]

end Asymptotics.ParetoClanUnitJointContrast
