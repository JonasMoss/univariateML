module
public import Asymptotics.Families.Rate2TukeyContactPole
import all Asymptotics.Families.TukeyHeldScaleSelection

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2TukeyScoreEnvelope
open TukeyLambdaRegular

/-- Two-sided comparison for the squared score at the left quantile
contact, with the exact power that governs the variance threshold. -/
theorem square_envelope {l : ℝ} (hl : 1<l) (h2 : l<2) :
    ∃ δ>0,∀ u∈Ioo (0:ℝ) δ,
      ((l-1)/2)^2*u^(2*(l-2)) ≤ (jumpLogSlope l u)^2 ∧
      (jumpLogSlope l u)^2 ≤ (2*(l-1))^2*u^(2*(l-2)) := by
  have h := Rate2TukeyContactPole.left_score_pole hl h2
  have hE := h.eventually (Ioo_mem_nhds (show (l-1)/2<l-1 by linarith)
    (show l-1<2*(l-1) by linarith))
  rw [eventually_nhdsWithin_iff] at hE
  obtain ⟨s,hsub,hs⟩ := eventually_nhds_iff.mp hE
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp (hs.1.mem_nhds hs.2)
  refine ⟨δ,hδ,?_⟩
  intro u hu
  have hu0 : 0<u := hu.1
  have hsu : u∈s := hball (by simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hu0] using hu.2)
  have H := hsub u hsu (show u∈Ioi (0:ℝ) from hu0)
  have he : u^(2-l)*u^(l-2)=1 := by rw [←rpow_add hu0,show 2-l+(l-2)=0 by ring,rpow_zero]
  have hp : 0<u^(l-2) := rpow_pos_of_pos hu0 _
  have hL := mul_le_mul_of_nonneg_right H.1.le hp.le
  have hU := mul_le_mul_of_nonneg_right H.2.le hp.le
  have hEq : u^(2-l)*(-jumpLogSlope l u)*u^(l-2)= -jumpLogSlope l u := by
    calc
      _ = (u^(2-l)*u^(l-2))*(-jumpLogSlope l u) := by ring
      _ = _ := by rw [he,one_mul]
  rw [hEq] at hL hU
  have hPos : 0≤(l-1)/2*u^(l-2) := by positivity
  have hS : 0≤ -jumpLogSlope l u := hPos.trans hL
  have hp2 : (u^(l-2))^2=u^(2*(l-2)) := by
    rw [pow_two,←rpow_add hu0]; congr 1; ring
  constructor
  · have H := pow_le_pow_left₀ hPos hL 2
    rw [mul_pow,hp2,neg_sq] at H
    exact H
  · have H := pow_le_pow_left₀ hS hU 2
    rw [mul_pow,hp2,neg_sq] at H
    exact H
#print axioms square_envelope
end Asymptotics.Rate2TukeyScoreEnvelope
