module

public import Asymptotics.Families.NIGNormalConeChart
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology
namespace Asymptotics.NIGBoundaryRateTransfer

/-- Rationalized inward rate of the fixed-nuisance skew tilt profile.
This expression avoids cancellation next to the boundary. -/
theorem skew_rate_identity {a d s e : ℝ} (hd : 0<d) (he : 0<e) :
    (a-a*s/sqrt (s^2+d^2*e^2))/e^2 =
      a*d^2/(sqrt (s^2+d^2*e^2)*(sqrt (s^2+d^2*e^2)+s)) := by
  let R := sqrt (s^2+d^2*e^2)
  have hR : 0<R := by dsimp [R]; positivity
  have hR2 : R^2=s^2+d^2*e^2 := sq_sqrt (by positivity)
  have hS : |s|<R := by
    apply (sq_lt_sq₀ (abs_nonneg s) hR.le).mp
    rw [sq_abs,hR2]
    exact lt_add_of_pos_right _ (mul_pos (sq_pos_of_pos hd) (sq_pos_of_pos he))
  have hp : 0<R+s := by linarith [neg_abs_le s]
  change (a-a*s/R)/e^2=a*d^2/(R*(R+s))
  field_simp [hR.ne',hp.ne',he.ne']
  linear_combination a*hR2

/-- Pathwise transfer of a positive scaled sum limit. This proves the
rate and argmax transfer on the fixed-nuisance submodel once a stable
sum limit is supplied; it does not establish that probability limit. -/
theorem skew_rate_limit {a d s e : ℕ → ℝ} {a₀ d₀ S : ℝ}
    (ha : Tendsto a atTop (𝓝 a₀)) (hd : Tendsto d atTop (𝓝 d₀))
    (hs : Tendsto s atTop (𝓝 S)) (hS : 0<S)
    (he : Tendsto e atTop (𝓝 0))
    (hdp : ∀ n, 0<d n) (hep : ∀ n, 0<e n) :
    Tendsto (fun n ↦ (a n-a n*s n/sqrt ((s n)^2+(d n)^2*(e n)^2))/(e n)^2)
      atTop (𝓝 (a₀*d₀^2/(2*S^2))) := by
  have hR := ((hs.pow 2).add ((hd.pow 2).mul (he.pow 2))).sqrt
  have hR' : Tendsto (fun n ↦ sqrt ((s n)^2+(d n)^2*(e n)^2)) atTop (𝓝 S) := by
    simpa [sqrt_sq hS.le] using hR
  have h := (ha.mul (hd.pow 2)).div (hR'.mul (hR'.add hs)) (by positivity)
  have heq : S*(S+S)=2*S^2 := by ring
  rw [heq] at h
  apply h.congr
  intro n
  exact (skew_rate_identity (a:=a n) (s:=s n) (hdp n) (hep n)).symm

#print axioms skew_rate_identity
#print axioms skew_rate_limit
end Asymptotics.NIGBoundaryRateTransfer
end
