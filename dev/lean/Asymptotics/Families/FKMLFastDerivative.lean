module

public import Asymptotics.Families.FKMLRegularTaylor
import all Asymptotics.Families.FKMLMixedScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast shape derivative at a fixed observation

## Deviations
Issue #114. Positive fast shape, interior probability. The trajectory
of the probability is given by its implicit derivative.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def fastH (a r u : ℝ) :=
  let P := u ^ (a - 1)
  let D := P + (1 - u) ^ (r - 1)
  let Dp := (a - 1) * u ^ (a - 2) - (r - 1) * (1 - u) ^ (r - 2)
  let Dpp := (a - 1) * (a - 2) * u ^ (a - 3) + (r - 1) * (r - 2) * (1 - u) ^ (r - 3)
  2 * leftScore a r u ^ 2 - (P * log u / D) ^ 2 - P * log u ^ 2 / D +
    2 * u ^ (a - 2) * (1 + (a - 1) * log u) * velocity a u / D ^ 2 -
    Dpp * velocity a u ^ 2 / D ^ 3 + Dp * acceleration a u / D ^ 2

variable {a r u : ℝ}

theorem fast_velocity (ha : 0 < a) (hp : u ∈ Ioo (0 : ℝ) 1) :
    velocity a u = 1 / a ^ 2 + u ^ a * log u / a - u ^ a / a ^ 2 :=
  vel ha hp

theorem fast_acceleration (ha : 0 < a) (hp : u ∈ Ioo (0 : ℝ) 1) :
    acceleration a u = -2 / a ^ 3 + u ^ a * log u ^ 2 / a -
      2 * u ^ a * log u / a ^ 2 + 2 * u ^ a / a ^ 3 := by
  have i := hasDerivAt_id' a
  have p := i.const_rpow hp.1
  have hsq : ((fun x : ℝ ↦ x) ^ 2) a ≠ 0 := by simp only [Pi.pow_apply]; positivity
  have h := (((hasDerivAt_const a (1 : ℝ)).div (i.pow 2) hsq).add
    ((p.mul_const (log u)).div i ha.ne')).sub (p.div (i.pow 2) hsq)
  have he := (velocity_shape_deriv ⟨hp.1, hp.2.le⟩ a).unique (h.congr_of_eventuallyEq (by
    filter_upwards [lt_mem_nhds ha] with t ht
    exact vel ht hp))
  simp only [Pi.pow_apply] at he
  rw [he]
  field_simp
  ring

theorem continuousAt_velocity (ha : 0 < a) (hp : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ velocity z.1 z.2) (a, u) := by
  have hx := hp.1
  have hpow : ContinuousAt (fun z : ℝ × ℝ ↦ z.2 ^ z.1) (a, u) :=
    continuousAt_snd.rpow continuousAt_fst (Or.inl hx.ne')
  refine ContinuousAt.congr (f := fun z : ℝ × ℝ ↦ 1 / z.1 ^ 2 + z.2 ^ z.1 * log z.2 / z.1 -
    z.2 ^ z.1 / z.1 ^ 2) (by fun_prop (disch := first | positivity | exact hx.ne')) ?_
  filter_upwards [prod_mem_nhds (lt_mem_nhds ha) (Ioo_mem_nhds hp.1 hp.2)] with z hz
  exact (vel hz.1 hz.2).symm

theorem continuousAt_acceleration (ha : 0 < a) (hp : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ acceleration z.1 z.2) (a, u) := by
  have hx := hp.1
  have hpow : ContinuousAt (fun z : ℝ × ℝ ↦ z.2 ^ z.1) (a, u) :=
    continuousAt_snd.rpow continuousAt_fst (Or.inl hx.ne')
  refine ContinuousAt.congr (f := fun z : ℝ × ℝ ↦ -2 / z.1 ^ 3 + z.2 ^ z.1 * log z.2 ^ 2 / z.1 -
    2 * z.2 ^ z.1 * log z.2 / z.1 ^ 2 + 2 * z.2 ^ z.1 / z.1 ^ 3)
    (by fun_prop (disch := first | positivity | exact hx.ne')) ?_
  filter_upwards [prod_mem_nhds (lt_mem_nhds ha) (Ioo_mem_nhds hp.1 hp.2)] with z hz
  exact (fast_acceleration hz.1 hz.2).symm

private theorem velocity_path {p : ℝ → ℝ} {v : ℝ}
    (ha : 0 < a) (hp : p a ∈ Ioo (0 : ℝ) 1) (hd : HasDerivAt p v a) :
    HasDerivAt (fun z ↦ velocity z (p z))
      (acceleration a (p a) + p a ^ (a - 1) * log (p a) * v) a := by
  have i := hasDerivAt_id' a
  have hsq : ((fun x : ℝ ↦ x) ^ 2) a ≠ 0 := by simp only [Pi.pow_apply]; positivity
  have m := hd.rpow i hp.1
  have h := (((hasDerivAt_const a (1 : ℝ)).div (i.pow 2) hsq).add
    ((m.mul (hd.log hp.1.ne')).div i ha.ne')).sub (m.div (i.pow 2) hsq)
  have he : (fun z ↦ velocity z (p z)) =ᶠ[𝓝 a]
      (fun z ↦ 1 / z ^ 2 + p z ^ z * log (p z) / z - p z ^ z / z ^ 2) := by
    filter_upwards [lt_mem_nhds ha,
      hd.continuousAt.eventually (Ioo_mem_nhds hp.1 hp.2)] with z hz hz'
    exact vel hz hz'
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert h using 1
  simp only [Pi.pow_apply, Pi.mul_apply, fast_acceleration ha hp, rpow_sub_one hp.1.ne']
  have hp0 := hp.1
  field_simp
  ring

private theorem assemble {D B J V : ℝ → ℝ} {F K A G : ℝ}
    (hD : 0 < D a)
    (dD : HasDerivAt D (B a + J a * (-V a / D a)) a)
    (dB : HasDerivAt B (G + F * (-V a / D a)) a)
    (dJ : HasDerivAt J (F + K * (-V a / D a)) a)
    (dV : HasDerivAt V (A + B a * (-V a / D a)) a) :
    HasDerivAt (fun t ↦ -B t / D t + V t * J t / D t ^ 2)
      (2 * (-B a / D a + V a * J a / D a ^ 2) ^ 2 - (B a / D a) ^ 2 -
        G / D a + 2 * F * V a / D a ^ 2 - K * V a ^ 2 / D a ^ 3 + J a * A / D a ^ 2) a := by
  have hsq : (D ^ 2) a ≠ 0 := by simp only [Pi.pow_apply]; positivity
  convert (dB.neg.div dD hD.ne').add ((dV.mul dJ).div (dD.pow 2) hsq) using 1
  simp only [Pi.pow_apply, Pi.neg_apply, Pi.mul_apply]
  field_simp
  ring

private theorem score_eq (a r u : ℝ) :
    leftScore a r u =
      -(u ^ (a - 1) * log u) / (u ^ (a - 1) + (1 - u) ^ (r - 1)) +
      velocity a u * ((a - 1) * u ^ (a - 2) - (r - 1) * (1 - u) ^ (r - 2)) /
        (u ^ (a - 1) + (1 - u) ^ (r - 1)) ^ 2 := by
  unfold leftScore displacement locationScore contribution
  rw [sub_sub_cancel, add_comm ((1-u)^(r-1))]
  simp only [div_eq_mul_inv]
  ring

/-- Vary the fast shape at a fixed observation. The probability
moves at the negative quantile velocity divided by its Jacobian. -/
theorem fastH_deriv {p : ℝ → ℝ} (ha : 0 < a) (hp : p a ∈ Ioo (0 : ℝ) 1)
    (hd : HasDerivAt p (-velocity a (p a) / (p a ^ (a - 1) + (1 - p a) ^ (r - 1))) a) :
    HasDerivAt (fun z ↦ leftScore z r (p z)) (fastH a r (p a)) a := by
  let D := fun z ↦ p z ^ (z - 1) + (1 - p z) ^ (r - 1)
  let J := fun z ↦ (z - 1) * p z ^ (z - 2) - (r - 1) * (1 - p z) ^ (r - 2)
  let V := fun z ↦ velocity z (p z)
  let B := fun z ↦ p z ^ (z - 1) * log (p z)
  let F := p a ^ (a - 2) * (1 + (a - 1) * log (p a))
  let K := (a - 1) * (a - 2) * p a ^ (a - 3) + (r - 1) * (r - 2) * (1 - p a) ^ (r - 3)
  let G := p a ^ (a - 1) * log (p a) ^ 2
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hD : 0 < D a := by unfold D; positivity
  have i := hasDerivAt_id' a
  have hP := hd.rpow (i.sub_const 1) hx
  have dD : HasDerivAt D (B a + J a * (-V a / D a)) a := by
    convert hP.add ((hd.const_sub 1).rpow_const (p := r-1) (.inl hy.ne')) using 1
    simp only [B, J, D, V, show a - 1 - 1 = a - 2 by ring, show r - 1 - 1 = r - 2 by ring]
    ring
  have dB : HasDerivAt B (G + F * (-V a / D a)) a := by
    convert hP.mul (hd.log hx.ne') using 1
    simp only [G, F, V, D, show a - 1 - 1 = a - 2 by ring]
    rw [show p a ^ (a - 2) = p a ^ (a - 1) / p a by
      rw [← rpow_sub_one hx.ne', show a - 1 - 1 = a - 2 by ring]]
    ring
  have dJ : HasDerivAt J (F + K * (-V a / D a)) a := by
    convert ((i.sub_const 1).mul (hd.rpow (i.sub_const 2) hx)).sub
      (((hd.const_sub 1).rpow_const (p := r-2) (.inl hy.ne')).const_mul (r-1)) using 1
    simp only [F, K, V, D, show a - 2 - 1 = a - 3 by ring, show r - 2 - 1 = r - 3 by ring]
    ring
  have h := assemble hD dD dB dJ (velocity_path ha hp hd)
  simp only [fastH, score_eq]
  convert h using 1
  dsimp only [B, D, V, J, F, G, K]
  ring

end Asymptotics.FKMLMixed
