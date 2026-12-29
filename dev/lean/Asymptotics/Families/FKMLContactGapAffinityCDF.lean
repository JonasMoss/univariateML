module

public import Asymptotics.Families.FKMLGlobalAffinity
public import Asymptotics.Families.FKMLFractionalDerivative
public import Asymptotics.Confine.AffinityWindow
import all Asymptotics.Families.FKMLGlobalAffinity
import all Asymptotics.Families.FKMLFractionalDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical CDF probes for the FKML contact affinity deficit, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real Asymptotics.AffinityWindow
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {p q : Chart} {t u : ℝ}

def affinityLoss (p q : Chart) :=
  1 - ∫ x, rootRatio density p q x ∂Strong.law p

theorem cdf_deficit (hp : p ∈ domain) (hq : q ∈ domain) (y : ℝ) :
    ((∫ x in Iic y, density x p) - (∫ x in Iic y, density x q))^2 ≤
      8 * affinityLoss p q := by
  let d := (∫ x in Iic y, density x p) - (∫ x in Iic y, density x q)
  let H := fun x ↦ (√(density x p) - √(density x q))^2
  have hH : Integrable H := ((sqrt_mem hp).sub (sqrt_mem hq)).integrable_sq
  have hh : Integrable (fun x ↦ density x p + density x q) :=
    (density_integrable hp).add (density_integrable hq)
  have h₁ : (∫ x in Iic y, H x) ≤ 2 * affinityLoss p q := by
    have h := integral_mono_measure (Measure.restrict_le_self (s:=Iic y) (μ:=volume))
      (ae_of_all _ fun x ↦ sq_nonneg (√(density x p) - √(density x q))) hH
    exact h.trans_eq (Strong.hellinger_identity hp hq)
  have h₂ : (∫ x in Iic y, density x p + density x q) ≤ 2 := by
    refine (integral_mono_measure (Measure.restrict_le_self (s:=Iic y) (μ:=volume))
      (ae_of_all _ fun x ↦ add_nonneg (density_nonneg hp x) (density_nonneg hq x)) hh).trans_eq ?_
    rw [integral_add (density_integrable hp) (density_integrable hq),
      density_integral hp,density_integral hq]
    norm_num
  have hle : (∫ x in Iic y, d * (density x p - density x q)) ≤
      ∫ x in Iic y, 2 * H x + d^2/4 * (density x p + density x q) := by
    apply integral_mono (((density_integrable hp).sub (density_integrable hq)).restrict.const_mul d)
      ((hH.restrict.const_mul 2).add (hh.restrict.const_mul (d^2/4)))
    intro x
    change d * (density x p - density x q) ≤ 2 * (√(density x p) - √(density x q))^2 +
      d^2/4 * (density x p + density x q)
    generalize ha : √(density x p) = a
    generalize hb : √(density x q) = b
    rw [← sq_sqrt (density_nonneg hp x),← sq_sqrt (density_nonneg hq x),ha,hb]
    nlinarith only [sq_nonneg (4*(a-b)-d*(a+b)),sq_nonneg (d*(a-b))]
  rw [integral_const_mul,integral_sub (density_integrable hp).restrict (density_integrable hq).restrict,
    integral_add (hH.restrict.const_mul 2) (hh.restrict.const_mul (d^2/4)),
    integral_const_mul,integral_const_mul] at hle
  change d^2 ≤ _
  change d*d ≤ _ at hle
  linarith only [hle,h₁,mul_le_mul_of_nonneg_left h₂ (sq_nonneg d)]

def cdfProbe (t u : ℝ) (q : Chart) := cdfGap 1 t (physical q u)

theorem cdfProbe_deriv (hd : DifferentiableAt ℝ (fun q ↦ physical q u) (trueParam 1 t))
    (hu : u ∈ Ioo (0:ℝ) 1) :
    HasFDerivAt (cdfProbe t u) ((jac 1 t u)⁻¹ •
      fderiv ℝ (fun q ↦ physical q u) (trueParam 1 t)) (trueParam 1 t) := by
  have h := cdfGap_deriv one_pos t hu
  rw [← true_gap one_pos] at h
  exact h.comp_hasFDerivAt (f:=fun q ↦ physical q u) (trueParam 1 t) hd.hasFDerivAt

theorem cdfProbe_bound (hp : trueParam 1 t ∈ domain)
    (hd : DifferentiableAt ℝ (fun q ↦ physical q u) (trueParam 1 t))
    (hu : u ∈ Ioo (0:ℝ) 1) :
    ∀ᶠ q in 𝓝 (trueParam 1 t), q ∈ domain →
      (cdfProbe t u q - cdfProbe t u (trueParam 1 t))^2 ≤ 8 * affinityLoss (trueParam 1 t) q := by
  have hi := local_inverse one_pos t hu (Ioo_mem_nhds hu.1 hu.2)
  rw [← true_gap one_pos] at hi
  filter_upwards [hd.continuousAt.eventually hi] with q h hq
  obtain ⟨hv,he⟩ := h
  have hh := density_cdf hp hv
  rw [true_gap one_pos,he] at hh
  have hb := cdf_deficit hp hq (physical q u)
  rw [hh,density_cdf hq hu] at hb
  unfold cdfProbe cdfGap
  rw [true_gap one_pos,gap_cdf_eq one_pos t hu]
  exact hb

end Asymptotics.FKMLContact
