module

public import Asymptotics.Families.Ged
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.Ged

/-- A single observation in the local edge window has a nontrivial
soft-kernel loss. The parameter tau is n divided by the fitted shape;
u is the signed standardized edge displacement multiplied by n.
This limit is not the hard-support uniform likelihood. -/
theorem soft_edge_power (u tau : ℝ) (htau : 0<tau) :
    Tendsto (fun n : ℕ ↦ (1+u/(n:ℝ))^((n:ℝ)/tau)) atTop (𝓝 (exp (u/tau))) := by
  have h := Real.tendsto_one_add_div_pow_exp u
  have hc : ContinuousAt (fun y : ℝ ↦ y^(1/tau)) (exp u) :=
    (continuousAt_rpow_const _ _ (Or.inl (exp_pos u).ne'))
  have hh := hc.tendsto.comp h
  have he : exp u^(1/tau)=exp (u/tau) := by
    rw [← exp_mul]
    congr 1
    ring
  rw [he] at hh
  apply hh.congr'
  obtain ⟨N,hN⟩ := exists_nat_gt (|u|+1)
  filter_upwards [eventually_ge_atTop N] with n hn
  have hlarge := hN.trans_le (Nat.cast_le.mpr hn)
  have hn' : 0<(n:ℝ) := by linarith [abs_nonneg u]
  have hp : 0≤1+u/(n:ℝ) := by
    have hu := neg_abs_le u
    have hd : -1<u/(n:ℝ) := (lt_div_iff₀ hn').2 (by linarith)
    linarith
  change (((1+u/(n:ℝ))^n:ℝ)^(1/tau))=_
  rw [← rpow_natCast,← rpow_mul hp]
  congr 1
  ring

theorem soft_edge_factor (u tau : ℝ) (htau : 0<tau) :
    Tendsto (fun n : ℕ ↦ exp (-((1+u/(n:ℝ))^((n:ℝ)/tau)))) atTop
      (𝓝 (exp (-exp (u/tau)))) :=
  continuous_exp.continuousAt.tendsto.comp (soft_edge_power u tau htau).neg

end Asymptotics.Ged
