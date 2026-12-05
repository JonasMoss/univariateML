module
public import Asymptotics.Families.Twopiece3SgedUniformChart

set_option linter.style.header false
@[expose] public section
open Real Set
namespace Asymptotics.Twopiece4UniformGap
open UnivariateML.TwoPieceGED UnivariateML.TwoPiece2SGED

/-- An exact finite competitive fit cannot approach the hard seam through
arbitrarily small positive local reciprocal shape. This is stronger
than tightness and permits a disconnected profile window. -/
theorem cutoff_le_n {n : ℕ} (hn : 0<n) : uniformCutoff n≤(n:ℝ) := by
  unfold uniformCutoff
  apply max_le
  · exact_mod_cast hn
  · have h := exp_le_one_iff.mpr (show eulerMascheroniConstant-1≤0 by
      linarith [eulerMascheroniConstant_lt_two_thirds])
    simpa using mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n)

theorem ged_gap {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {m b ρ v : ℝ} (hρ : 0<ρ) (hb : 0<b) (hv : 0<v)
    (hx : ∃ i, ρ≤|x i-m|)
    (hcomp : -(n:ℝ)*log (2*ρ)≤kernelLogLik v x m b) :
    1≤(n:ℝ)/v :=
  (le_div_iff₀ hv).2 (by
    simpa using (Twopiece3FreeUniformProfile.finite_shape_cutoff hn x hρ hb hx hcomp).trans (cutoff_le_n hn))

theorem sged_gap {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) (l r : Fin n)
    {w c b v : ℝ} (hw : w∈Ioo (0:ℝ) 1) (hb : 0<b) (hv : 0<v)
    (hr : 0<x r-x l)
    (hcomp : -(n:ℝ)*log (x r-x l)≤freeShapeLogLik x w v c b) :
    1≤(n:ℝ)/v :=
  (le_div_iff₀ hv).2 (by
    simpa using (Twopiece3SgedUniformChart.free_join_shape_cutoff hn x l r hw hb hv hr hcomp).trans
      (cutoff_le_n hn))

#print axioms ged_gap
#print axioms sged_gap
end Asymptotics.Twopiece4UniformGap
