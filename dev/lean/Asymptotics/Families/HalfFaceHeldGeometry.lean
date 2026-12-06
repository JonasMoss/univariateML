module
public import Asymptotics.Families.SgedHalfHeldChart
public import Asymptotics.Families.SgedKernelLaw
import Mathlib.Analysis.Calculus.Deriv.Pow

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.HalfFaceHeldGeometry
open SgedRegular (halfMoment secondMoment)
open SgedHalfHeldChart

/-- In the all-held SGED chart, the inward join displacement relative to
the vanishing physical width. -/
noncomputable def slope (v : ℝ) := halfMoment v*secondMoment v/(2*gap v)

theorem slope_pos {v : ℝ} (hv : 0<v) : 0<slope v := by
  unfold slope
  have h := SgedRegular.moment_pos hv
  positivity [h.1,h.2.1,gap_pos hv]

theorem slope_laplace : slope 1=1 := by
  have h₂ : Gamma (2:ℝ)=1 := by simpa using Gamma_nat_eq_factorial 1
  have h₃ : Gamma (3:ℝ)=2 := by simpa using Gamma_nat_eq_factorial 2
  norm_num [slope,gap,halfMoment,secondMoment,UnivariateML.TwoPieceSGED.halfMoment,h₂,h₃]

/-- The reported mean plus variance constraint relates inward join motion
to leakage at first order. -/
theorem join_width_derivative {μ v σ : ℝ} (hv : 0<v) :
    HasDerivAt (fun w ↦ join μ v σ w-join μ v σ 0-slope v*leftWidth v σ w) 0 0 := by
  have h := ((join_derivative (μ:=μ) (σ:=σ) hv).sub_const (join μ v σ 0)).sub
    ((leftWidth_derivative (σ:=σ) hv).const_mul (slope v))
  convert h using 1
  unfold slope
  ring

/-- Exact likelihood split with an explicit crossing loss.  The smooth
surviving-side term uses a clipped residual, not a signed real power. -/
noncomputable def survivorContrast (v b a d r x : ℝ) :=
  log b-log (a+r)+(x/b)^v-(max (x-d) 0/r)^v

theorem logDensity_split {v b a d r x : ℝ} (_hb : 0<b) :
    SgedKernel.logDensity x (v,d,a,r) -
      (-log b-log (Gamma (1+1/v))-(x/b)^v) =
    survivorContrast v b a d r x-(max (d-x) 0/a)^v := by
  simp [SgedKernel.logDensity,SgedKernel.width,SgedKernel.loss,survivorContrast]
  ring

/-- First-order held profile, expressed per unit physical leakage, for a
finite window of observed Poisson edge marks. -/
noncomputable def heldProfile {k : ℕ} (v c : ℝ) (u : Fin k→ℝ) (a : ℝ) :=
  c*(slope v-1)*a-∑ i, (max (slope v*a-u i) 0/a)^v

/-- At the Laplace seam the first-order gain vanishes, so all positive
widths in the uncrossed range maximize the leading profile. In particular,
a unique-argmax theorem cannot simply be applied to this first-order
process on that stratum. -/
theorem laplace_uncrossed_max {k : ℕ} (c : ℝ) (u : Fin k→ℝ)
    {a : ℝ} (ha : 0<a) (hu : ∀ i,a≤u i) :
    IsMaxOn (heldProfile 1 c u) (Ioi 0) a := by
  have hzero : heldProfile 1 c u a=0 := by
    simp only [heldProfile,slope_laplace,sub_self,mul_zero,zero_mul,one_mul,Real.rpow_one,zero_sub]
    have hz : ∑ i : Fin k,max (a-u i) 0/a=0 := by
      apply Finset.sum_eq_zero
      intro i hi
      rw [max_eq_right (sub_nonpos.mpr (hu i)),zero_div]
    rw [hz,neg_zero]
  intro b hb
  change heldProfile 1 c u b ≤ heldProfile 1 c u a
  rw [hzero]
  simp only [heldProfile,slope_laplace,sub_self,mul_zero,zero_mul,one_mul,Real.rpow_one,zero_sub]
  exact neg_nonpos.mpr (Finset.sum_nonneg fun _ _ ↦ div_nonneg (le_max_right _ _) hb.le)

theorem laplace_nonunique {k : ℕ} (c : ℝ) (u : Fin k→ℝ)
    {m : ℝ} (hm : 0<m) (hu : ∀ i,m≤u i) :
    ∃ a b : ℝ, a∈Ioi (0:ℝ) ∧ b∈Ioi (0:ℝ) ∧ a<b ∧
      IsMaxOn (heldProfile 1 c u) (Ioi 0) a ∧
      IsMaxOn (heldProfile 1 c u) (Ioi 0) b := by
  refine ⟨m/2,m,half_pos hm,hm,by linarith,
    laplace_uncrossed_max c u (half_pos hm) (fun i ↦ by linarith [hu i]),
    laplace_uncrossed_max c u hm hu⟩

#print axioms join_width_derivative
#print axioms logDensity_split
#print axioms laplace_nonunique
end Asymptotics.HalfFaceHeldGeometry
end
