module

public import Asymptotics.Families.GB2CubicIdentify
import all Asymptotics.Families.GB2PowerConfine

set_option linter.style.header false

/-! # A five-point test for the other GB2 closure faces

Three consecutive second differences of a quadratic, affine, or
affine-plus-exponential log density form a geometric progression.
The double Pareto kink gives a nonzero middle term with zero neighbors.
This test includes both orientations of log gamma and both one-sided
Pareto laws with their affine extensions.

## Deviations

For moving supports the five values test the full affine extension.
The empirical likelihood comparison still requires support feasibility.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope SgedSubunit
noncomputable section

def bend (g : ℝ → ℝ) (z : ℝ) := g (z-1) + g (z+1) - 2*g z

def GeometricBends (g : ℝ → ℝ) := bend g (-1) * bend g 1 = bend g 0 ^ 2

private theorem exponential_bends (a b c d : ℝ) :
    GeometricBends (fun z ↦ a + b*z + c*exp (d*z)) := by
  have he (z : ℝ) : bend (fun z ↦ a + b*z + c*exp (d*z)) z =
      c*exp (d*z)*(exp (-d)+exp d-2) := by
    simp only [bend, mul_sub d, mul_add d, mul_one, exp_sub, exp_add, exp_neg]
    field_simp
    ring
  rw [GeometricBends,he,he,he,mul_neg_one,mul_one,mul_zero,exp_zero,exp_neg]
  field_simp

private theorem face_bends (M S x : ℝ) :
    GeometricBends (GB2Normal.logDensity M S x 0) := by
  by_cases hx : x = 0
  · subst x
    simp only [GeometricBends,bend,GB2Normal.logDensity,GB2Normal.standardLog,
      lt_self_iff_false,ite_false,ite_true]
    ring
  let k := GB2Normal.gammaShape x
  have he : GB2Normal.logDensity M S x 0 = (fun z ↦
      (log (2*|x|)-log (Gamma k)+k*(log k+2*x*M/S)-log S) +
      (-2*x*k/S)*z + (-k*exp (2*x*M/S))*exp ((-2*x/S)*z)) := by
    ext z
    simp only [GB2Normal.logDensity,GB2Normal.standardLog,lt_self_iff_false,
      hx,ite_false,k]
    rw [show -2*x*((z-M)/S) = 2*x*M/S + (-2*x/S)*z by ring,exp_add]
    ring
  rw [he]
  exact exponential_bends _ _ _ _

theorem no_bend_limit {A B : ℝ} (hA : 0 < A) (hB : 0 < B) {g : ℕ → ℝ → ℝ}
    (hg : ∀ i, GeometricBends (g i))
    (hl : ∀ y, Tendsto (fun i ↦ g i y) atTop (𝓝 (limitLog A B 0 y))) : False := by
  have ht (z) : Tendsto (fun i ↦ bend (g i) z) atTop (𝓝 (bend (limitLog A B 0) z)) :=
    ((hl (z-1)).add (hl (z+1))).sub ((hl z).const_mul 2)
  have he : GeometricBends (limitLog A B 0) :=
    tendsto_nhds_unique (((ht (-1)).mul (ht 1)).congr (fun i ↦ hg i)) ((ht 0).pow 2)
  norm_num [GeometricBends,bend,limitLog] at he
  nlinarith only [he,sq_pos_of_pos (add_pos hA hB)]

def relative (A B m L R : ℝ) : Triple := WithLp.toLp 2 ![m,L/A,R/B]

theorem relative_mem {A B L R : ℝ} (hA : 0 < A) (hB : 0 < B) (m : ℝ)
    (hL : 0 < L) (hR : 0 < R) : relative A B m L R ∈ fixedRateDomain :=
  ⟨div_pos hL hA,div_pos hR hB⟩

theorem relative_regular {A B : ℝ} (hA : 0 < A) (hB : 0 < B) (m L R : ℝ) :
    regular A B (relative A B m L R) = (m,L,R) := by
  simp [regular,relative,mul_div_cancel₀ _ hA.ne',mul_div_cancel₀ _ hB.ne']

theorem finite_model {A B : ℝ} (hA : 0 < A) (hB : 0 < B)
    {p : GB2.Parameter} (hp : p ∈ GB2.domain) :
    (fun y ↦ GB2.logDensity y p) =
      model A B (relative A B (log (p 3)) (p 0*p 1) (p 0*p 2)) (p 0)⁻¹ := by
  obtain ⟨ha,hl,hr,_⟩ := hp
  rw [model_eq hA hB (relative_mem hA hB _ (mul_pos ha hl) (mul_pos ha hr)) (inv_pos.mpr ha)]
  simp [GB2.logDensity,relative,mul_div_cancel₀ _ hA.ne',mul_div_cancel₀ _ hB.ne',
    mul_right_comm (p 0),ha.ne']

/-- Every closed trial either passes the five-point test or has a
representation by physical rates, join and nonnegative width. -/
theorem classify {A B : ℝ} (hA : 0 < A) (hB : 0 < B)
    {D : Set ℝ} {g : ℝ → ℝ} (hg : GB2Normal.ClosedTrial D g) :
    GeometricBends g ∨ (D = univ ∧ ∃ q ∈ fixedRateDomain, ∃ t : ℝ, 0 ≤ t ∧
      g = model A B q t) := by
  rcases hg with ⟨rfl,⟨m,v,x,h⟩,hh,rfl⟩|he
  · change 0 ≤ h at hh
    rcases hh.eq_or_lt with rfl|hh
    · exact Or.inl (face_bends _ _ _)
    have hp := GB2Normal.physical_mem m x (exp_pos v) hh
    refine Or.inr ⟨rfl,_,relative_mem hA hB (log (GB2Normal.physical m (exp v) x h 3))
      (mul_pos hp.1 hp.2.1)
      (mul_pos hp.1 hp.2.2.1),_,(inv_pos.mpr hp.1).le,?_⟩
    exact (funext fun y ↦ GB2Normal.finite_eq m x y (exp_pos v) hh).trans
      (finite_model hA hB hp)
  rcases he with ⟨L,R,m,hL,hR,rfl,rfl⟩|⟨a,m,_,_,rfl⟩|⟨a,m,_,_,rfl⟩
  · refine Or.inr ⟨rfl,_,relative_mem hA hB m hL hR,0,le_rfl,?_⟩
    rw [model_zero]
    simp [relative,mul_div_cancel₀ _ hA.ne',mul_div_cancel₀ _ hB.ne']
  · left; unfold GeometricBends bend; ring
  · left; unfold GeometricBends bend; ring

end
end Asymptotics.GB2Cubic
end
