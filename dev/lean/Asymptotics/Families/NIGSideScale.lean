module

public import Asymptotics.Families.NIGSideContrast
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two scales at a skew-Cauchy truth

The variable r is n times the square root of the gap. In this coordinate
the limiting contrast is strictly quadratic even at the boundary.

## Deviations

The location is measured in oriented coordinates. The finite-sample
formula retains the location correction in the coefficient of r².
-/

@[expose] public section
open Set Real MeasureTheory Filter Topology RealInnerProductSpace
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGSide

noncomputable section

def aux (q : Param) : V := shift (base q) (gap q)
def regular (p : V) (n : ℕ) (q : Param) : V := √(n:ℝ) • (base q - p)
def moved (p : V) (n : ℕ) (q : Param) : V := √(n:ℝ) • (aux q - p)
def root (n : ℕ) (q : Param) : ℝ := n * √(gap q)
def coeff (q : Param) : ℝ := base q 1 * √(2 * base q 0 + gap q)
def slope (p : V) := p 1 * √(2 * p 0)
def cost (n : ℕ) (S : ℝ) (q : Param) := S - (n:ℝ)⁻¹ * base q 2

theorem continuous_aux : Continuous aux :=
  base_continuous.add (gap_continuous.smul continuous_const)

theorem continuous_coeff : Continuous coeff := by
  have hb := base_continuous
  have hg := gap_continuous
  unfold coeff
  fun_prop

@[simp] theorem aux_point_zero (p : V) : aux (point p 0) = p := by
  simp [aux,shift]

@[simp] theorem coeff_point_zero (p : V) : coeff (point p 0) = slope p := by
  simp [coeff,slope]

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def gain (s : IIDSample P (law p)) (i : ℕ × Ω) (q : Param) :=
  sampleLogLikelihood s NIGDistinctEscape.nigLog i.1 i.2 q -
    sampleLogLikelihood s NIGDistinctEscape.nigLog i.1 i.2 (point p 0)

def sideGain (s : IIDSample P (law p)) (i : ℕ × Ω) (v : V) :=
  sampleLogLikelihood s logDensity i.1 i.2 v - sampleLogLikelihood s logDensity i.1 i.2 p

def sumStat (s : IIDSample P (law p)) (i : ℕ × Ω) :=
  ((i.1:ℝ)^2)⁻¹ * ∑ j ∈ Finset.range i.1, s.obs j i.2

theorem gain_eq (hp : p ∈ domain) (s : IIDSample P (law p)) (i : ℕ × Ω) (hn : 0 < i.1)
    (q : Param) (hb : base q ∈ domain) (hg : 0 ≤ gap q) :
    gain s i q = sideGain s i (aux q) + coeff q * root i.1 q -
      cost i.1 (sumStat s i) q * (root i.1 q)^2 := by
  have h := contrast s i.1 i.2 hb hg
  rw [point_base, sqrt_mul hg] at h
  have hn' : 0 < (i.1:ℝ) := by exact_mod_cast hn
  unfold gain sideGain aux coeff root cost sumStat
  rw [h,contrast s i.1 i.2 hp le_rfl, mul_pow, sq_sqrt hg]
  simp only [shift,zero_smul,add_zero,zero_mul,mul_zero,sqrt_zero,sub_zero]
  field_simp
  ring

def trial (p v : V) (r : ℝ) (n : ℕ) : Param :=
  point (p + (√(n:ℝ))⁻¹ • v) ((r / n)^2)

theorem trial_limit (p v : V) (r : ℝ) :
    Tendsto (trial p v r) atTop (𝓝 (point p 0)) := by
  have hs := (Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop
  have hv : Tendsto (fun n : ℕ ↦ p + (√(n:ℝ))⁻¹ • v) atTop (𝓝 p) := by
    simpa using (hs.smul_const v).const_add p
  have ht := ((tendsto_natCast_atTop_atTop (R:=ℝ)).const_div_atTop r).pow 2
  have hc : Continuous (fun x : V × ℝ ↦ point x.1 x.2) := by unfold point; fun_prop
  unfold trial
  simpa [trial,Function.comp_def] using (hc.tendsto _).comp (hv.prodMk_nhds ht)

theorem trial_mem (hp : p ∈ domain) {U : Submodule ℝ V} {v : V} (hv : v ∈ U)
    {side : Bool} {r : ℝ} (hr : side = true → r = 0) :
    ∀ᶠ n in atTop, trial p v r n ∈ feasibleSet p U side := by
  have hb := base_continuous.continuousAt.tendsto.comp (trial_limit p v r)
  rw [base_point] at hb
  filter_upwards [hb.eventually (domain_open.mem_nhds hp)] with n hn
  change base (trial p v r n) ∈ domain at hn
  rw [trial,base_point] at hn
  simp only [trial,feasibleSet,Set.mem_ofPred,base_point,add_sub_cancel_left]
  refine ⟨hn.2,?_,U.smul_mem _ hv,fun h ↦ by simp [point,hr h]⟩
  change |(p + (√(n:ℝ))⁻¹ • v) 0| ≤ (p + (√(n:ℝ))⁻¹ • v) 0 + _
  rw [abs_of_pos hn.1]
  exact le_add_of_nonneg_right (sq_nonneg _)

theorem trial_regular (p v : V) (r : ℝ) {n : ℕ} (hn : 0 < n) :
    regular p n (trial p v r n) = v := by
  have hs : 0 < √(n:ℝ) := by positivity
  simp [regular,trial,smul_smul,hs.ne']

theorem trial_root (p v : V) {r : ℝ} (hr : 0 ≤ r) {n : ℕ} (hn : 0 < n) :
    root n (trial p v r n) = r := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  rw [root,trial,gap_point,sqrt_sq (by positivity)]
  field_simp

theorem moved_eq (p : V) {n : ℕ} (hn : 0 < n) (q : Param) (hg : 0 ≤ gap q) :
    moved p n q = regular p n q +
      ((√(n:ℝ))⁻¹ * (n:ℝ)⁻¹ * (root n q)^2) • EuclideanSpace.single 0 (1:ℝ) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hs : 0 < √(n:ℝ) := by positivity
  rw [moved,regular,aux,shift,add_sub_right_comm,smul_add,smul_smul,root,mul_pow,sq_sqrt hg]
  congr 2
  field_simp
  rw [sq_sqrt hn'.le]
  ring

end
end Asymptotics.NIGSide
