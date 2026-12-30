module
public import UnivariateML.Family.Sichel
import all UnivariateML.Family.Sichel
import Mathlib.Analysis.Normed.Module.FiniteDimension
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Recovery of the three Sichel coefficients from five count masses

Integration by parts gives a linear system for the unknown coefficients.
Its moment matrix has trivial kernel because the underlying measure is
positive on every open subinterval of the positive half-line.

## Deviations

The recovery theorem concerns population cell probabilities. It does
not claim that solving a system on empirical cells yields an MLE.
-/

namespace UnivariateML.Sichel
open MixedPoisson

noncomputable def cell (p : Parameter) (j : ℕ) := (j.factorial : ℝ) * mass p j

noncomputable def term (p : Parameter) (j : ℕ) (w : ℝ) :=
  weight p w * Real.exp (-w) * w^j

private theorem term_factorial (p : Parameter) (j : ℕ) :
    term p j = fun w ↦ (j.factorial : ℝ) * (weight p w * pmf w j) := by
  funext w
  unfold term pmf
  field_simp

theorem term_integrable {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    Integrable (term p j) base := by
  rw [term_factorial]
  exact (weighted_integrable hp j).const_mul _

theorem term_integral {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    ∫ w, term p j w ∂base = Z p * cell p j := by
  rw [term_factorial,integral_const_mul,cell,mass_eq hp]
  field_simp [(Z_pos hp).ne']

private theorem term_continuous {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    ContinuousWithinAt (term p (j+2)) (Ici 0) 0 := by
  obtain ⟨C,hC⟩ := bound hp
  have ht : Tendsto (fun w : ℝ ↦ Real.exp C * w^(j+2)) (𝓝[≥] 0) (𝓝 0) := by
    have he : Continuous (fun w : ℝ ↦ Real.exp C * w^(j+2)) := by fun_prop
    simpa using (he.continuousWithinAt (s := Ici 0) (x := 0)).tendsto
  rw [ContinuousWithinAt,show term p (j+2) 0 = 0 by simp [term]]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
  · filter_upwards [self_mem_nhdsWithin] with w hw
    have hw' : 0 ≤ w := hw
    unfold term weight
    positivity
  · filter_upwards [self_mem_nhdsWithin] with w hw
    rcases (show 0 ≤ w from hw).eq_or_lt with h|h
    · simp [← h,term]
    · apply mul_le_mul_of_nonneg_right _ (by positivity)
      rw [weight,← Real.exp_add,Real.exp_le_exp]
      linarith [hC w h, mul_pos hp.2 h]

private noncomputable def diff (p : Parameter) (j : ℕ) (w : ℝ) :=
  p.chi / 2 * term p j w + (p.index+j+1)*term p (j+1) w -
    (p.psi/2+1)*term p (j+2) w

private theorem derivative (p : Parameter) (j : ℕ) (w : ℝ) (hw : w ∈ Ioi 0) :
    HasDerivAt (term p (j+2)) (diff p j w) w := by
  have hne := (show 0 < w from hw).ne'
  have h := (((((Real.hasDerivAt_log hne).const_mul (p.index-1)).sub
    (((hasDerivAt_id' w).const_mul p.psi).div_const 2)).sub
    ((((hasDerivAt_id' w).inv hne).const_mul p.chi).div_const 2)).exp.mul
    ((hasDerivAt_id' w).neg.exp))
  convert h.mul ((hasDerivAt_id' w).pow (j+2)) using 1
  · rfl
  · unfold diff term weight
    simp only [Pi.sub_apply,Pi.neg_apply,Pi.inv_apply,Pi.mul_apply,Pi.pow_apply,
      show j + 2 - 1 = j + 1 by omega,
      Nat.cast_add, Nat.cast_ofNat, mul_one, pow_add, pow_one]
    field_simp
    ring

theorem recurrence {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    p.chi * cell p j + 2*p.index*cell p (j+1) - p.psi*cell p (j+2) =
    2*cell p (j+2) - 2*(j+1:ℝ)*cell p (j+1) := by
  have hi : Integrable (diff p j) base :=
    (((term_integrable hp j).const_mul _).add ((term_integrable hp (j+1)).const_mul _)).sub
      ((term_integrable hp (j+2)).const_mul _)
  have ht := tendsto_zero_of_hasDerivAt_of_integrableOn_Ioi (derivative p j) hi
    (term_integrable hp (j+2))
  have h := integral_Ioi_of_hasDerivAt_of_tendsto (term_continuous hp j) (derivative p j) hi ht
  change (∫ w, diff p j w ∂base) = _ at h
  simp only [diff, show term p (j+2) 0 = 0 by simp [term],sub_zero] at h
  have hadd : Integrable (fun w ↦ p.chi / 2 * term p j w +
      (p.index+j+1)*term p (j+1) w) base :=
    ((term_integrable hp j).const_mul _).add ((term_integrable hp (j+1)).const_mul _)
  rw [integral_sub hadd ((term_integrable hp (j+2)).const_mul _),
    integral_add ((term_integrable hp j).const_mul _) ((term_integrable hp (j+1)).const_mul _),
    integral_const_mul,integral_const_mul,integral_const_mul,
    term_integral hp,term_integral hp,term_integral hp] at h
  apply mul_left_cancel₀ (Z_pos hp).ne'
  linarith

private noncomputable def combo (p : Parameter) (a b c : ℝ) (j : ℕ) (w : ℝ) :=
  a*term p j w + b*term p (j + 1) w + c*term p (j + 2) w

private theorem combo_integrable {p : Parameter} (hp : p ∈ domain) (a b c : ℝ) (j : ℕ) :
    Integrable (combo p a b c j) base :=
  (((term_integrable hp j).const_mul _).add ((term_integrable hp (j + 1)).const_mul _)).add
    ((term_integrable hp (j + 2)).const_mul _)

private theorem combo_integral {p : Parameter} (hp : p ∈ domain) (a b c : ℝ) (j : ℕ)
    (h : a * cell p j + b * cell p (j + 1) + c * cell p (j + 2) = 0) :
    ∫ w, combo p a b c j w ∂base = 0 := by
  unfold combo
  have hadd : Integrable (fun w ↦ a*term p j w + b*term p (j + 1) w) base :=
    ((term_integrable hp j).const_mul _).add ((term_integrable hp (j + 1)).const_mul _)
  rw [integral_add hadd ((term_integrable hp (j + 2)).const_mul _),
    integral_add ((term_integrable hp j).const_mul _) ((term_integrable hp (j + 1)).const_mul _),
    integral_const_mul,integral_const_mul,integral_const_mul,
    term_integral hp,term_integral hp,term_integral hp]
  linarith [congrArg (fun y ↦ Z p * y) h]

private theorem line {a b c x y : ℝ}
    (hx : a + b * x + c * x ^ 2 = 0) (hy : a + b * y + c * y ^ 2 = 0) (hne : x ≠ y) :
    b + c*(x+y) = 0 := by
  apply (mul_eq_zero.mp (show (x-y)*(b+c*(x+y)) = 0 by linarith)).resolve_left
  exact sub_ne_zero.mpr hne

theorem cell_kernel {p : Parameter} (hp : p ∈ domain) {a b c : ℝ}
    (h : ∀ j : ℕ, j < 3 → a * cell p j + b * cell p (j + 1) + c * cell p (j + 2) = 0) :
    a = 0 ∧ b = 0 ∧ c = 0 := by
  let F := combo p a b c
  let g (w : ℝ) := a + b*w + c*w^2
  let f (w : ℝ) := a*F 0 w + b*F 1 w + c*F 2 w
  have hF := combo_integrable hp a b c
  have hint : Integrable f base :=
    (((hF 0).const_mul _).add ((hF 1).const_mul _)).add ((hF 2).const_mul _)
  have hsq (w : ℝ) : f w = weight p w * Real.exp (-w) * (g w)^2 := by
    dsimp [f,F,g,combo,term]
    ring
  have h0 : ∫ w, f w ∂base = 0 := by
    unfold f F
    have hadd : Integrable (fun w ↦ a*combo p a b c 0 w + b*combo p a b c 1 w) base :=
      ((hF 0).const_mul _).add ((hF 1).const_mul _)
    rw [integral_add hadd ((hF 2).const_mul _),
      integral_add ((hF 0).const_mul _) ((hF 1).const_mul _),
      integral_const_mul,integral_const_mul,integral_const_mul,
      combo_integral hp a b c 0 (h 0 (by decide)),combo_integral hp a b c 1 (h 1 (by decide)),
      combo_integral hp a b c 2 (h 2 (by decide))]
    ring
  have ha : ∀ᵐ w ∂base, g w = 0 := by
    have hn : 0 ≤ᵐ[base] f := ae_of_all _ fun w ↦ by
      rw [hsq]
      exact mul_nonneg (mul_pos (weight_pos p w) (Real.exp_pos _)).le (sq_nonneg _)
    filter_upwards [(integral_eq_zero_iff_of_nonneg_ae hn hint).mp h0] with w hw
    change f w = 0 at hw
    rw [hsq, mul_eq_zero] at hw
    exact sq_eq_zero_iff.mp (hw.resolve_left (mul_pos (weight_pos p w) (Real.exp_pos _)).ne')
  let _ : NeZero base := ⟨by
    intro hzero
    have he : 0 < base univ := by
      rw [base,Measure.restrict_apply_univ]
      exact isOpen_Ioi.measure_pos volume nonempty_Ioi
    simp [hzero] at he⟩
  have hne (x : ℝ) : ∀ᵐ w ∂base, w ≠ x := by rw [ae_iff]; simp [base]
  obtain ⟨x,hx⟩ := ha.exists
  obtain ⟨y,hy,hyx⟩ := (ha.and (hne x)).exists
  obtain ⟨z,hz,hzx,hzy⟩ := (ha.and ((hne x).and (hne y))).exists
  have h1 := line hy hx hyx
  have h2 := line hz hx hzx
  have hc : c = 0 := (mul_eq_zero.mp (show c*(z-y) = 0 by linarith)).resolve_right
    (sub_ne_zero.mpr hzy)
  subst c
  dsimp [g] at hx
  simp only [zero_mul,add_zero] at h1 hx
  exact ⟨by simpa [h1] using hx, h1, rfl⟩

/-- Euclidean coordinates in the public order λ, χ, ψ. -/
abbrev Coeff := ℝ × ℝ × ℝ

def param (x : Coeff) : Parameter := ⟨x.1, x.2.1, x.2.2⟩

private noncomputable def row (v : Coeff) (x y z : ℝ) :=
  v.2.1*x + (2*v.1)*y - v.2.2*z

private theorem row_continuous : Continuous (fun v : Coeff × ℝ × ℝ × ℝ ↦
    row v.1 v.2.1 v.2.2.1 v.2.2.2) := by
  unfold row
  fun_prop

private theorem row_eq {p : Coeff} (hp : param p ∈ domain) (j : ℕ) :
    row p (cell (param p) j) (cell (param p) (j + 1)) (cell (param p) (j + 2)) =
    2*cell (param p) (j + 2) - 2*(j + 1:ℝ)*cell (param p) (j + 1) := recurrence hp j

private theorem row_sub (x p : Coeff) (a b c t : ℝ) :
    row (t • (x-p)) a b c = t * (row x a b c - row p a b c) := by
  simp only [row, Prod.smul_fst, Prod.smul_snd, Prod.fst_sub, Prod.snd_sub, smul_eq_mul]
  ring

/-- Five cell probabilities suffice to separate a fixed truth uniformly
from all coefficients outside a ball, without bounds on those coefficients. -/
theorem finite_separation {p : Coeff} (hp : param p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ x : Coeff, param x ∈ domain → ε ≤ dist x p →
      ∃ k ∈ Finset.range 5, δ ≤ |mass (param x) k - mass (param p) k| := by
  by_contra! h
  choose q hq hdist hclose using fun j : ℕ ↦ h (1/((j:ℝ)+1)) (by positivity)
  let r (j : ℕ) := ‖q j - p‖⁻¹
  let v (j : ℕ) := r j • (q j - p)
  have hmem (j : ℕ) : (v j, r j) ∈ Metric.sphere (0 : Coeff) 1 ×ˢ Icc 0 ε⁻¹ := by
    have he : ε ≤ ‖q j - p‖ := by rw [← dist_eq_norm]; exact hdist j
    refine ⟨?_, inv_nonneg.mpr (norm_nonneg _), inv_anti₀ hε he⟩
    · rw [Metric.mem_sphere, dist_zero_right]
      exact norm_smul_inv_norm (𝕜 := ℝ) (norm_pos_iff.mp (hε.trans_le he))
  obtain ⟨⟨u,s⟩,hus,f,hf,hconv⟩ := ((isCompact_sphere _ _).prod isCompact_Icc).tendsto_subseq hmem
  have hu : Tendsto (fun j ↦ v (f j)) atTop (𝓝 u) := (continuous_fst.tendsto _).comp hconv
  have hs : Tendsto (fun j ↦ r (f j)) atTop (𝓝 s) := (continuous_snd.tendsto _).comp hconv
  have hm (k : ℕ) (hk : k < 5) : Tendsto (fun j ↦ mass (param (q (f j))) k)
      atTop (𝓝 (mass (param p) k)) := by
    apply Tendsto.comp (g := fun j ↦ mass (param (q j)) k) _ hf.tendsto_atTop
    rw [Metric.tendsto_nhds]
    intro b hb
    filter_upwards [tendsto_one_div_add_atTop_nhds_zero_nat.eventually
      (Iio_mem_nhds hb)] with j hj
    rw [Real.dist_eq]
    exact (hclose j k (Finset.mem_range.mpr hk)).trans hj
  have hc (k : ℕ) (hk : k < 5) : Tendsto (fun j ↦ cell (param (q (f j))) k)
      atTop (𝓝 (cell (param p) k)) := (hm k hk).const_mul _
  have hker (k : ℕ) (hk : k < 3) : u.2.1*cell (param p) k +
      2*u.1*cell (param p) (k + 1) + (-u.2.2)*cell (param p) (k + 2) = 0 := by
    let a (j : ℕ) := cell (param (q (f j))) k
    let b (j : ℕ) := cell (param (q (f j))) (k + 1)
    let c (j : ℕ) := cell (param (q (f j))) (k + 2)
    have ha := hc k (by omega)
    have hb := hc (k + 1) (by omega)
    have hd := hc (k + 2) (by omega)
    have hv := ha.prodMk_nhds (hb.prodMk_nhds hd)
    have hl := (row_continuous.tendsto _).comp (hu.prodMk_nhds hv)
    have hr := (row_continuous.tendsto _).comp
      ((tendsto_const_nhds (x := p)).prodMk_nhds hv)
    have hw := hs.mul (((hd.const_mul 2).sub (hb.const_mul (2*(k + 1:ℝ)))).sub hr)
    have hh : Tendsto (fun j ↦ row (v (f j)) (a j) (b j) (c j)) atTop (𝓝 0) := by
      have he (j : ℕ) : row (v (f j)) (a j) (b j) (c j) =
          r (f j)*(2*c j - 2*(k + 1:ℝ)*b j - row p (a j) (b j) (c j)) := by
        dsimp [v,a,b,c]
        rw [row_sub, row_eq (hq (f j))]
      simp_rw [he]
      simp only [Function.comp_apply, row_eq hp, sub_self, mul_zero] at hw
      exact hw
    have ht : row u (cell (param p) k) (cell (param p) (k + 1)) (cell (param p) (k + 2)) = 0 :=
      tendsto_nhds_unique hl hh
    simpa [row,sub_eq_add_neg] using ht
  obtain ⟨h₀,h₁,h₂⟩ := cell_kernel hp hker
  have hz : u = 0 :=
    Prod.ext (by change u.1 = 0; linarith)
      (Prod.ext h₀ (by change u.2.2 = 0; linarith))
  have hu' : u ∈ Metric.sphere (0 : Coeff) 1 := hus.1
  simp [hz] at hu'
end UnivariateML.Sichel
end
