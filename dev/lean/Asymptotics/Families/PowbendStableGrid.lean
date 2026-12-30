module

public import Asymptotics.Families.PowbendJointScale
public import Asymptotics.Families.PowbendSingular
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Riemann sums for the power-bend Lévy measure

The right-endpoint discretization of the half-line gives exact
power-bend weights. Decreasing power envelopes control the origin
and infinity separately, with no finite-variance assumption.

## Deviations

This result concerns test functions with quadratic vanishing and
specified power bounds at infinity. It uses the exact zeta masses.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s a b C : ℝ}
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
  [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]

def grid (a x : ℝ) := rank ⌊a * x⌋₊ / a

theorem grid_ge (ha : 0 < a) (x : ℝ) : x ≤ grid a x := by
  rw [grid,le_div_iff₀ ha,rank,Nat.cast_add,Nat.cast_one,mul_comm]
  exact (Nat.lt_floor_add_one _).le

theorem grid_limit (hs : 1 < s) {x : ℝ} (hx : 0 < x) :
    Tendsto (fun n ↦ grid (scale s n) x) atTop (𝓝 x) := by
  have h := (tendsto_const_nhds (x := (1 : ℝ))).div_atTop (scale_limit hs)
  have he := h.const_add x
  rw [add_zero] at he
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he ?_ ?_
  · filter_upwards [(scale_limit hs).eventually (eventually_gt_atTop 0)] with n hn
    exact grid_ge hn x
  filter_upwards [(scale_limit hs).eventually (eventually_gt_atTop 0)] with n hn
  rw [grid,div_le_iff₀ hn,add_mul,div_mul_cancel₀ _ hn.ne',rank,Nat.cast_add,Nat.cast_one,
    mul_comm x]
  exact add_le_add_left (Nat.floor_le (mul_pos hn hx).le) _

def cell (a : ℝ) (k : ℕ) := Ico ((k : ℝ) / a) (rank k / a)

theorem cell_iff (ha : 0 < a) {k : ℕ} {x : ℝ} (hx : 0 ≤ x) :
    x ∈ cell a k ↔ ⌊a * x⌋₊ = k := by
  rw [cell,mem_Ico,div_le_iff₀ ha,lt_div_iff₀ ha,mul_comm x,rank,Nat.cast_add,Nat.cast_one]
  exact (Nat.floor_eq_iff (mul_nonneg ha.le hx)).symm

omit [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E] in
theorem grid_sum {F : ℝ → E} (ha : 0 < a)
    (hi : IntegrableOn (fun x ↦ F (grid a x)) (Ioi 0)) :
    HasSum (fun k ↦ a⁻¹ • F (rank k / a)) (∫ x in Ioi 0, F (grid a x)) := by
  have hp {x : ℝ} {k : ℕ} (hx : x ∈ cell a k) : 0 ≤ x :=
    (div_nonneg (Nat.cast_nonneg _) ha.le).trans hx.1
  have hd : Pairwise (fun i j ↦ Disjoint (cell a i) (cell a j)) := by
    intro i j hij
    exact disjoint_left.mpr fun x hi hj ↦ hij
      (((cell_iff ha (hp hi)).mp hi).symm.trans ((cell_iff ha (hp hj)).mp hj))
  have hu : (⋃ k, cell a k) = Ici 0 := by
    ext x
    rw [mem_iUnion,mem_Ici]
    exact ⟨fun ⟨k,hk⟩ ↦ hp hk, fun hx ↦ ⟨_, (cell_iff ha hx).mpr rfl⟩⟩
  have hi' : IntegrableOn (fun x ↦ F (grid a x)) (⋃ k, cell a k) := by
    rw [hu,integrableOn_Ici_iff_integrableOn_Ioi]
    exact hi
  have ht := hasSum_integral_iUnion (fun k ↦ show MeasurableSet (cell a k)
    from measurableSet_Ico) hd hi'
  rw [hu,integral_Ici_eq_integral_Ioi] at ht
  convert ht using 1
  funext k
  have he : (∫ x in cell a k, F (grid a x)) = ∫ _ in cell a k, F (rank k / a) := by
    refine setIntegral_congr_fun measurableSet_Ico ?_
    intro x hx
    change F (grid a x) = F _
    rw [grid,(cell_iff ha (hp hx)).mp hx]
  rw [he,setIntegral_const,cell,Real.volume_real_Ico,rank,Nat.cast_add,Nat.cast_one,
    add_div,add_sub_cancel_left,one_div,max_eq_left (inv_nonneg.mpr ha.le)]

def envelope (a b C x : ℝ) := C * min (x ^ a) (x ^ b)

theorem env_int (ha : -1 < a) (hb : b < -1) (C : ℝ) :
    IntegrableOn (envelope a b C) (Ioi 0) := by
  have h₁ : IntegrableOn (fun x : ℝ ↦ x ^ a) (Ioc 0 1) := by
    rw [integrableOn_Ioc_iff_integrableOn_Ioo]
    exact (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr ha
  have h₂ := integrableOn_Ioi_rpow_of_lt hb zero_lt_one
  rw [show Ioi (0 : ℝ) = Ioc 0 1 ∪ Ioi 1 by ext; simp only [mem_Ioi,mem_union,mem_Ioc]; grind]
  apply IntegrableOn.union
  · apply (h₁.const_mul C).congr
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
    rw [envelope,min_eq_left (rpow_le_rpow_of_exponent_ge hx.1 hx.2 (by linarith : b ≤ a))]
  apply (h₂.const_mul C).congr
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  rw [envelope,min_eq_right (rpow_le_rpow_of_exponent_le (le_of_lt hx) (by linarith : b ≤ a))]

def density (s : ℝ) (g : ℝ → E) (x : ℝ) : E := (x ^ (-s)) • g x

structure Test (s b C : ℝ) (g : ℝ → E) : Prop where
  origin : s < 3
  tail : b < s - 1
  nonneg : 0 ≤ C
  cont : Continuous g
  small : ∀ x > 0, ‖g x‖ ≤ C * x ^ 2
  large : ∀ x > 0, ‖g x‖ ≤ C * x ^ b

variable {g : ℝ → E}

omit [CompleteSpace E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E] in
theorem Test.bound (h : Test s b C g) {x y : ℝ} (hx : 0 < x) (hy : x ≤ y) :
    ‖density s g y‖ ≤ envelope (min 0 (2 - s)) (b - s) C x := by
  have hp := hx.trans_le hy
  have aux {p : ℝ} (hr : ‖g y‖ ≤ C * y ^ p) :
      ‖density s g y‖ ≤ C * y ^ (p - s) := by
    rw [density,norm_smul,Real.norm_of_nonneg (rpow_nonneg hp.le _),
      sub_eq_add_neg,rpow_add hp,mul_comm (_ ^ (-s)),← mul_assoc]
    exact mul_le_mul_of_nonneg_right hr (rpow_nonneg hp.le _)
  have h₁ := aux (p := 2) (by simpa using h.small y hp)
  have h₂ := aux (h.large y hp)
  have h₃ : ‖density s g y‖ ≤ C * y ^ (min 0 (2 - s)) := by
    rcases le_total 1 y with h'|h'
    · exact h₂.trans (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_le h'
        (le_min (by linarith [h.tail]) (by linarith [h.tail,h.origin]))) h.nonneg)
    exact h₁.trans (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hp h'
      (min_le_right _ _)) h.nonneg)
  rw [envelope,mul_min_of_nonneg _ _ h.nonneg]
  exact le_min
    (h₃.trans (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos hx hy (min_le_left _ _))
      h.nonneg))
    (h₂.trans (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos hx hy
      (by linarith [h.tail])) h.nonneg))

omit [NormedSpace ℝ E] [CompleteSpace E] [MeasurableSpace E] [BorelSpace E]
  [SecondCountableTopology E] in
theorem Test.env (h : Test s b C g) :
    IntegrableOn (envelope (min 0 (2 - s)) (b - s) C) (Ioi 0) :=
  env_int (lt_min (by norm_num) (by linarith [h.origin])) (by linarith [h.tail]) _

omit [CompleteSpace E] in
theorem Test.integrable (h : Test s b C g) :
    IntegrableOn (density s g) (Ioi 0) := by
  apply h.env.mono' (Measurable.aestronglyMeasurable ?_)
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact h.bound hx le_rfl
  unfold density
  exact (measurable_id.pow_const _).smul h.cont.measurable

omit [CompleteSpace E] [BorelSpace E] [SecondCountableTopology E] in
theorem Test.mesh_meas (_h : Test s b C g) (a : ℝ) :
    Measurable (fun x ↦ density s g (grid a x)) := by
  have hf : Measurable (fun x ↦ ⌊a * x⌋₊) :=
    (show Monotone (Nat.floor : ℝ → ℕ) from fun _ _ h ↦ Nat.floor_mono h).measurable.comp
      (measurable_const.mul measurable_id)
  exact (measurable_of_countable (f := fun k ↦ density s g (rank k / a))).comp hf

theorem Test.grid_int (h : Test s b C g) (ha : 0 < a) :
    IntegrableOn (fun x ↦ density s g (grid a x)) (Ioi 0) := by
  apply h.env.mono' (h.mesh_meas a).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact h.bound hx (grid_ge ha x)

theorem Test.mesh_limit (h : Test s b C g) (hs : 1 < s) :
    Tendsto (fun n ↦ ∫ x in Ioi 0, density s g (grid (scale s n) x)) atTop
      (𝓝 (∫ x in Ioi 0, density s g x)) := by
  apply tendsto_integral_filter_of_dominated_convergence _
    (.of_forall fun n ↦ (h.mesh_meas _).aestronglyMeasurable) _ h.env
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    have hp : 0 < x := hx
    have hc : ContinuousAt (density s g) x := by
      unfold density
      exact (continuousAt_id.rpow_const (Or.inl hp.ne')).smul h.cont.continuousAt
    exact hc.tendsto.comp (grid_limit hs hp)
  filter_upwards [(scale_limit hs).eventually (eventually_gt_atTop 0)] with n hn
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact h.bound hx (grid_ge hn x)

def sum (s : ℝ) (g : ℝ → E) (n : ℕ) :=
  ∑' k, ((n : ℝ) * weight (s, 0) k) • g (rank k / scale s n)

theorem scale_pos (s : ℝ) (hn : 0 < n) : 0 < scale s n := by unfold scale; positivity

theorem Test.hasSum (h : Test s b C g) (hs : 1 < s) (hn : 0 < n) :
    HasSum (fun k ↦ ((n : ℝ) * weight (s, 0) k) • g (rank k / scale s n))
      (∫ x in Ioi 0, density s g (grid (scale s n) x)) := by
  have hp := scale_pos s hn
  convert grid_sum hp (h.grid_int hp) using 1
  funext k
  rw [density,smul_smul,weight_formula]
  simp only [neg_zero,zero_mul,exp_zero,mul_one]
  congr 1
  rw [div_rpow (rank_pos _).le hp.le,rpow_neg hp.le,div_inv_eq_mul]
  rw [← scale_pow hs n, rpow_sub hp, rpow_one]
  ring

theorem Test.limit (h : Test s b C g) (hs : 1 < s) :
    Tendsto (sum s g) atTop (𝓝 (∫ x in Ioi 0, density s g x)) := by
  apply (h.mesh_limit hs).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  exact (h.hasSum hs hn).tsum_eq.symm

end
end Asymptotics.Powbend.Stable
end
