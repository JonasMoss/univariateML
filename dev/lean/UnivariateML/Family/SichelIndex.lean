module
public import UnivariateML.Family.SichelRecovery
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

/-! # The Sichel likelihood with only the index free

The recurrence bounds the index on a superlevel of any positive
count mass, in both directions. No GIG asymptotic expansion is needed.

## Deviations

This establishes existence but not uniqueness. Both positive
coefficients are fixed.
-/

namespace UnivariateML.Sichel

open MixedPoisson

theorem open_domain : IsOpen (param ⁻¹' domain) :=
  (isOpen_lt continuous_const continuous_snd.fst).inter
    (isOpen_lt continuous_const continuous_snd.snd)

private theorem weighted_continuous {p : Coeff} (hp : param p ∈ domain)
    {g : ℝ → ℝ} (hg : Measurable g) (hb : ∀ w, 0 < w → |g w| ≤ 1) :
    ContinuousAt (fun x ↦ ∫ w, weight (param x) w * g w ∂base) p := by
  have hc : 0 < p.2.1 := hp.1
  have hd : 0 < p.2.2 := hp.2
  let lo : Parameter := ⟨p.1 - 1, p.2.1/2, p.2.2/2⟩
  let hi : Parameter := ⟨p.1 + 1, p.2.1/2, p.2.2/2⟩
  have hlo : lo ∈ domain := ⟨half_pos hc,half_pos hd⟩
  have hhi : hi ∈ domain := ⟨half_pos hc,half_pos hd⟩
  let B (w : ℝ) := weight lo w + weight hi w
  have hiB : Integrable B base := (integrable_weight hlo).add (integrable_weight hhi)
  refine tendsto_integral_filter_of_dominated_convergence B
    (Eventually.of_forall fun x ↦ ((weight_measurable (param x)).mul hg).aestronglyMeasurable)
    ?_ hiB ?_
  · filter_upwards
      [(continuous_fst.tendsto p).eventually (Ioi_mem_nhds (show p.1-1 < p.1 by linarith)),
       (continuous_fst.tendsto p).eventually (Iio_mem_nhds (show p.1 < p.1+1 by linarith)),
       (continuous_snd.fst.tendsto p).eventually (Ioi_mem_nhds (half_lt_self hc)),
       (continuous_snd.snd.tendsto p).eventually (Ioi_mem_nhds (half_lt_self hd))]
      with x hxl hxh hxc hxd
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    have hw' : 0 < w := hw
    change p.1-1 < x.1 at hxl
    change x.1 < p.1+1 at hxh
    change p.2.1/2 < x.2.1 at hxc
    change p.2.2/2 < x.2.2 at hxd
    rw [Real.norm_eq_abs, abs_mul, abs_of_pos (weight_pos _ _)]
    refine (mul_le_of_le_one_right (weight_pos _ _).le (hb w hw')).trans ?_
    have h1 := mul_lt_mul_of_pos_right hxc (inv_pos.mpr hw')
    have h2 := mul_lt_mul_of_pos_right hxd hw'
    rcases le_total (Real.log w) 0 with h|h
    · apply le_add_of_le_of_nonneg _ (weight_pos _ _).le
      rw [weight,weight,Real.exp_le_exp]
      dsimp [lo,param]
      linarith [mul_le_mul_of_nonpos_right hxl.le h]
    · apply le_add_of_nonneg_of_le (weight_pos _ _).le
      rw [weight,weight,Real.exp_le_exp]
      dsimp [hi,param]
      linarith [mul_le_mul_of_nonneg_right hxh.le h]
  · apply ae_of_all
    intro w
    exact (show Continuous (fun x ↦ weight (param x) w * g w) by
      unfold weight param
      fun_prop).tendsto _

theorem continuousAt_mass {p : Coeff} (hp : param p ∈ domain) (k : ℕ) :
    ContinuousAt (fun q ↦ UnivariateML.Sichel.mass (param q) k) p := by
  have hn := weighted_continuous hp (continuous_pmf k).measurable
    (fun w hw ↦ by rw [abs_of_pos (pmf_pos hw k)]; exact pmf_le_one hw.le k)
  have hd : ContinuousAt (fun q ↦ Z (param q)) p := by
    have h := weighted_continuous hp (measurable_const (a := (1:ℝ))) (by simp)
    simp only [mul_one] at h
    exact h
  apply (hn.div hd (Z_pos hp).ne').congr_of_eventuallyEq
  filter_upwards [open_domain.mem_nhds hp] with q hq
  exact mass_eq hq k


private theorem cell_range {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    0 < cell p k ∧ cell p k ≤ (k.factorial:ℝ) := by
  let _ := mix_probability hp
  have hle : mass p k ≤ 1 := MixedPoisson.mass_le_one measurable_id (mix_ae_pos p) _
  exact ⟨mul_pos (by positivity) (mass_pos hp _),mul_le_of_le_one_right (by positivity) hle⟩

/-- The recurrence traps the product of the shifted index and the
observed cell probability between two fixed constants. -/
theorem cell_index_bound {p : Parameter} (hp : p ∈ domain) (j : ℕ) :
    |p.index + j + 1| * cell p (j+1) ≤
      (p.psi/2+1)*((j+2).factorial:ℝ) + p.chi/2*(j.factorial:ℝ) := by
  have h := recurrence hp j
  have hc := hp.1
  have hd := hp.2
  have h1 := mul_le_mul_of_nonneg_left (cell_range hp j).2 hc.le
  have h2 := mul_le_mul_of_nonneg_left (cell_range hp (j+2)).2
    (show 0 ≤ p.psi+2 by linarith)
  rw [← abs_of_pos (cell_range hp (j+1)).1, ← abs_mul, abs_le]
  have h3 := mul_pos hc (cell_range hp j).1
  have h4 := mul_pos (show 0 < p.psi+2 by linarith) (cell_range hp (j+2)).1
  constructor <;> linarith

theorem exists_index {x : ℕ → ℕ} {n i : ℕ} (hi : i < n) (hx : 0 < x i)
    {c d : ℝ} (hc : 0 < c) (hd : 0 < d) :
    ∃ u, IsMaxOn (fun t ↦ logLikelihood x n ⟨t, c, d⟩) univ u := by
  obtain ⟨j,hj⟩ := Nat.exists_eq_succ_of_ne_zero hx.ne'
  let f (t : ℝ) := logLikelihood x n ⟨t, c, d⟩
  have hp (t : ℝ) : (⟨t, c, d⟩ : Parameter) ∈ domain := ⟨hc,hd⟩
  have hcont : Continuous f := by
    apply continuous_finsetSum
    intro a _
    apply continuous_iff_continuousAt.mpr
    intro t
    have he : ContinuousAt (fun u ↦ (u,c,d)) t := by fun_prop
    have hh := (continuousAt_mass (p := (t,c,d)) (hp t) (x a)).comp
      (f := fun u ↦ (u,c,d)) he
    exact hh.log (mass_pos (hp t) (x a)).ne'
  let A := (d/2+1)*((j+2).factorial:ℝ) + c/2*(j.factorial:ℝ)
  let B := ((j+1).factorial:ℝ)*Real.exp (f 0)
  have hB : 0 < B := by unfold B; positivity
  have hbound (t : ℝ) (ht : f 0 ≤ f t) : |t+j+1| ≤ A/B := by
    let _ := mix_probability (hp t)
    have hmass (k : ℕ) : mass ⟨t, c, d⟩ k ≤ 1 :=
      MixedPoisson.mass_le_one measurable_id (mix_ae_pos _) _
    have h := Finset.single_le_sum (f := fun a ↦ -Real.log (mass ⟨t, c, d⟩ (x a)))
      (fun a _ ↦ neg_nonneg.mpr (Real.log_nonpos (mass_pos (hp t) _).le (hmass _)))
      (Finset.mem_range.mpr hi)
    rw [Finset.sum_neg_distrib, neg_le_neg_iff,hj] at h
    have hl : Real.exp (f 0) ≤ mass ⟨t, c, d⟩ (j+1) :=
      (Real.exp_le_exp.mpr (ht.trans h)).trans_eq (Real.exp_log (mass_pos (hp t) _))
    exact (le_div_iff₀ hB).mpr ((mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_left hl (by positivity)) (abs_nonneg _)).trans
      (cell_index_bound (hp t) j))
  let D := {t : ℝ | f 0 ≤ f t}
  have hk : IsCompact D := by
    apply Metric.isCompact_iff_isClosed_bounded.mpr
    refine ⟨isClosed_le continuous_const hcont,isBounded_iff_forall_norm_le.mpr ?_⟩
    refine ⟨A/B+j+1, fun t ht ↦ ?_⟩
    rw [Real.norm_eq_abs,abs_le]
    constructor <;> linarith [(abs_le.mp (hbound t ht)).1,(abs_le.mp (hbound t ht)).2]
  obtain ⟨u,hu,hmax⟩ := hk.exists_isMaxOn ⟨0,show f 0 ≤ f 0 from le_rfl⟩ hcont.continuousOn
  refine ⟨u,?_⟩
  intro t _
  rcases le_total (f 0) (f t) with h|h
  · exact hmax h
  · exact h.trans hu
end UnivariateML.Sichel
end
