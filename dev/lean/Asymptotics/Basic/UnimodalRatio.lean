module

public import Asymptotics.Wald.BlocksEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A strict log likelihood envelope from a limit of density ratios

Fatou's lemma permits loss of mass at the boundary. The square root
tangent inequality gives a real upper envelope even when the limiting
ratio vanishes. Strictness only needs the limiting ratio to differ from
one on a set of positive probability.

## Deviations

The ratio limit and separation from the true law are input hypotheses.
The normalizing factor for the log likelihood has a finite positive limit
in this lemma.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory
open scoped ENNReal

namespace Asymptotics.Unimodal

noncomputable section

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem strict_sqrt {r : ℝ → ℝ} (hi : Integrable r ν) (hn : ∀ x, 0 ≤ r x)
    (he : (∫ x, r x ∂ν) ≤ 1) (hd : ¬ ∀ᵐ x ∂ν, r x = 1) :
    Integrable (fun x ↦ 2 * (sqrt (r x) - 1)) ν ∧
      (∫ x, 2 * (sqrt (r x) - 1) ∂ν) < 0 := by
  let f (x : ℝ) := 2 * (sqrt (r x) - 1)
  have hb (x : ℝ) : f x ≤ r x - 1 := by
    unfold f
    nlinarith [sq_nonneg (sqrt (r x) - 1),sq_sqrt (hn x)]
  have hf : Integrable f ν := by
    have hm := hi.aemeasurable
    refine (hi.add (integrable_const 2)).mono' (f := f) (by unfold f; fun_prop) ?_
    refine ae_of_all _ fun x ↦ ?_
    have h := hb x
    rw [Real.norm_eq_abs,abs_le]
    change -(r x + 2) ≤ f x ∧ f x ≤ r x + 2
    unfold f at *
    constructor <;> linarith [hn x,sqrt_nonneg (r x)]
  have hj : Integrable (fun x ↦ r x - 1 - f x) ν :=
    (hi.sub (integrable_const 1)).sub hf
  have hp : 0 < (∫ x, r x - 1 - f x ∂ν) := by
    refine lt_of_le_of_ne (integral_nonneg fun x ↦ sub_nonneg.mpr (hb x)) ?_
    intro h
    apply hd
    have hh := (integral_eq_zero_iff_of_nonneg (fun x ↦ sub_nonneg.mpr (hb x)) hj).mp h.symm
    filter_upwards [hh] with x hx
    change r x - 1 - f x = 0 at hx
    unfold f at hx
    have hz : (sqrt (r x) - 1)^2 = 0 := by nlinarith [sq_sqrt (hn x)]
    have ho := sub_eq_zero.mp (sq_eq_zero_iff.mp hz)
    exact (sq_sqrt (hn x)).symm.trans (by rw [ho,one_pow])
  rw [integral_sub (show Integrable (fun x ↦ r x - 1) ν from hi.sub (integrable_const 1)) hf,
    integral_sub hi (integrable_const 1),integral_const,probReal_univ,one_smul] at hp
  exact ⟨hf,show (∫ x, f x ∂ν) < 0 by linarith⟩

omit [IsProbabilityMeasure ν] in
theorem ratio_mass {Z : ℕ → ℝ → ℝ≥0∞} {r : ℝ → ℝ≥0∞}
    (hm : ∀ k, Measurable (Z k)) (hi : ∀ k, (∫⁻ x, Z k x ∂ν) = 1)
    (hl : ∀ᵐ x ∂ν, Tendsto (fun k ↦ Z k x) atTop (𝓝 (r x))) :
    (∫⁻ x, r x ∂ν) ≤ 1 := by
  have ht := lintegral_liminf_le (μ := ν) (u := atTop) hm
  have he : (fun x ↦ liminf (fun k ↦ Z k x) atTop) =ᵐ[ν] r :=
    hl.mono fun _ h ↦ h.liminf_eq
  rw [lintegral_congr_ae he] at ht
  simpa only [hi,liminf_const] using ht

theorem ratio_floor {r : ℝ → ℝ≥0∞} (hm : Measurable r) (hi : (∫⁻ x, r x ∂ν) ≤ 1)
    (hd : ¬ ∀ᵐ x ∂ν, (r x).toReal = 1) {k : ℝ} (hk : 0 < k) :
    Integrable (fun x ↦ 2 * (sqrt (r x).toReal - 1) / k) ν ∧
      (∫ x, 2 * (sqrt (r x).toReal - 1) / k ∂ν) < 0 := by
  have hn := (hi.trans_lt ENNReal.one_lt_top).ne
  have hj := integrable_toReal_of_lintegral_ne_top hm.aemeasurable hn
  have he : (∫ x, (r x).toReal ∂ν) ≤ 1 := by
    rw [integral_toReal hm.aemeasurable (ae_lt_top hm hn)]
    simpa using ENNReal.toReal_mono ENNReal.one_ne_top hi
  obtain ⟨hu,hv⟩ := strict_sqrt hj (fun _ ↦ ENNReal.toReal_nonneg) he hd
  exact ⟨hu.div_const _,by rw [integral_div]; exact div_neg_of_neg_of_pos hv hk⟩

theorem upper_near {Θ : Type*} {F : Filter Θ} {d b : Θ → ℝ} {k : ℝ} {v : ℝ≥0∞}
    (hb : Tendsto b F (𝓝 k)) (hk : 0 < k) (hv : v ≠ ∞)
    (hl : Tendsto (fun q ↦ ENNReal.ofReal (exp (d q))) F (𝓝 v))
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ q in F, d q / b q ≤ 2 * (sqrt v.toReal - 1) / k + ε := by
  have he' : Tendsto (fun q ↦ exp (d q)) F (𝓝 v.toReal) := by
    simpa only [Function.comp_def,ENNReal.toReal_ofReal (exp_pos _).le] using
      (ENNReal.tendsto_toReal hv).comp hl
  have ht := (((he'.sqrt.sub_const 1).const_mul (2 : ℝ)).div hb hk.ne')
  filter_upwards [hb.eventually (lt_mem_nhds hk),
    ht.eventually (gt_mem_nhds (lt_add_of_pos_right _ he))] with q hq hu
  refine le_trans (div_le_div_of_nonneg_right ?_ hq.le) hu.le
  have hs : exp (d q) = (exp (d q / 2)) ^ 2 := by rw [sq, ← exp_add]; congr 1; ring
  dsimp only
  rw [hs, sqrt_sq (exp_pos _).le]
  linarith [Real.add_one_le_exp (d q / 2)]

end
end Asymptotics.Unimodal
end
