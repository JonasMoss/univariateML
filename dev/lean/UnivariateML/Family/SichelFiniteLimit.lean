module
public import UnivariateML.Family.SichelEndpoint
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

/-! # Cell limits along bounded sequences of Sichel coefficients

Two nearby proper kernels dominate the integrals at a regular point.
At improper points Fatou's lemma forces the normalizer to diverge.
Shifting the index far enough then bounds the numerator for a large
count, and comparison gives the smaller positive counts too.

## Deviations

At an improper point with χ = 0 only the positive cells are treated.
That suffices to classify every sample containing a positive count.
-/

namespace UnivariateML.Sichel
open MixedPoisson

private theorem corners {p : Coeff} (hp : regular (param p)) :
    ∃ a b, a < p.1 ∧ p.1 < b ∧ regular ⟨a, p.2.1/2, p.2.2/2⟩ ∧
      regular ⟨b, p.2.1/2, p.2.2/2⟩ := by
  rcases hp with ⟨hc, hd, hi, hj⟩
  simp only [param] at hc hd hi hj
  rcases hc.eq_or_lt with h|h
  · have hl := hi.resolve_left (by linarith)
    have hd' := hj.resolve_right hl.not_gt
    exact ⟨p.1/2, p.1+1, half_lt_self hl, by linarith,
      ⟨by linarith, by linarith, Or.inr (half_pos hl), Or.inl (half_pos hd')⟩,
      ⟨by linarith, by linarith, Or.inr (by linarith), Or.inl (half_pos hd')⟩⟩
  rcases hd.eq_or_lt with h'|h'
  · have hl := hj.resolve_left (by linarith)
    exact ⟨p.1-1, p.1/2, by linarith, by linarith,
      ⟨by linarith, by linarith, Or.inl (half_pos h), Or.inr (by linarith)⟩,
      ⟨by linarith, by linarith, Or.inl (half_pos h), Or.inr (by linarith)⟩⟩
  exact ⟨p.1-1, p.1+1, by linarith, by linarith,
    domain_regular ⟨half_pos h,half_pos h'⟩,domain_regular ⟨half_pos h,half_pos h'⟩⟩

variable {p : Coeff} {u : ℕ → Coeff}

private theorem half_eventually {v : ℕ → ℝ} {r : ℝ}
    (hv : ∀ n, 0 < v n) (ht : Tendsto v atTop (𝓝 r)) : ∀ᶠ n in atTop, r/2 ≤ v n := by
  rcases (ge_of_tendsto ht (.of_forall fun n ↦ (hv n).le)).eq_or_lt with h|h
  · simpa [← h] using (Eventually.of_forall (fun n ↦ (hv n).le) :
      ∀ᶠ n in atTop, 0 ≤ v n)
  exact (ht.eventually (eventually_gt_nhds (half_lt_self h))).mono fun _ h' ↦ h'.le

theorem tendsto_Z (hu : ∀ n, param (u n) ∈ domain) (ht : Tendsto u atTop (𝓝 p))
    (hp : regular (param p)) : Tendsto (fun n ↦ Z (param (u n))) atTop (𝓝 (Z (param p))) := by
  obtain ⟨a,b,ha,hb,hi,hj⟩ := corners hp
  let B (w : ℝ) := weight ⟨a, p.2.1/2, p.2.2/2⟩ w + weight ⟨b, p.2.1/2, p.2.2/2⟩ w
  refine tendsto_integral_filter_of_dominated_convergence B
    (.of_forall fun n ↦ (weight_measurable (param (u n))).aestronglyMeasurable)
    ?_ ((integrable_regular hi).add (integrable_regular hj)) ?_
  · filter_upwards [ht.fst_nhds.eventually (eventually_gt_nhds ha),
      ht.fst_nhds.eventually (eventually_lt_nhds hb),
      half_eventually (fun n ↦ (hu n).1) ht.snd_nhds.fst_nhds,
      half_eventually (fun n ↦ (hu n).2) ht.snd_nhds.snd_nhds] with n h1 h2 h3 h4
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    have hw' : 0 < w := hw
    have hc := mul_le_mul_of_nonneg_right h3 (inv_pos.mpr hw').le
    have hd := mul_le_mul_of_nonneg_right h4 hw'.le
    rw [Real.norm_of_nonneg (weight_pos _ _).le]
    unfold B
    rcases le_total (Real.log w) 0 with h|h
    · apply le_add_of_le_of_nonneg _ (weight_pos _ _).le
      rw [weight, weight, Real.exp_le_exp]
      simp only [param] at *
      linarith [mul_le_mul_of_nonpos_right h1.le h]
    · apply le_add_of_nonneg_of_le (weight_pos _ _).le
      rw [weight, weight, Real.exp_le_exp]
      simp only [param] at *
      linarith [mul_le_mul_of_nonneg_right h2.le h]
  · apply ae_of_all
    intro w
    exact (show Continuous (fun q ↦ weight (param q) w) by unfold weight param; fun_prop)
      |>.continuousAt.tendsto.comp ht

theorem divergent_Z (hu : ∀ n, param (u n) ∈ domain) (ht : Tendsto u atTop (𝓝 p))
    (hp : ¬ regular (param p)) : Tendsto (fun n ↦ Z (param (u n))) atTop atTop := by
  have hc := ge_of_tendsto ht.snd_nhds.fst_nhds (.of_forall fun n ↦ (hu n).1.le)
  have hd := ge_of_tendsto ht.snd_nhds.snd_nhds (.of_forall fun n ↦ (hu n).2.le)
  have he : liminf (fun n ↦ ENNReal.ofReal (Z (param (u n)))) atTop = ⊤ := by
    by_contra h
    apply hp
    apply regular_of_integrable hc hd
    apply integrable_of_tendsto (G := fun n ↦ weight (param (u n))) _
      (fun n ↦ (weight_measurable _).aestronglyMeasurable)
    · have hz (n : ℕ) : (∫⁻ w, ‖weight (param (u n)) w‖ₑ ∂base) =
          ENNReal.ofReal (Z (param (u n))) := by
        rw [Z, ofReal_integral_eq_lintegral_ofReal (integrable_weight (hu n))
          (ae_of_all _ (fun w ↦ (weight_pos _ w).le))]
        exact lintegral_congr (fun w ↦ Real.eNorm_of_nonneg (weight_pos _ w).le)
      simpa only [hz] using h
    · apply ae_of_all
      intro w
      exact (show Continuous (fun q ↦ weight (param q) w) by unfold weight param; fun_prop)
        |>.continuousAt.tendsto.comp ht
  rw [← ENNReal.tendsto_ofReal_nhds_top]
  refine tendsto_order.mpr ⟨fun a ha ↦ ?_, fun a ha ↦ (not_top_lt ha).elim⟩
  exact eventually_lt_of_lt_liminf (ha.trans_eq he.symm)

noncomputable def shift (p : Coeff) (k : ℕ) : Coeff := (p.1 + k, p.2.1, p.2.2 + 2)

theorem shift_eq (p : Coeff) (k : ℕ) :
    Z (param (shift p k)) = ∫ w, term (param p) k w ∂base := by
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
  rw [term, show w^k = Real.exp (k * Real.log w) by
    rw [Real.exp_nat_mul, Real.exp_log (show 0 < w from hw)]]
  simp only [weight, shift, param, ← Real.exp_add]
  congr 1
  ring

theorem shift_regular {p : Coeff} (hp : regular (param p)) (k : ℕ) :
    regular (param (shift p k)) := by
  rcases hp with ⟨hc, hd, hi, _⟩
  simp only [param] at *
  refine ⟨hc, by dsimp [shift]; linarith, ?_, Or.inl (by dsimp [shift]; linarith)⟩
  exact hi.imp_right fun h ↦ add_pos_of_pos_of_nonneg h (by positivity)

theorem shift_mem {p : Coeff} (hp : param p ∈ domain) (k : ℕ) :
    param (shift p k) ∈ domain := ⟨hp.1, add_pos hp.2 (by norm_num)⟩

theorem shift_mass (p : Coeff) (k : ℕ) :
    boundaryMass (param p) k = Z (param (shift p k)) / Z (param p) / k.factorial := by
  rw [shift_eq, boundaryMass]
  have he : (fun w ↦ weight (param p) w * pmf w k) =
      fun w ↦ term (param p) k w / k.factorial := by
    funext w
    unfold term pmf
    ring
  rw [he, integral_div, div_right_comm]

theorem tendsto_boundaryMass (hu : ∀ n, param (u n) ∈ domain) (ht : Tendsto u atTop (𝓝 p))
    (hp : regular (param p)) (k : ℕ) :
    Tendsto (fun n ↦ mass (param (u n)) k) atTop (𝓝 (boundaryMass (param p) k)) := by
  have he : Tendsto (fun n ↦ shift (u n) k) atTop (𝓝 (shift p k)) :=
    (show Continuous (fun q ↦ shift q k) by unfold shift; fun_prop).continuousAt.tendsto.comp ht
  rw [shift_mass]
  refine (((tendsto_Z (fun n ↦ shift_mem (hu n) k) he (shift_regular hp k)).div
    (tendsto_Z hu ht hp) (regular_Z_pos hp).ne').div_const _).congr' ?_
  exact .of_forall fun n ↦ (shift_mass (u n) k).symm.trans (mass_eq (hu n) k).symm

end UnivariateML.Sichel
end
