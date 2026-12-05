module

public import PaperLib.Probability.FunctionalLimit.LindebergDonsker
public import PaperLib.Probability.FunctionalLimit.PathFunctionals

import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky
import Mathlib.MeasureTheory.Measure.LevyConvergence
import TauCeti.MeasureTheory.Integral.Bind
import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Map
import TauCeti.MeasureTheory.Measure.Prod
import TauCeti.Probability.Distributions.Rademacher.Basic

/-!
# Standardized Donsker FCLT, Path-Space Slutsky Perturbations, and Quenched-to-Annealed Limits

Builds on `PaperLib.Probability.FunctionalLimit.LindebergDonsker`:
Wiener scale invariance, path-space scale/drift Slutsky perturbations, standardized/Lyapunov/drifted
row-wise i.i.d. `brokenLine` Donsker corollaries, continuous-mapping corollaries (`supVal`, `‖·‖`,
`unitIntegral`), kernel-mixture and deterministic-limit quenched-to-annealed weak convergence on
product probability spaces, and concrete `[Nontrivial]` Rademacher/spike witnesses.

## Main declarations

* `ProbabilityTheory.isWienerMeasure_map_smul`, `ProbabilityTheory.map_smul_wienerMeasure`,
  `ProbabilityTheory.coe_map_smul_wienerMeasure`,
  `MeasureTheory.TendstoInDistribution.smul_of_tendsto_measure_abs_sub_ge`,
  `MeasureTheory.ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge`,
  `MeasureTheory.TendstoInDistribution.add_of_tendsto_measure_norm_ge`,
  `MeasureTheory.ProbabilityMeasure.tendsto_add_of_tendsto_measure_norm_ge`,
  `MeasureTheory.TendstoInDistribution.smul_add_of_tendsto_measure_ge`,
  `MeasureTheory.ProbabilityMeasure.tendsto_smul_add_of_tendsto_measure_ge`,
  `ProbabilityTheory.tendsto_brokenLine_sub_mean_stdWienerMeasure_of_iid`,
  `ProbabilityTheory.tendstoInDistribution_brokenLine_sub_mean_of_iid`,
  `ProbabilityTheory.tendsto_brokenLine_sub_mean_stdWienerMeasure_of_lyapunov`,
  `ProbabilityTheory.tendsto_brokenLine_sub_mean_wienerMeasure_of_iid_tendsto_var`,
  `ProbabilityTheory.tendsto_brokenLine_sub_const_of_tendsto_sub_seq`,
  `ProbabilityTheory.tendsto_brokenLine_sub_const_wienerMeasure_of_iid`,
  `ProbabilityTheory.tendsto_supVal_of_tendsto_wienerMeasure`,
  `ProbabilityTheory.tendsto_norm_of_tendsto_wienerMeasure`,
  `ProbabilityTheory.tendsto_unitIntegral_of_tendsto_wienerMeasure`,
  `ProbabilityTheory.tendsto_supVal_brokenLine_of_isLindebergArray`,
  `ProbabilityTheory.tendsto_norm_brokenLine_of_isLindebergArray`,
  `ProbabilityTheory.tendsto_unitIntegral_brokenLine_of_isLindebergArray`,
  `MeasureTheory.tendsto_prod_map_bind_of_ae_tendsto`,
  `MeasureTheory.tendsto_prod_map_bind_of_ae_tendsto_countable`,
  `MeasureTheory.tendsto_prod_map_of_ae_tendsto_cond`,
  `MeasureTheory.tendsto_prod_map_of_ae_tendsto_cond'`,
  `MeasureTheory.tendstoInDistribution_prod_of_ae_tendsto`,
  `ProbabilityTheory.exists_rademacher_brokenLine_and_spike_witness`
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace WithLp
open scoped ENNReal NNReal RealInnerProductSpace Topology

/-! ### Wiener measure scale invariance -/

namespace ProbabilityTheory

section WienerScale

/-- Pushing a variance-`v` Wiener measure forward by `γ ↦ c • γ` yields a Wiener measure with
variance `c ^ 2 * v`. -/
theorem isWienerMeasure_map_smul {v : ℝ≥0} {W : Measure C(unitInterval, ℝ)}
    (hW : IsWienerMeasure v W) (c : ℝ) :
    IsWienerMeasure (Real.toNNReal (c ^ 2) * v)
      (W.map (fun γ : C(unitInterval, ℝ) ↦ c • γ)) := by
  have hprob : IsProbabilityMeasure W := hW.isProbabilityMeasure
  rw [isWienerMeasure_iff]; intro J
  have hsmul : Measurable (fun γ : C(unitInterval, ℝ) ↦ c • γ) :=
    (continuous_const_smul c).measurable
  rw [Measure.map_map (ContinuousMap.continuous_evalFinset J).measurable hsmul,
    show ContinuousMap.evalFinset J ∘ (fun γ : C(unitInterval, ℝ) ↦ c • γ) =
      (fun x : J → ℝ ↦ c • x) ∘ ContinuousMap.evalFinset J by ext; simp,
    ← Measure.map_map (continuous_const_smul c).measurable
      (ContinuousMap.continuous_evalFinset J).measurable, hW.map_evalFinset J]
  have h_lp : ((wienerFDD v J).map (fun x : J → ℝ ↦ c • x)).map (toLp 2) =
      (wienerFDD (Real.toNNReal (c ^ 2) * v) J).map (toLp 2) := by
    refine Measure.ext_of_charFun ?_; ext ξ
    rw [Measure.map_map (PiLp.continuous_toLp 2 _).measurable (continuous_const_smul c).measurable,
      show (toLp 2 : (J → ℝ) → EuclideanSpace ℝ J) ∘ (fun x : J → ℝ ↦ c • x) =
        (fun y : EuclideanSpace ℝ J ↦ c • y) ∘ toLp 2 from funext fun _ ↦ rfl,
      ← Measure.map_map (continuous_const_smul c).measurable (PiLp.continuous_toLp 2 _).measurable,
      charFun_apply, integral_map (continuous_const_smul c).measurable.aemeasurable (by fun_prop)]
    have hinner : ∀ y : EuclideanSpace ℝ J, ⟪c • y, ξ⟫ = ⟪y, c • ξ⟫ := fun y ↦ by
      rw [inner_smul_left, inner_smul_right, conj_trivial]
    simp_rw [hinner, ← charFun_apply, charFun_map_toLp_wienerFDD]
    congr 2; rw [neg_inj]; refine congrArg Complex.ofReal ?_
    simp only [PiLp.smul_apply, smul_eq_mul, NNReal.coe_mul, Real.coe_toNNReal _ (sq_nonneg c),
      Finset.mul_sum]
    exact Finset.sum_congr rfl fun x _ ↦ Finset.sum_congr rfl fun y _ ↦ by ring
  have h_inv (μ : Measure (J → ℝ)) : (μ.map (toLp 2)).map ofLp = μ := by
    rw [Measure.map_map (PiLp.continuous_ofLp 2 _).measurable (PiLp.continuous_toLp 2 _).measurable]
    simp [Function.comp_def]
  rw [← h_inv ((wienerFDD v J).map (fun x : J → ℝ ↦ c • x)), h_lp, h_inv]

/-- Pushing `wienerMeasure v` forward by `γ ↦ c • γ` yields `wienerMeasure (c ^ 2 * v)`. -/
@[simp]
theorem map_smul_wienerMeasure (v : ℝ≥0) (c : ℝ) :
    (wienerMeasure v).map (fun γ : C(unitInterval, ℝ) ↦ c • γ) =
      wienerMeasure (Real.toNNReal (c ^ 2) * v) :=
  ProbabilityMeasure.toMeasure_injective <| by
    rw [ProbabilityMeasure.toMeasure_map]
    exact eq_wienerMeasure_of_isWienerMeasure
      (isWienerMeasure_map_smul (isWienerMeasure_wienerMeasure v) c)

/-- Measure-level coercion form of `ProbabilityTheory.map_smul_wienerMeasure`. -/
@[simp]
theorem coe_map_smul_wienerMeasure (v : ℝ≥0) (c : ℝ) :
    (wienerMeasure v : Measure C(unitInterval, ℝ)).map (fun γ : C(unitInterval, ℝ) ↦ c • γ) =
      (wienerMeasure (Real.toNNReal (c ^ 2) * v) : Measure C(unitInterval, ℝ)) :=
  eq_wienerMeasure_of_isWienerMeasure (isWienerMeasure_map_smul (isWienerMeasure_wienerMeasure v) c)

end WienerScale

end ProbabilityTheory

/-! ### Path-space scale and uniform-drift Slutsky perturbations -/

namespace MeasureTheory

section PathSlutsky

variable {ι : Type*} {l : Filter ι} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [SecondCountableTopology E]
  [MeasurableSpace E] [BorelSpace E]

omit [NormedSpace ℝ E] [SecondCountableTopology E] in
private lemma tendstoInDistribution_id_of_tendsto_pm {W : (i : ι) → Ω i → E}
    {ν : ProbabilityMeasure E} (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 ν)) :
    TendstoInDistribution W l (id : E → E) P (ν : Measure E) where
  forall_aemeasurable := hW_meas
  aemeasurable_limit := aemeasurable_id
  tendsto := by
    rw [show (⟨(ν : Measure E).map id, inferInstance⟩ : ProbabilityMeasure E) = ν from
      ProbabilityMeasure.toMeasure_injective (by simp)]
    exact hW.congr fun i ↦ ProbabilityMeasure.toMeasure_injective rfl

/-- **Path-space scalar-multiplication Slutsky theorem (`TendstoInDistribution` form).** -/
theorem TendstoInDistribution.smul_of_tendsto_measure_abs_sub_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {W₀ : Ω' → E} {c_seq : (i : ι) → Ω i → ℝ} {c : ℝ}
    (hW : TendstoInDistribution W l W₀ P P') (hc_meas : ∀ i, AEMeasurable (c_seq i) (P i))
    (hc : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ |c_seq i ω - c|}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ c_seq i ω • W i ω) l (fun ω' ↦ c • W₀ ω') P P' :=
  hW.continuous_comp_prodMk_of_tendsto_measure_dist_ge (c := c)
    (g := fun p : E × ℝ ↦ p.2 • p.1) (continuous_snd.smul continuous_fst) hc_meas
    (fun ε hε ↦ by simpa only [Function.comp_def, Real.dist_eq, measureReal_def,
      ENNReal.toReal_zero] using (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (hc ε hε))

/-- **Path-space scalar-multiplication Slutsky theorem (`ProbabilityMeasure` form).** -/
theorem ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {ν : ProbabilityMeasure E} {c_seq : (i : ι) → Ω i → ℝ} {c : ℝ}
    (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 ν))
    (hc_meas : ∀ i, AEMeasurable (c_seq i) (P i))
    (hc : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ |c_seq i ω - c|}) l (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure E)
      (fun i ↦ ((P i).map (fun ω ↦ c_seq i ω • W i ω)).toProbabilityMeasure)
      l (𝓝 (ν.map (fun x : E ↦ c • x))) := by
  have hres := ((tendstoInDistribution_id_of_tendsto_pm hW_meas
    hW).smul_of_tendsto_measure_abs_sub_ge hc_meas hc).tendsto
  rw [show (⟨(ν : Measure E).map (fun x ↦ c • id x), inferInstance⟩ : ProbabilityMeasure E) =
    ν.map (fun x : E ↦ c • x) from ProbabilityMeasure.toMeasure_injective (by simp)] at hres
  exact hres.congr fun i ↦ ProbabilityMeasure.toMeasure_injective rfl

omit [NormedSpace ℝ E] in
/-- **Additive path-space Slutsky perturbation (`TendstoInDistribution` form).** -/
theorem TendstoInDistribution.add_of_tendsto_measure_norm_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {W₀ : Ω' → E} {R : (i : ι) → Ω i → E}
    (hW : TendstoInDistribution W l W₀ P P') (hR_meas : ∀ i, AEMeasurable (R i) (P i))
    (hR : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ ‖R i ω‖}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ W i ω + R i ω) l W₀ P P' :=
  tendstoInDistribution_of_tendsto_measure_dist_ge' hW
    (fun i ↦ (hW.forall_aemeasurable i).add (hR_meas i))
    (fun ε hε ↦ (hR ε hε).congr fun i ↦ by simp only [dist_eq_norm, add_sub_cancel_left])

omit [NormedSpace ℝ E] in
/-- **Additive path-space Slutsky perturbation (`ProbabilityMeasure` form).** -/
theorem ProbabilityMeasure.tendsto_add_of_tendsto_measure_norm_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {ν : ProbabilityMeasure E} {R : (i : ι) → Ω i → E}
    (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 ν))
    (hR_meas : ∀ i, AEMeasurable (R i) (P i))
    (hR : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ ‖R i ω‖}) l (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure E)
      (fun i ↦ ((P i).map (fun ω ↦ W i ω + R i ω)).toProbabilityMeasure) l (𝓝 ν) := by
  have hres := ((tendstoInDistribution_id_of_tendsto_pm hW_meas
    hW).add_of_tendsto_measure_norm_ge hR_meas hR).tendsto
  rw [show (⟨(ν : Measure E).map id, inferInstance⟩ : ProbabilityMeasure E) = ν from
    ProbabilityMeasure.toMeasure_injective (by simp)] at hres
  exact hres.congr fun i ↦ ProbabilityMeasure.toMeasure_injective rfl

/-- **Combined scale-and-drift Slutsky theorem (`TendstoInDistribution` form).** -/
theorem TendstoInDistribution.smul_add_of_tendsto_measure_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {W₀ : Ω' → E} {c_seq : (i : ι) → Ω i → ℝ} {c : ℝ}
    {R : (i : ι) → Ω i → E} (hW : TendstoInDistribution W l W₀ P P')
    (hc_meas : ∀ i, AEMeasurable (c_seq i) (P i))
    (hc : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ |c_seq i ω - c|}) l (𝓝 0))
    (hR_meas : ∀ i, AEMeasurable (R i) (P i))
    (hR : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ ‖R i ω‖}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ c_seq i ω • W i ω + R i ω) l (fun ω' ↦ c • W₀ ω') P P' :=
  (hW.smul_of_tendsto_measure_abs_sub_ge hc_meas hc).add_of_tendsto_measure_norm_ge hR_meas hR

/-- **Combined scale-and-drift Slutsky theorem (`ProbabilityMeasure` form).** -/
theorem ProbabilityMeasure.tendsto_smul_add_of_tendsto_measure_ge [l.IsCountablyGenerated]
    {W : (i : ι) → Ω i → E} {ν : ProbabilityMeasure E} {c_seq : (i : ι) → Ω i → ℝ} {c : ℝ}
    {R : (i : ι) → Ω i → E} (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 ν))
    (hc_meas : ∀ i, AEMeasurable (c_seq i) (P i))
    (hc : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ |c_seq i ω - c|}) l (𝓝 0))
    (hR_meas : ∀ i, AEMeasurable (R i) (P i))
    (hR : ∀ ε > 0, Tendsto (fun i ↦ (P i) {ω | ε ≤ ‖R i ω‖}) l (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure E)
      (fun i ↦ ((P i).map (fun ω ↦ c_seq i ω • W i ω + R i ω)).toProbabilityMeasure)
      l (𝓝 (ν.map (fun x : E ↦ c • x))) :=
  ProbabilityMeasure.tendsto_add_of_tendsto_measure_norm_ge
    (fun i ↦ (hc_meas i).smul (hW_meas i))
    (ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge hW_meas hW hc_meas hc) hR_meas hR

end PathSlutsky

end MeasureTheory

/-! ### Standardized, Lyapunov, and uniform-drift row-wise i.i.d. `brokenLine` Donsker theorems -/

namespace ProbabilityTheory

section StandardizedIidDonsker

private lemma tendsto_floor_mul_div_atTop {k : ℕ → ℕ} (hk : Tendsto k atTop atTop)
    (t : unitInterval) :
    Tendsto (fun n ↦ (⌊(k n : ℝ) * (t : ℝ)⌋₊ : ℝ) / (k n : ℝ)) atTop (𝓝 (t : ℝ)) := by
  let hk' : Tendsto (fun n : ℕ ↦ (k n : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hk
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using (tendsto_const_nhds (x := (t : ℝ))).sub hk'.inv_tendsto_atTop)
    tendsto_const_nhds ?_ ?_
  · filter_upwards [hk.eventually (Filter.Ici_mem_atTop 1)] with n hn
    have hkn : (0 : ℝ) < k n := Nat.cast_pos.mpr hn
    have hlt := Nat.lt_floor_add_one ((k n : ℝ) * (t : ℝ))
    rw [le_div_iff₀ hkn, sub_mul, inv_mul_cancel₀ hkn.ne']; linarith
  · filter_upwards [hk.eventually (Filter.Ici_mem_atTop 1)] with n hn
    have hkn : (0 : ℝ) < k n := Nat.cast_pos.mpr hn
    exact (div_le_iff₀ hkn).mpr ((Nat.floor_le (mul_nonneg hkn.le t.2.1)).trans_eq (mul_comm _ _))

/-- **Standardized Row-Wise i.i.d. Donsker Principle (`ProbabilityMeasure` form).** -/
theorem tendsto_brokenLine_sub_mean_stdWienerMeasure_of_iid
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop)
    {Y : (n : ℕ) → ℕ → Ω n → ℝ} (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hrow : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)) ∧ 0 < Var[Y n 0; P n])
    (hlind : ∀ ε > 0, Tendsto (fun n ↦ (Var[Y n 0; P n])⁻¹ * ∫ ω in {ω |
      ε * √((k n : ℝ) * Var[Y n 0; P n]) < |Y n 0 ω - (P n)[Y n 0]|},
      (Y n 0 ω - (P n)[Y n 0]) ^ 2 ∂P n) atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])), inferInstance⟩)
      atTop (𝓝 stdWienerMeasure) := by
  obtain ⟨N₀, hN₀⟩ := eventually_atTop.mp hrow
  refine (tendsto_add_atTop_iff_nat (f := fun n ↦ (⟨(P n).map (fun ω ↦
    (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹ • brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])),
    inferInstance⟩ : ProbabilityMeasure C(unitInterval, ℝ))) N₀).mp ?_
  let P' : (n : ℕ) → Measure (Ω (n + N₀)) := fun n ↦ P (n + N₀)
  let k' : ℕ → ℕ := fun n ↦ k (n + N₀)
  let μ' : ℕ → ℝ := fun n ↦ (P (n + N₀))[Y (n + N₀) 0]
  let v' : ℕ → ℝ := fun n ↦ Var[Y (n + N₀) 0; P (n + N₀)]
  let s' : ℕ → ℝ := fun n ↦ (√((k' n : ℝ) * v' n))⁻¹
  let X' : (n : ℕ) → ℕ → Ω (n + N₀) → ℝ := fun n j ω ↦ s' n * (Y (n + N₀) j ω - μ' n)
  have hk' : Tendsto k' atTop atTop := hk.comp (tendsto_add_atTop_nat N₀)
  have hrow' n := hN₀ (n + N₀) (Nat.le_add_left N₀ n)
  have hY0_L2 n : MemLp (Y (n + N₀) 0) 2 (P' n) := memLp_two_of_variance_ne_zero
    (hmeas (n + N₀) 0 (hrow' n).1).aestronglyMeasurable (hrow' n).2.2.2.ne'
  have hindep' n : iIndepFun (fun j : Fin (k' n) ↦ X' n j) (P' n) :=
    (hrow' n).2.1.comp (fun _ y ↦ s' n * (y - μ' n)) (fun _ ↦ by fun_prop)
  have hX_L2 n {j : ℕ} (hj : j < k' n) : MemLp (X' n j) 2 (P' n) :=
    ((((hrow' n).2.2.1 j hj).memLp_iff.mpr (hY0_L2 n)).sub (memLp_const _)).const_mul _
  have hmean' n {j : ℕ} (hj : j < k' n) : ∫ ω, X' n j ω ∂P' n = 0 := by
    have hYj_int : Integrable (Y (n + N₀) j) (P' n) :=
      ((hrow' n).2.2.1 j hj).integrable_iff.mpr ((hY0_L2 n).integrable one_le_two)
    dsimp only [X', μ', P']
    rw [integral_const_mul, integral_sub hYj_int (integrable_const _), integral_const,
      probReal_univ, smul_eq_mul, one_mul, ((hrow' n).2.2.1 j hj).integral_eq, sub_self, mul_zero]
  have hid_X n {j : ℕ} (hj : j < k' n) : IdentDistrib (X' n j) (X' n 0) (P' n) (P' n) :=
    ((hrow' n).2.2.1 j hj).comp (u := fun y ↦ s' n * (y - μ' n)) (by fun_prop)
  have hX_sq n {j : ℕ} (hj : j < k' n) : ∫ ω, X' n j ω ^ 2 ∂P' n = (k' n : ℝ)⁻¹ := by
    have hsq := ((hid_X n hj).comp (u := fun y ↦ y ^ 2) (by fun_prop)).integral_eq
    dsimp only [Function.comp_def] at hsq; rw [hsq]
    simp only [X', mul_pow, integral_const_mul]; dsimp only [s', v', μ', P', k']
    rw [← variance_eq_integral (hmeas (n + N₀) 0 (hrow' n).1), inv_pow,
      Real.sq_sqrt (mul_pos (Nat.cast_pos.mpr (hrow' n).1) (hrow' n).2.2.2).le]
    field_simp [(Nat.cast_pos.mpr (hrow' n).1).ne', (hrow' n).2.2.2.ne']
  have hlind' : IsLindebergArray X' k' P' := by
    rw [isLindebergArray_iff]; refine ⟨fun n j hj ↦ hX_L2 n hj, fun ε hε ↦ ?_⟩
    refine ((hlind ε hε).comp (tendsto_add_atTop_nat N₀)).congr fun n ↦ ?_
    have hk'0 : (k' n : ℝ) ≠ 0 := (Nat.cast_pos.mpr (hrow' n).1).ne'
    have hterm j (hj : j ∈ Finset.range (k' n)) :
        ∫ ω in {ω | ε < |X' n j ω|}, X' n j ω ^ 2 ∂P' n = (k' n : ℝ)⁻¹ * (v' n)⁻¹ *
          ∫ ω in {ω | ε * √((k' n : ℝ) * v' n) < |Y (n + N₀) 0 ω - μ' n|},
            (Y (n + N₀) 0 ω - μ' n) ^ 2 ∂P' n := by
      have hjk := Finset.mem_range.mp hj
      have hpre (m : ℕ) : {ω : Ω (n + N₀) | ε < |X' n m ω|} =
          (X' n m) ⁻¹' {y : ℝ | ε < |y|} := rfl
      rw [hpre j, ← setIntegral_map (measurableSet_lt measurable_const continuous_abs.measurable)
          (measurable_id'.pow_const 2).aestronglyMeasurable (hX_L2 n hjk).aemeasurable
          (f := fun y : ℝ ↦ y ^ 2) (g := X' n j), (hid_X n hjk).map_eq,
        setIntegral_map (measurableSet_lt measurable_const continuous_abs.measurable)
          (measurable_id'.pow_const 2).aestronglyMeasurable (hX_L2 n (hrow' n).1).aemeasurable
          (f := fun y : ℝ ↦ y ^ 2) (g := X' n 0), ← hpre 0]
      have hset_eq : {ω : Ω (n + N₀) | ε < |X' n 0 ω|} =
          {ω | ε * √((k' n : ℝ) * v' n) < |Y (n + N₀) 0 ω - μ' n|} := by
        ext ω; simp only [Set.mem_ofPred_eq, X', s', abs_mul]
        have hpos_rt : 0 < √((k' n : ℝ) * v' n) :=
          Real.sqrt_pos.mpr (mul_pos (Nat.cast_pos.mpr (hrow' n).1) (hrow' n).2.2.2)
        rw [abs_of_pos (inv_pos.mpr hpos_rt), inv_mul_eq_div, lt_div_iff₀ hpos_rt]
      rw [hset_eq, show (fun ω ↦ X' n 0 ω ^ 2) = fun ω ↦ s' n ^ 2 * (Y (n + N₀) 0 ω - μ' n) ^ 2
        from funext fun ω ↦ by dsimp only [X']; ring, integral_const_mul]
      congr 1; dsimp only [s']
      rw [inv_pow, Real.sq_sqrt (mul_pos (Nat.cast_pos.mpr (hrow' n).1) (hrow' n).2.2.2).le,
        mul_inv]
    rw [Finset.sum_congr rfl hterm, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
      ← mul_assoc, ← mul_assoc, mul_inv_cancel₀ hk'0, one_mul]; rfl
  have hvar' (t : unitInterval) : Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k' n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X' n j ω ^ 2 ∂P' n) atTop (𝓝 (((1 : ℝ≥0) : ℝ) * (t : ℝ))) := by
    rw [NNReal.coe_one, one_mul]
    refine (tendsto_floor_mul_div_atTop hk' t).congr fun n ↦ ?_
    have hfl_le : ⌊(k' n : ℝ) * (t : ℝ)⌋₊ ≤ k' n :=
      Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg _) t.2.2)
    rw [Finset.sum_congr rfl fun j hj ↦ hX_sq n ((Finset.mem_range.mp hj).trans_le hfl_le),
      Finset.sum_const, Finset.card_range, nsmul_eq_mul]; rfl
  refine (tendsto_brokenLine_wienerMeasure_of_isLindebergArray
    hk' hindep' hmean' hlind' hvar').congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
  refine congrArg (fun f ↦ (P (n + N₀)).map f) (funext fun ω ↦ ?_)
  dsimp only [X', s', k', μ', v']; exact brokenLine_smul _ _ _

/-- **Standardized Row-Wise i.i.d. Donsker Principle (`TendstoInDistribution` form).** -/
theorem tendstoInDistribution_brokenLine_sub_mean_of_iid
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop)
    {Y : (n : ℕ) → ℕ → Ω n → ℝ} {W : Ω' → C(unitInterval, ℝ)}
    (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hrow : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)) ∧ 0 < Var[Y n 0; P n])
    (hlind : ∀ ε > 0, Tendsto (fun n ↦ (Var[Y n 0; P n])⁻¹ * ∫ ω in {ω |
      ε * √((k n : ℝ) * Var[Y n 0; P n]) < |Y n 0 ω - (P n)[Y n 0]|},
      (Y n 0 ω - (P n)[Y n 0]) ^ 2 ∂P n) atTop (𝓝 0)) (hW : HasLaw W stdWienerMeasure P') :
    TendstoInDistribution (fun n ω ↦ (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹ •
      brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])) atTop W P P' where
  forall_aemeasurable n := (aemeasurable_const (b := (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹)).smul
    (aemeasurable_brokenLine_of_lt fun j hj ↦ (hmeas n j hj).sub_const _)
  aemeasurable_limit := hW.aemeasurable
  tendsto := by
    change Tendsto _ atTop (𝓝 (P'.map W).toProbabilityMeasure)
    rw [show (P'.map W).toProbabilityMeasure = stdWienerMeasure from
      ProbabilityMeasure.toMeasure_injective hW.map_eq]
    exact tendsto_brokenLine_sub_mean_stdWienerMeasure_of_iid hk hmeas hrow hlind

/-- **Lyapunov `(2 + δ)`-moment row-wise i.i.d. `brokenLine` Donsker Principle.** -/
theorem tendsto_brokenLine_sub_mean_stdWienerMeasure_of_lyapunov
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ} (hk : Tendsto k atTop atTop)
    {Y : (n : ℕ) → ℕ → Ω n → ℝ} {δ : ℝ} (hδ : 0 < δ)
    (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hrow : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)) ∧ 0 < Var[Y n 0; P n])
    (hint : ∀ᶠ n in atTop, Integrable (fun ω ↦ |Y n 0 ω - (P n)[Y n 0]| ^ (2 + δ)) (P n))
    (hlyap : Tendsto (fun n ↦ (k n : ℝ) ^ (-δ / 2) * (Var[Y n 0; P n]) ^ (-(2 + δ) / 2) *
      ∫ ω, |Y n 0 ω - (P n)[Y n 0]| ^ (2 + δ) ∂P n) atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])), inferInstance⟩)
      atTop (𝓝 stdWienerMeasure) := by
  refine tendsto_brokenLine_sub_mean_stdWienerMeasure_of_iid hk hmeas hrow fun ε hε ↦ ?_
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hlyap.const_mul (ε ^ δ)⁻¹) (.of_forall fun n ↦ mul_nonneg
      (inv_nonneg.mpr (variance_nonneg _ _)) (integral_nonneg fun _ ↦ sq_nonneg _)) ?_
  filter_upwards [hrow, hint] with n ⟨hk1, _, _, hv_pos⟩ hint_n
  have hkn_pos : (0 : ℝ) < k n := Nat.cast_pos.mpr hk1
  let A : ℝ := √((k n : ℝ) * Var[Y n 0; P n])
  have hA_pos : 0 < A := Real.sqrt_pos.mpr (mul_pos hkn_pos hv_pos)
  let s : Set (Ω n) := {ω | ε * A < |Y n 0 ω - (P n)[Y n 0]|}
  have h_le : (ε * A) ^ δ • ∫ ω in s, (Y n 0 ω - (P n)[Y n 0]) ^ 2 ∂P n ≤
      ∫ ω, |Y n 0 ω - (P n)[Y n 0]| ^ (2 + δ) ∂P n := by
    have hsq_int : Integrable (fun ω ↦ (Y n 0 ω - (P n)[Y n 0]) ^ 2) (P n) :=
      ((memLp_two_of_variance_ne_zero (hmeas n 0 hk1).aestronglyMeasurable hv_pos.ne').sub
        (memLp_const _)).integrable_sq
    rw [smul_eq_mul, ← integral_const_mul]
    refine (integral_mono_ae (hsq_int.const_mul _).integrableOn hint_n.integrableOn ?_).trans
      (setIntegral_le_integral hint_n (.of_forall fun _ ↦ Real.rpow_nonneg (abs_nonneg _) _))
    filter_upwards [ae_restrict_mem₀ (nullMeasurableSet_lt aemeasurable_const
      (continuous_abs.measurable.comp_aemeasurable ((hmeas n 0 hk1).sub_const _)))] with ω hω
    refine (mul_le_mul_of_nonneg_right (Real.rpow_le_rpow (mul_nonneg hε.le hA_pos.le)
      hω.le hδ.le) (sq_nonneg _)).trans_eq ?_
    rw [← sq_abs (Y n 0 ω - (P n)[Y n 0]), ← Real.rpow_two, mul_comm,
      ← Real.rpow_add ((mul_pos hε hA_pos).trans hω) 2 δ]
  have hpow_eq : (Var[Y n 0; P n])⁻¹ * ((ε * A) ^ δ)⁻¹ =
      (ε ^ δ)⁻¹ * ((k n : ℝ) ^ (-δ / 2) * (Var[Y n 0; P n]) ^ (-(2 + δ) / 2)) := by
    have hAδ : (A ^ δ)⁻¹ = (k n : ℝ) ^ (-δ / 2) * (Var[Y n 0; P n]) ^ (-δ / 2) := by
      dsimp only [A]
      rw [Real.sqrt_eq_rpow, ← Real.rpow_mul (mul_pos hkn_pos hv_pos).le,
        ← Real.rpow_neg (mul_pos hkn_pos hv_pos).le,
        Real.mul_rpow hkn_pos.le hv_pos.le, show -(1 / 2 * δ) = -δ / 2 by ring]
    have hv_split : (Var[Y n 0; P n])⁻¹ * (Var[Y n 0; P n]) ^ (-δ / 2) =
        (Var[Y n 0; P n]) ^ (-(2 + δ) / 2) := by
      rw [← Real.rpow_neg_one, ← Real.rpow_add hv_pos]; congr 1; ring
    rw [Real.mul_rpow hε.le hA_pos.le, mul_inv, hAδ, ← hv_split]; ring
  refine (mul_le_mul_of_nonneg_left ((le_inv_mul_iff₀ (Real.rpow_pos_of_pos (mul_pos hε hA_pos)
    δ)).mpr (by simpa [smul_eq_mul, s, A] using h_le)) (inv_nonneg.mpr hv_pos.le)).trans_eq ?_
  rw [← mul_assoc, hpow_eq, mul_assoc, show -(2 + δ) / 2 = (-δ + -2) / 2 by ring]

/-- **Row-wise i.i.d. Donsker Principle (`Var[Y n 0; P n] → v > 0`).** -/
theorem tendsto_brokenLine_sub_mean_wienerMeasure_of_iid_tendsto_var {Ω : ℕ → Type*}
    [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {Y : (n : ℕ) → ℕ → Ω n → ℝ} {v : ℝ≥0} (hv : 0 < v)
    (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hrow : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)))
    (hvar : Tendsto (fun n ↦ Var[Y n 0; P n]) atTop (𝓝 (v : ℝ)))
    (hlind : ∀ ε > 0, Tendsto (fun n ↦ (Var[Y n 0; P n])⁻¹ * ∫ ω in {ω |
      ε * √((k n : ℝ) * Var[Y n 0; P n]) < |Y n 0 ω - (P n)[Y n 0]|},
      (Y n 0 ω - (P n)[Y n 0]) ^ 2 ∂P n) atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (√(k n : ℝ))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])), inferInstance⟩)
      atTop (𝓝 (wienerMeasure v)) := by
  have hrow_pos : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)) ∧ 0 < Var[Y n 0; P n] :=
    (hrow.and (hvar.eventually (lt_mem_nhds hv))).mono fun _ ⟨h1, h2⟩ ↦ ⟨h1.1, h1.2.1, h1.2.2, h2⟩
  let W : (n : ℕ) → Ω n → C(unitInterval, ℝ) := fun n ω ↦
    (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹ • brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])
  let c : (n : ℕ) → Ω n → ℝ := fun n _ ↦ √(Var[Y n 0; P n])
  have hsmul := ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge (W := W) (c_seq := c)
    (fun n ↦ (aemeasurable_const (b := (√((k n : ℝ) * Var[Y n 0; P n]))⁻¹)).smul
      (aemeasurable_brokenLine_of_lt fun j hj ↦ (hmeas n j hj).sub_const _))
    (tendsto_brokenLine_sub_mean_stdWienerMeasure_of_iid hk hmeas hrow_pos hlind)
    (fun _ ↦ aemeasurable_const) fun ε hε ↦ tendsto_const_nhds.congr' <| by
      filter_upwards [hvar.sqrt.eventually (Metric.ball_mem_nhds √(v : ℝ) hε)] with n hn
      rw [show {ω : Ω n | ε ≤ |c n ω - √(v : ℝ)|} = ∅ from Set.eq_empty_of_subset_empty
        fun _ hω ↦ absurd (hω.trans_lt (by simpa [c, Real.dist_eq] using hn)) (lt_irrefl _),
        measure_empty]
  rw [map_smul_wienerMeasure, show Real.toNNReal (√(v : ℝ) ^ 2) * 1 = v by
    ext; simp [Real.sq_sqrt v.coe_nonneg]] at hsmul
  refine hsmul.congr' ?_
  filter_upwards [hrow_pos, hk.eventually (Filter.Ici_mem_atTop 1)] with n ⟨_, _, _, hv_pos⟩ _
  refine ProbabilityMeasure.toMeasure_injective ?_; rw [Measure.coe_toProbabilityMeasure]
  refine congrArg (fun f ↦ (P n).map f) (funext fun ω ↦ ?_)
  simp only [c, W, smul_smul, Real.sqrt_mul (Nat.cast_nonneg (k n)), mul_inv]
  rw [mul_comm (√(k n : ℝ))⁻¹ (√Var[Y n 0; P n])⁻¹, ← mul_assoc,
    mul_inv_cancel₀ (Real.sqrt_pos.mpr hv_pos).ne', one_mul]

/-- **Uniform vertex-drift replacement for scaled `brokenLine` walks on `C(unitInterval, ℝ)`.** -/
theorem tendsto_brokenLine_sub_const_of_tendsto_sub_seq {Ω : ℕ → Type*}
    [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} {Y : (n : ℕ) → ℕ → Ω n → ℝ} {μ_seq : ℕ → ℝ} {μ σ : ℝ} (hσ : 0 < σ)
    {ν : ProbabilityMeasure C(unitInterval, ℝ)}
    (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hlim : Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (σ * √(k n : ℝ))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - μ_seq n)), inferInstance⟩) atTop (𝓝 ν))
    (hdrift : Tendsto (fun n ↦ √(k n : ℝ) * |μ_seq n - μ|) atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (σ * √(k n : ℝ))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - μ)), inferInstance⟩) atTop (𝓝 ν) := by
  let W : (n : ℕ) → Ω n → C(unitInterval, ℝ) := fun n ω ↦
    (σ * √(k n : ℝ))⁻¹ • brokenLine (k n) (fun j ↦ Y n j ω - μ_seq n)
  let R : (n : ℕ) → Ω n → C(unitInterval, ℝ) := fun n _ ↦
    (σ * √(k n : ℝ))⁻¹ • brokenLine (k n) (fun _ ↦ μ_seq n - μ)
  have hnorm_le (n : ℕ) (ω : Ω n) : ‖R n ω‖ ≤ σ⁻¹ * (√(k n : ℝ) * |μ_seq n - μ|) := by
    dsimp only [R]; rw [norm_smul, Real.norm_of_nonneg (by positivity), norm_brokenLine_const,
      Real.norm_eq_abs]
    rcases eq_or_lt_of_le (Nat.zero_le (k n)) with h0 | hk_pos
    · simp [← h0]
    · have hk0 : (0 : ℝ) < k n := Nat.cast_pos.mpr hk_pos
      rw [← mul_assoc, mul_comm _ (k n : ℝ), mul_inv]
      refine le_of_eq (by rw [show (k n : ℝ) * (σ⁻¹ * (√(k n : ℝ))⁻¹) = σ⁻¹ * √(k n : ℝ) from by
        field_simp [hσ.ne', (Real.sqrt_pos.mpr hk0).ne']; exact (Real.sq_sqrt hk0.le).symm,
        mul_assoc])
  have hadd := ProbabilityMeasure.tendsto_add_of_tendsto_measure_norm_ge (W := W) (R := R)
    (fun n ↦ (aemeasurable_const (b := (σ * √(k n : ℝ))⁻¹)).smul
      (aemeasurable_brokenLine_of_lt fun j hj ↦ (hmeas n j hj).sub_const _))
    hlim (fun _ ↦ aemeasurable_const) fun ε hε ↦ tendsto_const_nhds.congr' <| by
      filter_upwards [(hdrift.const_mul σ⁻¹).eventually (gt_mem_nhds (by simpa using hε))]
        with n hn
      rw [show {ω : Ω n | ε ≤ ‖R n ω‖} = ∅ from Set.eq_empty_of_subset_empty fun ω hω ↦
        lt_irrefl ε (hω.trans_lt ((hnorm_le n ω).trans_lt (by simpa using hn))), measure_empty]
  refine hadd.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
  rw [Measure.coe_toProbabilityMeasure]
  refine congrArg (fun f ↦ (P n).map f) (funext fun ω ↦ ?_)
  dsimp only [W, R]; rw [← smul_add, ← brokenLine_add]
  congr 2; ext j; change (Y n j ω - μ_seq n) + (μ_seq n - μ) = Y n j ω - μ; ring

/-- **Uniform-drift + row-wise i.i.d. Donsker corollary to `stdWienerMeasure`.** -/
theorem tendsto_brokenLine_sub_const_wienerMeasure_of_iid {Ω : ℕ → Type*}
    [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {Y : (n : ℕ) → ℕ → Ω n → ℝ} {μ σ : ℝ} (hσ : 0 < σ)
    (hmeas : ∀ n, ∀ j < k n, AEMeasurable (Y n j) (P n))
    (hrow : ∀ᶠ n in atTop, 1 ≤ k n ∧ iIndepFun (fun j : Fin (k n) ↦ Y n j) (P n) ∧
      (∀ j < k n, IdentDistrib (Y n j) (Y n 0) (P n) (P n)))
    (hvar : Tendsto (fun n ↦ Var[Y n 0; P n]) atTop (𝓝 (σ ^ 2)))
    (hdrift : Tendsto (fun n ↦ √(k n : ℝ) * |(P n)[Y n 0] - μ|) atTop (𝓝 0))
    (hlind : ∀ ε > 0, Tendsto (fun n ↦ (Var[Y n 0; P n])⁻¹ * ∫ ω in {ω |
      ε * √((k n : ℝ) * Var[Y n 0; P n]) < |Y n 0 ω - (P n)[Y n 0]|},
      (Y n 0 ω - (P n)[Y n 0]) ^ 2 ∂P n) atTop (𝓝 0)) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n : ℕ ↦ ⟨(P n).map (fun ω ↦ (σ * √(k n : ℝ))⁻¹ •
        brokenLine (k n) (fun j ↦ Y n j ω - μ)), inferInstance⟩)
      atTop (𝓝 stdWienerMeasure) := by
  let v : ℝ≥0 := ⟨σ ^ 2, sq_nonneg σ⟩
  let W : (n : ℕ) → Ω n → C(unitInterval, ℝ) := fun n ω ↦
    (√(k n : ℝ))⁻¹ • brokenLine (k n) (fun j ↦ Y n j ω - (P n)[Y n 0])
  have hscaled := ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge (W := W)
    (c_seq := fun _ _ ↦ σ⁻¹) (c := σ⁻¹)
    (fun n ↦ (aemeasurable_const (b := (√(k n : ℝ))⁻¹)).smul
      (aemeasurable_brokenLine_of_lt fun j hj ↦ (hmeas n j hj).sub_const _))
    (tendsto_brokenLine_sub_mean_wienerMeasure_of_iid_tendsto_var hk
      (show (0 : ℝ≥0) < v from by exact_mod_cast sq_pos_of_pos hσ) hmeas hrow hvar hlind)
    (fun _ ↦ aemeasurable_const) fun ε hε ↦ tendsto_const_nhds.congr fun n ↦ by
      rw [show {ω : Ω n | ε ≤ |σ⁻¹ - σ⁻¹|} = ∅ from Set.eq_empty_of_subset_empty
        fun _ hω ↦ by simp at hω; linarith, measure_empty]
  rw [map_smul_wienerMeasure, show Real.toNNReal (σ⁻¹ ^ 2) * v = 1 by
    ext; rw [NNReal.coe_mul, Real.coe_toNNReal _ (sq_nonneg _), NNReal.coe_one]
    change σ⁻¹ ^ 2 * σ ^ 2 = 1; field_simp [hσ.ne']] at hscaled
  refine tendsto_brokenLine_sub_const_of_tendsto_sub_seq hσ hmeas (hscaled.congr fun n ↦
    ProbabilityMeasure.toMeasure_injective ?_) hdrift
  rw [Measure.coe_toProbabilityMeasure]
  exact congrArg (fun f ↦ (P n).map f) (funext fun ω ↦ by simp only [W, smul_smul, mul_inv])

end StandardizedIidDonsker

/-! ### Continuous-mapping functional corollaries (`supVal`, `‖·‖`, `unitIntegral`) -/

section ContinuousMappingCorollaries

private lemma map_continuous_comp_tendsto {ι E F : Type*} {l : Filter ι} {Ω : ι → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E] [TopologicalSpace F]
    [MeasurableSpace F] [BorelSpace F] {W : (i : ι) → Ω i → E} {μ : ProbabilityMeasure E}
    {φ : E → F} (hφ_c : Continuous φ) (hW_m : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 μ)) :
    Tendsto (β := ProbabilityMeasure F)
      (fun i ↦ ((P i).map (fun ω ↦ φ (W i ω))).toProbabilityMeasure) l (𝓝 (μ.map φ)) := by
  refine (((ProbabilityMeasure.continuous_map_of_measurable hφ_c hφ_c.measurable).tendsto μ).comp
    hW).congr fun i ↦ ProbabilityMeasure.toMeasure_injective ?_
  rw [Function.comp_apply, ProbabilityMeasure.toMeasure_map, Measure.coe_toProbabilityMeasure,
    Measure.coe_toProbabilityMeasure]
  exact AEMeasurable.map_map_of_aemeasurable hφ_c.measurable.aemeasurable (hW_m i)

/-- Continuous-mapping transfer for `ContinuousMap.supVal` (`⨆ t : unitInterval, γ t`) from weak
convergence to `wienerMeasure v`. -/
theorem tendsto_supVal_of_tendsto_wienerMeasure {ι : Type*} {l : Filter ι} {Ω : ι → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    {W : (i : ι) → Ω i → C(unitInterval, ℝ)} {v : ℝ≥0} (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 (wienerMeasure v))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun i ↦ ((P i).map (fun ω ↦ (W i ω).supVal)).toProbabilityMeasure)
      l (𝓝 ((wienerMeasure v).map ContinuousMap.supVal)) :=
  map_continuous_comp_tendsto ContinuousMap.continuous_supVal hW_meas hW

/-- Continuous-mapping transfer for `‖γ‖` from weak convergence to `wienerMeasure v`. -/
theorem tendsto_norm_of_tendsto_wienerMeasure {ι : Type*} {l : Filter ι} {Ω : ι → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    {W : (i : ι) → Ω i → C(unitInterval, ℝ)} {v : ℝ≥0} (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 (wienerMeasure v))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun i ↦ ((P i).map (fun ω ↦ ‖W i ω‖)).toProbabilityMeasure)
      l (𝓝 ((wienerMeasure v).map norm)) :=
  map_continuous_comp_tendsto continuous_norm hW_meas hW

/-- Continuous-mapping transfer for `ContinuousMap.unitIntegral` to `gaussianReal 0 (v / 3)` from
weak convergence to `wienerMeasure v`. -/
theorem tendsto_unitIntegral_of_tendsto_wienerMeasure {ι : Type*} {l : Filter ι} {Ω : ι → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    {W : (i : ι) → Ω i → C(unitInterval, ℝ)} {v : ℝ≥0} (hW_meas : ∀ i, AEMeasurable (W i) (P i))
    (hW : Tendsto (fun i ↦ ((P i).map (W i)).toProbabilityMeasure) l (𝓝 (wienerMeasure v))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun i ↦ ((P i).map (fun ω ↦ (W i ω).unitIntegral)).toProbabilityMeasure)
      l (𝓝 ⟨gaussianReal 0 (v / 3), inferInstance⟩) := by
  rw [show (⟨gaussianReal 0 (v / 3), inferInstance⟩ : ProbabilityMeasure ℝ) =
      (wienerMeasure v).map ContinuousMap.unitIntegral from
    ProbabilityMeasure.toMeasure_injective (map_unitIntegral_wienerMeasure v).symm]
  exact map_continuous_comp_tendsto ContinuousMap.continuous_unitIntegral hW_meas hW

/-- Weak convergence of `ContinuousMap.supVal` of Lindeberg `brokenLine` paths. -/
theorem tendsto_supVal_brokenLine_of_isLindebergArray {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ}
    (hk : Tendsto k atTop atTop) {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n ↦ ⟨(P n).map (fun ω ↦ (brokenLine (k n) (fun j ↦ X n j ω)).supVal), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map ContinuousMap.supVal)) :=
  tendsto_supVal_of_tendsto_wienerMeasure
    (fun n ↦ aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
    (tendsto_brokenLine_wienerMeasure_of_isLindebergArray hk hindep hmean hlind hvar)

/-- Weak convergence of the uniform norm `‖·‖` of Lindeberg `brokenLine` paths. -/
theorem tendsto_norm_brokenLine_of_isLindebergArray {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {k : ℕ → ℕ}
    (hk : Tendsto k atTop atTop) {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n ↦ ⟨(P n).map (fun ω ↦ ‖brokenLine (k n) (fun j ↦ X n j ω)‖), inferInstance⟩)
      atTop (𝓝 ((wienerMeasure v).map norm)) :=
  tendsto_norm_of_tendsto_wienerMeasure
    (fun n ↦ aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
    (tendsto_brokenLine_wienerMeasure_of_isLindebergArray hk hindep hmean hlind hvar)

/-- Weak convergence of `ContinuousMap.unitIntegral` of Lindeberg `brokenLine` paths to
`gaussianReal 0 (v / 3)`. -/
theorem tendsto_unitIntegral_brokenLine_of_isLindebergArray {Ω : ℕ → Type*}
    [∀ n, MeasurableSpace (Ω n)] {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {k : ℕ → ℕ} (hk : Tendsto k atTop atTop) {v : ℝ≥0} {X : (n : ℕ) → ℕ → Ω n → ℝ}
    (hindep : ∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) (hlind : IsLindebergArray X k P)
    (hvar : ∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 ((v : ℝ) * (t : ℝ)))) :
    Tendsto (β := ProbabilityMeasure ℝ) (fun n ↦ ⟨(P n).map (fun ω ↦
      (brokenLine (k n) (fun j ↦ X n j ω)).unitIntegral), inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 (v / 3), inferInstance⟩) :=
  tendsto_unitIntegral_of_tendsto_wienerMeasure
    (fun n ↦ aemeasurable_brokenLine_of_lt fun _ hj ↦ (hlind.memLp n hj).aemeasurable)
    (tendsto_brokenLine_wienerMeasure_of_isLindebergArray hk hindep hmean hlind hvar)

end ContinuousMappingCorollaries

end ProbabilityTheory

/-! ### Quenched-to-annealed weak convergence on product probability spaces -/

namespace MeasureTheory

section QuenchedToAnnealed

/-- **Kernel-mixture quenched-to-annealed weak convergence on product probability spaces.** -/
theorem tendsto_prod_map_bind_of_ae_tendsto {Ω₁ Ω₂ E ι : Type*} [MeasurableSpace Ω₁]
    [MeasurableSpace Ω₂] [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁] {P₂ : Measure Ω₂} [IsProbabilityMeasure P₂]
    {l : Filter ι} [l.IsCountablyGenerated] {Z : ι → Ω₁ × Ω₂ → E} {κ : Ω₁ → ProbabilityMeasure E}
    (hκ : AEMeasurable (fun ω₁ ↦ (κ ω₁ : Measure E)) P₁)
    (hZ : ∀ i, AEMeasurable (Z i) (P₁.prod P₂))
    (hZ_sec : ∀ᵐ ω₁ ∂P₁, ∀ i, AEMeasurable (fun ω₂ ↦ Z i (ω₁, ω₂)) P₂)
    (hquenched : ∀ᵐ ω₁ ∂P₁,
      Tendsto (fun i ↦ (P₂.map (fun ω₂ ↦ Z i (ω₁, ω₂))).toProbabilityMeasure) l (𝓝 (κ ω₁))) :
    Tendsto (fun i ↦ ((P₁.prod P₂).map (Z i)).toProbabilityMeasure) l
      (𝓝 (@Measure.toProbabilityMeasure _ _ (P₁.bind (fun ω₁ ↦ (κ ω₁ : Measure E)))
        (isProbabilityMeasure_bind hκ (.of_forall fun _ ↦ inferInstance)))) := by
  have hprob_bind : IsProbabilityMeasure (P₁.bind (fun ω₁ ↦ (κ ω₁ : Measure E))) :=
    isProbabilityMeasure_bind hκ (.of_forall fun _ ↦ inferInstance)
  rw [ProbabilityMeasure.tendsto_iff_forall_integral_tendsto]; intro f
  let F : ι → Ω₁ → ℝ := fun i ω₁ ↦ ∫ ω₂, f (Z i (ω₁, ω₂)) ∂P₂
  have hf_int (i : ι) : Integrable (fun z ↦ f (Z i z)) (P₁.prod P₂) :=
    Integrable.of_bound (f.continuous.measurable.comp_aemeasurable (hZ i)).aestronglyMeasurable
      ‖f‖ (.of_forall fun z ↦ by simpa [Real.norm_eq_abs] using f.norm_coe_le_norm (Z i z))
  have hlhs i : ∫ x, f x ∂(((P₁.prod P₂).map (Z i)).toProbabilityMeasure : Measure E) =
      ∫ ω₁, F i ω₁ ∂P₁ := by
    rw [Measure.coe_toProbabilityMeasure, integral_map (hZ i)
      f.continuous.measurable.aestronglyMeasurable, MeasureTheory.integral_prod _ (hf_int i)]
  have hF_lim : ∀ᵐ ω₁ ∂P₁, Tendsto (fun i ↦ F i ω₁) l (𝓝 (∫ x, f x ∂(κ ω₁ : Measure E))) := by
    filter_upwards [hZ_sec, hquenched] with ω₁ hsec hq
    refine ((ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp hq) f).congr fun i ↦ ?_
    rw [Measure.coe_toProbabilityMeasure,
      integral_map (hsec i) f.continuous.measurable.aestronglyMeasurable]
  have hrhs : ∫ x, f x ∂((@Measure.toProbabilityMeasure _ _
      (P₁.bind (fun ω₁ ↦ (κ ω₁ : Measure E))) hprob_bind : ProbabilityMeasure E) : Measure E) =
      ∫ ω₁, (∫ x, f x ∂(κ ω₁ : Measure E)) ∂P₁ := by
    rw [@Measure.coe_toProbabilityMeasure _ _ _ hprob_bind, Measure.integral_bind hκ
      (Integrable.of_bound f.continuous.measurable.aestronglyMeasurable ‖f‖
        (.of_forall fun x ↦ by simpa [Real.norm_eq_abs] using f.norm_coe_le_norm x))]
  simp_rw [hlhs, hrhs]
  refine tendsto_integral_filter_of_dominated_convergence (fun _ ↦ ‖f‖)
    (.of_forall fun i ↦ ((f.continuous.measurable.comp_aemeasurable
      (hZ i)).aestronglyMeasurable).integral_prod_right')
    (.of_forall fun i ↦ .of_forall fun ω₁ ↦ (norm_integral_le_integral_norm _).trans
      ((integral_mono_of_nonneg (.of_forall fun _ ↦ norm_nonneg _) (integrable_const _)
        (.of_forall fun ω₂ ↦ f.norm_coe_le_norm (Z i (ω₁, ω₂)))).trans_eq (by simp)))
    (integrable_const ‖f‖) hF_lim

/-- Countable-index specialization of `MeasureTheory.tendsto_prod_map_bind_of_ae_tendsto`. -/
theorem tendsto_prod_map_bind_of_ae_tendsto_countable {Ω₁ Ω₂ E ι : Type*} [MeasurableSpace Ω₁]
    [MeasurableSpace Ω₂] [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [Countable ι] {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁] {P₂ : Measure Ω₂}
    [IsProbabilityMeasure P₂] {l : Filter ι} [l.IsCountablyGenerated] {Z : ι → Ω₁ × Ω₂ → E}
    {κ : Ω₁ → ProbabilityMeasure E} (hκ : AEMeasurable (fun ω₁ ↦ (κ ω₁ : Measure E)) P₁)
    (hZ : ∀ i, AEMeasurable (Z i) (P₁.prod P₂)) (hquenched : ∀ᵐ ω₁ ∂P₁,
      Tendsto (fun i ↦ (P₂.map (fun ω₂ ↦ Z i (ω₁, ω₂))).toProbabilityMeasure) l (𝓝 (κ ω₁))) :
    Tendsto (fun i ↦ ((P₁.prod P₂).map (Z i)).toProbabilityMeasure) l
      (𝓝 (@Measure.toProbabilityMeasure _ _ (P₁.bind (fun ω₁ ↦ (κ ω₁ : Measure E)))
        (isProbabilityMeasure_bind hκ (.of_forall fun _ ↦ inferInstance)))) :=
  tendsto_prod_map_bind_of_ae_tendsto hκ hZ (ae_all_iff.mpr fun i ↦ (hZ i).prodMk_left) hquenched

/-- **Deterministic-limit quenched-to-annealed weak convergence (general section-measurable).** -/
theorem tendsto_prod_map_of_ae_tendsto_cond' {Ω₁ Ω₂ E ι : Type*} [MeasurableSpace Ω₁]
    [MeasurableSpace Ω₂] [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁] {P₂ : Measure Ω₂} [IsProbabilityMeasure P₂]
    {l : Filter ι} [l.IsCountablyGenerated] {Z : ι → Ω₁ × Ω₂ → E} {ν : ProbabilityMeasure E}
    (hZ : ∀ i, AEMeasurable (Z i) (P₁.prod P₂))
    (hZ_sec : ∀ᵐ ω₁ ∂P₁, ∀ i, AEMeasurable (fun ω₂ ↦ Z i (ω₁, ω₂)) P₂)
    (hquenched : ∀ᵐ ω₁ ∂P₁,
      Tendsto (fun i ↦ (P₂.map (fun ω₂ ↦ Z i (ω₁, ω₂))).toProbabilityMeasure) l (𝓝 ν)) :
    Tendsto (fun i ↦ ((P₁.prod P₂).map (Z i)).toProbabilityMeasure) l (𝓝 ν) := by
  have hbind := tendsto_prod_map_bind_of_ae_tendsto (κ := fun _ : Ω₁ ↦ ν)
    aemeasurable_const hZ hZ_sec hquenched
  rwa [show (@Measure.toProbabilityMeasure _ _ (P₁.bind (fun _ : Ω₁ ↦ (ν : Measure E)))
      (isProbabilityMeasure_bind aemeasurable_const (.of_forall fun _ ↦ inferInstance))) = ν from
    ProbabilityMeasure.toMeasure_injective (by simp)] at hbind

/-- **Deterministic-limit quenched-to-annealed weak convergence (countable index).** -/
theorem tendsto_prod_map_of_ae_tendsto_cond {Ω₁ Ω₂ E ι : Type*} [MeasurableSpace Ω₁]
    [MeasurableSpace Ω₂] [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [Countable ι] {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁] {P₂ : Measure Ω₂}
    [IsProbabilityMeasure P₂] {l : Filter ι} [l.IsCountablyGenerated] {Z : ι → Ω₁ × Ω₂ → E}
    {ν : ProbabilityMeasure E} (hZ : ∀ i, AEMeasurable (Z i) (P₁.prod P₂))
    (hquenched : ∀ᵐ ω₁ ∂P₁,
      Tendsto (fun i ↦ (P₂.map (fun ω₂ ↦ Z i (ω₁, ω₂))).toProbabilityMeasure) l (𝓝 ν)) :
    Tendsto (fun i ↦ ((P₁.prod P₂).map (Z i)).toProbabilityMeasure) l (𝓝 ν) :=
  tendsto_prod_map_of_ae_tendsto_cond' hZ (ae_all_iff.mpr fun i ↦ (hZ i).prodMk_left) hquenched

/-- **Quenched-to-annealed convergence in distribution (`TendstoInDistribution` form).** -/
theorem tendstoInDistribution_prod_of_ae_tendsto {Ω₁ Ω₂ E Ω' ι : Type*} [MeasurableSpace Ω₁]
    [MeasurableSpace Ω₂] [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    [MeasurableSpace Ω'] [Countable ι] {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁]
    {P₂ : Measure Ω₂} [IsProbabilityMeasure P₂] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {l : Filter ι} [l.IsCountablyGenerated] {Z : ι → Ω₁ × Ω₂ → E} {W : Ω' → E}
    (hZ : ∀ i, AEMeasurable (Z i) (P₁.prod P₂)) (hW : AEMeasurable W P')
    (hquenched : ∀ᵐ ω₁ ∂P₁,
      TendstoInDistribution (fun i ω₂ ↦ Z i (ω₁, ω₂)) l W (fun _ ↦ P₂) P') :
    TendstoInDistribution Z l W (fun _ ↦ P₁.prod P₂) P' where
  forall_aemeasurable := hZ
  aemeasurable_limit := hW
  tendsto := tendsto_prod_map_of_ae_tendsto_cond hZ (hquenched.mono fun _ h ↦ h.tendsto)

end QuenchedToAnnealed

end MeasureTheory

/-! ### Non-vacuity Rademacher witness and sparse-spike counterexample -/

namespace ProbabilityTheory

section Witnesses

private lemma rademacherPi_coord_stats (n : ℕ) :
    let P : Measure (Fin (n + 1) → ℝ) :=
      Measure.pi fun _ : Fin (n + 1) ↦ TauCeti.Probability.rademacherMeasure
    iIndepFun (fun (j : Fin (n + 1)) (ω : Fin (n + 1) → ℝ) ↦ ω j) P ∧
      (∀ j : Fin (n + 1),
        MeasurePreserving (fun ω ↦ ω j) P TauCeti.Probability.rademacherMeasure) ∧
      (∀ j : Fin (n + 1), ∫ ω, ω j ∂P = 0) ∧ (∀ j : Fin (n + 1), ∫ ω, ω j ^ 2 ∂P = 1) ∧
      TauCeti.Probability.rademacherMeasure ({(-1 : ℝ), 1}ᶜ) = 0 := by
  intro P
  have hmp (j : Fin (n + 1)) :
      MeasurePreserving (fun ω : Fin (n + 1) → ℝ ↦ ω j) P TauCeti.Probability.rademacherMeasure :=
    measurePreserving_eval (fun _ : Fin (n + 1) ↦ TauCeti.Probability.rademacherMeasure) j
  refine ⟨ProbabilityTheory.iIndepFun_pi fun _ ↦ aemeasurable_id, hmp, fun j ↦ ?_, fun j ↦ ?_, ?_⟩
  · rw [← (integral_map (measurable_pi_apply j).aemeasurable
      measurable_id'.aestronglyMeasurable (μ := P)), (hmp j).map_eq]; simp
  · rw [← (integral_map (measurable_pi_apply j).aemeasurable
      (measurable_id'.pow_const 2).aestronglyMeasurable (μ := P)), (hmp j).map_eq]; simp
  · rw [measure_compl (by simp : MeasurableSet ({(-1 : ℝ), 1} : Set ℝ)) (measure_ne_top _ _)]
    simp [TauCeti.Probability.rademacherMeasure_eq, measure_univ]

/-- **Active non-vacuity and spike sharpness witness.**
On `Ω n := Fin (n + 1) → ℝ` with `P n := Measure.pi (fun _ ↦ rademacherMeasure)` and
`k n := n + 1`, the rescaled Rademacher array converges weakly to `stdWienerMeasure`, whereas the
sparse spike `X_spike n 0 ω := ω 0` (`0` for `j ≥ 1`) fails `IsLindebergArray`, step-variance
convergence at `t = 1 / 2`, and convergence to `stdWienerMeasure`. -/
theorem exists_rademacher_brokenLine_and_spike_witness :
    let Ω : ℕ → Type := fun n ↦ Fin (n + 1) → ℝ
    let P : (n : ℕ) → Measure (Ω n) :=
      fun n ↦ Measure.pi fun _ : Fin (n + 1) ↦ TauCeti.Probability.rademacherMeasure
    let k : ℕ → ℕ := fun n ↦ n + 1
    let X : (n : ℕ) → ℕ → Ω n → ℝ :=
      fun n j ω ↦ if h : j < k n then (√(k n : ℝ))⁻¹ * ω ⟨j, h⟩ else 0
    let X_spike : (n : ℕ) → ℕ → Ω n → ℝ :=
      fun n j ω ↦ if j = 0 then ω ⟨0, Nat.succ_pos n⟩ else 0
    (∀ n, Nontrivial (Ω n)) ∧ (∀ n, IsProbabilityMeasure (P n)) ∧
      (∀ n, iIndepFun (fun j : Fin (k n) ↦ X n j) (P n)) ∧
      (∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0) ∧ IsLindebergArray X k P ∧
      (∀ t : unitInterval, Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
        ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (((1 : ℝ≥0) : ℝ) * (t : ℝ)))) ∧
      Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
        (fun n ↦ ⟨(P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X n j ω)), inferInstance⟩)
        atTop (𝓝 stdWienerMeasure) ∧
      (∀ n, iIndepFun (fun j : Fin (k n) ↦ X_spike n j) (P n)) ∧
      (∀ n, ∀ j < k n, ∫ ω, X_spike n j ω ∂P n = 0) ∧
      (∀ n, ∑ j ∈ Finset.range (k n), ∫ ω, X_spike n j ω ^ 2 ∂P n = 1) ∧
      ¬ IsLindebergArray X_spike k P ∧
      ¬ Tendsto (fun n ↦ ∑ j ∈ Finset.range
          ⌊(k n : ℝ) * ((⟨1 / 2, by norm_num, by norm_num⟩ : unitInterval) : ℝ)⌋₊,
          ∫ ω, X_spike n j ω ^ 2 ∂P n) atTop (𝓝 ((1 / 2 : ℝ))) ∧
      ¬ Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
        (fun n ↦ ⟨(P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X_spike n j ω)), inferInstance⟩)
        atTop (𝓝 stdWienerMeasure) := by
  intro Ω P k X X_spike
  have hX_indep (n : ℕ) : iIndepFun (fun j : Fin (k n) ↦ X n j) (P n) :=
    (((rademacherPi_coord_stats n).1).comp (fun _ x ↦ (√(k n : ℝ))⁻¹ * x)
      (fun _ ↦ measurable_const_mul _)).congr fun j ↦ ae_of_all _ fun ω ↦ by simp [X, j.isLt]
  have hX_mean (n j : ℕ) (hj : j < k n) : ∫ ω, X n j ω ∂P n = 0 := by
    rw [show (fun ω ↦ X n j ω) = fun ω ↦ (√(k n : ℝ))⁻¹ * ω ⟨j, hj⟩ from
        funext fun ω ↦ by simp [X, hj],
      integral_const_mul, (rademacherPi_coord_stats n).2.2.1 ⟨j, hj⟩, mul_zero]
  have hid_mem : MemLp (id : ℝ → ℝ) 2 TauCeti.Probability.rademacherMeasure :=
    (memLp_two_iff_integrable_sq measurable_id'.aestronglyMeasurable).mpr
      (TauCeti.Probability.integrable_pow_rademacherMeasure 2)
  have hX_lind : IsLindebergArray X k P := by
    rw [isLindebergArray_iff]; refine ⟨fun n j hj ↦ ?_, fun ε hε ↦ ?_⟩
    · simpa [X, hj] using
        (hid_mem.comp_measurePreserving ((rademacherPi_coord_stats n).2.1 ⟨j, hj⟩)).const_mul
          (√(k n : ℝ))⁻¹
    obtain ⟨N, hN⟩ := exists_nat_gt (1 / ε ^ 2); refine tendsto_const_nhds.congr' ?_
    filter_upwards [Filter.Ici_mem_atTop N] with n hn
    have hinv_lt : (√(k n : ℝ))⁻¹ < ε := by
      rw [← one_div, one_div_lt (Real.sqrt_pos.mpr (by positivity)) hε,
        Real.lt_sqrt (by positivity), div_pow, one_pow]
      exact hN.trans_le (by exact_mod_cast hn.trans (Nat.le_succ n))
    refine Eq.symm <| Finset.sum_eq_zero fun j hj ↦ ?_
    have hjk := Finset.mem_range.mp hj
    suffices (P n) {ω | ε < |X n j ω|} = 0 by simp [Measure.restrict_eq_zero.mpr this]
    refine measure_mono_null (t := (fun ω : Ω n ↦ ω ⟨j, hjk⟩) ⁻¹' ({(-1 : ℝ), 1} : Set ℝ)ᶜ)
      (fun ω hω hmem ↦ ?_) ?_
    · simp only [Set.mem_ofPred_eq, X, hjk, ↓reduceDIte, abs_mul] at hω
      simp only [Set.mem_insert_iff, Set.mem_singleton_iff] at hmem
      have habs : |ω ⟨j, hjk⟩| = 1 := by rcases hmem with h | h <;> simp [h]
      rw [habs, mul_one, abs_of_pos (by positivity)] at hω; linarith
    · rw [((rademacherPi_coord_stats n).2.1 ⟨j, hjk⟩).measure_preimage
        (by simp : MeasurableSet ({(-1 : ℝ), 1} : Set ℝ)ᶜ).nullMeasurableSet]
      exact (rademacherPi_coord_stats n).2.2.2.2
  have hX_sq (n j : ℕ) (hj : j < k n) : ∫ ω, X n j ω ^ 2 ∂P n = (k n : ℝ)⁻¹ := by
    rw [show (fun ω : Ω n ↦ X n j ω ^ 2) = fun ω ↦ (k n : ℝ)⁻¹ * ω ⟨j, hj⟩ ^ 2 from
        funext fun ω ↦ by simp [X, hj, mul_pow, Real.sq_sqrt (by positivity : (0 : ℝ) ≤ k n)],
      integral_const_mul, (rademacherPi_coord_stats n).2.2.2.1 ⟨j, hj⟩, mul_one]
  have hX_var (t : unitInterval) : Tendsto (fun n ↦ ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t : ℝ)⌋₊,
      ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (((1 : ℝ≥0) : ℝ) * (t : ℝ))) := by
    rw [NNReal.coe_one, one_mul]
    refine (tendsto_floor_mul_div_atTop
      (tendsto_atTop_mono (fun n ↦ Nat.le_succ n) tendsto_id) t).congr fun n ↦ ?_
    have hfl_le : ⌊(k n : ℝ) * (t : ℝ)⌋₊ ≤ k n :=
      Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg _) t.2.2)
    rw [Finset.sum_congr rfl fun j hj ↦ hX_sq n j ((Finset.mem_range.mp hj).trans_le hfl_le),
      Finset.sum_const, Finset.card_range, nsmul_eq_mul, div_eq_mul_inv]
  have hsp_indep (n : ℕ) : iIndepFun (fun j : Fin (k n) ↦ X_spike n j) (P n) := by
    refine (((rademacherPi_coord_stats n).1).comp (fun (j : Fin (k n)) (x : ℝ) ↦
      if j.1 = 0 then x else 0) fun j ↦ by split_ifs <;> fun_prop).congr fun j ↦
      ae_of_all _ fun ω ↦ ?_
    by_cases hj : (j : ℕ) = 0
    · rw [show j = 0 from Fin.ext hj]; simp [X_spike]
    · simp [X_spike, hj]
  have hsp_mean (n j : ℕ) (_ : j < k n) : ∫ ω, X_spike n j ω ∂P n = 0 := by
    by_cases hj : j = 0
    · simpa [X_spike, hj] using (rademacherPi_coord_stats n).2.2.1 ⟨0, Nat.succ_pos n⟩
    · simp [X_spike, hj]
  have hsp_var (n : ℕ) : ∑ j ∈ Finset.range (k n), ∫ ω, X_spike n j ω ^ 2 ∂P n = 1 := by
    rw [Finset.sum_eq_single 0 (fun j _ hj ↦ by simp [X_spike, hj])
      (fun h ↦ absurd (Finset.mem_range.mpr (Nat.succ_pos n)) h)]
    simpa [X_spike] using (rademacherPi_coord_stats n).2.2.2.1 ⟨0, Nat.succ_pos n⟩
  have hsp_not_lind : ¬ IsLindebergArray X_spike k P := by
    intro hl
    have hconst (n : ℕ) : ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | (1 / 2 : ℝ) < |X_spike n j ω|}, X_spike n j ω ^ 2 ∂P n = 1 := by
      rw [Finset.sum_eq_single 0 (fun j _ hj ↦ by simp [X_spike, hj])
        (fun h ↦ absurd (Finset.mem_range.mpr (Nat.succ_pos n)) h),
        show {ω : Ω n | (1 / 2 : ℝ) < |X_spike n 0 ω|} =
          (fun ω : Ω n ↦ ω ⟨0, Nat.succ_pos n⟩) ⁻¹' {x : ℝ | (1 / 2 : ℝ) < |x|} from rfl]
      simp only [X_spike, ↓reduceIte]
      rw [← setIntegral_map (measurableSet_lt measurable_const continuous_abs.measurable)
          (measurable_id'.pow_const 2).aestronglyMeasurable (measurable_pi_apply _).aemeasurable
          (f := fun x : ℝ ↦ x ^ 2) (g := fun ω : Ω n ↦ ω ⟨0, Nat.succ_pos n⟩),
        ((rademacherPi_coord_stats n).2.1 ⟨0, Nat.succ_pos n⟩).map_eq]
      have hnull_compl : TauCeti.Probability.rademacherMeasure ({x : ℝ | (1 / 2 : ℝ) < |x|}ᶜ) = 0 :=
        measure_mono_null (t := ({(-1 : ℝ), 1} : Set ℝ)ᶜ) (fun x hx hmem ↦ by
          simp only [Set.mem_compl_iff, Set.mem_ofPred_eq, not_lt, Set.mem_insert_iff,
            Set.mem_singleton_iff] at hx hmem
          rcases hmem with rfl | rfl <;> norm_num at hx) (rademacherPi_coord_stats n).2.2.2.2
      rw [Measure.restrict_eq_self_of_ae_mem (mem_ae_iff.mpr hnull_compl)]; simp
    have h10 := tendsto_nhds_unique tendsto_const_nhds
      ((hl.tendsto_sum_setIntegral (ε := 1 / 2) (by norm_num)).congr fun n ↦ hconst n)
    norm_num at h10
  have hsp_not_var : ¬ Tendsto (fun n ↦ ∑ j ∈ Finset.range
      ⌊(k n : ℝ) * ((⟨1 / 2, by norm_num, by norm_num⟩ : unitInterval) : ℝ)⌋₊,
      ∫ ω, X_spike n j ω ^ 2 ∂P n) atTop (𝓝 ((1 / 2 : ℝ))) := fun hlim ↦ by
    let t0 : unitInterval := ⟨1 / 2, by norm_num, by norm_num⟩
    have hev : ∀ᶠ n in atTop,
        ∑ j ∈ Finset.range ⌊(k n : ℝ) * (t0 : ℝ)⌋₊, ∫ ω, X_spike n j ω ^ 2 ∂P n = 1 := by
      filter_upwards [Filter.Ici_mem_atTop 1] with n hn
      have h0_mem : 0 ∈ Finset.range ⌊(k n : ℝ) * (t0 : ℝ)⌋₊ := by
        rw [Finset.mem_range, Nat.floor_pos]
        have : (1 : ℝ) ≤ n := by exact_mod_cast hn
        dsimp only [k, t0]; simp only [Nat.cast_add, Nat.cast_one]; linarith
      rw [Finset.sum_eq_single 0 (fun j _ hj ↦ by simp [X_spike, hj]) (fun h ↦ absurd h0_mem h)]
      simpa [X_spike] using (rademacherPi_coord_stats n).2.2.2.1 ⟨0, Nat.succ_pos n⟩
    have h12 := tendsto_nhds_unique (hlim.congr' hev) tendsto_const_nhds; norm_num at h12
  have hsp_not_fclt : ¬ Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n ↦ ⟨(P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X_spike n j ω)), inferInstance⟩)
      atTop (𝓝 stdWienerMeasure) := fun hlim ↦ by
    have hev1 := ((ProbabilityMeasure.continuous_map_of_measurable
      (by fun_prop : Continuous fun γ : C(unitInterval, ℝ) ↦ γ (1 : unitInterval))
      (ContinuousMap.measurable_eval 1)).tendsto stdWienerMeasure).comp hlim
    have hmap_n (n : ℕ) : (((P n).map (fun ω ↦ brokenLine (k n) (fun j ↦ X_spike n j ω))
        ).toProbabilityMeasure.map (fun γ : C(unitInterval, ℝ) ↦ γ (1 : unitInterval))) =
        TauCeti.Probability.rademacherMeasure.toProbabilityMeasure := by
      refine ProbabilityMeasure.toMeasure_injective ?_
      rw [ProbabilityMeasure.toMeasure_map, Measure.coe_toProbabilityMeasure,
        Measure.coe_toProbabilityMeasure, Measure.map_map (ContinuousMap.measurable_eval 1)
          (measurable_brokenLine_of_lt fun j _ ↦ by
            by_cases hj : j = 0 <;> [exact hj ▸ measurable_pi_apply _; simp [X_spike, hj]]),
        show ((fun γ : C(unitInterval, ℝ) ↦ γ (1 : unitInterval)) ∘
          fun ω ↦ brokenLine (k n) (fun j ↦ X_spike n j ω)) =
          fun ω : Ω n ↦ ω ⟨0, Nat.succ_pos n⟩ from funext fun ω ↦ by
          simp only [Function.comp_apply, brokenLine_apply_one]
          rw [Finset.sum_eq_single 0 (fun j _ hj ↦ by simp [X_spike, hj])
            (fun h ↦ absurd (Finset.mem_range.mpr (Nat.succ_pos n)) h)]; simp [X_spike],
        ((rademacherPi_coord_stats n).2.1 ⟨0, Nat.succ_pos n⟩).map_eq]
    have heq := (congrArg ProbabilityMeasure.toMeasure <|
      tendsto_nhds_unique (hev1.congr fun n ↦ hmap_n n) tendsto_const_nhds).symm
    rw [ProbabilityMeasure.toMeasure_map, Measure.coe_toProbabilityMeasure,
      map_eval_wienerMeasure 1 1] at heq
    have hpt := congrArg (fun μ : Measure ℝ ↦ μ ({(1 : ℝ)} : Set ℝ)) heq
    have hv_ne : (1 : ℝ≥0) * ⟨(1 : unitInterval).1, (1 : unitInterval).2.1⟩ ≠ 0 :=
      mul_ne_zero one_ne_zero fun h ↦ by simpa using congrArg Subtype.val h
    simp only [TauCeti.Probability.rademacherMeasure_singleton, or_true, ↓reduceIte] at hpt
    rw [gaussianReal_absolutelyContinuous 0 hv_ne (measure_singleton 1)] at hpt; norm_num at hpt
  exact ⟨fun _ ↦ inferInstance, fun _ ↦ inferInstance, hX_indep, hX_mean, hX_lind, hX_var,
    tendsto_brokenLine_wienerMeasure_of_isLindebergArray
      (tendsto_atTop_mono (fun n ↦ Nat.le_succ n) tendsto_id) hX_indep hX_mean hX_lind hX_var,
    hsp_indep, hsp_mean, hsp_var, hsp_not_lind, hsp_not_var, hsp_not_fclt⟩

end Witnesses

end ProbabilityTheory
