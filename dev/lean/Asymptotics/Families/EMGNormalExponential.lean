module
public import Asymptotics.Families.NormalFaceDecision
public import Asymptotics.Families.LeftEMGNormalConfine
public import Asymptotics.Families.LeftEMGEdgeFull
import all Asymptotics.Families.EMGRegular
set_option linter.style.header false

/-! # Exclusion of translated exponentials at normal truth

Approach any feasible exponential by finite EMG parameters with vanishing
Gaussian width. A shift of the endpoint ensures convergence even at an
observation. The simultaneous EMG gap outside a neighborhood of the true
normal therefore extends to all feasible translated exponentials.

## Deviations

The comparison uses standard normal samples and includes support contact.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalExponential
open EMGRegular LeftEMGNormalConfine LeftEMGEdgeFull NormalFaceFit
open UnivariateML.SkewLSGaussian (Φ cdf_atTop)

variable {n : ℕ} {e c : ℝ}

noncomputable def approach (e c r : ℝ) :=
  LeftEMGNormalMgf.par (e - 2/r) (r⁻¹^2) c

theorem limit (x : ℝ) (he : e ≤ x) (hc : 0 < c) :
    Tendsto (fun r ↦ logDensity x (approach e c r)) atTop (𝓝 (log c - c * (x-e))) := by
  have hz : Tendsto (fun r : ℝ ↦ (x - (e - 2/r))/(r⁻¹^2) - c * r⁻¹^2) atTop atTop := by
    refine tendsto_atTop_mono' _ ?_ (tendsto_id : Tendsto (id : ℝ → ℝ) atTop atTop)
    filter_upwards [eventually_ge_atTop 1, eventually_ge_atTop c] with r hr hr'
    have hr0 : 0 < r := by linarith
    have h1 : c * r⁻¹^2 ≤ r := by
      refine le_trans (mul_le_of_le_one_right hc.le ?_) hr'
      exact pow_le_one₀ (by positivity) ((inv_le_one₀ hr0).mpr hr)
    have h2 : 2*r ≤ (x - (e - 2/r))/(r⁻¹^2) := by
      rw [le_div_iff₀ (by positivity)]
      rw [show 2*r*r⁻¹^2 = 2/r by field_simp]
      linarith
    change r ≤ _
    linarith
  have hLog := (cdf_atTop.comp hz).log one_ne_zero
  have hi : Tendsto (fun r : ℝ ↦ r⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have hu := (tendsto_const_nhds (x := log c)).add (((hi.pow 2).const_mul c).pow 2 |>.div_const 2)
  have hv := ((hi.const_mul 2).const_sub e).const_sub x |>.const_mul c
  have h := (hu.sub hv).add hLog
  simp only [zero_pow (by decide : (2 : ℕ) ≠ 0), mul_zero, zero_div, add_zero,
    sub_zero, log_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with r hr
  have hp : approach e c r ∈ domain := LeftEMGNormalMgf.par_mem (by positivity) hc
  rw [logDensity_formula hp]
  simp only [div_eq_mul_inv, Function.comp_apply]
  rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excluded (s : IIDSample P (gaussianReal 0 1)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ hn : 0 < n, let x := data s n ω;
        ∀ e c : ℝ, e ≤ Twopiece4GedProfilePath.first hn x → 0 < c →
          likelihood x (.hard e c) < likelihood x (.gaussian 0 1) := by
  let U := {z : Fin 3 → EReal | ((1 / 2 : ℝ) : EReal) < z 1}
  have ho : IsOpen U := isOpen_lt continuous_const (continuous_apply _)
  have h0 : normalPoint ∈ U := by
    change ((1 / 2 : ℝ) : EReal) < 1
    exact_mod_cast (by norm_num : (1 / 2 : ℝ) < 1)
  obtain ⟨δ,hδ,G,hG,hB⟩ := excludes_outside s ho h0
  refine ⟨G,hG,?_⟩
  intro n ω hω hn x e c he hc
  have hgap (p : Parameter) (hp : p ∈ domain) (hs : p 1 ≤ 1 / 2) :
      likelihood x (.smooth p) ≤ likelihood x (.gaussian 0 1) - n * δ := by
    have hout : compactify p ∉ U := by
      change ¬ ((1 / 2 : ℝ) : EReal) < (p 1 : EReal)
      exact not_lt.mpr (EReal.coe_le_coe_iff.mpr hs)
    have h := hB n ω hω (some p) ⟨p,hp,rfl,hout⟩
    simp only [meanGap, empiricalMean, LeftEMGNormalConfine.compare, smul_eq_mul,
      ← Fin.sum_univ_eq_sum_range, truth_eq] at h
    have hpos : 0 < (n : ℝ) := by positivity
    rw [← mul_sub, lt_inv_mul_iff₀ hpos] at h
    simp only [likelihood, x, data]
    linarith only [h]
  have hlim : Tendsto (fun r ↦ likelihood x (.smooth (approach e c r))) atTop
      (𝓝 (likelihood x (.hard e c))) :=
    tendsto_finsetSum Finset.univ (fun i _ ↦
      limit (x i) (he.trans (Twopiece4GedProfilePath.first_le hn x i)) hc)
  have hu : Tendsto (fun r : ℝ ↦ r⁻¹^2) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero (𝕜 := ℝ)).pow 2
  apply lt_of_le_of_lt _ (sub_lt_self _ (show 0 < (n : ℝ) * δ by positivity))
  apply le_of_tendsto hlim
  filter_upwards [eventually_gt_atTop 0, hu.eventually (gt_mem_nhds (by norm_num :
    (0:ℝ) < 1 / 2))] with r hr hu'
  exact hgap _ (LeftEMGNormalMgf.par_mem (by positivity) hc) hu'.le

end Asymptotics.EMGNormalExponential
