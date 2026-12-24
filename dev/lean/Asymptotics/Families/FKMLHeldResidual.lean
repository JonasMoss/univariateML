module

public import Asymptotics.Families.FKMLFractionalResidual
public import Asymptotics.Families.FKMLFractionalLocalization
public import Asymptotics.Families.FKMLJointReportGain
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional endpoint fits with a small aggregate score

The pole comparison only needs a score sum negligible on the endpoint
scale. Subtract the fitted score from the smooth term before applying
the common-sign absorption bound.

## Deviations
The pointwise comparison and the aggregate score bound are inputs.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional

namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r δ ε : ℝ}

def LooseControl (t r K C η ε : ℝ) (G : ℝ → ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) : Prop :=
  Interior t r p n h ∧ ∃ E : ℕ → ℝ, |∑ j ∈ Finset.range n, E j| ≤ ε * (n : ℝ) ^ t ∧
    ∀ i < n, ∀ ρ : ℝ, 0 < ρ → ρ ≤ 1 →
      |E i - (poleTerm t r (p i) h + smoothTerm t r (p i))| ≤
      C * ρ ^ η * |poleTerm t r (p i) h - basePole t r (p i)| +
        C * ρ ^ (η - 1) * (K * logWindow n) * G (p i)

def LooseFits (t r : ℝ) (s : IIDSample P unitLaw) (Y : ℕ → Ω → ℝ) : Prop :=
  ∃ K C η : ℝ, 0 < K ∧ 0 < C ∧ 0 < η ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P, LooseControl t r K C η ε G
      (fun j ↦ s.obs j i.2) i.1 (Y i.1 i.2 / (i.1 : ℝ) ^ t)

theorem loose_of_accurate {s : IIDSample P unitLaw} {Y : ℕ → Ω → ℝ}
    (hY : LocalFits t r s Y) : LooseFits t r s Y := by
  obtain ⟨K,C,η,hK,hC,hη,G,hm,hi,hg,hf⟩ := hY
  refine ⟨K,C,η,hK,hC,hη,G,hm,hi,hg,?_⟩
  intro ε hε
  filter_upwards [hf] with i h
  obtain ⟨fit,c,he⟩ := h
  refine ⟨fit.hi, fun j ↦ endpointScore fit.a fit.b (fit.u j) * c, ?_, he⟩
  rw [← Finset.sum_mul, fit.stationary, zero_mul, abs_zero]
  positivity

theorem loose_absorb {n : ℕ} {A B F E G : ℕ → ℝ} {k d b : ℝ}
    (hk : 0 ≤ k) (hk' : k ≤ 1 / 2)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (hz : |∑ i ∈ Finset.range n, E i| ≤ b)
    (he : ∀ i < n, |E i - (A i + F i)| ≤ k * |A i - B i| + d * G i) :
    |∑ i ∈ Finset.range n, A i| ≤ 2 * (|∑ i ∈ Finset.range n, F i| +
      k * |∑ i ∈ Finset.range n, B i| + d * ∑ i ∈ Finset.range n, G i) + 2 * b := by
  have h := absorb (E := fun _ ↦ 0) (F := fun i ↦ F i - E i) (G := G) (d := d)
    hk hk' hs (by simp) (fun i hi ↦ by
      rw [show 0 - (A i + (F i - E i)) = E i - (A i + F i) by ring]
      exact he i hi)
  rw [Finset.sum_sub_distrib] at h
  linarith only [h, hz, abs_sub (∑ i ∈ Finset.range n, F i) (∑ i ∈ Finset.range n, E i)]

theorem bound_score (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {n : ℕ} {w : Ω} {K C η v ρ : ℝ} {G : ℝ → ℝ}
    (hn : 0 < n) (hk : ((n : ℝ) ^ δ)⁻¹ ≤ 1 / 2)
    (hg : ∀ x, 0 ≤ G x) (hρ : 0 < ρ) (hρ' : ρ ≤ 1)
    (h1 : C * ρ ^ η ≤ ((n : ℝ) ^ δ)⁻¹)
    (h2 : C * ρ ^ (η - 1) * (K * logWindow n) ≤ ((n : ℝ) ^ (1 - t + δ))⁻¹)
    (hfit : LooseControl t r K C η ε G (fun i ↦ s.obs i w) n (v / (n : ℝ) ^ t)) :
    feasible (scale 1 (1 / t) n) n (fun i ↦ y.obs i w) v ∧
    |score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun i ↦ y.obs i w) v| ≤
      2 * (|scaledSum s (smoothTerm t r) t n w| +
        |scaledSum s (basePole t r) (t + δ) n w| +
        ((n : ℝ) ^ δ)⁻¹ * empiricalMean s G n w) + 2 * ε := by
  obtain ⟨hfit, E, he, hf⟩ := hfit
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h : (0 : ℝ) < (n : ℝ) ^ t := by positivity
  constructor
  · intro i hi
    simp only [rate, hy]
    simpa [mul_add, mul_div_cancel₀ _ h.ne'] using mul_pos h (hfit i hi).2
  rw [score_identity y hn w v (fun j ↦ hy j w), abs_div, abs_of_pos h]
  have hh := loose_absorb (k := ((n : ℝ) ^ δ)⁻¹) (d := ((n : ℝ) ^ (1 - t + δ))⁻¹)
    (F := fun i ↦ smoothTerm t r (s.obs i w)) (G := fun i ↦ G (s.obs i w))
    (by positivity) hk (pole_sign ht hfit) he (fun i hi ↦
      (hf i hi ρ hρ hρ').trans (add_le_add (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
        (mul_le_mul_of_nonneg_right h2 (hg _))))
  refine (div_le_div_of_nonneg_right hh h.le).trans_eq ?_
  rw [add_div, show 2 * (ε * (n : ℝ) ^ t) / (n : ℝ) ^ t = 2 * ε by field_simp]
  congr 1
  unfold scaledSum empiricalMean
  rw [abs_div, abs_div, abs_of_pos h, abs_of_pos (Real.rpow_pos_of_pos hn' (t + δ)),
    smul_eq_mul, Real.rpow_add hn', Real.rpow_add hn', Real.rpow_sub hn', Real.rpow_one]
  field_simp

theorem residual [IsProbabilityMeasure P] (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {Y : ℕ → Ω → ℝ} (hY : LooseFits t r s Y) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate y i.1 i.2 (Y i.1 i.2) ε := by
  obtain ⟨K, C, η, hK, hC, hη, G, hm, hi, hg, hf⟩ := hY
  obtain ⟨δ, hδ, hw⟩ := change_window ht.1 hη hK hC
  have hbase := (basePole_moment ht hr hδ).small s
  have hrem := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hmean : Tendsto (fun i ↦ empiricalMean s G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability hm hi he
  have hbound := ((hrem.abs.add hbase.abs).add ((hrate.comp htend).mul hmean)).const_mul 2
  simp only [abs_zero, zero_add, zero_mul, mul_zero] at hbound
  filter_upwards [hf (ε/4) (by positivity), highProbability_atTop P hw, highProbability_atTop P
    (eventually_gt_atTop 0), highProbability_atTop P
    (hrate.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num))),
    hbound.eventually (gt_mem_nhds (half_pos hε))] with i fit hi hn hk he
  obtain ⟨ρ, hρ, hρ', h1, h2⟩ := hi
  have h := bound_score ht s y hy hn hk hg hρ hρ' h1 h2 fit
  refine ⟨h.1, h.2.trans_lt ?_⟩
  exact (add_lt_add_left he _).trans_eq (by ring)

end Asymptotics.FKMLHeld
