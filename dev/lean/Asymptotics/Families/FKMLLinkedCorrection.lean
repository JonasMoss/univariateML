module

public import Asymptotics.Families.FKMLLinkedCompare
import all Asymptotics.Families.FKMLJointGainSample
import all Asymptotics.Families.FKMLJointGainLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Negligible gain correction for linked fractional fits

The individual power scores need not vanish. A bound on the aggregate pole
at every slightly larger exponent suffices to remove the nonlinear correction
to each fitted log likelihood.

## Deviations
The displacement tightness, sample support and pole bound are inputs.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.FKMLFractional.Gain
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r h k δ ρ K : ℝ} {n : ℕ} {w : Ω}

private theorem side (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (A : Control t r) (hn : 0 < n)
    (hp : ∀ j < n, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hk : ∀ j < n, 0 < gap r t (1 - s.obs j w) + k)
    (hi : Interior t r (fun j ↦ s.obs j w) n h)
    (hbox : max |h| |k| < A.ε) (hD : max |h| |k| ≤ K * logWindow n)
    (hρ : ρ ∈ Ioc (0 : ℝ) 1)
    (h1 : A.C * ρ ^ A.η ≤ ((n : ℝ) ^ δ)⁻¹)
    (h2 : A.C * ρ ^ (A.η - 1) * (K * logWindow n) ≤ ((n : ℝ) ^ (1 - t + δ))⁻¹) :
    |sideError s t r n w h k| ≤ |(n:ℝ)^t * h| *
      (|scaledSum s (smoothTerm t r) t n w| + |scaledSum s (basePole t r) (t+δ) n w| +
        |pole t r (fun j ↦ s.obs j w) n h / (n:ℝ)^(t+δ)| +
        ((n:ℝ)^δ)⁻¹ * empiricalMean s A.G n w) := by
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  have hn0 := Real.rpow_pos_of_pos hn' t
  let p := fun j ↦ s.obs j w
  have hρ0 := hρ.1
  have hC := A.C_pos
  have h2' := (mul_le_mul_of_nonneg_left hD
    (show 0 ≤ A.C * ρ ^ (A.η-1) by positivity)).trans h2
  have hc (j : ℕ) (hj : j ∈ Finset.range n) :
      |correction t r (p j) k h| ≤ (((n:ℝ)^δ)⁻¹ *
        |poleTerm t r (p j) h - basePole t r (p j)| +
        ((n:ℝ)^(1-t+δ))⁻¹ * A.G (p j)) * |h| := by
    have hj' := Finset.mem_range.mp hj
    refine (A.bound (hp j hj') (hi j hj').2 (hk j hj') hbox hρ).trans ?_
    exact mul_le_mul_of_nonneg_right (add_le_add
      (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
      (mul_le_mul_of_nonneg_right h2' (A.nonneg _))) (abs_nonneg _)
  have hsum := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hc)
  rw [← Finset.sum_mul, Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum,
    pole_abs_sum ht hi] at hsum
  have hsum' := hsum.trans (mul_le_mul_of_nonneg_right
    (add_le_add (mul_le_mul_of_nonneg_left (abs_sub _ _)
      (by positivity)) le_rfl) (abs_nonneg _))
  have he : sideError s t r n w h k = (∑ j ∈ Finset.range n, correction t r (p j) k h) +
      h * ∑ j ∈ Finset.range n, smoothTerm t r (p j) := by
    unfold sideError correction p
    rw [Finset.mul_sum,← Finset.sum_add_distrib]
    simp only [sub_add_cancel]
  rw [he]
  refine (abs_add_le _ _).trans ((add_le_add hsum' le_rfl).trans_eq ?_)
  unfold scaledSum empiricalMean p pole
  rw [abs_mul,abs_mul,abs_div,abs_div,abs_div,abs_of_pos hn0,
    abs_of_pos (Real.rpow_pos_of_pos hn' (t+δ)),smul_eq_mul,
    Real.rpow_add hn',Real.rpow_add hn',Real.rpow_sub hn',Real.rpow_one]
  field_simp
  ring


variable [IsProbabilityMeasure P]

theorem correction_of_pole (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1) {H K : ℕ → Ω → ℝ}
    (hb : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ t * H n w))
    (hk : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ r * K n w))
    (hi : ∀ᶠ i in highProbability P, Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2))
    (hj : ∀ᶠ i in highProbability P, ∀ j < i.1, 0 < gap r t (1 - s.obs j i.2) + K i.1 i.2)
    (hz : ∀ δ : ℝ, 0 < δ → Tendsto (fun i ↦ pole t r (fun j ↦ s.obs j i.2) i.1
      (H i.1 i.2) / (i.1 : ℝ)^(t+δ)) (highProbability P) (𝓝 0)) :
    Tendsto (fun i ↦ Gain.sideError s t r i.1 i.2 (H i.1 i.2) (K i.1 i.2))
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded hb
  intro R hR
  apply highProbability_of_bounded hk
  intro S hS
  let M := max R S
  have hM : 0 < M := lt_max_of_lt_left hR
  obtain ⟨A⟩ := control_exists ht hr
  obtain ⟨δ,hδ,hw⟩ := change_window ht.1 A.η_mem.1 hM A.C_pos
  have hb0 := (basePole_moment ht hr hδ).small s
  have hf := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hg : Tendsto (fun i ↦ empiricalMean s A.G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, A.G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability A.measurable A.integrable he
  have hlim := (((hf.abs.add hb0.abs).add (hz δ hδ).abs).add
    ((hrate.comp htend).mul hg)).const_mul M
  simp only [abs_zero,zero_add,zero_mul,mul_zero] at hlim
  have hrad := logWindow_tendsto.const_mul M
  rw [mul_zero] at hrad
  filter_upwards [highProbability_atTop P hw,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hrad.eventually (gt_mem_nhds A.ε_pos)),
    highProbability_atTop P ((tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1:ℝ))),hlim.eventually (gt_mem_nhds hε),hi,hj]
    with i hw' hn hbox hl he ha hsupport
  intro hS' hR'
  rw [Real.norm_eq_abs] at hS' hR'
  rw [Real.dist_eq, sub_zero]
  have hh := hR'.trans (le_max_left R S)
  have hk' := hS'.trans (le_max_right R S)
  have hn' : 1 ≤ (i.1:ℝ) := by exact_mod_cast (show 1 ≤ i.1 from hn)
  have hD := max_le (in_window ht.1 hn' hl hh) (in_window hr.1 hn' hl hk')
  obtain ⟨ρ,hρ,hρ',h1,h2⟩ := hw'
  have hu := side s ht A hn (fun j _ ↦ hp j i.2) hsupport ha
    (hD.trans_lt hbox) hD ⟨hρ,hρ'⟩ h1 h2
  have hnG : 0 ≤ empiricalMean s A.G i.1 i.2 := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun j _ ↦ A.nonneg _)
  exact (hu.trans (mul_le_mul_of_nonneg_right hh (by positivity))).trans_lt he

theorem correction (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1) {H K : ℕ → Ω → ℝ}
    (hb : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ t * H n w))
    (hk : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ t * K n w))
    (hi : ∀ᶠ i in highProbability P, Interior t t (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2))
    (hj : ∀ᶠ i in highProbability P, ∀ j < i.1, 0 < gap t t (1 - s.obs j i.2) + K i.1 i.2)
    (hz : ∀ δ : ℝ, 0 < δ → Tendsto (fun i ↦ pole t t (fun j ↦ s.obs j i.2) i.1
      (H i.1 i.2) / (i.1 : ℝ)^(t+δ)) (highProbability P) (𝓝 0)) :
    Tendsto (fun i ↦ Gain.sideError s t t i.1 i.2 (H i.1 i.2) (K i.1 i.2))
      (highProbability P) (𝓝 0) :=
  correction_of_pole s ht ht hp hb hk hi hj hz

end Asymptotics.FKMLLinked
