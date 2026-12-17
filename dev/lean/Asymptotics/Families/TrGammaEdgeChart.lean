module

public import Asymptotics.Families.LeftGammaClosure

set_option linter.style.header false

/-! # Transformed gamma and inverse transformed gamma at a sharp endpoint

The two log-scale models reduce to one positive-shape generalized gamma
profile. Every positive-width trial has an exact physical realization.
Every sharp trial is approached from positive width, including at tied
contacts. This gives equality of upper bounds for the ordinary and
profiled log likelihoods and an exact criterion for ordinary attainment.

## Deviations

Inputs are log distances from the reference scale, reversed for power
data. The statements use the log-data likelihood. The original-data
Jacobian is parameter independent. The attainment criterion allows
ties with the sharp branch and requires a nonempty sample.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.TrGammaEdgeChart
open LeftGammaRace LeftGammaClosure GenGammaFreePowerBulk

variable {n : ℕ} {a : ℝ} {q : ℝ × ℝ}

def finiteMLE (inverse : Bool) (s₀ : ℝ) (d : Fin n → ℝ) :=
  ∃ p ∈ TrGamma.domain, IsMaxOn (fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) TrGamma.domain p

theorem sharp (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ) (hq : q ∈ profileDomain)
    (hf : IsMaxOn (profiled hn a d) profileDomain q) (he : q.2 = 0) :
    scaledEndpoint hn a d q = (n : ℝ) * a * contact hn a d ∧
    q.1⁻¹ = (∑ i, d i) / (n : ℝ) + contact hn a d ∧
    profiled hn a d q = ∑ i, (log q.1 + q.1 * (-d i - contact hn a d)) := by
  have h : q = (q.1, 0) := Prod.ext rfl he
  rw [h] at hf ⊢
  exact ⟨scaledEndpoint_zero hn ha d _, sharp_rate_eq hn ha d hq.1 hf, profile_sharp hn ha d⟩

private theorem values (inverse : Bool) (s₀ : ℝ) (d : Fin n → ℝ) :
    ((fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) '' TrGamma.domain) =
      ((fun r ↦ ∑ i, GenGamma.logDensity (-d i) r) '' positiveDomain) := by
  rw [← physicalNormalize_image inverse s₀, image_image]
  exact image_congr fun p hp ↦ Finset.sum_congr rfl fun i _ ↦
    physicalNormalize_logDensity inverse s₀ (d i) hp

private theorem dominates (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ)
    {r : GenGamma.Parameter} (hr : r ∈ positiveDomain) :
    ∃ v ∈ profileDomain, 0 < v.2 ∧
      (∑ i, GenGamma.logDensity (-d i) r) ≤ profiled hn a d v := by
  have H := profile_dominates hn ha d hr.1 hr.2
  exact ⟨_, H.1, mul_pos (by positivity) (div_pos hr.1 hr.2), H.2⟩

/-- Even when the contact is observed, the full sharp height can be
approached inside the positive-shape component. -/
private theorem sharp_le (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ)
    {A b : ℝ} (hA : 0 < A)
    (hb : b ∈ upperBounds ((fun r ↦ ∑ i, GenGamma.logDensity (-d i) r) '' positiveDomain)) :
    profiled hn a d (A, 0) ≤ b := by
  rw [profile_sharp hn ha]
  let M := contact hn a d
  let r (k : ℝ) := GenGammaHeldLayerLimit.signedPar M 1 (GenGammaHeldLayerLimit.par k A)
  have hlim (i : Fin n) : Tendsto (fun k ↦ GenGamma.logDensity (-d i) (r k)) (𝓝[>] 0)
      (𝓝 (log A + A * (-d i - M))) := by
    have H := GenGammaHeldLayerLimit.sharp_path hA (sub_nonneg.mpr (contact_upper hn ha d i))
    rw [show log A - A * (contact hn a d - -d i) = log A + A * (-d i - M) by
      dsimp [M]; ring] at H
    apply H.congr
    intro k
    have he := GenGammaHeldLayerLimit.signedPar_logDensity (Or.inl rfl) M (M - -d i)
      (GenGammaHeldLayerLimit.par_location k A)
    rw [show M - 1 * (M - -d i) = -d i by ring] at he
    exact he.symm
  apply le_of_tendsto (tendsto_finsetSum Finset.univ fun i _ ↦ hlim i)
  filter_upwards [self_mem_nhdsWithin] with k (hk : 0 < k)
  have hr : r k ∈ positiveDomain :=
    ⟨GenGammaHeldLayerLimit.par_domain hk hA, show 0 < 1 * (1 / sqrt k) by positivity⟩
  exact hb ⟨r k, hr, rfl⟩

theorem bounds (inverse : Bool) (s₀ : ℝ) (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ) :
    upperBounds ((fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) '' TrGamma.domain) =
      upperBounds (profiled hn a d '' profileDomain) := by
  rw [values]
  ext b
  constructor
  · rintro hb _ ⟨v, hv, rfl⟩
    rcases lt_or_eq_of_le hv.2 with he | he
    · rw [profiled_finite hn ha d hv he]
      exact hb ⟨_, finiteParam_domain hn ha d hv he, rfl⟩
    · rw [show v = (v.1, 0) from Prod.ext rfl he.symm]
      exact sharp_le hn ha d hv.1 hb
  · rintro hb _ ⟨r, hr, rfl⟩
    obtain ⟨v, hv, _, he⟩ := dominates hn ha d hr
    exact he.trans (hb ⟨v, hv, rfl⟩)

theorem profile_is_lub (inverse : Bool) (s₀ : ℝ) (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ)
    (hq : q ∈ profileDomain) (hf : IsMaxOn (profiled hn a d) profileDomain q) :
    IsLUB ((fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) '' TrGamma.domain)
      (profiled hn a d q) := by
  rw [IsLUB, bounds inverse s₀ hn ha d]
  exact ⟨by rintro _ ⟨v, hv, rfl⟩; exact hf hv, fun _ hb ↦ hb ⟨q, hq, rfl⟩⟩

private theorem finite_width (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ)
    (hq : q ∈ profileDomain) (he : 0 < q.2) :
    let r := finiteParam hn a d q
    (n : ℝ) * a * (r 1 / r 2) = q.2 := by
  let r := finiteParam hn a d q
  have hr := finiteParam_domain hn ha d hq he
  have h1 : 0 < r 1 := hr.1
  have h2 : 0 < r 2 := hr.2
  have hc := finiteParam_coordinates hn ha d hq he
  have hA : 0 < q.1 := hq.1
  calc
    _ = (n : ℝ) * a * (1 / (r 2) ^ 2) / (1 / (r 1 * r 2)) := by
      change (n : ℝ) * a * (r 1 / r 2) = _
      field_simp
    _ = (n : ℝ) * a * (q.1 / a * q.2 / n) / q.1 := by rw [hc.1, hc.2]
    _ = _ := by field_simp

/-- Every positive-width winning trial has an ordinary maximizing triple
with the reported shape product, reciprocal power and log scale. -/
theorem realize (inverse : Bool) (s₀ : ℝ) (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ)
    (hq : q ∈ profileDomain) (hf : IsMaxOn (profiled hn a d) profileDomain q) (he : 0 < q.2) :
    ∃ p ∈ TrGamma.domain,
      IsMaxOn (fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) TrGamma.domain p ∧
      p 0 * p 1 = q.1 ∧ (n : ℝ) * a * (p 1)⁻¹ = q.2 ∧
      (n : ℝ) * a * (if inverse then -(log (p 2) - log s₀) else log (p 2) - log s₀) =
        scaledEndpoint hn a d q := by
  have him : finiteParam hn a d q ∈ physicalNormalize inverse s₀ '' TrGamma.domain := by
    rw [physicalNormalize_image]
    exact finiteParam_domain hn ha d hq he
  obtain ⟨p, hp, hpr⟩ := him
  have hc := physical_coordinates inverse s₀ hp
  dsimp only at hc
  rw [hpr] at hc
  refine ⟨p, hp, ?_, ?_, ?_, ?_⟩
  · intro v hv
    have hb := (profile_is_lub inverse s₀ hn ha d hq hf).1
      (show (∑ i, physicalLog inverse s₀ (d i) v) ∈
        ((fun p ↦ ∑ i, physicalLog inverse s₀ (d i) p) '' TrGamma.domain) from ⟨v, hv, rfl⟩)
    apply hb.trans_eq
    rw [profiled_finite hn ha d hq he, ← hpr]
    exact Finset.sum_congr rfl fun i _ ↦ (physicalNormalize_logDensity inverse s₀ (d i) hp).symm
  · exact hc.2.1.symm.trans (finiteParam_coordinates hn ha d hq he).1
  · rw [← hc.1]
    exact finite_width hn ha d hq he
  · rw [← hc.2.2, scaledEndpoint_finite hn ha d hq he]

/-- Exact finite attainment allows an ordinary maximizer tied with a
sharp one. No uniqueness or tie-breaking assumption is needed. -/
theorem finite_iff (inverse : Bool) (s₀ : ℝ) (hn : 0 < n) (ha : 0 < a) (d : Fin n → ℝ) :
    finiteMLE inverse s₀ d ↔
      ∃ q ∈ profileDomain, IsMaxOn (profiled hn a d) profileDomain q ∧ 0 < q.2 := by
  constructor
  · rintro ⟨p, hp, hf⟩
    let r := physicalNormalize inverse s₀ p
    have hr : r ∈ positiveDomain := by
      rw [← physicalNormalize_image inverse s₀]
      exact ⟨p, hp, rfl⟩
    obtain ⟨v, hv, he, hl⟩ := dominates hn ha d hr
    have hb : (∑ i, physicalLog inverse s₀ (d i) p) ∈
        upperBounds (profiled hn a d '' profileDomain) := by
      rw [← bounds inverse s₀ hn ha d]
      rintro _ ⟨u, hu, rfl⟩
      exact hf hu
    refine ⟨v, hv, ?_, he⟩
    intro u hu
    exact (hb ⟨u, hu, rfl⟩).trans ((Finset.sum_congr rfl fun i _ ↦
      physicalNormalize_logDensity inverse s₀ (d i) hp).trans_le hl)
  · rintro ⟨v, hv, hf, he⟩
    obtain ⟨p, hp, hm, _⟩ := realize inverse s₀ hn ha d hv hf he
    exact ⟨p, hp, hm⟩

end Asymptotics.TrGammaEdgeChart
