module

public import Asymptotics.Face.SelectionChord
import all Asymptotics.Face.SelectionStep

set_option linter.style.header false

/-! # Exact selection with an oblique curvature direction

Let w be the efficient step and u a nuisance step. If these directions
are orthogonal in the information metric, their quadratic losses add.
At a maximizer, the nuisance loss is nonnegative. An upper curvature
bound in the direction w + u therefore suffices for the sign test.

## Deviations

The uniform expansion, tightness, feasibility and integrable chord
bound are assumptions. No curvature estimate in direction w is needed.
-/

@[expose] public section
open Set Filter Topology MeasureTheory RealInnerProductSpace
namespace Asymptotics.Face.ExactSelection
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  {v w u : E} {J : E →L[ℝ] E}

theorem cost_of_oblique {h z : E} {t C : ℝ} {A : E → ℝ}
    (H : Information J) (hw : J w = v) (horth : ⟪v, u⟫ = 0)
    (h₀ : |A h - criterion J z h| < t ^ 2)
    (h₁ : |A (h + t • w) - criterion J z (h + t • w)| < t ^ 2)
    (h₂ : |A (h + t • u) - criterion J z (h + t • u)| < t ^ 2)
    (h₃ : |A (h + t • (w + u)) - criterion J z (h + t • (w + u))| < t ^ 2)
    (hn : 0 ≤ A (h + t • u) - A h)
    (hc : A (h + t • (w + u)) - A h ≤ C * t ^ 2) :
    A (h + t • w) - A h ≤ (C + 4) * t ^ 2 := by
  have he : criterion J z (h + t • (w + u)) - criterion J z (h + t • u) =
      criterion J z (h + t • w) - criterion J z h := by
    rw [smul_add, add_comm (t • w), ← add_assoc, step_difference H hw, step_difference H hw,
      inner_add_right, real_inner_smul_right, horth, mul_zero, add_zero]
  linarith only [he, hn, hc, (abs_lt.mp h₀).1, (abs_lt.mp h₁).2,
    (abs_lt.mp h₂).2, (abs_lt.mp h₃).1]

variable [MeasurableSpace E]
  {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {P : Measure Ω} {ν : Measure X} {ℓ : X → E → ℝ}
  {D : Set E} {p : E} {ρ : ℝ} {B : X → ℝ}

theorem oblique_chord_bridge [FiniteDimensional ℝ E] [BorelSpace E] [IsProbabilityMeasure P]
    {s : IIDSample P ν}
    {m : EstimatorSequence Ω E} {J : E →L[ℝ] E} {U : ℕ → Ω → E}
    (H : Information J) (hw : J w = v) (hj : 0 < ⟪v, w⟫)
    (he : UniformExpansion P (localDomain D p) (contrast s ℓ p) J U)
    (hb : BoundedInProbability P (rootNError m.estimate p))
    (hm : MaximizesInProbability s ℓ D m) (hcons : Consistent P m.estimate p)
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hs : TendstoInDistribution (fun n ω ↦ ⟪U n ω, w⟫) atTop id (fun _ ↦ P) Q)
    (h0 : Q {0} = 0) (hr : 0 < ρ) (hstep : Steps D p v (w + u) ρ)
    (horth : ⟪v, u⟫ = 0)
    (hside : ∀ q ∈ D, dist q p < ρ → ∀ a ∈ Ioc (0 : ℝ) ρ, q + a • w ∈ D ∧ q + a • u ∈ D)
    (hmeas : Measurable B) (hi : Integrable B ν) (hc : Chord ℓ D p v (w + u) ρ B) :
    ∀ᶠ i in highProbability P, ⟪v, m.estimate i.1 i.2 - p⟫ = 0 ↔ ⟪U i.1 i.2, w⟫ ≤ 0 := by
  obtain ⟨C,hC,havg⟩ := average_bound s hmeas hi
  have hfit : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ D ∧
      IsMaxOn (sampleLogLikelihood s ℓ i.1 i.2) D (m.estimate i.1 i.2) := hm
  have hnear : ∀ᶠ i in highProbability P, dist (m.estimate i.1 i.2) p < ρ := by
    simpa only [highProbability_iff,not_lt] using tendstoInMeasure_iff_dist.mp hcons ρ hr
  have hn := highProbability_atTop P (eventually_gt_atTop (0 : ℕ))
  suffices h : ∀ᶠ i in highProbability P,
      ⟪v, rootNError m.estimate p i.1 i.2⟫ = 0 ↔ ⟪U i.1 i.2, w⟫ ≤ 0 by
    filter_upwards [h,hn] with i hh hn'
    simpa only [rootNError,real_inner_smul_right,mul_eq_zero,
      (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn')).ne',false_or] using hh
  refine step_bridge H hw hj he hb hs h0 (show 0 < C + 4 by positivity) ?_
  intro t ht
  have ha : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹ * t) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const t
  have ht' := sq_pos_of_pos ht.1
  have he₀ := trial_error he hb 0 ht'
  simp only [add_zero] at he₀
  filter_upwards [hn, hfit, hnear, havg, highProbability_atTop P
    (ha.eventually (gt_mem_nhds hr)), he₀, trial_error he hb (t • w) ht',
    trial_error he hb (t • u) ht', trial_error he hb (t • (w + u)) ht']
    with i hn' hm' hd hB hu he₀' he₁ he₂ he₃
  let q := m.estimate i.1 i.2
  let h := rootNError m.estimate p i.1 i.2
  let a := (Real.sqrt (i.1 : ℝ))⁻¹ * t
  have hpos : 0 < Real.sqrt (i.1 : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn')
  have ha' : a ∈ Ioc (0 : ℝ) ρ := ⟨mul_pos (inv_pos.mpr hpos) ht.1,le_of_lt hu⟩
  obtain ⟨hv,hfeas⟩ := hstep q hm'.1 hd
  obtain ⟨hin,hout⟩ := hfeas a ha'
  have hq : localMap p i.1 h = q := by
    rw [localMap_apply,scale_eq hn']
    unfold h rootNError
    rw [inv_smul_smul₀ hpos.ne',add_comm,sub_add_cancel]
  have hq' (d : E) : localMap p i.1 (h + t • d) = q + a • d := by
    rw [localMap_apply,smul_add,← add_assoc,← localMap_apply p i.1 h,hq,scale_eq hn',smul_smul]
  have hv' : ⟪v, h⟫ = Real.sqrt (i.1 : ℝ) * ⟪v, q - p⟫ := real_inner_smul_right _ _ _
  have heq (d : E) : contrast s ℓ p i.1 i.2 (h + t • d) - contrast s ℓ p i.1 i.2 h =
      sampleLogLikelihood s ℓ i.1 i.2 q - sampleLogLikelihood s ℓ i.1 i.2 (q + a • d) := by
    rw [contrast, contrast, hq', hq, sub_sub_sub_cancel_left]
  have hdom (d : E) (hd' : q + a • d ∈ D) : h + t • d ∈ localDomain D p i.1 := by
    rw [localDomain, mem_preimage, hq']
    exact hd'
  have hdom₀ : h ∈ localDomain D p i.1 := by
    rw [localDomain, mem_preimage, hq]
    exact hm'.1
  obtain ⟨h₁, h₂⟩ := hside q hm'.1 hd a ha'
  change h ∈ localDomain D p _ ∧ h + t • w ∈ localDomain D p _ ∧ 0 ≤ ⟪v, h⟫ ∧
    0 ≤ _ ∧ (0 < ⟪v, h⟫ → _)
  refine ⟨hdom₀, hdom w h₁, hv'.symm ▸ mul_nonneg hpos.le hv,
    (heq w).symm ▸ sub_nonneg.mpr (hm'.2 h₁), fun hlt ↦ ?_⟩
  rw [hv'] at hlt
  obtain ⟨b, hb', ho⟩ := hout (pos_of_mul_pos_right hlt hpos.le)
  refine cost_of_oblique H hw horth (he₀' hdom₀) (he₁ (hdom w h₁)) (he₂ (hdom u h₂))
    (he₃ (hdom (w + u) hin)) ?_ ?_
  · rw [heq]
    exact sub_nonneg.mpr (hm'.2 h₂)
  rw [heq]
  refine (chord_loss hc s i.1 i.2 hm'.1 hd (pos_of_mul_pos_right hlt hpos.le)
    hm'.2 ha' hb' hin ho).trans ?_
  refine le_trans ?_ (mul_le_mul_of_nonneg_right hB (sq_nonneg t))
  unfold empiricalMean a
  rw [smul_eq_mul, mul_pow, inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  exact le_of_eq (by ring)

end Asymptotics.Face.ExactSelection
end
