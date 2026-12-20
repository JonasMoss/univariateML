module

public import Asymptotics.Face.SelectionStep
public import Asymptotics.Basic.Empirical
import all Asymptotics.Face.SelectionStep

set_option linter.style.header false

/-! # A one-observation curvature test for exact selection

For an interior maximum, average the two losses along one line, with
weights cancelling the linear term. The outward step can be arbitrarily
short. Its loss is nonnegative, so the remaining inward loss is at most
quadratic. A single integrable envelope controls the random maximum.

## Deviations

The curvature bound is in the efficient direction only and only at
positive depth. No uniform control in the other directions is derived.
-/

@[expose] public section
open Set Filter Topology MeasureTheory RealInnerProductSpace
namespace Asymptotics.Face.ExactSelection
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {P : Measure Ω} {ν : Measure X} {ℓ : X → E → ℝ}
  {D : Set E} {p v w : E} {ρ : ℝ} {B : X → ℝ}

/-- One-sided control of the loss, after cancelling the linear term.
A uniform lower bound of -B on the second derivative suffices. -/
def Chord (ℓ : X → E → ℝ) (D : Set E) (p v w : E) (ρ : ℝ) (B : X → ℝ) :=
  ∀ q ∈ D, dist q p < ρ → 0 < ⟪v, q - p⟫ →
    ∀ a ∈ Ioc (0 : ℝ) ρ, ∀ b ∈ Ioc (0 : ℝ) a,
    q + a • w ∈ D → q - b • w ∈ D → ∀ x,
      b * (ℓ x q - ℓ x (q + a • w)) + a * (ℓ x q - ℓ x (q - b • w)) ≤
        b * a ^ 2 * B x

theorem cost_of_oblique {u : E} {J : E →L[ℝ] E} {h z : E} {t C : ℝ} {A : E → ℝ}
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

theorem chord_loss (hc : Chord ℓ D p v w ρ B) (s : IIDSample P ν) (n : ℕ) (ω : Ω)
    {q : E} (hq : q ∈ D) (hd : dist q p < ρ) (hv : 0 < ⟪v, q - p⟫)
    (hm : IsMaxOn (sampleLogLikelihood s ℓ n ω) D q)
    {a b : ℝ} (ha : a ∈ Ioc (0 : ℝ) ρ) (hb : b ∈ Ioc (0 : ℝ) a)
    (hi : q + a • w ∈ D) (ho : q - b • w ∈ D) :
    sampleLogLikelihood s ℓ n ω q - sampleLogLikelihood s ℓ n ω (q + a • w) ≤
      a ^ 2 * ∑ j ∈ Finset.range n, B (s.obs j ω) := by
  have h := Finset.sum_le_sum (s := Finset.range n) fun j _ ↦
    hc q hq hd hv a ha b hb hi ho (s.obs j ω)
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum,← Finset.mul_sum,
    Finset.sum_sub_distrib,Finset.sum_sub_distrib,mul_assoc] at h
  apply le_of_mul_le_mul_left _ hb.1
  exact (le_add_of_nonneg_right (mul_nonneg ha.1.le (sub_nonneg.mpr (hm ho)))).trans h

theorem average_bound [IsProbabilityMeasure P] (s : IIDSample P ν)
    (hm : Measurable B) (hi : Integrable B ν) :
    ∃ C > 0, ∀ᶠ i in highProbability P, empiricalMean s B i.1 i.2 ≤ C := by
  let C := |∫ x, B x ∂ν| + 1
  have h : (∫ x, B x ∂ν) < C := (le_abs_self _).trans_lt (lt_add_one _)
  have ht : TendstoInMeasure P (empiricalMean s B) atTop (fun _ ↦ ∫ x, B x ∂ν) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦
      ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        hm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae hm hi)
  refine ⟨C,by unfold C; positivity,?_⟩
  rw [highProbability_iff]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (tendstoInMeasure_iff_norm.mp ht _ (sub_pos.mpr h)) (fun _ ↦ bot_le) ?_
  intro n
  apply measure_mono
  intro ω hw
  rw [Set.mem_ofPred_eq,Real.norm_eq_abs]
  exact (sub_le_sub (le_of_not_ge hw) le_rfl).trans (le_abs_self _)

variable [MeasurableSpace E]

/-- Feasibility of a short inward interval, and of some outward step
at every positive depth, in the original parameter units. -/
def Steps (D : Set E) (p v w : E) (ρ : ℝ) :=
  ∀ q ∈ D, dist q p < ρ → 0 ≤ ⟪v, q - p⟫ ∧
    ∀ a ∈ Ioc (0 : ℝ) ρ, q + a • w ∈ D ∧
      (0 < ⟪v, q - p⟫ → ∃ b ∈ Ioc (0 : ℝ) a, q - b • w ∈ D)

/-- Exact selection with an oblique curvature direction `w + u`, for a
nuisance step `u` orthogonal to `v`: the nuisance loss is nonnegative at
a maximizer, so curvature in direction `w + u` suffices. -/
theorem oblique_chord_bridge [FiniteDimensional ℝ E] [BorelSpace E] [IsProbabilityMeasure P]
    {s : IIDSample P ν}
    {m : EstimatorSequence Ω E} {J : E →L[ℝ] E} {U : ℕ → Ω → E} {u : E}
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

theorem chord_bridge [FiniteDimensional ℝ E] [BorelSpace E] [IsProbabilityMeasure P]
    {s : IIDSample P ν}
    {m : EstimatorSequence Ω E} {J : E →L[ℝ] E} {U : ℕ → Ω → E}
    (H : Information J) (hw : J w = v) (hj : 0 < ⟪v, w⟫)
    (he : UniformExpansion P (localDomain D p) (contrast s ℓ p) J U)
    (hb : BoundedInProbability P (rootNError m.estimate p))
    (hm : MaximizesInProbability s ℓ D m) (hcons : Consistent P m.estimate p)
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hs : TendstoInDistribution (fun n ω ↦ ⟪U n ω, w⟫) atTop id (fun _ ↦ P) Q)
    (h0 : Q {0} = 0) (hr : 0 < ρ) (hstep : Steps D p v w ρ)
    (hmeas : Measurable B) (hi : Integrable B ν) (hc : Chord ℓ D p v w ρ B) :
    ∀ᶠ i in highProbability P, ⟪v, m.estimate i.1 i.2 - p⟫ = 0 ↔ ⟪U i.1 i.2, w⟫ ≤ 0 := by
  exact oblique_chord_bridge (u := 0) H hw hj he hb hm hcons hs h0 hr (by rwa [add_zero])
    (inner_zero_right _) (fun q hq hd a ha ↦ ⟨((hstep q hq hd).2 a ha).1, by simpa using hq⟩)
    hmeas hi (by rwa [add_zero])

end Asymptotics.Face.ExactSelection
end
