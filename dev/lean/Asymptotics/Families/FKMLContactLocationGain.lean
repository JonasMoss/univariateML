module

public import Asymptotics.Families.FKMLContactTranslationGain
public import Asymptotics.Families.FKMLCanonical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical location gains on either FKML contact

A change of units adds the same term to both positive log densities.
Reflection preserves the density. Complete the maximizing estimator in
the normalized chart, then compare its gain with the observed gap sum.

## Deviations
Pointwise in the four true parameters, with scale and both shapes
held. Exactly one shape equals one. The location is free.
-/

public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLUnits Asymptotics.Threshold
open Asymptotics.FKMLTransition (reflectChart mirror_physical mirror_density)
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {p q : Chart} {t : ℝ} {Q : ℕ → Ω → Chart}

private def aligned (d : Bool) (p q : Chart) :=
  if d then reflectChart (standard 1 p q) else standard 1 p q

private def flipProb (d : Bool) (u : ℝ) := if d then 1-u else u

private theorem density_aligned (d : Bool) (hp : p ∈ domain) (hq : q ∈ domain) (u : ℝ) :
    density (physical (aligned d p p) (flipProb d u)) (aligned d p q) =
      density (physical p u) q * (1 / p.1.2)⁻¹ := by
  have hk := one_div_pos.mpr hp.1
  have h := units_density p hk hq (physical p u)
  rw [← units_physical] at h
  cases d
  · exact h
  change density (physical (reflectChart (standard 1 p p)) (1-u))
    (reflectChart (standard 1 p q)) = _
  rw [mirror_physical,standard,mirror_density ((units_domain p hk q).mpr hq)]
  exact h

private theorem aligned_log (d : Bool) (hp : p ∈ domain) (hq : q ∈ domain) (u : ℝ)
    (hpos : 0 < density (physical (aligned d p p) (flipProb d u)) (aligned d p q)) :
    Real.log (density (physical (aligned d p p) (flipProb d u)) (aligned d p q)) =
      logValue (physical p u,q) + Real.log (1 / p.1.2)⁻¹ := by
  have hk : 0 < (1 / p.1.2)⁻¹ := inv_pos.mpr (one_div_pos.mpr hp.1)
  rw [density_aligned d hp hq] at hpos ⊢
  have hρ := pos_of_mul_pos_left hpos hk.le
  rw [Real.log_mul hρ.ne' hk.ne',logValue,ite_eq_left (show (physical p u,q) ∈
    (univ : Set ℝ) ×ˢ domain from ⟨mem_univ _,hq⟩)]

/-- The real log-density difference at a normalized candidate. -/
def gapGain (t : ℝ) (M : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ∑ i ∈ Finset.range n,
    (Real.log (density (gap 1 t (s.obs i w)) (M n w)) -
      Real.log (density (gap 1 t (s.obs i w)) (trueParam 1 t)))

omit [IsProbabilityMeasure P] in
private theorem physical_gain {f : Free} (d : Bool) (hp : p ∈ domain)
    (ht : t ∈ Ico (-1 : ℝ) 1) (he : aligned d p p = trueParam 1 t)
    (h : FKMLMixed.MultiFit s hp d f Q)
    (a : IIDSample P unitLaw) (ha : ∀ᵐ w ∂P, ∀ i, a.obs i w = flipProb d (s.obs i w))
    {M : ℕ → Ω → Chart} (hf : GlobalFit a t f M)
    (hm : ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = aligned d p (Q n w)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, sampleGain s p Q n w = gapGain a t M n w := by
  have ht' : t ∈ Icc (-1 : ℝ) 1 := ⟨ht.1,ht.2.le⟩
  filter_upwards [h,ha,hf,hm,sample_interior a] with w hw hobs hfit hme hi
  filter_upwards [eventually_ge_atTop 3,hw,hme] with n hn hQ hM
  obtain ⟨hq,hmax⟩ := hfit n hn
  unfold sampleGain gapGain
  apply Finset.sum_congr rfl
  intro i hni
  have hpos := fit_positive a ht' hq hmax i (Finset.mem_range.mp hni)
  change 0 < density (gap 1 t (inside (a.obs i w))) (M n w) at hpos
  rw [inside,ite_eq_left (hi i)] at hpos
  have htrue : 0 < density (physical (trueParam 1 t) (a.obs i w)) (trueParam 1 t) := by
    have h₀ := (truth_mem ht' f).1
    rw [density_on h₀ (hi i)]
    exact weight_pos h₀ (hi i)
  have h₁ := aligned_log d hp hQ.1.1 (s.obs i w)
    (by rw [he,← hobs,← hM,true_gap one_pos]; exact hpos)
  have h₂ := aligned_log d hp hp (s.obs i w)
    (by rw [he,← hobs]; exact htrue)
  rw [he,← hobs,← hM,true_gap one_pos] at h₁
  rw [he,← hobs,true_gap one_pos] at h₂
  exact (by rw [h₁,h₂,add_sub_add_right_eq_sub])

omit [IsProbabilityMeasure P] in
private theorem physical_translation (d : Bool) (hp : p ∈ domain)
    (ht : t ∈ Ico (-1 : ℝ) 1) (he : aligned d p p = trueParam 1 t)
    (h : FKMLMixed.MultiFit s hp d locationOnly Q)
    (a : IIDSample P unitLaw) (ha : ∀ᵐ w ∂P, ∀ i, a.obs i w = flipProb d (s.obs i w))
    {M : ℕ → Ω → Chart} (hf : GlobalFit a t locationOnly M)
    (hm : ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = aligned d p (Q n w)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, sampleGain s p Q n w = translationGain a t n w := by
  filter_upwards [physical_gain s d hp ht he h a ha hf hm,hf] with w hw hfit
  filter_upwards [eventually_ge_atTop 3,hw] with n hn hG
  obtain ⟨hq,hmax⟩ := hfit n hn
  let m := sampleMin (leftGaps a 1 t) n w
  have hloc := location_exact ht a (by omega : 0 < n) w hq hmax
  have hx : M n w = shifted t m := by
    exact Prod.ext (Prod.ext (by unfold m; dsimp [shifted]; linarith) (hq.2.2.1 rfl))
      (Prod.ext (hq.2.2.2.1 rfl) (hq.2.2.2.2 rfl))
  rw [hG,gapGain,hx]
  rfl

variable {μ σ : ℝ}

theorem left_location_gain {hp : ((μ, σ), 1, t) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s ((μ, σ), 1, t) Q) atTop (fun z : ℝ ↦ z / 2)
      (fun _ ↦ P) (expMeasure (1/2)) := by
  obtain ⟨M,_,hf,he⟩ := contact_left s hm h
  refine translation_law s ht (sampleGain_measurable s _ hm)
    (physical_translation s false hp ht ?_ h s (Eventually.of_forall fun _ _ ↦ rfl) hf he)
  exact standard_self 1 hp

theorem right_location_gain {hp : ((μ, σ), t, 1) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s ((μ, σ), t, 1) Q) atTop (fun z : ℝ ↦ z / 2)
      (fun _ ↦ P) (expMeasure (1/2)) := by
  obtain ⟨M,_,hf,he⟩ := contact_right s hm h
  refine translation_law (orientedRight s) ht (sampleGain_measurable s _ hm)
    (physical_translation s true hp ht ?_ h (orientedRight s) ?_ ((right_iff s).mp hf) ?_)
  · simp [aligned,standard_self 1 hp,reflectChart,trueParam]
    norm_num
  · filter_upwards [sample_interior s] with w hw i
    change 1 - inside (s.obs i w) = 1 - s.obs i w
    rw [inside,ite_eq_left (hw i)]
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

end Asymptotics.FKMLContact
