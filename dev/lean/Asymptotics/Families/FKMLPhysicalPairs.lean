module

public import Asymptotics.Families.FKMLPhysicalJoint
public import Asymptotics.Families.FKMLRestrictedRecovery
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint CC and CF laws at the faster coefficient rates

Issue #142. Use the two free rows to recover each nonzero coefficient at
its own rate, in the original physical units. With both rates critical
this also handles any singleton by adjoining a held coordinate.

## Deviations
For CF these results use exactly two free coefficients. The four
one-parameter laws are in `FKMLPhysicalLaws`.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLMixed (Free MultiFit)
namespace Asymptotics.FKMLUnits.Pair

local notation "c" => (1/2 : ℝ)

/-- The shape flags denote left and right in CC, right and left in CF. -/
def covers (cf : Bool) (f : Free) (k : Pair) : Prop :=
  let left := if cf then f.slow else f.fast
  let right := if cf then f.fast else f.slow
  match k with
  | locScale => left = false ∧ right = false
  | locLeft => f.scale = false ∧ right = false
  | locRight => f.scale = false ∧ left = false
  | scaleLeft => f.loc = false ∧ right = false
  | scaleRight => f.loc = false ∧ left = false
  | shapes => f.loc = false ∧ f.scale = false

def originalRates (mirror : Bool) (r : ℝ × ℝ) (k : Pair) : Chart :=
  let z := k.rates r
  if mirror then (z.1,z.2.2,z.2.1) else z

def statistic (mirror : Bool) (p : Chart) (t : ℝ) (r : ℝ × ℝ) (k : Pair) (q : Chart) :=
  ((coordinates c t r 0 (canonicalFit mirror p q)).1,errors (k.originalRates mirror r) p q)

def report (mirror : Bool) (p : Chart) (t l : ℝ) (k : Pair) (y : ℝ × ℝ) :=
  (y,physicalError mirror p (k.solve t y (l,c/c,t/c)))

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure Ω'} [IsProbabilityMeasure μ]
    (s : IIDSample P unitLaw) {p : Chart} {Q : ℕ → Ω → Chart} {k : Pair}
    {Y : Ω' → ℝ × ℝ} {d : Bool} {f : Free} {m σ t : ℝ}

theorem pair_limit {hp : p ∈ domain} (mirror : Bool) (ht : 0 < t)
    (he : canonicalFit mirror p p = trueParam c t)
    {R : ℕ → ℝ × ℝ} (hr : ∀ᶠ n in atTop, (R n).2 ≠ 0)
    {l : ℝ} (hz : Tendsto (fun n ↦ (R n).1 / (R n).2) atTop (𝓝 l))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp d f Q)
    (hk : ∀ᵐ w ∂P, ∀ᶠ n in atTop, k.holds t (canonicalFit mirror p (Q n w)))
    (hl : TendstoInDistribution (fun n w ↦ (coordinates c t (R n) 0
      (canonicalFit mirror p (Q n w))).1) atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ k.statistic mirror p t (R n) (Q n w)) atTop
      (k.report mirror p t l ∘ Y) (fun _ ↦ P) μ := by
  have hx : Continuous (canonicalFit mirror p) := by
    cases mirror
    · exact continuous_units _ _
    exact FKMLTransition.continuous_reflectChart.comp (continuous_units _ _)
  have hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ canonicalFit mirror p (Q n w)) atTop (𝓝 (trueParam c t)) := by
    rw [← he]
    exact (physical_consistent s h).mono fun _ hw ↦ (hx.tendsto _).comp hw
  have H := k.solve_limit (Q := fun n w ↦ canonicalFit mirror p (Q n w))
    ht (fun n ↦ hx.measurable.comp_aemeasurable (hm n)) hc hk hr hz hl
  have hg : Continuous (fun z : (ℝ × ℝ) × Chart ↦ (z.1,physicalError mirror p z.2)) := by
    cases mirror <;>
      simp only [physicalError, lengths, unreflect, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine (H.continuous_comp hg).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [Function.comp_apply,← he]
  have hx' := div_pos (show 0 < c by norm_num) hp.1
  cases mirror
  · exact Prod.ext rfl (errors_units p hx' (k.rates (R n)) (Q n w))
  exact Prod.ext rfl (errors_reflected p hx' (k.originalRates true (R n)) (Q n w))

theorem double_pair {hp : ((m, σ), c, c) ∈ domain} (hk : k.covers false f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    TendstoInDistribution (fun n w ↦ k.statistic false ((m, σ), c, c) c (doubleRates n) (Q n w))
      atTop (k.report false ((m, σ), c, c) c 1 ∘ fun z ↦ (doubleData (FKMLDouble.report f z)).1)
      (fun _ ↦ P) FKMLDouble.law := by
  have hr : ∀ᶠ n in atTop, (doubleRates n).2 ≠ 0 :=
    (eventually_gt_atTop 1).mono fun _ hn ↦ (FKMLDouble.rate_pos hn).ne'
  have hj := (double_joint s hm h).continuous_comp continuous_fst
  refine pair_limit s false (by norm_num : 0 < c) (standard_self c hp) hr
    (tendsto_const_nhds.congr' (hr.mono fun _ hn ↦ (div_self hn).symm)) hm h ?_ hj
  obtain ⟨M,_,hf,he⟩ := double s hm h
  filter_upwards [hf,he] with w hw hw'
  filter_upwards [eventually_ge_atTop 3,hw'] with n hn he'
  have hz := (hw n hn).1
  rw [he'] at hz
  obtain ⟨_,hl,hs,ha,hb⟩ := hz
  change k.holds c (standardized c ((m, σ), c, c) Q n w)
  cases k <;> simp only [covers,holds,Bool.false_eq_true,↓reduceIte] at hk ⊢ <;> tauto

open FKMLTransition (experiment project bothReport)

theorem ratio_zero (ht : t ∈ Ioo c 1) :
    Tendsto (fun n ↦ (transitionRates t n).1/(transitionRates t n).2) atTop (𝓝 0) := by
  have h := FKMLTransition.Single.scale.coef_zero ht
  unfold FKMLTransition.Single.coef at h
  simpa only [FKMLTransition.Single.slope,mul_one,transitionRates] using h

def endpoints (ht : t ∈ Ioo c 1) (f : Free) (z : FKMLTransition.Input) :=
  (project ht (FKMLTransition.shapes t f) (bothReport t z)).1.1

theorem transition_pair {hp : ((m, σ), c, t) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hk : k.covers true f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true f Q) :
    TendstoInDistribution
      (fun n w ↦ k.statistic false ((m, σ), c, t) t (transitionRates t n) (Q n w))
      atTop (k.report false ((m, σ), c, t) t 0 ∘ endpoints ht f) (fun _ ↦ P) (experiment t) := by
  refine pair_limit s false (show 0 < t by linarith [ht.1]) (standard_self c hp)
    ((transition_rates_pos t).mono fun _ hn ↦ hn.2) (ratio_zero ht) hm h ?_
    ((transition_joint s ht hf hm h).continuous_comp continuous_fst)
  obtain ⟨M,_,hM,he⟩ := transition s hm h
  filter_upwards [hM,he] with w hw hw'
  filter_upwards [eventually_ge_atTop 3,hw'] with n hn he'
  have hz := (hw n hn).1
  rw [he'] at hz
  obtain ⟨_,hl,hs,ha,hb⟩ := hz
  change k.holds t (standardized c ((m, σ), c, t) Q n w)
  cases k <;> simp only [covers,holds,↓reduceIte] at hk ⊢ <;> tauto

theorem transition_right_pair {hp : ((m, σ), t, c) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hk : k.covers true f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    TendstoInDistribution
      (fun n w ↦ k.statistic true ((m, σ), t, c) t (transitionRates t n) (Q n w))
      atTop (k.report true ((m, σ), t, c) t 0 ∘ endpoints ht f) (fun _ ↦ P) (experiment t) := by
  have he : canonicalFit true ((m, σ), t, c) ((m, σ), t, c) = trueParam c t := by
    norm_num [canonicalFit,standard_self c hp,FKMLTransition.reflectChart,trueParam]
  refine pair_limit s true (show 0 < t by linarith [ht.1]) he
    ((transition_rates_pos t).mono fun _ hn ↦ hn.2) (ratio_zero ht) hm h ?_
    ((transition_right_joint s ht hf hm h).continuous_comp continuous_fst)
  obtain ⟨M,_,hM,heq⟩ := transition_right s hm h
  filter_upwards [hM,heq] with w hw hw'
  filter_upwards [eventually_ge_atTop 3,hw'] with n hn he'
  have hq := FKMLTransition.mirror_holds.mpr (hw n hn).1
  rw [he'] at hq
  obtain ⟨_,hl,hs,ha,hb⟩ := hq
  change k.holds t (FKMLTransition.reflectChart (standardized c ((m, σ), t, c) Q n w))
  cases k <;> simp only [covers,holds,↓reduceIte] at hk ⊢ <;> tauto

end Asymptotics.FKMLUnits.Pair
