module

public import Asymptotics.Families.FKMLCoefficientRecovery
public import Asymptotics.Families.FKMLPhysicalLaws
public import Asymptotics.Families.FKMLTransitionFastControl
public import Asymptotics.Families.FKMLDoubleTrial
public import Asymptotics.Families.FKMLDoubleTight
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint endpoint and physical coefficient limits for CC and CF

Issue #142. The first two entries retain the canonical outward endpoint
displacements, critical first. The remaining four entries are the errors
of the original location, scale, left shape and right shape in that order.

## Deviations
The coefficient block here uses root n. Its degenerate coordinates do
not discard the faster displacements in the first two entries.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLMixed (Free MultiFit multiRegion_self)
open Asymptotics.FKMLJoint (V)
namespace Asymptotics.FKMLUnits

local notation "c" => (1/2 : ℝ)

def canonicalFit (mirror : Bool) (p q : Chart) :=
  if mirror then FKMLTransition.reflectChart (standard c p q) else standard c p q

def physicalError (mirror : Bool) (p z : Chart) :=
  lengths (c/p.1.2)⁻¹ (if mirror then unreflect z else z)

theorem physical_error_eq {p : Chart} (hp : p ∈ domain) (mirror : Bool) (q : Chart) (w : ℝ) :
    physicalError mirror p (coefficients w (canonicalFit mirror p p) (canonicalFit mirror p q)) =
      coefficients w p q := by
  have hk := div_pos (show 0 < c by norm_num) hp.1
  cases mirror
  · exact errors_units p hk ((w,w),w,w) q
  exact errors_reflected p hk ((w,w),w,w) q

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure Ω'} [IsProbabilityMeasure μ]
    (s : IIDSample P unitLaw) {p : Chart} {Q : ℕ → Ω → Chart}
    {Y : Ω' → Chart} {d : Bool} {f : Free} {m σ t : ℝ}

theorem physical_consistent {hp : p ∈ domain} (h : MultiFit s hp d f Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ Q n w) atTop (𝓝 p) := by
  filter_upwards [Strong.consistent hp (FKMLRegular.observed s hp),h] with w hw hf
  apply hw _ (fun _ ↦ 0) tendsto_const_nhds
  filter_upwards [hf] with n hn
  exact ⟨hn.1.1,by simpa using isMaxOn_iff.mp hn.2 p ⟨hp,multiRegion_self d f p⟩⟩

def joint (mirror : Bool) (p : Chart) (t : ℝ) (R : ℕ → ℝ × ℝ) (n : ℕ) (q : Chart) :=
  ((coordinates c t (R n) (√(n:ℝ)) (canonicalFit mirror p q)).1,coefficients (√(n:ℝ)) p q)

def jointReport (mirror : Bool) (p : Chart) (t : ℝ) (z : Chart) :=
  (z.1,physicalError mirror p (recover c t z (0,c/c,c/t)))

theorem joint_limit {hp : p ∈ domain} (mirror : Bool) (ht : 0 < t)
    (he : canonicalFit mirror p p = trueParam c t)
    {R : ℕ → ℝ × ℝ} (hr : ∀ᶠ n in atTop, (R n).1 ≠ 0 ∧ (R n).2 ≠ 0)
    (hz : Tendsto (fun n : ℕ ↦ (√(n:ℝ)/(R n).1,√(n:ℝ)/(R n).2)) atTop (𝓝 0))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp d f Q)
    (hl : TendstoInDistribution (fun n w ↦ coordinates c t (R n) (√(n:ℝ))
        (canonicalFit mirror p (Q n w))) atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ joint mirror p t R n (Q n w)) atTop
      (jointReport mirror p t ∘ Y) (fun _ ↦ P) μ := by
  have hx : Continuous (canonicalFit mirror p) := by
    cases mirror
    · exact continuous_units _ _
    exact FKMLTransition.continuous_reflectChart.comp (continuous_units _ _)
  have hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ canonicalFit mirror p (Q n w)) atTop (𝓝 (trueParam c t)) := by
    rw [← he]
    exact (physical_consistent s h).mono fun _ hw ↦ (hx.tendsto _).comp hw
  have H := recover_limit (Q := fun n w ↦ canonicalFit mirror p (Q n w))
    (by norm_num : 0 < c) ht (fun n ↦ hx.measurable.comp_aemeasurable (hm n)) hc hr hz hl
  have hg : Continuous (fun z : (ℝ × ℝ) × Chart ↦ (z.1,physicalError mirror p z.2)) := by
    cases mirror <;>
      simp only [physicalError, lengths, unreflect, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine (H.continuous_comp hg).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,joint,← he,physical_error_eq hp]

def doubleRates (n : ℕ) := (criticalRate n,criticalRate n)
def transitionRates (t : ℝ) (n : ℕ) := (criticalRate n,(n:ℝ)^t)

theorem root_critical : Tendsto (fun n : ℕ ↦ √(n:ℝ)/criticalRate n) atTop (𝓝 0) := by
  apply FKMLDouble.rates_zero.snd_nhds.congr'
  filter_upwards [eventually_gt_atTop 1] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hs := sqrt_pos.mpr (show 0 < (n:ℝ) by linarith)
  simp only [FKMLDouble.rates,criticalRate,sqrt_mul (Nat.cast_nonneg _)]
  field_simp

def doubleData (z : (V × V) × ℝ) : Chart := ((z.1.1 0,z.1.1 1),z.1.2 0,z.1.2 1)
def transitionData (z : (ℝ × ℝ) × V) : Chart := (z.1,z.2 0,z.2 1)

theorem double_joint {hp : ((m, σ), c, c) ∈ domain} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : MultiFit s hp false f Q) :
    TendstoInDistribution (fun n w ↦ joint false ((m, σ), c, c) c doubleRates n (Q n w)) atTop
      (jointReport false ((m, σ), c, c) c ∘ doubleData ∘ FKMLDouble.report f)
      (fun _ ↦ P) FKMLDouble.law := by
  refine joint_limit s false (by norm_num : 0 < c) (standard_self c hp) ?_
    (root_critical.prodMk_nhds root_critical) hm h ?_
  · filter_upwards [eventually_gt_atTop 1] with n hn
    exact ⟨(FKMLDouble.rate_pos hn).ne',(FKMLDouble.rate_pos hn).ne'⟩
  exact (double_limit s hm h).continuous_comp
    (show Continuous doubleData by unfold doubleData; fun_prop)

theorem transition_rates_pos (t : ℝ) :
    ∀ᶠ n in atTop, (transitionRates t n).1 ≠ 0 ∧ (transitionRates t n).2 ≠ 0 := by
  filter_upwards [eventually_gt_atTop 1] with n hn
  exact ⟨(FKMLDouble.rate_pos hn).ne',(rpow_pos_of_pos
    (Nat.cast_pos.mpr (by omega : 0 < n) : 0 < (n:ℝ)) t).ne'⟩

open FKMLTransition (experiment project shapes bothReport root_ratio)

theorem transition_joint {hp : ((m, σ), c, t) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true f Q) :
    TendstoInDistribution (fun n w ↦ joint false ((m, σ), c, t) t (transitionRates t) n (Q n w))
      atTop (jointReport false ((m, σ), c, t) t ∘ transitionData ∘
        fun z ↦ (project ht (shapes t f) (bothReport t z)).1) (fun _ ↦ P) (experiment t) := by
  refine joint_limit s false (show 0 < t by linarith [ht.1]) (standard_self c hp)
    (transition_rates_pos t) (root_critical.prodMk_nhds (root_ratio ht)) hm h ?_
  exact (transition_limit s ht hf hm h).continuous_comp
    (show Continuous transitionData by unfold transitionData; fun_prop)

theorem transition_right_joint {hp : ((m, σ), t, c) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    TendstoInDistribution (fun n w ↦ joint true ((m, σ), t, c) t (transitionRates t) n (Q n w))
      atTop (jointReport true ((m, σ), t, c) t ∘ transitionData ∘
        fun z ↦ (project ht (shapes t f) (bothReport t z)).1) (fun _ ↦ P) (experiment t) := by
  have he : canonicalFit true ((m, σ), t, c) ((m, σ), t, c) = trueParam c t := by
    norm_num [canonicalFit,standard_self c hp,FKMLTransition.reflectChart,trueParam]
  refine joint_limit s true (show 0 < t by linarith [ht.1]) he
    (transition_rates_pos t) (root_critical.prodMk_nhds (root_ratio ht)) hm h ?_
  exact (transition_right_limit s ht hf hm h).continuous_comp
    (show Continuous transitionData by unfold transitionData; fun_prop)

end Asymptotics.FKMLUnits
