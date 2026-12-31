module

public import Asymptotics.Families.FKMLMixedLowerTest
public import Asymptotics.Families.FKMLMixedGainReference
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A fixed-endpoint comparison at the mixed fit

After localization the step stays on the original held slice and
has a uniform quadratic cost. The same observation window works at
critical and fractional fast shapes.

## Deviations
The fit must be slack on the lower shape and its endpoint and
regular coordinates must lie in a bounded root-n window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

def total (q : Chart) (p : ℕ → ℝ) (n : ℕ) (m : ℝ) (x : V) :=
  logTotal q p n (multiChart false q m x)

omit [IsProbabilityMeasure P] in
theorem loss (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (he : q.2.2 = -1)
    (hf : f.slow = true) (hR : 1 ≤ R) :
    ∃ B > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, ∀ x : V, ∀ δ ∈ Ioc (0 : ℝ) 1,
    let p := fun i ↦ s.obs i w
    let z := multiChart false q m x
    |√(n : ℝ)*m| ≤ R → ‖√(n : ℝ) • x‖ ≤ R → RealMax q p f n z → z.2.2 ≠ -1 →
    (∀ i < n, 0 < gap q.2.1 q.2.2 (p i) + m) →
    let u := x + (δ/√(n : ℝ)) • dir
    multiChart false q m u ∈ domain ∧ (∀ i < n, 0 < density (physical q (p i))
      (multiChart false q m u)) ∧ total q p n m x ≤ total q p n m u + B*δ^2 := by
  have hR₀ := one_pos.trans_le hR
  obtain ⟨B,hB,h⟩ := window s hq ht (by linarith) hR
  have hl : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine ⟨B,hB,?_⟩
  filter_upwards [h] with w hw
  filter_upwards [hw,hl.eventually_lt_const (by norm_num : (0 : ℝ)<1/4),eventually_gt_atTop 0]
    with n hw' hs hn m x δ hd p z hm hx hmax hne hg u
  let N := √(n : ℝ)
  let r := δ/N
  have hN : 0 < N := by unfold N; positivity
  have hm₀ : |m| ≤ R/N := by
    rw [le_div_iff₀ hN,mul_comm,← abs_of_pos hN,← abs_mul]; exact hm
  have hx₀ : ‖x‖ ≤ R/N := by
    rw [le_div_iff₀ hN,mul_comm,← Real.norm_of_nonneg hN.le,← norm_smul]; exact hx
  have hr : 0 < r := div_pos hd.1 hN
  have hr' : |r| ≤ R/N := by
    rw [abs_of_pos hr]
    exact div_le_div_of_nonneg_right (hd.2.trans hR) hN.le
  have h₀ : 0 < q.2.1 := by linarith [ht.1]
  have h₁ : 0 < 1+m := by linarith [(abs_lt.mp (hm₀.trans_lt hs)).1]
  have h₂ : 0 < q.2.1 + x 1 := by
    have ha : |x 1| < 1/4 := (PiLp.norm_apply_le x 1).trans_lt (hx₀.trans_lt hs)
    linarith [(abs_lt.mp ha).1,ht.1]
  have hl' (i : ℕ) (hi : i < n) : lower z < physical q (p i) :=
    (multiChart_support false hq.1 h₀ h₁ h₂ _).mpr (hg i hi)
  have ha : -1 < z.2.2 := lt_of_le_of_ne hmax.1.1.2.2.1 (Ne.symm hne)
  have hb : z.2.2 < -(1 / 2) := by
    have h₂' : |x 2| < 1/4 := (PiLp.norm_apply_le x 2).trans_lt (hx₀.trans_lt hs)
    change q.2.2 + x 2 < _
    linarith [(abs_lt.mp h₂').2]
  obtain ⟨hv,hpos⟩ := step hmax.1 hf hl' (show z.2.2 + r ∈ Ico (-1 : ℝ) 0 from
    ⟨by linarith,by linarith [(abs_lt.mp (hr'.trans_lt hs)).2]⟩)
  obtain ⟨W,hW,hg'⟩ := hw' m x hm₀ hx₀ hmax.1.1 hg r hr'
  have hsum := station hmax hf hl' ⟨ha,by linarith⟩ hW hg'
  have heq : B*n*r^2 = B*δ^2 := by
    unfold r
    rw [div_pow,show N^2 = (n : ℝ) from sq_sqrt (by positivity)]
    field_simp
  rw [heq] at hsum
  unfold total u
  rw [chart_slow]
  exact ⟨hv.1,hpos,hsum⟩

omit [IsProbabilityMeasure P] in
theorem penalty (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    {A : ℝ} (hA : 0 < A) :
    ∃ ρ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m b : ℝ, |m| ≤ ρ → |b| ≤ ρ →
      A * n * (m-b)^2 ≤ ∑ i ∈ Finset.range n, charge t r (s.obs i w) m b := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    exact FKMLCritical.charge_dominates s ⟨hr.1,by linarith [hr.2]⟩ hA
  exact charge_dominates s ⟨he,ht.2⟩ hr hA

end Asymptotics.FKMLMixed.Lower
