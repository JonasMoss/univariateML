module

public import Asymptotics.Families.FKMLProfileAtomless
public import Asymptotics.Families.FKMLHeldWilks
import all Asymptotics.Families.FKMLProfileCoverage
public import Asymptotics.Inference.Pivot
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverting the fractional FKML physical parameter likelihood ratio

A candidate belongs to the confidence set when a fit satisfying its
physical constraint comes within half the cutoff of every unrestricted
log likelihood. This definition uses only the data and the null set.
No simultaneous measurable choice over candidate values is required.

## Deviations
Coverage is pointwise for fractional true shapes, holding one or both
physical coordinates at truth. No connectedness or finite-sample coverage is asserted.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {u : Hold} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
open Asymptotics.Inference

def Hold.atValue (u : Hold) (p : Pair) : Set Chart :=
  match u with
  | .loc => {q | q.1.1 = p.1}
  | .scale => {q | q.1.2 = p.2}
  | .joint => {q | q.1.1 = p.1 ∧ q.1.2 = p.2}

theorem Hold.at_truth (u : Hold) (t : ℝ) : u.atValue (1,t) = u.null t := by
  cases u <;> rfl

def confidenceSet {ν : Measure ℝ} (sample : IIDSample P ν) (u : Hold) (c : ℝ)
    (n : ℕ) (w : Ω) : Set Pair :=
  {p | ∃ q ∈ domain, q ∈ u.atValue p ∧ ∀ y ∈ domain,
    extendedTotal sample logE n w y ≤ extendedTotal sample logE n w q + ↑(c / 2)}

theorem accept_iff (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {T : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q)
    (hf : Held s t r (u.null t) T) (c : ℝ) :
    ∀ᶠ i in highProbability P, (1,t) ∈ confidenceSet (leftGaps s t r) u c i.1 i.2 ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [h,hf,gain_eq_global s ht hr h,
    FKMLHeld.restricted_gain_eq s ht hr (u.mem t r) hf] with i hu hv ha hb
  have he : extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) ≤
      extendedTotal (leftGaps s t r) logE i.1 i.2 (T i.1 i.2) + ↑(c / 2) ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
    rw [ha,hb,chart_sum s ht0 hr0 (htq.symm ▸ hmem) (by rw [htq]),
      ← EReal.coe_add,← EReal.coe_add,← EReal.coe_add,EReal.coe_le_coe_iff]
    unfold statistic
    constructor <;> intro hle <;> linarith only [hle]
  rw [← he]
  simp only [confidenceSet,Hold.at_truth,mem_ofPred_eq]
  constructor
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu.1).trans (add_le_add_left (hv.2 (show q ∈ domain ∩
      u.null t from ⟨hq,hc⟩)) _)
  · intro hle
    exact ⟨_,hv.1.1,hv.1.2,fun _ hy ↦ (hu.2 hy).trans hle⟩

def cutoff (u : Hold) (p : ℝ) :=
  quantile ⟨chiSquareLaw (u.df),inferInstance⟩ p

theorem coverage (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (u : Hold) {p : ℝ} (hp : 0 < p) (hp1 : p < 1) :
    Tendsto (fun n ↦ P.real {w | (1,t) ∈
      confidenceSet (leftGaps s t r) u (cutoff u p) n w}) atTop (𝓝 p) := by
  obtain ⟨m,f,hmax,hl⟩ := exists_profile s ht hr u
  have hh : ∀ᶠ i in highProbability P,
      m.estimate i.1 i.2 ∈ domain ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2) domain (m.estimate i.1 i.2) ∧
      f.estimate i.1 i.2 ∈ domain ∩ u.null t ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2)
        (domain ∩ u.null t) (f.estimate i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hmax] with w hw using hw n hn
  have hu : Maximizes (leftGaps s t r) m.estimate :=
    hh.mono fun _ h ↦ ⟨h.1,h.2.1⟩
  have hv : Held s t r (u.null t) f.estimate := hh.mono fun _ h ↦ h.2.2
  let c := cutoff u p
  refine transfer (B := fun n ↦ {w | statistic s t r m.estimate f.estimate n w ≤ c})
    (accept_iff s ht hr hu hv c) ?_
  let k : ℕ := u.df
  have hk : 0 < k := by unfold k; cases u <;> decide
  let L : ProbabilityMeasure ℝ := ⟨chiSquareLaw k,inferInstance⟩
  have hc : (chiSquareLaw k).real (Iic c) = p := by
    have he := cdf_quantile L hp hp1 (continuous_cdf_of_atomless L (chi_atomless hk))
    rw [cdf_eq_real] at he
    exact he
  have hu' : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ c) atTop (fun _ ↦ c) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have ha := moving_upper hl hu' (fun _ ↦ aemeasurable_const) (chi_atomless hk c)
  exact hc ▸ ha

/-- Coverage at truth is an event in the completion of the sample law. -/
theorem coverage_event (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (u : Hold) (c : ℝ) {n : ℕ} (hn : 3 ≤ n) :
    NullMeasurableSet {w | (1,t) ∈ confidenceSet (leftGaps s t r) u c n w} P := by
  obtain ⟨m,f,hmax,_⟩ := exists_profile s ht hr u
  have ha := total_measurable (leftGaps s t r) n (m.measurable_estimate n)
    (hmax.mono fun _ h ↦ (h n hn).1)
  have hb := total_measurable (leftGaps s t r) n (f.measurable_estimate n)
    (hmax.mono fun _ h ↦ (h n hn).2.2.1.1)
  refine (nullMeasurableSet_le ha (hb.add_const (↑(c / 2) : EReal))).congr ?_
  filter_upwards [hmax] with w hw
  obtain ⟨hu,hm,hv,hf⟩ := hw n hn
  simp only [confidenceSet,Hold.at_truth,mem_ofPred_eq]
  constructor
  · intro h
    exact ⟨_,hv.1,hv.2,fun _ hy ↦ (hm hy).trans h⟩
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu).trans (add_le_add_left (hf (show q ∈ domain ∩
      u.null t from ⟨hq,hc⟩)) _)

end Asymptotics.FKMLHeld
