module

public import Asymptotics.Families.FKMLProfileAtomless
public import Asymptotics.Families.FKMLProfileWilks
public import Asymptotics.Inference.Pivot
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverting the fractional FKML shape likelihood ratio

A candidate belongs to the confidence set when a fit satisfying its
shape constraint comes within half the cutoff of every unrestricted
log likelihood. This definition uses only the data and the null set.
No simultaneous measurable choice over candidate values is required.

## Deviations
Coverage is pointwise for fractional true shapes, with free location
and scale. No connectedness or finite-sample coverage is asserted.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : Pair} {C : Set Pair} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
open Asymptotics.Inference

def confidenceSet {ν : Measure ℝ} (sample : IIDSample P ν) (d : Pair) (c : ℝ)
    (n : ℕ) (w : Ω) : Set Pair :=
  {p | ∃ q ∈ domain, q.2 ∈ shapeLine p.1 p.2 d ∧ ∀ y ∈ domain,
    extendedTotal sample logE n w y ≤ extendedTotal sample logE n w q + ↑(c / 2)}

theorem accept_iff (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {T : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q)
    (hf : Restricted s t r (shapeLine t r d) T) (c : ℝ) :
    ∀ᶠ i in highProbability P, (t,r) ∈ confidenceSet (leftGaps s t r) d c i.1 i.2 ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [h,hf,gain_eq_global s ht hr h,
    restricted_gain_eq s ht hr (line_mem t r d) hf] with i hu hv ha hb
  have he : extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) ≤
      extendedTotal (leftGaps s t r) logE i.1 i.2 (T i.1 i.2) + ↑(c / 2) ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
    rw [ha,hb,chart_sum s ht0 hr0 (htq.symm ▸ hmem) (by rw [htq]),
      ← EReal.coe_add,← EReal.coe_add,← EReal.coe_add,EReal.coe_le_coe_iff]
    unfold statistic
    constructor <;> intro hle <;> linarith only [hle]
  rw [← he]
  constructor
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu.1).trans (add_le_add_left (hv.2 (show q ∈ domain ∩
      {z | z.2 ∈ shapeLine t r d} from ⟨hq,hc⟩)) _)
  · intro hle
    exact ⟨_,hv.1.1,hv.1.2,fun _ hy ↦ (hu.2 hy).trans hle⟩

private theorem transfer {A B : ℕ → Set Ω} {p : ℝ}
    (he : ∀ᶠ i in highProbability P, i.2 ∈ A i.1 ↔ i.2 ∈ B i.1)
    (hb : Tendsto (fun n ↦ P.real (B n)) atTop (𝓝 p)) :
    Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 p) := by
  let D (n : ℕ) := {w | ¬ (w ∈ A n ↔ w ∈ B n)}
  have hd : Tendsto (fun n ↦ P.real (D n)) atTop (𝓝 0) := by
    simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp he)
  have h₁ := hb.sub hd
  have h₂ := hb.add hd
  rw [sub_zero] at h₁
  rw [add_zero] at h₂
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le h₁ h₂ ?_ ?_
  · intro n
    rw [sub_le_iff_le_add]
    have hsub : B n ⊆ A n ∪ D n := by
      intro x hx
      exact or_iff_not_imp_left.mpr fun h e ↦ h (e.mpr hx)
    exact (measureReal_mono hsub).trans (measureReal_union_le _ _)
  · intro n
    have hsub : A n ⊆ B n ∪ D n := by
      intro x hx
      exact or_iff_not_imp_left.mpr fun h e ↦ h (e.mp hx)
    exact (measureReal_mono hsub).trans (measureReal_union_le _ _)

def cutoff (d : Pair) (p : ℝ) :=
  quantile ⟨chiSquareLaw (if d = 0 then 2 else 1),inferInstance⟩ p

theorem coverage (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (d : Pair) {p : ℝ} (hp : 0 < p) (hp1 : p < 1) :
    Tendsto (fun n ↦ P.real {w | (t,r) ∈
      confidenceSet (leftGaps s t r) d (cutoff d p) n w}) atTop (𝓝 p) := by
  obtain ⟨m,f,hmax,hl⟩ := exists_profile s ht hr d
  have hh : ∀ᶠ i in highProbability P,
      m.estimate i.1 i.2 ∈ domain ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2) domain (m.estimate i.1 i.2) ∧
      f.estimate i.1 i.2 ∈ domain ∩ {q | q.2 ∈ shapeLine t r d} ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2)
        (domain ∩ {q | q.2 ∈ shapeLine t r d}) (f.estimate i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hmax] with w hw using hw n hn
  have hu : Maximizes (leftGaps s t r) m.estimate :=
    hh.mono fun _ h ↦ ⟨h.1,h.2.1⟩
  have hv : Restricted s t r (shapeLine t r d) f.estimate := hh.mono fun _ h ↦ h.2.2
  let c := cutoff d p
  refine transfer (B := fun n ↦ {w | statistic s t r m.estimate f.estimate n w ≤ c})
    (accept_iff s ht hr hu hv c) ?_
  let k : ℕ := if d = 0 then 2 else 1
  have hk : 0 < k := by unfold k; split <;> decide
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

omit [IsProbabilityMeasure P] in
private theorem total_measurable {ν : Measure ℝ} (s : IIDSample P ν)
    (n : ℕ) {q : Ω → Chart} (hm : Measurable q) (hq : ∀ᵐ w ∂P, q w ∈ domain) :
    AEMeasurable (fun w ↦ extendedTotal s logE n w (q w)) P := by
  classical
  have hd : MeasurableSet domain := by
    change MeasurableSet ({x : Chart | 0 < x.1.2} ∩
      ((fun x : Chart ↦ x.2.1) ⁻¹' Icc (-1) 1 ∩ (fun x : Chart ↦ x.2.2) ⁻¹' Icc (-1) 1))
    exact (measurableSet_lt measurable_const measurable_fst.snd).inter
      ((measurableSet_Icc.preimage measurable_snd.fst).inter
        (measurableSet_Icc.preimage measurable_snd.snd))
  obtain ⟨q₀,h₀⟩ := domain_nonempty
  let f := (q ⁻¹' domain).piecewise q (fun _ ↦ q₀)
  have hf : Measurable f := hm.piecewise (hm hd) measurable_const
  have hi (w) : f w ∈ domain := by
    by_cases hw : q w ∈ domain
    · simp [f,hw]
    · simpa [f,hw] using h₀
  have hg : Measurable (fun z : ℝ × domain ↦ density z.1 z.2) :=
    (upperSemicontinuousOn_univ_iff.mp (density_usc.comp
      (g := fun z : ℝ × domain ↦ (z.1,z.2.val)) (by fun_prop)
      (fun z _ ↦ ⟨mem_univ _,z.2.property⟩))).measurable
  unfold extendedTotal
  refine Finset.aemeasurable_fun_sum _ fun j _ ↦ ?_
  have ha := hg.comp_aemeasurable ((s.law j).aemeasurable.prodMk
    (hf.subtype_mk (h := hi)).aemeasurable)
  refine (ENNReal.measurable_log.comp_aemeasurable ha.ennreal_ofReal).congr ?_
  filter_upwards [hq] with w hw
  simp [f,hw,logE_eq hw]

/-- Coverage at truth is an event in the completion of the sample law. -/
theorem coverage_event (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (d : Pair) (c : ℝ) {n : ℕ} (hn : 3 ≤ n) :
    NullMeasurableSet {w | (t,r) ∈ confidenceSet (leftGaps s t r) d c n w} P := by
  obtain ⟨m,f,hmax,_⟩ := exists_profile s ht hr d
  have ha := total_measurable (leftGaps s t r) n (m.measurable_estimate n)
    (hmax.mono fun _ h ↦ (h n hn).1)
  have hb := total_measurable (leftGaps s t r) n (f.measurable_estimate n)
    (hmax.mono fun _ h ↦ (h n hn).2.2.1.1)
  refine (nullMeasurableSet_le ha (hb.add_const (↑(c / 2) : EReal))).congr ?_
  filter_upwards [hmax] with w hw
  obtain ⟨hu,hm,hv,hf⟩ := hw n hn
  constructor
  · intro h
    exact ⟨_,hv.1,hv.2,fun _ hy ↦ (hm hy).trans h⟩
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu).trans (add_le_add_left (hf (show q ∈ domain ∩
      {z | z.2 ∈ shapeLine t r d} from ⟨hq,hc⟩)) _)

end Asymptotics.FKMLProfile
