module

public import Asymptotics.Families.FKMLGlobalBase
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The FKML physical and endpoint coordinates agree locally

A physical observation uses the true left gap unit. Each chart displacement
uses its own endpoint's gap unit. The two likelihoods agree exactly for
positive shapes below one, even outside the fitted support.

## Deviations
The global selection must be consistent. Only its endpoint coordinates
are asserted to have the Poisson limit.
-/

@[expose] public section
noncomputable section
open MeasureTheory Real Filter Topology Set Asymptotics.FKMLFractional Asymptotics.Face
namespace Asymptotics.FKMLGlobal

variable {t r : ℝ} {q z : Chart}

def toChart (t r : ℝ) (q : Chart) : Chart :=
  ((q.1.2/q.2.1-q.1.1, r/t * (q.1.1+q.1.2/q.2.2-(1+t/r))),q.2)

def fromChart (t r : ℝ) (z : Chart) : Chart :=
  let σ := spanUnits t r z/(1/z.2.1+1/z.2.2)
  ((σ/z.2.1-z.1.1,σ),z.2)

theorem measurable_toChart (t r : ℝ) : Measurable (toChart t r) := by
  unfold toChart
  fun_prop

theorem continuousAt_toChart (ht : 0 < t) (hr : 0 < r) :
    ContinuousAt (toChart t r) (trueParam t r) := by
  unfold toChart
  fun_prop (disch := simp [trueParam,ht.ne',hr.ne'])

theorem toChart_true (ht : 0 < t) (_hr : 0 < r) :
    toChart t r (trueParam t r) = truth t r := by
  simp [toChart,trueParam,truth,ht.ne']

theorem fromChart_toChart (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    fromChart t r (toChart t r q) = q := by
  have he : spanUnits t r (toChart t r q) = q.1.2 * (1/q.2.1 + 1/q.2.2) := by
    simp only [spanUnits,toChart]
    field_simp
    ring
  simp only [fromChart,he]
  simp only [toChart,mul_div_cancel_right₀ _ (by positivity :
    1/q.2.1 + 1/q.2.2 ≠ 0),sub_sub_cancel,Prod.mk.eta]

def localSet (t r : ℝ) : Set Chart :=
  {z | z.2.1 ∈ Ioo (0 : ℝ) 1 ∧ z.2.2 ∈ Ioo (0 : ℝ) 1 ∧ 0 < spanUnits t r z}

theorem localSet_mem (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    localSet t r ∈ 𝓝 (truth t r) := by
  have ha : Continuous (fun z : Chart ↦ z.2.1) := by fun_prop
  have hb : Continuous (fun z : Chart ↦ z.2.2) := by fun_prop
  filter_upwards [good_near (by linarith [ht.1] : 0 < t) (by linarith [hr.1] : 0 < r),
    ha.continuousAt (x := truth t r) (gt_mem_nhds ht.2),
    hb.continuousAt (x := truth t r) (gt_mem_nhds hr.2)] with z hz h₁ h₂
  exact ⟨⟨hz.1,h₁⟩,⟨hz.2.1,h₂⟩,hz.2.2⟩

theorem fromChart_mem (hz : z ∈ localSet t r) : fromChart t r z ∈ domain := by
  obtain ⟨⟨ha,ha'⟩,⟨hb,hb'⟩,hL⟩ := hz
  simp only [domain,fromChart,mem_ofPred_eq]
  exact ⟨by positivity,⟨by linarith,ha'.le⟩,⟨by linarith,hb'.le⟩⟩

private theorem physical_fromChart (hz : z ∈ localSet t r) (u : ℝ) :
    physical (fromChart t r z) u + z.1.1 =
      spanUnits t r z * gap z.2.1 z.2.2 u / (1+z.2.1/z.2.2) := by
  have ha := hz.1.1
  have hb := hz.2.1.1
  simp only [physical,fromChart,tail,gap,FKMLWindows.opposite,ha.ne',hb.ne',↓reduceIte]
  field_simp
  ring

theorem density_fromChart (hz : z ∈ localSet t r) (p : ℝ) :
    density (gap t r (inside p)) (fromChart t r z) = densityAt t r p z := by
  have ha := hz.1.1
  have hb := hz.2.1.1
  have hL := hz.2.2
  let d := gap t r (inside p) + z.1.1
  let W := 1+z.2.1/z.2.2
  have hW : 0 < W := by unfold W; positivity
  unfold densityAt
  dsimp only
  split
  · rename_i hd
    have hf : W*d/spanUnits t r z ∈ Ioo 0 W :=
      ⟨div_pos (mul_pos hW hd.1) hL, (div_lt_iff₀ hL).mpr (mul_lt_mul_of_pos_left hd.2 hW)⟩
    obtain ⟨u,hu,he⟩ := solve_gap ha hb hf
    have hx : physical (fromChart t r z) u = gap t r (inside p) := by
      apply add_right_cancel (b := z.1.1)
      rw [physical_fromChart hz, he]
      change spanUnits t r z * (W*d/spanUnits t r z) / W = d
      field_simp
    have hleft := density_on (fromChart_mem hz) hu
    rw [hx] at hleft
    rw [hleft]
    have hu0 := hu.1
    have hu1 := sub_pos.mpr hu.2
    have hc : cdfGap z.2.1 z.2.2 (W*d/spanUnits t r z) = u := by
      rw [← he]
      exact gap_cdf_eq ha _ hu
    simp only [endpointLog, add_zero, FKMLFractionalDensity.logDensity, weight, fromChart]
    rw [hc, exp_sub, exp_neg, exp_log (by positivity), exp_log (by positivity)]
    field_simp
  · rename_i hd
    have hn : ¬ ∃ u ∈ Ioo (0:ℝ) 1, physical (fromChart t r z) u = gap t r (inside p) := by
      rintro ⟨u,hu,he⟩
      have hi := gap_inside ha hb hu
      apply hd
      rw [← he, physical_fromChart hz]
      exact ⟨div_pos (mul_pos hL hi.1) hW,
        (div_lt_iff₀ hW).mpr (mul_lt_mul_of_pos_left hi.2 hL)⟩
    have hn' : ¬ contact (fromChart t r z) (gap t r (inside p)) := by
      rintro (⟨h,_⟩|⟨h,_⟩)
      · exact hz.1.2.ne h
      · exact hz.2.1.2.ne h
    rw [density, dite_eq_right hn, ite_eq_right hn']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem likelihood_fromChart (s : IIDSample P unitLaw) (hz : z ∈ localSet t r)
    (n : ℕ) (w : Ω) :
    extendedTotal (leftGaps s t r) logE n w (fromChart t r z) = likelihood s t r n w z := by
  unfold likelihood extendedTotal
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [logE, AffinityWindow.logL, leftGaps, density_fromChart hz]

theorem isMaxOn_toChart (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hq : toChart t r q ∈ localSet t r) {n : ℕ} {w : Ω}
    (hm : IsMaxOn (extendedTotal (leftGaps s t r) logE n w) domain q) :
    IsMaxOn (likelihood s t r n w) (localSet t r) (toChart t r q) := by
  intro z hz
  change likelihood s t r n w z ≤ likelihood s t r n w (toChart t r q)
  rw [← likelihood_fromChart s hz, ← likelihood_fromChart s hq,
    fromChart_toChart ht hr (show 0 < q.2.1 from hq.1.1) (show 0 < q.2.2 from hq.2.1.1)]
  exact hm (fromChart_mem hz)

variable [IsProbabilityMeasure P]

/-- A consistent global maximizing selection has the local endpoint law. -/
theorem endpoint_of_consistency (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hc : Consistent P Q (trueParam t r))
    (hmax : ∀ᶠ i in highProbability P,
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2) domain (Q i.1 i.2)) :
    EndpointLimit t r P (fun n w ↦ toChart t r (Q n w)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  have hn := localSet_mem ht hr
  apply mle_of_consistency s ht hr hn _ (fun n ↦
    (measurable_toChart t r).comp_aemeasurable (hm n))
  · rw [Consistent,tendstoInMeasure_iff_dist]
    intro ε hε
    simpa only [not_lt,Function.comp_apply] using highProbability_iff.mp
      (Metric.tendsto_nhds.mp hlim ε hε)
  · filter_upwards [hmax,hlim.eventually hn] with i hi hq
    exact isMaxOn_toChart s ht0 hr0 hq hi

end Asymptotics.FKMLGlobal
