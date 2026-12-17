module

public import Asymptotics.Families.NIGSideRecovery
public import Asymptotics.Families.NIGSideMass
public import Asymptotics.Families.NIGSideFit
public import Asymptotics.Families.NIGSideEnvelope
import all UnivariateML.Family.NIGCollapse
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-!
# Global localization at skew-Cauchy truth

Finite NIG competitors a fixed distance away lose a positive amount
per observation. Continuity extends the exclusion to the closed cone,
including both skew sides and the Cauchy apex at positive scale.

## Deviations

The localization is simultaneous over all parameters within one
log-likelihood unit of the truth. Observations have a heavy right tail.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse
open UnivariateML.NIGExponent UnivariateML.NIGBessel

namespace Asymptotics.NIGSide
open NIGDistinctEscape hiding V law_eq
open NIGBoundaryConfinement Face

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem bad_trace_separated (hp : p ∈ domain) {δ : ℝ} (hd : 0 < δ) {z : TraceSpace}
    (hz : z ∈ closure (traceEmbed '' {q ∈ feasible | δ ≤ dist q (point p 0)})) :
    ∃ r : ℚ, z.2 r ≠ (observationDensity (point p 0) r : EReal) := by
  by_contra! he
  obtain ⟨v, hv, hl⟩ := mem_closure_iff_seq_limit.mp hz
  choose u hu hu' using hv
  have htrace : Tendsto (traceEmbed ∘ u) atTop (𝓝 z) := by
    simpa only [Function.comp_def, hu'] using hl
  have hr (r : ℚ) : Tendsto (fun n ↦ observationDensity (u n) r) atTop
      (𝓝 (observationDensity (point p 0) r)) := by
    apply EReal.tendsto_coe.mp
    rw [← he r]
    exact ((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp htrace
  obtain ⟨φ, _, hlim⟩ := rational_recovery hp (fun n ↦ (hu n).1) hr
  obtain ⟨n, hn⟩ := (hlim.eventually (Metric.ball_mem_nhds _ hd)).exists
  exact (hu (φ n)).2.not_gt hn

def cone : Set Param := {q | 0 < q.2.2.1 ∧ |q.2.1| ≤ q.1}

theorem positive {q : Param} (hq : q ∈ cone) (x : ℝ) : 0 < observationDensity q x := by
  have ha := (abs_nonneg _).trans hq.2
  have hd := hq.1
  have hQ := qpos hd (x - q.2.2.2)
  have hb := zero_lt_one.trans_le (scaled_small_bounds (mul_nonneg ha hQ.le)).1
  unfold observationDensity density prefactor
  positivity

theorem log_continuousOn :
    ContinuousOn (fun z : ℝ × Param ↦ nigLog z.1 z.2) (univ ×ˢ cone) := by
  unfold nigLog
  refine ContinuousOn.log ?_ (fun z hz ↦ (positive hz.2 _).ne')
  intro z hz
  exact bounded_shape_face ((abs_nonneg _).trans hz.2.2) hz.2.1
    continuous_snd.fst.continuousWithinAt continuous_snd.snd.fst.continuousWithinAt
    continuous_snd.snd.snd.fst.continuousWithinAt
    (continuous_fst.sub continuous_snd.snd.snd.snd).continuousWithinAt
    (eventually_mem_nhdsWithin.mono fun z hz ↦ (abs_nonneg _).trans hz.2.2)

omit [IsProbabilityMeasure P] in
theorem sample_continuousOn (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :
    ContinuousOn (sampleLogLikelihood s nigLog n ω) cone := by
  unfold sampleLogLikelihood
  exact continuousOn_finsetSum _ fun i _ ↦ log_continuousOn.comp
    (continuous_const.prodMk continuous_id).continuousOn (fun _ h ↦ ⟨trivial,h⟩)

private theorem localize_finite (hp : p ∈ domain)
    (hb : ∃ K, ∀ x, observationDensity (point p 0) x ≤ K)
    (hli : Integrable (fun x ↦ log (observationDensity (point p 0) x)) (law p))
    (s : IIDSample P (law p)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ q ∈ feasible,
      sampleLogLikelihood s nigLog i.1 i.2 (point p 0) ≤
        sampleLogLikelihood s nigLog i.1 i.2 q + 2 →
      dist q (point p 0) < δ := by
  have hm := (probability hp).measure_univ
  revert s
  rw [law_eq hp, observationLaw, withDensity_apply _ MeasurableSet.univ,
    Measure.restrict_univ] at hm
  rw [law_eq hp, observationLaw] at hli ⊢
  intro s
  let S := closure (traceEmbed '' {q ∈ feasible | δ ≤ dist q (point p 0)})
  have hS : IsCompact S := isClosed_closure.isCompact
  obtain ⟨K,hK⟩ := hb
  obtain ⟨b, hb, G, hG, hE⟩ := compact_boundary_exclusion (density_continuous hp)
    (density_pos hp) hm hK hli s hS (fun _ hz ↦ bad_trace_separated hp hd hz)
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * 2) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).mul_const (2 : ℝ)
  filter_upwards [hg, highProbability_atTop P (hi.eventually (gt_mem_nhds hb))]
    with i hiG hi q hq hf
  by_contra! hbad
  have hgap := hE i.1 i.2 hiG _ ⟨q,hq,rfl,subset_closure ⟨q,⟨hq,hbad⟩,rfl⟩⟩
  apply not_le_of_gt hgap
  unfold meanGap empiricalMean
  simp only [boundaryLog, smul_eq_mul, ← mul_sub]
  exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf)
    (inv_nonneg.mpr (Nat.cast_nonneg _))).trans hi.le

theorem localize (hp : p ∈ domain)
    (s : IIDSample P (law p)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ q : Param, 0 < q.2.2.1 → |q.2.1| ≤ q.1 →
      sampleLogLikelihood s nigLog i.1 i.2 (point p 0) ≤
        sampleLogLikelihood s nigLog i.1 i.2 q + 1 →
      dist q (point p 0) < δ := by
  filter_upwards [localize_finite hp (d_bound hp) (d_log_integrable hp) s (half_pos hd)]
    with i hi q h₁ h₂ hf
  let v : ℝ → Param := fun t ↦ (q.1 + t,q.2)
  have hv : Tendsto v (𝓝[>] 0) (𝓝 q) := by
    have h : Continuous v := by unfold v; fun_prop
    simpa [v] using h.continuousWithinAt (s := Ioi (0 : ℝ)) (x := 0) |>.tendsto
  have hm : ∀ᶠ t in 𝓝[>] 0, v t ∈ feasible := by
    filter_upwards [self_mem_nhdsWithin] with t ht
    exact ⟨h₁, h₂.trans_lt (lt_add_of_pos_right _ ht)⟩
  have hv' : Tendsto v (𝓝[>] 0) (𝓝[cone] q) :=
    tendsto_nhdsWithin_iff.mpr ⟨hv,hm.mono (fun _ h ↦ ⟨h.1,h.2.le⟩)⟩
  have hl := ((sample_continuousOn s i.1 i.2 q ⟨h₁,h₂⟩).tendsto.comp hv').add_const 2
  refine lt_of_le_of_lt (le_of_tendsto (hv.dist tendsto_const_nhds) ?_) (half_lt_self hd)
  have hs : sampleLogLikelihood s nigLog i.1 i.2 (point p 0) <
      sampleLogLikelihood s nigLog i.1 i.2 q + 2 := by linarith
  filter_upwards [hm, hl.eventually (lt_mem_nhds hs)] with t ht h
  exact (hi (v t) ht h.le).le

end Asymptotics.NIGSide
