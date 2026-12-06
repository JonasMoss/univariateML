module

public import Asymptotics.Inference.PoissonTail
public import Asymptotics.Inference.PoissonWindowContinuity
import Mathlib.Topology.Sequences

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

private theorem cutoff_crossing_bounds {α : ℝ} (hα : 1 < α)
    {M : ℕ} {v t d : ℝ} (hM : |v| ≤ (M:ℝ)) :
    let E := {ω | d ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|}
    (poissonLaw α).real (poissonCutCrossing α M v (t+d)) ≤
      (poissonLaw α).real (poissonThresholdCrossing α v t) + (poissonLaw α).real E ∧
    (poissonLaw α).real (poissonThresholdCrossing α v (t+d)) ≤
      (poissonLaw α).real (poissonCutCrossing α M v t) + (poissonLaw α).real E := by
  let := poissonLaw_probability α
  let E := {ω | d ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|}
  have he : ∀ᵐ ω ∂poissonLaw α,
      (¬ poissonFeasible α ω v) ↔
        ∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0 := by
    filter_upwards [poisson_location_support (show 0 < α by linarith)] with ω hw
    unfold poissonFeasible
    push Not
    constructor
    · rintro ⟨j,i,hi,hv⟩
      have hj : j < M := by
        by_contra! hh
        have hc : (M:ℝ) ≤ j := Nat.cast_le.mpr hh
        linarith [(hw j i).1,neg_abs_le v]
      exact ⟨j,hj,i,hi,hv⟩
    · rintro ⟨j,hj,i,hi,hv⟩
      exact ⟨j,i,hi,hv⟩
  have h1 : poissonCutCrossing α M v (t+d) ≤ᵐ[poissonLaw α]
      poissonThresholdCrossing α v t ∪ E := by
    filter_upwards [he] with ω hw
    intro h
    by_cases herr : ω ∈ E
    · exact Or.inr herr
    left
    have hb : |poissonScoreLimit α ω v-poissonScore α ω M v| < d := lt_of_not_ge herr
    change (¬ poissonFeasible α ω v ∨ t < poissonScoreLimit α ω v)
    change ((∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0) ∨
      t+d < poissonScore α ω M v) at h
    rcases h with h | h
    · exact Or.inl (hw.mpr h)
    · exact Or.inr (by linarith [(abs_lt.mp hb).1])
  have h2 : poissonThresholdCrossing α v (t+d) ≤ᵐ[poissonLaw α]
      poissonCutCrossing α M v t ∪ E := by
    filter_upwards [he] with ω hw
    intro h
    by_cases herr : ω ∈ E
    · exact Or.inr herr
    left
    have hb : |poissonScoreLimit α ω v-poissonScore α ω M v| < d := lt_of_not_ge herr
    change ((∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0) ∨
      t < poissonScore α ω M v)
    change (¬ poissonFeasible α ω v ∨ t+d < poissonScoreLimit α ω v) at h
    rcases h with h | h
    · exact Or.inl (hw.mp h)
    · exact Or.inr (by linarith [(abs_lt.mp hb).2])
  exact ⟨(ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae h1)).trans
      (measureReal_union_le _ _),
    (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae h2)).trans
      (measureReal_union_le _ _)⟩

/-- Full Poisson crossing probabilities depend continuously on shape.
Use the shape-uniform tail estimate, fixed-window continuity, and the
atomless feasible score to remove the two threshold perturbations. -/
theorem poissonCrossing_shape_continuous (v : ℝ) :
    Continuous (fun a : FractionalShape ↦
      (poissonLaw (a:ℝ)).real (poissonThresholdCrossing (a:ℝ) v 0)) := by
  apply continuous_iff_continuousAt.mpr
  intro a
  let F (u : FractionalShape) (t : ℝ) :=
    (poissonLaw (u:ℝ)).real (poissonThresholdCrossing (u:ℝ) v t)
  let K (u : FractionalShape) (M : ℕ) (t : ℝ) :=
    (poissonLaw (u:ℝ)).real (poissonCutCrossing (u:ℝ) M v t)
  have h1 := a.property.1
  have h2 := a.property.2
  have ht : ContinuousAt (F a) 0 := by
    rw [ContinuousAt,tendsto_nhds_iff_seq_tendsto]
    intro s hs
    exact poissonThresholdCrossing_zero_continuous h1 h2 v hs
  rw [ContinuousAt,Metric.tendsto_nhds]
  intro ε hε
  obtain ⟨d,hd,hctrl⟩ := Metric.continuousAt_iff.mp ht (ε/4) (by positivity)
  let e := d/4
  have he : 0 < e := by dsimp [e]; positivity
  have hp : dist (F a (2*e)) (F a 0) < ε/4 :=
    hctrl (by rw [Real.dist_eq,sub_zero,abs_of_pos (by positivity : 0 < 2*e)]; dsimp [e]; linarith)
  have hm : dist (F a (-2*e)) (F a 0) < ε/4 :=
    hctrl (by rw [Real.dist_eq,sub_zero,abs_of_nonpos (by linarith : -2*e ≤ 0)]; dsimp [e]; linarith)
  rw [Real.dist_eq,abs_lt] at hp hm
  let b := ((a:ℝ)+2)/2
  have hab : (a:ℝ) < b := by dsimp [b]; linarith
  have hb : b < 2 := by dsimp [b]; linarith
  have hpow : Tendsto (fun n : ℕ ↦ (a:ℝ)*(n:ℝ)^((a:ℝ)-1)) atTop atTop :=
    ((tendsto_rpow_atTop (sub_pos.mpr h1)).comp tendsto_natCast_atTop_atTop).const_mul_atTop
      (by linarith)
  obtain ⟨M₀,hM₀⟩ := eventually_atTop.mp (hpow.eventually (eventually_gt_atTop e))
  obtain ⟨M,hM,hMv,herr⟩ := poissonScore_uniform_cutoff hb v he
    (show 0 < ε/8 by positivity) M₀
  have hMt := hM₀ M hM
  have hc₁ := poissonCutCrossing_shape_continuous M v e a (by linarith)
  have hc₂ := poissonCutCrossing_shape_continuous M v (-e) a (by linarith)
  have hnear : ∀ᶠ u : FractionalShape in 𝓝 a, (u:ℝ) ≤ b :=
    (continuous_subtype_val.continuousAt.eventually (Iio_mem_nhds hab)).mono fun _ h ↦ h.le
  have hEa := herr h1 hab.le
  have ha₁ := (cutoff_crossing_bounds h1 (t := -2*e) (d := e) hMv).1
  have ha₂ := (cutoff_crossing_bounds h1 (t := e) (d := e) hMv).2
  have hKa : K a M (-e) ≤ F a (-2*e) + ε/8 := by
    change K a M (-2*e+e) ≤ F a (-2*e) + _ at ha₁
    rw [show -2*e+e = -e by ring] at ha₁
    linarith
  have hKa' : F a (2*e) ≤ K a M e + ε/8 := by
    change F a (e+e) ≤ K a M e + _ at ha₂
    rw [show e+e = 2*e by ring] at ha₂
    linarith
  filter_upwards [hnear,(Metric.tendsto_nhds.mp hc₁.tendsto) (ε/4) (by positivity),
    (Metric.tendsto_nhds.mp hc₂.tendsto) (ε/4) (by positivity)] with u hu hcu hcu'
  have hEu := herr u.property.1 hu
  have hu₁ := (cutoff_crossing_bounds u.property.1 (t := 0) (d := e) hMv).1
  have hu₂ := (cutoff_crossing_bounds u.property.1 (t := -e) (d := e) hMv).2
  have hKu : K u M e ≤ F u 0 + ε/8 := by
    change K u M (0+e) ≤ F u 0 + _ at hu₁
    rw [zero_add] at hu₁
    linarith
  have hKu' : F u 0 ≤ K u M (-e) + ε/8 := by
    change F u (-e+e) ≤ K u M (-e) + _ at hu₂
    rw [neg_add_cancel] at hu₂
    linarith
  change dist (K u M e) (K a M e) < ε/4 at hcu
  change dist (K u M (-e)) (K a M (-e)) < ε/4 at hcu'
  rw [Real.dist_eq,abs_lt] at hcu hcu'
  change dist (F u 0) (F a 0) < ε
  rw [Real.dist_eq,abs_lt]
  constructor <;> linarith [hp.1,hp.2,hm.1,hm.2,hcu.1,hcu.2,hcu'.1,hcu'.2]

private theorem root_tail_eq (a : FractionalShape) (v : ℝ) :
    (poissonRootLaw (a:ℝ) : Measure ℝ).real (Ioi v) =
      (poissonLaw (a:ℝ)).real (poissonThresholdCrossing (a:ℝ) v 0) := by
  change ((poissonLaw (a:ℝ)).map (poissonRoot (a:ℝ))).real (Ioi v) = _
  rw [Measure.real,Measure.map_apply (measurable_poissonRoot _) measurableSet_Ioi]
  congr 1
  apply measure_congr
  filter_upwards [poisson_path_limit a.property.1 a.property.2] with ω hw
  exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1

/-- Weak continuity of the Poisson-root law on the entire fractional
regime, not merely of a selected critical value. -/
theorem poissonRootLaw_continuous :
    Continuous (fun a : FractionalShape ↦ poissonRootLaw (a:ℝ)) := by
  apply continuous_iff_continuousAt.mpr
  intro a
  let S : Set (Set ℝ) := {s | ∃ x y : ℝ, s = Ioc x y}
  have hS : IsPiSystem S := by
    rintro s ⟨x,y,rfl⟩ t ⟨z,w,rfl⟩ hst
    exact ⟨max x z,min y w, by rw [Ioc_inter_Ioc]⟩
  apply hS.tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro s ⟨x,y,rfl⟩
    exact measurableSet_Ioc
  · intro u hu x hx
    obtain ⟨l,r,hlr,hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp (hu.mem_nhds hx)
    refine ⟨Ioc l ((x+r)/2),⟨l,(x+r)/2,rfl⟩,Ioc_mem_nhds hlr.1 (by linarith [hlr.2]),?_⟩
    intro y hy
    exact hsub ⟨hy.1,hy.2.trans_lt (by linarith [hlr.2])⟩
  · rintro s ⟨x,y,rfl⟩
    by_cases hxy : x ≤ y
    · have h (u : FractionalShape) : (poissonRootLaw (u:ℝ) : Measure ℝ).real (Ioc x y) =
          (poissonRootLaw (u:ℝ) : Measure ℝ).real (Ioi x) -
          (poissonRootLaw (u:ℝ) : Measure ℝ).real (Ioi y) := by
        have he := measureReal_union (μ := (poissonRootLaw (u:ℝ) : Measure ℝ))
          (s₁ := Ioc x y) (s₂ := Ioi y)
          (Set.disjoint_left.mpr fun z hz hz' ↦ not_lt_of_ge hz.2 hz') measurableSet_Ioi
        rw [show Ioc x y ∪ Ioi y = Ioi x by
          ext z
          simp only [mem_union,mem_Ioc,mem_Ioi]
          constructor
          · rintro (hz|hz)
            · exact hz.1
            · exact hxy.trans_lt hz
          · intro hz
            exact (le_total z y).elim (fun h ↦ Or.inl ⟨hz,h⟩) (fun h ↦
              if he : y < z then Or.inr he else Or.inl ⟨hz,le_of_not_gt he⟩)] at he
        linarith
      have hx := (poissonCrossing_shape_continuous x).continuousAt (x := a)
      have hy := (poissonCrossing_shape_continuous y).continuousAt (x := a)
      have hh : Tendsto (fun u : FractionalShape ↦
          (poissonRootLaw (u:ℝ) : Measure ℝ).real (Ioc x y)) (𝓝 a)
          (𝓝 ((poissonRootLaw (a:ℝ) : Measure ℝ).real (Ioc x y))) := by
        simp_rw [h,root_tail_eq]
        exact hx.tendsto.sub hy.tendsto
      simpa only [Function.comp_def,ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using
        continuous_real_toNNReal.continuousAt.tendsto.comp hh
    · simp [Ioc_eq_empty_of_le (le_of_not_ge hxy)]

end Asymptotics.Endpoint
end
