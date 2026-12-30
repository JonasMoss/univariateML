module

public import Asymptotics.Basic.FiniteMass
public import Asymptotics.Basic.FiniteSmooth

set_option linter.style.header false

/-!
# Regular estimators on finite observation spaces

An inverse continuous at the true vector of masses suffices, even when
the parameter domain is unbounded. Empirical mass convergence forces all
competitors beating the truth into any compact neighborhood. A selection
on the finite set of data vectors is eventually a maximizer almost surely.

## Deviations

The inverse is only required along sequences in the model. Zero is
used as fallback on samples without maximizers. The distributional
result also applies to any sequence maximizing with probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real Asymptotics.FiniteMass

namespace Asymptotics.FiniteSmooth

variable {N d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure (Fin N)} [IsProbabilityMeasure ν]
  {p : InteriorPoint (EuclideanSpace ℝ (Fin d))}
  {L : Fin N → EuclideanSpace ℝ (Fin d) → ℝ}

local notation "E" => EuclideanSpace ℝ (Fin d)

structure Recoverable (ν : Measure (Fin N)) (p : InteriorPoint E) (L : Fin N → E → ℝ) : Prop
    extends Regular ν p L where
  inverse : ∀ q : ℕ → E, (∀ᶠ n in atTop, q n ∈ p.domain) →
    (∀ x, Tendsto (fun n ↦ exp (L x (q n))) atTop (𝓝 (exp (L x p.truth)))) →
    Tendsto q atTop (𝓝 p.truth)

omit [IsProbabilityMeasure ν] in
theorem data_failure (sample : IIDSample P ν) (A : (n : ℕ) → Set (Fin n → Fin N))
    (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, (fun i : Fin n ↦ sample.obs i ω) ∈ A n) :
    Tendsto (fun n ↦ P {ω | (fun i : Fin n ↦ sample.obs i ω) ∉ A n}) atTop (𝓝 0) := by
  let Y (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)
  let G (n : ℕ) := {ω | (fun i : Fin n ↦ Y i ω) ∈ A n}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (show Measurable (fun ω (i : Fin n) ↦ Y i ω) from
      Measurable.of_eval (fun i ↦ (sample.law i).aemeasurable.measurable_mk))
      ((A n).to_countable.measurableSet)
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [he,h] with ω he' h'
    simpa only [G,mem_ofPred_eq,he'] using h'
  refine (tendsto_measure_compl_of_ae_eventually hm hg).congr (fun n ↦ measure_congr ?_)
  filter_upwards [he] with ω he'
  simp only [G, mem_compl_iff, mem_ofPred_eq, he']

namespace Recoverable

variable (h : Recoverable ν p L) (sample : IIDSample P ν)
include h

theorem recovery :
    ∀ᵐ ω ∂P, ∀ q : ℕ → E, (∀ᶠ n in atTop, q n ∈ p.domain ∧
      sampleLogLikelihood sample L n ω p.truth ≤ sampleLogLikelihood sample L n ω (q n)) →
      Tendsto q atTop (𝓝 p.truth) := by
  filter_upwards [freq_tendsto sample] with ω ht
  intro q hq
  apply h.inverse q (hq.mono fun _ hn ↦ hn.1)
  have hc (n : ℕ) (u : E) :
      cross (freq sample n ω) (fun x ↦ exp (L x u)) =
        (n : ℝ)⁻¹ * sampleLogLikelihood sample L n ω u := by
    rw [cross_eq, sampleLogLikelihood_eq_fin]
    simp only [log_exp, finLogLikelihood]
  refine recover (p := fun x ↦ exp (L x p.truth)) (q := fun n x ↦ exp (L x (q n)))
    (t := fun n ↦ freq sample n ω) (fun x ↦ exp_pos _) (fun x ↦ h.law x ▸ ht x) ?_
  filter_upwards [hq, eventually_gt_atTop 0] with n hn hn'
  refine ⟨freq_sum sample n hn' ω, fun _ ↦ exp_pos _, h.normalized _ hn.1, ?_⟩
  rw [hc, hc]
  exact mul_le_mul_of_nonneg_left hn.2 (by positivity)

theorem confine :
    ∀ᵐ ω ∂P, ∀ U ∈ 𝓝 p.truth, ∀ᶠ n in atTop, ∀ q ∈ p.domain,
      sampleLogLikelihood sample L n ω p.truth ≤ sampleLogLikelihood sample L n ω q →
        q ∈ U := by
  classical
  filter_upwards [h.recovery sample] with ω hw
  intro U hU
  let good (n : ℕ) (q : E) := q ∈ p.domain ∧
    sampleLogLikelihood sample L n ω p.truth ≤ sampleLogLikelihood sample L n ω q
  have hpick (n : ℕ) : ∃ q, good n q ∧ (q ∈ U → ∀ u, good n u → u ∈ U) := by
    by_cases hbad : ∃ u, good n u ∧ u ∉ U
    · obtain ⟨u, hu, hout⟩ := hbad
      exact ⟨u, hu, fun he ↦ (hout he).elim⟩
    · exact ⟨p.truth, ⟨p.truth_mem, le_rfl⟩, fun _ u hu ↦
        Classical.byContradiction fun hout ↦ hbad ⟨u, hu, hout⟩⟩
  choose q hq using hpick
  have ht := hw q (Eventually.of_forall fun n ↦ (hq n).1)
  filter_upwards [ht.eventually hU] with n hn
  exact fun u hu he ↦ (hq n).2 hn u ⟨hu, he⟩

theorem eventual :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ p.domain,
      IsMaxOn (sampleLogLikelihood sample L n ω) p.domain q := by
  obtain ⟨δ, hδ, hd⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (p.isOpen_domain.mem_nhds p.truth_mem)
  let K := Metric.closedBall p.truth δ
  have hp : p.truth ∈ K := Metric.mem_closedBall_self hδ.le
  filter_upwards [h.confine sample] with ω hw
  filter_upwards [hw K (Metric.closedBall_mem_nhds _ hδ)] with n hn
  have hc : ContinuousOn (sampleLogLikelihood sample L n ω) K :=
    continuousOn_finsetSum _ fun i _ q hq ↦
      (h.smooth _ _ (hd hq)).continuousAt.continuousWithinAt
  obtain ⟨q, hq, hm⟩ := (isCompact_closedBall _ _).exists_isMaxOn ⟨_, hp⟩ hc
  refine ⟨q, hd hq, fun u hu ↦ ?_⟩
  rcases le_total (sampleLogLikelihood sample L n ω p.truth)
      (sampleLogLikelihood sample L n ω u) with hle | hle
  · exact hm (hn u hu hle)
  · exact hle.trans (hm hp)

theorem limit (m : EstimatorSequence Ω E) (hm : MaximizesInProbability sample L p.domain m) :
    Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth (information ν L p.truth) := by
  suffices hc : Consistent P m.estimate p.truth from
    ⟨hc, h.toRegular.efficient sample m hc hm⟩
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  let A (n : ℕ) := {x : Fin n → Fin N | ∀ q ∈ p.domain,
    finLogLikelihood L x p.truth ≤ finLogLikelihood L x q → dist q p.truth < ε}
  have hf := data_failure sample A (by
    filter_upwards [h.confine sample] with ω hw
    filter_upwards [hw _ (Metric.ball_mem_nhds p.truth hε)] with n hn
    intro q hq hle
    apply hn q hq
    rwa [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin])
  unfold MaximizesInProbability at hm
  have hub := hm.add hf
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hub
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra hh
  obtain ⟨⟨hmem, hmax⟩, hgood⟩ := (not_or.mp hh).imp not_not.mp not_not.mp
  rw [funext (sampleLogLikelihood_eq_fin sample L n ω)] at hmax
  exact (hgood _ hmem (hmax p.truth_mem)).not_ge hbad

theorem exists_limit :
    ∃ m : EstimatorSequence Ω E,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ p.domain ∧
        IsMaxOn (sampleLogLikelihood sample L n ω) p.domain (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p.truth)) ∧
      MaximizesInProbability sample L p.domain m ∧ Consistent P m.estimate p.truth ∧
      Efficient P m.estimate p.truth (information ν L p.truth) := by
  classical
  let fits (n : ℕ) (x : Fin n → Fin N) (q : E) :=
    q ∈ p.domain ∧ IsMaxOn (finLogLikelihood L x) p.domain q
  let pick (n : ℕ) (x : Fin n → Fin N) : E :=
    if h : ∃ q, fits n x q then h.choose else 0
  let Y (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  let X (n : ℕ) (ω : Ω) (i : Fin n) := Y i ω
  let data (n : ℕ) (ω : Ω) (i : Fin n) := sample.obs i ω
  have hm (n : ℕ) : Measurable (X n) :=
    Measurable.of_eval fun i ↦ (sample.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω E := ⟨fun n ↦ pick n ∘ X n, fun n ↦
    (measurable_of_countable (f := pick n)).comp (hm n)⟩
  let A (n : ℕ) := {x | fits n x (pick n x)}
  have hll (n : ℕ) (ω : Ω) :
      sampleLogLikelihood sample L n ω = finLogLikelihood L (data n ω) :=
    funext (sampleLogLikelihood_eq_fin sample L n ω)
  have ha : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, data n ω ∈ A n := by
    filter_upwards [h.eventual sample] with ω hw
    filter_upwards [hw] with n hn
    rw [hll] at hn
    have hex : ∃ q, fits n (data n ω) q := hn
    change fits n (data n ω) (pick n (data n ω))
    unfold pick
    rw [dite_eq_left hex]
    exact hex.choose_spec
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)
  have he' : ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = pick n (data n ω) := by
    filter_upwards [he] with ω hw
    intro n
    exact congrArg (pick n) (funext fun i ↦ (hw i).symm)
  have hfit : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ p.domain ∧
      IsMaxOn (sampleLogLikelihood sample L n ω) p.domain (m.estimate n ω) := by
    filter_upwards [ha, he'] with ω hw hw'
    filter_upwards [hw] with n hn
    rw [hw', hll]
    exact hn
  have hmax : MaximizesInProbability sample L p.domain m := by
    refine (data_failure sample A ha).congr (fun n ↦ measure_congr ?_)
    filter_upwards [he'] with ω hw
    simp only [hll, hw]
    rfl
  refine ⟨m, hfit, ?_, hmax, h.limit sample m hmax⟩
  filter_upwards [h.recovery sample, hfit] with ω hw hω
  apply hw
  filter_upwards [hω] with n hn
  exact ⟨hn.1, hn.2 p.truth_mem⟩

end Recoverable
end Asymptotics.FiniteSmooth
end
