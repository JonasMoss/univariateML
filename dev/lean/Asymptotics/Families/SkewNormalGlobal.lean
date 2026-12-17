module

public import Asymptotics.Families.SkewNormalLaw
public import Asymptotics.Families.SkewNormalPhysical
public import Asymptotics.Families.SkewNormalAttainment
import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky

set_option linter.style.header false

/-! # Global skew-normal likelihood at either translated half-normal face

The joint law includes the exact hard decision, the improvement over
the best hard fit and the smaller squared-scale correction. The entire
edge experiment is independent of the limiting Gaussian scale score.

## Deviations

The estimator maximizes the likelihood in the closure with inclusive
contact, with probability tending to one. Coordinates are reported
inward from the true edge and slant is compactified. No numerical
evaluation of the hard probability or conditional law is asserted.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalGlobal
open HalfNormalSelectionConfine (V)
open HalfNormalSelectionRate HalfNormalSelectionReported
open HalfStudentNormalConfine (Q)
open HalfHeldCrossingRate (translatedLaw)
open SkewNormalChart SkewNormalEntry SkewNormalProfile SkewNormalSelection
open SkewNormalReport SkewNormalPhysical SkewNormalLaw
open Twopiece4GedPathLaw LeftEMGEdgeWinner

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {b : ℝ}

theorem close (hb : 0 < b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    {n : ℕ} {ω : Ω} (hg : good s m n ω)
    {ε : ℝ} (he : 0 < ε) (hd : data s n ω ∉ bad b ε n) :
    dist (raw b n (data s n ω) (m.estimate n ω)) (reference b n (data s n ω)) < ε := by
  let y := data s n ω
  let q := m.estimate n ω
  let p := point b n y q
  let v := fit b n y
  obtain ⟨hn,hx,hf,hs,hc,hv,hm⟩ := hg
  obtain ⟨hp,hopt,hi,hg⟩ := profile hb s hn ω hx hf hs hc hv hm
  obtain ⟨ht,ht'⟩ := fit_spec hb n y
  have hw := (ht' ⟨p,hp,hopt⟩).1
  have hval : log (likelihood y q) - log (likelihood y (hard n y)) = objective b n y v :=
    hg.symm.trans (le_antisymm (hw hp) (hopt ht))
  have hdec : p = 0 ↔ q 2 = 1 := hi
  have hdist : dist (p, if p = 0 then (1:ℝ) else 0) (v, if v = 0 then (1:ℝ) else 0) < ε :=
    lt_of_not_ge fun h ↦ hd ⟨p,hp,hopt,v,ht,hw,h⟩
  change dist (raw b n y q) (reference b n y) < ε
  simp only [hdec] at hdist
  simp only [raw, reference, SkewNormalAgreement.statistic, hval]
  rw [Prod.dist_eq, dist_self, max_lt_iff, Prod.dist_eq, dist_self, max_lt_iff]
  exact ⟨⟨hdist, he⟩, he⟩

theorem raw_law (hb : 0 < b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ raw b n (data s n ω) (m.estimate n ω)) atTop
      (target b) (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) := by
  refine tendstoInDistribution_of_tendsto_measure_dist_ge' (iid_law_of_reference hb s)
    (fun n ↦ (raw_measurable b n).comp_aemeasurable ((data_measurable s n).prodMk
      (m.measurable_estimate n).aemeasurable)) ?_
  intro ε he
  have h := (entry hb s m hf).add (diameter hb s he)
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hd
  by_contra h'
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at h'
  exact (close hb s m h'.1 he h'.2).not_ge hd

noncomputable def result (b : ℝ) (z : (ℕ → ℝ) × ℝ) : Report :=
  let y := z.1 0
  let p := winner z.1
  ((y+p.1)/c b, z.2/(2*b), p.2/(c b*b), -2*b^2*(y+p.1), z.2, y, p.1, p.2,
    value z.1, if p = 0 then 1 else 0)

theorem global_law (hb : 0 < b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (output s m) atTop (result b) (fun _ ↦ P)
      (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) := by
  have h := (raw_law hb s m hf).continuous_comp (finish_cont hb)
  have ht : finish b ∘ target b = result b := funext fun _ ↦ finish_limit hb _ _ _ _ _ _
  rw [ht] at h
  refine tendstoInDistribution_of_tendsto_measure_dist_ge' h (output_measurable s m) ?_
  intro ε he
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (entry hb s m hf)
    (fun _ ↦ bot_le) fun n ↦ measure_mono ?_
  intro ω hd hg
  exact he.not_ge ((dist_eq_zero.mpr (finish_output hb s m hg).symm) ▸ hd : ε ≤ 0)

/-- The hard decision is tested as a binary variable. A positive width
can be arbitrarily close to zero, so weak convergence of width alone
would not imply this statement. -/
theorem selection (hb : 0 < b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 1}) atTop
      (𝓝 (stdExpSpace {x | winner x = 0})) := by
  let μ := stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)
  let I (q : (ℕ → ℝ) × ℝ) := if winner q.1 = 0 then (1 : ℝ) else 0
  have hh := (raw_law hb s m hf).continuous_comp continuous_fst.fst.snd
  change TendstoInDistribution (fun n ω ↦ if m.estimate n ω 2 = 1 then (1:ℝ) else 0)
    atTop I (fun _ ↦ P) μ at hh
  have hnull : μ.map I (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable hh.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := μ)]
    apply congrArg μ
    ext q
    simp only [mem_preimage, I, mem_singleton_iff, notMem_empty, iff_false]
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hh.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he : μ.map I (Ioi (1/2 : ℝ)) = stdExpSpace {x | winner x = 0} := by
    rw [Measure.map_apply_of_aemeasurable hh.aemeasurable_limit measurableSet_Ioi]
    have eq : I ⁻¹' Ioi (1/2 : ℝ) = Prod.fst ⁻¹' {x | winner x = 0} := by
      ext q
      simp only [mem_preimage, mem_Ioi, I, mem_ofPred_eq]
      split <;> norm_num <;> assumption
    rw [eq, ← Measure.map_apply measurable_fst
      (measurableSet_eq_fun measurable_winner measurable_const)]
    simp [μ]
  rw [he] at hp
  refine hp.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (hh.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  change 1 / 2 < (if m.estimate n ω 2 = 1 then (1:ℝ) else 0) ↔ m.estimate n ω 2 = 1
  split <;> norm_num <;> assumption

/-- The same law applies to both orientations. For the reflected face
the inward location is e minus the fitted location and the compactified
slant is negated. The final coordinate records exact face selection. -/
theorem translated_law (right : Bool) (e : ℝ) (hb : 0 < b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution
      (output (HalfNormalMLE.inwardSample right e (sqrt 2 * b) s) (inwardEstimator right e m))
      atTop (result b) (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) ∧
    Tendsto (fun n ↦ P {ω | inwardParam right e (m.estimate n ω) 2 = 1}) atTop
      (𝓝 (stdExpSpace {x | winner x = 0})) := by
  let s' : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2 * b) s
  let m' := inwardEstimator right e m
  have hfit : Tendsto (fun n ↦ P {ω | ¬ globalFit s' n ω (m'.estimate n ω)}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hf (fun _ ↦ bot_le)
      fun n ↦ measure_mono ?_
    exact fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood)
  exact ⟨global_law hb s' m' hfit, selection hb s' m' hfit⟩

/-- Existence, joint law and hard-face probability for both translated faces. -/
theorem iid_global (right : Bool) (e : ℝ) (hb : 0 < b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) :
    ∃ m : EstimatorSequence Ω V,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, translatedFit right e s n ω (m.estimate n ω)) ∧
      TendstoInDistribution
        (output (HalfNormalMLE.inwardSample right e (sqrt 2 * b) s) (inwardEstimator right e m))
        atTop (result b) (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) ∧
      Tendsto (fun n ↦ P {ω | inwardParam right e (m.estimate n ω) 2 = 1}) atTop
        (𝓝 (stdExpSpace {x | winner x = 0})) := by
  obtain ⟨m,hf⟩ := SkewNormalAttainment.exists_translated_ae right e s
  refine ⟨m,hf,translated_law right e hb s m ?_⟩
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (hf n hn)).symm

#print axioms translated_law
#print axioms iid_global

end Asymptotics.SkewNormalGlobal
