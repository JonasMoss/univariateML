module

public import Asymptotics.Edge.PairScoreSelection
public import Asymptotics.Families.NSBetaPairFractional
public import Asymptotics.Families.NSBetaJointFractionalLaw

set_option linter.style.header false

/-!
# Joint fractional beta MLE law on the standardized interval

The global optimum of the simultaneous likelihood is asymptotically
equivalent to the pair of one-sided oracle fits. Those fits converge to
independent Poisson roots. The choice on samples without an attained,
unique maximum is immaterial.

## Deviations

Both shapes are held and belong to (1,2). The law concerns outward
errors in the standardized interval (0,1), each multiplied by its own
edge scale. Neither a free shape nor a different edge regime is included.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaPairFractional
open NSBetaFractionalClearance Endpoint
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)

theorem measurable_winner {n : ℕ} (hn : 0 < n) (a b R S : ℝ) :
    ∃ f : (Fin n → ℝ) → ℝ × ℝ, Measurable f ∧
      ∀ d z, Winner d a b R S z → f d = z := by
  let T := (Fin n → ℝ) × (ℝ × ℝ)
  let D : Set T := {p | feasible p.1 R S p.2}
  have ho : IsOpen D := by
    have hD : D = (⋂ i, {p : (Fin n → ℝ) × (ℝ × ℝ) | 0 < p.1 i + p.2.1/R}) ∩
        (⋂ i, {p : (Fin n → ℝ) × (ℝ × ℝ) | 0 < 1 - p.1 i + p.2.2/S}) := by
      ext p
      simp [D,feasible,cleared,T]
    rw [hD]
    exact (isOpen_iInter_of_finite fun _ ↦ isOpen_lt continuous_const (by fun_prop)).inter
      (isOpen_iInter_of_finite fun _ ↦ isOpen_lt continuous_const (by fun_prop))
  let F (p : T) := objective p.1 a b R S p.2
  have hc (p : T) (hp : p ∈ D) : ContinuousAt F p := by
    change feasible p.1 R S p.2 at hp
    have hl : ContinuousAt (fun x : (Fin n → ℝ) × (ℝ × ℝ) ↦ ∑ i, log (x.1 i + x.2.1/R)) p := by
      apply tendsto_finsetSum
      intro i _
      exact ContinuousAt.log (by fun_prop) (hp.1 i).ne'
    have hu : ContinuousAt (fun x : (Fin n → ℝ) × (ℝ × ℝ) ↦ ∑ i, log (1 - x.1 i + x.2.2/S)) p := by
      apply tendsto_finsetSum
      intro i _
      exact ContinuousAt.log (by fun_prop) (hp.2 i).ne'
    have hw : ContinuousAt (fun x : (Fin n → ℝ) × (ℝ × ℝ) ↦ log (1 + x.2.1/R + x.2.2/S)) p :=
      ContinuousAt.log (by fun_prop) (width_pos hn hp).ne'
    exact (((hl.const_mul _).add (hu.const_mul _)).sub (hw.const_mul _)).sub_const _
  obtain ⟨f,hf,hf'⟩ := Edge.PairScore.select_when_attained ho hc
  exact ⟨f,hf,fun d z h ↦ hf' d z h.1 h.2⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a b : ℝ}

/-- Measurable choice and weak convergence only need localization on
arbitrarily small boxes. The law of the oracle pair can be dependent. -/
def Located (s : IIDSample P (betaMeasure a b)) (R S : ℕ → ℝ) (Z : ℕ → Ω → ℝ × ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P {w | ¬ ∃ z ∈ Metric.ball (Z n w) ε,
    Winner (fun i : Fin n ↦ s.obs i w) a b (R n) (S n) z}) atTop (𝓝 0)

def ExactAt (s : IIDSample P (betaMeasure a b)) (R S : ℕ → ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ Winner (fun i : Fin n ↦ s.obs i w)
    a b (R n) (S n) (m.estimate n w)}) atTop (𝓝 0)

variable {s : IIDSample P (betaMeasure a b)} {R S : ℕ → ℝ} {Z : ℕ → Ω → ℝ × ℝ}

omit [IsProbabilityMeasure P] in
theorem Located.exists_exact (hl : Located s R S Z) : ∃ m, ExactAt s R S m := by
  have H (n : ℕ) : ∃ f : Ω → ℝ × ℝ, Measurable f ∧
      ∀ᵐ w ∂P, ∀ z, Winner (fun i : Fin n ↦ s.obs i w)
        a b (R n) (S n) z → f w = z := by
    by_cases hn : 0 < n
    · obtain ⟨f,hf,hf'⟩ := measurable_winner hn a b (R n) (S n)
      let d := fun w (i : Fin n) ↦ s.obs i w
      have hm : AEMeasurable (f ∘ d) P := hf.comp_aemeasurable
        (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable)
      refine ⟨_,hm.measurable_mk,?_⟩
      filter_upwards [hm.ae_eq_mk] with w hw z hz
      exact hw.symm.trans (hf' (d w) z hz)
    · refine ⟨fun _ ↦ 0,measurable_const,ae_of_all _ fun w z hz ↦ ?_⟩
      have ifalse (i : Fin n) : False := hn (Nat.zero_le i.val |>.trans_lt i.isLt)
      by_contra h
      have hh := hz.2 0 ⟨fun i ↦ (ifalse i).elim,fun i ↦ (ifalse i).elim⟩ h
      simp [objective,NSBetaMixedContrast.contrast,show n = 0 by omega] at hh
  choose f hf hp using H
  refine ⟨⟨f,hf⟩,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (hl 1 one_pos) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono_ae ?_
  filter_upwards [hp n] with w hw hbad
  rintro ⟨z,_,hz⟩
  exact hbad ((hw z hz).symm ▸ hz)

theorem Located.transfer (hl : Located s R S Z)
    {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    (h : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    {m : EstimatorSequence Ω (ℝ × ℝ)} (hm : ExactAt s R S m) :
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P) Q := by
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ h ?_
    (fun n ↦ (m.measurable_estimate n).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := (hl ε hε).add hm
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hbad
  simp only [mem_union,mem_ofPred_eq,not_or,not_not] at hbad
  obtain ⟨⟨z,hz,hz'⟩,hw'⟩ := hbad
  have he : z = m.estimate n w := by
    by_contra hne
    exact (hz'.2 _ hw'.1 (Ne.symm hne)).not_ge (hw'.2 z hz'.1 hne).le
  rw [he,Metric.mem_ball,dist_eq_norm] at hz
  simp only [mem_ofPred_eq,Pi.sub_apply,Pi.zero_apply,sub_zero] at hw
  exact hz.not_ge hw

def Exact (s : IIDSample P (betaMeasure a b)) := ExactAt s (rate a b) (rate b a)

theorem fractional_located (ha : 1 < a) (ha2 : a < 2) (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure a b)) :
    Located s (rate a b) (rate b a) (fun n w ↦
      (anchor s n w,anchor (reflect (zero_lt_one.trans ha) (zero_lt_one.trans hb) s) n w)) :=
  fun _ hε ↦ localization ha ha2 hb hb2 s hε

/-- A measurable estimate attains the strict global optimum with
probability tending to one. -/
theorem exists_exact (ha : 1 < a) (ha2 : a < 2) (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure a b)) : ∃ m, Exact s m :=
  (fractional_located ha ha2 hb hb2 s).exists_exact

/-- The two outward displacements of every exact global fit converge
jointly to independent Poisson score roots at their respective scales. -/
theorem limit (ha : 1 < a) (ha2 : a < 2) (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure a b)) {m : EstimatorSequence Ω (ℝ × ℝ)} (hm : Exact s m) :
    let := poissonLaw_probability a
    let := poissonLaw_probability b
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot b).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw b))
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P)
      (((poissonLaw a).map (poissonRoot a)).prod ((poissonLaw b).map (poissonRoot b))) := by
  intro hQ hR hL hK
  let t := reflect (zero_lt_one.trans ha) (zero_lt_one.trans hb) s
  have h := NSBetaEdge.fractional_width_pair_limit ha ha2 hb hb2 s t (reflect_obs _ _ s)
  exact (fractional_located ha ha2 hb hb2 s).transfer h hm

end Asymptotics.NSBetaPairFractional
end
