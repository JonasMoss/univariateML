module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.GenBetaEndpointGlobal
public import Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# One free endpoint of a nonstandard beta law

The strict log comparison on the feasible interval gives strict global
optimality for the density product, including support contacts. This
transfers both nonregular limits to any exact fit with high probability.

## Deviations

Both shapes and the opposite endpoint are held at truth throughout.
The regular result uses negative log width as fitting coordinate and
reports the physical endpoint. The nonregular results optimize the raw
density product. Limit laws require exact maximization with probability
tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.NSBetaEndpointGlobal

open NSBetaEdge

local notation "W" => EuclideanSpace ℝ (Fin 4)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {z : W}

/-- Every competing endpoint touching or crossing a datum gives zero
likelihood. All other comparisons reduce to finite log likelihoods. -/
private theorem strict_prod {n : ℕ} {a b u t m : ℝ} {x : Fin n → ℝ}
    (hu : ∀ i, x i < u) (hm : ∀ i, m < x i)
    (hl : (∀ i, t < x i) →
      (∑ i, log (leftDensity a b u (x i) t)) < ∑ i, log (leftDensity a b u (x i) m)) :
    (∏ i, leftDensity a b u (x i) t) < ∏ i, leftDensity a b u (x i) m := by
  have hpos (i : Fin n) : 0 < leftDensity a b u (x i) m := leftDensity_pos (hm i) (hu i)
  have hp := Finset.prod_pos (s := Finset.univ) (fun i _ ↦ hpos i)
  by_cases ht : ∀ i, t < x i
  · have hq (i : Fin n) : 0 < leftDensity a b u (x i) t := leftDensity_pos (ht i) (hu i)
    rw [← Real.log_lt_log_iff (Finset.prod_pos (fun i _ ↦ hq i)) hp,
      Real.log_prod (fun i _ ↦ (hq i).ne'), Real.log_prod (fun i _ ↦ (hpos i).ne')]
    exact hl ht
  · obtain ⟨i, hi⟩ := not_forall.mp ht
    rw [Finset.prod_eq_zero (Finset.mem_univ i) (by simp [leftDensity, hi])]
    exact hp

noncomputable def lowerLikelihood (z : W) (s : IIDSample P (NSBetaJoint.physicalLaw z))
    (n : ℕ) (ω : Ω) (t : ℝ) :=
  ∏ i : Fin n, NSBetaJoint.density (s.obs i ω) (WithLp.toLp 2 ![t, z 1, z 2, z 3])

noncomputable def upperLikelihood (z : W) (s : IIDSample P (NSBetaJoint.physicalLaw z))
    (n : ℕ) (ω : Ω) (t : ℝ) :=
  ∏ i : Fin n, NSBetaJoint.density (s.obs i ω) (WithLp.toLp 2 ![z 0, t, z 2, z 3])

theorem lower_strict (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, ∀ t, t ≠ lowerFit hz s n ω →
      lowerLikelihood z s n ω t < lowerLikelihood z s n ω (lowerFit hz s n ω) := by
  filter_upwards [sample_lt_one (lowerSample hz s)] with ω hω
  have hw (i : Fin n) : s.obs i ω < z 1 := by
    have hi := hω i
    rw [lowerSample_obs, div_lt_one (sub_pos.mpr hz.1)] at hi
    linarith
  intro t ht
  have h := lowerFit_max hz ha s hn ω hw
  simp only [lowerLikelihood, ← leftDensity_eq]
  exact strict_prod hw h.1 (fun hfeas ↦ h.2 t hfeas ht)

theorem upper_strict (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 3)
    (s : IIDSample P (NSBetaJoint.physicalLaw z)) {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, ∀ t, t ≠ upperFit hz s n ω →
      upperLikelihood z s n ω t < upperLikelihood z s n ω (upperFit hz s n ω) := by
  filter_upwards [sample_lt_one (upperSample hz s)] with ω hω
  have hw (i : Fin n) : z 0 < s.obs i ω := by
    have hi := hω i
    rw [upperSample_obs, div_lt_one (sub_pos.mpr hz.1)] at hi
    linarith
  intro t ht
  have h := upperFit_max hz ha s hn ω hw
  simp only [upperLikelihood, ← rightDensity_eq hz.2.1 hz.2.2]
  exact strict_prod (x := fun i : Fin n ↦ -s.obs i ω)
    (fun i ↦ neg_lt_neg (hw i)) (fun i ↦ neg_lt_neg (h.1 i))
    (fun hfeas ↦ h.2 t (fun i ↦ neg_lt_neg_iff.mp (hfeas i)) ht)

variable [IsProbabilityMeasure P]

/-- A failure event with probability tending to zero is allowed. -/
def Wins (P : Measure Ω) (L : ℕ → Ω → ℝ → ℝ) (m : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (m.estimate n ω)}) atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
private theorem exists_winner {L : ℕ → Ω → ℝ → ℝ} {f : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (f n) P)
    (hf : ∀ n, 0 < n → ∀ᵐ ω ∂P, ∀ t, t ≠ f n ω → L n ω t < L n ω (f n ω)) :
    ∃ m, Wins P L m := by
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hm n).mk (f n), fun n ↦ (hm n).measurable_mk⟩
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  symm
  apply ae_iff.mp
  filter_upwards [(hm n).ae_eq_mk, hf n hn] with ω he hw
  change IsMaxOn (L n ω) univ ((hm n).mk (f n) ω)
  rw [← he]
  intro t _
  by_cases ht : t = f n ω
  · exact le_of_eq (congrArg _ ht)
  exact (hw t ht).le

omit [IsProbabilityMeasure P] in
theorem exists_lower (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z)) :
    ∃ m, Wins P (lowerLikelihood z s) m := by
  apply exists_winner (f := lowerFit hz s) _ (fun _ hn ↦ lower_strict hz ha s hn)
  intro n
  have hm (i : Fin n) := ((lowerSample hz s).law i).aemeasurable
  have hf := (widthFit_measurable (z 2) (z 3)).comp_aemeasurable (AEMeasurable.of_eval hm)
  exact (hf.const_mul _).const_sub _

omit [IsProbabilityMeasure P] in
theorem exists_upper (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 3)
    (s : IIDSample P (NSBetaJoint.physicalLaw z)) :
    ∃ m, Wins P (upperLikelihood z s) m := by
  apply exists_winner (f := upperFit hz s) _ (fun _ hn ↦ upper_strict hz ha s hn)
  intro n
  have hm (i : Fin n) := ((upperSample hz s).law i).aemeasurable
  have hf := (widthFit_measurable (z 3) (z 2)).comp_aemeasurable (AEMeasurable.of_eval hm)
  exact (hf.const_mul _).const_add _

private theorem transfer {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → ℝ} {L : ℕ → Ω → ℝ → ℝ}
    {m : EstimatorSequence Ω ℝ} {f : ℕ → Ω → ℝ} (hm : Wins P L m)
    (hf : ∀ n, 0 < n → ∀ᵐ ω ∂P, ∀ t, t ≠ f n ω → L n ω t < L n ω (f n ω))
    (r : ℕ → ℝ) (b : ℝ)
    (hl : TendstoInDistribution (fun n ω ↦ r n * (f n ω - b)) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦ r n * (m.estimate n ω - b)) atTop Z (fun _ ↦ P) Q := by
  have he : Tendsto (fun n ↦ P {ω | f n ω ≠ m.estimate n ω}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono_ae
    filter_upwards [hf n hn] with ω hω
    exact fun h hmax ↦ (hω _ (Ne.symm h)).not_ge (hmax (mem_univ _))
  exact OneSidedCurvature.transfer he (fun n _ x ↦ r n * (x - b)) hl
    (fun n ↦ ((m.measurable_estimate n).sub_const b).aemeasurable.const_mul _)

theorem lower_fractional (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 2) (ha2 : z 2 < 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z))
    {m : EstimatorSequence Ω ℝ} (hm : Wins P (lowerLikelihood z s) m) :
    let := Endpoint.poissonLaw_probability (z 2)
    TendstoInDistribution (fun n ω ↦ Edge.scale (coefficient (z 2) (z 3) / z 2) (z 2) n *
      (m.estimate n ω - z 0)) atTop (fun ω ↦ -(z 1 - z 0) * Endpoint.poissonRoot (z 2) ω)
      (fun _ ↦ P) (Endpoint.poissonLaw (z 2)) := by
  let := Endpoint.poissonLaw_probability (z 2)
  exact transfer hm (fun _ hn ↦ lower_strict hz ha s hn) _ _ (lower_fit_fractional hz ha ha2 s)

theorem upper_fractional (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : 1 < z 3) (ha2 : z 3 < 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z))
    {m : EstimatorSequence Ω ℝ} (hm : Wins P (upperLikelihood z s) m) :
    let := Endpoint.poissonLaw_probability (z 3)
    TendstoInDistribution (fun n ω ↦ Edge.scale (coefficient (z 3) (z 2) / z 3) (z 3) n *
      (m.estimate n ω - z 1)) atTop (fun ω ↦ (z 1 - z 0) * Endpoint.poissonRoot (z 3) ω)
      (fun _ ↦ P) (Endpoint.poissonLaw (z 3)) := by
  let := Endpoint.poissonLaw_probability (z 3)
  exact transfer hm (fun _ hn ↦ upper_strict hz ha s hn) _ _ (upper_fit_fractional hz ha ha2 s)

theorem lower_critical (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : z 2 = 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z))
    {m : EstimatorSequence Ω ℝ} (hm : Wins P (lowerLikelihood z s) m) :
    TendstoInDistribution (fun n ω ↦ Endpoint.criticalRate n * (m.estimate n ω - z 0))
      atTop (fun x ↦ -(z 1 - z 0) * x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 3) / 2)⁻¹).toNNReal) :=
  transfer hm (fun _ hn ↦ lower_strict hz (by linarith) s hn) _ _ (lower_fit_critical hz ha s)

theorem upper_critical (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : z 3 = 2)
    (s : IIDSample P (NSBetaJoint.physicalLaw z))
    {m : EstimatorSequence Ω ℝ} (hm : Wins P (upperLikelihood z s) m) :
    TendstoInDistribution (fun n ω ↦ Endpoint.criticalRate n * (m.estimate n ω - z 1))
      atTop (fun x ↦ (z 1 - z 0) * x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 2) / 2)⁻¹).toNNReal) :=
  transfer hm (fun _ hn ↦ upper_strict hz (by linarith) s hn) _ _ (upper_fit_critical hz ha s)

section Regular

open GenBetaMoving GenBetaEndpointGlobal

local notation "V" => GenBetaPowerLocal.V
local notation "F" => EuclideanSpace ℝ (Fin 1)

/-- The regular experiment can be translated or reflected around
the held endpoint h. The chart ranges over every positive width. -/
theorem regular_global {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain)
    (hreg : 2 < p 2) (hpow : p 0 = 1) (h t : ℝ) (reflect : Bool)
    (s : IIDSample P (GenBetaPowerLocal.law p)) :
    let L := fun y q ↦ NSBetaOneEdge.dossierLog h t y reflect (freeChart t p scale_only q)
    let u := Held.freeTruth scale_only (report t p)
    (∃ m, Frechet.ExtendedMaximizes s L univ m) ∧
    ∀ m, Frechet.ExtendedMaximizes s L univ m →
      Consistent P m.estimate u ∧
      Efficient P (fun n ↦ NSBetaOneEdge.reportedMap h reflect scale_only ∘ m.estimate n)
        (NSBetaOneEdge.reportedMap h reflect scale_only u)
        (Reparam.targetInformation (NSBetaOneEdge.reportedJacobian reflect scale_only u)
          ((jointInformation p).submatrix scale_only scale_only)) := by
  intro L u
  have he : L = fun y q ↦ dossierLog t y (freeChart t p scale_only q) := by
    funext y q
    have heq (i : Fin 3) : freeChart t p scale_only q i.succ = p i :=
      congrArg (fun v : V ↦ v i) (free_tail t p q)
    exact NSBetaOneEdge.dossier_eq_genbeta h t y reflect _ ((heq 0).trans hpow)
      (hp.2.1.trans_eq (heq 1).symm) (hp.2.2.trans_eq (heq 2).symm)
  obtain ⟨K, hK, hKD, ht⟩ := exists_compact_slice hp hreg t scale_only
  obtain ⟨⟨m, hm⟩, hcomp⟩ := global_compact hp hreg t s hK hKD ht
  constructor
  · exact ⟨m, by rw [he]; exact (dossier_max_iff t p s m).mpr hm⟩
  intro a ha
  rw [he] at ha
  have hac := hcomp a ((dossier_max_iff t p s a).mp ha)
  have hmax : Frechet.ExtendedNearMaximizes s L K a (fun _ _ ↦ 0) := by
    rw [he]
    exact (dossier_near_iff t p scale_only s K a (fun _ _ ↦ 0)).mpr hac.near_zero
  have hheld : (1 : Fin 4) ∉ range scale_only :=
    fun ⟨_, heq⟩ ↦ (by decide : (0 : Fin 4) ≠ 1) heq
  exact NSBetaOneEdge.compact_slice_limit hp hreg hpow h t reflect scale_only hheld s
    hK hKD ht a _ (fun _ _ ↦ le_rfl) zero_slack hmax

/-- The physical likelihood in the coordinate q = minus log width.
Reflection holds the upper endpoint fixed and swaps the shapes. -/
noncomputable def physicalLog (p : V) (h : ℝ) (reflect : Bool) (x : ℝ) (q : F) : EReal :=
  let d := if reflect then h - x else x - h
  if 0 < d ∧ d < exp (-(q 0)) then
    if reflect then
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x)
        (h - exp (-(q 0))) h (p 2, p 1) : EReal)
    else
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x)
        h (h + exp (-(q 0))) (p 1, p 2) : EReal)
  else ⊥

theorem physicalLog_eq (p : V) (h t : ℝ) (reflect : Bool) (y : ℝ) (q : F) :
    physicalLog p h reflect (NSBetaOneEdge.datum h t y reflect) q =
      NSBetaOneEdge.dossierLog h t y reflect (freeChart t p scale_only q) := by
  have he (i : Fin 3) : freeChart t p scale_only q i.succ = p i :=
    congrArg (fun v : V ↦ v i) (free_tail t p q)
  rw [physicalLog, NSBetaOneEdge.dossierLog, free_zero,
    show freeChart t p scale_only q 2 = p 1 from he 1,
    show freeChart t p scale_only q 3 = p 2 from he 2]
  cases reflect <;> simp [NSBetaOneEdge.datum, NSBetaOneEdge.physicalEndpoint, exp_pos]

/-- With positive width exp(-t), sample either h + width * U or
h - width * U for a beta variable U. Both orientations have a measurable
global fit with high probability and an efficient reported endpoint. -/
theorem physical_regular {p : V} (hp : p ∈ GenBetaPowerLocal.positiveDomain)
    (hreg : 2 < p 2) (hpow : p 0 = 1) (h t : ℝ) (reflect : Bool)
    (s : IIDSample P ((betaMeasure (p 1) (p 2)).map
      (fun x ↦ if reflect then h - exp (-t) * x else h + exp (-t) * x))) :
    let u := Held.freeTruth scale_only (report t p)
    (∃ m, Frechet.ExtendedMaximizes s (physicalLog p h reflect) univ m) ∧
    ∀ m, Frechet.ExtendedMaximizes s (physicalLog p h reflect) univ m →
      Consistent P m.estimate u ∧
      Efficient P (fun n ↦ NSBetaOneEdge.reportedMap h reflect scale_only ∘ m.estimate n)
        (NSBetaOneEdge.reportedMap h reflect scale_only u)
        (Reparam.targetInformation (NSBetaOneEdge.reportedJacobian reflect scale_only u)
          ((jointInformation p).submatrix scale_only scale_only)) := by
  have hf : Measurable (fun y ↦ NSBetaOneEdge.datum h t y reflect) := by
    unfold NSBetaOneEdge.datum
    cases reflect <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  let g (x : ℝ) := log (-log (if reflect then h - x else x - h) - t)
  have hg : Measurable g := by
    unfold g
    cases reflect <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hi : Function.LeftInverse g (fun y ↦ NSBetaOneEdge.datum h t y reflect) := by
    intro y
    cases reflect <;> simp [g, NSBetaOneEdge.datum]
  obtain ⟨v, hv⟩ := IIDSample.lift_map hf hg hi
    (NSBetaOneEdge.datum_law hp hpow h t reflect).symm s
  let L := fun y q ↦ NSBetaOneEdge.dossierLog h t y reflect (freeChart t p scale_only q)
  have he : ∀ᵐ ω ∂P, ∀ n, extendedTotal s (physicalLog p h reflect) n ω =
      extendedTotal v L n ω := by
    filter_upwards [hv] with ω hw
    intro n
    funext q
    apply Finset.sum_congr rfl
    intro i _
    rw [← hw i]
    exact physicalLog_eq p h t reflect _ _
  obtain ⟨⟨m, hm⟩, hlimit⟩ := regular_global hp hreg hpow h t reflect v
  constructor
  · have hmax : ExactMaximum P (extendedTotal v L) univ m := hm
    exact ⟨m, hmax.congr_ae (g := extendedTotal s (physicalLog p h reflect))
      (he.mono fun _ hω n ↦ (hω n).symm)⟩
  intro a ha
  have hmax : ExactMaximum P (extendedTotal s (physicalLog p h reflect)) univ a := ha
  exact hlimit a (hmax.congr_ae he)

end Regular

end Asymptotics.NSBetaEndpointGlobal
end
