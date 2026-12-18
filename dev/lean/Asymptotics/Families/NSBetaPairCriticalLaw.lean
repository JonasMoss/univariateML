module

public import Asymptotics.Families.NSBetaPairCritical
public import Asymptotics.Families.SupportRareRows

set_option linter.style.header false

/-!
# Independent Poisson and Gaussian limits for the global beta fit

The opposite critical score has infinite variance. On the fractional
edge window its inverse-distance term is bounded by two. The resulting
product law for the one-sided oracles transfers to every exact fit.

## Deviations

Both endpoints are free on standardized support (0,1). One held shape
is in (1,2), the other is two. The laws concern scaled outward errors.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaPairCritical
open NSBetaPairFractional NSBetaCriticalJoint Endpoint
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)
local notation "r" => Endpoint.criticalRate
local notation "V" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a : ℝ}

noncomputable def normal (a : ℝ) :=
  gaussianReal 0 (coefficient !₂[2,a])⁻¹.toNNReal

instance (a : ℝ) : IsProbabilityMeasure (normal a) := by unfold normal; infer_instance

theorem center_limit (ha : 0 < a) (t : IIDSample P (betaMeasure 2 a)) :
    TendstoInDistribution (center t) atTop id (fun _ ↦ P) (normal a) := by
  let p : V := !₂[2,a]
  let e := Function.Embedding.refl (Fin 2)
  let N := multivariateGaussian 0 (NSBetaMixedScores.freeInfo p e)⁻¹
  have H := (NSBetaCriticalFit.oracle_limit (p := p) rfl ha e t).continuous_comp continuous_fst
  have he : (⟨((normal a).prod N).map (Prod.fst ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(normal a).map id,inferInstance⟩ := by
    apply Subtype.ext
    change ((normal a).prod N).map (Prod.fst ∘ id) = (normal a).map id
    rw [Function.comp_id,Measure.map_fst_prod,measure_univ,one_smul,Measure.map_id]
  exact ⟨H.forall_aemeasurable,aemeasurable_id,he ▸ H.tendsto⟩

theorem oracle_pair_limit (ha : 1 < a) (ha2 : a < 2)
    (s : IIDSample P (betaMeasure a 2)) (t : IIDSample P (betaMeasure 2 a))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    let := poissonLaw_probability a
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    TendstoInDistribution (fun n w ↦ (anchor s n w,center t n w)) atTop id (fun _ ↦ P)
      (((poissonLaw a).map (poissonRoot a)).prod (normal a)) := by
  intro hQ hL
  have ha0 := zero_lt_one.trans ha
  have h2 : (0:ℝ) < 2 := by norm_num
  let := isProbabilityMeasureBeta ha0 h2
  let p : V := !₂[2,a]
  let J := coefficient p
  let C := ((2:ℝ)+a-1)/(2-1)
  let f (x : ℝ) := (1-x)⁻¹ - C
  let k (n : ℕ) := √(n:ℝ) / r n / J
  let G (n : ℕ) (x : ℝ) := k n * f x
  have hf : Measurable f := by unfold f; fun_prop
  have hb (x : ℝ) (hx : x ≤ 1/2) : |f x| ≤ 2 + |C| := by
    have h : 0 < 1-x := by linarith
    have h' : (1-x)⁻¹ ≤ 2 := (inv_le_iff_one_le_mul₀ h).mpr (by linarith)
    apply (abs_sub _ _).trans
    rw [abs_of_pos (inv_pos.mpr h)]
    exact add_le_add_left h' _
  have hk := Endpoint.GPDJoint.critical_sqrt_ratio.div_const J
  have hrare := SupportMixed.rareRows_of_bound (NSBetaEdge.edge ha0 h2).1 hf
    (by norm_num : (0:ℝ) < 1/2) hb hk
  have he (n : ℕ) (w : Ω) : normalizedScore s (G n) n w = center t n w := by
    change (√(n:ℝ))⁻¹ * (∑ i ∈ Finset.range n, k n * f (s.obs i w)) =
      ((∑ i ∈ Finset.range n, ((t.obs i w)⁻¹-C)) / r n) / J
    simp_rw [ht,← Finset.mul_sum]
    by_cases hn : n = 0
    · simp [hn]
    have hs : 0 < √(n:ℝ) := by positivity
    unfold k f
    field_simp
  have hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n)
      atTop id (fun _ ↦ P) (normal a) :=
    (center_limit ha0 t).congr (fun n ↦ ae_of_all _ fun w ↦ (he n w).symm) EventuallyEq.rfl
  have H := NSBetaMixedScores.fractional_fit_rows_joint ha ha2 h2 s G
    (fun n ↦ measurable_const.mul hf) hrare hclt
  exact H.congr (fun n ↦ ae_of_all _ fun w ↦ congrArg (Prod.mk (anchor s n w)) (he n w))
    EventuallyEq.rfl

theorem fractional_critical_limit (ha : 1 < a) (ha2 : a < 2)
    (s : IIDSample P (betaMeasure a 2)) {m : EstimatorSequence Ω (ℝ × ℝ)}
    (hm : ExactAt s (NSBetaFractionalClearance.rate a 2) r m) :
    let := poissonLaw_probability a
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P)
      (((poissonLaw a).map (poissonRoot a)).prod (normal a)) := by
  intro hQ hL
  exact (fractional_critical ha ha2 s).transfer
    (oracle_pair_limit ha ha2 s _ (reflect_obs (zero_lt_one.trans ha) (by norm_num) s)) hm

theorem critical_fractional_limit (ha : 1 < a) (ha2 : a < 2)
    (s : IIDSample P (betaMeasure 2 a)) {m : EstimatorSequence Ω (ℝ × ℝ)}
    (hm : ExactAt s r (NSBetaFractionalClearance.rate a 2) m) :
    let := poissonLaw_probability a
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P)
      ((normal a).prod ((poissonLaw a).map (poissonRoot a))) := by
  intro hQ hL
  let t := reflect (by norm_num) (zero_lt_one.trans ha) s
  have href (i : ℕ) (w : Ω) : s.obs i w = 1 - t.obs i w := by
    unfold t
    rw [reflect_obs,sub_sub_cancel]
  have H := (oracle_pair_limit ha ha2 t s href).continuous_comp continuous_swap
  let L := (poissonLaw a).map (poissonRoot a)
  have he : (⟨(L.prod (normal a)).map (Prod.swap ∘ id),inferInstance⟩ :
      ProbabilityMeasure (ℝ × ℝ)) = ⟨((normal a).prod L).map id,inferInstance⟩ := by
    apply Subtype.ext
    change (L.prod (normal a)).map (Prod.swap ∘ id) = ((normal a).prod L).map id
    rw [Function.comp_id,Measure.prod_swap,Measure.map_id]
  exact (critical_fractional ha ha2 s).transfer
    ⟨H.forall_aemeasurable,aemeasurable_id,he ▸ H.tendsto⟩ hm

end Asymptotics.NSBetaPairCritical
end
