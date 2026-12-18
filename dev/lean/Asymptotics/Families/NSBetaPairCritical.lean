module

public import Asymptotics.Families.NSBetaPairFractionalLaw

set_option linter.style.header false

/-!
# Joint beta fits with a critical endpoint

At shape two a quadratic centered at the normalized score approximates
the one-sided contrast. Its clearance, radius and curvature can be chosen
before specifying the approximation error. This lets the same global
comparison handle critical and fractional endpoints in either order.

## Deviations

The observations are standardized to (0,1) and both shapes are fixed.
For mixed pairs this module proves localization and measurable attainment.
A joint distribution for the two oracles is a separate input.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaPairCritical
open NSBetaPairFractional NSBetaCriticalJoint NSBetaMixedContrast
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)
local notation "r" => Endpoint.criticalRate
local notation "V" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a b : ℝ}

noncomputable def center (s : IIDSample P (betaMeasure 2 b)) (n : ℕ) (w : Ω) :=
  endpointScore !₂[2,b] s n w / coefficient !₂[2,b]

omit [IsProbabilityMeasure P] in
/-- A tight quadratic center, clearance and a uniform one-sided expansion
suffice for a peak at either Gaussian scale. -/
theorem quadratic_ready (s : IIDSample P (betaMeasure a b))
    {R : ℕ → ℝ} (hR : Tendsto R atTop atTop)
    {score : ℕ → Ω → ℝ} {J : ℝ} (hc : 0 < J)
    (htight : BoundedInProbability P (fun n w ↦ score n w / J))
    (hclear : ∀ K : ℝ, 0 < K → Tendsto
      (fun n ↦ P {w | ∃ i : Fin n, s.obs i w ≤ K/R n}) atTop (𝓝 0))
    (hexp : ∀ M ε : ℝ, 0 < M → 0 < ε →
      Tendsto (fun n ↦ P {w | ∃ v : ℝ, |v| ≤ M ∧
        ε ≤ |contrast (fun i : Fin n ↦ s.obs i w) a b (v/R n) 0 -
          contrast (fun i : Fin n ↦ s.obs i w) a b 0 0 -
          score n w*v + J*v^2/2|}) atTop (𝓝 0)) :
    Ready s R (fun n w ↦ score n w / J) := by
  intro η hη
  have hη2 : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0 < η/2/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨M,hM,ht⟩ := htight (η/2) hη2
  have hM' : 0 < M+1 := by positivity
  refine ⟨M,hM,1,one_pos,J / 2,by positivity,fun δ hδ ↦ ?_⟩
  have he := hexp (M+1) δ hM' hδ
  filter_upwards [ht,(hclear (M+1) hM').eventually (Iio_mem_nhds hη4),
    he.eventually (Iio_mem_nhds hη4),
    hR.eventually (eventually_gt_atTop 0)] with n hn hl hu hr
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add hn ((measure_union_le _ _).trans_lt
      ((ENNReal.add_lt_add hl hu).trans_le (ENNReal.add_halves _).le))).trans_le
      (ENNReal.add_halves _).le))
  intro w hw
  by_contra h
  have hx : |score n w / J| ≤ M := by
    rw [← Real.norm_eq_abs]
    exact le_of_not_gt fun h' ↦ h (Or.inl h')
  have hbnd (u : ℝ) (hu : |u - score n w / J| ≤ 1) : |u| ≤ M+1 := by
    have H := abs_add_le (u - score n w / J) (score n w / J)
    rw [sub_add_cancel] at H
    linarith
  let d : Fin n → ℝ := fun i ↦ s.obs i w
  let f (u : ℝ) := contrast d a b 0 0 + score n w * u - J * u^2/2
  apply hw
  refine ⟨f,⟨hx,?_,?_⟩,?_⟩
  · intro u hu i
    have hh : (M+1)/R n < s.obs i w :=
      lt_of_not_ge fun h' ↦ h (Or.inr (Or.inl ⟨i,h'⟩))
    have hlower : -(u / R n) ≤ (M+1)/R n := by
      rw [← neg_div]
      exact div_le_div_of_nonneg_right ((neg_le_abs u).trans (hbnd u hu)) hr.le
    exact neg_lt_iff_pos_add.mp (hlower.trans_lt hh)
  · intro u _
    unfold f
    apply le_of_eq
    field_simp
    ring
  · intro u hu
    have H : |contrast d a b (u/R n) 0 - contrast d a b 0 0 -
        score n w*u + J*u^2/2| < δ :=
      lt_of_not_ge fun h' ↦ h (Or.inr (Or.inr ⟨u,hbnd u hu,h'⟩))
    unfold f
    convert H.le using 2
    ring

theorem critical_ready (hb : 0 < b) (s : IIDSample P (betaMeasure 2 b)) :
    Ready s r (center s) := by
  let p : V := !₂[2,b]
  have h2 : (0:ℝ) < 2 := by norm_num
  let := isProbabilityMeasureBeta h2 hb
  have hc : 0 < coefficient p := coefficient_pos (p := p) h2 hb
  refine quadratic_ready s Endpoint.criticalRate_atTop (score := endpointScore p s) hc
    (boundedInProbability_of_limit
      ((NSBetaCriticalFit.oracle_limit (p := p) rfl hb (Function.Embedding.refl (Fin 2)) s
        ).continuous_comp continuous_fst)) ?_ (uniform_endpoint (p := p) rfl hb s)
  exact fun K hK ↦ (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    (Edge.Gaussian.critical_clearance (NSBetaEdge.edge h2 hb).1 s K hK)

theorem fractional_critical (ha : 1 < a) (ha2 : a < 2)
    (s : IIDSample P (betaMeasure a 2)) :
    Located s (NSBetaFractionalClearance.rate a 2) r (fun n w ↦
      (anchor s n w,center (reflect (zero_lt_one.trans ha) (by norm_num) s) n w)) := by
  have ha0 := zero_lt_one.trans ha
  have h2 : (0:ℝ) < 2 := by norm_num
  exact fun _ hε ↦ mixed_localization ha (by norm_num) s _ (reflect_obs ha0 h2 s)
    (Edge.scale_tendsto (NSBetaEdge.edge ha0 h2).1) Endpoint.criticalRate_atTop
    (product_small (NSBetaFractionalJoint.sqrt_ratio ha0 h2 ha2)
      Endpoint.GPDJoint.critical_sqrt_ratio)
    (fractional_ready ha ha2 h2 s) (critical_ready ha0 _) hε

theorem critical_fractional (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure 2 b)) :
    Located s r (NSBetaFractionalClearance.rate b 2) (fun n w ↦
      (center s n w,anchor (reflect (by norm_num) (zero_lt_one.trans hb) s) n w)) := by
  have hb0 := zero_lt_one.trans hb
  have h2 : (0:ℝ) < 2 := by norm_num
  exact fun _ hε ↦ mixed_localization (by norm_num) hb s _ (reflect_obs h2 hb0 s)
    Endpoint.criticalRate_atTop (Edge.scale_tendsto (NSBetaEdge.edge hb0 h2).1)
    (product_small Endpoint.GPDJoint.critical_sqrt_ratio
      (NSBetaFractionalJoint.sqrt_ratio hb0 h2 hb2))
    (critical_ready hb0 s) (fractional_ready hb hb2 h2 _) hε

open NSBetaTwoCriticalScores NSBetaTwoCriticalJoint in
theorem both_located (s : IIDSample P (betaMeasure 2 2)) :
    Located s r r (fun n w ↦ (center s n w,center (reflectSample s) n w)) :=
  fun _ hε ↦ mixed_localization (by norm_num) (by norm_num) s _ (reflectSample_obs s)
    Endpoint.criticalRate_atTop Endpoint.criticalRate_atTop
    (product_small Endpoint.GPDJoint.critical_sqrt_ratio Endpoint.GPDJoint.critical_sqrt_ratio)
    (critical_ready (by norm_num) s) (critical_ready (by norm_num) _) hε

open NSBetaTwoCriticalScores NSBetaTwoCriticalJoint in
/-- At Beta(2,2) the two global outward errors, each scaled by
√(n log n), converge to independent centered normals. -/
theorem both_limit (s : IIDSample P (betaMeasure 2 2))
    {m : EstimatorSequence Ω (ℝ × ℝ)} (hm : ExactAt s r r m) :
    let G := gaussianReal 0 NSBetaTwoCriticalScores.coefficient⁻¹.toNNReal
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P) (G.prod G) := by
  intro G
  let e := Function.Embedding.refl (Fin 2)
  let N := multivariateGaussian 0 (NSBetaMixedScores.freeInfo truth e)⁻¹
  let T : ℝ × ℝ × V → ℝ × ℝ := Prod.map id Prod.fst
  have H := (oracle_limit s e).continuous_comp
    (show Continuous T from continuous_id.prodMap continuous_fst)
  have H' : TendstoInDistribution (fun n ↦ T ∘ oracle s e n) atTop id
      (fun _ ↦ P) (G.prod G) := by
    have he : (⟨(G.prod (G.prod N)).map (T ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
        ⟨(G.prod G).map id,inferInstance⟩ := by
      apply Subtype.ext
      change (G.prod (G.prod N)).map (T ∘ id) = (G.prod G).map id
      rw [Function.comp_id,show T = Prod.map id Prod.fst from rfl,
        ← Measure.map_prod_map _ _ measurable_id measurable_fst,
        Measure.map_id,Measure.map_fst_prod,measure_univ,one_smul,Measure.map_id]
    exact ⟨H.forall_aemeasurable,aemeasurable_id,he ▸ H.tendsto⟩
  refine (both_located s).transfer (H'.congr ?_ EventuallyEq.rfl) hm
  intro n
  filter_upwards with w
  have hh := rows_eq s n w
  simp only [Function.comp_apply,T,oracle,Prod.map_apply,id_eq,hh.1,hh.2]
  rfl

end Asymptotics.NSBetaPairCritical
end
