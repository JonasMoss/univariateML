module

public import Asymptotics.Families.FKMLJointAssembly
public import Asymptotics.Families.FKMLJointFlux
public import Asymptotics.Families.FKMLJointTrial
public import Asymptotics.Families.FKMLJointLog
public import Asymptotics.Families.FKMLJointInformation
import all Asymptotics.Families.FKMLJointAssembly
import all Asymptotics.Families.FKMLJointDerivative
import Asymptotics.Local.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform convergence of the fixed-endpoint score Jacobian

Use the strong law in the space of continuous functions on a compact
neighborhood of the shapes times the closed ball of directions.
The same Banach-valued integral supplies a uniformly continuous mean.

## Deviations
The deterministic derivative envelope and the information identity
are explicit hypotheses.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r : ℝ}

private theorem uniform_limit {K : Type*} [MetricSpace K] [CompactSpace K] [Nonempty K]
    (s : IIDSample P unitLaw) (f : ℝ → K → Pair)
    (hc : ∀ u, Continuous (f u)) (hm : ∀ k, Measurable (fun u ↦ f u k))
    {e : ℝ → ℝ} (hi : Integrable e unitLaw) (hb : ∀ u k, ‖f u k‖ ≤ e u)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ k l : K, dist k l < δ →
      ‖vec (empiricalMean s (fun u ↦ f u k) i.1 i.2) - vec (∫ u, f u l ∂unitLaw)‖ ≤ ε := by
  let v (u : ℝ) : C(K, Pair) := ⟨f u,hc u⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hm
  have hj : Integrable v unitLaw := hi.mono' hv.aestronglyMeasurable (ae_of_all _ fun u ↦ by
    have he := (norm_nonneg _).trans (hb u (Classical.choice inferInstance))
    exact (ContinuousMap.norm_le (v u) he).mpr (hb u))
  let M := ∫ u, v u ∂unitLaw
  have hconv : Consistent P (empiricalMean s v) M := by
    have := s.independent.isProbabilityMeasure
    apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae hv hj)
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun j _ ↦ hv.comp_aemeasurable
      (s.law j).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  obtain ⟨η,hη,he⟩ := Metric.uniformContinuous_iff.mp Assembly.embed.uniformContinuous ε hε
  obtain ⟨δ,hδ,hc'⟩ := Metric.uniformContinuous_iff.mp
    (CompactSpace.uniformContinuous_of_continuous M.continuous) _ (half_pos hη)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp (highProbability_tendsto hconv) _ (half_pos hη)]
    with i hi' k l hkl
  rw [← dist_eq_norm]
  apply le_of_lt
  apply he
  have h₁ : M l = ∫ u, f u l ∂unitLaw :=
    ((ContinuousMap.evalCLM ℝ l : C(K, Pair) →L[ℝ] Pair).integral_comp_comm hj).symm
  have h₂ : (empiricalMean s v i.1 i.2) k = empiricalMean s (fun u ↦ f u k) i.1 i.2 := by
    change (ContinuousMap.evalCLM ℝ k : C(K, Pair) →L[ℝ] Pair) (empiricalMean s v i.1 i.2) = _
    rw [empiricalMean,map_smul,map_sum]
    rfl
  rw [← h₁,← h₂]
  refine (dist_triangle _ (M k) _).trans_lt ((add_lt_add ?_ (hc' hkl)).trans_eq (add_halves η))
  rw [dist_eq_norm] at hi' ⊢
  exact (ContinuousMap.norm_coe_le_norm _ k).trans_lt hi'


private theorem mean_truth (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange) (v : Pair) :
    (∫ u, evalH t r ((t,r),v) u ∂unitLaw) = ∫ p, H t r p v ∂unitLaw := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hs : 0 < 1+t/r := by positivity
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have he : cdfGap t r (gap t r p) = p := gap_cdf_eq ht0 r hp
  simp only [evalH,trialProb,inside,ite_eq_left hp,mul_div_cancel_left₀ _ hs.ne',he]

private theorem envelope (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hle : ∀ {a b p : ℝ}, a ∈ ShapeRange → b ∈ ShapeRange → p ∈ Ioo (0 : ℝ) 1 →
      ∀ {v : Pair}, ‖v‖ ≤ 1 → ‖H a b p v‖ ≤ 50000 * L p ^ 2)
    {x : Pair × Pair} (ha : x.1.1 ∈ ShapeRange) (hb : x.1.2 ∈ ShapeRange)
    (hv : ‖x.2‖ ≤ 1) (u : ℝ) :
    ‖evalH t r x u‖ ≤ (50000 * 65^2) * L (inside u) ^ 2 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < x.1.1 := by linarith [ha.1]
  have hb0 : 0 < x.1.2 := by linarith [hb.1]
  have hp := (trial_eq ha0 hb0 (by positivity : 0 < 1+t/r)
    (gap_inside ht0 hr0 (inside_mem u))).1
  refine (hle ha hb hp hv).trans ?_
  rw [mul_assoc,← mul_pow]
  refine mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (L_pos _).le ?_ 2) (by norm_num)
  have hh := unshifted_log_bound ht hr ha hb (inside_mem u)
  unfold L
  dsimp only at hh
  linarith [abs_nonneg (log (inside u)),abs_nonneg (log (1-inside u))]

theorem hessian_control_wide (s : IIDSample P unitLaw) (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hle : ∀ {a b p : ℝ}, a ∈ ShapeRange → b ∈ ShapeRange → p ∈ Ioo (0 : ℝ) 1 →
      ∀ {v : Pair}, ‖v‖ ≤ 1 → ‖H a b p v‖ ≤ 50000 * L p ^ 2)
    (hmean : ∀ v : Pair, ‖v‖ ≤ 1 → vec (∫ p, H t r p v ∂unitLaw) =
      -Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r) (vec v)) : HessianControl s t r := by
  intro ε hε
  obtain ⟨d,hd,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    ((isOpen_Ioo.prod isOpen_Ioo).mem_nhds (show (t,r) ∈ ShapeRange ×ˢ ShapeRange from ⟨ht,hr⟩))
  let K := Metric.closedBall (t,r) d ×ˢ Metric.closedBall (0 : Pair) 1
  have hK : IsCompact K := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let _ : Nonempty K := ⟨⟨((t,r),0),Metric.mem_closedBall_self hd.le,
    Metric.mem_closedBall_self zero_le_one⟩⟩
  let f (u : ℝ) (k : K) := evalH t r k u
  have hc (u : ℝ) : Continuous (f u) := by
    apply continuous_iff_continuousAt.mpr
    intro k
    exact (evalH_cont ht hr (x := k.val) (hsub k.property.1).1 (hsub k.property.1).2 u).comp
      continuous_subtype_val.continuousAt
  have hm (k : K) : Measurable (fun u ↦ f u k) :=
    evalH_measurable ht hr (x := k.val) (hsub k.property.1).1 (hsub k.property.1).2
  have hi : Integrable (fun u ↦ (50000 * 65^2) * L (inside u) ^ 2) unitLaw :=
    (inside_law.integrable_comp L_integrable).const_mul _
  have hb (u : ℝ) (k : K) : ‖f u k‖ ≤ (50000 * 65^2) * L (inside u) ^ 2 :=
    envelope ht hr hle (x := k.val) (hsub k.property.1).1 (hsub k.property.1).2
      (by simpa [Metric.mem_closedBall] using k.property.2) u
  obtain ⟨δ,hδ,he⟩ := uniform_limit s f hc hm hi hb hε
  refine ⟨min d δ,lt_min hd hδ,?_⟩
  filter_upwards [he] with i hi' a b hab v hv
  have hv' : v ∈ Metric.closedBall (0 : Pair) 1 := by simpa [Metric.mem_closedBall] using hv
  let k : K := ⟨((a,b),v),(lt_min_iff.mp hab).1.le,hv'⟩
  let l : K := ⟨((t,r),v),Metric.mem_closedBall_self hd.le,hv'⟩
  have hkl : dist k l < δ := by
    change dist ((a,b),v) ((t,r),v) < δ
    rw [Prod.dist_eq,dist_self]
    exact max_lt (lt_min_iff.mp hab).2 hδ
  have heq : vec (∫ u, f u l ∂unitLaw) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r) (vec v) :=
    (congrArg vec (mean_truth ht hr v)).trans (hmean v hv)
  have hh := hi' k l hkl
  rw [heq,sub_neg_eq_add] at hh
  exact hh

theorem hessian_control (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hle : ∀ {a b p : ℝ}, a ∈ ShapeRange → b ∈ ShapeRange → p ∈ Ioo (0 : ℝ) 1 →
      ∀ {v : Pair}, ‖v‖ ≤ 1 → ‖H a b p v‖ ≤ 50000 * L p ^ 2)
    (hmean : ∀ v : Pair, ‖v‖ ≤ 1 → vec (∫ p, H t r p v ∂unitLaw) =
      -Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r) (vec v)) : HessianControl s t r :=
  hessian_control_wide s (inShapeRange ht) (inShapeRange hr) hle hmean

end Asymptotics.FKMLJoint
