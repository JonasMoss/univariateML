module

public import Asymptotics.Intrinsic.Centering
public import Asymptotics.Intrinsic.ChartGaussian
import all Asymptotics.Intrinsic.Tangent
import all Asymptotics.Intrinsic.Variation
import Mathlib.MeasureTheory.Function.ConvergenceInMeasure

set_option linter.style.header false

/-! # A score frame from reachable square-root directions

## Deviations
The tangent space is finite dimensional and reach is two-sided.
The carrier can change. Statements about representatives are almost everywhere.
-/
@[expose] public section
open MeasureTheory RealInnerProductSpace Filter Topology Set Real InnerProductSpace
namespace Asymptotics.Intrinsic
variable {X : Type*} [MeasurableSpace X] {μ ν : Measure X} {p : X → ℝ}
    {Q : Set (X → ℝ)} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "L" => Lp ℝ 2 μ

/-- Both signs of a reachable direction are nonnegative off the truth support. -/
theorem zero_off_support (J : V →ₗᵢ[ℝ] L) (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hr : ∀ v : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J v‖ < δ) (v : V) :
    ∀ᵐ x ∂μ, p x = 0 → J v x = 0 := by
  have hn (u : V) : ∀ᵐ x ∂μ, p x = 0 → 0 ≤ J u x := by
    have hc : J u ∈ closure {z : L | ∀ᵐ x ∂μ, p x = 0 → 0 ≤ z x} := by
      rw [Metric.mem_closure_iff]
      intro δ hδ
      obtain ⟨n,q,hq',hd⟩ := (hr u δ hδ).exists
      refine ⟨scaled μ p n q, ?_, by rwa [dist_comm, dist_eq_norm]⟩
      change ∀ᵐ x ∂μ, p x = 0 → 0 ≤ (√(n:ℝ) • chord μ p q : L) x
      filter_upwards [Lp.coeFn_smul (√(n:ℝ)) (chord μ p q),
        chord_ae (hq p hp).1 (hq p hp).2 (hq q hq').1 (hq q hq').2] with x hs he hx
      rw [hs, Pi.smul_apply, smul_eq_mul, he, hx, sqrt_zero, sub_zero]
      positivity
    obtain ⟨z,hz,ht⟩ := mem_closure_iff_seq_limit.mp hc
    obtain ⟨k,_,hk⟩ := (tendstoInMeasure_of_tendsto_Lp ht).exists_seq_tendsto_ae
    have ha : ∀ᵐ x ∂μ, ∀ i, p x = 0 → 0 ≤ z (k i) x :=
      ae_all_iff.mpr fun i ↦ hz (k i)
    filter_upwards [ha,hk] with x hx ht' he
    exact ge_of_tendsto ht' (Eventually.of_forall fun i ↦ hx i he)
  filter_upwards [hn v,hn (-v),Lp.coeFn_neg (J v)] with x ha hb he hx
  rw [map_neg,he,Pi.neg_apply] at hb
  exact le_antisymm (neg_nonneg.mp (hb hx)) (ha hx)

/-- Invert the root weighting on a finite frame, setting 0/0 to zero. -/
theorem score_of_frame (J : V →ₗᵢ[ℝ] L) (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hz : ∀ v, ∀ᵐ x ∂μ, p x = 0 → J v x = 0) :
    ∃ s : X → V, Measurable s ∧ ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x)*⟪s x,v⟫ := by
  let b := EuclideanSpace.basisFun (Fin d) ℝ
  let s (x : X) : V := WithLp.toLp 2 fun i ↦ J (b i) x / √(p x)
  refine ⟨s,(WithLp.measurable_toLp 2 (Fin d → ℝ)).comp (Measurable.of_eval fun i ↦
    (Lp.stronglyMeasurable (J (b i))).measurable.div hp.sqrt),?_⟩
  intro v
  have he : J v = ∑ i, ⟪b i,v⟫ • J (b i) := by
    simpa only [map_sum,map_smul] using (congrArg J (b.sum_repr' v)).symm
  have hsum : ⇑(J v) =ᵐ[μ] fun x ↦ ∑ i, ⟪b i,v⟫ * J (b i) x := by
    rw [he]
    filter_upwards [Lp.coeFn_finsetSum Finset.univ (fun i ↦ ⟪b i,v⟫ • J (b i)),
      ae_all_iff.mpr (fun i ↦ Lp.coeFn_smul ⟪b i,v⟫ (J (b i)))] with x hx h
    rw [hx,Finset.sum_apply]
    exact Finset.sum_congr rfl (fun i _ ↦ h i)
  filter_upwards [hsum,ae_all_iff.mpr (fun i ↦ hz (b i))] with x hx h0
  rw [hx,← b.sum_inner_mul_inner,Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i _
  have hi : ⟪s x,b i⟫ = J (b i) x / √(p x) := by
    simp [b,s,EuclideanSpace.inner_single_right]
  rw [hi]
  by_cases ht : p x = 0
  · simp [ht,h0 i ht]
  have ht' := (sqrt_pos.mpr (lt_of_le_of_ne (hn x) (Ne.symm ht))).ne'
  field_simp

/-- An isometric representation already gives all second moments. -/
theorem gram_of_frame (J : V →ₗᵢ[ℝ] L) {s : X → V}
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (hs : Measurable s)
    (hj : ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x)*⟪s x,v⟫) :
    MemLp s 2 ν ∧ (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V := by
  have hmem (v : V) : MemLp (fun x ↦ ⟪s x,v⟫) 2 ν := by
    have hm : Continuous (fun y : V ↦ ⟪y,v⟫) := continuous_id.inner continuous_const
    apply (memLp_two_iff_integrable_sq (hm.measurable.comp hs).aestronglyMeasurable).mpr
    rw [hl,integrable_withDensity_iff_integrable_smul' hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    apply (Lp.memLp (J v)).integrable_sq.congr
    filter_upwards [hj v] with x hx
    simp only [Function.comp_apply,hx,mul_pow,sq_sqrt (hn _), ENNReal.toReal_ofReal (hn _),smul_eq_mul]
  have hmom : MemLp s 2 ν := by
    apply memLp_piLp_iff.mpr
    intro i
    simpa [EuclideanSpace.inner_single_right] using hmem (EuclideanSpace.single i 1)
  refine ⟨hmom,?_⟩
  have hint : Integrable (gram s) ν := by
    borelize (V →L[ℝ] V)
    have hh : Continuous (fun u : V ↦ rankOne ℝ u u) :=
      ((rankOne ℝ (E := V) (F := V)).continuous.comp continuous_id).clm_apply continuous_id
    apply (integrable_norm_iff (hh.measurable.comp hs).aestronglyMeasurable).mp
    simpa only [Function.comp_apply, norm_rankOne, sq] using
      (memLp_two_iff_integrable_sq_norm hmom.aestronglyMeasurable).mp hmom
  apply ContinuousLinearMap.ext
  intro u
  apply ext_inner_right ℝ
  intro v
  have hu : Integrable (fun x ↦ gram s x u) ν :=
    (ContinuousLinearMap.apply ℝ V u).integrable_comp hint
  rw [real_inner_comm, ContinuousLinearMap.integral_apply hint, ← integral_inner (𝕜:=ℝ) hu,
      ContinuousLinearMap.id_apply, ← J.inner_map_map u v, L2.inner_def, hl,
      integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  filter_upwards [hj u,hj v] with x hx hy
  simp only [gram,rankOne_apply,real_inner_smul_right,real_inner_comm v,Real.inner_apply,
           hx,hy, ENNReal.toReal_ofReal (hn _), smul_eq_mul]
  rw [mul_mul_mul_comm (√(p x)) _ (√(p x)), ← sq, sq_sqrt (hn x)]

/-- The entire score package follows from two-sided reach and normalization. -/
theorem frame_of_reach (J : V →ₗᵢ[ℝ] L)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hr : ∀ v : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J v‖ < δ) :
    ∃ s : X → V, Measurable s ∧ MemLp s 2 ν ∧
      (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V ∧
      (∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x)*⟪s x,v⟫) ∧
      (∀ u, (∫ x, ⟪s x,u⟫ ∂ν) = 0) := by
  have hz := zero_off_support J hp (fun q h ↦ ⟨(hq q h).2.1,(hq q h).2.2.1⟩) hr
  obtain ⟨s,hs,hj⟩ := score_of_frame J (hq p hp).1 (hq p hp).2.2.1 hz
  obtain ⟨hm,hi⟩ := gram_of_frame J hl (hq p hp).1 (hq p hp).2.2.1 hs hj
  exact ⟨s,hs,hm,hi,hj,centered_of_reach s J hl hp hq hj hr⟩

end Asymptotics.Intrinsic
