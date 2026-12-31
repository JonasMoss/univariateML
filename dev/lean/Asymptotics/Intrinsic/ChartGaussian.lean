module

public import Asymptotics.Intrinsic.FirstChart
import all Asymptotics.Intrinsic.Variation
import all Asymptotics.Intrinsic.Drift
import Mathlib.Analysis.InnerProductSpace.Adjoint

set_option linter.style.header false

/-! # Gaussian limits from a first-order chart

## Deviations

The caller supplies a centered isotropic score and an invertible linear
change of coordinates. Complexity, fit comparison and consistency are
separate inputs. The tangent frame and projection are constructed here.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace InnerProductSpace
namespace Asymptotics.Intrinsic
variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {μ ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]
    {p : X → ℝ} {Q : Set (X → ℝ)} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {s : X → EuclideanSpace ℝ (Fin d)}

/-- Embed whitened directions into L² of the reference measure. -/
theorem scoreFrame (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V) :
    ∃ J : V →ₗᵢ[ℝ] Lp ℝ 2 μ, ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x) * ⟪s x, v⟫ := by
  let F (v : V) (x : X) := √(p x) * ⟪s x, v⟫
  have hm (v : V) : MemLp (F v) 2 μ := by
    have hcont : Continuous (fun y : V ↦ ⟪y,v⟫) := continuous_id.inner continuous_const
    have hi : MemLp (fun x ↦ ⟪s x,v⟫) 2 ν :=
      (hmom.norm.mul_const ‖v‖).mono' (hcont.measurable.comp hs).aestronglyMeasurable
        (ae_of_all _ fun x ↦ abs_real_inner_le_norm _ _)
    have hi' := hi.integrable_sq
    rw [hl,integrable_withDensity_iff_integrable_smul' hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi'
    apply (memLp_two_iff_integrable_sq
      (hp.sqrt.mul (hcont.measurable.comp hs)).aestronglyMeasurable).mpr
    simpa only [Function.comp_apply,Pi.mul_apply,mul_pow,sq_sqrt (hn _),
      ENNReal.toReal_ofReal (hn _),
      smul_eq_mul] using hi'
  let j (v : V) := (hm v).toLp (F v)
  have hj (v : V) : ⇑(j v) =ᵐ[μ] F v := (hm v).coeFn_toLp
  let J : V →ₗ[ℝ] Lp ℝ 2 μ :=
    { toFun := j
      map_add' := by
        intro u v
        apply Lp.ext
        filter_upwards [hj (u+v),Lp.coeFn_add (j u) (j v),hj u,hj v] with x ha hb hc hd
        simp only [ha,hb,Pi.add_apply,hc,hd,F,inner_add_right,mul_add]
      map_smul' := by
        intro t v
        apply Lp.ext
        filter_upwards [hj (t • v),Lp.coeFn_smul t (j v),hj v] with x ha hb hc
        simp only [RingHom.id_apply,ha,hb,Pi.smul_apply,hc,F,real_inner_smul_right,smul_eq_mul]
        ring }
  have hint : Integrable (gram s) ν := by
    borelize (V →L[ℝ] V)
    have hh : Continuous (fun u : V ↦ rankOne ℝ u u) :=
      ((rankOne ℝ (E := V) (F := V)).continuous.comp continuous_id).clm_apply continuous_id
    apply (integrable_norm_iff (hh.measurable.comp hs).aestronglyMeasurable).mp
    simpa only [Function.comp_apply, norm_rankOne, sq] using
      (memLp_two_iff_integrable_sq_norm hmom.aestronglyMeasurable).mp hmom
  have he (v : V) : ‖J v‖ = ‖v‖ := by
    have hu : Integrable (fun x ↦ gram s x v) ν :=
      (ContinuousLinearMap.apply ℝ V v).integrable_comp hint
    have he := integral_inner (𝕜 := ℝ) hu v
    rw [← ContinuousLinearMap.integral_apply hint,hiso] at he
    simp only [gram,rankOne_apply,real_inner_smul_right,real_inner_comm v,← sq,
      ContinuousLinearMap.id_apply,real_inner_self_eq_norm_sq] at he
    rw [hl,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at he
    apply (sq_eq_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
    rw [norm_sq_integral,← he]
    apply integral_congr_ae
    filter_upwards [hj v] with x hx
    change (j v x)^2 = _
    simp only [hx,real_inner_comm v,F,mul_pow,sq_sqrt (hn _),smul_eq_mul,
      ENNReal.toReal_ofReal (hn _)]
  exact ⟨⟨J,he⟩,hj⟩

variable [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]

theorem FirstChart.gaussian_of_complexity [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    {f : E → X → ℝ} (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x) * ⟪s x, v⟫)
    (H : FirstChart μ p Q f (J.toContinuousLinearMap.comp B.toContinuousLinearMap)
      (fun x ↦ √(p x) • (innerSL ℝ (s x)).comp B.toContinuousLinearMap))
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V)
    (S : IIDSample P ν)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (h : RootComplexity μ ν p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  let C := J.toContinuousLinearMap.adjoint
  let a (q : X → ℝ) := C (chord μ p q)
  let ev (x : X) := √(p x) • (innerSL ℝ (s x)).comp C
  let T := LinearMap.range J.toLinearMap
  have ha (q : X → ℝ) : J (a q) = T.starProjection (chord μ p q) := by
    symm
    apply Submodule.eq_starProjection_of_mem_of_inner_eq_zero (show J (a q) ∈ T from ⟨_,rfl⟩)
    rintro _ ⟨v,rfl⟩
    change ⟪chord μ p q - J (a q),J v⟫ = 0
    rw [inner_sub_left,J.inner_map_map]
    exact sub_eq_zero.mpr (ContinuousLinearMap.adjoint_inner_left J.toContinuousLinearMap v _).symm
  have hi : Function.Injective (J.toContinuousLinearMap.comp B.toContinuousLinearMap) :=
    J.injective.comp B.injective
  have hq' (q) (hq'' : q ∈ Q) := And.intro (hq q hq'').2.1 (hq q hq'').2.2.1
  have he (v : V) : C (J v) = v := DFunLike.congr_fun J.adjoint_comp_self v
  have ht : PointwiseTangent μ p Q (tangentValue p s a) := by
    apply H.pointwise hq' ev hi
    filter_upwards [] with x
    ext y
    simp [ev,smul_apply,he]
  have hd : RootDense μ p Q (tangentValue p s a) := H.dense hq' ev
  refine ht.gaussian_of_complexity (T:=T) (H.rootBound hq' hi) hd hl hq
    hs hmom hiso ?_ S H.truth J hc ?_
    (fun v ↦ ⟨v,rfl⟩) (fun q _ ↦ ha q) h hcons hf hm
  · intro q _
    rw [← ha q]
    exact hj (a q)
  · intro u δ hδ
    simpa only [ContinuousLinearMap.comp_apply,ContinuousLinearEquiv.coe_coe,
      B.apply_symm_apply,LinearIsometry.coe_toContinuousLinearMap] using
      H.reach hq' (B.symm u) δ hδ

theorem FirstChart.gaussian [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    {f : E → X → ℝ} (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ v, ⇑(J v) =ᵐ[μ] fun x ↦ √(p x) * ⟪s x, v⟫)
    (H : FirstChart μ p Q f (J.toContinuousLinearMap.comp B.toContinuousLinearMap)
      (fun x ↦ √(p x) • (innerSL ℝ (s x)).comp B.toContinuousLinearMap))
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V)
    (S : IIDSample P ν)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (h : LocalVC μ p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) :=
  FirstChart.gaussian_of_complexity B J hj H hl hq hs hmom hiso S hc h.complexity hcons hf hm

end Asymptotics.Intrinsic
end
