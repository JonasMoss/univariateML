module

public import Asymptotics.Families.HuberTailVector
public import Asymptotics.Families.RateupCompactCusp
import all Asymptotics.Families.RateupCompactCusp
import all Asymptotics.Chaining.CuspChaining

set_option linter.style.header false

/-! # Functional Gaussian limits for unbounded iid contributions

Combine the signed Lyapunov argument with the same covering and
increment assumptions as the compact cusp theorem. The third moment
condition is pointwise in the index, including singular projections.

## Deviations

The paths are anchored and continuous. Tightness uses second moments
of increments against a power of the distance on a compact index set.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RareProjection
open Chaining Cusp RateupCompactCusp

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [MetricSpace T] [CompactSpace T] [DecidableEq T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

theorem functional_limit (sample : IIDSample P ν) (D : ℕ → T → X → ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x, D n t x ∂ν))
    (t₀ : T) (hzero : ∀ n x, D n t₀ x = 0)
    {c : ℝ≥0∞} (hc : c < ∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0 < d) (hq : d < q) (M : ℝ≥0)
    (hinc : ∀ (n : ℕ) s t, (n : ℝ) * (∫ x, (D n s x - D n t x) ^ 2 ∂ν)
      ≤ (M : ℝ) * dist s t ^ q)
    (C : T → T → ℝ)
    (hsmall : ∀ t, Small ν (fun n x ↦ D n t x - ∫ z, D n t z ∂ν))
    (hlim : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x,
      (D n s x - ∫ z,D n s z ∂ν) * (D n t x - ∫ z,D n t z ∂ν) ∂ν) atTop (𝓝 (C s t))) :
    ∃ Q : ProbabilityMeasure C(T, ℝ),
      TendstoInDistribution (centeredPath sample D hobs hmean) atTop id (fun _ ↦ P)
        (Q : Measure C(T, ℝ)) ∧
      ∀ I : Finset T, (Q : Measure C(T, ℝ)).map (fun f : C(T, ℝ) ↦ I.restrict (f : T → ℝ)) =
        RateupGaussianProcess.gaussianMarginal C I := by
  let F (n : ℕ) (t : T) (x : X) := D n t x - ∫ z,D n t z ∂ν
  have hF2 (n t) : MemLp (F n t) 2 ν := (h2 n t).sub (memLp_const _)
  have hF0 (n t) : (∫ x,F n t x ∂ν) = 0 := by
    unfold F
    rw [integral_sub ((h2 n t).integrable (by norm_num)) (integrable_const _)]
    simp
  have hC := RateupGaussianProcess.kernel_posSemidef_of_moments F hF2 C hlim
  let G := centeredPath sample D hobs hmean
  have hGm := centeredPath_aemeasurable sample D hm hobs hmean
  have hG0 (n : ℕ) (w : Ω) : G n w t₀=0 := by simp [G,centeredPath,hzero]
  have hK (n : ℕ) : IsAEKolmogorovProcess (fun t w ↦ G n w t) P 2 q M := by
    let f (t : T) (x : X) := sqrt (n : ℝ) * D n t x
    have hf (t : T) : Measurable (f t) := (hm n t).const_mul _
    have hF (t : T) : MemLp (f t) 2 ν := (h2 n t).const_mul _
    have hi (s t : T) : (∫ x,(f s x-f t x)^2 ∂ν)≤(M:ℝ)*dist s t^q := by
      have he (x : X) : (f s x - f t x) ^ 2 =
          (n : ℝ) * (D n s x - D n t x) ^ 2 := by
        dsimp [f]
        rw [← mul_sub,mul_pow,sq_sqrt (Nat.cast_nonneg _)]
      simp_rw [he,integral_const_mul]
      exact hinc n s t
    have h : IsAEKolmogorovProcess (empiricalProcess sample f n) P 2 q M := by
      simpa only [Nat.cast_ofNat, kolmogorovConst_two, one_mul] using
        empiricalProcess_kolmogorov (p := 2) (by decide) sample f hf hF M (hd.trans hq) hi n
    have he : (fun t w ↦ G n w t)=empiricalProcess sample f n := by
      ext t w
      by_cases hn : n=0
      · subst n; simp [G,centeredPath,empiricalProcess,normalizedScore]
      have hs : 0<sqrt (n:ℝ) := sqrt_pos.2 (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))
      simp only [G,centeredPath,ContinuousMap.coe_mk,empiricalProcess,normalizedScore,
        f, integral_const_mul,smul_eq_mul]
      simp_rw [← mul_sub, ← Finset.mul_sum, ← mul_assoc,
        inv_mul_cancel₀ hs.ne', one_mul]
    rwa [he]
  have ht := RateupFunctionalLimit.anchored_kolmogorov_tight t₀ G hGm hG0 hc hcov hd hq M hK
  let μ (n : ℕ) : ProbabilityMeasure C(T,ℝ) := ⟨P.map (G n),inferInstance⟩
  let γ (I : Finset T) : ProbabilityMeasure (I→ℝ) :=
    ⟨RateupGaussianProcess.gaussianMarginal C I,inferInstance⟩
  have hγ (I : Finset T) :
      Tendsto (fun n ↦ (μ n).map (fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ))) atTop (𝓝 (γ I)) := by
    have h := vector_limit sample (fun n (t : I) ↦ F n t) (fun t ↦ hsmall t)
      (fun n t ↦ hF2 n t) (fun n t ↦ hF0 n t) (fun (s t : I) ↦ C s t)
      (hC I) (fun s t ↦ hlim s t)
    have H := h.continuous_comp (g:=fun x : EuclideanSpace ℝ I ↦ WithLp.ofLp x)
      (PiLp.continuous_ofLp 2 _)
    have he (n : ℕ) : (μ n).map (fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ)) =
        ⟨P.map (fun w ↦ I.restrict (G n w : T→ℝ)),inferInstance⟩ := by
      apply Subtype.ext
      change (P.map (G n)).map _ = _
      rw [AEMeasurable.map_map_of_aemeasurable
        (by exact (continuous_pi fun t : I ↦ continuous_eval_const (t:T)).measurable.aemeasurable)
        (hGm n)]
      rfl
    simp_rw [he]
    have HH := H.tendsto
    change Tendsto (β:=ProbabilityMeasure (I→ℝ)) (fun n ↦
      (⟨P.map (fun w ↦ I.restrict (G n w : T→ℝ)),inferInstance⟩ : ProbabilityMeasure (I→ℝ)))
      atTop (𝓝 (γ I)) at HH
    exact HH
  obtain ⟨Q,hQ,hF⟩ := RateupFunctionalLimit.compact_functional_limit μ ht γ hγ
  refine ⟨Q,⟨hGm,aemeasurable_id,?_⟩,hF⟩
  have hQ' : (⟨(Q : Measure C(T,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(T,ℝ))=Q := by
    apply Subtype.ext; simp
  rw [hQ']
  exact hQ

end Asymptotics.RareProjection
end
