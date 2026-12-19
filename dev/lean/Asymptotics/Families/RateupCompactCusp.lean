module

public import Asymptotics.Families.RateupFunctionalLimit
public import Asymptotics.Families.RateupFiniteVector
import all Asymptotics.Families.RateupGaussianProcess
public import Asymptotics.Cusp.DeterministicUniform
import all Asymptotics.Chaining.CuspChaining
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupCompactCusp
open Chaining Cusp

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [MetricSpace T] [CompactSpace T] [DecidableEq T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A centered local contrast, written as a continuous path. -/
noncomputable def centeredPath (sample : IIDSample P ν) (D : ℕ→T→X→ℝ)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x,D n t x ∂ν)) (n : ℕ) (w : Ω) : C(T,ℝ) :=
  ⟨fun t ↦ ∑ i ∈ Finset.range n, (D n t (sample.obs i w)-∫ x,D n t x ∂ν),
    continuous_finsetSum _ fun _i _ ↦ (hobs n _).sub (hmean n)⟩

theorem centeredPath_aemeasurable (sample : IIDSample P ν) (D : ℕ→T→X→ℝ)
    (hm : ∀ n t, Measurable (D n t))
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x,D n t x ∂ν)) (n : ℕ) :
    AEMeasurable (centeredPath sample D hobs hmean n) P := by
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  let G (w : Ω) : C(T,ℝ) := ⟨fun t ↦ ∑ i ∈ Finset.range n,(D n t (obs i w)-∫ x,D n t x ∂ν),
    continuous_finsetSum _ fun _i _ ↦ (hobs n _).sub (hmean n)⟩
  have hg : Measurable G := by
    apply ContinuousMap.measurable_iff_eval.mpr
    intro t
    change Measurable (fun w ↦ ∑ i ∈ Finset.range n,(D n t (obs i w)-∫ x,D n t x ∂ν))
    exact Finset.measurable_fun_sum _ fun i _ ↦ ((hm n t).comp (sample.law i).aemeasurable.measurable_mk).sub_const _
  apply hg.aemeasurable.congr
  filter_upwards [ae_all_iff.mpr (fun i : ℕ ↦ (sample.law i).aemeasurable.ae_eq_mk)] with w hw
  ext t
  change _ = ∑ i ∈ Finset.range n,(D n t (sample.obs i w)-∫ x,D n t x ∂ν)
  simp [G,obs,← hw]

/-- Compact functional convergence of centered contrast paths from
finite-dimensional Gaussian limits. For tightness one may subtract any
deterministic offset from each single-observation contrast. -/
theorem centered_functional_limit_of_fdd (sample : IIDSample P ν) (D : ℕ → T → X → ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x, D n t x ∂ν))
    (t₀ : T) (hzero : ∀ n x, D n t₀ x = 0)
    {c : ℝ≥0∞} (hc : c < ∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0 < d) (hq : d < q) (M : ℝ≥0)
    (a : ℕ → T → ℝ)
    (hinc : ∀ (n : ℕ) s t, (n : ℝ) * (∫ x, ((D n s x - a n s) - (D n t x - a n t)) ^ 2 ∂ν)
      ≤ (M : ℝ) * dist s t ^ q)
    (C : T → T → ℝ)
    (hfdd : ∀ I : Finset T, TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 (fun t : I ↦ ∑ i ∈ Finset.range n,
        (D n t (sample.obs i w) - ∫ x, D n t x ∂ν)))
      atTop id (fun _ ↦ P) (multivariateGaussian (0 : EuclideanSpace ℝ I)
        (Matrix.of (fun s t : I ↦ C s t)))) :
    ∃ Q : ProbabilityMeasure C(T, ℝ),
      TendstoInDistribution (centeredPath sample D hobs hmean) atTop id (fun _ ↦ P)
        (Q : Measure C(T, ℝ)) ∧
      ∀ I : Finset T, (Q : Measure C(T, ℝ)).map (fun f : C(T, ℝ) ↦ I.restrict (f : T → ℝ)) =
        RateupGaussianProcess.gaussianMarginal C I := by
  let G := centeredPath sample D hobs hmean
  have hGm := centeredPath_aemeasurable sample D hm hobs hmean
  have hG0 (n : ℕ) (w : Ω) : G n w t₀=0 := by simp [G,centeredPath,hzero]
  have hK (n : ℕ) : IsAEKolmogorovProcess (fun t w ↦ G n w t) P 2 q M := by
    let f (t : T) (x : X) := sqrt (n : ℝ) * (D n t x - a n t)
    have hf (t : T) : Measurable (f t) := ((hm n t).sub_const _).const_mul _
    have hF (t : T) : MemLp (f t) 2 ν := ((h2 n t).sub (memLp_const _)).const_mul _
    have hi (s t : T) : (∫ x,(f s x-f t x)^2 ∂ν)≤(M:ℝ)*dist s t^q := by
      have he (x : X) : (f s x - f t x) ^ 2 =
          (n : ℝ) * ((D n s x - a n s) - (D n t x - a n t)) ^ 2 := by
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
      rw [integral_sub ((h2 n t).integrable (by norm_num)) (integrable_const _),
        integral_const, probReal_univ, one_smul]
      simp_rw [← mul_sub, sub_sub_sub_cancel_right, ← Finset.mul_sum, ← mul_assoc,
        inv_mul_cancel₀ hs.ne', one_mul]
    rwa [he]
  have ht := RateupFunctionalLimit.anchored_kolmogorov_tight t₀ G hGm hG0 hc hcov hd hq M hK
  let μ (n : ℕ) : ProbabilityMeasure C(T,ℝ) := ⟨P.map (G n),inferInstance⟩
  let γ (I : Finset T) : ProbabilityMeasure (I→ℝ) :=
    ⟨RateupGaussianProcess.gaussianMarginal C I,inferInstance⟩
  have hγ (I : Finset T) : Tendsto (fun n ↦ (μ n).map (fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ))) atTop (𝓝 (γ I)) := by
    have H := (hfdd I).continuous_comp (g:=fun x : EuclideanSpace ℝ I ↦ WithLp.ofLp x) (PiLp.continuous_ofLp 2 _)
    have he (n : ℕ) : (μ n).map (fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ)) =
        ⟨P.map (fun w ↦ I.restrict (G n w : T→ℝ)),inferInstance⟩ := by
      apply Subtype.ext
      change (P.map (G n)).map _ = _
      rw [AEMeasurable.map_map_of_aemeasurable (by exact (continuous_pi fun t : I ↦ continuous_eval_const (t:T)).measurable.aemeasurable) (hGm n)]
      rfl
    simp_rw [he]
    have HH := H.tendsto
    change Tendsto (β:=ProbabilityMeasure (I→ℝ)) (fun n ↦ (⟨P.map (fun w ↦ I.restrict (G n w : T→ℝ)),inferInstance⟩ : ProbabilityMeasure (I→ℝ))) atTop (𝓝 (γ I)) at HH
    exact HH
  obtain ⟨Q,hQ,hF⟩ := RateupFunctionalLimit.compact_functional_limit μ ht γ hγ
  refine ⟨Q,⟨hGm,aemeasurable_id,?_⟩,hF⟩
  have hQ' : (⟨(Q : Measure C(T,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(T,ℝ))=Q := by
    apply Subtype.ext; simp
  rw [hQ']
  exact hQ

/-- Compact functional convergence of centered log likelihood arrays.
For tightness one may subtract any deterministic offset from each
single-observation contrast. Normalization and finite-dimensional
convergence still use the original likelihood ratios. -/
theorem centered_functional_limit_offset (sample : IIDSample P ν) (D : ℕ → T → X → ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x, D n t x ∂ν))
    (t₀ : T) (hzero : ∀ n x, D n t₀ x = 0)
    {c : ℝ≥0∞} (hc : c < ∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0 < d) (hq : d < q) (M : ℝ≥0)
    (a : ℕ → T → ℝ)
    (hinc : ∀ (n : ℕ) s t, (n : ℝ) * (∫ x, ((D n s x - a n s) - (D n t x - a n t)) ^ 2 ∂ν)
      ≤ (M : ℝ) * dist s t ^ q)
    (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef)
    (hlim : ∀ s t, Tendsto (fun n : ℕ ↦
      (n : ℝ) * ∫ x, D n s x * D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ → ℝ) (hB : Tendsto B atTop (𝓝 0)) (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x| ≤ B n)
    (hnorm : ∀ n t, (∫ x, exp (D n t x) ∂ν) = 1) :
    ∃ Q : ProbabilityMeasure C(T, ℝ),
      TendstoInDistribution (centeredPath sample D hobs hmean) atTop id (fun _ ↦ P)
        (Q : Measure C(T, ℝ)) ∧
      ∀ I : Finset T, (Q : Measure C(T, ℝ)).map (fun f : C(T, ℝ) ↦ I.restrict (f : T → ℝ)) =
        RateupGaussianProcess.gaussianMarginal C I := by
  exact centered_functional_limit_of_fdd sample D hm h2 hobs hmean t₀ hzero hc hcov hd hq M
    a hinc C fun I ↦ RateupFiniteVector.finite_vector_limit sample (fun n (t : I) ↦ D n t)
      (fun n t ↦ hm n t) (fun n t ↦ h2 n t) (fun (s t : I) ↦ C s t) (hC I)
      (fun s t ↦ hlim s t) B hB (hb.mono fun _ h t x ↦ h t x) (fun n t ↦ hnorm n t)

/-- Compact functional convergence of centered log likelihood arrays.
The limit is a law on continuous functions, not merely a cylindrical
Gaussian law. -/
theorem centered_functional_limit (sample : IIDSample P ν) (D : ℕ → T → X → ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x, D n t x ∂ν))
    (t₀ : T) (hzero : ∀ n x, D n t₀ x = 0)
    {c : ℝ≥0∞} (hc : c < ∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0 < d) (hq : d < q) (M : ℝ≥0)
    (hinc : ∀ (n : ℕ) s t, (n : ℝ) * (∫ x, (D n s x - D n t x) ^ 2 ∂ν) ≤ (M : ℝ) * dist s t ^ q)
    (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef)
    (hlim : ∀ s t, Tendsto (fun n : ℕ ↦
      (n : ℝ) * ∫ x, D n s x * D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ → ℝ) (hB : Tendsto B atTop (𝓝 0)) (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x| ≤ B n)
    (hnorm : ∀ n t, (∫ x, exp (D n t x) ∂ν) = 1) :
    ∃ Q : ProbabilityMeasure C(T, ℝ),
      TendstoInDistribution (centeredPath sample D hobs hmean) atTop id (fun _ ↦ P)
        (Q : Measure C(T, ℝ)) ∧
      ∀ I : Finset T, (Q : Measure C(T, ℝ)).map (fun f : C(T, ℝ) ↦ I.restrict (f : T → ℝ)) =
        RateupGaussianProcess.gaussianMarginal C I := by
  apply centered_functional_limit_offset sample D hm h2 hobs hmean t₀ hzero hc hcov hd hq M
    (fun _ _ ↦ 0) _ C hC hlim B hB hb hnorm
  simpa only [sub_zero] using hinc

section Scalar
local notation "K" => Metric.closedBall (0:ℝ) 1

/-- Scalar subcritical translation experiment on every compact window.
The index is a unit ball rescaled by R, so a single compact index type
works for arbitrary windows. -/
theorem scalar_compact_limit (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ) (θ v R : ℝ)
    (hv : 0<v) (hR : 0<R) (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hobs : ∀ x, Continuous (ℓ x)) (L : ℝ≥0)
    (hinc : ∀ s t, MemLp (fun x ↦ ℓ x s-ℓ x t) 2 ν ∧
      (∫ x,(ℓ x s-ℓ x t)^2 ∂ν)≤(L:ℝ)*|s-t|^(2*v+1))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (θ+subcriticalStep v n*(R*t))-ℓ x θ|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (ℓ x (θ+subcriticalStep v n*(R*t))-ℓ x θ) ∂ν)=1)
    (C : ℝ→ℝ→ℝ)
    (hC : ∀ I : Finset K, (Matrix.of (fun s t : I ↦ C (R*(s:K)) (R*(t:K)))).PosSemidef)
    (hlim : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,
      (ℓ x (θ+subcriticalStep v n*s)-ℓ x θ)*(ℓ x (θ+subcriticalStep v n*t)-ℓ x θ) ∂ν)
      atTop (𝓝 (C s t)))
    (hdiag : Continuous (fun t ↦ C t t)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution G atTop
        (fun f : C(K,ℝ) ↦ f+⟨fun t ↦ -C (R*t) (R*t)/2,
          ((hdiag.comp (continuous_subtype_val.const_mul R)).neg.div_const 2)⟩)
        (fun _ ↦ P) (Q : Measure C(K,ℝ)) ∧
      ∀ I : Finset K, (Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f : K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (fun s t : K ↦ C (R*s) (R*t)) I := by
  classical
  let q := 2*v+1
  have hq : 1<q := by dsimp [q]; linarith
  let D (n : ℕ) (t : K) (x : X) := ℓ x (θ+subcriticalStep v n*(R*t))-ℓ x θ
  have hDm (n : ℕ) (t : K) : Measurable (D n t) := (hm _).sub (hm _)
  have hD2 (n : ℕ) (t : K) : MemLp (D n t) 2 ν := (hinc _ _).1
  have hDobs (n : ℕ) (x : X) : Continuous (fun t ↦ D n t x) :=
    ((hobs x).comp (continuous_const.add ((continuous_subtype_val.const_mul R).const_mul _))).sub continuous_const
  have hDmean (n : ℕ) : Continuous (fun t ↦ ∫ x,D n t x ∂ν) := by
    exact (power_mean_continuous (θ:=θ) (show 0<q by linarith) ℓ L
      (fun t ↦ (hinc t θ).1) (fun s t ↦ (hinc s t).2)).comp
      (continuous_const.add ((continuous_subtype_val.const_mul R).const_mul _))
  let t₀ : K := ⟨0,mem_closedBall_self zero_le_one⟩
  have hzero (n : ℕ) (x : X) : D n t₀ x=0 := by simp [D,t₀]
  let M : ℝ≥0 := ⟨(L:ℝ)*R^q,by positivity⟩
  have hmod (n : ℕ) (s t : K) : (n:ℝ)*(∫ x,(D n s x-D n t x)^2 ∂ν)≤(M:ℝ)*dist s t^q := by
    by_cases hn : n=0
    · subst n; simp; positivity
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
    have hs : 0<subcriticalStep v n := subcriticalStep_pos (Nat.pos_of_ne_zero hn)
    have hN : (n:ℝ)*(subcriticalStep v n)^q=1 := by
      unfold q subcriticalStep
      rw [← rpow_mul hn'.le,neg_mul,inv_mul_cancel₀ (by linarith : 2*v+1≠0),rpow_neg_one,mul_inv_cancel₀ hn'.ne']
    have he (x : X) : D n s x-D n t x=ℓ x (θ+subcriticalStep v n*(R*s))-ℓ x (θ+subcriticalStep v n*(R*t)) := by dsimp [D]; ring
    simp_rw [he]
    have hh := mul_le_mul_of_nonneg_left (hinc (θ+subcriticalStep v n*(R*s)) (θ+subcriticalStep v n*(R*t))).2 hn'.le
    rw [show θ+subcriticalStep v n*(R*s)-(θ+subcriticalStep v n*(R*t))=subcriticalStep v n*(R*((s:ℝ)-(t:ℝ))) by ring,
      abs_mul,abs_mul,abs_of_pos hs,abs_of_pos hR,mul_rpow hs.le (mul_nonneg hR.le (abs_nonneg _)),mul_rpow hR.le (abs_nonneg _)] at hh
    change _≤(L:ℝ)*R^q*dist s t^q
    have hd : dist s t=|(s:ℝ)-(t:ℝ)| := Real.dist_eq _ _
    rw [hd]
    change _≤(L:ℝ)*R^q*|(s:ℝ)-(t:ℝ)|^q
    refine hh.trans_eq ?_
    change (n:ℝ)*((L:ℝ)*((subcriticalStep v n)^q*(R^q*|(s:ℝ)-(t:ℝ)|^q)))=_
    calc
      _ = ((n:ℝ)*(subcriticalStep v n)^q)*((L:ℝ)*R^q*|(s:ℝ)-(t:ℝ)|^q) := by ring
      _ = _ := by rw [hN,one_mul]
  obtain ⟨c,hc,hcov⟩ := scalar_unit_cover
  obtain ⟨Q,hQ,hF⟩ := centered_functional_limit sample D hDm hD2 hDobs hDmean t₀ hzero
    hc hcov zero_lt_one hq M hmod (fun s t : K ↦ C (R*s) (R*t)) hC
    (fun s t ↦ hlim (R*s) (R*t)) B hB hb (fun n t ↦ hnorm n (t:ℝ))
  let g : C(K,ℝ) := ⟨fun t ↦ -C (R*t) (R*t)/2,
    ((hdiag.comp (continuous_subtype_val.const_mul R)).neg.div_const 2)⟩
  let a (n : ℕ) : C(K,ℝ) := ⟨fun t ↦ (n:ℝ)*∫ x,D n t x ∂ν,(hDmean n).const_mul _⟩
  let F (n : ℕ) (t : K) (x : X) := sqrt (n:ℝ)*D n t x
  have hF2 (n : ℕ) (t : K) : MemLp (F n t) 2 ν := (hD2 n t).const_mul _
  have hFmod (n : ℕ) (s t : K) : (∫ x,(F n s x-F n t x)^2 ∂ν)≤(M:ℝ)*dist s t^q := by
    simp only [F,← mul_sub,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul]
    exact hmod n s t
  have hFbound (n : ℕ) (t : K) : (∫ x,(F n t x)^2 ∂ν)≤(M:ℝ) := by
    have h := hFmod n t t₀
    simp only [F,hzero,mul_zero,sub_zero] at h
    refine h.trans ?_
    have ht : dist t t₀≤1 := t.property
    exact mul_le_of_le_one_right M.coe_nonneg (rpow_le_one dist_nonneg ht (by linarith))
  have hquad : ∀ ε>0, ∀ᶠ n in atTop, ∀ t : K, |(∫ x,(F n t x)^2 ∂ν)-C (R*t) (R*t)|<ε := by
    apply uniform_sq_moment_limit F _ hF2 (hdiag.comp (continuous_subtype_val.const_mul R))
      (by linarith : 0<q) M.coe_nonneg (Eventually.of_forall hFmod) (Eventually.of_forall hFbound)
    intro t
    have h := hlim (R*t) (R*t)
    apply h.congr
    intro n
    simp only [F,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul,D]
    simp_rw [pow_two]
  have hmean := normalized_mean_uniform D hD2 (fun n t ↦ hnorm n (t:ℝ))
    (fun ε hε ↦ by filter_upwards [hb,hB.eventually (Iio_mem_nhds hε)] with n hn hn' t x; exact (hn t x).trans_lt hn')
    M.coe_nonneg (Eventually.of_forall fun n t ↦ by
      simpa [F,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] using hFbound n t)
  have ha : Tendsto a atTop (𝓝 g) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [hmean (ε/4) (by positivity),hquad (ε/2) (by positivity)] with n hn hq'
    apply (ContinuousMap.dist_le (by positivity : 0≤ε/2)).mpr ?_ |>.trans_lt (half_lt_self hε)
    intro t
    rw [Real.dist_eq]
    have h := hn t
    have hh := hq' t
    simp only [F,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] at hh
    change |(n:ℝ)*∫ x,D n t x ∂ν - -C (R*t) (R*t)/2|≤ε/2
    apply abs_le.mpr
    constructor <;> linarith [(abs_lt.mp h).1,(abs_lt.mp h).2,(abs_lt.mp hh).1,(abs_lt.mp hh).2]
  have ha' : TendstoInMeasure P (fun n (_ : Ω) ↦ a n) atTop (fun _ ↦ g) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ ha)
  let G (n : ℕ) (w : Ω) := centeredPath sample D hDobs hDmean n w+a n
  refine ⟨G,Q,?_,hQ.add_of_tendstoInMeasure_const ha' (fun _ ↦ aemeasurable_const),hF⟩
  intro n w t
  simp [G,centeredPath,a,D,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
end Scalar

section Families
local notation "K" => Metric.closedBall (0:ℝ) 1
section GED
open GedSubunit

theorem ged_compact_location_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution G atTop
        (fun f : C(K,ℝ) ↦ f+⟨fun t ↦ -locationSubcriticalCov p (R*t) (R*t)/2,by
          unfold locationSubcriticalCov
          have hq : 0≤2*p.2.2+1 := by linarith [hp.2]
          have _h : Continuous (fun t : K ↦ |R*(t:ℝ)|^(2*p.2.2+1)) :=
            (continuous_rpow_const hq).comp (continuous_subtype_val.const_mul R).abs
          simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0),sub_zero]
          fun_prop⟩)
        (fun _ ↦ P) (Q : Measure C(K,ℝ)) ∧
      ∀ I : Finset K, (Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f : K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (fun s t : K ↦ locationSubcriticalCov p (R*s) (R*t)) I := by
  classical
  let := law_isProbabilityMeasure hp
  let ℓ (x t : ℝ) := logDensity x (t,p.2.1,p.2.2)
  obtain ⟨L,hL,hinc⟩ := log_location_increment hp hv
  let B (n : ℕ) := (|subcriticalStep p.2.2 n| *R/p.2.1)^p.2.2
  have hB : Tendsto B atTop (𝓝 0) := by
    have h := ((subcriticalStep_tendsto hp.2).mono_right nhdsWithin_le_nhds).abs.mul_const R
    simpa [B,zero_mul,zero_div,zero_rpow hp.2.ne'] using (h.div_const p.2.1).rpow_const (Or.inr hp.2.le)
  have hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (p.1+subcriticalStep p.2.2 n*(R*t))-ℓ x p.1|≤B n := by
    apply Eventually.of_forall
    intro n t x
    have h := contrast_abs_bound hp (by linarith : p.2.2≤1) (p.1+subcriticalStep p.2.2 n*(R*t)) x
    refine h.trans ?_
    rw [show p.1+subcriticalStep p.2.2 n*(R*t)-p.1=subcriticalStep p.2.2 n*(R*t) by ring,
      abs_mul,abs_mul,abs_of_pos hR]
    apply rpow_le_rpow (div_nonneg (mul_nonneg (abs_nonneg _) (mul_nonneg hR.le (abs_nonneg _))) hp.1.le) _ hp.2.le
    apply div_le_div_of_nonneg_right _ hp.1.le
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    rw [← mul_assoc]
    exact mul_le_of_le_one_right (mul_nonneg (abs_nonneg _) hR.le) ht
  have hdiag : Continuous (fun t ↦ locationSubcriticalCov p t t) := by
    unfold locationSubcriticalCov
    have hq : 0≤2*p.2.2+1 := by linarith [hp.2]
    have h : Continuous (fun t : ℝ ↦ |t|^(2*p.2.2+1)) := (continuous_rpow_const hq).comp continuous_abs
    simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0),sub_zero]
    fun_prop
  have hPSD (I : Finset K) : (Matrix.of (fun s t : I ↦ locationSubcriticalCov p (R*(s:K)) (R*(t:K)))).PosSemidef := by
    exact RateupGaussianProcess.kernel_posSemidef_of_moments
      (D:=fun n (t : K) x ↦ ℓ x (p.1+subcriticalStep p.2.2 n*(R*t))-ℓ x p.1)
      (fun n t ↦ (hinc _ _).1) (fun s t : K ↦ locationSubcriticalCov p (R*s) (R*t))
      (fun s t ↦ location_subcritical_row_covariance hp hv (R*s) (R*t)) I
  apply scalar_compact_limit sample ℓ p.1 p.2.2 R hp.2 hR
    (fun t ↦ measurable_logDensity _) ?_ ⟨L,hL⟩ hinc B hB hb
    (fun n t ↦ exp_contrast_normalized (measurable_logDensity p) (integral_density (show (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)∈domain from hp)))
    (locationSubcriticalCov p) hPSD (location_subcritical_row_covariance hp hv) hdiag
  intro x
  unfold ℓ logDensity Ged.logDensity
  change Continuous (fun t : ℝ ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2)
  exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp ((continuous_const.sub continuous_id).abs.div_const _))

end GED
section SGED
open SgedSubunit
open SgedKernel (Parameter law logDensity density width logDensity_measurable)

theorem sged_compact_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution G atTop
        (fun f : C(K,ℝ) ↦ f+⟨fun t ↦ -joinSubcriticalCov p (R*t) (R*t)/2,by
          unfold joinSubcriticalCov
          have hq : 0≤2*p.1+1 := by linarith [hp.1]
          have _h : Continuous (fun t : K ↦ |R*(t:ℝ)|^(2*p.1+1)) :=
            (continuous_rpow_const hq).comp (continuous_subtype_val.const_mul R).abs
          simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0),sub_zero]
          fun_prop⟩)
        (fun _ ↦ P) (Q : Measure C(K,ℝ)) ∧
      ∀ I : Finset K, (Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f : K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (fun s t : K ↦ joinSubcriticalCov p (R*s) (R*t)) I := by
  classical
  let := probability hp
  let ℓ (x t : ℝ) := logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
  let B (n : ℕ) := (|subcriticalStep p.1 n| *R/p.2.2.1)^p.1+(|subcriticalStep p.1 n| *R/p.2.2.2)^p.1
  have hB : Tendsto B atTop (𝓝 0) := by
    have h := ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds).abs.mul_const R
    have h₁ := (h.div_const p.2.2.1).rpow_const (Or.inr hp.1.le)
    have h₂ := (h.div_const p.2.2.2).rpow_const (Or.inr hp.1.le)
    simpa [B,zero_mul,zero_div,zero_rpow hp.1.ne'] using h₁.add h₂
  have hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1|≤B n := by
    apply Eventually.of_forall
    intro n t x
    have h := contrast_bound hp (by linarith : p.1≤1) (p.2.1+subcriticalStep p.1 n*(R*t)) x
    refine h.trans ?_
    unfold shiftBound B
    rw [show p.2.1+subcriticalStep p.1 n*(R*t)-p.2.1=subcriticalStep p.1 n*(R*t) by ring,
      abs_mul,abs_mul,abs_of_pos hR,← mul_assoc]
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    have hle := mul_le_of_le_one_right (mul_nonneg (abs_nonneg (subcriticalStep p.1 n)) hR.le) ht
    apply add_le_add <;> apply rpow_le_rpow <;> try exact hp.1.le
    · exact div_nonneg (by positivity) hp.2.1.le
    · exact div_le_div_of_nonneg_right hle hp.2.1.le
    · exact div_nonneg (by positivity) hp.2.2.le
    · exact div_le_div_of_nonneg_right hle hp.2.2.le
  have hdiag : Continuous (fun t ↦ joinSubcriticalCov p t t) := by
    unfold joinSubcriticalCov
    have hq : 0≤2*p.1+1 := by linarith [hp.1]
    have h : Continuous (fun t : ℝ ↦ |t|^(2*p.1+1)) := (continuous_rpow_const hq).comp continuous_abs
    simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0),sub_zero]
    fun_prop
  have hPSD (I : Finset K) : (Matrix.of (fun s t : I ↦ joinSubcriticalCov p (R*(s:K)) (R*(t:K)))).PosSemidef := by
    exact RateupGaussianProcess.kernel_posSemidef_of_moments
      (D:=fun n (t : K) x ↦ ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1)
      (fun n t ↦ (hinc _ _).1) (fun s t : K ↦ joinSubcriticalCov p (R*s) (R*t))
      (fun s t ↦ join_subcritical_row_covariance hp hv (R*s) (R*t)) I
  apply scalar_compact_limit sample ℓ p.2.1 p.1 R hp.1 hR
    (fun t ↦ logDensity_measurable _) ?_ ⟨L,hL⟩ hinc B hB hb
    (fun n t ↦ exp_contrast_normalized (logDensity_measurable p) (integral_density (show (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)∈domain from hp)))
    (joinSubcriticalCov p) hPSD (join_subcritical_row_covariance hp hv) hdiag
  intro x
  let f : ℝ→Parameter := fun t ↦ (p.1,t,p.2.2.1,p.2.2.2)
  have hf : Continuous f := by unfold f; fun_prop
  have hmaps : MapsTo f univ domain := fun t _ ↦ hp
  exact continuousOn_univ.mp ((continuousOn_logDensity_param x).comp hf.continuousOn hmaps)

end SGED
end Families

end Asymptotics.RateupCompactCusp
end
