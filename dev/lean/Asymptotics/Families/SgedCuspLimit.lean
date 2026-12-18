module

public import Asymptotics.Families.SgedCuspScore
public import Asymptotics.Families.NormalizedShellMean
import all Asymptotics.Families.StudentNear

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real
open Asymptotics.Chaining

namespace Asymptotics.SgedRegular

def cuspParameter (p : V) (hp : p ∈ domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

noncomputable def scoreField (x : ℝ) (q : V) : V :=
  by classical exact if q ∈ domain then score x q else 0

theorem scoreField_eq (x : ℝ) {q : V} (hq : q ∈ domain) :
    scoreField x q = score x q := by simp [scoreField,hq]

theorem scoreField_measurable (q : V) : Measurable (fun x ↦ scoreField x q) := by
  by_cases h : q ∈ domain
  · simpa [scoreField,h] using score_measurable_C1 h
  · simp [scoreField,h]

theorem scoreField_continuousOn (x : ℝ) : ContinuousOn (scoreField x) domain := by
  apply (show ContinuousOn (score x) domain from fun q hq ↦
    (score_continuousAt_C1 x hq).continuousWithinAt).congr
  intro q hq
  exact scoreField_eq x hq

theorem exp_contrast (x : ℝ) (p q : V) :
    exp (logDensity x q-logDensity x p) = density x q/density x p :=
  exp_sub _ _

theorem exp_contrast_integral {p q : V} (hq : q ∈ fullDomain) :
    (∫ x, exp (logDensity x q-logDensity x p) ∂law p) = 1 := by
  rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul,exp_contrast]
  have he (x : ℝ) : density x p*(density x q/density x p) = density x q := by
    field_simp [(density_pos x p).ne']
  simp_rw [he]
  exact density_integral hq

/-- A polynomial score envelope gives both its L6 norm and a common
integrable bound for its exponential-Taylor population contrast. -/
theorem shell_envelopes {p : V} (hp : p ∈ domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ B D : ℝ → ℝ, (∀ x, 0 ≤ B x) ∧ MemLp B 6 (law p) ∧ Integrable D (law p) ∧
      (∀ x q, q ∈ Metric.closedBall p r → ‖scoreField x q‖ ≤ B x) ∧
      (∀ q, q ∈ Metric.closedBall p r → ∀ x,
        ((1+exp (logDensity x q-logDensity x p))/2)*(B x)^2+(B x)^2/2 ≤ D x) := by
  obtain ⟨r,hr,hball,C,c,M,N,hC,hc,hM,hD,hE⟩ := local_score_envelopes hp
  let B (x : ℝ) := M*(1+|x|)^N
  let D (x : ℝ) := 2*C*M^2*((1+|x|)^(2*N)*exp (-c*|x|))/density x p
  have hB (x : ℝ) : 0 ≤ B x := by dsimp [B]; positivity
  have hBLp : MemLp B 6 (law p) := by
    apply (integrable_norm_rpow_iff (p := (6:ℝ≥0∞)) (by unfold B; fun_prop)
      (by norm_num) (by simp)).mp
    have hi := (power_integrable (toFull hp) (6*N)).const_mul (M^6)
    have he (x : ℝ) : ‖B x‖ ^ ((6:ℝ≥0∞).toReal) = M^6*(1+|x|)^(6*N) := by
      rw [Real.norm_of_nonneg (hB x),ENNReal.toReal_ofNat]
      dsimp [B]
      rw [show (6:ℝ) = ((6:ℕ):ℝ) by norm_num, rpow_natCast, mul_pow,← pow_mul,Nat.mul_comm N 6]
    simpa only [he] using hi
  have hDi : Integrable D (law p) := by
    rw [law_eq,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]
    have he (x : ℝ) : density x p*D x = 2*C*M^2*((1+|x|)^(2*N)*exp (-c*|x|)) := by
      dsimp [D]
      field_simp [(density_pos x p).ne']
    simpa only [he] using (GedRegular.weighted_exp_integrable c hc (2*N)).const_mul (2*C*M^2)
  refine ⟨r,hr,hball,B,D,hB,hBLp,hDi,?_,?_⟩
  · intro x q hq
    rw [scoreField_eq x (hball hq)]
    exact hE x q hq
  · intro q hq x
    have hpK : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
    have hpp := hD x p hpK
    have hqq := hD x q hq
    rw [exp_contrast]
    unfold D
    apply (le_div_iff₀ (density_pos x p)).mpr
    have he : (B x)^2 = M^2*(1+|x|)^(2*N) := by
      dsimp [B]
      rw [mul_pow,← pow_mul,Nat.mul_comm N 2]
    have h := div_mul_cancel₀ (density x q) (density_pos x p).ne'
    have heq : (((1+density x q/density x p)/2)*(B x)^2+(B x)^2/2)*density x p =
        (density x p+density x q/2)*(B x)^2 := by
      field_simp [(density_pos x p).ne']
      <;> ring
    rw [heq]
    have hle : density x p+density x q/2 ≤ 2*(C*exp (-c*|x|)) := by linarith [hD x p hpK,hD x q hq, density_pos x q]
    calc
      _ ≤ 2*(C*exp (-c*|x|))*(B x)^2 :=
        mul_le_mul_of_nonneg_right hle (sq_nonneg _)
      _ = _ := by rw [he]; ring

/-- Shell local likelihood for every interior shape, including the
moving-cusp stratum. No ordinary fixed-ball Hessian is used. -/
theorem shell_witness {p : V} (hp : p ∈ domain) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) ∧
      Nonempty (ShellLocalLikelihood 6 (law p) (cuspParameter p hp) logDensity
        (fun x ↦ score x p) J) := by
  letI := probability (toFull hp)
  obtain ⟨r,hr,hball,B,D,hB,hBLp,hDi,hE,hDb⟩ := shell_envelopes hp
  have hSt : (fun x ↦ scoreField x p) = fun x ↦ score x p :=
    funext fun x ↦ scoreField_eq x hp
  have hmom : ScoreMoments (law p) (fun x ↦ scoreField x p) (information p) := by
    rw [hSt]
    exact shell_scoreMoments hp
  have hLp : MemLp (fun x ↦ scoreField x p) 2 (law p) := by
    rw [hSt]
    exact shell_score_memLp hp
  have hder (x : ℝ) (q : V) (hq : q ∈ Metric.closedBall p r) :
      HasFDerivAt (logDensity x) (innerSL ℝ (scoreField x q)) q := by
    rw [scoreField_eq x (hball hq)]
    exact log_deriv_C1 x (hball hq)
  have hc (x : ℝ) : ContinuousOn (scoreField x) (Metric.closedBall p r) :=
    (scoreField_continuousOn x).mono hball
  have hθ (h : V) (hh : ‖h‖ ≤ r) : p+h ∈ Metric.closedBall p r := by
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have H := normalized_shell_witness 6 (by decide) (cuspParameter p hp) logDensity scoreField (information p)
    hmom hLp hr hball logDensity_measurable scoreField_measurable hder hc B D hB hBLp hE hDi
    (fun h hh x ↦ hDb (p+h) (hθ h hh) x)
    (fun h hh ↦ exp_contrast_integral (toFull (hball (hθ h hh))))
  change ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) ∧
      Nonempty (ShellLocalLikelihood 6 (law p) (cuspParameter p hp) logDensity (fun x ↦ scoreField x p) J) at H
  rwa [hSt] at H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- All-free root-n efficiency on the full fitted domain, throughout the
open regular stratum. In particular this covers 1 < nu <= 2. -/
theorem mle_limit_shell {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_consistent (toFull hp) sample m (LocalRoot.near_of_exact sample m hfit)
  have hmax := GedRegular.restrict_exact domain_open hp (fun _ h ↦ toFull h) sample m hcons hfit
  obtain ⟨J,hJ,⟨H⟩⟩ := shell_witness hp
  letI := probability (toFull hp)
  exact (H.efficient_mle_limit sample (H.peelingBound (by decide) (by decide) sample) m (information p)
    (shell_scoreMoments hp) hJ hcons hmax).2

theorem mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  mle_limit_shell hp sample m hfit

/-- All-free root-n efficiency on the full fitted domain, throughout the
open regular stratum. In particular this covers 1 < nu <= 2. -/
theorem near_mle_limit_shell {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_consistent (toFull hp) sample m hfit
  have hmax := NearLocal.near_restrict domain_open hp (fun _ h ↦ toFull h) sample m hcons hfit
  obtain ⟨J,hJ,⟨H⟩⟩ := shell_witness hp
  letI := probability (toFull hp)
  exact (H.efficient_near_mle_limit sample (H.peelingBound (by decide) (by decide) sample) m (information p)
    (shell_scoreMoments hp) hJ hcons hmax).2

theorem near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  near_mle_limit_shell hp sample m hfit

open Asymptotics.Held

/-- The shell fields restrict directly to any nonempty free-coordinate
slice. In particular this requires no differentiability of the
unbounded location Hessian on the original family. -/
theorem held_mle_limit_shell {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e) := by
  letI := probability (toFull hp)
  let F := EuclideanSpace ℝ (Fin k)
  let A := includeCoordinates e
  let t := freeTruth e p
  let f := Held.chart A p t
  have hAi : Isometry A := includeCoordinates_isometry e
  have hf : Isometry f := chart_isometry A hAi p t
  have hfp : f t = p := by simp [f,Held.chart]
  let L (x : ℝ) (u : F) := logDensity x (f u)
  let S (x : ℝ) (u : F) := A.adjoint (scoreField x (f u))
  let I := Held.information A (SgedRegular.information p)
  have hSt : (fun x ↦ S x t) = fun x ↦ A.adjoint (score x p) := by
    funext x
    simp [S,hfp,scoreField_eq x hp]
  have hmom : ScoreMoments (law p) (fun x ↦ S x t) I := by
    rw [hSt]
    exact scoreMoments_restrict (shell_scoreMoments hp) A hAi.injective
  have hLp : MemLp (fun x ↦ S x t) 2 (law p) := by
    rw [hSt]
    exact (shell_score_memLp hp).continuousLinearMap_comp A.adjoint
  obtain ⟨r,hr,hball,B,D,hB,hBLp,hDi,hE,hDb⟩ := shell_envelopes hp
  have hmap (u : F) (hu : u ∈ Metric.closedBall t r) : f u ∈ Metric.closedBall p r := by
    rw [Metric.mem_closedBall] at hu ⊢
    rw [← hfp,hf.dist_eq]
    exact hu
  have hball' : Metric.closedBall t r ⊆ f ⁻¹' domain := fun u hu ↦ hball (hmap u hu)
  have hℓ (u : F) : Measurable (fun x ↦ L x u) := logDensity_measurable (f u)
  have hm (u : F) : Measurable (fun x ↦ S x u) :=
    A.adjoint.continuous.measurable.comp (scoreField_measurable (f u))
  have hder (x : ℝ) (u : F) (hu : u ∈ Metric.closedBall t r) :
      HasFDerivAt (L x) (innerSL ℝ (S x u)) u := by
    have hd : HasFDerivAt f A u := by
      unfold f Held.chart
      exact (A.hasFDerivAt.comp u ((hasFDerivAt_id u).sub_const t)).const_add _
    have hh := (log_deriv_C1 x (hball (hmap u hu))).comp u hd
    apply hh.congr_fderiv
    ext v
    rw [show S x u = A.adjoint (score x (f u)) by
      unfold S
      rw [scoreField_eq x (hball (hmap u hu))]]
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  have hcont (x : ℝ) : ContinuousOn (S x) (Metric.closedBall t r) :=
    A.adjoint.continuous.comp_continuousOn ((scoreField_continuousOn x).comp
      hf.continuous.continuousOn (fun u hu ↦ hball (hmap u hu)))
  have hnorm : ‖A.adjoint‖ ≤ 1 := by
    rw [ContinuousLinearMap.adjoint.norm_map]
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro u
    rw [hAi.norm_map_of_map_zero (map_zero A),one_mul]
  have henv (x : ℝ) (u : F) (hu : u ∈ Metric.closedBall t r) : ‖S x u‖ ≤ B x := by
    exact (A.adjoint.le_opNorm _).trans ((mul_le_of_le_one_left (norm_nonneg _) hnorm).trans
      (hE x (f u) (hmap u hu)))
  have hθ (h : F) (hh : ‖h‖ ≤ r) : f (t+h) ∈ Metric.closedBall p r := by
    apply hmap
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have H := normalized_shell_witness 6 (by decide) (Held.point A (cuspParameter p hp) t) L S I
    hmom hLp hr hball' hℓ hm hder hcont B D hB hBLp henv hDi
    (fun h hh x ↦ by
      change ((1+exp (logDensity x (f (t+h))-logDensity x (f t)))/2)*(B x)^2+(B x)^2/2 ≤ D x
      rw [hfp]
      exact hDb _ (hθ h hh) x)
    (fun h hh ↦ by
      change (∫ x, exp (logDensity x (f (t+h))-logDensity x (f t)) ∂law p) = 1
      rw [hfp]
      exact exp_contrast_integral (toFull (hball (hθ h hh))))
  obtain ⟨J,hJ,⟨H⟩⟩ := H
  have hc := held_consistent (toFull hp) sample e m hfit
  have hmax := GedRegular.restrict_exact (domain_open.preimage hf.continuous)
    (show t ∈ f ⁻¹' domain by change f t ∈ domain; rw [hfp]; exact hp)
    (show f ⁻¹' domain ⊆ f ⁻¹' fullDomain from preimage_mono (fun _ h ↦ toFull h))
    sample m hc hfit
  have hk4 : k ≤ 4 := by
    simpa using Fintype.card_le_of_injective e e.injective
  have h := (H.efficient_mle_limit sample (H.peelingBound hk (by omega) sample) m I hmom hJ hc hmax).2
  change Consistent P m.estimate t ∧ Efficient P m.estimate t I at h
  rw [show I = (SgedRegular.information p).submatrix e e from includeCoordinates_information e _] at h
  exact h

theorem held_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e) :=
  held_mle_limit_shell hp sample hk e m hfit

theorem held_near_consistent {p : V} (hp : p ∈ fullDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) := by
  let t := freeTruth e p
  let f := Held.chart (includeCoordinates e) p t
  have hf : Isometry f := chart_isometry _ (includeCoordinates_isometry e) _ _
  have hfp : f t = p := by simp [f,Held.chart]
  let u : EstimatorSequence Ω V :=
    ⟨fun n w ↦ f (m.estimate n w),fun n ↦ hf.continuous.measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate p := by
    apply consistent_gap hp sample u (slack := fun n _ ↦ (n:ℝ)⁻¹) (by
      rw [tendstoInMeasure_iff_dist]
      intro ε hε
      have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
        tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
      refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
      filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
      have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by ext w; simpa using hn
      rw [he,measure_empty])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hfit 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hω h
    apply hω
    refine ⟨h.1,?_⟩
    have hh := h.2 t (show t ∈ f ⁻¹' fullDomain by
      change f t ∈ fullDomain
      rw [hfp]
      exact hp)
    change sampleLogLikelihood sample logDensity n ω (f t) ≤
      sampleLogLikelihood sample logDensity n ω (u.estimate n ω) + 1 at hh
    rw [hfp] at hh
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (u.estimate n ω) ≤ (n:ℝ)⁻¹
    have hm := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hm]
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  have he (n : ℕ) : {w | ε ≤ dist (u.estimate n w) p} =
      {w | ε ≤ dist (m.estimate n w) t} := by
    ext w
    change (ε ≤ dist (f (m.estimate n w)) p) ↔ _
    rw [← hfp,hf.dist_eq]
    rfl
  simpa only [he] using hc ε hε

/-- The shell fields restrict directly to any nonempty free-coordinate
slice. In particular this requires no differentiability of the
unbounded location Hessian on the original family. -/
theorem held_near_mle_limit_shell {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e) := by
  letI := probability (toFull hp)
  let F := EuclideanSpace ℝ (Fin k)
  let A := includeCoordinates e
  let t := freeTruth e p
  let f := Held.chart A p t
  have hAi : Isometry A := includeCoordinates_isometry e
  have hf : Isometry f := chart_isometry A hAi p t
  have hfp : f t = p := by simp [f,Held.chart]
  let L (x : ℝ) (u : F) := logDensity x (f u)
  let S (x : ℝ) (u : F) := A.adjoint (scoreField x (f u))
  let I := Held.information A (SgedRegular.information p)
  have hSt : (fun x ↦ S x t) = fun x ↦ A.adjoint (score x p) := by
    funext x
    simp [S,hfp,scoreField_eq x hp]
  have hmom : ScoreMoments (law p) (fun x ↦ S x t) I := by
    rw [hSt]
    exact scoreMoments_restrict (shell_scoreMoments hp) A hAi.injective
  have hLp : MemLp (fun x ↦ S x t) 2 (law p) := by
    rw [hSt]
    exact (shell_score_memLp hp).continuousLinearMap_comp A.adjoint
  obtain ⟨r,hr,hball,B,D,hB,hBLp,hDi,hE,hDb⟩ := shell_envelopes hp
  have hmap (u : F) (hu : u ∈ Metric.closedBall t r) : f u ∈ Metric.closedBall p r := by
    rw [Metric.mem_closedBall] at hu ⊢
    rw [← hfp,hf.dist_eq]
    exact hu
  have hball' : Metric.closedBall t r ⊆ f ⁻¹' domain := fun u hu ↦ hball (hmap u hu)
  have hℓ (u : F) : Measurable (fun x ↦ L x u) := logDensity_measurable (f u)
  have hm (u : F) : Measurable (fun x ↦ S x u) :=
    A.adjoint.continuous.measurable.comp (scoreField_measurable (f u))
  have hder (x : ℝ) (u : F) (hu : u ∈ Metric.closedBall t r) :
      HasFDerivAt (L x) (innerSL ℝ (S x u)) u := by
    have hd : HasFDerivAt f A u := by
      unfold f Held.chart
      exact (A.hasFDerivAt.comp u ((hasFDerivAt_id u).sub_const t)).const_add _
    have hh := (log_deriv_C1 x (hball (hmap u hu))).comp u hd
    apply hh.congr_fderiv
    ext v
    rw [show S x u = A.adjoint (score x (f u)) by
      unfold S
      rw [scoreField_eq x (hball (hmap u hu))]]
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  have hcont (x : ℝ) : ContinuousOn (S x) (Metric.closedBall t r) :=
    A.adjoint.continuous.comp_continuousOn ((scoreField_continuousOn x).comp
      hf.continuous.continuousOn (fun u hu ↦ hball (hmap u hu)))
  have hnorm : ‖A.adjoint‖ ≤ 1 := by
    rw [ContinuousLinearMap.adjoint.norm_map]
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro u
    rw [hAi.norm_map_of_map_zero (map_zero A),one_mul]
  have henv (x : ℝ) (u : F) (hu : u ∈ Metric.closedBall t r) : ‖S x u‖ ≤ B x := by
    exact (A.adjoint.le_opNorm _).trans ((mul_le_of_le_one_left (norm_nonneg _) hnorm).trans
      (hE x (f u) (hmap u hu)))
  have hθ (h : F) (hh : ‖h‖ ≤ r) : f (t+h) ∈ Metric.closedBall p r := by
    apply hmap
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have H := normalized_shell_witness 6 (by decide) (Held.point A (cuspParameter p hp) t) L S I
    hmom hLp hr hball' hℓ hm hder hcont B D hB hBLp henv hDi
    (fun h hh x ↦ by
      change ((1+exp (logDensity x (f (t+h))-logDensity x (f t)))/2)*(B x)^2+(B x)^2/2 ≤ D x
      rw [hfp]
      exact hDb _ (hθ h hh) x)
    (fun h hh ↦ by
      change (∫ x, exp (logDensity x (f (t+h))-logDensity x (f t)) ∂law p) = 1
      rw [hfp]
      exact exp_contrast_integral (toFull (hball (hθ h hh))))
  obtain ⟨J,hJ,⟨H⟩⟩ := H
  have hc := held_near_consistent (toFull hp) sample e m hfit
  have hmax := NearLocal.near_restrict (domain_open.preimage hf.continuous)
    (show t ∈ f ⁻¹' domain by change f t ∈ domain; rw [hfp]; exact hp)
    (show f ⁻¹' domain ⊆ f ⁻¹' fullDomain from preimage_mono (fun _ h ↦ toFull h))
    sample m hc hfit
  have hk4 : k ≤ 4 := by
    simpa using Fintype.card_le_of_injective e e.injective
  have h := (H.efficient_near_mle_limit sample (H.peelingBound hk (by omega) sample) m I hmom hJ hc hmax).2
  change Consistent P m.estimate t ∧ Efficient P m.estimate t I at h
  rw [show I = (SgedRegular.information p).submatrix e e from includeCoordinates_information e _] at h
  exact h

theorem held_near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e) :=
  held_near_mle_limit_shell hp sample hk e m hfit

theorem held_near_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  have hc := held_near_consistent (toFull (smooth_to_domain hp)) sample e m hfit
  let A := includeCoordinates e
  let t := freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := chart_isometry A (includeCoordinates_isometry e) p t
  have hfp : f t = p := by simp [f,Held.chart]
  have hmax := NearLocal.near_restrict (smoothDomain_open.preimage hf.continuous)
    (show t ∈ f ⁻¹' smoothDomain by change f t ∈ smoothDomain; rw [hfp]; exact hp)
    (show f ⁻¹' smoothDomain ⊆ f ⁻¹' fullDomain from preimage_mono (fun _ h ↦ toFull (smooth_to_domain h)))
    sample m hc hfit
  obtain ⟨hl⟩ := localLikelihood hp
  have ha := includeCoordinates_isometry e
  have hs := scoreMoments_restrict (scoreMoments hp) A ha.injective
  have h' := local_restrict hl A ha t
  have he := NearLocal.efficient_near h' (sample := sample) m hs.posDef
    (by simpa [Held.point,Held.chart,parameter] using mean_hessian_restrict hl A (mean_hessian hp))
    (by simpa [Held.point,Held.chart,parameter] using hs.measurable_score)
    (by simpa [Held.point,Held.chart,parameter] using hs.square_integrable)
    (by simpa [Held.point,Held.chart,parameter] using hs.centered)
    (by simpa [Held.point,Held.chart,parameter] using hs.variance)
    hc hmax
  refine ⟨hc,?_⟩
  rw [← includeCoordinates_information]
  exact he.2

end Asymptotics.SgedRegular
end
