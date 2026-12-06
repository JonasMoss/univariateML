module

public import Asymptotics.Families.SgedLocalDerivatives
public import Asymptotics.Families.GedRegularLaw

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace InnerProductSpace Matrix
open scoped ENNReal InnerProductSpace ContDiff

namespace Asymptotics.SgedRegular

theorem warg_mem (x : ℝ) : warg x ∈ Icc (-1:ℝ) 1 ×ˢ Icc (0:ℝ) 1 := by
  have hR := R_pos x
  have hR1 := R_ge_one x
  refine ⟨?_,⟨inv_nonneg.mpr hR.le,(inv_le_one₀ hR).mpr hR1⟩⟩
  change -1 ≤ x/R x ∧ x/R x ≤ 1
  have he : |x/R x| ≤ 1 := by
    rw [abs_div,abs_of_pos hR,div_le_one hR]
    unfold R
    linarith
  exact abs_le.mp he

private theorem compact_norm_bound {E F : Type*} [TopologicalSpace E]
    [SeminormedAddCommGroup F] {K : Set E} (hK : IsCompact K) {f : E → F}
    (hf : ContinuousOn f K) :
    ∃ M ≥ (1:ℝ), ∀ x ∈ K, ‖f x‖ ≤ M := by
  obtain ⟨M,hM⟩ := (hK.image_of_continuousOn hf).isBounded.exists_norm_le
  exact ⟨|M|+1,by linarith [abs_nonneg M],fun x hx ↦
    (hM (f x) ⟨x,hx,rfl⟩).trans (by linarith [le_abs_self M])⟩

theorem norm_Tgrad (x : ℝ) (p : V) : ‖Tgrad x p‖ = T x p*log (R x) := by
  rw [Tgrad,norm_smul,shapeVec_norm,mul_one,Real.norm_of_nonneg]
  exact mul_nonneg (rpow_nonneg (R_pos x).le _) (log_nonneg (R_ge_one x))

theorem norm_Thess (x : ℝ) (p : V) : ‖Thess x p‖ = T x p*(log (R x))^2 := by
  rw [Thess,norm_smul,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,shapeVec_norm,
    mul_one,mul_one,Real.norm_of_nonneg]
  exact mul_nonneg (rpow_nonneg (R_pos x).le _) (sq_nonneg _)

theorem T_bound (x : ℝ) (p : V) (N : ℕ) (hp : p 2 ≤ N) : T x p ≤ R x^N := by
  unfold T
  rw [← rpow_natCast]
  exact rpow_le_rpow_of_exponent_le (R_ge_one x) hp

theorem Tgrad_bound (x : ℝ) (p : V) (N : ℕ) (hp : p 2 ≤ N) : ‖Tgrad x p‖ ≤ R x^(N+1) := by
  rw [norm_Tgrad,pow_succ]
  have hlog : log (R x) ≤ R x := by linarith [log_le_sub_one_of_pos (R_pos x)]
  exact mul_le_mul (T_bound x p N hp) hlog (log_nonneg (R_ge_one x)) (pow_nonneg (R_pos x).le _)

theorem Thess_bound (x : ℝ) (p : V) (N : ℕ) (hp : p 2 ≤ N) : ‖Thess x p‖ ≤ R x^(N+2) := by
  rw [norm_Thess,pow_add]
  have hlog : log (R x) ≤ R x := by linarith [log_le_sub_one_of_pos (R_pos x)]
  exact mul_le_mul (T_bound x p N hp) (pow_le_pow_left₀ (log_nonneg (R_ge_one x)) hlog 2)
    (sq_nonneg _) (pow_nonneg (R_pos x).le _)

/-- Rescaling the observation confines all derivatives of the remaining
factor to a compact set, giving a single polynomial Hessian envelope
on a compact smooth parameter set. -/
theorem compact_derivative_envelopes {K : Set V} (hK : IsCompact K) (hdom : K ⊆ smoothDomain) :
    ∃ B > (0:ℝ), ∃ N : ℕ, ∀ x q, q ∈ K →
      ‖hessian x q‖ ≤ B*(1+|x|)^N ∧ ‖score x q‖^2 ≤ B*(1+|x|)^N := by
  let A : Set W := Icc (-1) 1 ×ˢ Icc 0 1
  let S := A ×ˢ K
  have hS : IsCompact S := (isCompact_Icc.prod isCompact_Icc).prod hK
  have hSdom (u : W × V) (hu : u ∈ S) : u.2 ∈ smoothDomain := hdom hu.2
  obtain ⟨M0,hM0,h0⟩ := compact_norm_bound hK
    (f := scalarGrad base) (fun q hq ↦
      (grad_contDiffAt (base_contDiffAt (smooth_to_domain (hdom hq)))).continuousAt.continuousWithinAt)
  obtain ⟨M1,hM1,h1⟩ := compact_norm_bound hK
    (f := scalarHess base) (fun q hq ↦
      ((grad_contDiffAt (base_contDiffAt (smooth_to_domain (hdom hq)))).continuousAt_fderiv
        (by norm_num)).continuousWithinAt)
  obtain ⟨M2,hM2,h2⟩ := compact_norm_bound hS
    (f := fun u : W × V ↦ scaledLoss u.1 u.2) (fun u hu ↦
      (scaledLoss_contDiffAt (hSdom u hu) u.1).continuousAt.continuousWithinAt)
  obtain ⟨M3,hM3,h3⟩ := compact_norm_bound hS
    (f := fun u : W × V ↦ scalarGrad (scaledLoss u.1) u.2) (fun u hu ↦
      (scaledGrad_joint_contDiffAt (hSdom u hu) u.1).continuousAt.continuousWithinAt)
  obtain ⟨M4,hM4,h4⟩ := compact_norm_bound hS
    (f := fun u : W × V ↦ scalarHess (scaledLoss u.1) u.2) (fun u hu ↦
      (scaledHess_joint_continuousAt (hSdom u hu) u.1).continuousWithinAt)
  obtain ⟨Mv,hMv,hv⟩ := compact_norm_bound hK
    (f := fun p : V ↦ p 2) (PiLp.continuous_apply 2 _ 2).continuousOn
  obtain ⟨N,hN⟩ := exists_nat_ge Mv
  let M := M0+M1+M2+M3+M4+1
  have hM : 1 ≤ M := by dsimp [M]; linarith
  refine ⟨100*M^2,by positivity,2*(N+2),?_⟩
  intro x q hq
  have hSx : (warg x,q) ∈ S := ⟨warg_mem x,hq⟩
  have h0' : ‖scalarGrad base q‖ ≤ M := (h0 q hq).trans (by dsimp [M]; linarith)
  have h1' : ‖scalarHess base q‖ ≤ M := (h1 q hq).trans (by dsimp [M]; linarith)
  have h2' : ‖scaledLoss (warg x) q‖ ≤ M := (h2 (warg x,q) hSx).trans (by dsimp [M]; linarith)
  have h3' : ‖scalarGrad (scaledLoss (warg x)) q‖ ≤ M := (h3 (warg x,q) hSx).trans (by dsimp [M]; linarith)
  have h4' : ‖scalarHess (scaledLoss (warg x)) q‖ ≤ M := (h4 (warg x,q) hSx).trans (by dsimp [M]; linarith)
  have hv' : q 2 ≤ N := (le_abs_self _).trans ((hv q hq).trans hN)
  let Y := R x^(N+2)
  have hY : 1 ≤ Y := one_le_pow₀ (R_ge_one x)
  have hT : ‖T x q‖ ≤ Y := by
    rw [Real.norm_of_nonneg (show 0 ≤ T x q from rpow_nonneg (R_pos x).le _)]
    exact (T_bound x q N hv').trans (pow_le_pow_right₀ (R_ge_one x) (by omega))
  have hg : ‖Tgrad x q‖ ≤ Y :=
    (Tgrad_bound x q N hv').trans (pow_le_pow_right₀ (R_ge_one x) (by omega))
  have hh : ‖Thess x q‖ ≤ Y := Thess_bound x q N hv'
  have hs : ‖score x q‖ ≤ 3*M*Y := by
    unfold score
    calc
      _ ≤ ‖scalarGrad base q‖ + (‖T x q • scalarGrad (scaledLoss (warg x)) q‖+
        ‖scaledLoss (warg x) q • Tgrad x q‖) := (norm_sub_le _ _).trans
          (add_le_add le_rfl (norm_add_le _ _))
      _ ≤ M+(Y*M+M*Y) := by simp only [norm_smul]; gcongr
      _ ≤ _ := by nlinarith only [mul_nonneg (show 0 ≤ M by linarith) (show 0 ≤ Y-1 by linarith)]
  have hH : ‖hessian x q‖ ≤ 5*M*Y := by
    unfold hessian
    calc
      _ ≤ ‖scalarHess base q‖ + (‖T x q • scalarHess (scaledLoss (warg x)) q‖+
        ‖scaledLoss (warg x) q • Thess x q‖+
        ‖(innerSL ℝ (Tgrad x q)).smulRight (scalarGrad (scaledLoss (warg x)) q)‖+
        ‖(innerSL ℝ (scalarGrad (scaledLoss (warg x)) q)).smulRight (Tgrad x q)‖) := by
        refine (norm_sub_le _ _).trans (add_le_add le_rfl ?_)
        refine (norm_add_le _ _).trans (add_le_add ?_ le_rfl)
        exact (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
      _ ≤ M+(Y*M+M*Y+Y*M+M*Y) := by
        simp only [norm_smul,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm]
        gcongr
      _ ≤ _ := by nlinarith only [mul_nonneg (show 0 ≤ M by linarith) (show 0 ≤ Y-1 by linarith)]
  have he : (1+|x|)^(2*(N+2)) = Y^2 := by dsimp [Y,R]; rw [Nat.mul_comm 2 (N+2),pow_mul]
  rw [he]
  refine ⟨hH.trans ?_,(pow_le_pow_left₀ (norm_nonneg _) hs 2).trans ?_⟩
  · have hm : 1 ≤ M*Y := one_le_mul_of_one_le_of_one_le hM hY
    nlinarith only [mul_nonneg (show 0 ≤ M*Y by positivity) (show 0 ≤ M*Y-1 by linarith),
      show 0 ≤ M*Y by positivity]
  · nlinarith [show 0 ≤ M^2*Y^2 by positivity]

noncomputable def density (x : ℝ) (p : V) := exp (logDensity x p)
theorem density_pos (x : ℝ) (p : V) : 0 < density x p := exp_pos _
theorem density_measurable (p : V) : Measurable (fun x ↦ density x p) :=
  SgedKernel.density_measurable (chart p)
theorem logDensity_measurable (p : V) : Measurable (fun x ↦ logDensity x p) :=
  SgedKernel.logDensity_measurable (chart p)
theorem density_integral {p : V} (hp : p ∈ fullDomain) : (∫ x, density x p) = 1 :=
  SgedKernel.integral_density (chart_mem hp)
theorem density_integrable {p : V} (hp : p ∈ fullDomain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)
theorem probability {p : V} (hp : p ∈ fullDomain) : IsProbabilityMeasure (law p) :=
  SgedKernel.probability (chart_mem hp)
theorem law_eq (p : V) : law p = volume.withDensity (fun x ↦ ENNReal.ofReal (density x p)) := rfl
theorem law_null_iff (p : V) (S : Set ℝ) : law p S = 0 ↔ volume S = 0 :=
  SgedKernel.law_null_iff (chart p) S

noncomputable def gedVec (p : V) : GedRegular.V :=
  GedRegular.untuple (Ged.report (SgedKernel.totalChart (chart p)))

theorem gedVec_mem {p : V} (hp : p ∈ fullDomain) : gedVec p ∈ GedRegular.fullDomain := by
  have ht := SgedKernel.totalChart_mem (chart_mem hp)
  exact ⟨mul_pos ht.1 (Ged.reportFactor_pos _),ht.2⟩

theorem gedVec_continuousOn {K : Set V} (hdom : K ⊆ fullDomain) :
    ContinuousOn gedVec K := by
  have hc : ContinuousOn chart K :=
    fun p hp ↦ (chart_contDiffAt (hdom hp)).continuousAt.continuousWithinAt
  have ht : Continuous SgedKernel.totalChart := by unfold SgedKernel.totalChart SgedKernel.width; fun_prop
  exact (GedRegular.continuous_untuple.comp (Ged.continuous_report.comp ht)).comp_continuousOn hc

theorem density_le_ged {p : V} (hp : p ∈ fullDomain) (x : ℝ) :
    density x p ≤ 2*GedRegular.density x (gedVec p) := by
  have h := exp_le_exp.mpr (SgedKernel.logDensity_le_ged (chart_mem hp) x)
  rw [exp_add,exp_log (by norm_num : 0 < (2:ℝ))] at h
  have he : GedRegular.density x (gedVec p) = Ged.density (SgedKernel.totalChart (chart p)) x := by
    change exp (Ged.reportedLogDensity x
      (GedRegular.tuple (GedRegular.untuple (Ged.report (SgedKernel.totalChart (chart p)))))) = _
    have htuple (q : Ged.Parameter) : GedRegular.tuple (GedRegular.untuple q) = q := by
      rcases q with ⟨a,b,c⟩
      rfl
    rw [htuple]
    unfold Ged.reportedLogDensity
    rw [Ged.chart_report]
    rfl
  rw [he,mul_comm]
  exact h

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hdom : K ⊆ fullDomain) :
    ∃ C c : ℝ, 0 < C ∧ 0 < c ∧ ∀ x q, q ∈ K → density x q ≤ C*exp (-c*|x|) := by
  have hS := hK.image_of_continuousOn (gedVec_continuousOn hdom)
  obtain ⟨C,c,hC,hc,h⟩ := GedRegular.compact_density_envelope hS
    (show gedVec '' K ⊆ GedRegular.fullDomain by
      rintro q ⟨p,hp,rfl⟩; exact gedVec_mem (hdom hp))
  refine ⟨2*C,c,by positivity,hc,?_⟩
  intro x q hq
  calc
    _ ≤ 2*GedRegular.density x (gedVec q) := density_le_ged (hdom hq) x
    _ ≤ 2*(C*exp (-c*|x|)) := mul_le_mul_of_nonneg_left (h x _ ⟨q,hq,rfl⟩) (by norm_num)
    _ = _ := by ring

theorem power_integrable {p : V} (hp : p ∈ fullDomain) (N : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^N) (law p) := by
  obtain ⟨C,c,hC,hc,h⟩ := compact_density_envelope (K := {p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  rw [law_eq,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]
  apply ((GedRegular.weighted_exp_integrable c hc N).const_mul C).mono'
    ((density_measurable p).mul (by fun_prop : Measurable (fun x : ℝ ↦ (1+|x|)^N))).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*(1+|x|)^N‖ ≤ C*((1+|x|)^N*exp (-c*|x|))
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (by positivity))]
  calc
    _ ≤ (C*exp (-c*|x|))*(1+|x|)^N :=
      mul_le_mul_of_nonneg_right (h x p (by simp)) (by positivity)
    _ = _ := by ring

def parameter (p : V) (hp : p ∈ smoothDomain) : InteriorPoint V :=
  ⟨smoothDomain,smoothDomain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ smoothDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ smoothDomain ∧
      ∃ C c B : ℝ, ∃ N : ℕ, 0 < C ∧ 0 < c ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*exp (-c*|x|)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*(1+|x|)^N ∧ ‖score x q‖^2 ≤ B*(1+|x|)^N) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (smoothDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ smoothDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK (fun q hq ↦ toFull (smooth_to_domain (hsub hq)))
  obtain ⟨B,hB,N,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,C,c,B,N,hC,hc,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ smoothDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity score hessian) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ score_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q hq ↦ (hessian_continuous_obs (hball hq)).measurable,
    fun x ↦ B*(1+|x|)^N,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  exact (power_integrable (toFull (smooth_to_domain hp)) N).const_mul B

end Asymptotics.SgedRegular
end
