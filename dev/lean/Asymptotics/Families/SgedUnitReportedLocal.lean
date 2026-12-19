module
public import Asymptotics.Families.SgedUnitReportedChart
public import Asymptotics.Chaining.HalfspaceScoreBound
public import Asymptotics.Families.SgedCuspLimit
import all Asymptotics.Families.SgedReportedChart
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open Asymptotics.Chaining
local notation "V" => SgedRegular.V
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def unitReportedCriterion (p : V) (e : Fin k ↪ Fin 4) (x : ℝ) (z : F) :=
  SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)
noncomputable def unitReportedScore (p : V) (e : Fin k ↪ Fin 4) (x : ℝ) : F :=
  (fderiv ℝ (unitReportedToRate p e) (Held.freeTruth e p)).adjoint (unitScore (SgedRegular.chart p) x)
noncomputable def unitReportedInformation (p : V) (e : Fin k ↪ Fin 4) : Matrix (Fin k) (Fin k) ℝ :=
  Held.information (fderiv ℝ (unitReportedToRate p e) (Held.freeTruth e p)) (unitInformation (SgedRegular.chart p))

theorem unitReportedScore_moments {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1) (e : Fin k ↪ Fin 4) :
    ScoreMoments (SgedRegular.law p) (unitReportedScore p e) (unitReportedInformation p e) :=
  Held.scoreMoments_restrict (unitScore_moments (chart_mem ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩) hv)
    _ (unitReported_derivative_injective hp hv e)

theorem unitReportedCriterion_C1 {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1) (e : Fin k ↪ Fin 4)
    {x : ℝ} (hx : x≠(SgedRegular.chart p).2.1) :
    ContDiffAt ℝ 1 (unitReportedCriterion p e x) (Held.freeTruth e p) ∧
      HasFDerivAt (unitReportedCriterion p e x) (innerSL ℝ (unitReportedScore p e x)) (Held.freeTruth e p) := by
  let t := Held.freeTruth e p
  let q := SgedRegular.chart p
  have hp' : p∈reportedDomain := ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩
  have hq := chart_mem hp'
  have ht : Held.chart (Held.includeCoordinates e) p t t=p := by simp [Held.chart]
  have hf := unitReportedToRate_contDiffAt hp' e (by rwa [ht])
  have hf0 := unitReportedToRate_truth hp hv e
  have hC : ContDiffAt ℝ 1 (unitCriterion q x) (unitReportedToRate p e t) := by
    rw [show unitReportedToRate p e t=unitTruth q from hf0]
    exact unitCriterion_contDiffAt hq (unitTruth_mem q) hx
  have hd : HasFDerivAt (unitCriterion q x) (innerSL ℝ (unitScore q x)) (unitReportedToRate p e t) := by
    rw [show unitReportedToRate p e t=unitTruth q from hf0]
    exact unitCriterion_deriv hq hv hx
  have hEq : unitReportedCriterion p e x=ᶠ[𝓝 t] unitCriterion q x ∘ unitReportedToRate p e := by
    have hmap : ContinuousAt (Held.chart (Held.includeCoordinates e) p t) t := by unfold Held.chart;fun_prop
    filter_upwards [hmap.eventually (reportedDomain_open.mem_nhds (by rwa [ht] : Held.chart (Held.includeCoordinates e) p t t ∈ reportedDomain))] with z hz
    exact (unitReportedCriterion_eq hp' e hz x).symm
  refine ⟨(hC.comp t (hf.of_le (by norm_num))).congr_of_eventuallyEq hEq,?_⟩
  apply ((hd.comp t (hf.differentiableAt (by norm_num)).hasFDerivAt).congr_of_eventuallyEq hEq).congr_fderiv
  ext z
  change ⟪unitScore q x,(fderiv ℝ (unitReportedToRate p e) t) z⟫=⟪unitReportedScore p e x,z⟫
  exact (ContinuousLinearMap.adjoint_inner_left _ _ _).symm

theorem unitReportedCriterion_measurable (p : V) (e : Fin k ↪ Fin 4) (z : F) :
    Measurable (fun x ↦ unitReportedCriterion p e x z) := SgedRegular.logDensity_measurable _

theorem unitReportedCriterion_joint_measurable (p : V) (e : Fin k ↪ Fin 4) :
    Measurable (Function.uncurry (unitReportedCriterion p e)) := by
  let f := SgedRegular.chart ∘ Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  have hf : Measurable f := SgedRegular.chart_measurable.comp (by unfold Held.chart;fun_prop)
  have hG : Measurable (fun z : F ↦ Gamma (1+1/(f z).1)) := SgedRegular.gamma_measurable.comp (by fun_prop)
  have hW : Measurable (fun z : F ↦ SgedKernel.width (f z)) := by unfold SgedKernel.width;fun_prop
  have hN := hW.log.neg.sub hG.log
  have hL : Measurable (fun a : ℝ×F ↦ (max ((f a.2).2.1-a.1) 0/(f a.2).2.2.1)^((f a.2).1)) := by fun_prop
  have hR : Measurable (fun a : ℝ×F ↦ (max (a.1-(f a.2).2.1) 0/(f a.2).2.2.2)^((f a.2).1)) := by fun_prop
  exact (hN.comp measurable_snd).sub (hL.add hR)

theorem unitReported_local_lip {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2) :
    ∃ r>0, (∀ z∈Metric.closedBall (Held.freeTruth e p) r, Held.freeTruth e p i≤z i → z∈unitReportedSlice p e) ∧
      ∃ M≥1, ∀ x z z', z∈Metric.closedBall (Held.freeTruth e p) r → z'∈Metric.closedBall (Held.freeTruth e p) r →
        z∈unitReportedSlice p e → z'∈unitReportedSlice p e →
        |unitReportedCriterion p e x z-unitReportedCriterion p e x z'|≤M*(1+|x|)^3*‖z-z'‖ := by
  let t := Held.freeTruth e p
  let f := unitReportedToRate p e
  let g := Held.chart (Held.includeCoordinates e) p t
  let q := SgedRegular.chart p
  have hp' : p∈reportedDomain := ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩
  have hq := chart_mem hp'
  have ht : g t=p := by simp [g,Held.chart]
  have hf := unitReportedToRate_contDiffAt hp' e (by rwa [ht] : g t∈reportedDomain)
  have hf0 : f t=unitTruth q := unitReportedToRate_truth hp hv e
  have hgc : Continuous g := by unfold g Held.chart;fun_prop
  obtain ⟨R,hR,_,_,M,hM,hLip⟩ := unitCriterion_lip hq
  obtain ⟨C,U,hU,hL⟩ := (hf.hasStrictFDerivAt (hf.differentiableAt (by norm_num)).hasFDerivAt (by norm_num)).exists_lipschitzOnWith
  have hV : f ⁻¹' Metric.ball (unitTruth q) R ∈ 𝓝 t :=
    hf.continuousAt.preimage_mem_nhds (by change _ ∈ 𝓝 (f t); rw [hf0]; exact Metric.ball_mem_nhds _ hR)
  have hW : g ⁻¹' reportedDomain ∈ 𝓝 t :=
    hgc.continuousAt.preimage_mem_nhds (by rw [ht]; exact reportedDomain_open.mem_nhds hp')
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (inter_mem hW (inter_mem hV hU))
  have hsub' : Metric.closedBall t (r/2)⊆g ⁻¹' reportedDomain ∩ (f ⁻¹' Metric.ball (unitTruth q) R ∩ U) :=
    (Metric.closedBall_subset_ball (by linarith)).trans hsub
  have hti : t i=1 := by change p (e i)=1; rwa [hi]
  refine ⟨r/2,half_pos hr,?_,M*((C:ℝ)+1),by nlinarith [show 0≤(C:ℝ) from C.property],?_⟩
  · intro z hz hzi
    have hz' : g z∈reportedDomain := (hsub' hz).1
    refine ⟨hz'.1,?_,hz'.2.2⟩
    change 1≤g z 2
    rw [← hi,Held.chart_free]
    exact hti ▸ hzi
  · intro x z z' hz hz' hD hD'
    have h1 := hsub' hz
    have h2 := hsub' hz'
    unfold unitReportedCriterion
    rw [← unitReportedCriterion_eq hp' e h1.1 x,← unitReportedCriterion_eq hp' e h2.1 x]
    have hl := hLip x (f z) (f z') (Metric.ball_subset_closedBall h1.2.1) (Metric.ball_subset_closedBall h2.2.1)
      (unitReportedToRate_mem hp e hD) (unitReportedToRate_mem hp e hD')
    have hc := (lipschitzOnWith_iff_norm_sub_le.mp hL) h1.2.2 h2.2.2
    refine hl.trans ?_
    have hh : ‖f z-f z'‖≤((C:ℝ)+1)*‖z-z'‖ := hc.trans (mul_le_mul_of_nonneg_right (by linarith) (norm_nonneg _))
    exact (mul_le_mul_of_nonneg_left hh (by positivity [show 0≤M by linarith])).trans_eq (by ring)

theorem unitReported_envelopes {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2) :
    ∃ r>0, (∀ z∈Metric.closedBall (Held.freeTruth e p) r, Held.freeTruth e p i≤z i → z∈unitReportedSlice p e) ∧
      ∃ B E : ℝ→ℝ, (∀ x,0≤B x) ∧ MemLp B 6 (SgedRegular.law p) ∧ Integrable E (SgedRegular.law p) ∧
      (∀ x,‖unitReportedScore p e x‖≤B x) ∧
      (∀ x z z', z∈Metric.closedBall (Held.freeTruth e p) r → z'∈Metric.closedBall (Held.freeTruth e p) r →
        z∈unitReportedSlice p e → z'∈unitReportedSlice p e →
        |unitReportedCriterion p e x z-unitReportedCriterion p e x z'|≤B x*‖z-z'‖) ∧
      (∀ z∈unitReportedSlice p e, ‖z-Held.freeTruth e p‖≤r → ∀ x,
        ((1+exp (unitReportedCriterion p e x z-unitReportedCriterion p e x (Held.freeTruth e p)))/2)*(B x)^2+(B x)^2/2≤E x) := by
  let t := Held.freeTruth e p
  let g := Held.chart (Held.includeCoordinates e) p t
  let D := unitReportedSlice p e
  let ℓ := unitReportedCriterion p e
  let q := SgedRegular.chart p
  have ht : g t=p := by simp [g,Held.chart]
  have htD : t∈D := by change g t∈SgedRegular.fullDomain; rwa [ht]
  obtain ⟨r,hr,hball,M,hM,hLip⟩ := unitReported_local_lip hp hv e i hi
  let M' := M+‖unitReportedScore p e q.2.1‖
  let B x := M'*(1+|x|)^3
  have hM' : 1≤M' := by dsimp [M']; linarith [norm_nonneg (unitReportedScore p e q.2.1)]
  have hB (x : ℝ) : 0≤B x := by dsimp [B]; positivity [show 0≤M' by linarith]
  have hL (x : ℝ) (z z' : F) (hz : z∈Metric.closedBall t r) (hz' : z'∈Metric.closedBall t r)
      (hzD : z∈D) (hzD' : z'∈D) : |ℓ x z-ℓ x z'|≤B x*‖z-z'‖ :=
    (hLip x z z' hz hz' hzD hzD').trans (by unfold B M';gcongr; exact le_add_of_nonneg_right (norm_nonneg _))
  have hS (x : ℝ) : ‖unitReportedScore p e x‖≤B x := by
    by_cases hx : x=q.2.1
    · rw [hx]
      have hX : 1≤(1+|q.2.1|)^3 := one_le_pow₀ (by linarith [abs_nonneg q.2.1])
      exact (show ‖unitReportedScore p e q.2.1‖≤M' by dsimp [M'];linarith).trans
        (by dsimp [B]; nlinarith [mul_nonneg (show 0≤M' by linarith) (sub_nonneg.mpr hX)])
    · have h := unitReportedCriterion_C1 hp hv e hx
      exact norm_score_of_half_lip i hr (hB x) h.1 h.2 (fun z hz hi' ↦
        hL x z t hz (Metric.mem_closedBall_self hr.le) (hball z hz hi') htD)
  let K := g '' (Metric.closedBall t r ∩ {z : F | t i≤z i})
  have hK : IsCompact K := (isCompact_closedBall t r |>.inter_right
    (isClosed_le continuous_const (PiLp.continuous_apply 2 _ i))).image (by unfold g Held.chart;fun_prop)
  have hKD : K⊆SgedRegular.fullDomain := by
    rintro z ⟨u,hu,rfl⟩
    exact hball u hu.1 hu.2
  obtain ⟨C,c,hC,hc,hD⟩ := SgedRegular.compact_density_envelope hK hKD
  let E x := 2*C*M'^2*((1+|x|)^6*exp (-c*|x|))/SgedRegular.density x p
  have hBLp : MemLp B 6 (SgedRegular.law p) := by
    apply (integrable_norm_rpow_iff (p := (6:ℝ≥0∞)) (by unfold B;fun_prop) (by norm_num) (by simp)).mp
    have h := (SgedRegular.power_integrable hp 18).const_mul (M'^6)
    convert h using 1
    ext x
    rw [Real.norm_of_nonneg (hB x),ENNReal.toReal_ofNat,show (6:ℝ)=(6:ℕ) by norm_num,rpow_natCast]
    unfold B
    ring
  have hEi : Integrable E (SgedRegular.law p) := by
    rw [SgedRegular.law_eq,integrable_withDensity_iff_integrable_smul' (SgedRegular.density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (SgedRegular.density_pos _ p).le,smul_eq_mul]
    have he (x : ℝ) : SgedRegular.density x p*E x=2*C*M'^2*((1+|x|)^6*exp (-c*|x|)) := by
      dsimp [E]
      field_simp [(SgedRegular.density_pos x p).ne']
    simpa only [he] using (GedRegular.weighted_exp_integrable c hc 6).const_mul (2*C*M'^2)
  refine ⟨r,hr,hball,B,E,hB,hBLp,hEi,hS,hL,?_⟩
  intro z hz hnorm x
  have hzK : g z∈K := ⟨z,⟨by simpa [Metric.mem_closedBall,dist_eq_norm] using hnorm,unitReportedSlice_half hv e i hi z hz⟩,rfl⟩
  have hpK : p∈K := ⟨t,⟨Metric.mem_closedBall_self hr.le,show t i≤t i from le_rfl⟩,ht⟩
  change ((1+exp (SgedRegular.logDensity x (g z)-SgedRegular.logDensity x (g t)))/2)*(B x)^2+(B x)^2/2≤E x
  rw [ht,SgedRegular.exp_contrast]
  unfold E
  apply (le_div_iff₀ (SgedRegular.density_pos x p)).mpr
  have he : (B x)^2=M'^2*(1+|x|)^6 := by unfold B;ring
  have heq : (((1+SgedRegular.density x (g z)/SgedRegular.density x p)/2)*(B x)^2+(B x)^2/2)*SgedRegular.density x p=
      (SgedRegular.density x p+SgedRegular.density x (g z)/2)*(B x)^2 := by
    field_simp [(SgedRegular.density_pos x p).ne'];ring
  rw [heq]
  have hle : SgedRegular.density x p+SgedRegular.density x (g z)/2≤2*(C*exp (-c*|x|)) := by
    linarith [hD x p hpK,hD x _ hzK,SgedRegular.density_pos x (g z)]
  exact (mul_le_mul_of_nonneg_right hle (sq_nonneg _)).trans_eq (by rw [he];ring)
end Asymptotics.SgedSubunit
end
