module

public import Asymptotics.Families.RateupSgedReportedMixed
public import Asymptotics.Convex.Quadratic
import all Asymptotics.Families.RateupSgedMixedChart
import all Asymptotics.Families.RateupSgedReportedMixed
import all Asymptotics.Families.RateupSgedJoinLimits
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.SgedFixedNormalizer
import Mathlib.Probability.Distributions.Gaussian.Multivariate

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.RateupSgedVector
open SgedSubunit Cusp RateupSgedMixedChart RateupSgedMixedContrast RateupGlobalWindows
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "W" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def e₀ : W := WithLp.toLp 2 ![1,0]
noncomputable def e₁ : W := WithLp.toLp 2 ![0,1]

theorem tangent_expansion {p : Parameter} {t₀ : W} (u : MixedChart p t₀) (y : W) :
    tangent u y=y 0 • tangent u e₀+y 1 • tangent u e₁ := by
  unfold tangent
  rw [← map_smul,← map_smul,← map_add]
  congr 1
  apply Prod.ext
  · simp
  · change y=y 0 • e₀+y 1 • e₁
    ext i
    fin_cases i <;> simp [e₀,e₁]

noncomputable def info {p : Parameter} {t₀ : W} (u : MixedChart p t₀) : Matrix (Fin 2) (Fin 2) ℝ :=
  let J := op (normHessian p)
  let a := tangent u e₀
  let b := tangent u e₁
  !![-⟪J a,a⟫,-⟪J b,a⟫;-⟪J a,b⟫,-⟪J b,b⟫]

theorem info_hermitian {p : Parameter} {t₀ : W} (u : MixedChart p t₀) : (info u).IsHermitian := by
  ext i j
  fin_cases i <;> fin_cases j <;> simp [info,Matrix.conjTranspose_apply]
  all_goals
    have H : ⟪op (normHessian p) (tangent u e₀),tangent u e₁⟫=⟪op (normHessian p) (tangent u e₁),tangent u e₀⟫ :=
      (information_inner_comm (normHessian_hermitian p) _ _).trans (real_inner_comm _ _)
    first | exact H | exact H.symm

theorem info_quad {p : Parameter} {t₀ : W} (u : MixedChart p t₀) (y : W) :
    ⟪op (info u) y,y⟫=information u y := by
  rw [real_inner_comm y (op (info u) y),Matrix.inner_toEuclideanCLM]
  unfold info information
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  rw [tangent_expansion u y]
  simp only [map_add,map_smul,inner_add_left,inner_add_right,real_inner_smul_left,real_inner_smul_right]
  ring

theorem info_posDef {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀) :
    (info u).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨info_hermitian u,?_⟩
  intro x hx
  let y : W := WithLp.toLp 2 x
  have hy : y≠0 := by
    intro H; exact hx (congrArg WithLp.ofLp H)
  have H := information_pos hp u hy
  rw [← info_quad,real_inner_comm,Matrix.inner_toEuclideanCLM] at H
  exact H

noncomputable def score {p : Parameter} {t₀ : W} (u : MixedChart p t₀) (x : ℝ) : W :=
  WithLp.toLp 2 ![mark u e₀ x,mark u e₁ x]

theorem score_inner {p : Parameter} {t₀ : W} (u : MixedChart p t₀) (x : ℝ) (y : W) :
    ⟪score u x,y⟫=mark u y x := by
  rw [show mark u y x=tangent u y 1*halfRateScore p true x+tangent u y 2*halfRateScore p false x from rfl,
    tangent_expansion u y]
  simp [score,mark,PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem score_moments {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀) :
    ScoreMoments (law p) (score u) (info u) := by
  let := probability hp
  refine ⟨info_posDef hp u,?_,?_,?_,?_⟩
  · unfold score
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i
    · exact (mark_moments hp u e₀).1
    · exact (mark_moments hp u e₁).1
  · intro y; simp_rw [score_inner]; exact (mark_moments hp u y).2.1
  · intro y; simp_rw [score_inner]; exact (mark_moments hp u y).2.2.1
  · intro y
    simp_rw [score_inner]
    obtain ⟨hm,hLp,h0,hvar⟩ := mark_moments hp u y
    rw [variance_of_integral_eq_zero hLp.aemeasurable h0,hvar,info_quad]

theorem normalized_inner {p : Parameter} {t₀ : W} (u : MixedChart p t₀) (sample : IIDSample P (law p))
    (n : ℕ) (w : Ω) (y : W) :
    ⟪normalizedScore sample (score u) n w,y⟫=normalizedScore sample (mark u y) n w := by
  unfold normalizedScore
  rw [real_inner_smul_left,sum_inner]
  simp_rw [score_inner,smul_eq_mul]

theorem nuisanceQ_eq {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (y : W) :
    nuisanceQ u sample n w y=⟪normalizedScore sample (score u) n w,y⟫-⟪op (info u) y,y⟫/2 := by
  unfold nuisanceQ widthQ
  rw [normalized_inner,mark_score_eq hp,info_quad]
  unfold information
  ring

noncomputable def oracle {p : Parameter} {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) :=
  op (info u)⁻¹ (normalizedScore sample (score u) n w)

theorem oracle_eq {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) :
    op (info u) (oracle u sample n w)=normalizedScore sample (score u) n w := by
  unfold oracle
  rw [← mul_apply_eq_comp,← map_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (info_posDef hp u).isUnit),map_one]
  rfl

theorem oracle_gap {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (y : W) :
    nuisanceQ u sample n w (oracle u sample n w)-nuisanceQ u sample n w y=
      ⟪op (info u) (y-oracle u sample n w),y-oracle u sample n w⟫/2 := by
  let b := oracle u sample n w
  rw [nuisanceQ_eq hp,nuisanceQ_eq hp,← oracle_eq hp u sample n w]
  change ⟪op (info u) b,b⟫-⟪op (info u) b,b⟫/2-
      (⟪op (info u) b,y⟫-⟪op (info u) y,y⟫/2)=_
  rw [map_sub,inner_sub_left,inner_sub_right,inner_sub_right]
  have H : ⟪op (info u) y,b⟫=⟪op (info u) b,y⟫ :=
    (information_inner_comm (info_hermitian u) _ _).trans (real_inner_comm _ _)
  change _=(⟪op (info u) y,y⟫-⟪op (info u) y,b⟫-(⟪op (info u) b,y⟫-⟪op (info u) b,b⟫))/2
  linarith

theorem oracle_tight {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) : BoundedInProbability P (oracle u sample) :=
  boundedInProbability_of_limit ((score_moments hp u).inverse_information_clt sample)

noncomputable def pack (z : ℝ×W) : V := WithLp.toLp 2 ![z.1,z.2 0,z.2 1]
noncomputable def unpack (v : V) : ℝ×W := (v 0,WithLp.toLp 2 ![v 1,v 2])

theorem pack_continuous : Continuous pack := by
  unfold pack
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact (PiLp.continuous_apply 2 _ 0).comp continuous_snd
  · exact (PiLp.continuous_apply 2 _ 1).comp continuous_snd

theorem unpack_continuous : Continuous unpack := by
  unfold unpack
  apply (PiLp.continuous_apply 2 _ 0).prodMk
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 1
  · exact PiLp.continuous_apply 2 _ 2

theorem unpack_pack (z : ℝ×W) : unpack (pack z)=z := by
  apply Prod.ext
  · rfl
  · ext i
    fin_cases i <;> rfl

theorem pack_inner (z : ℝ×W) (t : V) :
    ⟪pack z,t⟫=z.1*t 0+⟪z.2,WithLp.toLp 2 ![t 1,t 2]⟫ := by
  simp [pack,PiLp.inner_apply,Fin.sum_univ_three,Fin.sum_univ_two,mul_comm]
  ring

/-- A real coordinate and a two-dimensional vector are asymptotically
independent if every linear projection of the vector is jointly
independent of the real coordinate in the limit. -/
theorem joint_from_marks (X : ℕ→Ω→ℝ) (Y : ℕ→Ω→W) (L : ProbabilityMeasure ℝ) (Q : ProbabilityMeasure W)
    (hY : TendstoInDistribution Y atTop id (fun _ ↦ P) (Q:Measure W))
    (hmark : ∀ t : W,∃ M : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun n w ↦ (X n w,⟪Y n w,t⟫)) atTop id (fun _ ↦ P) ((L:Measure ℝ).prod (M:Measure ℝ))) :
    TendstoInDistribution (fun n w ↦ (X n w,Y n w)) atTop id (fun _ ↦ P) ((L:Measure ℝ).prod (Q:Measure W)) := by
  obtain ⟨M,hM⟩ := hmark 0
  have hXm (n : ℕ) : AEMeasurable (X n) P := measurable_fst.comp_aemeasurable (hM.forall_aemeasurable n)
  let VQ := (L:Measure ℝ).prod (Q:Measure W)
  have H : TendstoInDistribution (fun n w ↦ pack (X n w,Y n w)) atTop pack (fun _ ↦ P) VQ := by
    apply TendstoInDistribution.of_inner pack_continuous.measurable.aemeasurable
      (fun n ↦ pack_continuous.measurable.comp_aemeasurable ((hXm n).prodMk (hY.forall_aemeasurable n)))
    intro t
    let v : W := WithLp.toLp 2 ![t 1,t 2]
    let f (y : W) := ⟪y,v⟫
    have hf : Continuous f := continuous_id.inner continuous_const
    obtain ⟨M,hM⟩ := hmark v
    have hF := hY.continuous_comp hf
    have hMsnd := hM.continuous_comp continuous_snd
    have he : (Q:Measure W).map f=(M:Measure ℝ) := by
      have h := tendsto_nhds_unique hF.tendsto hMsnd.tendsto
      have h' := congrArg (fun m : ProbabilityMeasure ℝ ↦ (m:Measure ℝ)) h
      simpa only [ProbabilityMeasure.coe_mk,Function.comp_id,Measure.map_snd_prod,measure_univ,one_smul] using h'
    let g (z : ℝ×ℝ) := z.1*t 0+z.2
    have hg : Continuous g := (continuous_fst.mul continuous_const).add continuous_snd
    have H := hM.continuous_comp hg
    have hmap : VQ.map (fun z : ℝ×W ↦ ⟪pack z,t⟫)=((L:Measure ℝ).prod (M:Measure ℝ)).map g := by
      have hEq : (fun z : ℝ×W ↦ ⟪pack z,t⟫)=g ∘ Prod.map id f := by
        funext z
        exact pack_inner z t
      rw [hEq,← Measure.map_map hg.measurable (measurable_id.prodMap hf.measurable)]
      unfold VQ
      rw [← Measure.map_prod_map _ _ measurable_id hf.measurable,Measure.map_id,he]
    have hA := H.congr (fun n ↦ ae_of_all _ fun w ↦ (pack_inner (X n w,Y n w) t).symm)
      (ae_of_all _ fun _ ↦ rfl)
    refine ⟨hA.forall_aemeasurable,(pack_continuous.inner continuous_const).measurable.aemeasurable,?_⟩
    have hlim : (⟨VQ.map (fun z : ℝ×W ↦ ⟪pack z,t⟫),inferInstance⟩ : ProbabilityMeasure ℝ)=
        ⟨((L:Measure ℝ).prod (M:Measure ℝ)).map g,inferInstance⟩ := by
      apply Subtype.ext; exact hmap
    rw [hlim]
    exact hA.tendsto
  have H' := H.continuous_comp unpack_continuous
  exact H'.congr (fun _ ↦ ae_of_all _ fun _ ↦ unpack_pack _) (ae_of_all _ fun _ ↦ unpack_pack _)

theorem oracle_inner {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (t : W) :
    ⟪oracle u sample n w,t⟫=normalizedScore sample (mark u (op (info u)⁻¹ t)) n w := by
  unfold oracle
  rw [information_inner_comm (Matrix.posDef_inv_iff.mpr (info_posDef hp u)).isHermitian,normalized_inner]

theorem critical_mark_product {J I : ℝ} (hJ : 0≤J) (hI : 0≤I)
    (X S : ℕ→Ω→ℝ)
    (h : TendstoInDistribution (fun n w ↦ (X n w,S n w)) atTop
      (fun z : W ↦ (z 0/J,z 1)) (fun _ ↦ P)
      (multivariateGaussian 0 (Matrix.diagonal ![J,I]))) :
    TendstoInDistribution (fun n w ↦ (X n w,S n w)) atTop id (fun _ ↦ P)
      (((gaussianReal 0 J.toNNReal).map (fun x : ℝ ↦ x/J)).prod (gaussianReal 0 I.toNNReal)) := by
  let Q := multivariateGaussian (0:W) (Matrix.diagonal ![J,I])
  let L := (gaussianReal 0 J.toNNReal).map (fun x : ℝ ↦ x/J)
  have he : Q.map (fun z : W ↦ (z 0/J,z 1))=L.prod (gaussianReal 0 I.toNNReal) := by
    have hh : (fun z : W ↦ (z 0/J,z 1))=Prod.map (fun x : ℝ ↦ x/J) id ∘ (fun z : W ↦ (z 0,z 1)) := rfl
    have hm : Measurable (fun x : ℝ ↦ x/J) := continuous_id.div_const J |>.measurable
    have hn : Measurable (fun z : W ↦ (z 0,z 1)) := ((PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1)).measurable
    rw [hh,← Measure.map_map (hm.prodMap measurable_id) hn,
      show Q.map (fun z : W ↦ (z 0,z 1))=(gaussianReal 0 J.toNNReal).prod (gaussianReal 0 I.toNNReal) from
        RateupJointFunctional.diagonal_pair J I hJ hI,
      ← Measure.map_prod_map _ _ hm measurable_id,Measure.map_id]
  refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
  have hlim : (⟨Q.map (fun z : W ↦ (z 0/J,z 1)),inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=
      ⟨L.prod (gaussianReal 0 I.toNNReal),inferInstance⟩ := Subtype.ext he
  simp only [Measure.map_id]
  rw [← hlim]
  exact h.tendsto

theorem vector_oracle_critical {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) {t₀ : W}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (criticalStep n*X n w)+ε<joinContrast sample n w (criticalStep n*t)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ (X n w,oracle u sample n w)) atTop id (fun _ ↦ P)
      (((gaussianReal 0 (joinCriticalI p 1).toNNReal).map (fun x : ℝ ↦ x/joinCriticalI p 1)).prod
        (multivariateGaussian 0 (info u)⁻¹)) := by
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have h : 0<SgedKernel.density p p.2.1 := exp_pos _
    have hL := rpow_pos_of_pos hp.2.1 (-p.1)
    have hR := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  let L : ProbabilityMeasure ℝ := ⟨(gaussianReal 0 J.toNNReal).map (fun x : ℝ ↦ x/J),inferInstance⟩
  let Q : ProbabilityMeasure W := ⟨multivariateGaussian 0 (info u)⁻¹,inferInstance⟩
  apply joint_from_marks X (oracle u sample) L Q ((score_moments hp u).inverse_information_clt sample)
  intro t
  let v := op (info u)⁻¹ t
  obtain ⟨hs,hS,hS0,hSv⟩ := mark_moments hp u v
  have hI : 0 ≤ information u v := hSv ▸ integral_nonneg fun _ ↦ sq_nonneg _
  have H := RateupSgedMark.critical_approx_join_mark hp hv sample X hm ht hmax
    (mark u v) hs hS hS0 hI hSv
  let M : ProbabilityMeasure ℝ := ⟨gaussianReal 0 (information u v).toNNReal,inferInstance⟩
  refine ⟨M,?_⟩
  change TendstoInDistribution (fun n w ↦ (X n w,⟪oracle u sample n w,t⟫)) atTop id (fun _ ↦ P)
    (((gaussianReal 0 J.toNNReal).map (fun x : ℝ ↦ x/J)).prod (gaussianReal 0 (information u v).toNNReal))
  have H' := critical_mark_product hJ.le hI X (normalizedScore sample (mark u v)) H
  apply H'.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  change (X n w,normalizedScore sample (mark u v) n w)=(X n w,⟪oracle u sample n w,t⟫)
  rw [oracle_inner hp u sample n w t]

theorem vector_oracle_subcritical {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) {t₀ : W}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (subcriticalStep p.1 n*X n w)+ε<joinContrast sample n w (subcriticalStep p.1 n*t)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (RateupSubcriticalArgmax.sgedAmplitude p) L ∧
      TendstoInDistribution (fun n w ↦ (X n w,oracle u sample n w)) atTop id (fun _ ↦ P)
        ((L:Measure ℝ).prod (multivariateGaussian 0 (info u)⁻¹)) := by
  obtain ⟨L,hL,hX⟩ := RateupSgedJoinLimits.subcritical_approx_join_limit hp hv sample X hm ht hmax
  refine ⟨L,hL,?_⟩
  let Q : ProbabilityMeasure W := ⟨multivariateGaussian 0 (info u)⁻¹,inferInstance⟩
  apply joint_from_marks X (oracle u sample) L Q ((score_moments hp u).inverse_information_clt sample)
  intro t
  let v := op (info u)⁻¹ t
  obtain ⟨hs,hS,hS0,hSv⟩ := mark_moments hp u v
  have hI : 0 ≤ information u v := hSv ▸ integral_nonneg fun _ ↦ sq_nonneg _
  obtain ⟨L',hL',H⟩ := RateupSgedMark.subcritical_approx_join_mark hp hv sample X hm ht hmax
    (mark u v) hs hS hS0 hI hSv
  have hP := H.continuous_comp continuous_fst
  have he : L'=L := by
    have H' := tendsto_nhds_unique hP.tendsto hX.tendsto
    apply Subtype.ext
    have H'' := congrArg (fun q : ProbabilityMeasure ℝ ↦ (q:Measure ℝ)) H'
    simpa [Measure.map_fst_prod,Function.comp_def] using H''
  subst L'
  let M : ProbabilityMeasure ℝ := ⟨gaussianReal 0 (information u v).toNNReal,inferInstance⟩
  refine ⟨M,?_⟩
  change TendstoInDistribution (fun n w ↦ (X n w,⟪oracle u sample n w,t⟫)) atTop id (fun _ ↦ P)
    ((L:Measure ℝ).prod (gaussianReal 0 (information u v).toNNReal))
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  change (X n w,normalizedScore sample (mark u v) n w)=(X n w,⟪oracle u sample n w,t⟫)
  rw [oracle_inner hp u sample n w t]

theorem vector_oracle_margin {p : Parameter} (hp : p∈domain) {t₀ : W} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) :
    ∃ c>0,∀ n w y,c*‖y-oracle u sample n w‖^2≤
      nuisanceQ u sample n w (oracle u sample n w)-nuisanceQ u sample n w y := by
  obtain ⟨c,hc,hbound⟩ := exists_quadratic_lower_bound (op (info u))
    (fun y hy ↦ by rw [info_quad]; exact information_pos hp u hy)
  refine ⟨c/2,half_pos hc,fun n w y ↦ ?_⟩
  rw [oracle_gap hp]
  linarith only [hbound (y-oracle u sample n w)]

theorem vector_critical_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) {t₀ : W}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ) • ((m.estimate n w).2-t₀))) atTop id (fun _ ↦ P)
      (((gaussianReal 0 (joinCriticalI p 1).toNNReal).map (fun x : ℝ ↦ x/joinCriticalI p 1)).prod
        (multivariateGaussian 0 (info u)⁻¹)) := by
  let X (n : ℕ) (w : Ω) := Endpoint.criticalRate n*((m.estimate n w).1-p.2.1)
  let Y := localNuisance (t₀:=t₀) m
  let b := oracle u sample
  have hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+criticalStep n*X n w := by
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))] with n hn w
    dsimp [criticalStep,X]
    field_simp [hn.ne']
    <;> ring
  have ht := join_critical_tight hp hv u sample m hm
  have hmax := mixed_approx_join hp hv.le u sample m hm criticalStep
    (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) (criticalStep_tendsto.eventually self_mem_nhdsWithin)
    critical_rootN_step_zero X hX
  have hx (n : ℕ) : AEMeasurable (X n) P := (((m.measurable_estimate n).fst.sub_const _).const_mul _).aemeasurable
  have H := vector_oracle_critical hp hv u sample X hx ht hmax
  obtain ⟨c,hc,hgap⟩ := vector_oracle_margin hp u sample
  have he := nuisance_approx_linearization hp hv.le u sample m hm criticalStep
    (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) (criticalStep_tendsto.eventually self_mem_nhdsWithin)
    critical_rootN_step_zero X hX ht b (oracle_tight hp u sample) hc hgap
  have hy (n : ℕ) : AEMeasurable (Y n) P := (((m.measurable_estimate n).snd.sub_const t₀).const_smul (sqrt (n:ℝ))).aemeasurable
  apply limit_of_sub_tendstoInMeasure H (fun n ↦ (hx n).prodMk (hy n))
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  apply (he ε hε).congr
  intro n
  congr 1
  ext w
  simp [Prod.norm_def,Y,localNuisance,b,X]

theorem vector_subcritical_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) {t₀ : W}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (RateupSubcriticalArgmax.sgedAmplitude p) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ) • ((m.estimate n w).2-t₀))) atTop id (fun _ ↦ P)
        ((L:Measure ℝ).prod (multivariateGaussian 0 (info u)⁻¹)) := by
  let X (n : ℕ) (w : Ω) := (n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1)
  let Y := localNuisance (t₀:=t₀) m
  let b := oracle u sample
  have hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+subcriticalStep p.1 n*X n w := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn w
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [subcriticalStep,X]
    rw [← mul_assoc,← rpow_add hn',neg_add_cancel,rpow_zero,one_mul]
    ring
  have ht : BoundedInProbability P X := power_rate_boundedInProbability (m:=joinEstimate m) (by linarith [hp.1])
    (join_pow_rate hp hv u sample m hm)
  have hmax := mixed_approx_join hp hv.le u sample m hm (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds)
    ((subcriticalStep_tendsto hp.1).eventually self_mem_nhdsWithin) (subcritical_rootN_step_zero hp.1 hv) X hX
  have hx (n : ℕ) : AEMeasurable (X n) P := (((m.measurable_estimate n).fst.sub_const _).const_mul _).aemeasurable
  obtain ⟨L,hL,H⟩ := vector_oracle_subcritical hp hv u sample X hx ht hmax
  refine ⟨L,hL,?_⟩
  obtain ⟨c,hc,hgap⟩ := vector_oracle_margin hp u sample
  have he := nuisance_approx_linearization hp hv.le u sample m hm (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds)
    ((subcriticalStep_tendsto hp.1).eventually self_mem_nhdsWithin) (subcritical_rootN_step_zero hp.1 hv)
    X hX ht b (oracle_tight hp u sample) hc hgap
  have hy (n : ℕ) : AEMeasurable (Y n) P := (((m.measurable_estimate n).snd.sub_const t₀).const_smul (sqrt (n:ℝ))).aemeasurable
  apply limit_of_sub_tendstoInMeasure H (fun n ↦ (hx n).prodMk (hy n))
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  apply (he ε hε).congr
  intro n
  congr 1
  ext w
  simp [Prod.norm_def,Y,localNuisance,b,X]

section Reported
open RateupSgedReportedMixed
local notation "R" => SgedRegular.V

noncomputable def bothWidths (p : R) : W := WithLp.toLp 2 ![p 1,p 3]

noncomputable def bothWidthCoords (p : R) : WidthCoords p (bothWidths p) where
  widths := fun z ↦ (z 0,z 1)
  widths_measurable := ((PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1)).measurable
  widths_diff := by
    have H : ContDiff ℝ 2 (fun z : W ↦ (z 0,z 1)) :=
      (contDiff_piLp_apply 2).prodMk (contDiff_piLp_apply 2)
    exact H.contDiffAt.differentiableAt (by norm_num)
  truth := rfl
  extract := bothWidths
  extract_diff := by
    unfold bothWidths
    apply ContDiffAt.differentiableAt (n:=2) _ (by norm_num)
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i
    · exact contDiffAt_piLp_apply 2
    · exact contDiffAt_piLp_apply 2
  extract_eq := by
    intro t μ _ _
    ext i
    fin_cases i <;> rfl

/-- All three free reported coordinates at held shape: the join
contrast is fast and the two ordinary coordinates are exactly sd and skew. -/
theorem held_shape_critical_limit {p : R} (hp : p∈reportedDomain) (hv : p 2=1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (z.2 0) (z.2 1)))
      {z | 0<z.2 0 ∧ 0<z.2 1} m) :
    let u := freeMixedChart hp (bothWidthCoords p)
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*
        ((SgedRegular.chart (input p (m.estimate n w).1 ((m.estimate n w).2 0) ((m.estimate n w).2 1))).2.1-
          (SgedRegular.chart p).2.1),
      sqrt (n:ℝ) • ((m.estimate n w).2-bothWidths p))) atTop id (fun _ ↦ P)
      (((gaussianReal 0 (joinCriticalI (SgedRegular.chart p) 1).toNNReal).map
        (fun x : ℝ ↦ x/joinCriticalI (SgedRegular.chart p) 1)).prod
        (multivariateGaussian 0 (info u)⁻¹)) := by
  let v := bothWidthCoords p
  exact vector_critical_limit (SgedSubunit.chart_mem hp) (show (SgedRegular.chart p).1=1/2 from hv)
    (freeMixedChart hp v) sample (freeEstimate v m) (free_fit hp v sample m hm)

theorem held_shape_subcritical_limit {p : R} (hp : p∈reportedDomain) (hv : p 2<1/2)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω (ℝ×W))
    (hm : MaximizesInProbability sample (fun x z ↦ SgedRegular.logDensity x (input p z.1 (z.2 0) (z.2 1)))
      {z | 0<z.2 0 ∧ 0<z.2 1} m) :
    let u := freeMixedChart hp (bothWidthCoords p)
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p 2+1)
      (RateupSubcriticalArgmax.sgedAmplitude (SgedRegular.chart p)) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((SgedRegular.chart (input p (m.estimate n w).1 ((m.estimate n w).2 0) ((m.estimate n w).2 1))).2.1-
          (SgedRegular.chart p).2.1),
        sqrt (n:ℝ) • ((m.estimate n w).2-bothWidths p))) atTop id (fun _ ↦ P)
        ((L:Measure ℝ).prod (multivariateGaussian 0 (info u)⁻¹)) := by
  let v := bothWidthCoords p
  exact vector_subcritical_limit (SgedSubunit.chart_mem hp) (show (SgedRegular.chart p).1<1/2 from hv)
    (freeMixedChart hp v) sample (freeEstimate v m) (free_fit hp v sample m hm)

end Reported

end Asymptotics.RateupSgedVector
end
