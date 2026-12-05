module

public import Asymptotics.Families.TwoPieceStudentNormalHessian
public import Asymptotics.Families.TwoPieceStudentT2Limit
public import Asymptotics.Face.Local

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalLimit

open TwoPieceStudentRegular (chartDomain chartLog)
open TwoPieceStudentFace (law)
open TwoPieceStudentNormalInformation (score information information_posDef scoreMoments)
open TwoPieceStudentNormalLocal (gradient gradient_normal gradient_deriv)
open Face FaceHessianCommon
local notation "V" => TwoPieceStudentRegular.V
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem empirical_coord {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (sample : IIDSample P (law p)) (g : ℝ → V) (n : ℕ) (w : Ω) (j : Fin 4) :
    empiricalMean sample (fun x ↦ g x j) n w=empiricalMean sample g n w j := by
  change _=pr j (empiricalMean sample g n w)
  simp [empiricalMean,map_smul,map_sum]

theorem score_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ q∈chartDomain, ‖q-p‖≤r →
      ‖empiricalMean sample (fun x ↦ gradient x q) n w -
        empiricalMean sample (score p) n w + op (information p) (q-p)‖≤ε*‖q-p‖ := by
  have h (j : Fin 4) := TwoPieceStudentNormalEnvelope.relative_score_lln hp ht sample j
    (show 0<ε/4 by positivity)
  choose r hr h using h
  let R := Finset.univ.inf' Finset.univ_nonempty r
  have hR : 0<R := (Finset.lt_inf'_iff _).mpr (fun j _ ↦ hr j)
  refine ⟨R,hR,?_⟩
  have hae := ae_all_iff.mpr h
  filter_upwards [hae] with w hw
  have he := Filter.eventually_all.mpr hw
  filter_upwards [he] with n hn
  intro q hq hd
  let v := empiricalMean sample (fun x ↦ gradient x q) n w -
    empiricalMean sample (score p) n w + op (information p) (q-p)
  have hb (j : Fin 4) : ‖v j‖≤ε/4*‖q-p‖ := by
    have hh := hn j q hq (hd.trans (Finset.inf'_le _ (Finset.mem_univ j)))
    rw [TwoPieceStudentNormalHessian.mean_hessian_row hp ht j] at hh
    have hg : (fun x ↦ gradient x p)=score p := funext (gradient_normal hp ht)
    rw [empirical_coord,empirical_coord,hg] at hh
    simpa [v,sub_neg_eq_add,Real.norm_eq_abs,sub_eq_add_neg,add_assoc] using hh
  calc
    _ ≤ ∑ j : Fin 4, ‖v j‖ := TwoPieceStudentNormalEnvelope.norm_le_sum _
    _ ≤ ∑ _ : Fin 4, ε/4*‖q-p‖ := Finset.sum_le_sum fun j _ ↦ hb j
    _ = _ := by simp; ring


theorem information_symmetric (p : V) (v w : V) :
    ⟪op (information p) v,w⟫_ℝ=⟪op (information p) w,v⟫_ℝ := by
  rw [real_inner_comm w (op (information p) v),real_inner_comm v (op (information p) w),Matrix.inner_toEuclideanCLM,Matrix.inner_toEuclideanCLM]
  simp only [dotProduct,Matrix.mulVec,Finset.sum_mul,Finset.mul_sum]
  rw [Finset.sum_comm]
  apply Finset.sum_congr rfl
  intro i _
  apply Finset.sum_congr rfl
  intro j _
  unfold information
  rw [covariance_comm]
  ring

theorem sample_expansion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {n : ℕ} (hn : 0<n) (w : Ω)
    {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hu : ∀ q∈chartDomain, ‖q-p‖≤r →
      ‖empiricalMean sample (fun x ↦ gradient x q) n w -
        empiricalMean sample (score p) n w + op (information p) (q-p)‖≤ε*‖q-p‖)
    {q : V} (hq : q∈chartDomain) (hdist : ‖q-p‖≤r) :
    let a := Real.sqrt (n:ℝ) • (q-p)
    |(sampleLogLikelihood sample chartLog n w p-sampleLogLikelihood sample chartLog n w q)-
      (⟪op (information p) a,a⟫_ℝ/2-⟪normalizedScore sample (score p) n w,a⟫_ℝ)|
      ≤ε*‖a‖^2 := by
  dsimp only
  let J := op (information p)
  let G (q : V) := ∑ i ∈ Finset.range n,gradient (sample.obs i w) q
  let F (q : V) := sampleLogLikelihood sample chartLog n w q+(n:ℝ)*(⟪J (q-p),q-p⟫_ℝ/2)
  let D (q : V) := innerSL ℝ (G q+(n:ℝ) • J (q-p))
  have hg : (fun x ↦ gradient x p)=score p := funext (gradient_normal hp ht)
  have hd (q : V) (hq : q∈chartDomain) : HasFDerivWithinAt F (D q) chartDomain q := by
    have h₁ : HasFDerivWithinAt (sampleLogLikelihood sample chartLog n w) (innerSL ℝ (G q)) chartDomain q := by
      dsimp only [G]
      rw [map_sum]
      exact HasFDerivWithinAt.fun_sum fun i _ ↦ gradient_deriv hq (sample.obs i w)
    have h₂ := ((RelativeScoreLLN.quadratic_deriv J (information_symmetric p) p q).const_mul (n:ℝ)).hasFDerivWithinAt (s:=chartDomain)
    have hh := h₁.add h₂
    change HasFDerivWithinAt (sampleLogLikelihood sample chartLog n w +
      fun q ↦ (n:ℝ)*(⟪J (q-p),q-p⟫_ℝ/2)) (D q) chartDomain q
    simpa only [D,map_add,map_smul] using hh
  have hlin (q : V) (hq : q∈chartDomain) (hqr : ‖q-p‖≤r) :
      ‖D q-D p‖≤((n:ℝ)*ε)*‖q-p‖ := by
    have hD : D q-D p=innerSL ℝ (G q-G p+(n:ℝ) • J (q-p)) := by
      dsimp [D]
      simp only [sub_self,map_zero,smul_zero,add_zero,map_add,map_sub]
      abel
    rw [hD,innerSL_apply_norm]
    have hh := mul_le_mul_of_nonneg_left (hu q hq hqr) (show 0≤(n:ℝ) by positivity)
    rw [← Real.norm_of_nonneg (show 0≤(n:ℝ) by positivity),← norm_smul] at hh
    have hEq : (n:ℝ) • (empiricalMean sample (fun x ↦ gradient x q) n w -
        empiricalMean sample (score p) n w + J (q-p)) =
        G q-G p+(n:ℝ) • J (q-p) := by
      rw [← hg]
      simp only [empiricalMean,smul_add,smul_sub,smul_smul,
        mul_inv_cancel₀ (show (n:ℝ)≠0 by exact_mod_cast hn.ne'),one_smul,G]
    rw [hEq,Real.norm_of_nonneg (show 0≤(n:ℝ) by positivity)] at hh
    simpa only [mul_assoc] using hh
  let K := chartDomain∩Metric.closedBall p ‖q-p‖
  have hpK : p∈K := ⟨hp,Metric.mem_closedBall_self (norm_nonneg _)⟩
  have hqK : q∈K := ⟨hq,by simp [dist_eq_norm]⟩
  have hKconv : Convex ℝ K := TwoPieceStudentT2.chart_convex.inter (convex_closedBall _ _)
  have hL : 0≤(n:ℝ)*ε := by positivity
  have H := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le'
    (f := F) (s := K) (φ := D p) (C := ((n:ℝ)*ε)*‖q-p‖)
    (fun u hu ↦ (hd u hu.1).mono inter_subset_left)
    (fun u hu ↦ (hlin u hu.1 ((by simpa [dist_eq_norm] using hu.2 : ‖u-p‖≤‖q-p‖).trans hdist)).trans
      (mul_le_mul_of_nonneg_left (by simpa [dist_eq_norm] using hu.2) hL))
    hKconv hpK hqK
  have hb : |C1RemainderCommon.err F p (D p) q|≤(n:ℝ)*ε*‖q-p‖^2 := by
    simpa [C1RemainderCommon.err,Real.norm_eq_abs,pow_two,mul_assoc] using H
  let a := Real.sqrt (n:ℝ) • (q-p)
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 := Real.sq_sqrt (show 0≤(n:ℝ) by positivity)
  have hquad : ⟪J a,a⟫_ℝ=(n:ℝ)*⟪J (q-p),q-p⟫_ℝ := by
    dsimp [a]
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,← mul_assoc,← pow_two,hs2]
  have hscore : ⟪normalizedScore sample (score p) n w,a⟫_ℝ=⟪G p,q-p⟫_ℝ := by
    rw [← hg]
    unfold normalizedScore a G
    rw [real_inner_smul_left,real_inner_smul_right,← mul_assoc,inv_mul_cancel₀ hs.ne',one_mul]
  have hnorm : ‖a‖^2=(n:ℝ)*‖q-p‖^2 := by
    unfold a
    rw [norm_smul,Real.norm_of_nonneg hs.le,mul_pow,hs2]
  change |(sampleLogLikelihood sample chartLog n w p-sampleLogLikelihood sample chartLog n w q)-
    (⟪J a,a⟫_ℝ/2-⟪normalizedScore sample (score p) n w,a⟫_ℝ)|≤ε*‖a‖^2
  rw [hquad,hscore,hnorm]
  have he : sampleLogLikelihood sample chartLog n w p-sampleLogLikelihood sample chartLog n w q-
    ((n:ℝ)*⟪J (q-p),q-p⟫_ℝ/2-⟪G p,q-p⟫_ℝ)=
      -C1RemainderCommon.err F p (D p) q := by
    simp [C1RemainderCommon.err,F,D]
    ring
  rw [he,abs_neg]
  exact hb.trans (by ring_nf; exact le_rfl)


theorem score_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Tendsto (fun n ↦ P {w | ¬ ∀ q∈chartDomain, ‖q-p‖≤r →
      ‖empiricalMean sample (fun x ↦ gradient x q) n w -
        empiricalMean sample (score p) n w + op (information p) (q-p)‖≤ε*‖q-p‖}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hae⟩ := score_lln hp ht sample hε
  let K := chartDomain∩Metric.closedBall p r
  let F (n : ℕ) (w : Ω) (q : K) :=
    ‖empiricalMean sample (fun x ↦ gradient x q.val) n w -
      empiricalMean sample (score p) n w + op (information p) (q.val-p)‖
  let G (n : ℕ) := {w | ∀ q : K, F n w q≤ε*‖q.val-p‖}
  have hcont (n : ℕ) (w : Ω) : Continuous (F n w) := by
    have hc (i : ℕ) : Continuous (fun q : K ↦ gradient (sample.obs i w) q.val) :=
      ((TwoPieceStudentNormalEnvelope.gradient_continuousOn _).mono
        (show K⊆chartDomain from inter_subset_left)).domRestrict
    have hs : Continuous (fun q : K ↦ empiricalMean sample (fun x ↦ gradient x q.val) n w) :=
      (continuous_finsetSum _ (fun i _ ↦ hc i)).const_smul (n:ℝ)⁻¹
    exact ((hs.sub continuous_const).add
      ((op (information p)).continuous.comp (continuous_subtype_val.sub continuous_const))).norm
  obtain ⟨A,hA,hdense⟩ := TopologicalSpace.exists_countable_dense K
  letI : Countable A := hA
  have hEq (n : ℕ) : G n=⋂ a : A,{w | F n w a.val≤ε*‖a.val.val-p‖} := by
    ext w
    simp only [G,mem_setOf_eq,mem_iInter]
    constructor
    · intro h a
      exact h a.val
    · intro h q
      let B : Set K := {u | F n w u≤ε*‖u.val-p‖}
      have hc : IsClosed B := isClosed_le (hcont n w)
        (continuous_const.mul ((continuous_subtype_val.sub continuous_const).norm))
      have hs : A⊆B := fun a ha ↦ h ⟨a,ha⟩
      have hcl := hc.closure_subset_iff.mpr hs
      rw [hdense.closure_eq] at hcl
      exact hcl (mem_univ q)
  have hm (n : ℕ) : NullMeasurableSet (G n) P := by
    rw [hEq]
    apply NullMeasurableSet.iInter
    intro a
    have h1 : AEMeasurable (fun w ↦ empiricalMean sample (fun x ↦ gradient x a.val.val) n w) P :=
      (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (TwoPieceStudentNormalEnvelope.gradient_measurable a.val.prop.1).comp_aemeasurable
        (sample.law i).aemeasurable)).const_smul (n:ℝ)⁻¹
    have h2 : AEMeasurable (fun w ↦ empiricalMean sample (score p) n w) P :=
      (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (TwoPieceStudentNormalInformation.score_continuous p).measurable.comp_aemeasurable
        (sample.law i).aemeasurable)).const_smul (n:ℝ)⁻¹
    exact nullMeasurableSet_le (((h1.sub h2).add_const _).norm) aemeasurable_const
  have hgood : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w∈G n := by
    filter_upwards [hae] with w hw
    filter_upwards [hw] with n hn
    intro q
    exact hn q.val q.prop.1 (by simpa [dist_eq_norm] using q.prop.2)
  refine ⟨r,hr,?_⟩
  have hlim := nullEvent_failure hm hgood
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hg
  apply hw
  intro q hq hdist
  exact hg ⟨q,hq,Metric.mem_closedBall.mpr (by rwa [dist_eq_norm])⟩

theorem local_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) {D : Set V} (hD : D⊆chartDomain) :
    ∃ r>0, Tendsto (fun n ↦ P {w | ¬ ∀ h∈Face.localDomain D p n, ‖h‖≤Face.scale n*r →
      |contrast sample chartLog p n w h -
        criterion (op (information p)) (normalizedScore sample (score p) n w) h|
        ≤ ε*‖h‖^2}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hE⟩ := score_event hp ht sample hε
  refine ⟨r,hr,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  apply hw
  intro h hh hnorm
  let q := Face.localMap p n h
  have hq : q∈chartDomain := hD hh
  have hdiff : q-p=(Face.scale n)⁻¹ • h := by simp [q,add_sub_cancel_left]
  have hqr : ‖q-p‖≤r := by
    rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),← div_eq_inv_mul]
    exact (div_le_iff₀ (Face.scale_pos n)).2 (by simpa [mul_comm] using hnorm)
  have he : Real.sqrt (n:ℝ) • (q-p)=h := by
    rw [hdiff,← Face.scale_eq hn,smul_smul,mul_inv_cancel₀ (Face.scale_pos n).ne',one_smul]
  have hb := sample_expansion hp ht sample hn w hr hε.le hgood hq hqr
  dsimp only at hb
  rw [he] at hb
  exact hb


theorem joint_expansions {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆chartDomain) :
    let I := matrixInformation (information_posDef hp ht)
    UniformExpansion P (Face.localDomain D p) (contrast sample chartLog p)
      (op (information p)) (normalizedScore sample (score p)) ∧
    RelativeExpansion P (Face.localDomain D p) (contrast sample chartLog p)
      (op (information p)) (normalizedScore sample (score p)) I.curvature := by
  dsimp only
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp ht sample he hD
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [hscale.eventually (eventually_gt_atTop (R'/r))] with n hnr
    apply measure_mono
    rintro w ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := hw h hh hs
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let I := matrixInformation (information_posDef hp ht)
    let κ := I.curvature
    have hk : 0 < κ := I.positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp ht sample he hD
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := hw h hh hsmall
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

theorem chartLog_measurable : Measurable (fun z : ℝ×V ↦ chartLog z.1 z.2) := by
  have hside (i : Fin 4) : Measurable (fun z : ℝ×V ↦ TwoPieceStudentRegular.sideLog i z.1 z.2) := by
    have hs : Measurable (TwoPieceStudentRegular.sideParam i) := by unfold TwoPieceStudentRegular.sideParam; fun_prop
    have hc : Measurable (fun q : V ↦ log (2*q i/(q 1+q 2))) := by fun_prop
    exact (Face.StudentT.logDensity_measurable.comp (measurable_fst.prodMk (hs.comp measurable_snd))).add
      (hc.comp measurable_snd)
  exact (hside 1).ite (measurableSet_lt measurable_fst
    (show Measurable (fun z : ℝ×V ↦ z.2 0) by fun_prop)) (hside 2)

theorem sample_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : V} (s : IIDSample P (law p)) (f : Ω → V)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s chartLog n ω (f ω)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ chartLog_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_restricted {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (hpD : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s chartLog D m) :
    let I := matrixInformation (information_posDef hp ht)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ hpD) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) := by
  letI := TwoPieceStudentFace.probability hp
  let I := matrixInformation (information_posDef hp ht)
  have hc := TwoPieceStudentFace.consistent hp hD hpD s m hm
  refine ⟨hc,?_⟩
  have h := joint_expansions hp ht s hD
  have hmℓ (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood s chartLog n ω (m.estimate n ω) -
      sampleLogLikelihood s chartLog n ω p) P :=
    (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n)
  exact (Face.local_mle_limit (sample:=s) (ℓ:=chartLog) (p:=p) hd hpD I
    (FaceHessianCommon.score_clt (p:=p) (g:=fun x q ↦ score q x) (scoreMoments hp ht) s) h.1 h.2 m hm hc hmℓ).1

theorem tangent_normal {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    tangent chartDomain p={h | 0≤h 3} := by
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 3))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h∈chartDomain := hn
    have hs : 0≤p 3+(Face.scale n)⁻¹*h 3 := hq.2.2.1
    rw [ht,zero_add] at hs
    exact nonneg_of_mul_nonneg_right hs (inv_pos.mpr (scale_pos n))
  · intro h hh
    have hW : ∀ᶠ n in atTop, Face.localMap p n h∈TwoPieceStudentNormalScore.widthDomain :=
      (TwoPieceStudentT2.localMap_tends p h).eventually
        (TwoPieceStudentNormalScore.widthDomain_open.mem_nhds (TwoPieceStudentNormalScore.width_mem hp))
    have hS : ∀ᶠ n in atTop, (Face.localMap p n h) 3<1/2 :=
      ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.tendsto.comp
        (TwoPieceStudentT2.localMap_tends p h)).eventually (Iio_mem_nhds (by rw [ht]; norm_num))
    obtain ⟨n,hn,hns⟩ := (hW.and hS).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈chartDomain from ⟨hn.1,hn.2,?_,hns.le⟩⟩
    change 0≤p 3+(Face.scale n)⁻¹*h 3
    rw [ht,zero_add]
    exact mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s chartLog chartDomain m) :
    let I := matrixInformation (information_posDef hp ht)
    let b := argmax (C:=tangent chartDomain p) isClosed_closure (zero_mem_tangent _ _ hp) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hp ht Subset.rfl TwoPieceStudentT2.chart_convex hp s m hm

end Asymptotics.TwoPieceStudentNormalLimit
