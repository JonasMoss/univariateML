module

public import Asymptotics.Families.TwoPieceStudentNormalMoments
public import Asymptotics.Families.TwoPieceStudentNormalInformation
public import Asymptotics.Families.TwoPieceStudentNormalLimit
import all Asymptotics.Special.Binet
import all Asymptotics.Face.Comparison
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalReported

open TwoPieceStudentRegular (chartDomain chartLog w w_mem halfOrdExt normalVarianceExt
  normalVarianceExt_zero normalVarianceExt_identity reportedInverseDF reportedInverseDF_differentiableAt)
local notation "V" => TwoPieceStudentRegular.V
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

/-- Ordinary mean, SD, positive skew, reciprocal df. The t2 face is
excluded from this SD chart, which includes the normal face. -/
def domain : Set V := {p | 0<p 1 ∧ 0<p 2 ∧ 0≤p 3 ∧ p 3<1/2}

def naturalDomain : Set V := {p | p∈chartDomain ∧ p 3<1/2}

theorem naturalVariance_pos {t u : ℝ} (ht : 0≤t) (ht' : t<1/2)
    (hu : u∈Ioo (0:ℝ) 1) : 0<normalVarianceExt t u := by
  rcases ht.eq_or_lt with h|h
  · rw [← h,normalVarianceExt_zero]
    exact TwoPieceNormalRegular.variance_pos hu
  · rw [← normalVarianceExt_identity h ht' (Ioo_subset_Icc_self hu)]
    have hv : 2<t⁻¹ := by rw [← one_div]; exact (lt_div_iff₀ h).2 (by linarith)
    exact sq_pos_of_pos (TwoPieceStudentRegular.factor_pos hv (Ioo_subset_Icc_self hu))

noncomputable def total (p : V) := p 1/sqrt (normalVarianceExt (p 3) (w (p 2)))

noncomputable def decode (p : V) : V :=
  WithLp.toLp 2 ![p 0-halfOrdExt (p 3)*(1-2*w (p 2))*total p,
    w (p 2)*total p,(1-w (p 2))*total p,p 3]

theorem total_pos {p : V} (hp : p∈domain) : 0<total p :=
  div_pos hp.1 (sqrt_pos.2 (naturalVariance_pos hp.2.2.1 hp.2.2.2 (w_mem hp.2.1)))

theorem decode_mem {p : V} (hp : p∈domain) : decode p∈naturalDomain :=
  ⟨⟨mul_pos (w_mem hp.2.1).1 (total_pos hp),
    mul_pos (sub_pos.mpr (w_mem hp.2.1).2) (total_pos hp),hp.2.2.1,hp.2.2.2.le⟩,hp.2.2.2⟩

theorem report_mem {q : V} (hq : q∈naturalDomain) : reportedInverseDF q∈domain := by
  have hs := add_pos hq.1.1 hq.1.2.1
  have hu : q 1/(q 1+q 2)∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1.1 hs,(div_lt_one hs).2 (by linarith [hq.1.2.1])⟩
  exact ⟨mul_pos hs (sqrt_pos.2 (naturalVariance_pos hq.1.2.2.1 hq.2 hu)),
    sqrt_pos.2 (div_pos hq.1.2.1 hq.1.1),hq.1.2.2.1,hq.2⟩

theorem decode_width {p : V} (hp : p∈domain) : decode p 1+decode p 2=total p := by
  simp [decode]; ring

theorem decode_fraction {p : V} (hp : p∈domain) : decode p 1/(decode p 1+decode p 2)=w (p 2) := by
  rw [decode_width hp]
  change w (p 2)*total p/total p=w (p 2)
  rw [mul_div_cancel_right₀ _ (total_pos hp).ne']

theorem report_fraction {q : V} (hq : q∈naturalDomain) :
    w (reportedInverseDF q 2)=q 1/(q 1+q 2) := by
  change (1+(sqrt (q 2/q 1))^2)⁻¹=q 1/(q 1+q 2)
  rw [sq_sqrt (div_nonneg hq.1.2.1.le hq.1.1.le)]
  field_simp [hq.1.1.ne',(add_pos hq.1.1 hq.1.2.1).ne'] <;> ring

theorem report_total {q : V} (hq : q∈naturalDomain) :
    total (reportedInverseDF q)=q 1+q 2 := by
  have hs := add_pos hq.1.1 hq.1.2.1
  have hu : q 1/(q 1+q 2)∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1.1 hs,(div_lt_one hs).2 (by linarith [hq.1.2.1])⟩
  unfold total
  rw [report_fraction hq]
  change (q 1+q 2)*sqrt (normalVarianceExt (q 3) (q 1/(q 1+q 2)))/
    sqrt (normalVarianceExt (q 3) (q 1/(q 1+q 2)))=_
  rw [mul_div_cancel_right₀ _ (sqrt_pos.2 (naturalVariance_pos hq.1.2.2.1 hq.2 hu)).ne']

theorem decode_report {q : V} (hq : q∈naturalDomain) : decode (reportedInverseDF q)=q := by
  have hs := add_pos hq.1.1 hq.1.2.1
  ext j
  fin_cases j
  · change q 0+halfOrdExt (q 3)*(q 2-q 1)-
      halfOrdExt (q 3)*(1-2*w (reportedInverseDF q 2))*total (reportedInverseDF q)=q 0
    rw [report_fraction hq,report_total hq]
    field_simp [hs.ne'] <;> ring
  · change w (reportedInverseDF q 2)*total (reportedInverseDF q)=q 1
    rw [report_fraction hq,report_total hq]
    field_simp [hs.ne']
  · change (1-w (reportedInverseDF q 2))*total (reportedInverseDF q)=q 2
    rw [report_fraction hq,report_total hq]
    field_simp [hs.ne'] <;> ring
  · rfl

theorem report_decode {p : V} (hp : p∈domain) : reportedInverseDF (decode p)=p := by
  have hu := w_mem hp.2.1
  have hv := naturalVariance_pos hp.2.2.1 hp.2.2.2 hu
  ext j
  fin_cases j
  · change p 0-halfOrdExt (p 3)*(1-2*w (p 2))*total p+
      halfOrdExt (p 3)*((1-w (p 2))*total p-w (p 2)*total p)=p 0
    ring
  · change (decode p 1+decode p 2)*sqrt (normalVarianceExt (p 3) (decode p 1/(decode p 1+decode p 2)))=p 1
    rw [decode_fraction hp,decode_width hp]
    unfold total
    rw [div_mul_cancel₀ _ (sqrt_pos.2 hv).ne']
  · change sqrt (((1-w (p 2))*total p)/(w (p 2)*total p))=p 2
    rw [mul_div_mul_right _ _ (total_pos hp).ne']
    have he : (1-w (p 2))/w (p 2)=(p 2)^2 := by unfold w; field_simp; ring
    rw [he,sqrt_sq hp.2.1.le]
  · rfl

theorem decode_differentiableAt {p : V} (hp : p∈domain) (ht : p 3=0) :
    DifferentiableAt ℝ decode p := by
  have h (i : Fin 4) : DifferentiableAt ℝ (fun q : V ↦ q i) p := (pr i).differentiableAt
  have hu : DifferentiableAt ℝ (fun q : V ↦ w (q 2)) p :=
    ((h 2).pow 2 |>.const_add 1).inv (by dsimp; positivity)
  have hH : DifferentiableAt ℝ (fun q : V ↦ halfOrdExt (q 3)) p :=
    (ht.symm ▸ TwoPieceStudentRegular.halfOrdExt_derivative.differentiableAt).fun_comp' p (h 3)
  have hA := ((hu.const_mul 2).const_sub 1).pow 2
  have hB := hu.fun_mul (hu.const_sub 1)
  have hd : 1-2*p 3≠0 := by simp [ht]
  have hv : DifferentiableAt ℝ (fun q : V ↦ normalVarianceExt (q 3) (w (q 2))) p := by
    unfold normalVarianceExt
    change DifferentiableAt ℝ (fun q : V ↦
      ((1-2*w (q 2))^2+w (q 2)*(1-w (q 2)))*(1-2*q 3)⁻¹-
      halfOrdExt (q 3)^2*(1-2*w (q 2))^2) p
    exact ((hA.add hB).fun_mul (((h 3).const_mul 2).const_sub 1 |>.inv hd)).sub
      ((hH.pow 2).fun_mul hA)
  have htotal : DifferentiableAt ℝ total p := by
    unfold total
    have hS : DifferentiableAt ℝ (fun q : V ↦ sqrt (normalVarianceExt (q 3) (w (q 2)))) p :=
      hv.sqrt (naturalVariance_pos hp.2.2.1 hp.2.2.2 (w_mem hp.2.1)).ne'
    change DifferentiableAt ℝ (fun q : V ↦ q 1*(sqrt (normalVarianceExt (q 3) (w (q 2))))⁻¹) p
    exact (h 1).fun_mul (hS.inv (sqrt_pos.2 (naturalVariance_pos hp.2.2.1 hp.2.2.2 (w_mem hp.2.1))).ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.differentiableAt.comp
  apply differentiableAt_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).sub ((hH.fun_mul ((hu.const_mul 2).const_sub 1)).fun_mul htotal)
  · exact hu.fun_mul htotal
  · exact (hu.const_sub 1).fun_mul htotal
  · exact h 3


theorem domain_convex : Convex ℝ domain :=
  ((convex_Ioi (0:ℝ)).linear_preimage (pr 1).toLinearMap).inter
    (((convex_Ioi (0:ℝ)).linear_preimage (pr 2).toLinearMap).inter
      (((convex_Ici (0:ℝ)).linear_preimage (pr 3).toLinearMap).inter
        ((convex_Iio (1/2:ℝ)).linear_preimage (pr 3).toLinearMap)))

theorem uniqueDiff {p : V} (hp : p∈domain) : UniqueDiffWithinAt ℝ domain p := by
  apply uniqueDiffWithinAt_convex domain_convex _ (subset_closure hp)
  let U : Set V := {q | 0<q 1 ∧ 0<q 2 ∧ 0<q 3 ∧ q 3<1/2}
  have hU : IsOpen U :=
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
        ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)).inter
          (isOpen_lt (PiLp.continuous_apply 2 _ 3) continuous_const)))
  have hUD : U⊆domain := fun q hq ↦ ⟨hq.1,hq.2.1,hq.2.2.1.le,hq.2.2.2⟩
  let q : V := WithLp.toLp 2 ![0,1,1,1/4]
  have hq : q∈U := by
    change (0:ℝ)<1 ∧ (0:ℝ)<1 ∧ (0:ℝ)<1/4 ∧ (1/4:ℝ)<1/2
    norm_num
  exact ⟨q,mem_interior.mpr ⟨U,hUD,hU,hq⟩⟩

noncomputable def A (p : V) := fderiv ℝ decode p
noncomputable def B (p : V) := fderiv ℝ reportedInverseDF (decode p)

theorem inverse_derivative {p : V} (hp : p∈domain) (ht : p 3=0) :
    (B p).comp (A p)=ContinuousLinearMap.id ℝ V := by
  have hA := (decode_differentiableAt hp ht).hasFDerivAt
  have hB := (reportedInverseDF_differentiableAt (decode_mem hp).1 (show decode p 3=0 from ht)).hasFDerivAt
  have h := (hB.comp p hA).hasFDerivWithinAt (s:=domain)
  have hh : HasFDerivWithinAt id ((B p).comp (A p)) domain p := by
    apply h.congr
    · intro q hq
      exact (report_decode hq).symm
    · exact (report_decode hp).symm
  exact (hh.fderivWithin (uniqueDiff hp)).symm.trans ((hasFDerivAt_id p).hasFDerivWithinAt.fderivWithin (uniqueDiff hp))

theorem A_lower {p : V} (hp : p∈domain) (ht : p 3=0) (v : V) :
    ‖v‖≤‖B p‖*‖A p v‖ := by
  have h := (B p).le_opNorm (A p v)
  have he := DFunLike.congr_fun (inverse_derivative hp ht) v
  change B p (A p v)=v at he
  rwa [he] at h


theorem halfOrdExt_measurable : Measurable halfOrdExt := by
  have hlog : Measurable Binet.logQuot := by
    have he : Binet.logQuot=fun t : ℝ ↦ if t=0 then 1 else log (1+t)/t := by
      funext t
      by_cases ht : t=0
      · simp [ht,Binet.logQuot_zero]
      · simp [ht,Binet.logQuot_formula ht]
    rw [he]
    exact measurable_const.ite (measurableSet_singleton 0) (by fun_prop)
  have hseam : Measurable Binet.seam :=
    (continuous_iff_continuousAt.mpr fun a ↦ (Binet.seam_hasDeriv a).continuousAt).measurable
  have hratio : Measurable Binet.tRatioExt := by
    unfold Binet.tRatioExt
    fun_prop
  unfold halfOrdExt
  fun_prop

theorem decode_measurable : Measurable decode := by
  have hH := halfOrdExt_measurable
  unfold decode total normalVarianceExt w
  fun_prop

theorem report_measurable : Measurable reportedInverseDF := by
  have hH := halfOrdExt_measurable
  unfold reportedInverseDF normalVarianceExt
  fun_prop

open TwoPieceStudentNormalInformation (information information_posDef score scoreMoments)
open Face FaceHessianCommon
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)

noncomputable def J (p : V) : V →L[ℝ] V :=
  (A p).adjoint.comp ((op (information (decode p))).comp (A p))

noncomputable def reportedInformation {p : V} (hp : p∈domain) (ht : p 3=0) : Information (J p) := by
  let I := matrixInformation (information_posDef (decode_mem hp).1 (show decode p 3=0 from ht))
  refine ⟨?_,I.curvature/(‖B p‖+1)^2,by positivity [I.positive],?_⟩
  · intro u v
    simp only [J,ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    exact I.symmetric _ _
  · intro u
    simp only [J,ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    have h := A_lower hp ht u
    have h1 : ‖u‖≤(‖B p‖+1)*‖A p u‖ :=
      h.trans (mul_le_mul_of_nonneg_right (by linarith) (norm_nonneg _))
    have h2 := pow_le_pow_left₀ (norm_nonneg _) h1 2
    rw [mul_pow] at h2
    have h3 : ‖u‖^2/(‖B p‖+1)^2≤‖A p u‖^2 :=
      (div_le_iff₀ (by positivity)).2 (by simpa [mul_comm] using h2)
    calc
      _ = I.curvature*(‖u‖^2/(‖B p‖+1)^2) := by ring
      _ ≤ I.curvature*‖A p u‖^2 := mul_le_mul_of_nonneg_left h3 I.positive.le
      _ ≤ _ := I.lower _


noncomputable def logDensity (x : ℝ) (p : V) := chartLog x (decode p)
noncomputable def law (p : V) := TwoPieceStudentFace.law (decode p)

noncomputable def naturalLocal (p : V) (n : ℕ) (h : V) : V :=
  Face.scale n • (decode (Face.localMap p n h)-decode p)

theorem naturalLocal_map (p : V) (n : ℕ) (h : V) :
    Face.localMap (decode p) n (naturalLocal p n h)=decode (Face.localMap p n h) := by
  rw [Face.localMap_apply,naturalLocal,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',one_smul,add_comm,sub_add_cancel]

theorem local_linearization {p : V} (hp : p∈domain) (ht : p 3=0) (R : ℝ)
    {δ : ℝ} (hδ : 0<δ) :
    ∀ᶠ n in atTop, ∀ h : V, ‖h‖≤R →
      ‖naturalLocal p n h-A p h‖≤δ := by
  let R' := max 1 R
  have hR : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
  have hder := (decode_differentiableAt hp ht).hasFDerivAt
  have he := Asymptotics.isLittleO_iff.mp hder.isLittleO (show 0<δ/R' by positivity)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp he
  have hs : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  filter_upwards [hs.eventually (eventually_gt_atTop (R'/r))] with n hn h hh
  let q := Face.localMap p n h
  have hd : q-p=(Face.scale n)⁻¹•h := by simp [q,add_sub_cancel_left]
  have hq : q∈Metric.ball p r := by
    rw [Metric.mem_ball,dist_eq_norm,hd,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le),← div_eq_inv_mul]
    have hn' : R'<r*Face.scale n := by rw [mul_comm]; exact (div_lt_iff₀ hr).mp hn
    exact (div_lt_iff₀ (scale_pos n)).2 ((hh.trans (le_max_right 1 R)).trans_lt hn')
  have hx := hsub hq
  change ‖decode q-decode p-A p (q-p)‖≤δ/R'*‖q-p‖ at hx
  have heq : naturalLocal p n h-A p h =
      Face.scale n • (decode q-decode p-A p (q-p)) := by
    rw [hd,map_smul,smul_sub,smul_smul,mul_inv_cancel₀ (scale_pos n).ne',one_smul]
    rfl
  rw [heq,norm_smul,Real.norm_of_nonneg (scale_pos n).le]
  refine (mul_le_mul_of_nonneg_left hx (scale_pos n).le).trans ?_
  rw [hd,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le)]
  have he' : Face.scale n*(δ/R'*((Face.scale n)⁻¹*‖h‖))=δ/R'*‖h‖ := by
    field_simp [(scale_pos n).ne'] <;> ring
  rw [he']
  exact (mul_le_mul_of_nonneg_left (hh.trans (le_max_right _ _)) (div_nonneg hδ.le hR.le)).trans_eq
    (div_mul_cancel₀ _ hR.ne')

theorem criterion_transfer (p : V) (z h : V) :
    criterion (J p) ((A p).adjoint z) h =
      criterion (op (information (decode p))) z (A p h) := by
  simp [criterion,J,ContinuousLinearMap.adjoint_inner_left]


theorem uniform_expansion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (ht : p 3=0)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆domain) :
    UniformExpansion P (Face.localDomain D p) (contrast sample logDensity p) (J p)
      (fun n w ↦ (A p).adjoint (normalizedScore sample (score (decode p)) n w)) := by
  let q := decode p
  let U := normalizedScore sample (score q)
  let I := op (information q)
  have hq := (decode_mem hp).1
  have hqt : q 3=0 := ht
  have hD' : decode '' D⊆chartDomain := by
    rintro _ ⟨u,hu,rfl⟩
    exact (decode_mem (hD hu)).1
  have hexp := (TwoPieceStudentNormalLimit.joint_expansions hq hqt sample hD').1
  have hCLT := FaceHessianCommon.score_clt (p:=q) (g:=fun x u ↦ score u x) (scoreMoments hq hqt) sample
  have hU : BoundedInProbability P U := boundedInProbability_of_limit hCLT
  intro R ε hε
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨S,hS,hUS⟩ := hU (η/2) hhalf
  let R' := max 1 |R|
  let M := ‖A p‖*R'+1
  let C := ‖I‖*(2*M)/2+S+1
  have hM : 0<M := by dsimp [M,R']; positivity
  have hC : 0<C := by dsimp [C]; positivity
  let δ := min 1 (ε/(4*C))
  have hδ : 0<δ := lt_min zero_lt_one (by positivity)
  have hδ1 : δ≤1 := min_le_left _ _
  have hδC : C*δ≤ε/4 := by
    have h := mul_le_mul_of_nonneg_left (min_le_right (1:ℝ) (ε/(4*C))) hC.le
    have he : C*(ε/(4*C))=ε/4 := by field_simp [hC.ne']
    rwa [he] at h
  let Bad (n : ℕ) := {w | ∃ h∈Face.localDomain (decode '' D) q n, ‖h‖≤M ∧
      ε/2≤|contrast sample chartLog q n w h-criterion I (U n w) h|}
  have hB : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) := hexp M (ε/2) (by positivity)
  filter_upwards [hUS, hB.eventually (Iio_mem_nhds hhalf),local_linearization hp ht R hδ] with n hnU hnB hnL
  have hsub : {w | ∃ h∈Face.localDomain D p n, ‖h‖≤R ∧
      ε≤|contrast sample logDensity p n w h-criterion (J p) ((A p).adjoint (U n w)) h|}
      ⊆ {w | S<‖U n w‖}∪Bad n := by
    rintro w ⟨h,hh,hR,hbad⟩
    by_contra hw
    have hnorm : ‖U n w‖≤S := le_of_not_gt (fun h ↦ hw (Or.inl h))
    let v := naturalLocal p n h
    have hv : v∈Face.localDomain (decode '' D) q n := by
      change Face.localMap q n v∈decode '' D
      rw [naturalLocal_map]
      exact mem_image_of_mem _ hh
    have hlin := hnL h hR
    have hA : ‖A p h‖≤‖A p‖*R' := ((A p).le_opNorm h).trans
      (mul_le_mul_of_nonneg_left (hR.trans ((le_abs_self _).trans (le_max_right _ _))) (norm_nonneg _))
    have hvM : ‖v‖≤M := by
      have h := norm_add_le (v-A p h) (A p h)
      rw [sub_add_cancel] at h
      exact h.trans (by dsimp [M]; linarith [hlin])
    have hAM : ‖A p h‖≤M := by dsimp [M]; linarith
    have hcr := Face.criterion_difference_le I (U n w) v (A p h)
    have hcr' : |criterion I (U n w) v-criterion I (U n w) (A p h)|≤ε/4 := by
      refine hcr.trans (hδC.trans' ?_)
      apply mul_le_mul
      · dsimp [C]
        have hh := mul_le_mul_of_nonneg_left (add_le_add hvM hAM) (norm_nonneg I)
        nlinarith
      · exact hlin
      · exact norm_nonneg _
      · exact hC.le
    have hE : |contrast sample chartLog q n w v-criterion I (U n w) v|<ε/2 :=
      lt_of_not_ge (fun hb ↦ hw (Or.inr ⟨v,hv,hvM,hb⟩))
    have hcontrast : contrast sample logDensity p n w h=contrast sample chartLog q n w v := by
      unfold contrast logDensity
      rw [naturalLocal_map]
      rfl
    rw [hcontrast,criterion_transfer] at hbad
    have he : contrast sample chartLog q n w v-criterion I (U n w) (A p h)=
      (contrast sample chartLog q n w v-criterion I (U n w) v)+
        (criterion I (U n w) v-criterion I (U n w) (A p h)) := by ring
    rw [he] at hbad
    linarith [hbad.trans (abs_add_le _ _)]
  calc
    _ ≤ P ({w | S<‖U n w‖}∪Bad n) := measure_mono hsub
    _ ≤ P {w | S<‖U n w‖}+P (Bad n) := measure_union_le _ _
    _ < η := by
      have h := ENNReal.add_lt_add hnU hnB
      simpa only [ENNReal.add_halves] using h


theorem report_radial {p : V} (hp : p∈domain) (ht : p 3=0) :
    ∃ r>0, ∀ q, ‖q-decode p‖<r →
      ‖reportedInverseDF q-p‖≤(‖B p‖+1)*‖q-decode p‖ := by
  have h := (reportedInverseDF_differentiableAt (decode_mem hp).1 (show decode p 3=0 from ht)).hasFDerivAt
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (Asymptotics.isLittleO_iff.mp h.isLittleO (show 0<(1:ℝ) by norm_num))
  refine ⟨r,hr,fun q hq ↦ ?_⟩
  have hh := hsub (Metric.mem_ball.mpr (by rwa [dist_eq_norm]))
  change ‖reportedInverseDF q-reportedInverseDF (decode p)-B p (q-decode p)‖≤1*‖q-decode p‖ at hh
  rw [report_decode hp] at hh
  have he := norm_add_le (reportedInverseDF q-p-B p (q-decode p)) (B p (q-decode p))
  rw [sub_add_cancel] at he
  exact he.trans (by nlinarith only [hh,(B p).le_opNorm (q-decode p)])

theorem bounded_reported {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (ht : p 3=0)
    {D : Set V} (hD : D⊆domain) (hpD : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    BoundedInProbability P (rootNError m.estimate p) := by
  let q := decode p
  let mq : EstimatorSequence Ω V := ⟨fun n ↦ decode ∘ m.estimate n,
    fun n ↦ decode_measurable.comp (m.measurable_estimate n)⟩
  have hA : decode '' D⊆chartDomain := by
    rintro _ ⟨u,hu,rfl⟩
    exact (decode_mem (hD hu)).1
  have htruth : q∈decode '' D := mem_image_of_mem _ hpD
  have hq := (decode_mem hp).1
  have hqt : q 3=0 := ht
  have hmax : MaximizesInProbability s chartLog (decode '' D) mq := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    apply hw
    refine ⟨⟨_,hh.1,rfl⟩,?_⟩
    rintro _ ⟨u,hu,rfl⟩
    exact hh.2 hu
  have hc := TwoPieceStudentFace.consistent hq hA htruth s mq hmax
  have hCLT := FaceHessianCommon.score_clt (p:=q) (g:=fun x u ↦ score u x) (scoreMoments hq hqt) s
  have hrel := (TwoPieceStudentNormalLimit.joint_expansions hq hqt s hA).2
  have hb := Face.bounded_of_consistent htruth (matrixInformation (information_posDef hq hqt))
    (boundedInProbability_of_limit hCLT) hrel mq hmax hc
  obtain ⟨r,hr,hlip⟩ := report_radial hp ht
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hthird : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  obtain ⟨R,hR,hbR⟩ := hb ((η/2)/2) hthird
  refine ⟨(‖B p‖+1)*R,by positivity,?_⟩
  have hcR := (tendstoInMeasure_iff_norm.mp hc) r hr
  filter_upwards [hbR,hcR.eventually (Iio_mem_nhds hthird),hm.eventually (Iio_mem_nhds hthird)] with n hn hnC hnM
  let E₁ := {w | R<‖rootNError mq.estimate q n w‖}
  let E₂ := {w | r≤‖mq.estimate n w-q‖}
  let E₃ := {w | ¬ (m.estimate n w∈D ∧ IsMaxOn (sampleLogLikelihood s logDensity n w) D (m.estimate n w))}
  have hs : {w | (‖B p‖+1)*R<‖rootNError m.estimate p n w‖}⊆E₁∪E₂∪E₃ := by
    intro w hw
    by_contra hbad
    simp only [mem_union,not_or] at hbad
    have hgood := (not_not.mp hbad.2).1
    have hu : m.estimate n w∈domain := hD hgood
    have hl := hlip (mq.estimate n w) (lt_of_not_ge hbad.1.2)
    have he : reportedInverseDF (mq.estimate n w)=m.estimate n w := report_decode hu
    rw [he] at hl
    have hRn : ‖rootNError mq.estimate q n w‖≤R := le_of_not_gt hbad.1.1
    have hroot : ‖rootNError m.estimate p n w‖≤(‖B p‖+1)*‖rootNError mq.estimate q n w‖ := by
      simp only [rootNError,norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _)]
      calc
        _ ≤ Real.sqrt (n:ℝ)*((‖B p‖+1)*‖mq.estimate n w-q‖) :=
          mul_le_mul_of_nonneg_left hl (Real.sqrt_nonneg _)
        _ = _ := by ring
    exact (not_lt_of_ge (hroot.trans (mul_le_mul_of_nonneg_left hRn (by positivity)))) hw
  calc
    _ ≤ P (E₁∪E₂∪E₃) := measure_mono hs
    _ ≤ P E₁+P E₂+P E₃ := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η := by
      have h := ENNReal.add_lt_add (ENNReal.add_lt_add hn hnC) hnM
      have hsum : (η/2)/2+(η/2)/2+(η/2)/2≤η := by
        calc
          _ ≤ (η/2)/2+(η/2)/2+(η/2)/2+(η/2)/2 := le_self_add
          _ = η := by
            rw [show (η/2)/2+(η/2)/2+(η/2)/2+(η/2)/2=((η/2)/2+(η/2)/2)+((η/2)/2+(η/2)/2) by ac_rfl]
            simp only [ENNReal.add_halves]
      exact h.trans_le hsum


theorem decode_interior {p : V} (hp : p∈domain) (ht : 0<p 3) :
    decode p=TwoPieceStudentRegular.chart (WithLp.toLp 2 ![p 0,p 1,p 2,(p 3)⁻¹]) := by
  let a : V := WithLp.toLp 2 ![p 0,p 1,p 2,(p 3)⁻¹]
  have hv : 2<(p 3)⁻¹ := by rw [← one_div]; exact (lt_div_iff₀ ht).2 (by linarith [hp.2.2.2])
  have hA : a∈TwoPieceStudentRegular.domain := ⟨hp.1,hp.2.1,hv⟩
  have hu := Ioo_subset_Icc_self (w_mem hp.2.1)
  have he : total p=TwoPieceStudentRegular.total a := by
    unfold total TwoPieceStudentRegular.total
    change p 1/sqrt (normalVarianceExt (p 3) (w (p 2)))=
      p 1/TwoPieceStudentRegular.factor (p 3)⁻¹ (w (p 2))
    rw [← normalVarianceExt_identity ht hp.2.2.2 hu,
      sqrt_sq (TwoPieceStudentRegular.factor_pos hv hu).le]
  ext j
  fin_cases j
  · change p 0-halfOrdExt (p 3)*(1-2*w (p 2))*total p=
      p 0-TwoPieceStudentRegular.halfOrd (p 3)⁻¹*(1-2*w (p 2))*TwoPieceStudentRegular.total a
    rw [he,TwoPieceStudentRegular.halfOrdExt_identity ht (by linarith [hp.2.2.2])]
  · change w (p 2)*total p=w (p 2)*TwoPieceStudentRegular.total a
    rw [he]
  · change (1-w (p 2))*total p=(1-w (p 2))*TwoPieceStudentRegular.total a
    rw [he]
  · change p 3=((p 3)⁻¹)⁻¹
    rw [inv_inv]

theorem logDensity_measurable : Measurable (fun z : ℝ×V ↦ logDensity z.1 z.2) :=
  TwoPieceStudentNormalLimit.chartLog_measurable.comp
    (measurable_fst.prodMk (decode_measurable.comp measurable_snd))

theorem sample_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}
    (s : IIDSample P (law p)) (f : Ω → V) (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s logDensity n w (f w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ logDensity_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_restricted {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (ht : p 3=0)
    {D : Set V} (hD : D⊆domain) (hd : Convex ℝ D) (hpD : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := reportedInformation hp ht
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ hpD) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (A p).adjoint ∘ (op (information (decode p)) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information (decode p))⁻¹) := by
  let q := decode p
  have hq := (decode_mem hp).1
  have hqt : q 3=0 := ht
  have hCLT := FaceHessianCommon.score_clt (p:=q) (g:=fun x u ↦ score u x) (scoreMoments hq hqt) s
  have hc := hCLT.continuous_comp (A p).adjoint.continuous
  have hx := uniform_expansion hp ht s hD
  have hb := bounded_reported hp ht hD hpD s m hm
  have hmℓ (n : ℕ) : AEMeasurable (fun w ↦ sampleLogLikelihood s logDensity n w (m.estimate n w) -
      sampleLogLikelihood s logDensity n w p) P :=
    (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n)
  have h := Face.mle_limit (sample:=s) (ℓ:=logDensity) (p:=p) hd hpD
    (reportedInformation hp ht) hc hx m hm hb hmℓ
  exact ⟨h.1,h.2.1⟩

/-- Hold any chosen coordinates of the public report. In the target
regimes the held coordinates are a subset of the first three. -/
def held (p : V) (H : Finset (Fin 4)) : Set V :=
  domain∩{q | ∀ j∈H,q j=p j}

theorem held_mem {p : V} (hp : p∈domain) (H : Finset (Fin 4)) : p∈held p H :=
  ⟨hp,fun _ _ ↦ rfl⟩

theorem held_convex (p : V) (H : Finset (Fin 4)) : Convex ℝ (held p H) := by
  intro u hu v hv a b ha hb hab
  refine ⟨domain_convex hu.1 hv.1 ha hb hab,?_⟩
  intro j hj
  change a*u j+b*v j=p j
  rw [hu.2 j hj,hv.2 j hj,← add_mul,hab,one_mul]

theorem tangent_held {p : V} (hp : p∈domain) (ht : p 3=0) (H : Finset (Fin 4)) :
    tangent (held p H) p={h | 0≤h 3 ∧ ∀ j∈H,h j=0} := by
  apply Subset.antisymm
  · have hclosed : IsClosed {h : V | 0≤h 3 ∧ ∀ j∈H,h j=0} := by
      have he : {h : V | 0≤h 3 ∧ ∀ j∈H,h j=0}={h : V | 0≤h 3}∩⋂ j : H,{h : V | h j.val=0} := by
        ext h
        simp
      rw [he]
      exact (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 3)).inter
        (isClosed_iInter fun j ↦ isClosed_eq (PiLp.continuous_apply 2 _ j.val) continuous_const)
    apply closure_minimal _ hclosed
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hmem : Face.localMap p n h∈held p H := hn
    have hshape : 0≤p 3+(Face.scale n)⁻¹*h 3 := hmem.1.2.2.1
    rw [ht,zero_add] at hshape
    refine ⟨nonneg_of_mul_nonneg_right hshape (inv_pos.mpr (scale_pos n)),?_⟩
    intro j hj
    have he : p j+(Face.scale n)⁻¹*h j=p j := hmem.2 j hj
    have he' : (Face.scale n)⁻¹*h j=0 := by linarith
    exact (mul_eq_zero.mp he').resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    let U : Set V := {q | 0<q 1 ∧ 0<q 2 ∧ q 3<1/2}
    have hU : IsOpen U := (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
        (isOpen_lt (PiLp.continuous_apply 2 _ 3) continuous_const))
    have hpU : p∈U := ⟨hp.1,hp.2.1,hp.2.2.2⟩
    obtain ⟨n,hn⟩ := ((TwoPieceStudentT2.localMap_tends p h).eventually (hU.mem_nhds hpU)).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h∈held p H from ⟨⟨hn.1,hn.2.1,?_,hn.2.2⟩,?_⟩⟩
    · change 0≤p 3+(Face.scale n)⁻¹*h 3
      rw [ht,zero_add]
      exact mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh.1
    · intro j hj
      change p j+(Face.scale n)⁻¹*h j=p j
      rw [hh.2 j hj,mul_zero,add_zero]

/-- One theorem covers every combination of held mean, SD and skew,
with the information in reported coordinates and the exact face cone. -/
theorem mle_limit_held {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (ht : p 3=0)
    (H : Finset (Fin 4)) (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (held p H) m) :
    let I := reportedInformation hp ht
    let b := argmax (C:=tangent (held p H) p) isClosed_closure
      (zero_mem_tangent _ _ (held_mem hp H)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (A p).adjoint ∘ (op (information (decode p)) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information (decode p))⁻¹) :=
  mle_limit_restricted hp ht inter_subset_left (held_convex p H) (held_mem hp H) s m hm


theorem logDensity_interior {p : V} (hp : p∈domain) (ht : 0<p 3) (x : ℝ) :
    logDensity x p=TwoPieceStudentRegular.logDensity x (WithLp.toLp 2 ![p 0,p 1,p 2,(p 3)⁻¹]) := by
  unfold logDensity TwoPieceStudentRegular.logDensity
  rw [decode_interior hp ht]

theorem law_normal {p : V} (hp : p∈domain) (ht : p 3=0) :
    law p=TwoPieceNormalRegular.law (WithLp.toLp 2 ![p 0,p 1,p 2]) := by
  unfold law
  rw [TwoPieceStudentNormalInformation.law_eq (decode_mem hp).1 (show decode p 3=0 from ht)]
  congr 1
  have he := TwoPieceStudentRegular.reportedInverseDF_normal (decode_mem hp).1 (show decode p 3=0 from ht)
  rw [report_decode hp] at he
  ext i
  fin_cases i
  · exact (congrArg (fun v : V ↦ v 0) he).symm
  · exact (congrArg (fun v : V ↦ v 1) he).symm
  · exact (congrArg (fun v : V ↦ v 2) he).symm

end Asymptotics.TwoPieceStudentNormalReported
