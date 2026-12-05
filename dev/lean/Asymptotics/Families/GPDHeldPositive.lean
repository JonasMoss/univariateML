module

public import Asymptotics.Families.GPDHeldScale
import all Asymptotics.Families.GPDHeldScale
public import Asymptotics.Held.ProjectionCLT
import all Asymptotics.Families.LomaxRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Endpoint.GPDJoint

local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0

noncomputable def positiveHeldLog (σ x ξ : ℝ) : ℝ :=
  -log σ-(1+1/ξ)*log (1+ξ*(Lomax.positiveObs x/σ))

noncomputable def positiveHeldScore (σ x ξ : ℝ) : ℝ :=
  let y := Lomax.positiveObs x/σ
  log (1+ξ*y)/ξ^2-(1+1/ξ)*y/(1+ξ*y)

noncomputable def positiveHeldSecond (σ x ξ : ℝ) : ℝ :=
  let y := Lomax.positiveObs x/σ
  (-2*log (1+ξ*y)/ξ^3)+2*y/(ξ^2*(1+ξ*y))+(1+1/ξ)*(y/(1+ξ*y))^2

theorem positiveHeldLog_deriv {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) (x : ℝ) :
    HasDerivAt (positiveHeldLog σ x) (positiveHeldScore σ x ξ) ξ := by
  let y := Lomax.positiveObs x/σ
  have hy : 0<y := div_pos (Lomax.positiveObs_pos x) hs
  have hp : 0<1+ξ*y := by positivity
  have h1 := (hasDerivAt_id ξ).inv hξ.ne' |>.const_add 1
  have h2 := (((hasDerivAt_id ξ).mul_const y).const_add 1).log hp.ne'
  convert (h1.mul h2).const_sub (-log σ) using 1
  · funext t; simp [positiveHeldLog,y,div_eq_mul_inv]
  · unfold positiveHeldScore
    change log (1+ξ*y)/ξ^2-(1+1/ξ)*y/(1+ξ*y)=_
    simp only [id_eq,Pi.inv_apply]
    field_simp [hξ.ne',hp.ne']
    ring

theorem positiveHeldScore_deriv {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) (x : ℝ) :
    HasDerivAt (positiveHeldScore σ x) (positiveHeldSecond σ x ξ) ξ := by
  let y := Lomax.positiveObs x/σ
  have hy : 0<y := div_pos (Lomax.positiveObs_pos x) hs
  have hp : 0<1+ξ*y := by positivity
  have h0 := hasDerivAt_id ξ
  have h1 := (h0.inv hξ.ne').const_add 1
  have h2 := (h0.mul_const y).const_add 1
  have h3 := (h2.log hp.ne').div (h0.pow 2) (pow_ne_zero _ hξ.ne')
  have h4 := (h1.mul_const y).div h2 hp.ne'
  convert h3.sub h4 using 1
  · funext t; simp [positiveHeldScore,y,div_eq_mul_inv]
  · unfold positiveHeldSecond
    change -2*log (1+ξ*y)/ξ^3+2*y/(ξ^2*(1+ξ*y))+(1+1/ξ)*(y/(1+ξ*y))^2=_
    simp only [id_eq,Pi.pow_apply,Pi.add_apply,Pi.inv_apply]
    field_simp [hξ.ne',hp.ne']
    ring

noncomputable def positiveHeldGradient (σ x : ℝ) (z : U) : U :=
  Held.scalar (positiveHeldScore σ x (z 0))

noncomputable def positiveHeldHessian (σ x : ℝ) (z : U) : U →L[ℝ] U :=
  positiveHeldSecond σ x (z 0) • ContinuousLinearMap.id ℝ U

noncomputable def positiveHeldVLog (σ x : ℝ) (z : U) : ℝ :=
  positiveHeldLog σ x (z 0)

def positiveHeldDomain : Set U := {z | 0<z 0}

theorem positiveHeldDomain_open : IsOpen positiveHeldDomain :=
  isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)

private theorem scalar_inner (a : ℝ) (v : U) : ⟪Held.scalar a,v⟫_ℝ=a*v 0 := by
  simp [Held.scalar,PiLp.inner_apply,Fin.sum_univ_one,mul_comm]

theorem positiveHeldVLog_deriv {σ : ℝ} (hs : 0<σ) {z : U}
    (hz : z∈positiveHeldDomain) (x : ℝ) :
    HasFDerivAt (positiveHeldVLog σ x) (innerSL ℝ (positiveHeldGradient σ x z)) z := by
  have h := (positiveHeldLog_deriv hs hz x).comp_hasFDerivAt z ((pr).hasFDerivAt (x:=z))
  apply h.congr_fderiv
  ext v
  simp [positiveHeldGradient,scalar_inner,smul_eq_mul]

theorem positiveHeldGradient_deriv {σ : ℝ} (hs : 0<σ) {z : U}
    (hz : z∈positiveHeldDomain) (x : ℝ) :
    HasFDerivAt (positiveHeldGradient σ x) (positiveHeldHessian σ x z) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  change HasFDerivAt (fun z : U ↦ positiveHeldScore σ x (z 0)) _ z
  have h := (positiveHeldScore_deriv hs hz x).comp_hasFDerivAt z ((pr).hasFDerivAt (x:=z))
  apply h.congr_fderiv
  ext v
  simp [positiveHeldHessian,PiLp.smul_apply,smul_eq_mul]

noncomputable def heldPositiveLomax (σ ξ : ℝ) : V := Lomax.report (1/ξ,ξ/σ)

theorem heldPositiveLomax_mem {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) :
    heldPositiveLomax σ ξ∈Lomax.reportedDomain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩

theorem positiveHeldLog_eq_Lomax {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) (x : ℝ) :
    positiveHeldLog σ x ξ=Lomax.reportedLogDensity x (heldPositiveLomax σ ξ) := by
  unfold positiveHeldLog Lomax.reportedLogDensity Lomax.safeLogDensity heldPositiveLomax
  rw [Lomax.toPair_report]
  change -log σ-(1+1/ξ)*log (1+ξ*(Lomax.positiveObs x/σ)) =
    log (1/ξ)+log (ξ/σ)-(1/ξ+1)*log (1+ξ/σ*Lomax.positiveObs x)
  rw [log_div one_ne_zero hξ.ne',log_one,log_div hξ.ne' hs.ne']
  congr 1 <;> ring

noncomputable def heldPositiveInfo (ξ : ℝ) : Matrix (Fin 1) (Fin 1) ℝ :=
  !![2/((1+ξ)*(1+2*ξ))]

noncomputable def heldPositiveDirection (σ ξ : ℝ) : V := Lomax.report (-1/ξ^2,1/σ)

theorem heldPositiveScoreMoments {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) :
    ScoreMoments (Lomax.reportedLaw (heldPositiveLomax σ ξ))
      (fun x ↦ positiveHeldGradient σ x (Held.scalar ξ)) (heldPositiveInfo ξ) := by
  let p := heldPositiveLomax σ ξ
  let v := heldPositiveDirection σ ξ
  have hv : v≠0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 1) h
    change 1/σ=0 at hh
    exact (one_div_ne_zero hs.ne') hh
  have M := Held.scoreMoments_restrict (Lomax.scoreMoments (heldPositiveLomax_mem hs hξ))
    (Held.line v) (Held.line_injective hv)
  have he : (fun x ↦ (Held.line v).adjoint (Lomax.score x p)) =
      fun x ↦ positiveHeldGradient σ x (Held.scalar ξ) := by
    funext x
    have h := ContinuousLinearMap.adjoint_inner_left (Held.line v) (Held.scalar 1) (Lomax.score x p)
    have h' : ((Held.line v).adjoint (Lomax.score x p)) 0=⟪Lomax.score x p,v⟫_ℝ := by
      simpa [Held.line_apply,Held.scalar,PiLp.inner_apply,Fin.sum_univ_one] using h
    ext i
    fin_cases i
    change ((Held.line v).adjoint (Lomax.score x p)) 0 = _
    rw [h']
    unfold Lomax.score Lomax.shapeScore Lomax.rateScore positiveHeldGradient positiveHeldScore
    simp [p,v,heldPositiveDirection,heldPositiveLomax,Lomax.report,Lomax.toPair,PiLp.inner_apply,Fin.sum_univ_two,Held.scalar]
    field_simp [hs.ne',hξ.ne',show 1+ξ/σ*Lomax.positiveObs x≠0 by
      have hy := Lomax.positiveObs_pos x
      positivity]
    ring
  have hi : Held.information (Held.line v) (Lomax.information p)=heldPositiveInfo ξ := by
    ext i j
    fin_cases i; fin_cases j
    change Held.information (Held.line v) (Lomax.information p) 0 0=heldPositiveInfo ξ 0 0
    rw [Held.line_information]
    simp [v,p,heldPositiveDirection,heldPositiveLomax,Lomax.report,Lomax.information,heldPositiveInfo,Matrix.mulVec,
      dotProduct,Fin.sum_univ_two]
    field_simp [hs.ne',hξ.ne',show ξ+1≠0 by positivity,show ξ*2+1≠0 by positivity,
      show 1+ξ≠0 by positivity,show 1+2*ξ≠0 by positivity]
    ring
  rw [← he,← hi]
  exact M

theorem positiveHeldSecond_bound {σ ξ a : ℝ} (hs : 0<σ) (hξ : 0<ξ)
    (ha : ξ/2≤a) (ha' : a≤3*ξ/2) (x : ℝ) :
    |positiveHeldSecond σ x a| ≤
      (16/ξ^3)*(log (1+ξ*(Lomax.positiveObs x/σ))+log (3/2))+
        16/ξ^3+(1+2/ξ)*(2/ξ)^2 := by
  let y := Lomax.positiveObs x/σ
  have hy : 0<y := div_pos (Lomax.positiveObs_pos x) hs
  have hap : 0<a := (half_pos hξ).trans_le ha
  have hb : 0<1+a*y := by positivity
  have hL : 0≤log (1+a*y) := log_nonneg (by linarith [mul_nonneg hap.le hy.le])
  have hL' : log (1+a*y)≤log (1+ξ*y)+log (3/2) := by
    rw [← log_mul (by positivity) (by norm_num : (3/2:ℝ)≠0)]
    apply log_le_log hb
    nlinarith [mul_le_mul_of_nonneg_right ha' hy.le]
  have hR : 0≤y/(1+a*y) := div_nonneg hy.le hb.le
  have hR' : y/(1+a*y)≤2/ξ := by
    apply (div_le_iff₀ hb).mpr
    have h := mul_le_mul_of_nonneg_right ha hy.le
    field_simp [hξ.ne']
    nlinarith
  have hInv : a⁻¹≤2/ξ := by
    calc a⁻¹ ≤ (ξ/2)⁻¹ := inv_anti₀ (half_pos hξ) ha
      _ = 2/ξ := by ring
  have h1 : |(-2*log (1+a*y)/a^3)|≤(16/ξ^3)*(log (1+ξ*y)+log (3/2)) := by
    rw [abs_div,abs_mul,abs_of_nonneg (pow_nonneg hap.le _),abs_of_nonneg hL]
    norm_num
    rw [div_eq_mul_inv,← inv_pow]
    have h := pow_le_pow_left₀ (inv_nonneg.mpr hap.le) hInv 3
    have h' := mul_le_mul hL' h (pow_nonneg (inv_nonneg.mpr hap.le) 3) (hL.trans hL')
    calc _ ≤ 2*((log (1+ξ*y)+log (3/2))*(2/ξ)^3) := by linarith only [h']
      _ = _ := by ring
  have h2 : |2*y/(a^2*(1+a*y))|≤16/ξ^3 := by
    rw [abs_of_nonneg (by positivity)]
    have he : 2*y/(a^2*(1+a*y))=2*(a⁻¹)^2*(y/(1+a*y)) := by field_simp [hap.ne',hb.ne']
    rw [he]
    have h := pow_le_pow_left₀ (inv_nonneg.mpr hap.le) hInv 2
    have h' := mul_le_mul h hR' hR (by positivity : 0≤(2/ξ)^2)
    calc _ ≤ 2*((2/ξ)^2*(2/ξ)) := by linarith only [h']
      _ = _ := by ring
  have h3 : |(1+1/a)*(y/(1+a*y))^2|≤(1+2/ξ)*(2/ξ)^2 := by
    rw [abs_of_nonneg (by positivity)]
    exact mul_le_mul (by simpa [one_div] using add_le_add_left hInv 1)
      (pow_le_pow_left₀ hR hR' 2) (sq_nonneg _) (by positivity)
  unfold positiveHeldSecond
  change |(-2*log (1+a*y)/a^3)+2*y/(a^2*(1+a*y))+(1+1/a)*(y/(1+a*y))^2|≤_
  have h := abs_add_le ((-2*log (1+a*y)/a^3)+2*y/(a^2*(1+a*y))) ((1+1/a)*(y/(1+a*y))^2)
  have h' := abs_add_le (-2*log (1+a*y)/a^3) (2*y/(a^2*(1+a*y)))
  linarith only [h,h',h1,h2,h3]

theorem positiveHeldLogMoment {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) :
    Integrable (fun x ↦ log (1+ξ*(Lomax.positiveObs x/σ)))
      (Lomax.reportedLaw (heldPositiveLomax σ ξ)) ∧
    (∫ x,log (1+ξ*(Lomax.positiveObs x/σ)) ∂Lomax.reportedLaw (heldPositiveLomax σ ξ))=ξ := by
  let p : ℝ×ℝ := (1/ξ,ξ/σ)
  have hp : p∈Lomax.domain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
  letI := Lomax.law_isProbabilityMeasure hp
  obtain ⟨hL,hmean,_⟩ := Lomax.chart_moments hp
  have he : (fun x ↦ log (1+ξ*(Lomax.positiveObs x/σ))) =ᵐ[Lomax.law p] Lomax.chart p := by
    filter_upwards [Lomax.law_support p] with x hx
    unfold Lomax.chart Lomax.positiveObs
    rw [if_pos hx]
    congr 1
    dsimp [p]; ring
  change Integrable _ (Lomax.law p) ∧ (∫ x,log (1+ξ*(Lomax.positiveObs x/σ)) ∂Lomax.law p)=ξ
  exact ⟨(hL.integrable (by norm_num)).congr he.symm,by rw [integral_congr_ae he,hmean]; simp [p]⟩

noncomputable def positiveHeldPoint (ξ : ℝ) (hξ : 0<ξ) : InteriorPoint U :=
  ⟨positiveHeldDomain,positiveHeldDomain_open,Held.scalar ξ,hξ⟩

noncomputable def positiveHeldLocal {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) :
    LocalLikelihood (ν:=Lomax.reportedLaw (heldPositiveLomax σ ξ))
      (positiveHeldPoint ξ hξ) (positiveHeldVLog σ) (positiveHeldGradient σ)
      (positiveHeldHessian σ) := by
  let p := heldPositiveLomax σ ξ
  letI : IsProbabilityMeasure (Lomax.reportedLaw p) := Lomax.law_isProbabilityMeasure (p:=(1/ξ,ξ/σ)) ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
  let r := ξ/2
  let E (x : ℝ) := (16/ξ^3)*(log (1+ξ*(Lomax.positiveObs x/σ))+log (3/2))+
        16/ξ^3+(1+2/ξ)*(2/ξ)^2
  have hr : 0<r := half_pos hξ
  have hbox (q : U) (hq : q∈Metric.closedBall (Held.scalar ξ) r) :
      ξ/2≤q 0 ∧ q 0≤3*ξ/2 := by
    have h := (PiLp.norm_apply_le (q-Held.scalar ξ) 0).trans (Metric.mem_closedBall.mp hq)
    change |q 0-ξ|≤r at h
    dsimp [r] at h
    exact ⟨by linarith [(abs_le.mp h).1],by linarith [(abs_le.mp h).2]⟩
  have hsub : Metric.closedBall (Held.scalar ξ) r⊆positiveHeldDomain :=
    fun q hq ↦ hr.trans_le (hbox q hq).1
  have hi : Integrable E (Lomax.reportedLaw p) :=
    ((((positiveHeldLogMoment hs hξ).1.add (integrable_const _)).const_mul _).add
      (integrable_const _)).add (integrable_const _)
  refine ⟨r,hr,hsub,fun x q hq ↦ positiveHeldVLog_deriv hs (hsub hq) x,
    fun x q hq ↦ positiveHeldGradient_deriv hs (hsub hq) x,?_,?_,E,hi,?_⟩
  · intro x q hq
    apply ContinuousAt.continuousWithinAt
    have ha : 0<q 0 := hsub hq
    have hb : 0<1+q 0*(Lomax.positiveObs x/σ) := by have hy := Lomax.positiveObs_pos x; positivity
    unfold positiveHeldHessian positiveHeldSecond
    have hne := ha.ne'
    have hn := hb.ne'
    fun_prop (disch := positivity)
  · intro q _
    unfold positiveHeldHessian positiveHeldSecond
    have hm := Lomax.measurable_positiveObs
    fun_prop
  · intro x q hq
    have h := positiveHeldSecond_bound hs hξ (hbox q hq).1 (hbox q hq).2 x
    unfold positiveHeldHessian
    rw [norm_smul,Real.norm_eq_abs]
    exact (mul_le_of_le_one_right (abs_nonneg _) (ContinuousLinearMap.norm_id_le (𝕜:=ℝ) (E:=U))).trans h

theorem positiveHeldMeanHessian {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ) :
    (∫ x,positiveHeldHessian σ x (Held.scalar ξ) ∂Lomax.reportedLaw (heldPositiveLomax σ ξ)) =
      -op (heldPositiveInfo ξ) := by
  let p : ℝ×ℝ := (1/ξ,ξ/σ)
  have hp : p∈Lomax.domain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
  letI := Lomax.law_isProbabilityMeasure hp
  let Q (x : ℝ) := (Lomax.positiveObs x/σ)/(1+ξ*(Lomax.positiveObs x/σ))
  let L (x : ℝ) := log (1+ξ*(Lomax.positiveObs x/σ))
  have hL := (positiveHeldLogMoment hs hξ).1
  have hLm := (positiveHeldLogMoment hs hξ).2
  change Integrable L (Lomax.law p) at hL
  change (∫ x,L x ∂Lomax.law p)=ξ at hLm
  have hQm : Measurable Q := by unfold Q; have hm := Lomax.measurable_positiveObs; fun_prop
  have hQ : MemLp Q 2 (Lomax.law p) := by
    refine (memLp_const ξ⁻¹).mono' hQm.aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    have hy : 0<Lomax.positiveObs x/σ := div_pos (Lomax.positiveObs_pos x) hs
    have hb : 0<1+ξ*(Lomax.positiveObs x/σ) := by positivity
    rw [Real.norm_eq_abs,abs_of_nonneg (div_nonneg hy.le hb.le)]
    apply (div_le_iff₀ hb).mpr
    field_simp [hξ.ne']
    linarith
  have he : Q=ᵐ[Lomax.law p] fun x ↦ (1/σ)*(x/(1+p.2*x)) := by
    filter_upwards [Lomax.law_support p] with x hx
    unfold Q Lomax.positiveObs
    rw [if_pos hx]
    dsimp [p]
    ring
  obtain ⟨hq1,hq2⟩ := Lomax.ratio_moments hp
  have hQ1 : (∫ x,Q x ∂Lomax.law p)=1/(1+ξ) := by
    rw [integral_congr_ae he,integral_const_mul,hq1]
    dsimp [p]
    field_simp [hs.ne',hξ.ne']
  have he2 := he.mono fun x hx ↦ congrArg (fun a : ℝ ↦ a^2) hx
  have hQ2 : (∫ x,(Q x)^2 ∂Lomax.law p)=2/((1+ξ)*(1+2*ξ)) := by
    rw [integral_congr_ae he2]
    simp only [mul_pow,integral_const_mul,hq2]
    dsimp [p]
    field_simp [hs.ne',hξ.ne']
  have hmean : (∫ x,positiveHeldSecond σ x ξ ∂Lomax.law p) = -2/((1+ξ)*(1+2*ξ)) := by
    have he : (fun x ↦ positiveHeldSecond σ x ξ)=fun x ↦ (-2/ξ^3)*L x+(2/ξ^2)*Q x+(1+1/ξ)*(Q x)^2 := by
      funext x; unfold positiveHeldSecond L Q; field_simp
    rw [he,integral_add (show Integrable (fun x ↦ (-2/ξ^3)*L x+(2/ξ^2)*Q x) _
        from (hL.const_mul _).add ((hQ.integrable (by norm_num)).const_mul _)) (hQ.integrable_sq.const_mul _),
      integral_add (hL.const_mul _) ((hQ.integrable (by norm_num)).const_mul _),
      integral_const_mul,integral_const_mul,integral_const_mul,hLm,hQ1,hQ2]
    field_simp [hξ.ne']
    ring
  change (∫ x,positiveHeldSecond σ x ξ • ContinuousLinearMap.id ℝ U ∂Lomax.law p) = _
  rw [integral_smul_const,hmean]
  ext v i
  fin_cases i
  change (-2/((1+ξ)*(1+2*ξ)))*v 0= - (op (heldPositiveInfo ξ) v) 0
  rw [show (op (heldPositiveInfo ξ) v) 0 = (heldPositiveInfo ξ *ᵥ v.ofLp) 0 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
  simp [heldPositiveInfo,Matrix.mulVec,dotProduct,Fin.sum_univ_one]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem positive_held_scale_mle_limit {σ ξ : ℝ} (hs : 0<σ) (hξ : 0<ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain σ) (shapeOnlyPairEstimator σ m)) :
    Consistent P m.estimate ξ ∧ Efficient P (fun n w ↦ Held.scalar (m.estimate n w))
      (Held.scalar ξ) (heldPositiveInfo ξ) := by
  have hc := shapeOnly_consistent hs (by linarith) s m hm
  have he : Lomax.reportedLaw (heldPositiveLomax σ ξ)=fittedLaw (σ,ξ) := by
    rw [heldPositiveLomax,Lomax.reportedLaw,Lomax.toPair_report]
    exact positiveLaw_density hs hξ
  let t : IIDSample P (Lomax.reportedLaw (heldPositiveLomax σ ξ)) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [he]; exact s.law i⟩
  let z : EstimatorSequence Ω U := ⟨fun n w ↦ Held.scalar (m.estimate n w),
    fun n ↦ Held.measurable_scalar.comp (m.measurable_estimate n)⟩
  have hcz : Consistent P z.estimate (Held.scalar ξ) := scalar_consistent hc
  have hpos : Tendsto (fun n ↦ P {w | ¬ 0<m.estimate n w}) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_dist.mp hc) ξ hξ
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
      change ξ≤dist (m.estimate n w) ξ
      rw [Real.dist_eq]
      exact le_trans (by linarith [le_of_not_gt hw]) (neg_le_abs _)
  have hsupp : ∀ᵐ w ∂P, ∀ i, 0<s.obs i w := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0<x) (by fun_prop)).mpr
      ((fittedLaw_support (show (σ,ξ)∈fitDomain from ⟨hs,by linarith⟩)).mono fun x hx ↦ hx.1)
  let E : Set Ω := {w | ∀ i,0<s.obs i w}
  have hE : P Eᶜ=0 := mem_ae_iff.mp hsupp
  have hmax : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (sampleLogLikelihood t (positiveHeldVLog σ) n w) positiveHeldDomain (z.estimate n w)})
      atTop (𝓝 0) := by
    unfold ProductFitsInProbability at hm
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero,bot_eq_zero] using hm.add hpos) (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ (measure_mono (t :=
      ({w | ¬ ((shapeOnlyPairEstimator σ m).estimate n w ∈ shapeOnlyDomain σ ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w)) (shapeOnlyDomain σ)
          ((shapeOnlyPairEstimator σ m).estimate n w))} ∪ {w | ¬ 0<m.estimate n w}) ∪ Eᶜ) ?_).trans
      ((measure_union_le (μ:=P) _ _).trans (by rw [hE,add_zero]; exact measure_union_le (μ:=P) _ _))
    intro w hw
    by_contra hh
    simp only [mem_union,mem_compl_iff,not_or,not_not,mem_ofPred_eq] at hh
    apply hw
    intro q hq
    have ha : 0<q 0 := hq
    have hfit := hh.1.1.2 (show (σ,q 0)∈shapeOnlyDomain σ from ⟨⟨hs,by linarith⟩,rfl⟩)
    change (∏ i : Fin n,density (s.obs i w) σ (q 0)) ≤
      ∏ i : Fin n,density (s.obs i w) σ (m.estimate n w) at hfit
    have hp (i : Fin n) := positive_density_pos hs ha (hh.2 i)
    have hp' (i : Fin n) := positive_density_pos hs hh.1.2 (hh.2 i)
    have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hp i)) hfit
    rw [log_prod (fun i _ ↦ (hp i).ne'),log_prod (fun i _ ↦ (hp' i).ne')] at hlog
    have hlogeq (a : ℝ) (ha : 0<a) (i : Fin n) :
        log (density (s.obs i w) σ a)=positiveHeldLog σ (s.obs i w) a := by
      rw [positiveHeldLog_eq_Lomax hs ha,positive_logDensity_eq hs ha (hh.2 i)]
      simp [heldPositiveLomax,Lomax.reportedLogDensity,Lomax.toPair_report,Lomax.safeLogDensity,
        Lomax.positiveObs,hh.2 i]
    change (∑ i ∈ Finset.range n,positiveHeldLog σ (s.obs i w) (q 0)) ≤
      ∑ i ∈ Finset.range n,positiveHeldLog σ (s.obs i w) (m.estimate n w)
    rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    simpa only [hlogeq _ ha,hlogeq _ hh.1.2] using hlog
  let M := heldPositiveScoreMoments hs hξ
  let J : U ≃L[ℝ] U := ContinuousLinearEquiv.equivOfInverse
    (op (heldPositiveInfo ξ)) (op (heldPositiveInfo ξ)⁻¹)
    (Held.op_inv_left M.posDef) (Held.op_inv_right M.posDef)
  have H := (positiveHeldLocal hs hξ).mle_limit t z J (positiveHeldMeanHessian hs hξ)
    hcz hmax (M.inverse_information_clt t)
  exact ⟨hc,M.posDef,H.2⟩

/-- All regular shapes, with threshold and scale held. Fits may cross the
exponential seam and range over the entire feasible shape interval. -/
theorem held_scale_regular_mle_limit {σ ξ : ℝ} (hs : 0<σ) (hξ : -1/2<ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω ℝ)
    (hm : ProductFitsInProbability s (shapeOnlyDomain σ) (shapeOnlyPairEstimator σ m)) :
    Consistent P m.estimate ξ ∧ Efficient P (fun n w ↦ Held.scalar (m.estimate n w))
      (Held.scalar ξ) (heldPositiveInfo ξ) := by
  rcases lt_trichotomy ξ 0 with hn|rfl|hp
  · have hex : ∃ c α : ℝ, 0<c ∧ 2<α ∧ σ=c/α ∧ ξ= -1/α := by
      refine ⟨-σ/ξ,-1/ξ,div_pos_of_neg_of_neg (neg_neg_of_pos hs) hn,
        (lt_div_iff_of_neg hn).mpr (by linarith),?_,?_⟩
      · field_simp [hn.ne]
      · simp
    obtain ⟨c,α,hc,ha,rfl,rfl⟩ := hex
    have H := negative_held_scale_mle_limit hc ha s m hm
    refine ⟨H.1,?_⟩
    have he : (reportedInformation (c/α) (-1/α)).submatrix (fun _ : Fin 1 ↦ 1)
        (fun _ : Fin 1 ↦ 1) = heldPositiveInfo (-1/α) := by
      ext i j
      fin_cases i; fin_cases j
      simp [reportedInformation,heldPositiveInfo]
    exact he ▸ H.2
  · have H := seam_held_scale_mle_limit hs s m hm
    refine ⟨H.1,?_⟩
    simpa [heldPositiveInfo] using H.2
  · exact positive_held_scale_mle_limit hs hp s m hm

end Asymptotics.Endpoint.GPDJoint
