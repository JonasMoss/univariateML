module

public import Asymptotics.Families.PIGPoissonFace
import all Asymptotics.Families.PIGPoissonFace
public import Asymptotics.Face.NBinomUnconditional
public import Asymptotics.Families.FaceHessianCommon
import all UnivariateML.Family.Discrete3PIG
import all UnivariateML.Family.Base8CMP
import all Asymptotics.Families.PIGRegular
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Algebra.Polynomial.Eval.Degree
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Analysis.Calculus.Deriv.Inv

set_option linter.style.header false

/-! # Held-mean Poisson-inverse-Gaussian seam -/
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Polynomial
open scoped ENNReal NNReal InnerProductSpace Polynomial Matrix
open UnivariateML.Discrete3PIG

open scoped ContDiff

namespace Asymptotics.PIGHeldPoissonFace

noncomputable section

open Face FaceHessianCommon
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ)

def fitDomain (μ : ℝ) : Set U := {z | 0≤z 0 ∧ z 0<μ}
def nullDomain : Set U := coordinateNull 0
def ambient (μ : ℝ) : Set U := {z | -μ<z 0 ∧ z 0<μ}
def chart (μ : ℝ) (z : U) : V := !₂[μ-z 0,μ*(μ-z 0)/(μ+z 0)]
def t (μ r : ℝ) : ℝ := 2*r/(μ^2-r^2)
def tD (μ r : ℝ) : ℝ := 2*(μ^2+r^2)/(μ^2-r^2)^2
def tH (μ r : ℝ) : ℝ := 4*r*(3*μ^2+r^2)/(μ^2-r^2)^3
def B (μ r : ℝ) : ℝ := Real.log μ+Real.log (μ-r)-Real.log (μ+r)
def BD (μ r : ℝ) : ℝ := -(μ-r)⁻¹-(μ+r)⁻¹
def BH (μ r : ℝ) : ℝ := -1/(μ-r)^2+1/(μ+r)^2
def scalarLog (μ : ℝ) (k : ℕ) (r : ℝ) : ℝ :=
  -μ+r+(k:ℝ)*B μ r+PIGBesselFace.L k (t μ r)-Real.log (k.factorial:ℝ)
def scalarScore (μ : ℝ) (k : ℕ) (r : ℝ) : ℝ :=
  1+(k:ℝ)*BD μ r+PIGBesselFace.D k (t μ r)*tD μ r
def scalarHess (μ : ℝ) (k : ℕ) (r : ℝ) : ℝ :=
  (k:ℝ)*BH μ r+PIGBesselFace.H k (t μ r)*(tD μ r)^2+
    PIGBesselFace.D k (t μ r)*tH μ r

def L (μ : ℝ) (k : ℕ) (z : U) : ℝ := scalarLog μ k (z 0)
def G (μ : ℝ) (k : ℕ) (z : U) : U := !₂[scalarScore μ k (z 0)]
def H (μ : ℝ) (k : ℕ) (z : U) : U→L[ℝ] U :=
  scalarHess μ k (z 0) • ContinuousLinearMap.id ℝ U

theorem chart_zero (μ : ℝ) (hμ : 0<μ) : chart μ 0=PIGPoissonFace.truth μ := by
  ext i
  fin_cases i <;> simp [chart,PIGPoissonFace.truth,hμ.ne']

theorem chart_mem {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈fitDomain μ) :
    chart μ z∈PIGPoissonFace.domain := by
  rcases hz with ⟨h0,hz⟩
  have hd : 0<μ-z 0 := sub_pos.mpr hz
  have hu : 0<μ+z 0 := by linarith
  change 0<μ-z 0 ∧ (μ-z 0)/2<μ*(μ-z 0)/(μ+z 0) ∧
    μ*(μ-z 0)/(μ+z 0)≤μ-z 0
  refine ⟨hd,(lt_div_iff₀ hu).mpr ?_,(div_le_iff₀ hu).mpr ?_⟩
  · nlinarith [sq_pos_of_pos hd]
  · nlinarith [mul_nonneg hd.le h0]

theorem chart_preimage_domain {μ : ℝ} (hμ : 0<μ) :
    chart μ ⁻¹' PIGPoissonFace.domain=fitDomain μ := by
  ext z
  constructor
  · intro hz
    have hd : 0<μ-z 0 := hz.1
    have hu : 0<μ*(μ-z 0)/(μ+z 0) := PIGPoissonFace.unit_pos hz
    have hden : 0<μ+z 0 := ((div_pos_iff.mp hu).resolve_right (fun h ↦ (mul_pos hμ hd).not_gt h.1)).2
    have he : μ*(μ-z 0)/(μ+z 0)≤μ-z 0 := hz.2.2
    have h := (div_le_iff₀ hden).mp he
    change 0≤z 0 ∧ z 0<μ
    refine ⟨?_,sub_pos.mp hd⟩
    by_contra! hneg
    nlinarith only [h,mul_neg_of_pos_of_neg hd hneg]
  · exact chart_mem hμ

theorem chart_arg {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈fitDomain μ) :
    PIGPoissonFace.arg (chart μ z)=t μ (z 0) := by
  have hd : 0<μ-z 0 := sub_pos.mpr hz.2
  have hu : 0<μ+z 0 := by linarith [hz.1]
  have hden : μ^2-(z 0)^2≠0 := by
    rw [show μ^2-(z 0)^2=(μ-z 0)*(μ+z 0) by ring]
    exact mul_ne_zero hd.ne' hu.ne'
  unfold PIGPoissonFace.arg chart t
  change 2*(μ-z 0-μ*(μ-z 0)/(μ+z 0))/(μ-z 0)^2=_
  field_simp [hd.ne',hu.ne',hden]
  ring

theorem L_eq {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈fitDomain μ) (k : ℕ) :
    L μ k z=PIGPoissonFace.extLog k (chart μ z) := by
  have hd : 0<μ-z 0 := sub_pos.mpr hz.2
  have hu : 0<μ+z 0 := by linarith [hz.1]
  unfold L scalarLog PIGPoissonFace.extLog PIGPoissonFace.A PIGPoissonFace.B B
  rw [chart_arg hμ hz]
  change _ = -(μ-z 0)+(k:ℝ)*Real.log (μ*(μ-z 0)/(μ+z 0))+_ - _
  rw [Real.log_div (mul_pos hμ hd).ne' hu.ne',Real.log_mul hμ.ne' hd.ne']
  ring

theorem chart_physical_mean {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈fitDomain μ)
    (hpos : 0<z 0) : (PIGPoissonFace.physical (chart μ z)) 0=μ := by
  have hd : 0<μ-z 0 := sub_pos.mpr hz.2
  have hu : 0<μ+z 0 := by linarith
  have hden : μ^2-(z 0)^2≠0 := by
    rw [show μ^2-(z 0)^2=(μ-z 0)*(μ+z 0) by ring]
    exact mul_ne_zero hd.ne' hu.ne'
  unfold PIGPoissonFace.physical
  change (chart μ z) 1/(1-(chart μ z) 0*PIGPoissonFace.arg (chart μ z))=μ
  rw [chart_arg hμ hz]
  change (μ*(μ-z 0)/(μ+z 0))/(1-(μ-z 0)*t μ (z 0))=μ
  have he : 1-(μ-z 0)*t μ (z 0)=(μ-z 0)/(μ+z 0) := by
    unfold t
    field_simp [hden,hu.ne']
    ring
  rw [he]
  field_simp [hd.ne',hu.ne']

theorem B_deriv {μ r : ℝ} (hμ : 0<μ) (hr : -μ<r ∧ r<μ) :
    HasDerivAt (B μ) (BD μ r) r := by
  have hm : 0<μ-r := by linarith [hr.2]
  have hp : 0<μ+r := by linarith [hr.1]
  have h1 := ((hasDerivAt_id r).const_sub μ).log hm.ne'
  have h2 := ((hasDerivAt_id r).const_add μ).log hp.ne'
  convert (h1.const_add (Real.log μ)).sub h2 using 1 <;> first | rfl | (funext x; simp [B]; ring) | (simp [BD]; ring)

theorem BD_deriv {μ r : ℝ} (hμ : 0<μ) (hr : -μ<r ∧ r<μ) :
    HasDerivAt (BD μ) (BH μ r) r := by
  have hm : 0<μ-r := by linarith [hr.2]
  have hp : 0<μ+r := by linarith [hr.1]
  have h1 := ((hasDerivAt_id r).const_sub μ).inv hm.ne'
  have h2 := ((hasDerivAt_id r).const_add μ).inv hp.ne'
  convert h1.neg.sub h2 using 1 <;> first | rfl | (funext x; simp [BD]; ring) | (simp [BH]; ring)

theorem den_pos {μ r : ℝ} (hr : -μ<r ∧ r<μ) : 0<μ^2-r^2 := by
  rw [show μ^2-r^2=(μ-r)*(μ+r) by ring]
  exact mul_pos (by linarith [hr.2]) (by linarith [hr.1])

theorem t_deriv {μ r : ℝ} (hr : -μ<r ∧ r<μ) : HasDerivAt (t μ) (tD μ r) r := by
  have h := ((hasDerivAt_id r).const_mul (2:ℝ)).div ((hasDerivAt_pow 2 r).const_sub (μ^2)) (den_pos hr).ne'
  convert h using 1
  · rfl
  · simp [tD]
    field_simp [(den_pos hr).ne']
    ring

theorem tD_deriv {μ r : ℝ} (hr : -μ<r ∧ r<μ) : HasDerivAt (tD μ) (tH μ r) r := by
  have h := (((hasDerivAt_pow 2 r).const_add (μ^2)).const_mul (2:ℝ)).div
    (((hasDerivAt_pow 2 r).const_sub (μ^2)).pow 2) (pow_ne_zero _ (den_pos hr).ne')
  convert h using 1
  · funext x; simp [tD,add_comm]
  · simp [tH]
    field_simp [(den_pos hr).ne']
    ring

theorem scalarScore_deriv {μ r : ℝ} (hμ : 0<μ) (hr : -μ<r ∧ r<μ) (k : ℕ) :
    HasDerivAt (scalarLog μ k) (scalarScore μ k r) r := by
  have h := (((hasDerivAt_id r).const_add (-μ)).add ((B_deriv hμ hr).const_mul (k:ℝ))).add
    ((PIGBesselFace.L_deriv k (t μ r)).comp r (t_deriv hr)) |>.sub_const (Real.log (k.factorial:ℝ))
  convert h using 1 <;> first | rfl | (funext x; simp [scalarLog]; ring) | (simp [scalarScore]; ring)

theorem scalarHess_deriv {μ r : ℝ} (hμ : 0<μ) (hr : -μ<r ∧ r<μ) (k : ℕ) :
    HasDerivAt (scalarScore μ k) (scalarHess μ k r) r := by
  have h := (((BD_deriv hμ hr).const_mul (k:ℝ)).const_add 1).add
    (((PIGBesselFace.D_deriv k (t μ r)).comp r (t_deriv hr)).mul (tD_deriv hr))
  convert h using 1 <;> first | rfl | (funext x; simp [scalarScore]; ring) | (simp [scalarHess]; ring)

theorem L_deriv {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈ambient μ) (k : ℕ) :
    HasFDerivAt (L μ k) (innerSL ℝ (G μ k z)) z := by
  apply ((scalarScore_deriv hμ hz k).comp_hasFDerivAt z (pr 0).hasFDerivAt).congr_fderiv
  ext v
  simp [G,PiLp.inner_apply,Fin.sum_univ_one,mul_comm]

theorem G_deriv {μ : ℝ} (hμ : 0<μ) {z : U} (hz : z∈ambient μ) (k : ℕ) :
    HasFDerivAt (G μ k) (H μ k z) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  apply ((scalarHess_deriv hμ hz k).comp_hasFDerivAt z (pr 0).hasFDerivAt).congr_fderiv
  ext v
  simp [H,smul_apply]

theorem ambient_open (μ : ℝ) : IsOpen (ambient μ) :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt (PiLp.continuous_apply 2 _ 0) continuous_const)
def point (μ : ℝ) (hμ : 0<μ) : InteriorPoint U :=
  ⟨ambient μ,ambient_open μ,0,by change -μ<0 ∧ 0<μ; exact ⟨by linarith,hμ⟩⟩

theorem scalar_continuity (μ : ℝ) :
    ContinuousOn (fun z : U ↦ t μ (z 0)) (ambient μ) ∧
    ContinuousOn (fun z : U ↦ tD μ (z 0)) (ambient μ) ∧
    ContinuousOn (fun z : U ↦ tH μ (z 0)) (ambient μ) ∧
    ContinuousOn (fun z : U ↦ BH μ (z 0)) (ambient μ) := by
  have hq : ContinuousOn (fun z : U ↦ z 0) (ambient μ) :=
    (PiLp.continuous_apply 2 _ 0).continuousOn
  have hden := (continuousOn_const (c:=μ^2)).sub (hq.pow 2)
  have hne (z : U) (hz : z∈ambient μ) : μ^2-(z 0)^2≠0 := (den_pos hz).ne'
  have h1 : ContinuousOn (fun z : U ↦ μ-z 0) (ambient μ) := continuousOn_const.sub hq
  have h2 : ContinuousOn (fun z : U ↦ μ+z 0) (ambient μ) := continuousOn_const.add hq
  unfold t tD tH BH
  refine ⟨((continuousOn_const (c:=(2:ℝ))).mul hq).div hden hne,
    ((continuousOn_const (c:=(2:ℝ))).mul ((continuousOn_const (c:=μ^2)).add (hq.pow 2))).div
      (hden.pow 2) (fun z hz ↦ pow_ne_zero _ (hne z hz)),
    (((continuousOn_const (c:=(4:ℝ))).mul hq).mul ((continuousOn_const (c:=3*μ^2)).add (hq.pow 2))).div
      (hden.pow 3) (fun z hz ↦ pow_ne_zero _ (hne z hz)),?_⟩
  exact (continuousOn_const.div (h1.pow 2) (fun z hz ↦ pow_ne_zero _ (sub_pos.mpr hz.2).ne')).add
    (continuousOn_const.div (h2.pow 2) (fun z hz ↦ pow_ne_zero _ (by linarith [hz.1])))

theorem H_continuousOn (μ : ℝ) (k : ℕ) : ContinuousOn (H μ k) (ambient μ) := by
  obtain ⟨ht,htD,htH,hBH⟩ := scalar_continuity μ
  have hD : Continuous (PIGBesselFace.D k) :=
    continuous_iff_continuousAt.mpr fun r ↦ (PIGBesselFace.D_deriv k r).continuousAt
  have hH := PIGBesselFace.H_continuous k
  unfold H scalarHess
  exact (((continuousOn_const.mul hBH).add ((hH.comp_continuousOn ht).mul (htD.pow 2))).add
    ((hD.comp_continuousOn ht).mul htH)).smul continuousOn_const

theorem ball_subset {μ : ℝ} (hμ : 0<μ) : Metric.closedBall (0:U) (μ/2)⊆ambient μ := by
  intro q hq
  have hb : |q 0|≤μ/2 := (PiLp.norm_apply_le q 0).trans (by simpa using hq)
  change -μ<q 0 ∧ q 0<μ
  constructor <;> linarith [(abs_le.mp hb).1,(abs_le.mp hb).2]

theorem bound_exists {μ : ℝ} (hμ : 0<μ) :
    ∃ M≥(1:ℝ), ∀ q∈Metric.closedBall (0:U) (μ/2),
      |t μ (q 0)|≤M ∧ |tD μ (q 0)|≤M ∧ |tH μ (q 0)|≤M ∧ |BH μ (q 0)|≤M := by
  let f := fun q : U ↦ 1+|t μ (q 0)|+|tD μ (q 0)|+|tH μ (q 0)|+|BH μ (q 0)|
  obtain ⟨ht,htD,htH,hBH⟩ := scalar_continuity μ
  have hc : ContinuousOn f (ambient μ) :=
    (((continuousOn_const.add ht.abs).add htD.abs).add htH.abs).add hBH.abs

  obtain ⟨B,hB⟩ := (isCompact_closedBall (0:U) (μ/2)).bddAbove_image (hc.mono (ball_subset hμ))
  let M := max 1 B
  refine ⟨M,le_max_left _ _,fun q hq ↦ ?_⟩
  have h : f q≤M := (hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)
  unfold f at h
  exact ⟨by linarith [abs_nonneg (tD μ (q 0)),abs_nonneg (tH μ (q 0)),abs_nonneg (BH μ (q 0))],
    by linarith [abs_nonneg (t μ (q 0)),abs_nonneg (tH μ (q 0)),abs_nonneg (BH μ (q 0))],
    by linarith [abs_nonneg (t μ (q 0)),abs_nonneg (tD μ (q 0)),abs_nonneg (BH μ (q 0))],
    by linarith [abs_nonneg (t μ (q 0)),abs_nonneg (tD μ (q 0)),abs_nonneg (tH μ (q 0))]⟩

theorem norm_H_bound {μ M : ℝ} {z : U} (hM : 1≤M)
    (ht : |t μ (z 0)|≤M) (htD : |tD μ (z 0)|≤M)
    (htH : |tH μ (z 0)|≤M) (hBH : |BH μ (z 0)|≤M) (k : ℕ) :
    ‖H μ k z‖≤M+(k:ℝ)*M+PIGBesselFace.c k*(1+M)*M+
      (2*(PIGBesselFace.c k)^2+PIGBesselFace.c k)*M^2 := by
  obtain ⟨hD,hH⟩ := PIGBesselFace.DH_bound k (by linarith : 0≤M) ht
  unfold H
  rw [norm_smul,Real.norm_eq_abs,ContinuousLinearMap.norm_id, mul_one]
  unfold scalarHess
  have h1 := (abs_add_le ((k:ℝ)*BH μ (z 0)+PIGBesselFace.H k (t μ (z 0))*(tD μ (z 0))^2)
    (PIGBesselFace.D k (t μ (z 0))*tH μ (z 0))).trans
    (add_le_add (abs_add_le _ _) le_rfl)
  simp only [abs_mul,abs_pow,abs_of_nonneg (Nat.cast_nonneg (α:=ℝ) k)] at h1
  have h2 := mul_le_mul_of_nonneg_left hBH (Nat.cast_nonneg (α:=ℝ) k)
  have h3 := mul_le_mul hH (pow_le_pow_left₀ (abs_nonneg _) htD 2) (by positivity)
    (by linarith [PIGBesselFace.c_nonneg k,sq_nonneg (PIGBesselFace.c k)])
  have h4 := mul_le_mul hD htH (abs_nonneg _) (by positivity [PIGBesselFace.c_nonneg k])
  linarith

theorem localLikelihood {μ : ℝ} (hμ : 0<μ) :
    Nonempty (LocalLikelihood (ν:=PIGPoissonFace.truthLaw μ hμ) (point μ hμ) (L μ) (G μ) (H μ)) := by
  obtain ⟨M,hM,h⟩ := bound_exists hμ
  refine ⟨⟨μ/2,by positivity,ball_subset hμ,
    fun k q hq ↦ L_deriv hμ (ball_subset hμ hq) k,
    fun k q hq ↦ G_deriv hμ (ball_subset hμ hq) k,
    fun k ↦ (H_continuousOn μ k).mono (ball_subset hμ),
    fun _ _ ↦ Measurable.of_discrete,_,PIGPoissonFace.envelope_integrable hμ M,?_⟩⟩
  intro k q hq
  obtain ⟨ht,htD,htH,hBH⟩ := h q hq
  exact norm_H_bound hM ht htD htH hBH k

def A (μ : ℝ) : U→L[ℝ] V := (2/μ^2) • Held.includeCoordinates (Fin.succEmb 1)
def M (μ : ℝ) : Matrix (Fin 1) (Fin 1) ℝ :=
  Held.information (A μ) (Face.NBinom.scoreCovariance μ)

theorem A_injective {μ : ℝ} (hμ : 0<μ) : Function.Injective (A μ) := by
  intro u v h
  unfold A at h
  apply (Held.includeCoordinates_isometry (Fin.succEmb 1)).injective
  apply (smul_right_injective V (show (2/μ^2:ℝ)≠0 by positivity))
  exact h

theorem G_zero {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    G μ k 0=(A μ).adjoint (Face.NBinom.score μ k) := by
  apply ext_inner_right ℝ
  intro v
  rw [ContinuousLinearMap.adjoint_inner_left,Face.NBinom.score_projection hμ]
  unfold G scalarScore BD t tD A
  simp only [PiLp.zero_apply,zero_pow (by decide : 2≠0),mul_zero,zero_div,
    PIGBesselFace.D_zero,PiLp.smul_apply,smul_eq_mul]
  have he1 : Held.includeCoordinates (Fin.succEmb 1) v 0=0 := by
    apply Held.includeCoordinates_held
    rintro ⟨i,hi⟩
    fin_cases i
    simp [Fin.succEmb] at hi
  have he2 : Held.includeCoordinates (Fin.succEmb 1) v 1=v 0 :=
    Held.includeCoordinates_free (Fin.succEmb 1) v 0
  simp [PiLp.inner_apply,Fin.sum_univ_one,he1,he2,PIGBesselFace.c]
  field_simp [hμ.ne']
  ring

theorem scoreMoments {μ : ℝ} (hμ : 0<μ) :
    ScoreMoments (PIGPoissonFace.truthLaw μ hμ) (fun k ↦ G μ k 0) (M μ) := by
  simpa only [← G_zero hμ,M,PIGPoissonFace.truthLaw] using
    Held.scoreMoments_restrict (Face.NBinom.score_moments hμ) (A μ) (A_injective hμ)

theorem M_quad {μ : ℝ} (hμ : 0<μ) (v : U) :
    ⟪op (M μ) v,v⟫_ℝ=(2/μ^2)*(v 0)^2 := by
  rw [M,Held.information_quadratic,Face.NBinom.scoreCovariance_operator,Face.NBinom.information_inner]
  unfold A
  have he1 : Held.includeCoordinates (Fin.succEmb 1) v 0=0 := by
    apply Held.includeCoordinates_held
    rintro ⟨i,hi⟩
    fin_cases i
    simp [Fin.succEmb] at hi
  have he2 : Held.includeCoordinates (Fin.succEmb 1) v 1=v 0 :=
    Held.includeCoordinates_free (Fin.succEmb 1) v 0
  simp [smul_apply,PiLp.smul_apply,he1,he2]
  field_simp [hμ.ne']

theorem H_zero {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    H μ k 0=(-4*PIGBesselFace.c k/μ^4) • ContinuousLinearMap.id ℝ U := by
  unfold H scalarHess BH t tD tH
  simp [PIGBesselFace.D_zero,PIGBesselFace.H_zero]
  congr 1
  field_simp [hμ.ne']
  ring

theorem mean_hessian {μ : ℝ} (hμ : 0<μ) :
    (∫ k,H μ k 0 ∂PIGPoissonFace.truthLaw μ hμ)=-op (M μ) := by
  obtain ⟨Lh⟩ := localLikelihood hμ
  have hi : Integrable (fun k ↦ H μ k 0) (PIGPoissonFace.truthLaw μ hμ) :=
    Lh.integrable_envelope.mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ Lh.bound k _ (Metric.mem_closedBall_self Lh.radius_pos.le))
  apply ContinuousLinearMap.ext
  intro v
  ext i
  fin_cases i
  let ev := (pr 0).comp (ContinuousLinearMap.apply ℝ U v)
  change ev (∫ k,H μ k 0 ∂PIGPoissonFace.truthLaw μ hμ)=_
  rw [← ev.integral_comp_comm hi]
  change (∫ k,(H μ k 0 v) 0 ∂PIGPoissonFace.truthLaw μ hμ)=_
  simp_rw [H_zero hμ,smul_apply,ContinuousLinearMap.id_apply,PiLp.smul_apply,smul_eq_mul]
  have he (k : ℕ) : (-4*PIGBesselFace.c k/μ^4)*v 0 =
    0*(k:ℝ)^4+0*(k:ℝ)^3+(-2*v 0/μ^4)*(k:ℝ)^2+(2*v 0/μ^4)*k+0 := by
    unfold PIGBesselFace.c
    ring
  simp_rw [he]
  rw [PIGPoissonFace.truthLaw,Face.NBinom.poly_integral,Real.coe_toNNReal _ hμ.le]
  let e := EuclideanSpace.basisFun (Fin 1) ℝ 0
  have he0 : e 0=1 := by simp [e,EuclideanSpace.basisFun_apply]
  have hq := M_quad hμ e
  rw [real_inner_comm,show e=EuclideanSpace.basisFun (Fin 1) ℝ 0 from rfl,
    EuclideanSpace.basisFun_inner] at hq
  change (op (M μ) e) 0=(2/μ^2)*(e 0)^2 at hq
  rw [he0,one_pow,mul_one] at hq
  have hlin : (op (M μ) v) 0=(2/μ^2)*v 0 := by
    have hv : v=(v 0) • e := by
      ext j
      fin_cases j
      change v 0 = v 0*e 0
      rw [he0,mul_one]
    calc
      _ = (op (M μ) ((v 0) • e)) 0 := by rw [← hv]
      _ = _ := by rw [map_smul,PiLp.smul_apply,smul_eq_mul,hq]; ring
  change _= -(op (M μ) v) 0
  rw [hlin]
  field_simp [hμ.ne']
  ring

theorem fit_convex (μ : ℝ) : Convex ℝ (fitDomain μ) :=
  ((convex_Ici (0:ℝ)).inter (convex_Iio μ)).linear_preimage (pr 0).toLinearMap
theorem fit_truth {μ : ℝ} (hμ : 0<μ) : (0:U)∈fitDomain μ := by exact ⟨le_rfl,hμ⟩
theorem null_truth : (0:U)∈nullDomain := rfl
theorem null_subset {μ : ℝ} (hμ : 0<μ) : nullDomain⊆fitDomain μ := by
  intro z hz
  change z 0=0 at hz
  change 0≤z 0 ∧ z 0<μ
  rw [hz]
  exact ⟨le_rfl,hμ⟩

theorem fit_tangent {μ : ℝ} (hμ : 0<μ) :
    tangent (fitDomain μ) (0:U)={h | 0≤⟪EuclideanSpace.basisFun (Fin 1) ℝ 0,h⟫_ℝ} := by
  have he : {h : U | 0≤⟪EuclideanSpace.basisFun (Fin 1) ℝ 0,h⟫_ℝ} = {h : U | 0≤h 0} := by
    ext h
    change 0≤⟪EuclideanSpace.basisFun (Fin 1) ℝ 0,h⟫_ℝ ↔ 0≤h 0
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 0))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : localMap (0:U) n h∈fitDomain μ := hn
    have hh' : 0≤(scale n)⁻¹*h 0 := by simpa using hq.1
    exact (mul_nonneg_iff_of_pos_left (inv_pos.mpr (scale_pos n))).mp hh'
  · intro h hh
    have hs : Tendsto (fun n : ℕ ↦ (scale n)⁻¹) atTop (𝓝 0) := by
      refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      rw [scale_eq hn]; rfl
    have hlim : Tendsto (fun n : ℕ ↦ (scale n)⁻¹*h 0) atTop (𝓝 0) := by
      simpa using hs.mul_const (h 0)
    obtain ⟨n,hn⟩ := (hlim.eventually (Iio_mem_nhds hμ)).exists
    apply subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
    change localMap (0:U) n h∈fitDomain μ
    have h0 : 0≤(scale n)⁻¹*h 0 := mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh
    exact ⟨by simpa using h0,by simpa using hn⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {μ : ℝ} (hμ : 0<μ) {D : Set U} (hD : D⊆fitDomain μ)
    (ht : (0:U)∈D) (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) D m) :
    Consistent P m.estimate 0 := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=(0:U))
    (C:=meanGap s (L μ) 0) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := PIGPoissonFace.excludes_away hμ s hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    have hq := chart_mem hμ (hD hz.1)
    have hdist : dist z (0:U)≤dist (chart μ z) (PIGPoissonFace.truth μ) := by
      rw [dist_zero_right,dist_eq_norm,EuclideanSpace.norm_eq,Fin.sum_univ_one,Real.sqrt_sq (norm_nonneg _)]
      have h := PiLp.norm_apply_le (chart μ z-PIGPoissonFace.truth μ) (0:Fin 2)
      change |μ-z 0-μ|≤_ at h
      rw [show μ-z 0-μ= -z 0 by ring,abs_neg] at h
      exact h
    have he := h n w hw (chart μ z) ⟨hq,hz.2.trans hdist⟩
    have hEq (k : ℕ) (q : U) (hq' : q∈fitDomain μ) :
        L μ k q=PIGPoissonFace.logDensity k (chart μ q) := by
      rw [L_eq hμ hq',PIGPoissonFace.extLog_eq (chart_mem hμ hq')]
    simpa only [meanGap,empiricalMean,hEq _ _ (hD hz.1),hEq _ _ (fit_truth hμ),
      chart_zero μ hμ] using he
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

theorem L_measurable (μ : ℝ) : Measurable (fun z : ℕ×U ↦ L μ z.1 z.2) := by
  apply measurable_from_prod_countable_right
  intro k
  change Measurable (L μ k)
  have ht : Measurable (t μ) := by unfold t; fun_prop
  have hB : Measurable (B μ) := by unfold B; fun_prop
  have hL : Measurable (fun r : ℝ ↦ PIGBesselFace.L k (t μ r)) :=
    ((PIGBesselFace.L_contDiff k).continuous.measurable).comp ht
  have hs : Measurable (scalarLog μ k) :=
    ((((measurable_id.const_add (-μ)).add (hB.const_mul (k:ℝ))).add hL).sub_const _)
  exact hs.comp (pr 0).continuous.measurable

theorem sample_measurable {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ))
    {f : Ω→U} (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s (L μ) n w (f w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    (L_measurable μ).comp_aemeasurable ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_restricted {μ : ℝ} (hμ : 0<μ)
    {D : Set U} (hD : D⊆fitDomain μ) (hd : Convex ℝ D) (ht : (0:U)∈D)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) D m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent D 0) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M μ) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M μ)⁻¹) := by
  obtain ⟨H⟩ := localLikelihood hμ
  have S := scoreMoments hμ
  let I := matrixInformation S.posDef
  have h := joint_expansions H (mean_hessian hμ) I s (D:=D)
  have hc := consistent hμ hD ht s m hm
  have hl := Face.local_mle_limit (sample:=s) (ℓ:=L μ) (p:=0) hd ht I
    (FaceHessianCommon.score_clt S s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable hμ s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable hμ s aemeasurable_const n))
  exact ⟨hc,hl.1⟩

theorem mle_limit_face {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) (fitDomain μ) m) :
    let I := matrixInformation (scoreMoments hμ).posDef
    let b := argmax (C:=tangent (fitDomain μ) 0) isClosed_closure (zero_mem_tangent _ _ (fit_truth hμ)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M μ) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M μ)⁻¹) :=
  mle_limit_restricted hμ Subset.rfl (fit_convex μ) (fit_truth hμ) s m hm

theorem profile_lr {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L μ) (fitDomain μ) m)
    (hf : MaximizesInProbability s (L μ) nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (L μ) n w (m.estimate n w)-
        sampleLogLikelihood s (L μ) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  obtain ⟨H⟩ := localLikelihood hμ
  have S := scoreMoments hμ
  have hv : EuclideanSpace.basisFun (Fin 1) ℝ 0≠0 := by
    intro h
    have hh := congrArg (fun v : U ↦ v 0) h
    simp [EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hμ s m hm).2
  have hF := (mle_limit_restricted hμ (null_subset hμ) (coordinateNull_convex 0) null_truth s f hf).2
  exact profiled_lr H S (mean_hessian hμ) s (fit_convex μ) (coordinateNull_convex 0)
    (fit_truth hμ) null_truth hv (fit_tangent hμ) (coordinateNull_tangent 0 rfl) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable hμ s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable hμ s (f.measurable_estimate n).aemeasurable n))

theorem chart_covers {μ : ℝ} (hμ : 0<μ) {q : V}
    (hq : q∈PIGRegular.domain) (hmean : q 0=μ) :
    ∃ z∈fitDomain μ, 0<z 0 ∧ PIGPoissonFace.physical (chart μ z)=q := by
  let p := PIGPoissonFace.chart q
  have ⟨hp,hl⟩ := PIGPoissonFace.chart_mem hq
  have hd : 0<p 0 := hp.1
  have hu : 0<p 1 := PIGPoissonFace.unit_pos hp
  have hden : 0<2*p 1-p 0 := by linarith [hp.2.1]
  have hphys := PIGPoissonFace.physical_chart hq
  have he : (PIGPoissonFace.physical p) 0=p 0*p 1/(2*p 1-p 0) := by
    change p 1/(1-p 0*PIGPoissonFace.arg p)=_
    have hh : 1-p 0*PIGPoissonFace.arg p=(2*p 1-p 0)/p 0 := by
      unfold PIGPoissonFace.arg
      field_simp [hd.ne']
      ring
    rw [hh]
    field_simp [hd.ne',hden.ne']
  have hm : μ*(2*p 1-p 0)=p 0*p 1 := by
    apply (eq_div_iff hden.ne').mp
    rw [← hmean,← he]
    exact congrArg (fun v : V ↦ v 0) hphys |>.symm
  have hr : 0<μ-p 0 := by
    have h : (μ-p 0)*(2*p 1-p 0)=p 0*(p 0-p 1) := by nlinarith only [hm]
    exact pos_of_mul_pos_left (h ▸ mul_pos hd (sub_pos.mpr hl)) hden.le
  let z : U := !₂[μ-p 0]
  have hz : z∈fitDomain μ := by exact ⟨hr.le,by change μ-p 0<μ; linarith⟩
  refine ⟨z,hz,hr,?_⟩
  have hEq : chart μ z=p := by
    ext i
    fin_cases i
    · change μ-(μ-p 0)=p 0
      ring
    · change μ*(μ-(μ-p 0))/(μ+(μ-p 0))=p 1
      apply (div_eq_iff (by linarith [hr,hμ] : μ+(μ-p 0)≠0)).mpr
      nlinarith only [hm]
  rw [hEq]
  exact hphys

theorem completed_fit_to_chart {μ : ℝ} (hμ : 0<μ)
    (s : IIDSample P (PIGPoissonFace.truthLaw μ hμ)) (m : EstimatorSequence Ω U)
    (hm : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈chart μ ⁻¹' PIGPoissonFace.completedDomain ∧
      IsMaxOn (fun z ↦ ∏ i∈Finset.range n,PIGPoissonFace.completedMass (chart μ z) (s.obs i w))
        (chart μ ⁻¹' PIGPoissonFace.completedDomain) (m.estimate n w))}) atTop (𝓝 0)) :
    MaximizesInProbability s (L μ) (fitDomain μ) m := by
  have h := PIGPoissonFace.completed_to_domain hμ s (chart μ) 0 (chart_zero μ hμ) m hm
  rw [chart_preimage_domain hμ] at h
  exact (ExpFamily.maximizesInProbability_iff_add s (L:=L μ)
    (K:=fun k z ↦ PIGPoissonFace.extLog k (chart μ z)) (c:=fun _ ↦ 0)
    (fun k z hz ↦ by rw [← L_eq hμ hz]; simp) m).mp h

end
end Asymptotics.PIGHeldPoissonFace

end
