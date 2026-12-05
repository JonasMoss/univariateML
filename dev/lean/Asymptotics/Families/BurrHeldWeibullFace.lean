module

public import Asymptotics.Families.BetaPrimeGammaFace
public import Asymptotics.Face.Halfspace
public import UnivariateML.Family.ShapeFacesInverseBurr
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Held-power Burr and reciprocal Burr at the Weibull seam

The powered observation is exponential at the face and Lomax in the
interior. Work in the gamma seam chart with its first two coordinates
fixed at one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory RealInnerProductSpace ProbabilityTheory Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.BurrHeldWeibullFace

noncomputable section

open Asymptotics.GammaFace Asymptotics.Face

local notation "V" => GammaFace.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def alternative : Set V := betaHeldDomain 1
def null : Set V := alternative ∩ {q | q 3 = 0}

theorem alternative_convex : Convex ℝ alternative := betaHeldDomain_convex 1
theorem null_convex : Convex ℝ null :=
  alternative_convex.inter ((convex_singleton (0:ℝ)).linear_preimage
    ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3).toLinearMap))

theorem null_truth {m : ℝ} : truth (BetaPrime.faceParam 1 m) ∈ null :=
  ⟨betaHeldTruth_mem one_pos,rfl⟩

theorem alt_tangent {m : ℝ} :
    tangent alternative (truth (BetaPrime.faceParam 1 m)) =
      {h : V | h 0 = 0 ∧ h 1 = 0 ∧ 0 ≤ h 3} := by
  rw [alternative,betaHeld_tangent one_pos]
  ext h
  simp only [mem_ofPred_eq]
  tauto

theorem null_tangent {m : ℝ} :
    tangent null (truth (BetaPrime.faceParam 1 m)) =
      {h : V | h 0 = 0 ∧ h 1 = 0 ∧ h 3 = 0} := by
  let p := truth (BetaPrime.faceParam 1 m)
  have hp : p ∈ null := null_truth
  have h0 : p 0 = 1 := rfl
  have h1 : p 1 = 1 := rfl
  have h3 : p 3 = 0 := rfl
  have hc (i : Fin 4) : Continuous (fun h : V ↦ h i) :=
    PiLp.continuous_apply 2 _ i
  apply Subset.antisymm
  · apply closure_minimal _ ((isClosed_eq (hc 0) continuous_const).inter
      ((isClosed_eq (hc 1) continuous_const).inter (isClosed_eq (hc 3) continuous_const)))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hn' : localMap p n h ∈ null := hn
    have he : localMap p n h 3 = 0 := hn'.2
    rw [coord_localMap,h3,zero_add] at he
    have hh3 := (mul_eq_zero.mp he).resolve_left (inv_ne_zero (scale_pos n).ne')
    have hh' : h ∈ tangent alternative p := local_subset_tangent _ _ n hn'.1
    rw [show p = truth (BetaPrime.faceParam 1 m) from rfl,alt_tangent] at hh'
    exact ⟨hh'.1,hh'.2.1,hh3⟩
  · intro h hh
    have h2 : 0 < p 2 := hp.1.1.1.1.2.2
    obtain ⟨n,hn2⟩ := (local_positive_eventually p h 2 h2).exists
    have hn0 : localMap p n h 0 = 1 := by rw [coord_localMap,h0,hh.1,mul_zero,add_zero]
    have hn1 : localMap p n h 1 = 1 := by rw [coord_localMap,h1,hh.2.1,mul_zero,add_zero]
    have hn3 : localMap p n h 3 = 0 := by rw [coord_localMap,h3,hh.2.2,mul_zero,add_zero]
    exact subset_closure (mem_iUnion.mpr ⟨n,show localMap p n h ∈ null from
      ⟨⟨⟨⟨⟨by change 0 < localMap p n h 0; rw [hn0]; norm_num,
        by change 0 < localMap p n h 1; rw [hn1]; norm_num,hn2⟩,by rw [hn3]⟩,hn1⟩,hn0⟩,hn3⟩⟩)

def e (i : Fin 4) : V := EuclideanSpace.basisFun (Fin 4) ℝ i

theorem e_inner (i : Fin 4) (x : V) : ⟪e i,x⟫_ℝ = x i := by
  unfold e
  rw [EuclideanSpace.basisFun_inner]

theorem e_apply (i j : Fin 4) : e i j = if j = i then 1 else 0 := by
  simp [e,EuclideanSpace.basisFun_apply,PiLp.single_apply]

/-- Efficient transverse tangent direction, orthogonal to the scale score
in the information metric. -/
def orthogonalDirection (J : V →L[ℝ] V) : V :=
  e 3 - (⟪J (e 3),e 2⟫_ℝ / ⟪J (e 2),e 2⟫_ℝ) • e 2

theorem e_ne_zero (i : Fin 4) : e i ≠ 0 := by
  intro h
  have hh := congrArg (fun x : V ↦ x i) h
  simp [e_apply] at hh

theorem information_e_pos {J : V →L[ℝ] V} (H : Information J) (i : Fin 4) :
    0 < ⟪J (e i),e i⟫_ℝ :=
  (mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr (e_ne_zero i)))).trans_le (H.lower _)

theorem orthogonalDirection_coord (J : V →L[ℝ] V) :
    orthogonalDirection J 0 = 0 ∧ orthogonalDirection J 1 = 0 ∧ orthogonalDirection J 3 = 1 := by
  simp [orthogonalDirection,PiLp.sub_apply,PiLp.smul_apply,e_apply]

theorem orthogonalDirection_ne_zero (J : V →L[ℝ] V) :
    orthogonalDirection J ≠ 0 := by
  intro he
  have hh := (orthogonalDirection_coord J).2.2
  rw [he] at hh
  norm_num at hh

theorem orthogonalDirection_pos {J : V →L[ℝ] V} (H : Information J) :
    0 < ⟪J (orthogonalDirection J),orthogonalDirection J⟫_ℝ :=
  (mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr (orthogonalDirection_ne_zero J)))).trans_le (H.lower _)

theorem orthogonalDirection_orthogonal {J : V →L[ℝ] V} (H : Information J) :
    ⟪J (orthogonalDirection J),e 2⟫_ℝ = 0 := by
  simp only [orthogonalDirection,map_sub,map_smul,inner_sub_left,real_inner_smul_left]
  field_simp [(information_e_pos H 2).ne']
  ring

theorem slice_decomp {J : V →L[ℝ] V} {x : V} (h0 : x 0 = 0) (h1 : x 1 = 0) :
    x = (x 2 + (⟪J (e 3),e 2⟫_ℝ / ⟪J (e 2),e 2⟫_ℝ)*x 3) • e 2 +
      x 3 • orthogonalDirection J := by
  ext i
  fin_cases i <;> simp [orthogonalDirection,PiLp.add_apply,PiLp.sub_apply,PiLp.smul_apply,e_apply,h0,h1] <;> ring

/-- Minimized quadratic difference on the two-dimensional slice: scale
is optimized under both hypotheses. -/
theorem slice_lr {J : V →L[ℝ] V} (H : Information J) (u : V) :
    let A : Set V := {h | h 0 = 0 ∧ h 1 = 0 ∧ 0 ≤ h 3}
    let F : Set V := {h | h 0 = 0 ∧ h 1 = 0 ∧ h 3 = 0}
    let w := orthogonalDirection J
    ∀ {a b : V}, a ∈ F → IsMinOn (criterion J u) F a →
      b ∈ A → IsMinOn (criterion J u) A b →
      2*(criterion J u a-criterion J u b) =
      (max 0 (⟪u,w⟫_ℝ / Real.sqrt ⟪J w,w⟫_ℝ))^2 := by
  intro A F w a b ha hamin hb hbmin
  let j := ⟪J (e 2),e 2⟫_ℝ
  let q := ⟪J w,w⟫_ℝ
  let S := ⟪u,w⟫_ℝ
  let t := max 0 (S/q)
  let f := (⟪u,e 2⟫_ℝ/j) • e 2
  let g := f+t • w
  have hj : 0 < j := information_e_pos H 2
  have hq : 0 < q := orthogonalDirection_pos H
  have horth : ⟪J w,e 2⟫_ℝ = 0 := orthogonalDirection_orthogonal H
  have horth' : ⟪J (e 2),w⟫_ℝ = 0 := (H.symmetric _ _).trans horth
  have hf : f ∈ F := by
    simp [F,f,PiLp.smul_apply,e_apply]
  have hg : g ∈ A := by
    have ht : 0 ≤ t := le_max_left _ _
    obtain ⟨h0,h1,h3⟩ := orthogonalDirection_coord J
    simp [A,g,f,w,PiLp.add_apply,PiLp.smul_apply,e_apply,h0,h1,h3,ht]
  have hfe : ⟪J f-u,e 2⟫_ℝ = 0 := by
    simp only [f,map_smul,inner_sub_left,real_inner_smul_left]
    change (⟪u,e 2⟫_ℝ/j)*j-⟪u,e 2⟫_ℝ=0
    rw [div_mul_cancel₀ _ hj.ne',sub_self]
  have hfw : ⟪J f-u,w⟫_ℝ = -S := by
    simp only [f,map_smul,inner_sub_left,real_inner_smul_left,horth',mul_zero,zero_sub,S]
  have hge : ⟪J g-u,e 2⟫_ℝ = 0 := by
    simp only [g,map_add,map_smul,inner_sub_left,inner_add_left,real_inner_smul_left,horth,mul_zero,add_zero]
    simpa only [inner_sub_left] using hfe
  have hgw : ⟪J g-u,w⟫_ℝ = q*t-S := by
    simp only [g,map_add,map_smul,inner_sub_left,inner_add_left,real_inner_smul_left]
    have hh : ⟪J f,w⟫_ℝ-⟪u,w⟫_ℝ = -S := by simpa only [inner_sub_left] using hfw
    dsimp [q]
    linarith
  have hfm : IsMinOn (criterion J u) F f := by
    intro x hx
    have hx' : (x-f) 0 = 0 ∧ (x-f) 1 = 0 ∧ (x-f) 3 = 0 := by
      rcases hx with ⟨h0,h1,h3⟩
      simp [f,PiLp.sub_apply,PiLp.smul_apply,e_apply,h0,h1,h3]
    have hlin : ⟪J f-u,x-f⟫_ℝ=0 := by
      rw [slice_decomp (J:=J) hx'.1 hx'.2.1]
      simp only [hx'.2.2,mul_zero,add_zero,zero_smul,real_inner_smul_right,hfe]
    change criterion J u f ≤ criterion J u x
    have hh := criterion_sub H u x f
    rw [hlin,add_zero] at hh
    linarith [H.lower (x-f),mul_nonneg H.positive.le (sq_nonneg ‖x-f‖)]
  have hgm : IsMinOn (criterion J u) A g := by
    intro x hx
    have hx' : (x-g) 0 = 0 ∧ (x-g) 1 = 0 := by
      rcases hx with ⟨h0,h1,_⟩
      obtain ⟨hw0,hw1,_⟩ := orthogonalDirection_coord J
      simp [g,f,w,PiLp.sub_apply,PiLp.add_apply,PiLp.smul_apply,e_apply,h0,h1,hw0,hw1]
    have hx3 : (x-g) 3 = x 3-t := by
      simp [g,f,w,PiLp.sub_apply,PiLp.add_apply,PiLp.smul_apply,e_apply,(orthogonalDirection_coord J).2.2]
    have hlin : 0 ≤ ⟪J g-u,x-g⟫_ℝ := by
      rw [slice_decomp (J:=J) hx'.1 hx'.2]
      simp only [inner_add_right,real_inner_smul_right,hge,mul_zero,zero_add,hx3]
      change 0 ≤ (x 3-t)*⟪J g-u,w⟫_ℝ
      rw [hgw]
      rcases le_or_gt 0 S with hS | hS
      · rw [show t = S/q by exact max_eq_right (div_nonneg hS hq.le)]
        have he : q*(S/q)-S=0 := by field_simp; ring
        rw [he,mul_zero]
      · rw [show t = 0 by exact max_eq_left (div_nonpos_of_nonpos_of_nonneg hS.le hq.le)]
        simp only [sub_zero,mul_zero,zero_sub]
        exact mul_nonneg hx.2.2 (neg_nonneg.mpr hS.le)
    change criterion J u g ≤ criterion J u x
    linarith [criterion_sub H u x g,H.lower (x-g),mul_nonneg H.positive.le (sq_nonneg ‖x-g‖)]
  have hav : criterion J u a = criterion J u f :=
    le_antisymm (hamin hf) (hfm ha)
  have hbv : criterion J u b = criterion J u g :=
    le_antisymm (hbmin hg) (hgm hb)
  rw [hav,hbv]
  have he : g-f = t • w := by simp [g]
  have hh := criterion_sub H u g f
  simp only [he,map_smul,real_inner_smul_left,real_inner_smul_right,hfw] at hh
  change 2*(criterion J u f-criterion J u g) = (max 0 (S/Real.sqrt q))^2
  rcases le_or_gt 0 S with hS | hS
  · have ht : t = S/q := max_eq_right (div_nonneg hS hq.le)
    rw [max_eq_right (div_nonneg hS (Real.sqrt_nonneg _)),div_pow,Real.sq_sqrt hq.le]
    rw [ht] at hh
    change criterion J u g-criterion J u f = (S/q)*((S/q)*q)/2+(S/q)*(-S) at hh
    have eq : (S/q)* ((S/q)*q)/2+(S/q)*(-S) = -(S^2/q)/2 := by field_simp; ring
    rw [eq] at hh
    linarith
  · have ht : t = 0 := max_eq_left (div_nonpos_of_nonpos_of_nonneg hS.le hq.le)
    rw [max_eq_left (div_nonpos_of_nonpos_of_nonneg hS.le (Real.sqrt_nonneg _))]
    rw [ht] at hh
    simp at hh
    linarith

/-- The original Burr likelihood with powered observations exp(y)
is exactly the held-power Pareto IV seam already proved in the gamma
family. No truncation of the finite positive shape/scale domain occurs. -/
theorem burr_chart_logDensity {c : ℝ} (hc : 0 < c) {w : V}
    (hw : w ∈ alternative) (y : ℝ) :
    paretoIV_seamLogDensity c y w = logDensity y w + (Real.log c-y/c) :=
  paretoIV_seam_eq hc hw y

theorem burr_chart_covers {c k s : ℝ} (hc : 0 < c) (hk : 0 < k) (hs : 0 < s) :
    ∃ w ∈ alternative, 0 < w 3 ∧ (w 3)⁻¹ = k ∧ (w 2/w 3)^(1/c:ℝ) = s := by
  let w : V := !₂[1,1,s^c/k,1/k]
  have hw : w ∈ alternative := by
    refine ⟨⟨⟨⟨one_pos,one_pos,?_⟩,?_⟩,rfl⟩,rfl⟩
    · exact div_pos (Real.rpow_pos_of_pos hs _) hk
    · exact (one_div_pos.mpr hk).le
  refine ⟨w,hw,one_div_pos.mpr hk,?_,?_⟩
  · change (1/k)⁻¹ = k
    simp [one_div]
  · change ((s^c/k)/(1/k))^(1/c:ℝ) = s
    rw [show (s^c/k)/(1/k) = s^c by field_simp]
    rw [← Real.rpow_mul hs.le]
    rw [show c*(1/c)=1 by field_simp]
    exact Real.rpow_one s

def reciprocalSeamLogDensity (c y : ℝ) (w : V) : ℝ :=
  if w 3 = 0 then -Real.log (w 2)-Real.exp y/w 2 + Real.log c + (c+1)*(y/c)
  else UnivariateML.ShapeFacesInverseBurr.logDensity (w 3)⁻¹ c
    ((w 2/w 3)^(1/c:ℝ))⁻¹ (Real.exp (-y/c))

theorem reciprocal_chart_logDensity {c : ℝ} (hc : 0 < c) {w : V}
    (hw : w ∈ alternative) (y : ℝ) :
    reciprocalSeamLogDensity c y w = logDensity y w + (Real.log c+y/c) := by
  have h := burr_chart_logDensity hc hw y
  by_cases ht : w 3 = 0
  · rw [reciprocalSeamLogDensity,ite_eq_left ht,paretoIV_seamLogDensity,ite_eq_left ht] at *
    linarith
  · rw [reciprocalSeamLogDensity,ite_eq_right ht,paretoIV_seamLogDensity,ite_eq_right ht] at *
    unfold UnivariateML.ShapeFacesInverseBurr.logDensity UnivariateML.Transfer.Burr.logDensity at *
    have hs : 0 < (w 2/w 3)^(1/c:ℝ) :=
      Real.rpow_pos_of_pos (div_pos hw.1.1.1.2.2
        (lt_of_le_of_ne hw.1.1.2 (Ne.symm ht))) _
    rw [show Real.exp (-y/c) = (Real.exp (y/c))⁻¹ by rw [← Real.exp_neg]; congr 1; ring,
      inv_div_inv]
    simp only [Real.log_inv,Real.log_exp] at h ⊢
    rw [Real.log_div hs.ne' (Real.exp_ne_zero _),Real.log_exp] at h
    rw [Real.log_div (Real.exp_ne_zero _) hs.ne',Real.log_exp]
    linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem mle_limit [IsProbabilityMeasure P] {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent alternative (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := beta_mle_limit one_pos inter_subset_left alternative_convex
    (betaHeldTruth_mem one_pos) sample est hm
  exact ⟨h.1,h.2.1⟩

def chiBarLaw : Measure ℝ :=
  (1/2:ℝ≥0∞) • Measure.dirac 0 +
    (1/2:ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x^2)

instance : IsProbabilityMeasure chiBarLaw := by
  unfold chiBarLaw
  rw [← gaussian_positive_square]
  exact Measure.isProbabilityMeasure_map_iff (by fun_prop) |>.mpr inferInstance

theorem profile_lr [IsProbabilityMeasure P] {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let p := BetaPrime.faceParam 1 m
  let J := information p
  let H := positiveInformation (BetaPrime.faceParam_mem (m:=m) one_pos)
  have hp := BetaPrime.faceParam_mem (m:=m) one_pos
  have hD : alternative ⊆ betaDomain := inter_subset_left
  have hF : null ⊆ betaDomain := inter_subset_left.trans hD
  have halt : truth p ∈ alternative := betaHeldTruth_mem one_pos
  have hnull : truth p ∈ null := null_truth
  have hlocD := boundedInProbability_of_limit (mle_limit sample est hm).2
  have hlocF := boundedInProbability_of_limit
    (beta_mle_limit one_pos hF null_convex hnull sample f hf).2.1
  have heD := joint_expansions hp sample (hD.trans inter_subset_left)
  have heF := joint_expansions hp sample (hF.trans inter_subset_left)
  have hmeas (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (f.estimate n ω)) P := by
    unfold sampleLogLikelihood
    apply AEMeasurable.sub <;> apply Finset.aemeasurable_fun_sum <;> intro i hi
    · exact aemeasurable_logDensity (sample.law i).aemeasurable (est.measurable_estimate n).aemeasurable
    · exact aemeasurable_logDensity (sample.law i).aemeasurable (f.measurable_estimate n).aemeasurable
  have hl := likelihood_ratio_limit alternative_convex null_convex halt hnull H
    (score_clt hp sample) heD.1 heF.1 est f hm hf hlocD hlocF hmeas
  let w := orthogonalDirection (op J)
  let v := op J w
  have hpos : 0 < ⟪op J w,w⟫_ℝ := orthogonalDirection_pos H
  have hmid : op J⁻¹ v = w := by
    change op J⁻¹ (op J w) = w
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.nonsing_inv_mul J ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef hp).isUnit),
      map_one]
    rfl
  have hvpos : 0 < ⟪v,op J⁻¹ v⟫_ℝ := by rw [hmid]; exact hpos
  have hN := gaussian_standardized_coordinate
    (Matrix.posDef_inv_iff.mpr (information_posDef hp)).posSemidef hvpos
  have hLaw : HasLaw (fun z : V ↦ (max 0 (⟪v,z⟫_ℝ/Real.sqrt ⟪v,op J⁻¹ v⟫_ℝ))^2)
      chiBarLaw (multivariateGaussian 0 J⁻¹) := by
    have h := HasLaw.comp (Y := fun x : ℝ ↦ (max 0 x)^2)
      ⟨(show Measurable (fun x : ℝ ↦ (max 0 x)^2) by fun_prop).aemeasurable,rfl⟩ hN
    rw [← show (gaussianReal 0 1).map (fun x ↦ (max 0 x)^2) = chiBarLaw from gaussian_positive_square]
    exact h
  have hlim := hl.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (show (fun z : V ↦ 2*(criterion (op J) (op J z)
      (argmax (C:=tangent null (truth p)) isClosed_closure (zero_mem_tangent _ _ hnull) H (op J z)) -
      criterion (op J) (op J z)
      (argmax (C:=tangent alternative (truth p)) isClosed_closure (zero_mem_tangent _ _ halt) H (op J z)))) =ᵐ[multivariateGaussian 0 J⁻¹]
      (fun z ↦ (max 0 (⟪v,z⟫_ℝ/Real.sqrt ⟪v,op J⁻¹ v⟫_ℝ))^2) from ae_of_all _ fun z ↦ by
    obtain ⟨ha,ham⟩ := argmax_spec isClosed_closure (zero_mem_tangent _ _ hnull) H (op J z)
    obtain ⟨hb,hbm⟩ := argmax_spec isClosed_closure (zero_mem_tangent _ _ halt) H (op J z)
    let aa := argmax (C:=tangent null (truth p)) isClosed_closure (zero_mem_tangent _ _ hnull) H (op J z)
    let bb := argmax (C:=tangent alternative (truth p)) isClosed_closure (zero_mem_tangent _ _ halt) H (op J z)
    change aa ∈ tangent null (truth p) at ha
    change IsMinOn (criterion (op J) (op J z)) (tangent null (truth p)) aa at ham
    change bb ∈ tangent alternative (truth p) at hb
    change IsMinOn (criterion (op J) (op J z)) (tangent alternative (truth p)) bb at hbm
    have hFtan : tangent null (truth p) = {h : V | h 0 = 0 ∧ h 1 = 0 ∧ h 3 = 0} := null_tangent
    have hDtan : tangent alternative (truth p) = {h : V | h 0 = 0 ∧ h 1 = 0 ∧ 0 ≤ h 3} := alt_tangent
    rw [hFtan] at ha ham
    rw [hDtan] at hb hbm
    have h := slice_lr H (op J z) ha ham hb hbm
    rw [hmid]
    change _ = (max 0 (⟪op J w,z⟫_ℝ/Real.sqrt ⟪op J w,w⟫_ℝ))^2
    rw [H.symmetric w z]
    exact h)
  refine ⟨hlim.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:V) J⁻¹).map
      (fun z ↦ (max 0 (⟪v,z⟫_ℝ/Real.sqrt ⟪v,op J⁻¹ v⟫_ℝ))^2) = chiBarLaw := hLaw.map_eq
  simpa only [Measure.map_id,he] using hlim.tendsto


end
end Asymptotics.BurrHeldWeibullFace
end
