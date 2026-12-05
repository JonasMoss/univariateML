module

public import Asymptotics.Families.StdT2Face
public import Asymptotics.Families.StudentHeavyReported
public import Asymptotics.Families.FaceHessianCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.StdAllFreeT2Support

noncomputable section
open StudentCommon Asymptotics.Face Asymptotics.FaceHessianCommon
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def fitDomain : Set V := {q | 0≤q 2 ∧ q 2≤1/2}

theorem fit_subset : fitDomain ⊆ domain := fun _ h ↦ ⟨h.1,h.2.trans (by norm_num)⟩

theorem fit_convex : Convex ℝ fitDomain :=
  ((convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap)).inter
    ((convex_Iic (1/2:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap))

theorem fit_truth {p : V} (hp : p 2=1/2) : p∈fitDomain := by
  change 0≤p 2 ∧ p 2≤1/2
  rw [hp]; norm_num

theorem heavy_truth {p : V} (hp : p 2=1/2) : p∈heavyDomain := by
  change 0<p 2 ∧ p 2<1
  rw [hp]; norm_num

theorem local_lower {p : V} (hp : p 2=1/2) (h : V) :
    ∀ᶠ n in atTop, 0≤Face.localMap p n h 2 := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]; rfl
  have hl : Tendsto (fun n : ℕ ↦ p 2+(Face.scale n)⁻¹*h 2) atTop (𝓝 (p 2)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h 2))
  have hpos : 0<p 2 := by rw [hp]; norm_num
  exact (hl.eventually (Ioi_mem_nhds hpos)).mono fun _ hn ↦ hn.le

theorem fit_tangent {p : V} (hp : p 2=1/2) :
    tangent fitDomain p = {h | h 2≤0} := by
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : Face.localMap p n h ∈ fitDomain := hn
    have hshape : Face.localMap p n h 2≤1/2 := hq.2
    change p 2+(Face.scale n)⁻¹*h 2≤1/2 at hshape
    rw [hp] at hshape
    exact nonpos_of_mul_nonpos_right (by linarith) (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (local_lower hp h).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,show Face.localMap p n h ∈ fitDomain from ⟨hn,?_⟩⟩
    change p 2+(Face.scale n)⁻¹*h 2≤1/2
    rw [hp]
    linarith [mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (domain:=fitDomain) (K:=fitDomain) (truth:=p)
    (C:=meanGap s logDensity p) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,hE⟩ := StudentHeavy.excludes_outside_ball (heavy_truth hp) s hε
    exact ⟨δ,hδ,G,hG,fun n w hw q hq ↦ hE n w hw q ⟨fit_subset hq.1,fun h ↦ (not_lt_of_ge (show ε ≤ dist q p from hq.2)) (Metric.mem_ball.mp h)⟩⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 (fit_truth hp)) (by positivity))⟩

omit [IsProbabilityMeasure P] in
theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → V)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s logDensity n ω (f ω)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    Face.StudentT.logDensity_measurable.comp_aemeasurable ((s.law i).aemeasurable.prodMk hf)

/-- The t2 face is full support: in location, ordinary log scale and
inverse df it is a smooth half-space experiment, not a moving edge. -/
theorem mle_limit {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    let S := StudentHeavy.scoreMoments (heavy_truth hp)
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹) := by
  obtain ⟨H⟩ := StudentHeavy.localLikelihood (heavy_truth hp)
  have S := StudentHeavy.scoreMoments (heavy_truth hp)
  let I := matrixInformation S.posDef
  have h := joint_expansions H (StudentHeavy.mean_hessian (heavy_truth hp)) I s (D:=fitDomain)
  have hc := consistent hp s m hm
  have hl := Face.local_mle_limit (sample:=s) (ℓ:=logDensity) (p:=p) fit_convex (fit_truth hp) I
    (FaceHessianCommon.score_clt S s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))
  exact ⟨hc,hl.1⟩

/-- Regular reported chart at the divergent standard deviation:
the reciprocal variance extends smoothly as zero at inverse df 1/2. -/
def invVariance (q : V) : ℝ := Real.exp (-2*q 1)*(1-2*q 2)

theorem invVariance_eq_report {q : V} (hq : q∈regularDomain) :
    invVariance q=((stdReport q) 1)^(-2:ℤ) := by
  have hpos : 0<1-2*q 2 := by linarith [hq.2]
  unfold invVariance
  change Real.exp (-2*q 1)*(1-2*q 2) = (Real.exp (q 1)/Real.sqrt (1-2*q 2))^(-2:ℤ)
  rw [_root_.zpow_neg,zpow_ofNat,div_pow,Real.sq_sqrt hpos.le,← Real.exp_nat_mul]
  rw [show -2*q 1=-(2*q 1) by ring,Real.exp_neg]
  field_simp [(Real.exp_pos _).ne']
  congr 1
  push_cast
  ring

theorem invVariance_t2 {p : V} (hp : p 2=1/2) : invVariance p=0 := by
  simp [invVariance,hp]

theorem invVariance_derivative {p : V} (hp : p 2=1/2) :
    HasFDerivAt invVariance ((-2*Real.exp (-2*p 1)) • (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2)) p := by
  let d (i : Fin 3) := PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  have h1 : HasFDerivAt (fun q : V ↦ q 1) (d 1) p := (d 1).hasFDerivAt
  have h2 : HasFDerivAt (fun q : V ↦ q 2) (d 2) p := (d 2).hasFDerivAt
  have h := (h1.const_mul (-2)).exp.mul ((h2.const_mul 2).const_sub 1)
  convert h using 1
  · rfl
  · ext z
    simp [d,hp]
    ring

/-- Root-n inverse reported variance, with the projected (not Gaussian)
one-sided limit. This remains meaningful when a fit lands on the face. -/
theorem invVariance_limit {p : V} (hp : p 2=1/2)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity fitDomain m) :
    let S := StudentHeavy.scoreMoments (heavy_truth hp)
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent fitDomain p) isClosed_closure (zero_mem_tangent _ _ (fit_truth hp)) I
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*invVariance (m.estimate n ω))
      atTop (fun z ↦ -2*Real.exp (-2*p 1)*(b (op (information p) z) 2)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  intro S I b
  have h := Reparam.delta_method (invVariance_derivative hp)
    (show Measurable invVariance by unfold invVariance; fun_prop) (mle_limit hp s m hm).2
  rw [invVariance_t2 hp] at h
  exact h.congr
    (fun n ↦ ae_of_all _ fun ω ↦ by simp [rootNError,smul_eq_mul])
    (ae_of_all _ fun z ↦ by simp [Function.comp_def,smul_eq_mul,b,I,S])


end
end Asymptotics.StdAllFreeT2Support
end
