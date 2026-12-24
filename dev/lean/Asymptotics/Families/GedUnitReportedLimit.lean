module
public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.Families.SgedUnitReportedLimit
set_option linter.style.header false
/-! # GED as the symmetric reported SGED slice

## Deviations

The likelihood comparison holds on the full reported fit domain.
The smooth score and information identities require shape above two.
The boundary result at shape one retains its cone limit.
-/
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedRegular
open SgedSubunit (unitReportedInformation unitReportedScore_moments unitReportedSlice unitReported_truth_mem unitReportedCriterion unitReported_tangent held_unit_shape_reported_mle_limit)
open Asymptotics.Chaining (faceInformation)
local notation "W" => SgedRegular.V
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)

def symmetricPoint (p : V) : W := WithLp.toLp 2 ![p 0,p 1,p 2,1]
def symmetricEmbedding (e : Fin k ↪ Fin 3) : Fin k ↪ Fin 4 := e.trans Fin.castSuccEmb
theorem symmetricPoint_mem {p : V} (hp : p∈fullDomain) : symmetricPoint p∈SgedRegular.fullDomain :=
  ⟨hp.1,hp.2,by change (0:ℝ)<1;norm_num⟩

theorem symmetricFactor {v : ℝ} (hv : 1≤v) :
    SgedRegular.sdFactor v (SgedRegular.fraction 1)=Ged.reportFactor v/2 := by
  have hv' : 0<v := zero_lt_one.trans_le hv
  unfold SgedRegular.sdFactor SgedRegular.varianceFactor SgedRegular.fraction
    SgedRegular.secondMoment Ged.reportFactor UnivariateML.Ged.sdFactor
  rw [max_eq_right hv]
  norm_num
  have h : (sqrt (2:ℝ))^2=2 := sq_sqrt (by norm_num)
  field_simp [show sqrt (2:ℝ)≠0 by positivity]
  nlinarith only [h]

theorem symmetricChart {p : V} (hp : p∈fullDomain) :
    SgedRegular.chart (symmetricPoint p) =
      (p 2,p 0,p 1/Ged.reportFactor (p 2),p 1/Ged.reportFactor (p 2)) := by
  have hv : 1≤p 2 := hp.2
  unfold SgedRegular.chart
  change (p 2,p 0-SgedRegular.halfMoment (p 2)*((p 1/SgedRegular.sdFactor (p 2) (SgedRegular.fraction 1))*(1-SgedRegular.fraction 1)-
    (p 1/SgedRegular.sdFactor (p 2) (SgedRegular.fraction 1))*SgedRegular.fraction 1),
    (p 1/SgedRegular.sdFactor (p 2) (SgedRegular.fraction 1))*SgedRegular.fraction 1,
    (p 1/SgedRegular.sdFactor (p 2) (SgedRegular.fraction 1))*(1-SgedRegular.fraction 1))=_
  rw [symmetricFactor hv]
  have h : SgedRegular.fraction 1=1/2 := by norm_num [SgedRegular.fraction]
  rw [h]
  congr 1
  congr 1 <;> field_simp [(Ged.reportFactor_pos (p 2)).ne'] <;> ring

theorem symmetricLogDensity {p : V} (hp : p∈fullDomain) (x : ℝ) :
    SgedRegular.logDensity x (symmetricPoint p)=logDensity x p := by
  rw [SgedRegular.logDensity,symmetricChart hp]
  unfold logDensity Ged.reportedLogDensity Ged.logDensity Ged.chart tuple
  let w := p 1/Ged.reportFactor (p 2)
  have hw : 0<w := div_pos hp.1 (Ged.reportFactor_pos _)
  have hv : 1≤p 2 := hp.2
  have hv' : 0<p 2 := zero_lt_one.trans_le hv
  unfold SgedKernel.logDensity SgedKernel.width SgedKernel.loss
  change -log (w+w)-log (Gamma (1+1/p 2))-
    ((max (p 0-x) 0/w)^(p 2)+(max (x-p 0) 0/w)^(p 2)) =
    -log (2*w*Gamma (1+1/p 2))-(|x-p 0|/w)^(p 2)
  rw [log_mul (by positivity) (Gamma_pos_of_pos (by positivity : 0<1+1/p 2)).ne']
  rcases le_total x (p 0) with hx|hx
  · rw [max_eq_left (sub_nonneg.mpr hx),max_eq_right (sub_nonpos.mpr hx),zero_div,zero_rpow hv'.ne',
      abs_of_nonpos (sub_nonpos.mpr hx),neg_sub]
    ring_nf
  · rw [max_eq_right (sub_nonpos.mpr hx),max_eq_left (sub_nonneg.mpr hx),zero_div,zero_rpow hv'.ne',
      abs_of_nonneg (sub_nonneg.mpr hx)]
    ring_nf

theorem symmetricLaw {p : V} (hp : p∈fullDomain) : SgedRegular.law (symmetricPoint p)=law p := by
  rw [SgedRegular.law_eq]
  change _ = volume.withDensity (fun x ↦ ENNReal.ofReal (exp (logDensity x p)))
  congr 1
  ext x
  exact congrArg (fun t : ℝ ↦ ENNReal.ofReal (exp t)) (symmetricLogDensity hp x)

theorem symmetricFreeTruth (p : V) (e : Fin k ↪ Fin 3) :
    Held.freeTruth (symmetricEmbedding e) (symmetricPoint p)=Held.freeTruth e p := by
  ext i
  change symmetricPoint p ((e i).castSucc)=p (e i)
  generalize e i = j
  fin_cases j <;> rfl

theorem symmetricSlice_chart (p : V) (e : Fin k ↪ Fin 3) (z : F) :
    Held.chart (Held.includeCoordinates (symmetricEmbedding e)) (symmetricPoint p)
      (Held.freeTruth (symmetricEmbedding e) (symmetricPoint p)) z =
      symmetricPoint (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) := by
  rw [symmetricFreeTruth]
  ext j
  unfold Held.chart
  rw [PiLp.add_apply]
  fin_cases j
  · change p 0+(Held.includeCoordinates (symmetricEmbedding e) (z-Held.freeTruth e p)) 0=
      p 0+(Held.includeCoordinates e (z-Held.freeTruth e p)) 0
    congr 1
    simp only [Held.includeCoordinates_apply,symmetricEmbedding,Function.Embedding.trans_apply,Fin.castSuccEmb_apply]
    apply Finset.sum_congr rfl; intro i _; generalize e i = j; fin_cases j <;> simp
  · change p 1+(Held.includeCoordinates (symmetricEmbedding e) (z-Held.freeTruth e p)) 1=
      p 1+(Held.includeCoordinates e (z-Held.freeTruth e p)) 1
    congr 1
    simp only [Held.includeCoordinates_apply,symmetricEmbedding,Function.Embedding.trans_apply,Fin.castSuccEmb_apply]
    apply Finset.sum_congr rfl; intro i _; generalize e i = j; fin_cases j <;> simp
  · change p 2+(Held.includeCoordinates (symmetricEmbedding e) (z-Held.freeTruth e p)) 2=
      p 2+(Held.includeCoordinates e (z-Held.freeTruth e p)) 2
    congr 1
    simp only [Held.includeCoordinates_apply,symmetricEmbedding,Function.Embedding.trans_apply,Fin.castSuccEmb_apply]
    apply Finset.sum_congr rfl; intro i _; generalize e i = j; fin_cases j <;> simp
  · change 1+(Held.includeCoordinates (symmetricEmbedding e) (z-Held.freeTruth e p)) 3=1
    rw [Held.includeCoordinates_held]
    · ring
    · rintro ⟨i,hi⟩
      change (e i).castSucc=3 at hi
      generalize e i=j at hi
      fin_cases j <;> contradiction

theorem symmetricSlice_eq (p : V) (e : Fin k ↪ Fin 3) :
    unitReportedSlice (symmetricPoint p) (symmetricEmbedding e)=
      Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' fullDomain := by
  ext z
  unfold unitReportedSlice
  rw [mem_preimage,symmetricSlice_chart,mem_preimage]
  let u := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z
  change (0<u 1 ∧ 1≤u 2 ∧ (0:ℝ)<1) ↔ (0<u 1 ∧ 1≤u 2)
  simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At symmetry, the three GED scores are the first three SGED scores
in the reported chart. The log likelihood identity holds on a neighborhood. -/
theorem symmetricScore {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (x : ℝ) (i : Fin 3) :
    SgedRegular.scoreCoord x (symmetricPoint p) i.castSucc = scoreCoord x p i := by
  let e : Fin 3 ↪ Fin 4 := Fin.castSuccEmb
  let A := Held.includeCoordinates e
  have hA : HasFDerivAt symmetricPoint A p := by
    have he : symmetricPoint = fun z ↦ A z + EuclideanSpace.single 3 1 := by
      funext z
      ext j
      refine Fin.lastCases ?_ (fun i ↦ ?_) j
      · have hn : (3 : Fin 4) ∉ range e := by
          rintro ⟨a,ha⟩
          change a.castSucc = 3 at ha
          fin_cases a <;> contradiction
        change (1 : ℝ) = (Held.includeCoordinates e z) 3 + (EuclideanSpace.single 3 (1 : ℝ) : W) 3
        rw [Held.includeCoordinates_held _ _ hn]
        simp
      · rw [PiLp.add_apply,show A z i.castSucc = z i from Held.includeCoordinates_free e z i]
        fin_cases i <;> simp [symmetricPoint]
    rw [he]
    exact A.hasFDerivAt.add_const _
  have hq : symmetricPoint p ∈ SgedRegular.smoothDomain := ⟨hp.1,hv,by change (0:ℝ)<1; norm_num⟩
  have h := (SgedRegular.log_deriv x hq).comp p hA
  have he : logDensity x =ᶠ[𝓝 p] SgedRegular.logDensity x ∘ symmetricPoint := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact (symmetricLogDensity (toFull hq) x).symm
  have hd := (h.congr_of_eventuallyEq he).unique (log_deriv x hp)
  have hi := DFunLike.congr_fun hd (EuclideanSpace.single i 1)
  simp only [A,ContinuousLinearMap.comp_apply,Held.includeCoordinates_single,
    innerSL_apply_apply,EuclideanSpace.inner_single_right,conj_trivial,one_mul] at hi
  exact hi

/-- Information for each reported GED fit is the corresponding principal
submatrix at skewness one, in the same order as the free coordinates. -/
theorem symmetricInformation {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (e : Fin k ↪ Fin 3) :
    (SgedRegular.information (symmetricPoint p)).submatrix (symmetricEmbedding e)
      (symmetricEmbedding e) = (information p).submatrix e e := by
  ext i j
  simp only [Matrix.submatrix_apply,SgedRegular.information,information,symmetricEmbedding,
    Function.Embedding.trans_apply,Fin.castSuccEmb_apply,symmetricLaw (toFull hp),symmetricScore hp hv]

omit [IsProbabilityMeasure P] in
/-- Transfer an exact fit without changing the observations or the free coordinates.
This comparison applies both at the boundary and in the smooth interior. -/
theorem symmetricMaximizes {p : V} (e : Fin k ↪ Fin 3) {ν : Measure ℝ}
    (sample : IIDSample P ν) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' fullDomain) m) :
    MaximizesInProbability sample (unitReportedCriterion (symmetricPoint p) (symmetricEmbedding e))
      (unitReportedSlice (symmetricPoint p) (symmetricEmbedding e)) m := by
  rw [symmetricSlice_eq]
  refine (IIDSample.maximizes_shift_iff (s := sample) (t := sample)
    (c := fun _ _ ↦ 0) ?_ m).mpr hm
  intro i w z hz
  unfold unitReportedCriterion
  rw [symmetricSlice_chart,add_zero]
  exact symmetricLogDensity hz _

/-- GED at the shape-one boundary, in the reported free coordinates.
The skew parameter of the symmetric embedding is held at one. -/
theorem held_unit_shape_mle_limit {p : V} (hp : p∈fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 3) (i : Fin k) (hi : e i=2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    let q := symmetricPoint p
    let f := symmetricEmbedding e
    let I := unitReportedInformation q f
    let H := faceInformation (unitReportedScore_moments (symmetricPoint_mem hp) (show q 2=1 from hv) f).posDef
    let b := Face.argmax (C := Face.tangent (unitReportedSlice q f) (Held.freeTruth f q)) isClosed_closure
      (Face.zero_mem_tangent _ _ (unitReported_truth_mem (symmetricPoint_mem hp) f)) H
    TendstoInDistribution (rootNError m.estimate (Held.freeTruth e p)) atTop (fun z : F ↦ b (op I z))
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) := by
  let q := symmetricPoint p
  let f := symmetricEmbedding e
  have hq := symmetricPoint_mem hp
  have hν : q 2=1 := hv
  have hi' : f i=2 := by change (e i).castSucc=2; rw [hi];rfl
  revert hm sample
  rw [← symmetricLaw hp]
  intro s hm
  have h := held_unit_shape_reported_mle_limit hq hν f i hi' s m (symmetricMaximizes e s m hm)
  have ht : Held.freeTruth f q=Held.freeTruth e p := symmetricFreeTruth p e
  refine ⟨ht ▸ h.1,?_⟩
  have hh : rootNError m.estimate (Held.freeTruth f q)=rootNError m.estimate (Held.freeTruth e p) :=
    congrArg (rootNError m.estimate) (symmetricFreeTruth p e)
  have h' := h.2
  dsimp only at h' ⊢
  rwa [hh] at h'

end Asymptotics.GedRegular
end
