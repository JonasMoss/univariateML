module
public import Asymptotics.Families.SgedUnitReportedLimit
set_option linter.style.header false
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
  let s : IIDSample P (SgedRegular.law q) := ⟨sample.obs,sample.independent,fun j ↦ (symmetricLaw hp).symm ▸ sample.law j⟩
  have hfit : MaximizesInProbability s (unitReportedCriterion q f) (unitReportedSlice q f) m := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    have he := symmetricSlice_eq p e
    refine ⟨by rw [he]; exact hgood.1,?_⟩
    intro z hz
    have hEq (u : F) (hu : u∈Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' fullDomain) :
        sampleLogLikelihood s (unitReportedCriterion q f) n w u=
          sampleLogLikelihood sample (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)) n w u := by
      apply Finset.sum_congr rfl
      intro j _
      unfold unitReportedCriterion
      rw [symmetricSlice_chart]
      exact symmetricLogDensity hu _
    change sampleLogLikelihood s _ n w z≤sampleLogLikelihood s _ n w (m.estimate n w)
    rw [hEq z (he ▸ hz),hEq _ hgood.1]
    exact hgood.2 (he ▸ hz)
  have h := held_unit_shape_reported_mle_limit hq hν f i hi' s m hfit
  have ht : Held.freeTruth f q=Held.freeTruth e p := symmetricFreeTruth p e
  refine ⟨ht ▸ h.1,?_⟩
  have hh : rootNError m.estimate (Held.freeTruth f q)=rootNError m.estimate (Held.freeTruth e p) :=
    congrArg (rootNError m.estimate) (symmetricFreeTruth p e)
  have h' := h.2
  dsimp only at h' ⊢
  rw [hh] at h'
  exact h' 

end Asymptotics.GedRegular
end
