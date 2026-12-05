module

public import Asymptotics.Families.GEVGenericWald
public import Asymptotics.Families.FrechetMajorantComparison

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "p₀" => ((0,1,0) : Param)
local notation "v₀" => (!₂[0,1,0] : V)

theorem seam_truth_mem : p₀∈Endpoint.GEV.fitDomain := by norm_num [Endpoint.GEV.fitDomain]

theorem seam_density (x : ℝ) :
    Endpoint.GEV.density (-x) p₀=Real.exp (-x-Real.exp (-x)) := by
  simp [Endpoint.GEV.density]

theorem seam_law_eq : law p₀=Frechet.standardLaw.map (fun x : ℝ ↦ -x) := by
  rw [law,Endpoint.GEV.density_law_map seam_truth_mem,Frechet.standardLaw]
  let e : ℝ ≃ᵐ ℝ := (Homeomorph.neg ℝ).toMeasurableEquiv
  change _=(volume.withDensity (fun x ↦ ENNReal.ofReal (LocScale.baseDensity Gumbel.loss x))).map e
  have hm : Measurable (fun x : ℝ ↦ ENNReal.ofReal (LocScale.baseDensity Gumbel.loss x)) := by
    unfold LocScale.baseDensity Gumbel.loss; fun_prop
  rw [IIDSample.map_withDensity_equiv e hm]
  have hvol : (volume : Measure ℝ).map e=volume := Measure.map_neg_eq_self _
  rw [hvol]
  congr 1
  funext d
  change ENNReal.ofReal (Endpoint.GEV.density d p₀)=ENNReal.ofReal (LocScale.baseDensity Gumbel.loss (-d))
  congr 1
  rw [← neg_neg d,seam_density]
  unfold LocScale.baseDensity Gumbel.loss
  congr 1
  ring

theorem seam_truth_log (x : ℝ) :
    Real.log (Endpoint.GEV.density (-x) p₀)= -x-Real.exp (-x) := by
  rw [seam_density,Real.log_exp]

theorem seam_truth_log_integrable :
    Integrable (fun d ↦ Real.log (Endpoint.GEV.density d p₀)) (law p₀) := by
  rw [seam_law_eq,integrable_map_measure
    (Endpoint.GEV.density_measurable_on_data p₀).log.aestronglyMeasurable measurable_neg.aemeasurable]
  have h := Frechet.AllPowers.id.neg.sub (show Frechet.AllPowers (fun x : ℝ ↦ Real.exp (-x)) by
    simpa using Frechet.AllPowers.expNeg (r:=1) zero_le_one)
  apply h.integrable.congr
  exact ae_of_all _ fun x ↦ (seam_truth_log x).symm

theorem seam_law_singleton (x : ℝ) : law p₀ {x}=0 := by
  rw [law,Endpoint.GEV.density_law_map seam_truth_mem,withDensity_apply _
    (measurableSet_singleton x)]
  simp

theorem seam_law_cdf_continuous : Continuous (cdf (law p₀)) := by
  let := law_probability p₀
  apply continuous_iff_continuousAt.mpr
  intro x
  rw [(cdf (law p₀)).mono.continuousAt_iff_leftLim_eq_rightLim,
    StieltjesFunction.rightLim_eq]
  have h := StieltjesFunction.measure_singleton (cdf (law p₀)) x
  rw [measure_cdf,seam_law_singleton x,eq_comm,ENNReal.ofReal_eq_zero] at h
  exact le_antisymm ((cdf (law p₀)).mono.leftLim_le le_rfl) (by linarith)

theorem seam_quantile_exists (u : ℝ) (hu : 0<u) (hu' : u<1) :
    ∃ x, (law p₀).real (Iic x)=u := by
  let := law_probability p₀
  obtain ⟨a,ha⟩ := ((tendsto_cdf_atBot (law p₀)).eventually (Iio_mem_nhds hu)).exists
  obtain ⟨b,hb⟩ := ((tendsto_cdf_atTop (law p₀)).eventually (Ioi_mem_nhds hu')).exists
  have hab : a≤b := by
    by_contra! hab
    exact (not_lt_of_ge ((monotone_cdf (law p₀)) hab.le)) (ha.trans hb)
  obtain ⟨x,hx,hval⟩ := intermediate_value_Icc hab seam_law_cdf_continuous.continuousOn ⟨ha.le,hb.le⟩
  exact ⟨x,(cdf_eq_real _ _).symm.trans hval⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def seamVectorLog (x : ℝ) (q : V) : EReal :=
  Endpoint.GEV.logDensity (-x) (Frechet.physicalV q)

@[expose] def seamFitDomain : Set V := Frechet.physicalV ⁻¹' Endpoint.GEV.fitDomain

theorem seam_truth_logE (x : ℝ) : seamVectorLog x v₀=((-x-Real.exp (-x)):EReal) := by
  unfold seamVectorLog
  change Endpoint.GEV.logDensity (-x) p₀=_
  rw [Endpoint.GEV.logDensity,seam_density,ite_eq_left (Real.exp_pos _),Real.log_exp]
  rfl

theorem seam_full_domain_excludes (s : IIDSample P Frechet.standardLaw) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ -x-Real.exp (-x)) seamVectorLog)
      (seamFitDomain ∩ {q | ε≤dist q v₀}) δ := by
  let sr₀ := s.mapObservations (show Measurable (fun x : ℝ ↦ -x) from measurable_neg)
  let sr : IIDSample P (law p₀) := ⟨sr₀.obs,sr₀.independent,fun i ↦ by rw [seam_law_eq]; exact sr₀.law i⟩
  let := law_probability p₀
  obtain ⟨K,hK,hdom,δ,hδ,hE⟩ := Endpoint.GEV.universal_confinement
    ((Endpoint.GEV.density_measurable_on_data p₀).log) seam_truth_log_integrable seam_quantile_exists sr
  obtain ⟨η,hη,hS⟩ := generic_compact_separation seam_truth_mem seam_truth_log_integrable sr
    K hK hdom (ε/3) (by positivity)
  have hB : ∃ γ>0, Excludes P (extendedMeanGap sr (fun d ↦ Real.log (Endpoint.GEV.density d p₀))
      Endpoint.GEV.logDensity) (Endpoint.GEV.fitDomain∩{q | ε/3≤dist q p₀}) γ := by
    refine ⟨min δ η,lt_min hδ hη,(hE.union hS).mono ?_ le_rfl⟩
    intro q hq
    by_cases hk : q∈K
    · exact Or.inr ⟨hk,hq.2⟩
    · exact Or.inl ⟨hq.1,hk⟩
  obtain ⟨γ,hγ,G,hG,h⟩ := hB
  refine ⟨γ,hγ,G,hG,?_⟩
  intro n w hw q hq
  have hq' : ε/3≤dist (Frechet.physicalV q) p₀ := by
    have he := Frechet.physicalV_dist_bound q v₀
    have hd : ε≤dist q v₀ := hq.2
    change dist q v₀≤3*dist (Frechet.physicalV q) p₀ at he
    linarith
  have hh := h n w hw (Frechet.physicalV q) ⟨hq.1,hq'⟩
  have hobs (i : ℕ) : sr.obs i w= -s.obs i w := rfl
  unfold extendedMeanGap at hh ⊢
  have hmean : empiricalMean sr (fun d ↦ Real.log (Endpoint.GEV.density d p₀)) n w =
      empiricalMean s (fun x ↦ -x-Real.exp (-x)) n w := by
    unfold empiricalMean
    congr 1
    apply Finset.sum_congr rfl
    intro i hi
    rw [hobs]; exact seam_truth_log (s.obs i w)
  have hsum : (∑ i∈Finset.range n,Endpoint.GEV.logDensity (sr.obs i w) (Frechet.physicalV q)) =
      ∑ i∈Finset.range n,seamVectorLog (s.obs i w) q := by
    apply Finset.sum_congr rfl
    intro i hi
    rw [hobs,seamVectorLog]
  rw [hmean,hsum] at hh
  exact hh

end Asymptotics.GEVRegular
end
