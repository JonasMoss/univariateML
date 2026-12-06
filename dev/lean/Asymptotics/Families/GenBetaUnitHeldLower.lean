module

public import Asymptotics.Families.GenBetaUnitQuotientFit
public import Asymptotics.Families.GenBetaConditionalFreeFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaUnitHeldLower
open GenBetaPowerLocal GenBetaPowerLocal.HeldLower GenBetaMoving GenBetaFreeNuisance
open GenBetaConditionalFreeContrast
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem scaled_eq (b : ℝ) (u : U) (n : ℕ) (v : U) :
    scaledNuisance (embed b u) inc n v=embed b (u+(sqrt (n:ℝ))⁻¹•v) := by
  rw [embed_eq,embed_eq]
  unfold scaledNuisance A
  rw [map_add,map_smul]
  abel

noncomputable def heldScore (b : ℝ) (u : U)
    (s : IIDSample P (physicalLaw 0 (embed b u))) :=
  normalizedScore (logSample (embed b u) s) (fun x ↦ S b x u)

noncomputable def info (b : ℝ) (u : U) := GenBetaPowerLocal.HeldLower.information b u

noncomputable def oracle (b : ℝ) (u : U) (s : IIDSample P (physicalLaw 0 (embed b u)))
    (n : ℕ) (w : Ω) := op (info b u)⁻¹ (heldScore b u s n w)

noncomputable def quadratic (b : ℝ) (u : U) (s : IIDSample P (physicalLaw 0 (embed b u)))
    (n : ℕ) (w : Ω) (v : U) :=
  ⟪heldScore b u s n w,v⟫-⟪op (info b u) v,v⟫/2

theorem quadratic_gap {b : ℝ} (hb : 0<b) {u : U} (hu : u∈GenBetaPowerLocal.HeldLower.domain)
    (s : IIDSample P (physicalLaw 0 (embed b u))) :
    ∃ κ>0,∀ n w v,κ*‖v-oracle b u s n w‖^2≤quadratic b u s n w (oracle b u s n w)-quadratic b u s n w v := by
  let I := info b u
  let J := op I
  have hI := (LocalDensity.scoreMoments (GenBetaPowerLocal.HeldLower.regularDensity hb) hu).posDef
  let H := Face.matrixInformation hI
  refine ⟨H.curvature/2,half_pos H.positive,?_⟩
  intro n w v
  let o := oracle b u s n w
  have hB : J o=heldScore b u s n w := by
    change op I (op I⁻¹ (heldScore b u s n w))=_
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I
      ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have hEq : quadratic b u s n w o-quadratic b u s n w v=⟪J (v-o),v-o⟫/2 := by
    unfold quadratic
    rw [← hB]
    simp only [map_sub,inner_sub_left,inner_sub_right]
    have hs : ⟪J v,o⟫=⟪J o,v⟫ := H.symmetric v o
    rw [hs]
    change ⟪J o,o⟫-⟪J o,o⟫/2-(⟪J o,v⟫-⟪J v,v⟫/2)=_
    ring
  rw [hEq]
  have hlow : H.curvature*‖v-o‖^2≤⟪J (v-o),v-o⟫ := H.lower (v-o)
  linarith

/-- The deleted fit remains locally regular when upper shape is free at
one but lower shape is held. This uses the two-dimensional full-rank
chart, not the singular full three-dimensional information. -/
theorem uniform_quadratic {b : ℝ} (hb : 0<b) {u : U} (hu : u∈GenBetaPowerLocal.HeldLower.domain)
    (hunit : u 1=1) (s : IIDSample P (physicalLaw 0 (embed b u))) (M ε : ℝ)
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : U,‖v‖≤M ∧
      ε≤|conditionalContrast (embed b u) inc s n w v-quadratic b u s n w v|}) atTop (𝓝 0) := by
  let p := embed b u
  have hp := embed_mem hb hu
  have ha : p 2≤1 := hunit.le
  let R := GenBetaPowerLocal.HeldLower.regularDensity hb
  let t := logSample p s
  have H1 := uniform_difference hp ha inc s M (ε/2) hM (by positivity)
  have H2 := SupportRegularQuadratic.uniform_quadratic (LocalDensity.localLikelihood R hu) t
    (op (info b u)) (LocalDensity.mean_hessian R hu) M (ε/2) hM (by positivity)
  have H := H1.add H2
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le) ?_
  intro n
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨v,hv,herr⟩
  let D := fixedContrast p inc s n w v
  by_contra hbad
  have hA : |conditionalContrast p inc s n w v-D|<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inl ⟨v,hv,h⟩)
  have hB : |D-quadratic b u s n w v|<ε/2 := by
    apply lt_of_not_ge
    intro h
    apply hbad
    right
    refine ⟨v,hv,?_⟩
    have he : D=sampleLogLikelihood t (GenBetaPowerLocal.HeldLower.L b) n w (u+(sqrt (n:ℝ))⁻¹•v)-
        sampleLogLikelihood t (GenBetaPowerLocal.HeldLower.L b) n w u := by
      unfold D fixedContrast kernel sampleLogLikelihood GenBetaPowerLocal.HeldLower.L
      rw [scaled_eq,Finset.sum_sub_distrib]
      dsimp only [t]
      simp_rw [logSample_obs]
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ logDensity (log (s.obs i w)) (embed b (u+(sqrt (n:ℝ))⁻¹•v))),
        Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ logDensity (log (s.obs i w)) p)]
    rw [he] at h
    change ε/2≤|sampleLogLikelihood t (GenBetaPowerLocal.HeldLower.L b) n w (u+(sqrt (n:ℝ))⁻¹•v)-
      sampleLogLikelihood t (GenBetaPowerLocal.HeldLower.L b) n w u-
        ⟪heldScore b u s n w,v⟫+⟪op (info b u) v,v⟫/2|
    unfold quadratic at h
    convert h using 2 <;> ring
  have HH := abs_add_le (conditionalContrast p inc s n w v-D) (D-quadratic b u s n w v)
  rw [sub_add_sub_cancel] at HH
  linarith

theorem exists_fit {b : ℝ} (hb : 0<b) {u : U} (hu : u∈GenBetaPowerLocal.HeldLower.domain)
    (hunit : u 1=1) (s : IIDSample P (physicalLaw 0 (embed b u))) :
    ∃ m : ℕ→Ω→U, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (multivariateGaussian 0 (info b u)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (conditionalContrast (embed b u) inc s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | scaledNuisance (embed b u) inc n (m n w)∉positiveDomain}) atTop (𝓝 0) := by

  let p := embed b u
  let e := inc
  have hp := embed_mem hb hu
  let t := logSample p s
  have horacle : TendstoInDistribution (oracle b u s) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (info b u)⁻¹) :=
    (LocalDensity.scoreMoments (GenBetaPowerLocal.HeldLower.regularDensity hb) hu).inverse_information_clt t
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (GenBetaConditionalFreeFit.clipped_continuous hp e n)
  let m n w := select n (GenBetaConditionalFreeFit.data p s n w,oracle b u s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((GenBetaConditionalFreeFit.data_measurable p s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap hb hu s
  let L := conditionalContrast p e s
  let C n w := GenBetaConditionalFreeFit.clipped p e n (GenBetaConditionalFreeFit.data p s n w)
  have heq (M : ℝ) (hM : 0<M) :
      ∀ᶠ n : ℕ in atTop,∀ w v,‖v‖≤M → C n w v=L n w v := by
    filter_upwards [GenBetaConditionalFreeFit.clip_eq_uniform hp e M] with n hn
    intro w v hv
    unfold C L GenBetaConditionalFreeFit.clipped conditionalContrast kernel GenBetaConditionalFreeFit.data
    rw [hn v hv]
  have hEq (M : ℝ) (hM : 0<M) :
      Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ C n w v≠L n w v}) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [heq M hM] with n hn
    have H : {w | ∃ v,‖v‖≤M ∧ C n w v≠L n w v}=∅ := by
      ext w
      simp only [mem_empty_iff_false,iff_false]
      rintro ⟨v,hv,h⟩
      exact h (hn w v hv)
    rw [H,measure_empty]
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ δ≤|C n w v-quadratic b u s n w v|}) atTop (𝓝 0) := by
    apply (uniform_quadratic hb hu hunit s M δ hM hδ).congr'
    filter_upwards [heq M hM] with n hn
    congr 1
    ext w
    constructor
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv]⟩
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv] at h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic b u s)
    (o:=oracle b u s) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp hEq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (GenBetaConditionalFreeFit.data p s n w) (oracle b u s n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim η hη
  filter_upwards [hT,scaled_near hp e R 1 one_pos] with n hn hN
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  by_contra h
  exact hw (hN (m n w) (le_of_not_gt h)).1



theorem physical_fit {b : ℝ} (hb : 0<b) {u : U} (hu : u∈GenBetaPowerLocal.HeldLower.domain)
    (hunit : u 1=1) (s : IIDSample P (physicalLaw 0 (embed b u))) :
    ∃ m : ℕ→Ω→U, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (multivariateGaussian 0 (info b u)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(scaledNuisance (embed b u) inc n (m n w)∈positiveDomain ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsLocalMax (fun v : U ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance (embed b u) inc n v) (s.obs i w))) (m n w))})
        atTop (𝓝 0) := by

  let p := embed b u
  let e := inc
  have hp := embed_mem hb hu
  obtain ⟨m,hm,hlim,hmax,hpos⟩ := exists_fit hb hu hunit s
  refine ⟨m,hm,hlim,?_⟩
  have H := hmax.add hpos
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [sample_good hp s hn] with w hw
  intro hbad
  by_contra hh
  have hM : IsLocalMax (conditionalContrast p e s n w) (m n w) := not_not.mp (fun h ↦ hh (Or.inl h))
  have hD : scaledNuisance p e n (m n w)∈positiveDomain := not_not.mp (fun h ↦ hh (Or.inr h))
  obtain ⟨j,hj,hbounds,hstrict⟩ := hw
  let f (v : U) := ∑ i ∈ Finset.univ.erase j,
    log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))
  have he (v : U) : f v-(∑ i ∈ Finset.univ.erase j,
    log (density (Threshold.sampleMin s n w) p (s.obs i w)))=conditionalContrast p e s n w v :=
    GenBetaConditionalFreeFit.physical_contrast e s w j hj hstrict v
  have hL : IsLocalMax f (m n w) := by
    filter_upwards [hM] with v hv
    rw [← he,← he] at hv
    exact (sub_le_sub_iff_right _).mp hv
  exact hbad ⟨hD,j,hj,hstrict,hL⟩


end Asymptotics.GenBetaUnitHeldLower
