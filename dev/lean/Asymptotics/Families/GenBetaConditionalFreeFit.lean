module

public import Asymptotics.Families.GenBetaConditionalFreeContrast
public import Asymptotics.Families.SupportWindowSelector
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaConditionalFreeFit

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalFreeContrast
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def oracle (p : V) (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :=
  normalizedScore s (influence p e)

noncomputable def quadratic (p : V) (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p))
    (n : ℕ) (w : Ω) (v : F) :=
  ⟪regularScore p e s n w,v⟫-⟪op (freeInformation p e) v,v⟫/2

theorem quadratic_gap {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ κ>0,∀ n w v,κ*‖v-oracle p e s n w‖^2≤quadratic p e s n w (oracle p e s n w)-quadratic p e s n w v := by
  let I := freeInformation p e
  let J := op I
  have hI := (freeMoments hp e).posDef
  let H := Face.matrixInformation hI
  refine ⟨H.curvature/2,half_pos H.positive,?_⟩
  intro n w v
  let o := oracle p e s n w
  have hB : J o=regularScore p e s n w := by
    have he : o=op I⁻¹ (regularScore p e s n w) := by
      unfold o oracle regularScore influence normalizedScore
      rw [map_smul,map_sum]
    rw [he]
    change op I (op I⁻¹ (regularScore p e s n w))=_
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have hEq : quadratic p e s n w o-quadratic p e s n w v =
      ⟪J (v-o),v-o⟫/2 := by
    unfold quadratic
    rw [← hB]
    simp only [map_sub,inner_sub_left,inner_sub_right]
    rw [H.symmetric v o]
    ring
  rw [hEq]
  linarith [H.lower (v-o)]

theorem uniform_quadratic {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2≤1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) (M ε : ℝ)
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-quadratic p e s n w v|})
      atTop (𝓝 0) := by
  have hL := uniform_difference hp.1 ha e s M (ε/2) hM (by positivity)
  have hR := regular_quadratic_restrict hp e s M (ε/2) hM (by positivity)
  have H := hL.add hR
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨v,hv,hh⟩
  let D := fixedContrast p e s n w v
  by_contra hbad
  have hA : |conditionalContrast p e s n w v-D|<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inl ⟨v,hv,h⟩)
  have hB : |D-quadratic p e s n w v|<ε/2 := by
    apply lt_of_not_ge
    intro h
    apply hbad
    right
    refine ⟨v,hv,?_⟩
    unfold D fixedContrast kernel quadratic at h
    convert h using 2 <;> ring
  have H := abs_add_le (conditionalContrast p e s n w v-D) (D-quadratic p e s n w v)
  rw [sub_add_sub_cancel] at H
  linarith

noncomputable def clip (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (v : F) : V :=
  WithLp.toLp 2 (fun i ↦ max (p i/2) (scaledNuisance p e n v i))

noncomputable def clipped (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (d : Fin n→ℝ) (v : F) :=
  (∑ i, (logDensity (d i) (clip p e n v)-logDensity (d i) p))-
    (logDensity 0 (clip p e n v)-logDensity 0 p)

theorem clip_continuous (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) :
    Continuous (clip p e n) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  exact continuous_const.max ((PiLp.continuous_apply 2 _ i).comp
    (show Continuous (scaledNuisance p e n) by unfold scaledNuisance; fun_prop))

theorem logDensity_continuous_comp {T : Type*} [TopologicalSpace T]
    {z : T→ℝ} {q : T→V} (hz : Continuous z) (hq : Continuous q)
    (hpos : ∀ x,q x∈positiveDomain) :
    Continuous (fun x ↦ logDensity (z x) (q x)) := by
  have ha := (PiLp.continuous_apply 2 _ 0).comp hq
  have hb := (PiLp.continuous_apply 2 _ 1).comp hq
  have hc := (PiLp.continuous_apply 2 _ 2).comp hq
  have hG : ContinuousOn (log ∘ Gamma) (Ioi (0:ℝ)) :=
    fun _ hx ↦ (Beta.analyticAt_logGamma hx).continuousAt.continuousWithinAt
  have hB : Continuous (fun x ↦ UnivariateML.Beta.logBeta (q x 1,q x 2)) := by
    have H := ((hG.comp_continuous hb (fun x ↦ (hpos x).2.1)).add
      (hG.comp_continuous hc (fun x ↦ (hpos x).2.2))).sub
      (hG.comp_continuous (hb.add hc) (fun x ↦ add_pos (hpos x).2.1 (hpos x).2.2))
    convert H using 1
    funext x
    exact BetaPrime.logBeta_eq (hpos x).2.1 (hpos x).2.2
  have hbase : Continuous (fun x ↦ Kumar.base (q x 0) (z x)) := by
    unfold Kumar.base
    exact (continuous_const.sub (continuous_exp.comp (ha.mul (continuous_exp.comp hz)).neg))
  have H := ((((ha.log (fun x ↦ (hpos x).1.ne')).sub hB).sub
    ((ha.mul hb).mul (continuous_exp.comp hz))).add
    ((hc.sub (continuous_const (y:=(1:ℝ)))).mul
      (hbase.log (fun x ↦ Kumar.base_ne_zero (hpos x).1.ne' (z x))))).add hz
  convert H using 1
  rfl

theorem clipped_continuous {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3) (n : ℕ) :
    Continuous (fun x : (Fin n→ℝ)×F ↦ clipped p e n x.1 x.2) := by
  let T := (Fin n→ℝ)×F
  let q (x : T) := clip p e n x.2
  have hq : Continuous q := (clip_continuous p e n).comp continuous_snd
  have hpos : ∀ x,q x∈positiveDomain := by
    intro x
    have hi (i : Fin 3) (h : 0<p i) : 0<q x i :=
      (half_pos h).trans_le (le_max_left _ _)
    exact ⟨hi 0 hp.1,hi 1 hp.2.1,hi 2 hp.2.2⟩
  unfold clipped
  apply Continuous.sub
  · apply continuous_finsetSum
    intro i _
    have hz : Continuous (fun x : T ↦ x.1 i) := (continuous_apply i).comp continuous_fst
    exact (logDensity_continuous_comp hz hq hpos).sub ((continuous_logDensity p).comp hz)
  · exact (logDensity_continuous_comp continuous_const hq hpos).sub continuous_const

noncomputable def data (p : V) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) : Fin n→ℝ :=
  fun i ↦ log (s.obs i w-Threshold.sampleMin s n w)

theorem data_measurable (p : V) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) :
    AEMeasurable (data p s n) P :=
  AEMeasurable.of_eval fun i ↦ ((s.law i).aemeasurable.sub (Threshold.aemeasurable_sampleMin s n)).log

theorem clip_eq_uniform {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3) (M : ℝ) :
    ∀ᶠ n : ℕ in atTop,∀ v : F,‖v‖≤M → clip p e n v=scaledNuisance p e n v := by
  let r := min (p 0/2) (min (p 1/2) (p 2/2))
  have hr : 0<r := lt_min (half_pos hp.1) (lt_min (half_pos hp.2.1) (half_pos hp.2.2))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/r)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro v hv
  ext i
  change max (p i/2) (scaledNuisance p e n v i)=scaledNuisance p e n v i
  apply max_eq_right
  have H := PiLp.norm_apply_le (scaledNuisance p e n v-p) i
  rw [scaled_norm p e hn0] at H
  have HH : ‖v‖/sqrt (n:ℝ)≤r := by
    apply (div_le_iff₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn0))).mpr
    have h := (div_lt_iff₀ hr).mp hn
    linarith
  have hi : r≤p i/2 := by
    fin_cases i
    · exact min_le_left _ _
    · exact (min_le_right _ _).trans (min_le_left _ _)
    · exact (min_le_right _ _).trans (min_le_right _ _)
  change ‖scaledNuisance p e n v i-p i‖≤_ at H
  rw [Real.norm_eq_abs] at H
  linarith [(abs_le.mp (H.trans HH)).1]

/-- Conditional local maximum on the whole free nuisance slice, after
removing the sample minimum. The information is nonsingular because
the true upper exponent is different from one. -/
theorem exists_conditional_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (conditionalContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | scaledNuisance p e n (m n w)∉positiveDomain}) atTop (𝓝 0) := by
  have horacle := influence_clt hp e s
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous hp.1 e n)
  let m n w := select n (data p s n w,oracle p e s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable p s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap hp e s
  let L := conditionalContrast p e s
  let C n w := clipped p e n (data p s n w)
  have heq (M : ℝ) (hM : 0<M) :
      ∀ᶠ n : ℕ in atTop,∀ w v,‖v‖≤M → C n w v=L n w v := by
    filter_upwards [clip_eq_uniform hp.1 e M] with n hn
    intro w v hv
    unfold C L clipped conditionalContrast kernel data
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
      Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ δ≤|C n w v-quadratic p e s n w v|}) atTop (𝓝 0) := by
    apply (uniform_quadratic hp ha.le e s M δ hM hδ).congr'
    filter_upwards [heq M hM] with n hn
    congr 1
    ext w
    constructor
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv]⟩
    · rintro ⟨v,hv,h⟩
      exact ⟨v,hv,by rwa [hn w v hv] at h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic p e s)
    (o:=oracle p e s) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp hEq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data p s n w) (oracle p e s n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim η hη
  filter_upwards [hT,scaled_near hp.1 e R 1 one_pos] with n hn hN
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  by_contra h
  exact hw (hN (m n w) (le_of_not_gt h)).1


/-- The algebraic deleted-sample contrast equals the physical
conditional log-likelihood contrast on the strict residual support. -/
theorem physical_contrast {p : V} (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} (w : Ω) (j : Fin n)
    (hj : s.obs j w=Threshold.sampleMin s n w)
    (hstrict : ∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w)
    (v : F) :
    let m := Threshold.sampleMin s n w
    (∑ i ∈ Finset.univ.erase j,log (density m (scaledNuisance p e n v) (s.obs i w)))-
      (∑ i ∈ Finset.univ.erase j,log (density m p (s.obs i w)))=
      conditionalContrast p e s n w v := by
  let m := Threshold.sampleMin s n w
  let q := scaledNuisance p e n v
  change (∑ i ∈ Finset.univ.erase j,log (density m q (s.obs i w)))-
    (∑ i ∈ Finset.univ.erase j,log (density m p (s.obs i w)))=_
  rw [← Finset.sum_sub_distrib]
  have he (i : Fin n) (hi : i∈Finset.univ.erase j) :
    log (density m q (s.obs i w))-log (density m p (s.obs i w))=
      kernel p q (s.obs i w-m) := by
    rw [density,ite_eq_left (hstrict i (Finset.mem_erase.mp hi).1),Real.log_exp,
      density,ite_eq_left (hstrict i (Finset.mem_erase.mp hi).1),Real.log_exp]
    unfold kernel
    ring
  rw [Finset.sum_congr rfl he]
  have h := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ kernel p q (s.obs i w-m)) (Finset.mem_univ j)
  rw [show s.obs j w=m from hj,sub_self] at h
  unfold conditionalContrast
  dsimp only
  change _ = (∑ i : Fin n,kernel p q (s.obs i w-m))-(logDensity 0 q-logDensity 0 p)
  rw [← h]
  simp [kernel]

/-- Actual conditional local fit, with the extreme removed. This is not
a claim that a global nuisance maximizer exists in nonconcave slices. -/
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (m n w)∈positiveDomain ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax,hpos⟩ := exists_conditional_fit hp ha e s
  refine ⟨m,hm,hlim,?_⟩
  have H := hmax.add hpos
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [sample_good hp.1 s hn] with w hw
  intro hbad
  by_contra hh
  have hM : IsLocalMax (conditionalContrast p e s n w) (m n w) := not_not.mp (fun h ↦ hh (Or.inl h))
  have hD : scaledNuisance p e n (m n w)∈positiveDomain := not_not.mp (fun h ↦ hh (Or.inr h))
  obtain ⟨j,hj,hbounds,hstrict⟩ := hw
  let f (v : F) := ∑ i ∈ Finset.univ.erase j,
    log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))
  have he (v : F) : f v-(∑ i ∈ Finset.univ.erase j,
    log (density (Threshold.sampleMin s n w) p (s.obs i w)))=conditionalContrast p e s n w v :=
    physical_contrast e s w j hj hstrict v
  have hL : IsLocalMax f (m n w) := by
    filter_upwards [hM] with v hv
    rw [← he,← he] at hv
    exact (sub_le_sub_iff_right _).mp hv
  exact hbad ⟨hD,j,hj,hstrict,hL⟩

end Asymptotics.GenBetaConditionalFreeFit
