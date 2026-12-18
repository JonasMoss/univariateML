module

public import Asymptotics.Families.ParetoClanMovingConsistency
public import Asymptotics.Families.ParetoThresholdExterior
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-!
# Compact consistency for superunit Pareto charts

The positive-part formula gives continuity jointly in the observation
and all five parameters, including at the moving threshold. Equality of
densities identifies the threshold by support and the remaining four
coordinates by the law of log excesses. Thus an integrable envelope on a
compact chart suffices for likelihood separation there, even when the
threshold score has infinite variance. For the threshold alone the right
tail supplies a shared envelope on compact sets of thresholds.

## Deviations

The chart must be injective on the compact fitting set. Its lower edge
exponent must exceed one throughout that set. For the threshold alone all
other coordinates are held at truth. The estimator may have vanishing total
log likelihood error.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics

namespace ParetoJointCompact

open ParetoClanMoving

@[expose] def superunit : Set Param :=
  {z | z.2 ∈ GB2.domain ∧ 1 < z.2 0 * z.2 1}

theorem joint_continuous :
    ContinuousOn (fun z : ℝ × Param ↦ D z.1 z.2) (univ ×ˢ superunit) := by
  have h (i : Fin 4) : Continuous (fun z : ℝ × Param ↦ z.2.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp (continuous_snd.comp continuous_snd)
  have H : Continuous (fun z : ℝ × Param ↦ max (z.1 - z.2.1) 0) :=
    (continuous_fst.sub (continuous_fst.comp continuous_snd)).max continuous_const
  have hβ : ContinuousOn (fun z : ℝ × Param ↦ UnivariateML.Beta.logBeta (z.2.2 1, z.2.2 2))
      (univ ×ˢ superunit) :=
    GB2.continuousOn_logBeta.comp (continuous_snd.comp continuous_snd).continuousOn
      (fun _ hz ↦ hz.2.1)
  have hγ := (h 0).continuousOn.log (s := univ ×ˢ superunit) (fun _ hz ↦ hz.2.1.1.ne')
  have hs := (h 3).continuousOn.log (s := univ ×ˢ superunit) (fun _ hz ↦ hz.2.1.2.2.2.ne')
  have ha (z : ℝ × Param) (hz : z ∈ univ ×ˢ superunit) : 1 < z.2.2 1 * z.2.2 0 :=
    mul_comm (z.2.2 0) (z.2.2 1) ▸ hz.2.2
  have hc := Real.continuous_exp.comp_continuousOn
    ((hγ.sub hβ).sub (((h 1).mul (h 0)).continuousOn.mul hs))
  have hm := H.continuousOn.rpow (((h 1).mul (h 0)).sub (continuous_const (y := 1))).continuousOn
    (s := univ ×ˢ superunit) (fun z hz ↦ Or.inr (sub_pos.mpr (ha z hz)))
  have hd : ContinuousOn (fun z : ℝ × Param ↦
      1 + (z.2.2 3) ^ (-z.2.2 0) * (max (z.1 - z.2.1) 0) ^ (z.2.2 0)) (univ ×ˢ superunit) :=
    continuousOn_const.add (((h 3).continuousOn.rpow (s := univ ×ˢ superunit) (h 0).neg.continuousOn
      (fun _ hz ↦ Or.inl hz.2.1.2.2.2.ne')).mul
        (H.continuousOn.rpow (s := univ ×ˢ superunit) (h 0).continuousOn
          (fun _ hz ↦ Or.inr hz.2.1.1)))
  have hd' (z : ℝ × Param) (hz : z ∈ univ ×ˢ superunit) :
      0 < 1 + (z.2.2 3) ^ (-z.2.2 0) * (max (z.1 - z.2.1) 0) ^ (z.2.2 0) := by
    positivity [hz.2.1.2.2.2]
  apply ((hc.mul hm).div
    (hd.rpow ((h 1).add (h 2)).continuousOn (fun z hz ↦ Or.inl (hd' z hz).ne'))
    (fun z hz ↦ (Real.rpow_pos_of_pos (hd' z hz) _).ne')).congr
  exact fun z hz ↦ density_eq hz.2.1.2.2.2 hz.2.1.1 (ha z hz)

theorem identifiable {w v : Param} (hw : w ∈ superunit) (hv : v ∈ superunit)
    (he : (fun x ↦ D x w) =ᵐ[volume] fun x ↦ D x v) : w = v := by
  have hc {w : Param} (hw : w ∈ superunit) : Continuous (fun x ↦ D x w) :=
    joint_continuous.comp_continuous (continuous_id.prodMk continuous_const)
      fun _ ↦ ⟨mem_univ _, hw⟩
  have h := Measure.eq_of_ae_eq he (hc hw) (hc hv)
  have ht : w.1 = v.1 := by
    rcases lt_trichotomy w.1 v.1 with hlt | hlt | hlt
    · have h' := congrFun h v.1
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h').elim
    · exact hlt
    · have h' := congrFun h w.1
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h'.symm).elim
  refine Prod.ext ht (GB2.identifiable hw.1 hv.1 ?_)
  funext y
  have hh := congrFun h (w.1 + exp y)
  rw [D, D, ← ht, density, density, ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),
    ite_eq_left (lt_add_of_pos_right _ (exp_pos _)), add_sub_cancel_left, log_exp] at hh
  exact sub_left_inj.mp (exp_injective hh)

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NormedAddCommGroup E]

theorem compact_exclusion [SecondCountableTopology E]
    (chart : E → Param) {K : Set E}
    (hc : Continuous chart) (hinj : InjOn chart K)
    (hK : IsCompact K) (hD : MapsTo chart K superunit) {p : E} (ht : p ∈ K)
    (hEnv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (chart z) ≤ G x)
    (s : IIDSample P (sliceLaw chart p)) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (chart p)))
      (sliceLog chart)) (K ∩ {z | ε ≤ dist z p}) δ := by
  have hA : IsCompact (K ∩ {z | ε ≤ dist z p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : p ∉ K ∩ {z | ε ≤ dist z p} := by simp [hε]
  have hp := (hD ht).1
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (D x (chart p)))) :=
    law_probability _ hp.1 hp.2.1 hp.2.2.1
  obtain ⟨G, hGm, hGn, hGi, hG⟩ := hEnv
  refine LocalRootExtended.compact_excludes_of_density (μ := volume) (p := p) (K := K)
    (f := fun x z ↦ D x (chart z)) s hA inter_subset_left ht hnot
    ?_ ?_ ?_ ?_ ?_ hGm hGn hGi hG ?_
  · exact fun _ _ ↦ density_measurable _ _ _ _ _
  · exact fun _ _ _ ↦ density_nonneg _ _ _ _ _ _
  · exact fun _ hz ↦ density_integrable _ (hD hz).1.1 (hD hz).1.2.1 (hD hz).1.2.2.1
  · exact fun x ↦ joint_continuous.comp (continuous_const.prodMk hc).continuousOn
      (fun _ hz ↦ ⟨mem_univ _, hD hz⟩)
  · exact ParetoThresholdGlobal.truth_log_integrable hp _
  · exact fun _ hz hne hEq ↦ hne (hinj hz ht (identifiable (hD ht) (hD hz) hEq).symm)

theorem consistent_of_exclusion [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    (chart : E → Param) {K : Set E} {p : E} (ht : p ∈ K)
    (s : IIDSample P (sliceLaw chart p))
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ log (D x (chart p))) (sliceLog chart))
      (K ∩ {z | ε ≤ dist z p}) δ)
    (m : EstimatorSequence Ω E) (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (sliceLog chart)) K m slack) :
    Consistent P m.estimate p := by
  have hmeas : Measurable (fun x ↦ D x (chart p)) := density_measurable _ _ _ _ _
  have hpos : ∀ᵐ x ∂sliceLaw chart p, 0 < D x (chart p) := by
    apply (ae_withDensity_iff hmeas.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have he : ∀ᵐ x ∂sliceLaw chart p, sliceLog chart x p = (log (D x (chart p)) : EReal) := by
    filter_upwards [hpos] with x hx
    exact ite_eq_left hx
  exact LocalRootExtended.consistent_of_exclusion s ht he hsep m slack hs0 hs hm

end ParetoJointCompact

namespace ParetoThresholdGlobal

open ParetoClanMoving

variable {p : GB2.Parameter}

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    Continuous (fun z : ℝ × ℝ ↦ D z.1 (z.2, p)) :=
  ParetoJointCompact.joint_continuous.comp_continuous
    (continuous_fst.prodMk (continuous_snd.prodMk continuous_const)) fun _ ↦ ⟨mem_univ _, hp, ha⟩

theorem threshold_identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t u : ℝ} (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (u, p)) : t = u :=
  (Prod.mk.inj (ParetoJointCompact.identifiable ⟨hp, ha⟩ ⟨hp, ha⟩ he)).1

/-- A fixed integrated tail bound and continuity give a common envelope
for all threshold translates on a compact set. -/
theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x u, u ∈ K → D x (u, p) ≤ G x := by
  obtain ⟨M, hM⟩ := hK.exists_bound_of_continuousOn continuous_id.continuousOn
  let B := 2 * |M| + 1
  have hB : 0 < B := by unfold B; positivity
  obtain ⟨C, hC⟩ := (isCompact_Icc (a := -B) (b := B) |>.prod hK).exists_bound_of_continuousOn
    (joint_continuous hp ha).continuousOn
  let d := -p 2 * p 0 - 1
  have hd : d < -1 := by
    unfold d
    linarith [mul_pos hp.2.2.1 hp.1]
  let A := exp (log (p 0) - UnivariateML.Beta.logBeta (p 1, p 2) + p 2 * p 0 * log (p 3))
  let T (x : ℝ) := A * (1 / 2 : ℝ) ^ d * x ^ d
  have hA : 0 ≤ A := (exp_pos _).le
  have hT : IntegrableOn T (Ioi B) :=
    (integrableOn_Ioi_rpow_of_lt hd hB).const_mul _
  let G := (Icc (-B) B).indicator (fun _ ↦ |C|) + (Ioi B).indicator T
  have hG (x : ℝ) : 0 ≤ G x := by
    apply add_nonneg (indicator_nonneg (fun _ _ ↦ abs_nonneg C) _)
    apply indicator_nonneg _ x
    intro y hy
    have hy' : 0 < y := hB.trans hy
    unfold T
    positivity
  refine ⟨G, ?_, hG, ?_, ?_⟩
  · have hm : Measurable T := by unfold T; fun_prop
    exact (measurable_const.indicator measurableSet_Icc).add (hm.indicator measurableSet_Ioi)
  · exact ((integrableOn_const measure_Icc_lt_top.ne).integrable_indicator
      measurableSet_Icc).add (hT.integrable_indicator measurableSet_Ioi)
  intro x u hu
  have hu' : |u| ≤ |M| := (show |u| ≤ M by simpa using hM u hu).trans (le_abs_self M)
  obtain ⟨hlu, hru⟩ := abs_le.mp hu'
  by_cases hx : u < x
  · by_cases hxB : x ≤ B
    · have hxm : -B ≤ x := by dsimp [B]; linarith [abs_nonneg M]
      have h := hC (x, u) ⟨⟨hxm, hxB⟩, hu⟩
      have hGx : G x = |C| := by
        simp [G, Set.indicator_of_mem (show x ∈ Icc (-B) B from ⟨hxm, hxB⟩),
          Set.indicator_of_notMem (show x ∉ Ioi B from not_lt.mpr hxB)]
      rw [hGx]
      exact (le_abs_self _).trans
        ((show |D x (u, p)| ≤ C by simpa using h).trans (le_abs_self C))
    · have hBx : B < x := lt_of_not_ge hxB
      have hx0 := hB.trans hBx
      have hGx : G x = T x := by
        simp [G, Set.indicator_of_notMem (show x ∉ Icc (-B) B from fun h ↦ hxB h.2),
          Set.indicator_of_mem (show x ∈ Ioi B from hBx)]
      rw [hGx]
      have hhalf : 1 / 2 * x ≤ x - u := by dsimp [B] at hBx; linarith
      calc
        _ ≤ A * (x - u) ^ d := density_tail_bound hx hp.2.1 hp.2.2.1
        _ ≤ A * (1 / 2 * x) ^ d := mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow_of_nonpos (by positivity) hhalf (by linarith)) hA
        _ = T x := by unfold T; rw [Real.mul_rpow (by norm_num) hx0.le, mul_assoc]
  · simp only [D, density, ite_eq_right hx]
    exact hG x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Simultaneous exclusion of a compact annulus, independently of the
choice of maximizer. -/
theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) {t : ℝ} (ht : t ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (sliceLog (fun u ↦ (u, p)))) (K ∩ {u | ε ≤ dist u t}) δ :=
  ParetoJointCompact.compact_exclusion (fun u ↦ (u, p)) (continuous_id.prodMk continuous_const)
    (fun _ _ _ _ h ↦ (Prod.mk.inj h).1) hK (fun _ _ ↦ ⟨hp, ha⟩) ht (compact_envelope hp ha hK)
    s ε hε

/-- Compact near-maximizers are consistent, including at the critical
exponent and throughout the fractional range. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) {t : ℝ} (ht : t ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω ℝ)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog (fun u ↦ (u, p))) K m slack) :
    Consistent P m.estimate t :=
  ParetoJointCompact.consistent_of_exclusion (fun u ↦ (u, p)) ht s
    (compact_exclusion hp ha hK ht s) m slack hs0 hs hm

end ParetoThresholdGlobal
end Asymptotics
end
