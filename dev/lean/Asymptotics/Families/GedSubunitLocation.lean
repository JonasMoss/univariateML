module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.L2PathShell

set_option linter.style.header false

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedSubunit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- With width and shape fixed, there is only a location escape, and a
fixed positive-probability interval makes its log likelihood diverge
uniformly to minus infinity. -/
theorem location_confines {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) :
    ∃ M>0, ∃ δ>0, Excludes P (meanGap sample
      (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) p.1)
      (univ \ Icc (-M) M) δ := by
  let := law_isProbabilityMeasure hp
  let K := -log (2*p.2.1*Gamma (1+1/p.2.2))
  let E := ∫ x, logDensity x p ∂law p
  let A := Icc (-1:ℝ) 1
  let Q := (law p).real A
  have hQ : 0<Q := by
    apply ENNReal.toReal_pos
    · intro h
      have he := (Ged.law_null_iff p A).mp h
      rw [Real.volume_Icc] at he
      norm_num [A] at he
    · exact measure_ne_top _ _
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hp.2).eventually_gt_atTop ((K-E+1)/Q))).exists
  let M := 1+p.2.1*R
  have hw := hp.1
  have hM : 0<M := by dsimp [M]; positivity
  let g := fun x : ℝ ↦ K-A.indicator (fun _ ↦ R^p.2.2) x
  have hg : Measurable g := measurable_const.sub (measurable_const.indicator measurableSet_Icc)
  have hgi : Integrable g (law p) :=
    (integrable_const _).sub ((integrable_const _).indicator measurableSet_Icc)
  refine ⟨M,hM,?_⟩
  apply excludes_of_envelope sample (L := fun x t ↦ logDensity x (t,p.2.1,p.2.2)) (truth := p.1)
    (measurable_logDensity p) (integrable_logDensity_truth hp) hg hgi
  · apply ae_of_all
    intro x t ht
    have ht' : M < |t| := by
      have h := ht.2
      by_contra! hh
      exact h (abs_le.mp hh)
    change K-(|x-t|/p.2.1)^p.2.2 ≤ g x
    by_cases hx : x∈A
    · have hx' : |x|≤1 := abs_le.mpr hx
      have hdist := abs_sub_le t x 0
      simp only [sub_zero,abs_sub_comm t x] at hdist
      have hr : R≤|x-t|/p.2.1 := (le_div_iff₀ hp.1).mpr (by dsimp [M] at ht'; nlinarith only [ht',hx',hdist])
      have hpow := rpow_le_rpow hR.le hr hp.2.le
      dsimp [g]
      rw [indicator_of_mem hx]
      linarith
    · dsimp [g]
      rw [indicator_of_notMem hx]
      linarith [rpow_nonneg (div_nonneg (abs_nonneg (x-t)) hp.1.le) p.2.2]
  · unfold g
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator measurableSet_Icc),
      integral_const,integral_indicator measurableSet_Icc,integral_const]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,measure_univ,ENNReal.toReal_one,one_mul]
    have h := (div_lt_iff₀ hQ).mp hRbig
    change K-Q*R^p.2.2<E
    linarith [mul_comm Q (R^p.2.2)]

/-- Global consistency with both scale and shape held, even below
shape one. Compact separation uses the positive-shape law, not the
shape-clamped all-free chart. -/
theorem location_consistent {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 := by
  let := law_isProbabilityMeasure hp
  obtain ⟨M,hM,δ,hδ,hconf⟩ := location_confines hp sample
  let K := Icc (-M) M
  let L := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  have htruth : Integrable (fun x ↦ L x p.1) (law p) := integrable_logDensity_truth hp
  have hmeas (t : ℝ) : Measurable (fun x ↦ L x t) := measurable_logDensity _
  have hInt (t : ℝ) : Integrable (fun x ↦ L x t) (law p) :=
    integrable_logDensity hp (show (t,p.2.1,p.2.2)∈domain from hp)
  have hcont (x : ℝ) : Continuous (L x) := by
    unfold L
    change Continuous (fun t ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2)
    exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub continuous_id).abs.div_const _))
  have hupper (x t : ℝ) : L x t≤ -log (2*p.2.1*Gamma (1+1/p.2.2)) := by
    change _ - (|x-t|/p.2.1)^p.2.2 ≤ _
    linarith [rpow_nonneg (div_nonneg (abs_nonneg (x-t)) hp.1.le) p.2.2]
  refine consistent_of_positive_excludes (C := meanGap sample L p.1) (domain := univ)
    (K := K) (slack := fun _ _ ↦ 0) m ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K ∩ {t | ε≤dist t p.1}
    have hA : IsCompact A := isCompact_Icc.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    apply compact_excludes_of_continuous sample hA inter_subset_left (by simp [A,hε.not_ge])
      (hmeas _) htruth (fun t _ ↦ hmeas t) (fun t _ ↦ hInt t)
      (fun x ↦ (hcont x).continuousOn) _ 
      (fun t _ hne ↦ integral_logDensity_lt hp (show (t,p.2.1,p.2.2)∈domain from hp)
        (fun he ↦ hne (congrArg Prod.fst he)))
    intro z _
    exact ⟨univ,fun _ ↦ -log (2*p.2.1*Gamma (1+1/p.2.2)),isOpen_univ,mem_univ _,
      integrable_const _,ae_of_all _ fun x t _ ↦ hupper x t⟩
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    have h := hfit.2 (mem_univ p.1)
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left h (by positivity : 0≤(n:ℝ)⁻¹)

end Asymptotics.GedSubunit
end
