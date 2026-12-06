module

public import Asymptotics.Families.TrGammaHeldLayerTight
public import Asymptotics.Families.PowerLayerExperiment
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Disc2TrGammaWidth

/-- The exact likelihood increment over the sharp power law at the same
bulk rate, at positive rescaled width. -/
theorem contrast_eq {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    {A w : ℝ} (hA : 0<A) (hw : 0<w) :
    (∑ i, TrGammaHeldLayerTight.criterion (d i) (A,A*w/n)) -
      (∑ i, (log A-A*d i)) =
      (n:ℝ)*GammaPowerLayer.normalizer (A*w/n) -
        ∑ i, exp (-(n:ℝ)*d i/w) := by
  have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  have h (i : Fin n) : -A*d i/(A*w/n)=-(n:ℝ)*d i/w := by
    field_simp [hA.ne',hw.ne',hn']
  simp only [TrGammaHeldLayerTight.criterion,TrGammaHeldLayerRate.logDensity,h]
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

/-- Drift of the width contrast. The coefficient is Euler's constant,
not one (the expected Poisson contact loss has coefficient one). -/
theorem drift_limit {A w : ℝ} (hA : 0<A) (hw : 0<w) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*GammaPowerLayer.normalizer (A*w/n)) atTop
      (𝓝 (A*w*eulerMascheroniConstant)) := by
  have hsmall : Tendsto (fun n : ℕ ↦ A*w/(n:ℝ)) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    constructor
    · exact tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact div_pos (mul_pos hA hw) (by exact_mod_cast hn)
  have h := (GammaPowerLayer.normalizer_ratio.comp hsmall).const_mul (A*w)
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  dsimp only [Function.comp_apply]
  field_simp [hA.ne',hw.ne',hn']

/-- The one-width Poisson shot-noise Laplace functional (every nonnegative
Laplace argument). This is not yet process-level argmax convergence. -/
theorem shot_noise_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a w t : ℝ} (ha : 0<a) (hw : 0<w) (ht : 0≤t)
    (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,t*exp (-((n:ℝ)*s.obs i ω)/w))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator
        (fun z ↦ 1-exp (-(t*exp (-z/w)))) z)))) := by
  apply PowerLayerExperiment.laplace_functional ha s (fun z ↦ t*exp (-z/w))
  · fun_prop
  · intro z; positivity
  · rw [integrable_indicator_iff measurableSet_Ici]
    have h : IntegrableOn (fun z : ℝ ↦ exp (-z/w)) (Ici 0) := by
      rw [integrableOn_Ici_iff_integrableOn_Ioi]
      convert integrableOn_exp_mul_Ioi (a := -w⁻¹) (neg_lt_zero.mpr (inv_pos.mpr hw)) 0 using 1
      ext x
      congr 1
      ring
    exact h.const_mul t

/-- Joint Laplace transform limit for any finite collection of positive
widths and nonnegative transform arguments. No independence of the
width-specific contact sums is asserted. -/
theorem joint_shot_noise_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    {J : Type*} [Fintype J] (w t : J→ℝ) (hw : ∀ j,0<w j) (ht : ∀ j,0≤t j)
    (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,∑ j,t j*exp (-((n:ℝ)*s.obs i ω)/w j))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator
        (fun z ↦ 1-exp (-(∑ j,t j*exp (-z/w j)))) z)))) := by
  apply PowerLayerExperiment.laplace_functional ha s (fun z ↦ ∑ j,t j*exp (-z/w j))
  · fun_prop
  · intro z
    exact Finset.sum_nonneg (fun j _ ↦ mul_nonneg (ht j) (exp_pos _).le)
  · rw [integrable_indicator_iff measurableSet_Ici]
    apply integrable_finsetSum
    intro j _
    have h : IntegrableOn (fun z : ℝ ↦ exp (-z/w j)) (Ici 0) := by
      rw [integrableOn_Ici_iff_integrableOn_Ioi]
      convert integrableOn_exp_mul_Ioi (a := -(w j)⁻¹) (neg_lt_zero.mpr (inv_pos.mpr (hw j))) 0 using 1
      ext x
      congr 1
      ring
    exact h.const_mul (t j)

#print axioms joint_shot_noise_laplace
#print axioms contrast_eq
#print axioms drift_limit
#print axioms shot_noise_laplace

end Asymptotics.Disc2TrGammaWidth
end
