module

public import Asymptotics.Families.BhattClosed
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
public import Asymptotics.Confine.Joint
import Mathlib.Analysis.MeanInequalities

set_option linter.style.header false

/-! # Almost sure exclusion of narrow Bhattacharjee fits at a uniform truth

For positive noise some mass always falls outside the true interval.
For zero noise a narrower trial has strictly smaller square-root affinity
even if its entire interval lies inside the true one. Joint upper
semicontinuity gives a finite cover by integrable envelopes with strict
mean gaps. The strong law and the arithmetic-geometric mean inequality
turn these gaps into a simultaneous likelihood comparison.

## Deviations

The alternative parameters lie in a fixed compact subset of the closed
model and their half-widths are bounded strictly below the true one.
The argument allows both fixed and free centres.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.BhattExclusion
open BhattClosed
open Bhatt (Param fitDensity)
open Threshold (uniformLaw uniformLaw_probability)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Almost sure version of the compact envelope comparison, with an
arbitrary constant as the reference mean. -/
theorem compact_mean_lt {X Θ : Type*} [TopologicalSpace X] [MeasurableSpace X]
    [OpensMeasurableSpace X] [MetricSpace Θ] {ν : Measure X}
    (s : IIDSample P ν) {A : Set Θ} {F : X → Θ → ℝ} {c : ℝ}
    (hA : IsCompact A)
    (hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ A))
    (hi : ∀ z ∈ A, Integrable (fun x ↦ F x z) ν)
    {g : X → ℝ} (hg : Integrable g ν) (hb : ∀ᵐ x ∂ν, ∀ z ∈ A, F x z ≤ g x)
    (hgap : ∀ z ∈ A, (∫ x, F x z ∂ν) < c) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ z ∈ A, empiricalMean s (fun x ↦ F x z) n w < c := by
  classical
  have h (z : A) : ∃ (U : Set Θ) (f : X → ℝ), IsOpen U ∧ z.val ∈ U ∧
      Measurable f ∧ Integrable f ν ∧
      (∀ᵐ x ∂ν, ∀ y ∈ A ∩ U, F x y ≤ f x) ∧ (∫ x, f x ∂ν) < c := by
    apply exists_integrable_measurable_sup_envelope (z := z.val) (domain := A)
      (embed := id) (L := F) (floor := fun x ↦ F x z) (upper := g)
      (measurable_sup_of_joint_usc hA hu) _ (hi z z.prop) hg hb _ (hgap z z.prop)
    · exact (upperSemicontinuousOn_univ_iff.mp (hu.comp (g := fun x ↦ (x,z.val))
        (by fun_prop) (fun _ _ ↦ ⟨mem_univ _, z.prop⟩))).measurable
    · refine ae_of_all _ fun x ε hε ↦ ?_
      have hc : UpperSemicontinuousOn (F x) A :=
        hu.comp (g := fun y ↦ (x,y)) (by fun_prop) (fun _ hy ↦ ⟨mem_univ _,hy⟩)
      have hnear := hc z z.prop (F x z + ε) (by linarith)
      obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
      exact ⟨V,hV,fun θ hθ ↦ (show F x θ < F x z + ε from hsub ⟨hθ.2,hθ.1⟩).le⟩
  choose U f ho hz hm hfi hfb hfg using h
  obtain ⟨J,hJ⟩ := hA.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hlocal (j : A) : ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ z ∈ A ∩ U j,
      empiricalMean s (fun x ↦ F x z) n w < c := by
    have hdom : ∀ᵐ w ∂P, ∀ i, ∀ z ∈ A ∩ U j, F (s.obs i w) z ≤ f j (s.obs i w) := by
      apply ae_all_iff.mpr
      intro i
      have he := hfb j
      rw [← (s.law i).map_eq] at he
      exact ae_of_ae_map (s.law i).aemeasurable he
    filter_upwards [hdom, s.empiricalMean_tendsto_ae (hm j) (hfi j)] with w hw ht
    filter_upwards [ht.eventually_lt_const (hfg j)] with n hn z hZ
    exact lt_of_le_of_lt
      (mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hw i z hZ) (by positivity)) hn
  have hfin := (J.eventually_all (l := ae P) (p := fun j w ↦ ∀ᶠ n in atTop,
    ∀ z ∈ A ∩ U j, empiricalMean s (fun x ↦ F x z) n w < c)).mpr (fun j _ ↦ hlocal j)
  filter_upwards [hfin] with w hw
  filter_upwards [J.eventually_all.mpr hw] with n hn z hz'
  obtain ⟨j,hj⟩ := mem_iUnion.mp (hJ hz')
  obtain ⟨hj',hjU⟩ := mem_iUnion.mp hj
  exact hn j hj' z ⟨hz',hjU⟩

private theorem amgm {n : ℕ} (hn : 0 < n) {f : ℕ → ℝ} (hf : ∀ i, 0 ≤ f i)
    {c : ℝ} (hc : 0 ≤ c)
    (h : (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, √(f i) < √c) :
    (∏ i : Fin n, f i.val) < c ^ n := by
  have hg := Real.geom_mean_le_arith_mean (Finset.range n) (fun _ ↦ 1)
    (fun i ↦ √(f i)) (by simp) (by simp [hn]) (fun _ _ ↦ sqrt_nonneg _)
  simp only [rpow_one, one_mul, Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one] at hg
  rw [div_eq_inv_mul] at hg
  have hp : 0 ≤ ∏ i ∈ Finset.range n, √(f i) := Finset.prod_nonneg (fun _ _ ↦ sqrt_nonneg _)
  have hl := pow_lt_pow_left₀ (hg.trans_lt h) (rpow_nonneg hp _) hn.ne'
  rw [rpow_inv_natCast_pow hp hn.ne'] at hl
  have hs := pow_lt_pow_left₀ hl hp (by norm_num : 2 ≠ 0)
  rw [← Finset.prod_pow, ← pow_mul, mul_comm n, pow_mul, sq_sqrt hc] at hs
  rw [Fin.prod_univ_eq_prod_range]
  simpa only [sq_sqrt (hf _)] using hs

variable {p : Param} {a m : ℝ}

private theorem hard_gap (hp : p ∈ D) (hs : p.2.2 = 0) (hw : p.1 < a) :
    (∫ x in Ioo (m-a) (m+a), √(density x p)) < √(2*a) := by
  have hw' := width_pos hp hs
  let T := Icc (p.2.1-p.1) (p.2.1+p.1)
  have he : (fun x ↦ √(density x p)) = T.indicator (fun _ ↦ √(1/(2*p.1))) := by
    funext x
    rw [density_hard hs]
    have hx : x ∈ T ↔ |x-p.2.1| ≤ p.1 := by
      rw [mem_Icc, abs_le]
      constructor <;> intro h <;> constructor <;> linarith
    by_cases h : x ∈ T
    · rw [indicator_of_mem h, ite_eq_left (hx.mp h)]
    · rw [indicator_of_notMem h, ite_eq_right (mt hx.mpr h), sqrt_zero]
  have hm : MeasurableSet T := measurableSet_Icc
  rw [he]
  apply lt_of_le_of_lt (setIntegral_le_integral
    ((integrableOn_const (s := T) (μ := volume) (C := √(1/(2*p.1)))
      (by rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_top)).integrable_indicator hm)
    (ae_of_all _ fun x ↦ indicator_nonneg (fun _ _ ↦ sqrt_nonneg _) x))
  rw [integral_indicator_const _ hm, smul_eq_mul, Real.volume_real_Icc,
    show p.2.1 + p.1 - (p.2.1 - p.1) = 2*p.1 by ring,
    max_eq_left (by positivity), one_div, sqrt_inv]
  have heq : 2*p.1 * (√(2*p.1))⁻¹ = √(2*p.1) := by
    rw [← div_eq_mul_inv, div_eq_iff (by positivity), ← sq, sq_sqrt (by positivity)]
  rw [heq]
  exact sqrt_lt_sqrt (by positivity) (by linarith)

private theorem soft_mass_lt (hp : p ∈ D) (hs : 0 < p.2.2) (a m : ℝ) :
    (∫ x in Ioo (m-a) (m+a), fitDensity x p) < 1 := by
  have hd : p ∈ Bhatt.fitDomain := ⟨hp.1,hs⟩
  let f := fun x ↦ fitDensity x p
  have hpos (x : ℝ) : 0 < f x := Bhatt.fitDensity_pos hd x
  have he : (∫ x, f x) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun x ↦ (hpos x).le)
      (Bhatt.measurable_fitDensity p).aestronglyMeasurable, Bhatt.density_lintegral hd,
      ENNReal.toReal_one]
  have hi : Integrable f := Integrable.of_integral_ne_zero (by rw [he]; norm_num)
  have ht : 0 < ∫ x in (Ioo (m-a) (m+a))ᶜ, f x := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (hpos x).le) hi.integrableOn).mpr
    rw [show Function.support f = univ from Set.eq_univ_of_forall fun x ↦ (hpos x).ne',
      Measure.restrict_apply_univ]
    apply lt_of_lt_of_le _ (measure_mono
      (show Ioo (m+a) (m+a+1) ⊆ (Ioo (m-a) (m+a))ᶜ from fun x h h' ↦ h.1.not_ge h'.2.le))
    rw [Real.volume_Ioo, ENNReal.ofReal_pos]
    linarith
  rw [setIntegral_compl measurableSet_Ioo hi, he] at ht
  exact sub_pos.mp ht

private theorem soft_gap (ha : 0 < a) (hp : p ∈ D) (hs : 0 < p.2.2) :
    (∫ x in Ioo (m-a) (m+a), √(density x p)) < √(2*a) := by
  let S := Ioo (m-a) (m+a)
  have hd : p ∈ Bhatt.fitDomain := ⟨hp.1,hs⟩
  let f := fun x ↦ fitDensity x p
  have hpos (x : ℝ) : 0 ≤ f x := (Bhatt.fitDensity_pos hd x).le
  have hmeas : Measurable f := Bhatt.measurable_fitDensity p
  have hi : IntegrableOn f S := by
    apply (integrableOn_const (C := UnivariateML.SkewLSGaussian.φ 0 / p.2.2)
      (s := S) (μ := volume) (by rw [Real.volume_Ioo]; exact ENNReal.ofReal_ne_top)).mono'
      hmeas.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (hpos x)]
      exact Bhatt.fitDensity_scale_bound hd x
  have hr : IntegrableOn (fun x ↦ √(f x)) S := by
    apply (integrableOn_const (C := √(UnivariateML.SkewLSGaussian.φ 0 / p.2.2))
      (s := S) (μ := volume) (by rw [Real.volume_Ioo]; exact ENNReal.ofReal_ne_top)).mono'
      hmeas.sqrt.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (sqrt_nonneg _)]
      exact sqrt_le_sqrt (Bhatt.fitDensity_scale_bound hd x)
  have hc : IntegrableOn (fun _ ↦ (1 : ℝ)) S :=
    integrableOn_const (by rw [Real.volume_Ioo]; exact ENNReal.ofReal_ne_top)
  have h := integral_mono (hr.const_mul (2 * √(2*a))) ((hi.const_mul (2*a)).add hc)
    (fun x ↦ show 2 * √(2*a) * √(f x) ≤ 2*a * f x + 1 from by
      have hq := sq_nonneg (√(2*a)*√(f x)-1)
      rw [sub_sq, mul_pow, sq_sqrt (by positivity), sq_sqrt (hpos x)] at hq
      linarith)
  simp only [Pi.add_apply, integral_add (hi.const_mul (2*a)) hc, integral_const_mul,
    setIntegral_const, smul_eq_mul, mul_one] at h
  rw [show volume.real S = 2*a by
    unfold S
    rw [Real.volume_real_Ioo, max_eq_left (by linarith)]
    ring] at h
  simp_rw [density_soft hs]
  apply lt_of_mul_lt_mul_left _ (by positivity : 0 ≤ 2*√(2*a))
  change 2 * √(2*a) * (∫ x in S, √(f x)) < _
  apply h.trans_lt
  have hlt : (∫ x in S, f x) < 1 := soft_mass_lt hp hs a m
  rw [mul_assoc 2 (√(2*a)), ← sq, sq_sqrt (by positivity)]
  linarith only [mul_lt_mul_of_pos_left hlt ha]

theorem gap (ha : 0 < a) (m : ℝ) (hp : p ∈ D) (hw : p.1 < a) :
    (∫ x, √(density x p) ∂uniformLaw (m - a) (m + a)) < √(1/(2*a)) := by
  have h : (∫ x in Ioo (m-a) (m+a), √(density x p)) < √(2*a) := by
    rcases hp.2.1.eq_or_lt with hs | hs
    · exact hard_gap hp hs.symm hw
    · exact soft_gap ha hp hs
  rw [uniformLaw, integral_smul_measure, ENNReal.toReal_inv, ENNReal.toReal_ofReal (by linarith),
    smul_eq_mul, show m+a-(m-a) = 2*a by ring, one_div, sqrt_inv, ← div_eq_inv_mul,
    div_lt_iff₀ (by positivity)]
  have he : (√(2*a))⁻¹ * (2*a) = √(2*a) := by
    rw [← div_eq_inv_mul, div_eq_iff (by positivity), ← sq, sq_sqrt (by positivity)]
  exact h.trans_eq he.symm

theorem compact_exclusion (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a)))
    {A : Set Param} (hA : IsCompact A) (hD : A ⊆ D) (hw : ∀ p ∈ A, p.1 < a) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ p ∈ A,
      (∏ i : Fin n, density (s.obs i.val w) p) < (1/(2*a))^n := by
  rcases A.eq_empty_or_nonempty with rfl | hne
  · simp
  have hab : m-a < m+a := by linarith
  let ν := uniformLaw (m - a) (m + a)
  let : IsProbabilityMeasure ν := uniformLaw_probability hab
  let F (x : ℝ) (p : Param) := √(density x p)
  have hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ A) :=
    continuous_sqrt.comp_upperSemicontinuousOn
      (density_usc.mono (fun _ h ↦ ⟨h.1, hD h.2⟩)) (fun _ _ h ↦ sqrt_le_sqrt h)
  obtain ⟨z,_,hz⟩ := UpperSemicontinuousOn.exists_isMaxOn
    ((nonempty_Icc.mpr hab.le).prod hne) (isCompact_Icc.prod hA)
    (hu.mono (fun _ h ↦ ⟨trivial,h.2⟩))
  have hb : ∀ᵐ x ∂ν, ∀ p ∈ A, F x p ≤ Function.uncurry F z := by
    unfold ν uniformLaw
    apply Measure.ae_smul_measure
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx p hp
    exact hz (show (x,p) ∈ Icc (m-a) (m+a) ×ˢ A from ⟨Ioo_subset_Icc_self hx,hp⟩)
  have hg : Integrable (fun _ ↦ Function.uncurry F z) ν := integrable_const _
  have hi (p : Param) (hp : p ∈ A) : Integrable (fun x ↦ F x p) ν := by
    have hm := (upperSemicontinuousOn_univ_iff.mp (hu.comp (g := fun x ↦ (x,p))
      (by fun_prop) (fun _ _ ↦ ⟨mem_univ _, hp⟩))).measurable
    apply hg.mono' hm.aestronglyMeasurable
    filter_upwards [hb] with x hx
    change ‖√(density x p)‖ ≤ Function.uncurry F z
    rw [Real.norm_of_nonneg (sqrt_nonneg _)]
    exact hx p hp
  have h := compact_mean_lt s hA hu hi hg hb (fun p hp ↦ gap ha m (hD hp) (hw p hp))
  filter_upwards [h] with w h'
  filter_upwards [h',eventually_gt_atTop 0] with n hn hn' p hp
  exact amgm hn' (f := fun i ↦ density (s.obs i w) p)
    (fun i ↦ density_nonneg (hD hp) _) (by positivity) (hn p hp)

theorem exclusion (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a)))
    {K : Set Param} (hK : IsCompact K) (hD : K ⊆ D) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ p ∈ K, p.1 ≤ a * (1 - 1/4096) →
      (∏ i : Fin n, density (s.obs i.val w) p) < (1/(2*a))^n := by
  have hc : IsClosed {p : Param | p.1 ≤ a * (1 - 1/4096)} :=
    isClosed_le continuous_fst continuous_const
  have h := compact_exclusion ha s (hK.inter_right hc) (fun _ hp ↦ hD hp.1)
    (fun p hp ↦ lt_of_le_of_lt hp.2 (show a * (1 - 1/4096) < a by linarith))
  filter_upwards [h] with w hw
  filter_upwards [hw] with n hn p hp hh using hn p ⟨hp,hh⟩

end Asymptotics.BhattExclusion
end
