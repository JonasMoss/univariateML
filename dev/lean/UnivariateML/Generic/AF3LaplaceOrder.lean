module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Analysis.Convex.Continuous
public import Mathlib.Topology.Order.Monotone
public import Mathlib.MeasureTheory.Integral.Bochner.Set
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

/-! A single crossing of a signed Laplace kernel and its implication
for the maximum of a differentiable scalar profile. -/

@[expose] public section

namespace UnivariateML.AF3LaplaceOrder

open Real Set Filter MeasureTheory
open scoped Topology

/-- A positive-to-negative crossing in the kernel forces the Laplace
transform to be positive at every higher rate once it is nonnegative. -/
theorem positive_after {k : ℝ → ℝ} {a l u q q' : ℝ}
    (hl : 0 ≤ l) (hlu : l < u) (hua : u ≤ a) (hqq : q < q')
    (hpos : ∀ x ∈ Ioc (0 : ℝ) a, 0 ≤ k x)
    (hneg : ∀ x ∈ Ioi a, k x ≤ 0)
    (hstrict : ∀ x ∈ Ioo l u, 0 < k x)
    (hI : IntegrableOn (fun x ↦ exp (-q*x)*k x) (Ioi 0))
    (hI' : IntegrableOn (fun x ↦ exp (-q'*x)*k x) (Ioi 0))
    (hn : 0 ≤ ∫ x in Ioi (0 : ℝ), exp (-q*x)*k x) :
    0 < ∫ x in Ioi (0 : ℝ), exp (-q'*x)*k x := by
  let c := exp (-(q'-q)*a)
  let g (x : ℝ) := exp (-q'*x)*k x-c*(exp (-q*x)*k x)
  have hq : 0 < q'-q := sub_pos.mpr hqq
  have he (x : ℝ) : g x = (exp (-(q'-q)*x)-c)*(exp (-q*x)*k x) := by
    unfold g
    have h := show exp (-(q'-q)*x)*exp (-q*x) = exp (-q'*x) by
      rw [← exp_add]
      congr 1
      ring
    rw [sub_mul,← mul_assoc (exp (-(q'-q)*x)) (exp (-q*x)),h]
  have hgi : IntegrableOn g (Ioi 0) := hI'.sub (hI.const_mul c)
  have hgn : 0 ≤ᵐ[volume.restrict (Ioi (0 : ℝ))] g := by
    apply (ae_restrict_iff' measurableSet_Ioi).mpr
    apply Eventually.of_forall
    intro x hx
    rw [he]
    rcases le_or_gt x a with h | h
    · apply mul_nonneg _ (mul_nonneg (exp_pos _).le (hpos x ⟨hx,h⟩))
      apply sub_nonneg.mpr (exp_le_exp.mpr _)
      nlinarith only [mul_le_mul_of_nonneg_left h hq.le]
    · apply mul_nonneg_of_nonpos_of_nonpos _ (mul_nonpos_of_nonneg_of_nonpos (exp_pos _).le (hneg x h))
      apply sub_nonpos.mpr (exp_le_exp.mpr _)
      nlinarith only [mul_le_mul_of_nonneg_left h.le hq.le]
  have hgs : Ioo l u ⊆ Function.support g := by
    intro x hx
    have hxa : x < a := hx.2.trans_le hua
    rw [Function.mem_support, he]
    apply ne_of_gt (mul_pos _ (mul_pos (exp_pos _) (hstrict x hx)))
    apply sub_pos.mpr (exp_lt_exp.mpr _)
    nlinarith only [mul_lt_mul_of_pos_left hxa hq]
  have hgm : 0 < volume.restrict (Ioi (0 : ℝ)) (Function.support g) := by
    apply lt_of_lt_of_le _ (measure_mono hgs)
    rw [Measure.restrict_apply measurableSet_Ioo,
      inter_eq_left.mpr (show Ioo l u ⊆ Ioi (0 : ℝ) from fun x hx ↦ hl.trans_lt hx.1),
      Real.volume_Ioo]
    exact ENNReal.ofReal_pos.mpr (sub_pos.mpr hlu)
  have hP := (integral_pos_iff_support_of_nonneg_ae hgn hgi).mpr hgm
  change 0 < ∫ x in Ioi (0 : ℝ), g x at hP
  unfold g at hP
  rw [integral_sub hI' (hI.const_mul c),integral_const_mul] at hP
  exact (sub_pos.mp hP).trans_le' (mul_nonneg (exp_pos (-(q'-q)*a)).le hn)

/-- A concave kernel starting at zero and positive somewhere has
the same one-direction sign change in its Laplace transform. -/
theorem positive_after_concave {k : ℝ → ℝ} (hk : ConcaveOn ℝ (Ici (0 : ℝ)) k)
    (hk₀ : k 0 = 0) (hstrict : ∃ r > 0, 0 < k r)
    {q q' : ℝ} (hqq : q < q')
    (hI : IntegrableOn (fun x ↦ exp (-q*x)*k x) (Ioi 0))
    (hI' : IntegrableOn (fun x ↦ exp (-q'*x)*k x) (Ioi 0))
    (hn : 0 ≤ ∫ x in Ioi (0 : ℝ), exp (-q*x)*k x) :
    0 < ∫ x in Ioi (0 : ℝ), exp (-q'*x)*k x := by
  obtain ⟨r,hr,hkr⟩ := hstrict
  let P := {x : ℝ | 0 < x ∧ 0 ≤ k x}
  have hrP : r ∈ P := ⟨hr,hkr.le⟩
  have hleft {x y : ℝ} (hx : 0 < x) (hxy : x ≤ y) : (x/y)*k y ≤ k x := by
    have hy := hx.trans_le hxy
    have h := hk.2 (show (0:ℝ) ∈ Ici 0 from le_rfl) (show y ∈ Ici 0 from hy.le)
      (sub_nonneg.mpr ((div_le_one hy).mpr hxy)) (div_nonneg hx.le hy.le)
      (show 1-x/y+x/y=1 by ring)
    simpa only [smul_eq_mul,hk₀,mul_zero,zero_add,div_mul_cancel₀ x hy.ne'] using h
  have hstrict (x : ℝ) (hx : x ∈ Ioo (r/4) (r/2)) : 0 < k x := by
    have hx' : 0 < x := by linarith [hx.1]
    have hxr : x ≤ r := by linarith [hx.2]
    exact (mul_pos (div_pos hx' hr) hkr).trans_le (hleft hx' hxr)
  by_cases hP : BddAbove P
  · let a := sSup P
    have hra : r ≤ a := le_csSup hP hrP
    have ha : 0 < a := hr.trans_le hra
    have hka : 0 ≤ k a := by
      obtain ⟨s,hs,hlim⟩ := mem_closure_iff_seq_limit.mp (csSup_mem_closure ⟨r,hrP⟩ hP)
      have hC := hk.continuousOn_interior
      rw [interior_Ici] at hC
      have hca : ContinuousAt k a := (hC a ha).continuousAt (Ioi_mem_nhds ha)
      exact ge_of_tendsto (hca.tendsto.comp hlim) (.of_forall fun n ↦ (hs n).2)
    refine positive_after (show 0 ≤ r/4 by positivity) (show r/4 < r/2 by linarith)
      ((show r/2 ≤ r by linarith).trans hra) hqq ?_ ?_ hstrict hI hI' hn
    · intro x hx
      exact (mul_nonneg (div_nonneg hx.1.le ha.le) hka).trans (hleft hx.1 hx.2)
    · intro x hx
      by_contra! h
      exact (show a < x from hx).not_ge (le_csSup hP ⟨ha.trans hx,h.le⟩)
  · have hnon (x : ℝ) (hx : 0 < x) : 0 ≤ k x := by
      obtain ⟨y,hy,hy'⟩ : ∃ y ∈ P, x < y := by
        by_contra! h
        exact hP ⟨x,h⟩
      exact (mul_nonneg (div_nonneg hx.le (hx.trans hy').le) hy.2).trans (hleft hx hy'.le)
    have hgn : 0 ≤ᵐ[volume.restrict (Ioi (0 : ℝ))] fun x ↦ exp (-q'*x)*k x :=
      (ae_restrict_iff' measurableSet_Ioi).mpr (.of_forall fun x hx ↦
        mul_nonneg (exp_pos _).le (hnon x hx))
    apply (integral_pos_iff_support_of_nonneg_ae hgn hI').mpr
    have hgs : Ioo (r/4) (r/2) ⊆ Function.support (fun x ↦ exp (-q'*x)*k x) := by
      intro x hx
      exact (mul_pos (exp_pos _) (hstrict x hx)).ne'
    apply lt_of_lt_of_le _ (measure_mono hgs)
    rw [Measure.restrict_apply measurableSet_Ioo,
      inter_eq_left.mpr (show Ioo (r/4) (r/2) ⊆ Ioi (0:ℝ) from fun x hx ↦
        (show (0:ℝ) ≤ r/4 by positivity).trans_lt hx.1),Real.volume_Ioo]
    exact ENNReal.ofReal_pos.mpr (by linarith)

/-- If a shape derivative, once nonnegative, is positive at all higher
shapes, every strictly interior shape loses to one of the two endpoints. -/
theorem interior_lt_endpoints {J : ℝ → ℝ} {a L : ℝ}
    (hc : ContinuousOn J (Ici a)) (hlim : Tendsto J atTop (𝓝 L))
    (hprop : ∀ x > a, 0 ≤ deriv J x → ∀ y > x, 0 < deriv J y)
    {x : ℝ} (hx : a < x) :
    J x < max (J a) L := by
  by_cases h : ∃ t ∈ Ioc a x, 0 ≤ deriv J t
  · obtain ⟨t,ht,hdt⟩ := h
    have hm : StrictMonoOn J (Ici x) := by
      apply strictMonoOn_of_deriv_pos (convex_Ici _)
      · exact hc.mono (Ici_subset_Ici.mpr hx.le)
      · rw [interior_Ici]
        exact fun y hy ↦ hprop t ht.1 hdt y (ht.2.trans_lt hy)
    have hgood : J x < J (x+1) := hm le_rfl (le_add_of_nonneg_right zero_le_one) (lt_add_one x)
    have hL : J (x+1) ≤ L :=
      ge_of_tendsto hlim ((eventually_ge_atTop (x+1)).mono fun y hy ↦
        hm.monotoneOn (le_add_of_nonneg_right zero_le_one) ((le_add_of_nonneg_right zero_le_one).trans hy) hy)
    exact (hgood.trans_le hL).trans_le (le_max_right _ _)
  · have hm : StrictAntiOn J (Icc a x) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      · exact hc.mono Icc_subset_Ici_self
      · rw [interior_Icc]
        exact fun t ht ↦ lt_of_not_ge fun hdt ↦ h ⟨t,⟨ht.1,ht.2.le⟩,hdt⟩
    exact (hm ⟨le_rfl,hx.le⟩ ⟨hx.le,le_rfl⟩ hx).trans_le (le_max_left _ _)

end UnivariateML.AF3LaplaceOrder
end
