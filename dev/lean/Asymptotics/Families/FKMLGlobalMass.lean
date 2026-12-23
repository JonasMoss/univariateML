module

public import Asymptotics.Families.FKMLGlobalBase
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global normalization and identification of FKML densities

The contact convention alters at most two density values. On the open
quantile image the Jacobian cancels the density. Quantile derivatives
at the two ends distinguish the fractional truth from any candidate
shape in the fitted square, including zero and negative values.

## Deviations
Identification uses the upper shape bound. Normalization and the CDF
formula need only the global parameter domain.
-/

public section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {q : Chart} {u t r : ℝ}

private theorem off_image (q : Chart) :
    ∀ᵐ x ∂volume, x ∉ physical q '' Ioo 0 1 → density x q = 0 := by
  have h (x : ℝ) : ∀ᵐ y ∂volume, y ≠ x := by simp [ae_iff]
  filter_upwards [h (q.1.1 - q.1.2), h (q.1.1 + q.1.2)] with x hx hy hn
  change ¬ ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x at hn
  rw [density, dite_eq_right hn]
  simp [contact, hx, hy]

private theorem image_mass (hq : q ∈ domain) {s : Set ℝ} (hs : MeasurableSet s)
    (hs' : s ⊆ Ioo 0 1) :
    IntegrableOn (fun x ↦ density x q) (physical q '' s) ∧
    (∫ x in physical q '' s, density x q) = volume.real s := by
  let D := fun v : ℝ ↦ q.1.2 * (v ^ (q.2.1-1)+(1-v) ^ (q.2.2-1))
  have hd : ∀ v ∈ s, HasDerivWithinAt (physical q) (D v) s v :=
    fun _ hv ↦ (physical_deriv q (hs' hv)).hasDerivWithinAt
  have hm := (physical_strictMono hq).monotoneOn.mono hs'
  have he : (fun v ↦ D v • density (physical q v) q) =ᵐ[volume.restrict s]
      fun _ ↦ (1 : ℝ) := by
    filter_upwards [ae_restrict_mem hs] with v hv
    have hp := hs' hv
    have h₁ := hp.1
    have h₂ := sub_pos.mpr hp.2
    have hσ := hq.1
    rw [smul_eq_mul, density_on hq hp]
    exact mul_inv_cancel₀ (show D v ≠ 0 by unfold D; positivity)
  constructor
  · rw [integrableOn_image_iff_integrableOn_deriv_smul_of_monotoneOn hs hd hm,
      integrableOn_congr_fun_ae he]
    exact integrableOn_const ((measure_mono hs').trans_lt measure_Ioo_lt_top).ne
  · rw [integral_image_eq_integral_deriv_smul_of_monotoneOn hs hd hm,
      integral_congr_ae he, setIntegral_const, smul_eq_mul, mul_one]

theorem density_integrable (hq : q ∈ domain) : Integrable (fun x ↦ density x q) volume :=
  (image_mass hq measurableSet_Ioo (Subset.refl _)).1.integrable_of_ae_notMem_eq_zero
    (off_image q)

theorem density_integral (hq : q ∈ domain) : (∫ x, density x q) = 1 := by
  rw [← setIntegral_eq_integral_of_ae_compl_eq_zero (off_image q),
    (image_mass hq measurableSet_Ioo (Subset.refl _)).2, Real.volume_real_Ioo]
  norm_num

theorem density_cdf (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    (∫ x in Iic (physical q u), density x q) = u := by
  have he : physical q '' Ioc 0 u = physical q '' Ioo 0 1 ∩ Iic (physical q u) := by
    ext x
    constructor
    · rintro ⟨v,hv,rfl⟩
      have hv' : v ∈ Ioo (0 : ℝ) 1 := ⟨hv.1,hv.2.trans_lt hu.2⟩
      exact ⟨⟨v,hv',rfl⟩,(physical_strictMono hq).monotoneOn hv' hu hv.2⟩
    · rintro ⟨⟨v,hv,rfl⟩,hx⟩
      exact ⟨v,⟨hv.1,((physical_strictMono hq).le_iff_le hv hu).mp hx⟩,rfl⟩
  rw [← setIntegral_eq_integral_of_ae_compl_eq_zero (ae_restrict_of_ae (off_image q)),
    Measure.restrict_restrict' measurableSet_Iic, ← he, (image_mass hq measurableSet_Ioc
      (show Ioc 0 u ⊆ Ioo 0 1 from fun _ hv ↦ ⟨hv.1,hv.2.trans_lt hu.2⟩)).2,
    Real.volume_real_Ioc, sub_zero, max_eq_left hu.1.le]

private theorem order_shape {a b s w : ℝ} (hs : 0 < s) (ht : t ≤ 1)
    (he : ∀ v ∈ Ioo (0 : ℝ) 1,
      s * (v ^ (a - 1) + (1 - v) ^ (b - 1)) = w * (v ^ (t - 1) + (1 - v) ^ (r - 1))) :
    t ≤ a := by
  by_contra! h
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hw := (tendsto_const_nhds (x := (1:ℝ))).sub hx
  rw [sub_zero] at hw
  have h1 := hx.rpow_const (.inr (sub_pos.mpr (h.trans_le ht)).le)
  have h2 := hx.rpow_const (.inr (sub_pos.mpr h).le)
  have h3 := hw.rpow_const (.inl one_ne_zero) (p := b-1)
  have h4 := hw.rpow_const (.inl one_ne_zero) (p := r-1)
  have h5 := ((tendsto_const_nhds (x := (1:ℝ))).add (h1.mul h3)).const_mul s
  have h6 := (h2.add (h1.mul h4)).const_mul w
  rw [Real.zero_rpow (sub_pos.mpr (h.trans_le ht)).ne',zero_mul,add_zero,mul_one] at h5
  rw [Real.zero_rpow (sub_pos.mpr (h.trans_le ht)).ne',Real.zero_rpow (sub_pos.mpr h).ne',
    zero_mul,add_zero,mul_zero] at h6
  apply hs.ne' (tendsto_nhds_unique h5 (h6.congr' ?_))
  filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0:ℝ) < 1)] with v hv
  have h7 := congrArg (fun x ↦ v^(1-a) * x) (he v hv)
  rw [mul_left_comm _ s, mul_add, ← rpow_add hv.1, show 1-a+(a-1) = 0 by ring,
    rpow_zero, mul_left_comm _ w, mul_add (v^(1-a)), ← rpow_add hv.1,
    show 1-a+(t-1) = t-a by ring] at h7
  exact h7.symm

theorem physical_injective {z : Chart} (hq : q ∈ domain) (hz : z ∈ domain)
    (he : ∀ u ∈ Ioo (0 : ℝ) 1, physical q u = physical z u) : q = z := by
  have hd (u : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) :
      q.1.2 * (u^(q.2.1-1)+(1-u)^(q.2.2-1)) = z.1.2 * (u^(z.2.1-1)+(1-u)^(z.2.2-1)) := by
    have hv : physical q =ᶠ[𝓝 u] physical z := by
      filter_upwards [Ioo_mem_nhds hu.1 hu.2] with v hv using he v hv
    exact ((physical_deriv q hu).congr_of_eventuallyEq hv.symm).unique (physical_deriv z hu)
  have hr' (u : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) :
      q.1.2 * (u^(q.2.2-1)+(1-u)^(q.2.1-1)) = z.1.2 * (u^(z.2.2-1)+(1-u)^(z.2.1-1)) := by
    simpa only [sub_sub_cancel, add_comm ((1-u) ^ (q.2.1-1)), add_comm ((1-u) ^ (z.2.1-1))]
      using hd (1-u) ⟨sub_pos.mpr hu.2, by linarith [hu.1]⟩
  have ha := le_antisymm (order_shape hz.1 hq.2.1.2 (fun v hv ↦ (hd v hv).symm))
    (order_shape hq.1 hz.2.1.2 hd)
  have hb := le_antisymm (order_shape hz.1 hq.2.2.2 (fun v hv ↦ (hr' v hv).symm))
    (order_shape hq.1 hz.2.2.2 hr')
  have hu : (1/2:ℝ) ∈ Ioo 0 1 := by norm_num
  have hs : q.1.2 = z.1.2 := by
    have h := hd _ hu
    rw [ha,hb] at h
    exact mul_right_cancel₀ (by positivity) h
  have h := he _ hu
  rw [physical,physical,ha,hb,hs] at h
  exact Prod.ext (Prod.ext (add_right_cancel h) hs) (Prod.ext ha hb)

theorem quantile_identifiable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : q ∈ domain) (he : ∀ u ∈ Ioo (0 : ℝ) 1, physical q u = physical (trueParam t r) u) :
    q = trueParam t r :=
  physical_injective hq (true_mem ht hr) he

private theorem physical_le_of_ae_eq {z : Chart} (hq : q ∈ domain) (hz : z ∈ domain)
    (he : (fun x ↦ density x q) =ᵐ[volume] fun x ↦ density x z)
    (hu : u ∈ Ioo (0 : ℝ) 1) : physical z u ≤ physical q u := by
  by_contra! h
  have hc := (physical_deriv q hu).continuousAt.tendsto.mono_left
    (nhdsWithin_le_nhds (s := Ioi u))
  obtain ⟨v,hv,hv'⟩ := ((hc.eventually (gt_mem_nhds h)).and
    (eventually_mem_set.mpr (Ioo_mem_nhdsGT hu.2))).exists
  have hm : (∫ x in Iic (physical q v), density x q) ≤
      ∫ x in Iic (physical z u), density x q :=
    setIntegral_mono_set (density_integrable hq).integrableOn
      (Eventually.of_forall (density_nonneg hq))
      (Eventually.of_forall (Iic_subset_Iic.mpr hv.le))
  rw [density_cdf hq ⟨hu.1.trans hv'.1,hv'.2⟩, integral_congr_ae (ae_restrict_of_ae he),
    density_cdf hz hu] at hm
  exact hv'.1.not_ge hm

/-- All four global parameters are identified up to almost-everywhere
equality of Lebesgue densities throughout the fitted shape square. -/
theorem density_identifiable {z : Chart} (hq : q ∈ domain) (hz : z ∈ domain)
    (he : (fun x ↦ density x q) =ᵐ[volume] fun x ↦ density x z) : q = z :=
  physical_injective hq hz fun _ hu ↦ le_antisymm
    (physical_le_of_ae_eq hz hq he.symm hu) (physical_le_of_ae_eq hq hz he hu)

end Asymptotics.FKMLGlobal
