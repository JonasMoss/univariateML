module

public import Asymptotics.Families.FKMLFractionalMass
public import Asymptotics.Families.FKMLFractionalProbe
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic
set_option linter.style.header false

/-!
# Local quadratic affinity deficit for fractional FKML

CDF differences at trial quantiles bound Hellinger distance from below.
Compactness turns detection of each direction into a uniform bound.

## Deviations
The neighborhood and positive constant are existential.
-/

@[expose] public section
noncomputable section
open MeasureTheory Filter Topology Set Real Asymptotics.AffinityWindow
namespace Asymptotics.FKMLFractional

variable {t r : ℝ} {q : Chart}

private theorem cutoff_bound {f : ℝ → ℝ} (hi : Integrable f unitLaw)
    (hi2 : Integrable (fun x ↦ f x ^ 2) unitLaw) (h2 : ∫ x, f x ^ 2 ∂unitLaw ≤ 1)
    {a b u : ℝ} (ha : 0 ≤ a) (hb : b ≤ 1) (hab : a ≤ b) (hu : u ≤ b - a)
    (hm : ∫ x in Ioo a b, f x ^ 2 ≤ u) :
    (b - a - u)^2 ≤ 8 * (1 - ∫ x, f x ∂unitLaw) := by
  let d := b - a - u
  have hd : 0 ≤ d := sub_nonneg.mpr hu
  have hsu : Ioo a b ⊆ Ioo (0 : ℝ) 1 := Ioo_subset_Ioo ha hb
  have hsq : Integrable (fun x ↦ (f x - 1)^2) unitLaw := by
    simp only [sub_sq, one_pow, mul_one]
    exact (hi2.sub (hi.const_mul 2)).add (integrable_const 1)
  have ht : (∫ x, (f x - 1)^2 ∂unitLaw) ≤ 2 * (1 - ∫ x, f x ∂unitLaw) := by
    simp only [sub_sq, one_pow, mul_one]
    rw [integral_add
      (show Integrable (fun x ↦ f x ^ 2 - 2 * f x) unitLaw from hi2.sub (hi.const_mul 2))
      (integrable_const 1),
      integral_sub hi2 (hi.const_mul 2), integral_const_mul]
    simp
    linarith
  have hi' := hi2.mono_measure (Measure.restrict_mono hsu (le_refl volume))
  have hs' := hsq.mono_measure (Measure.restrict_mono hsu (le_refl volume))
  have hle : (∫ x in Ioo a b, d * (1 - f x ^ 2)) ≤
      ∫ x in Ioo a b, d ^ 2 / 2 + 2 * (f x - 1)^2 := by
    apply integral_mono (((integrable_const 1).sub hi').const_mul d)
      ((integrable_const _).add (hs'.const_mul 2))
    intro x
    change d * (1 - f x ^ 2) ≤ d ^ 2 / 2 + 2 * (f x - 1)^2
    nlinarith [sq_nonneg (d + 2 * (f x - 1)), mul_nonneg hd (sq_nonneg (f x - 1))]
  rw [integral_const_mul, integral_sub (integrable_const _) hi',
    integral_add (integrable_const _) (hs'.const_mul 2), integral_const_mul,
    integral_const, integral_const, Measure.real, Measure.restrict_apply_univ, ← Measure.real,
    Real.volume_real_Ioo, max_eq_left (sub_nonneg.mpr hab), smul_eq_mul, smul_eq_mul] at hle
  have hh := (integral_mono_measure (Measure.restrict_mono hsu (le_refl volume))
    (ae_of_all _ fun x ↦ sq_nonneg (f x - 1)) hsq).trans ht
  change d ^ 2 ≤ _
  have hhh : d ^ 2 ≤ d * ((b - a) * 1 - ∫ x in Ioo a b, f x ^ 2) :=
    by rw [sq]; exact mul_le_mul_of_nonneg_left (by unfold d; linarith) hd
  linarith only [hle, hh, hhh, mul_le_mul_of_nonneg_right
    (show b - a ≤ 1 by linarith) (sq_nonneg d)]

def deficit (t r : ℝ) (q : Chart) :=
  1 - ∫ x, rootRatio (densityAt t r) (truth t r) q x ∂unitLaw

theorem good_near (ht : 0 < t) (hr : 0 < r) :
    ∀ᶠ q in 𝓝 (truth t r), 0 < q.2.1 ∧ 0 < q.2.2 ∧ 0 < spanUnits t r q := by
  have ha : Continuous (fun q : Chart ↦ q.2.1) := by fun_prop
  have hb : Continuous (fun q : Chart ↦ q.2.2) := by fun_prop
  have hL : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
  have hl : 0 < spanUnits t r (truth t r) := by
    simp only [spanUnits, truth, mul_zero, add_zero]; positivity
  exact (ha.continuousAt.eventually (lt_mem_nhds ht)).and
    ((hb.continuousAt.eventually (lt_mem_nhds hr)).and
      (hL.continuousAt.eventually (lt_mem_nhds hl)))

theorem probe_bound (ht : 0 < t) (hr : 0 < r) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ q in 𝓝 (truth t r), (probe t r u q - u)^2 ≤ 8 * deficit t r q := by
  have hm := (ordinate_diff ht hr hu).continuousAt
  have he : ordinate t r u (truth t r) ∈ Ioo 0 (1 + t / r) := by
    rw [ordinate_truth ht hr]
    exact gap_inside ht hr hu
  filter_upwards [good_near ht hr, hm.eventually (Ioo_mem_nhds he.1 he.2)]
    with q hg hx
  obtain ⟨ha, hb, hL⟩ := hg
  obtain ⟨p, hp, h⟩ := solve_gap ht hr hx
  have hh : probe t r u q = p := by rw [probe, ← h, cdfGap, gap_cdf_eq ht r hp]
  have eq : gap q.2.1 q.2.2 u =
      (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q := by
    rw [h, ordinate_eq ha hb]
    field_simp
  obtain ⟨hl, hr'⟩ := rootRatio_sq_split ht hr ha hb hL p hp u hu eq
  have H := @cutoff_bound _ (rootRatio_integrable ht hr ha hb hL)
    (rootRatio_sq_integrable ht hr ha hb hL) (rootRatio_sq_le_one ht hr ha hb hL)
  rw [hh]
  unfold deficit
  rcases le_total u p with h | h
  · simpa using H (a := 0) (b := p) (u := u) le_rfl hp.2.le hp.1.le (by simpa) hl
  · have hi := H (a := p) (b := 1) (u := 1 - u) hp.1.le le_rfl hp.2.le (by linarith) hr'
    rw [show 1 - p - (1 - u) = -(p - u) by ring, neg_sq] at hi
    exact hi

private theorem vanish {f : Chart → ℝ} {A : Chart →L[ℝ] ℝ} {p v : Chart}
    {Q : ℕ → Chart} {e : ℕ → ℝ}
    (hd : HasFDerivAt f A p) (hq : Tendsto Q atTop (𝓝 p))
    (hv : Tendsto (fun n ↦ ‖Q n - p‖⁻¹ • (Q n - p)) atTop (𝓝 v))
    (he : Tendsto e atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, (f (Q n) - f p) ^ 2 < (e n) ^ 2 * ‖Q n - p‖ ^ 2) :
    A v = 0 := by
  apply tendsto_nhds_unique (A.continuous.continuousAt.tendsto.comp hv)
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [hb, hq.eventually (hd.isLittleO.def (half_pos hε)),
    he.abs.eventually (gt_mem_nhds (show |(0 : ℝ)| < ε / 2 by simpa using half_pos hε))]
    with n hn ht h
  have hp : 0 < ‖Q n - p‖ := lt_of_le_of_ne (norm_nonneg _) (by
    intro heq
    rw [← heq] at hn
    nlinarith [sq_nonneg (f (Q n) - f p)])
  have hl : |f (Q n) - f p| < |e n| * ‖Q n - p‖ := by
    apply lt_of_pow_lt_pow_left₀ 2 (by positivity)
    rwa [mul_pow, sq_abs, sq_abs]
  rw [Function.comp_apply, map_smul, smul_eq_mul, Real.dist_eq, sub_zero,
    abs_mul, abs_inv, abs_of_pos hp, inv_mul_lt_iff₀ hp]
  rw [Real.norm_eq_abs] at ht
  have htri := abs_sub (f (Q n) - f p) (f (Q n) - f p - A (Q n - p))
  rw [sub_sub_cancel] at htri
  linarith [mul_lt_mul_of_pos_right h hp]

theorem quadratic_deficit (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ c > 0, ∀ᶠ q in 𝓝 (truth t r), c * ‖q - truth t r‖ ^ 2 ≤ deficit t r q := by
  by_contra! h
  let p := truth t r
  let e := fun n : ℕ ↦ ((n : ℝ) + 1)⁻¹
  have he : Tendsto e atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hz : 0 ≤ deficit t r p := by
    have hu : (1 / 2 : ℝ) ∈ Ioo 0 1 := by constructor <;> norm_num
    have h0 := (probe_bound ht.1 hr.1 hu).self_of_nhds
    unfold p
    nlinarith [sq_nonneg (probe t r (1 / 2) (truth t r) - 1 / 2)]
  have bad (n : ℕ) : ∃ q : Chart, dist q p < e n ∧
      deficit t r q < (e n ^ 2 / 8) * ‖q - p‖ ^ 2 := by
    have hn : 0 < e n := by unfold e; positivity
    obtain ⟨q, hq, hq'⟩ := ((h (e n ^ 2 / 8) (by positivity)).and_eventually
      (Metric.ball_mem_nhds p hn)).exists
    exact ⟨q, hq', hq⟩
  choose Q hQ hbad using bad
  have hq : Tendsto Q atTop (𝓝 p) := by
    rw [Metric.tendsto_nhds]
    exact fun ε hε ↦ (he.eventually (gt_mem_nhds hε)).mono fun n hn ↦ (hQ n).trans hn
  let V (n : ℕ) := ‖Q n - p‖⁻¹ • (Q n - p)
  have hs (n) : V n ∈ Metric.sphere (0 : Chart) 1 := by
    have hn : Q n - p ≠ 0 := by
      intro hh
      have hh' := hbad n
      rw [hh, norm_zero, zero_pow (by decide : (2 : ℕ) ≠ 0), mul_zero, sub_eq_zero.mp hh] at hh'
      exact hz.not_gt hh'
    rw [Metric.mem_sphere, dist_zero_right]
    simpa using norm_smul_inv_norm (𝕜 := ℝ) hn
  obtain ⟨v, hv, φ, hφ, hlim⟩ := (isCompact_sphere (0 : Chart) 1).tendsto_subseq hs
  have hv0 : v = 0 := by
    apply detect ht hr
    intro u hu
    have hh := vanish (probe_deriv ht.1 hr.1 hu) (hq.comp hφ.tendsto_atTop)
      hlim (he.comp hφ.tendsto_atTop)
    have heq : (jac t r u)⁻¹ * fderiv ℝ (ordinate t r u) (truth t r) v = 0 := by
      apply hh
      filter_upwards [(hq.comp hφ.tendsto_atTop).eventually (probe_bound ht.1 hr.1 hu)]
        with n hn
      rw [probe_truth ht.1 hr.1 hu]
      apply hn.trans_lt
      simp only [Function.comp_apply]
      unfold p at *
      linarith only [hbad (φ n)]
    exact (mul_eq_zero.mp heq).resolve_left (inv_ne_zero (jac_pos ht.1 hu).ne')
  simp [hv0] at hv

end Asymptotics.FKMLFractional
