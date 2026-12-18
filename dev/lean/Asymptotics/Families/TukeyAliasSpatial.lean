module

public import Asymptotics.Families.TukeyAliasClearance
public import Asymptotics.Basic.Empirical
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyFractionalResidual
import Mathlib.Analysis.MeanInequalitiesPow

set_option linter.style.header false

/-!
# Moving the standardized sample on the inward Tukey branch

## Deviations

Only the spatial change at a common shape is bounded here. The affine
Jacobian and the fixed-support shape expansion enter separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias

variable {l x y p D : ℝ}

/-- A one-sided bound on the log density derivative that vanishes as shape tends to one. -/
theorem slope_bound (hl : 0 < l) (h1 : l < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    x * slope l x ≤ 2 * (1-l) / l := by
  let u := clampedCDF hl ((x-1)/l)
  obtain ⟨hu,he⟩ : u ∈ Ioo (0 : ℝ) 1 ∧ physical (subuniformParam l) u = x :=
    subuniform_quantile_inverse hl hx
  have hu0 := hu.1
  have hv := sub_pos.mpr hu.2
  have hxu : x ≤ 2 * u^l := by
    rw [subuniform_physical_formula hl] at he
    have h (z : ℝ) (hz : z ∈ Ioo (0 : ℝ) 1) : z ≤ z^l := by
      simpa using Real.rpow_le_rpow_of_exponent_ge hz.1 hz.2.le h1.le
    linarith [h u hu, h (1-u) ⟨hv, by linarith⟩]
  have h := subuniformObsScore_deriv hl h1 hu
  rw [he] at h
  unfold slope
  rw [h.deriv, subuniformObsScore, ← mul_div_assoc, div_le_div_iff₀ (by positivity) hl,
    neg_sub]
  have hp : 0 < 1-l := by linarith
  calc
    _ ≤ 2 * u^l * ((1-l) * u^(l-2)) * l := by
      apply mul_le_mul_of_nonneg_right _ hl.le
      apply le_trans (b := x * ((1-l) * u^(l-2)))
      · gcongr
        · exact hx.1.le
        · exact sub_le_self _ (by positivity)
      · gcongr
    _ = 2 * (1-l) * (l * (u^(l-1))^2) := by
      have heq : u^l * u^(l-2) = (u^(l-1))^2 := by
        rw [sq, ← Real.rpow_add hu0, ← Real.rpow_add hu0]
        ring_nf
      rw [← heq]
      ring
    _ ≤ _ := by gcongr; exact le_add_of_nonneg_right (by positivity)

private theorem right_change (hl : 0 < l) (h1 : l < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2) (hxy : x ≤ y) :
    log (density y (subuniformParam l)) - log (density x (subuniformParam l)) ≤
      2 * (1-l) / l * log (1 + (y-x)/x) := by
  let C := 2 * (1-l) / l
  let f := fun z ↦ log (density z (subuniformParam l)) - C * log z
  have hd (z) (hz : z ∈ Ioo (0 : ℝ) 2) :
      HasDerivAt f (slope l z - C * (1 / z)) z := by
    obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hz
    have h := subuniformObsScore_deriv hl h1 hu
    rw [he] at h
    exact h.differentiableAt.hasDerivAt.sub (((hasDerivAt_id' z).log hz.1.ne').const_mul C)
  have ha : AntitoneOn f (Ioo 0 2) := by
    apply antitoneOn_of_deriv_nonpos (convex_Ioo _ _)
    · exact fun z hz ↦ (hd z hz).continuousAt.continuousWithinAt
    · exact fun z hz ↦ (hd z (interior_subset hz)).differentiableAt.differentiableWithinAt
    · intro z hz
      have hz' := interior_subset hz
      rw [(hd z hz').deriv, sub_nonpos, ← mul_div_assoc, mul_one, le_div_iff₀ hz'.1, mul_comm]
      exact slope_bound hl h1 hz'
  have hk := ha hx hy hxy
  unfold f C at hk
  rw [show 1+(y-x)/x = y/x by field_simp [hx.1.ne']; ring, Real.log_div hy.1.ne' hx.1.ne']
  linarith

/-- Distance to the nearer endpoint of the standardized support. -/
def edge (x : ℝ) := min x (2-x)

theorem edge_pos (hx : x ∈ Ioo (0 : ℝ) 2) : 0 < edge x :=
  lt_min hx.1 (sub_pos.mpr hx.2)

private theorem log_change (hl : 0 < l) (h1 : l < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2) :
    log (density y (subuniformParam l)) - log (density x (subuniformParam l)) ≤
      2 * (1-l) / l * log (1 + |y - x| / edge x) := by
  have hc : 0 ≤ 2 * (1-l) / l := by have := sub_pos.mpr h1; positivity
  have hd := edge_pos hx
  rcases le_total x y with h|h
  · refine (right_change hl h1 hx hy h).trans ?_
    rw [abs_of_nonneg (sub_nonneg.mpr h)]
    have := sub_nonneg.mpr h
    have := hx.1
    gcongr
    exact min_le_left _ _
  · have ht := right_change hl h1 (x := 2-x) (y := 2-y)
      ⟨sub_pos.mpr hx.2, sub_lt_self _ hx.1⟩
      ⟨sub_pos.mpr hy.2, sub_lt_self _ hy.1⟩ (by linarith)
    rw [subuniform_density_reflect hl h1, subuniform_density_reflect hl h1,
      show 2-y-(2-x) = x-y by ring] at ht
    refine ht.trans ?_
    rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr h)]
    have := sub_nonneg.mpr h
    have := sub_pos.mpr hx.2
    gcongr
    exact min_le_right _ _

private theorem moment_bound (hl : 0 < l) (h1 : l < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2)
    (hp : p ∈ Ioc (0 : ℝ) 1) {a : ℝ} (ha : 0 < a)
    (ht : |y - x| / edge x ≤ D / a) :
    log (density y (subuniformParam l)) - log (density x (subuniformParam l)) ≤
      (2 * (1-l) / l / p * D^p) * a^(-p) := by
  have hd := edge_pos hx
  have ht0 : 0 ≤ D / a := le_trans (by positivity) ht
  have hD : 0 ≤ D := by simpa using (le_div_iff₀ ha).mp ht0
  have hp0 := hp.1
  have hc : 0 ≤ 2 * (1-l) / l := by have := sub_pos.mpr h1; positivity
  refine (log_change hl h1 hx hy).trans ?_
  calc
    _ ≤ 2 * (1-l) / l * log (1 + D/a) := by gcongr
    _ ≤ 2 * (1-l) / l * ((D/a)^p / p) := by
      apply mul_le_mul_of_nonneg_left _ hc
      apply (le_div_iff₀ hp0).2
      have h := Real.log_le_sub_one_of_pos (show 0 < (1 + D/a)^p by positivity)
      rw [Real.log_rpow (by positivity)] at h
      have h' := Real.rpow_add_le_add_rpow zero_le_one ht0 hp0.le hp.2
      rw [one_rpow] at h'
      linarith
    _ = _ := by
      rw [Real.div_rpow hD ha.le, Real.rpow_neg ha.le]
      ring

/-- Moving the observations can raise the log likelihood by at most a fractional
moment of the original sample times a power of the largest displacement. -/
theorem spatial_upper (hl : 0 < l) (h1 : l < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2)
    (hp : p ∈ Ioc (0 : ℝ) 1) (hD : |y - x| ≤ D) :
    log (density y (subuniformParam l)) - log (density x (subuniformParam l)) ≤
      (2 * (1-l) / l / p * D^p) * (edge x)^(-p) :=
  moment_bound hl h1 hx hy hp (edge_pos hx) (div_le_div_of_nonneg_right hD (edge_pos hx).le)

/-- The reverse comparison still uses the original sample's moment, provided the
trial fit keeps a positive margin at both endpoints. -/
theorem spatial_lower (hl : 0 < l) (h1 : l < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (hy : y ∈ Ioo (0 : ℝ) 2)
    (hp : p ∈ Ioc (0 : ℝ) 1) (hD : |y - x| ≤ D) {δ : ℝ} (hδ : 0 < δ) (hm : δ ≤ edge y) :
    log (density x (subuniformParam l)) - log (density y (subuniformParam l)) ≤
      (2 * (1-l) / l / p * (D * (1+D/δ))^p) * (edge x)^(-p) := by
  apply moment_bound hl h1 hy hx hp (edge_pos hx)
  have hx' := edge_pos hx
  have hy' := edge_pos hy
  have hd := (abs_nonneg _).trans hD
  have hh : edge x ≤ edge y + D := by
    unfold edge
    rw [← min_add_add_right]
    obtain ⟨h,h'⟩ := abs_le.mp hD
    exact min_le_min (by linarith) (by linarith)
  rw [abs_sub_comm, div_le_div_iff₀ hy' hx']
  calc
    _ ≤ D * (edge y + D) := by gcongr
    _ = D * (1+D/edge y) * edge y := by field_simp
    _ ≤ _ := by gcongr

/-- Two comparisons using the same empirical moment. The upper bound requires
only feasibility and a bound on the motion. The lower bound can use a different
sample transformation with a known margin, such as a comparison trial. -/
theorem spatial_sum {n : ℕ} {X Y T : Fin n → ℝ}
    (hl : 0 < l) (h1 : l < 1) (hp : p ∈ Ioc (0 : ℝ) 1)
    (hx : ∀ i, X i ∈ Ioo (0 : ℝ) 2) (hy : ∀ i, Y i ∈ Ioo (0 : ℝ) 2)
    (ht : ∀ i, T i ∈ Ioo (0 : ℝ) 2) (hD : ∀ i, |Y i - X i| ≤ D)
    {B δ : ℝ} (hB : ∀ i, |T i - X i| ≤ B) (hδ : 0 < δ) (hm : ∀ i, δ ≤ edge (T i)) :
    let L := fun W : Fin n → ℝ ↦ ∑ i, log (density (W i) (subuniformParam l))
    let M := ∑ i, edge (X i)^(-p)
    L Y - L X ≤ (2 * (1-l) / l / p * D^p) * M ∧
    L X - L T ≤ (2 * (1-l) / l / p * (B * (1+B/δ))^p) * M := by
  dsimp only
  constructor
  · rw [← Finset.sum_sub_distrib, Finset.mul_sum]
    exact Finset.sum_le_sum fun i _ ↦ spatial_upper hl h1 (hx i) (hy i) hp (hD i)
  · rw [← Finset.sum_sub_distrib, Finset.mul_sum]
    exact Finset.sum_le_sum fun i _ ↦ spatial_lower hl h1 (hx i) (ht i) hp (hB i) hδ (hm i)

open Threshold

theorem edge_integrable (hp : p ∈ Ioo (0 : ℝ) 1) :
    Integrable (fun u ↦ edge (2*u)^(-p)) (uniformLaw 0 1) := by
  rw [show uniformLaw 0 1 = volume.restrict (Ioo (0 : ℝ) 1) by simp [uniformLaw]]
  let f := fun u : ℝ ↦ u ^ (-p)
  have hi : IntegrableOn f (Ioo 0 1) :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by linarith [hp.2])
  have hr := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1-x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1-x ∧ 1-x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro h <;> constructor <;> linarith [h.1, h.2]
  rw [he] at hr
  have hi' := (integrable_map_measure (g := f) (by rw [hr.map_eq]; exact hi.1)
    hr.measurable.aemeasurable).mp (by rw [hr.map_eq]; exact hi)
  refine (hi.integrable.add hi').mono' (by
    apply Measurable.aestronglyMeasurable
    unfold edge
    fun_prop) ?_
  filter_upwards [ae_restrict_mem (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))] with u hu
  have hu0 := hu.1
  have hv := sub_pos.mpr hu.2
  have hd : min u (1-u) ≤ edge (2*u) :=
    min_le_min (by linarith) (by linarith)
  have h := rpow_le_rpow_of_nonpos (lt_min hu0 hv) hd (neg_nonpos.mpr hp.1.le)
  rw [Real.norm_of_nonneg (Real.rpow_nonneg ((lt_min hu0 hv).le.trans hd) _)]
  refine h.trans ?_
  change min u (1-u)^(-p) ≤ u^(-p) + (1-u)^(-p)
  rcases le_total u (1-u) with h|h
  · rw [min_eq_left h]
    exact le_add_of_nonneg_right (by positivity)
  · rw [min_eq_right h]
    exact le_add_of_nonneg_left (by positivity)

/-- Almost sure control of the common sample moment used by both comparisons. -/
theorem edge_mean {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (uniformLaw 0 1)) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean s (fun u ↦ edge (2*u)^(-p)) n ω)
      atTop (𝓝 (∫ u, edge (2*u)^(-p) ∂uniformLaw 0 1)) :=
  s.empiricalMean_tendsto_ae (by unfold edge; fun_prop) (edge_integrable hp)

end Asymptotics.TukeyLambdaRegular.Alias
end
end
