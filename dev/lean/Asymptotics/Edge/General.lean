module

public import Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.PowerBeta
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

/-! # Asymptotic power edges

Use the normalized scale (cn)^(1/α), so the canonical Poisson intensity
is α y^(α-1) dy. The coefficient c is the CDF coefficient, not the density
coefficient. A CDF hypothesis suffices for the count limit.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal BigOperators
open Asymptotics.Endpoint

namespace Asymptotics.Edge

structure EdgeLaw (ν : Measure ℝ) (c α : ℝ) : Prop where
  exponent_pos : 0 < α
  coefficient_pos : 0 < c
  distance_pos : ∀ᵐ d ∂ν, 0 < d
  tail : Tendsto (fun d : ℝ ↦ ν.real (Iic d) / d^α) (𝓝[>] 0) (𝓝 c)

/-- Optional local density hypothesis, separate from the CDF hypothesis. -/
structure EdgeDensity (ν : Measure ℝ) (c α : ℝ) (p : ℝ → ℝ) : Prop where
  measurable : Measurable p
  nonnegative : ∀ d, 0 ≤ p d
  local_density : ∃ δ > 0, ν.restrict (Ioc 0 δ) =
    (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d))
  asymptotic : Tendsto (fun d : ℝ ↦ p d / (c*α*d^(α-1))) (𝓝[>] 0) (𝓝 1)

@[expose] noncomputable def scale (c α : ℝ) (n : ℕ) : ℝ :=
  (c*(n:ℝ))^α⁻¹

theorem scale_tendsto {ν : Measure ℝ} {c α : ℝ} (h : EdgeLaw ν c α) :
    Tendsto (scale c α) atTop atTop :=
  (tendsto_rpow_atTop (inv_pos.mpr h.exponent_pos)).comp
    (Tendsto.const_mul_atTop h.coefficient_pos tendsto_natCast_atTop_atTop)

theorem scale_pos {ν : Measure ℝ} {c α : ℝ} (h : EdgeLaw ν c α) {n : ℕ}
    (hn : 0 < n) : 0 < scale c α n :=
  Real.rpow_pos_of_pos (mul_pos h.coefficient_pos (Nat.cast_pos.mpr hn)) _

theorem scaled_tail {ν : Measure ℝ} {c α : ℝ} (h : EdgeLaw ν c α)
    (t : ℝ) (ht : 0 < t) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Iic (t/scale c α n))) atTop (𝓝 (t^α)) := by
  have hd : Tendsto (fun n : ℕ ↦ t/scale c α n) atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · simpa [div_eq_mul_inv] using (scale_tendsto h).inv_tendsto_atTop.const_mul t
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact div_pos ht (scale_pos h hn)
  have hl := ((h.tail.comp hd).mul_const (t^α/c))
  rw [show c*(t^α/c) = t^α by field_simp [h.coefficient_pos.ne']] at hl
  refine hl.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr := scale_pos h hn
  have he : (scale c α n)^α = c*(n:ℝ) := by
    unfold scale
    rw [Real.rpow_inv_rpow (mul_nonneg h.coefficient_pos.le (Nat.cast_nonneg n)) h.exponent_pos.ne']
  dsimp only [Function.comp_apply]
  rw [Real.div_rpow ht.le hr.le, he]
  field_simp [h.coefficient_pos.ne', Nat.cast_ne_zero.mpr hn.ne',
    (Real.rpow_pos_of_pos ht α).ne']

theorem scaled_tail_nonneg {ν : Measure ℝ} {c α : ℝ} (h : EdgeLaw ν c α)
    (t : ℝ) (ht : 0 ≤ t) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Iic (t/scale c α n))) atTop (𝓝 (t^α)) := by
  rcases ht.eq_or_lt with rfl | ht
  · have hz : ν (Iic 0) = 0 := by
      have hp := h.distance_pos
      rw [ae_iff] at hp
      rw [show Iic (0:ℝ) = {x : ℝ | x ≤ 0} by ext x; simp]
      simpa only [not_lt] using hp
    simp [hz, measureReal_def, Real.zero_rpow h.exponent_pos.ne']
  · exact scaled_tail h t ht

theorem scaled_box {ν : Measure ℝ} [IsFiniteMeasure ν] {c α : ℝ}
    (h : EdgeLaw ν c α) {a b : ℝ} (ha : 0 ≤ a) (hab : a ≤ b) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Ioc (a/scale c α n) (b/scale c α n)))
      atTop (𝓝 (b^α-a^α)) := by
  refine ((scaled_tail_nonneg h b (ha.trans hab)).sub (scaled_tail_nonneg h a ha)).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr := scale_pos h hn
  rw [show Ioc (a/scale c α n) (b/scale c α n) =
      Iic (b/scale c α n) \ Iic (a/scale c α n) by ext x; simp,
    measureReal_sdiff (Iic_subset_Iic.mpr (div_le_div_of_nonneg_right hab hr.le))
      measurableSet_Iic, mul_sub]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

open Classical in
/-- Joint probabilities of arbitrary finite disjoint nonnegative boxes. -/
theorem box_counts (h : EdgeLaw ν c α) (s : IIDSample P ν)
    {J : Type*} [Fintype J] (a b : J → ℝ)
    (ha : ∀ j, 0 ≤ a j) (hab : ∀ j, a j ≤ b j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (a j/scale c α n) (b j/scale c α n))
      (Ioc (a k/scale c α n) (b k/scale c α n))))
    (k : J → ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ s.obs i ω ∈ Ioc (a j/scale c α n) (b j/scale c α n))).card = k j})
      atTop (𝓝 (∏ j, (poissonMeasure (b j^α-a j^α).toNNReal).real {k j})) := by
  have hm (j : J) : Tendsto
      (fun n : ℕ ↦ (n:ℝ)*ν.real (Ioc (a j/scale c α n) (b j/scale c α n)))
      atTop (𝓝 (((b j^α-a j^α).toNNReal : ℝ≥0):ℝ)) := by
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow (ha j) (hab j)
      h.exponent_pos.le))]
    exact scaled_box h (ha j) (hab j)
  convert rare_box_counts_limit s _ (fun _ _ ↦ measurableSet_Ioc) hd
    (fun j ↦ (b j^α-a j^α).toNNReal) k hm using 1
  funext n
  congr 1
  ext ω
  apply forall_congr'
  intro j
  exact iff_of_eq (congrArg (fun z : Finset ℕ ↦ z.card = k j)
    (@Finset.filter_congr_decidable ℕ (Finset.range n)
      (fun i ↦ s.obs i ω ∈ Ioc (a j/scale c α n) (b j/scale c α n))
      (fun _ ↦ decidableMemIoc) (fun _ ↦ Classical.propDecidable _)))
/-- Same canonical Poisson space as the exact power model. -/
theorem canonical_probability (α : ℝ) : IsProbabilityMeasure (poissonLaw α) :=
  poissonLaw_probability α

/-- Centered inverse-distance score, in the outward-endpoint sign convention.
The normalization of the centering uses the true law, not an exact-power mean. -/
noncomputable def score (ν : Measure ℝ) (α r : ℝ) (n : ℕ)
    (d : ℕ → ℝ) (v : ℝ) : ℝ :=
  (α-1)*(∑ i ∈ Finset.range n, (r*d i+v)⁻¹) -
    (α-1)*(n:ℝ)/r*(∫ x, x⁻¹ ∂ν)

def feasible (r : ℝ) (n : ℕ) (d : ℕ → ℝ) (v : ℝ) : Prop :=
  ∀ i < n, 0 < r*d i+v

/-- Shrink the density interval until the ratio is at most two. -/
theorem density_envelope (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) :
    ∃ δ > 0, (ν.restrict (Ioc 0 δ) =
      (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d))) ∧
      ∀ d ∈ Ioc 0 δ, p d ≤ 2*c*α*d^(α-1) := by
  obtain ⟨D,hD,hmeasure⟩ := hp.local_density
  have he := hp.asymptotic.eventually (Iio_mem_nhds (show (1:ℝ) < 2 by norm_num))
  obtain ⟨δ,hδ,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp he
  let e := min D δ
  have hepos : 0 < e := lt_min hD hδ
  refine ⟨e,hepos,?_,?_⟩
  · have hset : Ioc 0 e ∩ Ioc 0 D = Ioc 0 e :=
      inter_eq_left.mpr (Ioc_subset_Ioc_right (min_le_left _ _))
    have hr := congrArg (fun μ : Measure ℝ ↦ μ.restrict (Ioc 0 e)) hmeasure
    rw [Measure.restrict_restrict measurableSet_Ioc, restrict_withDensity measurableSet_Ioc,
      Measure.restrict_restrict measurableSet_Ioc, hset] at hr
    exact hr
  · intro d hd
    have hh := hsub (show d ∈ Ioc 0 δ from ⟨hd.1,hd.2.trans (min_le_right _ _)⟩)
    change p d / (c*α*d^(α-1)) < 2 at hh
    have hpos := mul_pos (mul_pos h.coefficient_pos h.exponent_pos)
      (Real.rpow_pos_of_pos hd.1 (α-1))
    have hh' := (div_lt_iff₀ hpos).mp hh
    linarith

private theorem inverse_above_integrable (a : ℝ) (ha : 0 < a) (k : ℕ) :
    IntegrableOn (fun x : ℝ ↦ (x⁻¹)^k) (Ioi a) ν := by
  refine ⟨(by fun_prop : Measurable (fun x : ℝ ↦ (x⁻¹)^k)).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (C := (a⁻¹)^k) ?_⟩
  filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
  have hx0 : 0 < x := ha.trans hx
  rw [Real.norm_of_nonneg (pow_nonneg (inv_nonneg.mpr hx0.le) _)]
  exact pow_le_pow_left₀ (inv_nonneg.mpr hx0.le)
    (inv_le_inv₀ hx0 ha |>.2 hx.le) _

private theorem local_density_restrict {p : ℝ → ℝ} {a δ : ℝ}
    (ha : 0 ≤ a) (hm : ν.restrict (Ioc 0 δ) =
      (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d))) :
    ν.restrict (Ioc a δ) =
      (volume.restrict (Ioc a δ)).withDensity (fun d ↦ ENNReal.ofReal (p d)) := by
  have hset : Ioc a δ ∩ Ioc 0 δ = Ioc a δ :=
    inter_eq_left.mpr (Ioc_subset_Ioc_left ha)
  have hr := congrArg (fun μ : Measure ℝ ↦ μ.restrict (Ioc a δ)) hm
  rw [Measure.restrict_restrict measurableSet_Ioc, restrict_withDensity measurableSet_Ioc,
    Measure.restrict_restrict measurableSet_Ioc,hset] at hr
  exact hr

private theorem density_inverse_identity {p : ℝ → ℝ} {a δ : ℝ}
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (ha : 0 ≤ a)
    (hm : ν.restrict (Ioc 0 δ) =
      (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d)))
    (k : ℕ) :
    (∫ x in Ioc a δ, (x⁻¹)^k ∂ν) =
      ∫ x in Ioc a δ, p x * (x⁻¹)^k := by
  rw [local_density_restrict ha hm, integral_withDensity_eq_integral_toReal_smul
    (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hn _), smul_eq_mul]

private theorem inverse_power_mul {x : ℝ} (hx : 0 < x) (α : ℝ) (k : ℕ) :
    x^(α-1)*(x⁻¹)^k = x^(α-1-(k:ℝ)) := by
  have he : (x⁻¹)^k = x ^ (-(k:ℝ)) := by
    rw [Real.rpow_neg hx.le, Real.rpow_natCast, inv_pow]
  rw [he, ← Real.rpow_add hx]
  congr 1

/-- Inverse moments below the edge exponent exist. -/
theorem inverse_moment_integrable (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (k : ℕ) (hk : (k:ℝ) < α) :
    Integrable (fun x ↦ (x⁻¹)^k) ν := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  have hpmeas := hp.measurable
  have hc : 0 ≤ 2*c*α := mul_nonneg (mul_nonneg (by norm_num) h.coefficient_pos.le) h.exponent_pos.le
  have hi : IntegrableOn (fun x : ℝ ↦ (x⁻¹)^k) (Ioc 0 δ) ν := by
    rw [IntegrableOn,hm,integrable_withDensity_iff_integrable_smul'
      (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hp.nonnegative _), smul_eq_mul]
    apply (((intervalIntegral.intervalIntegrable_rpow' (show -1 < α-1-(k:ℝ) by linarith)
      (a := 0) (b := δ)).1.const_mul (2*c*α)).mono (by fun_prop))
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    have hx0 : 0 < x := hx.1
    rw [Real.norm_of_nonneg (mul_nonneg (hp.nonnegative _) (pow_nonneg (inv_nonneg.mpr hx0.le) _)),
      Real.norm_of_nonneg (mul_nonneg hc (Real.rpow_nonneg hx0.le _))]
    rw [← inverse_power_mul hx0 α k, ← mul_assoc]
    exact mul_le_mul_of_nonneg_right (hbound x hx) (pow_nonneg (inv_nonneg.mpr hx0.le) _)
  have hj := inverse_above_integrable (ν:=ν) δ hδ k
  have hall : IntegrableOn (fun x : ℝ ↦ (x⁻¹)^k) (Ioi 0) ν := by
    rw [← Ioc_union_Ioi_eq_Ioi hδ.le]
    exact hi.union hj
  rwa [IntegrableOn, Measure.restrict_eq_self_of_ae_mem h.distance_pos] at hall

/-- Compensated far-tail second moment from the local density bound. -/
theorem inverse_tail_bound (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h1 : 1 < α) (h2 : α < 2) :
    ∃ C > 0, ∀ M : ℝ, 1 ≤ M →
      ∀ᶠ n : ℕ in atTop, (n:ℝ) * (∫ x in Ioi (M/scale c α n),
        (scale c α n*x)⁻¹^2 ∂ν) ≤ C*M^(α-2) := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  have hc := h.coefficient_pos
  have ha := h.exponent_pos
  have hconst : 0 ≤ 2*c*α := by positivity
  have hpmeas := hp.measurable
  have hfar : (∫ x in Ioi δ, (x⁻¹)^2 ∂ν) ≤ (δ⁻¹)^2 := by
    calc
      _ ≤ ∫ _ in Ioi δ, (δ⁻¹)^2 ∂ν := by
        apply integral_mono_ae (inverse_above_integrable δ hδ 2) (integrable_const _)
        filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
        exact pow_le_pow_left₀ (inv_nonneg.mpr (hδ.trans hx).le)
          ((inv_le_inv₀ (hδ.trans hx) hδ).2 hx.le) _
      _ ≤ _ := by
        rw [integral_const, smul_eq_mul, measureReal_def, Measure.restrict_apply_univ]
        exact mul_le_of_le_one_left (sq_nonneg _) (by
          rw [← measureReal_def]
          exact measureReal_le_one)
  have hnear (a : ℝ) (ha0 : 0 < a) (haδ : a ≤ δ) :
      (∫ x in Ioc a δ, (x⁻¹)^2 ∂ν) ≤
        2*c*α*(a^(α-2)/(2-α)) := by
    rw [density_inverse_identity hpmeas hp.nonnegative ha0.le hm]
    have hi : IntegrableOn (fun x : ℝ ↦ x^(α-3)) (Ioc a δ) :=
      (intervalIntegral.intervalIntegrable_rpow (a:=a) (b:=δ) (r:=α-3)
        (Or.inr (by rw [uIcc_of_le haδ]; exact fun hz ↦ ha0.not_ge hz.1))).1
    have hb : (fun x : ℝ ↦ p x*(x⁻¹)^2) ≤ᵐ[volume.restrict (Ioc a δ)]
        fun x ↦ 2*c*α*x^(α-3) := by
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      have hx0 := ha0.trans hx.1
      have he := inverse_power_mul hx0 α 2
      norm_num only [Nat.cast_ofNat] at he
      rw [show α-1-2 = α-3 by ring] at he
      rw [← he, ← mul_assoc]
      exact mul_le_mul_of_nonneg_right (hbound x ⟨hx0,hx.2⟩) (sq_nonneg _)
    have hbi : IntegrableOn (fun x : ℝ ↦ p x*(x⁻¹)^2) (Ioc a δ) := by
      apply (hi.const_mul (2*c*α)).mono (by fun_prop)
      filter_upwards [hb, ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx hxmem
      rwa [Real.norm_of_nonneg (mul_nonneg (hp.nonnegative _) (sq_nonneg _)),
        Real.norm_of_nonneg (mul_nonneg hconst (Real.rpow_nonneg (ha0.trans hxmem.1).le _))]
    calc
      _ ≤ ∫ x in Ioc a δ, 2*c*α*x^(α-3) := integral_mono_ae hbi
        (hi.const_mul _) hb
      _ = 2*c*α*(∫ x in a..δ, x^(α-3)) := by
        rw [intervalIntegral.integral_of_le haδ, integral_const_mul]
      _ ≤ _ := mul_le_mul_of_nonneg_left (inverse_square_tail_bound h2 ha0 haδ) hconst
  let C := 2*α/(2-α)+1
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro M hM
  have hMp : 0 < M := by linarith
  have hpow : Tendsto (fun n : ℕ ↦ (scale c α n)^(α-2)) atTop (𝓝 0) := by
    have hh := (tendsto_rpow_neg_atTop (show 0<2-α by linarith)).comp (scale_tendsto h)
    change Tendsto (fun n ↦ (scale c α n)^(-(2-α))) atTop (𝓝 0) at hh
    simpa only [neg_sub] using hh
  have hlim := hpow.mul_const ((δ⁻¹)^2/c)
  rw [zero_mul] at hlim
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (scale_tendsto h).eventually (eventually_ge_atTop (M/δ)),
    hlim.eventually (Iio_mem_nhds (Real.rpow_pos_of_pos hMp (α-2)))] with n hn hrn hsmall
  let r := scale c α n
  have hr : 0 < r := scale_pos h hn
  have ha0 : 0 < M/r := div_pos hMp hr
  have haδ : M/r ≤ δ := (div_le_iff₀ hr).2 (by
    have hh := (div_le_iff₀ hδ).1 hrn
    linarith)
  have hra : r^α = c*(n:ℝ) := by
    unfold r scale
    exact Real.rpow_inv_rpow (mul_nonneg hc.le (Nat.cast_nonneg n)) ha.ne'
  have hre : (n:ℝ)*((r⁻¹)^2) = r^(α-2)/c := by
    rw [show (n:ℝ) = r^α/c by rw [hra]; field_simp [hc.ne'],
      inv_pow, ← Real.rpow_natCast r 2]
    calc
      _ = (r^α/r^(2:ℝ))/c := by ring
      _ = _ := by rw [← Real.rpow_sub hr]
  have hsplit : (∫ x in Ioi (M/r), (x⁻¹)^2 ∂ν) =
      (∫ x in Ioc (M/r) δ, (x⁻¹)^2 ∂ν) + ∫ x in Ioi δ, (x⁻¹)^2 ∂ν := by
    rw [← Ioc_union_Ioi_eq_Ioi haδ, setIntegral_union]
    · exact disjoint_left.mpr fun x hx hy ↦ not_lt_of_ge hx.2 hy
    · exact measurableSet_Ioi
    · exact (inverse_above_integrable (M/r) ha0 2).mono_set fun x hx ↦ hx.1
    · exact inverse_above_integrable δ hδ 2
  change (n:ℝ)*(∫ x in Ioi (M/r), (r*x)⁻¹^2 ∂ν) ≤ C*M^(α-2)
  simp_rw [mul_inv, mul_pow]
  rw [integral_const_mul, ← mul_assoc, hre, hsplit]
  have hloc := hnear (M/r) ha0 haδ
  have hc' : 0 ≤ r^(α-2)/c := by positivity
  calc
    _ ≤ (r^(α-2)/c)*(2*c*α*((M/r)^(α-2)/(2-α))+(δ⁻¹)^2) :=
      mul_le_mul_of_nonneg_left (add_le_add hloc hfar) hc'
    _ = (2*α/(2-α))*M^(α-2) + r^(α-2)*((δ⁻¹)^2/c) := by
      rw [Real.div_rpow hMp.le hr.le]
      field_simp [hc.ne', (Real.rpow_pos_of_pos hr (α-2)).ne']
    _ ≤ _ := by dsimp [C]; linarith


/-- Scaled marked-window integrals: dominated convergence of the density
ratio, with a fixed finite window and any integrable nonnegative mark. -/
theorem window_integral_limit (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) {M : ℝ} (hM : 0 < M)
    {B : Set ℝ} (hB : MeasurableSet B) (hsub : B ⊆ Ioc 0 M)
    (f : ℝ → ℝ) (hf : Measurable f) (hfn : ∀ x ∈ B, 0 ≤ f x)
    (hi : IntegrableOn (fun y ↦ α*y^(α-1)*f y) B) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x in (fun x ↦ scale c α n*x) ⁻¹' B,
      f (scale c α n*x) ∂ν) atTop (𝓝 (∫ y in B, α*y^(α-1)*f y)) := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  let r := scale c α
  let w (y : ℝ) := α*y^(α-1)*f y
  let q (n : ℕ) (y : ℝ) := p (y/r n)/(c*α*(y/r n)^(α-1))
  have hpc := hp.measurable
  have ha := h.exponent_pos
  have hc := h.coefficient_pos
  have hD : Tendsto (fun n ↦ ∫ y in B, q n y*w y) atTop (𝓝 (∫ y in B, w y)) := by
    apply tendsto_integral_filter_of_dominated_convergence (fun y ↦ 2*w y)
    · exact Eventually.of_forall fun n ↦ (show Measurable (fun y ↦ q n y*w y) by
        unfold q w; fun_prop).aestronglyMeasurable
    · filter_upwards [eventually_gt_atTop (0:ℕ),
        (scale_tendsto h).eventually (eventually_ge_atTop (M/δ))] with n hn hrn
      filter_upwards [ae_restrict_mem (μ:=volume) hB] with y hy
      have hr := scale_pos h hn
      have hy0 := (hsub hy).1
      have hyδ : y/r n ≤ δ := (div_le_iff₀ hr).2 (by
        have hb := (div_le_iff₀ hδ).1 hrn
        linarith [(hsub hy).2])
      have hypos : 0 < y/r n := div_pos hy0 hr
      have hden := mul_pos (mul_pos hc ha) (Real.rpow_pos_of_pos hypos (α-1))
      have hq : 0 ≤ q n y := div_nonneg (hp.nonnegative _) hden.le
      have hq2 : q n y ≤ 2 := (div_le_iff₀ hden).2 (by
        have hh := hbound (y/r n) ⟨hypos,hyδ⟩
        linarith)
      have hw : 0 ≤ w y := mul_nonneg (mul_nonneg ha.le (Real.rpow_nonneg hy0.le _)) (hfn y hy)
      rw [Real.norm_of_nonneg (mul_nonneg hq hw)]
      exact mul_le_mul_of_nonneg_right hq2 hw
    · exact hi.const_mul 2
    · filter_upwards [ae_restrict_mem (μ:=volume) hB] with y hy
      have hy0 := (hsub hy).1
      have hd : Tendsto (fun n ↦ y/r n) atTop (𝓝[>] 0) := by
        refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
        · simpa [r,div_eq_mul_inv] using (scale_tendsto h).inv_tendsto_atTop.const_mul y
        · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
          exact div_pos hy0 (scale_pos h hn)
      simpa [q,Function.comp_def] using (hp.asymptotic.comp hd).mul_const (w y)
  refine hD.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (scale_tendsto h).eventually (eventually_ge_atTop (M/δ))] with n hn hrn
  have hr : 0 < r n := scale_pos h hn
  have hrα : (r n)^α = c*(n:ℝ) := by
    unfold r scale
    exact Real.rpow_inv_rpow (mul_nonneg hc.le (Nat.cast_nonneg n)) ha.ne'
  let A := (fun x : ℝ ↦ r n*x) ⁻¹' B
  have hA : MeasurableSet A := (show Measurable (fun x : ℝ ↦ r n*x) by fun_prop) hB
  have hAsub : A ⊆ Ioc 0 δ := by
    intro x hx
    have hx' := hsub hx
    change 0 < r n*x ∧ r n*x ≤ M at hx'
    have hx0 : 0 < x := pos_of_mul_pos_right hx'.1 hr.le
    have hh := (div_le_iff₀ hδ).1 hrn
    exact ⟨hx0, (le_of_mul_le_mul_left (show r n*x ≤ r n*δ by nlinarith [hx'.2,hh]) hr)⟩
  have hres : ν.restrict A = (volume.restrict A).withDensity (fun x ↦ ENNReal.ofReal (p x)) := by
    have hh := congrArg (fun μ : Measure ℝ ↦ μ.restrict A) hm
    rw [restrict_withDensity hA, Measure.restrict_restrict_of_subset hAsub,
      Measure.restrict_restrict_of_subset hAsub] at hh
    exact hh
  have hchange : (∫ x in A, p x*f (r n*x)) =
      (r n)⁻¹ * ∫ y in B, p (y/r n)*f y := by
    let g (y : ℝ) := B.indicator (fun y ↦ p (y/r n)*f y) y
    have he : (fun x : ℝ ↦ g (r n*x)) = A.indicator (fun x ↦ p x*f (r n*x)) := by
      funext x
      by_cases hx : x ∈ A
      · have hx' : r n*x ∈ B := hx
        simp [g, indicator_of_mem hx', indicator_of_mem hx, show r n*x/r n=x by field_simp]
      · have hx' : r n*x ∉ B := hx
        simp [g, indicator_of_notMem hx', indicator_of_notMem hx]
    have hh := Measure.integral_comp_mul_left g (r n)
    rw [he, integral_indicator hA, abs_of_pos (inv_pos.mpr hr), smul_eq_mul, integral_indicator hB] at hh
    exact hh
  change (∫ y in B, q n y*w y) = (n:ℝ)*∫ x in A, f (r n*x) ∂ν
  rw [hres, integral_withDensity_eq_integral_toReal_smul (by fun_prop)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (hp.nonnegative _), smul_eq_mul]
  rw [hchange, ← mul_assoc, ← integral_const_mul]
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem (μ:=volume) hB] with y hy
  have hy0 := (hsub hy).1
  have hpow : (r n)^(α-1) = c*(n:ℝ)/r n := by
    rw [Real.rpow_sub hr, Real.rpow_one, hrα]
  unfold q w
  rw [Real.div_rpow hy0.le hr.le, hpow]
  field_simp [hc.ne', ha.ne', hr.ne', Nat.cast_ne_zero.mpr hn.ne',
    (Real.rpow_pos_of_pos hy0 (α-1)).ne']

namespace Window

@[expose] noncomputable def sampleDistance {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} (c α : ℝ)
    (s : IIDSample P ν) (n i : ℕ) (ω : Ω) : ℝ := scale c α n*s.obs i ω

theorem sampleDistance_law (s : IIDSample P ν) (n i : ℕ) :
    HasLaw (sampleDistance c α s n i) (ν.map (fun x ↦ scale c α n*x)) P :=
  (show HasLaw (fun x : ℝ ↦ scale c α n*x) _ ν from ⟨by fun_prop,rfl⟩).comp (s.law i)


open Classical in
@[expose] noncomputable def sampleCellCounts {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν)
    {M : ℕ} {J : Type*} (C : J → Set ℝ) (n : ℕ) (ω : Ω) (jl : Fin M × J) : ℕ :=
  ((Finset.range n).filter (fun i ↦ sampleDistance c α s n i ω ∈
    Ioc (jl.1.val:ℝ) ((jl.1.val:ℝ)+1) ∩ C jl.2)).card


theorem aemeasurable_sampleCellCounts {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν)
    {M : ℕ} {J : Type*} [Fintype J] (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j)) (n : ℕ) :
    AEMeasurable (sampleCellCounts (c:=c) (α:=α) (M:=M) s C n) P := by
  classical
  apply AEMeasurable.of_eval
  intro jl
  unfold sampleCellCounts
  simp_rw [Finset.card_filter]
  apply Finset.aemeasurable_fun_sum
  intro i _
  have h : AEMeasurable (fun ω ↦ (sampleDistance c α s n i ω)) P :=
    (by fun_prop : Measurable (fun x : ℝ ↦ scale c α n*x)).comp_aemeasurable (s.law i).aemeasurable
  have hf : Measurable (fun y : ℝ ↦
      if y ∈ Ioc (jl.1.val:ℝ) ((jl.1.val:ℝ)+1) ∩ C jl.2 then (1:ℕ) else 0) :=
    measurable_const.piecewise (measurableSet_Ioc.inter (hC jl.2)) measurable_const
  exact hf.comp_aemeasurable h


theorem window_count_mass_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k))) (hc : ∀ x, ∃ j, x ∈ C j)
    (k : Fin M × J → ℕ) :
    Tendsto (fun n ↦ P.real {ω | sampleCellCounts (c:=c) (α:=α) s C n ω = k}) atTop
      (𝓝 ((poissonLaw α).real {ω | poissonCellCounts α C ω = k})) := by
  classical
  let B (n : ℕ) (jl : Fin M × J) :=
    (fun x : ℝ ↦ scale c α n*x) ⁻¹' (Ioc (jl.1.val:ℝ) ((jl.1.val:ℝ)+1) ∩ C jl.2)
  let m (jl : Fin M × J) : ℝ≥0 := boxMass α jl.1.val *
    ((boxLocationLaw α jl.1.val).real (C jl.2)).toNNReal
  have hB (n : ℕ) (jl : Fin M × J) : MeasurableSet (B n jl) :=
    (show Measurable (fun x : ℝ ↦ scale c α n*x) by fun_prop)
      (measurableSet_Ioc.inter (hC jl.2))
  have hdB (n : ℕ) : Pairwise (fun j l ↦ Disjoint (B n j) (B n l)) := by
    intro j l hne
    apply Disjoint.preimage
    apply disjoint_left.mpr
    intro y hy hz
    by_cases hj : j.1 = l.1
    · exact disjoint_left.mp (hd (fun h ↦ hne (Prod.ext hj h))) hy.2 hz.2
    · have hj' : j.1.val ≠ l.1.val := fun h ↦ hj (Fin.ext h)
      rcases lt_or_gt_of_ne hj' with h | h
      · have hcast : (j.1.val:ℝ)+1 ≤ (l.1.val:ℝ) := by exact_mod_cast h
        linarith [hy.1.2,hz.1.1]
      · have hcast : (l.1.val:ℝ)+1 ≤ (j.1.val:ℝ) := by exact_mod_cast h
        linarith [hy.1.1,hz.1.2]
  have hmass (jl : Fin M × J) :
      Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (B n jl)) atTop (𝓝 (m jl : ℝ)) := by
    let R := (jl.1.val:ℝ)+1
    have hR : 0 < R := by dsimp [R]; positivity
    let A := Ioc (jl.1.val:ℝ) R ∩ C jl.2
    have hA : MeasurableSet A := measurableSet_Ioc.inter (hC jl.2)
    have hAsub : A ⊆ Ioc 0 R := fun x hx ↦
      ⟨(Nat.cast_nonneg _).trans_lt hx.1.1,hx.1.2⟩
    have hcont : Continuous (fun y : ℝ ↦ α*y^(α-1)) :=
      continuous_const.mul (continuous_id.rpow_const fun _ ↦ Or.inr (by linarith))
    have hi : IntegrableOn (fun y ↦ α*y^(α-1)) A :=
      (hcont.intervalIntegrable 0 R).1.mono_set hAsub
    have hw := window_integral_limit h hp hR hA hAsub (fun _ ↦ 1)
      measurable_const (fun _ _ ↦ zero_le_one) (by simpa only [mul_one] using hi)
    have hlim : Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (B n jl))
        atTop (𝓝 (∫ y in A, α*y^(α-1))) := by
      simpa only [mul_one,integral_const,smul_eq_mul, mul_one, measureReal_def,
        Measure.restrict_apply_univ, A, B, R] using hw
    have hmass : (scaledDistanceLaw α R).real A = (m jl:ℝ)/R^α := by
      have he : (scaledDistanceLaw α R).real A =
          ((scaledDistanceLaw α R).restrict (Ioc (jl.1.val:ℝ) R)).real (C jl.2) := by
        rw [measureReal_def,measureReal_def,Measure.restrict_apply (hC jl.2),inter_comm]
      rw [he, scaledDistance_box_law hα jl.1.val le_rfl,measureReal_def,smul_apply,
        smul_eq_mul, ENNReal.toReal_mul, ENNReal.toReal_ofReal (by positivity)]
      unfold m
      rw [NNReal.coe_mul, Real.coe_toNNReal _ measureReal_nonneg, measureReal_def]
      ring
    have hmass' : (scaledDistanceLaw α R).real A =
        (∫ y in A, α*y^(α-1))/R^α := by
      rw [measureReal_def,scaledDistanceLaw_density hα hR,withDensity_apply _ hA,
        Measure.restrict_restrict_of_subset hAsub]
      have hnon : 0 ≤ᵐ[volume.restrict A] fun y ↦ α*y^(α-1)/R^α := by
        filter_upwards [ae_restrict_mem (μ:=volume) hA] with y hy
        exact div_nonneg (mul_nonneg h.exponent_pos.le
          (Real.rpow_nonneg (hAsub hy).1.le _)) (Real.rpow_nonneg hR.le _)
      rw [← ofReal_integral_eq_lintegral_ofReal (hi.div_const _) hnon,
        ENNReal.toReal_ofReal (integral_nonneg_of_ae hnon),integral_div]
    have he : (∫ y in A, α*y^(α-1)) = (m jl:ℝ) :=
      (div_left_inj₀ (Real.rpow_pos_of_pos hR α).ne').mp (hmass'.symm.trans hmass)
    rwa [he] at hlim
  have ht := rare_box_counts_limit s B hB hdB m k hmass
  rw [← poissonCellCounts_mass α C hC hd hc k] at ht
  refine ht.congr fun n ↦ ?_
  congr 1
  ext ω
  simp only [mem_ofPred_eq, funext_iff, sampleCellCounts, B, sampleDistance, mem_preimage]
  rfl


theorem window_count_event_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j, MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k))) (hc : ∀ x, ∃ j, x ∈ C j)
    (E : Set (Fin M × J → ℕ)) :
    Tendsto (fun n ↦ P.real {ω | sampleCellCounts (c:=c) (α:=α) s C n ω ∈ E}) atTop
      (𝓝 ((poissonLaw α).real {ω | poissonCellCounts α C ω ∈ E})) := by
  have := poissonLaw_probability α
  exact discrete_mass_to_events (sampleCellCounts (c:=c) (α:=α) s C) (poissonCellCounts α C)
    (aemeasurable_sampleCellCounts (c:=c) (α:=α) s C hC) (measurable_poissonCellCounts α C hC).aemeasurable
    (window_count_mass_limit h hp hα s C hC hd hc) E


@[expose] noncomputable def sampleWindowSum {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν) (n M : ℕ)
    (f : ℝ → ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator f (sampleDistance c α s n i ω)


theorem sampleWindowSum_of_label {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν) (n M : ℕ)
    {J : Type*} [Fintype J] (label : ℝ → J) (a : J → ℝ) (ω : Ω) :
    sampleWindowSum (c:=c) (α:=α) s n M (a ∘ label) ω =
      ∑ jl : Fin M × J, a jl.2 * (sampleCellCounts (c:=c) (α:=α) s (fun l ↦ label ⁻¹' {l}) n ω jl : ℝ) := by
  classical
  unfold sampleWindowSum sampleCellCounts
  rw [Fintype.sum_prod_type]
  simp_rw [Finset.card_filter, Nat.cast_sum, Finset.mul_sum]
  simp only [Nat.cast_ite,Nat.cast_one,Nat.cast_zero]
  have he (j : Fin M) : ∑ l : J, ∑ i ∈ Finset.range n,
      a l * (if sampleDistance c α s n i ω ∈ Ioc (j.val:ℝ) ((j.val:ℝ)+1) ∩ label ⁻¹' {l}
        then 1 else 0) =
      ∑ i ∈ Finset.range n, (Ioc (j.val:ℝ) ((j.val:ℝ)+1)).indicator
        (a ∘ label) (sampleDistance c α s n i ω) := by
    rw [Finset.sum_comm]
    apply Finset.sum_congr rfl
    intro i _
    let y := sampleDistance c α s n i ω
    change (∑ l : J, a l * (if y ∈ Ioc (j.val:ℝ) ((j.val:ℝ)+1) ∩ label ⁻¹' {l}
        then 1 else 0)) = (Ioc (j.val:ℝ) ((j.val:ℝ)+1)).indicator (a ∘ label) y
    by_cases hy : y ∈ Ioc (j.val:ℝ) ((j.val:ℝ)+1)
    · rw [indicator_of_mem hy]
      simp only [Set.mem_inter_iff, hy, true_and, mem_preimage, mem_singleton_iff,
        mul_ite, mul_one,mul_zero, Function.comp_apply]
      rw [Finset.sum_eq_single (label y)]
      · simp
      · intro l _ hne
        simp [Ne.symm hne]
      · simp
    · rw [indicator_of_notMem hy]
      simp only [Set.mem_inter_iff, hy, false_and, ite_false, mul_zero, Finset.sum_const_zero]
  simp_rw [he]
  rw [Finset.sum_comm]
  apply Finset.sum_congr rfl
  intro i _
  rw [Fin.sum_univ_eq_sum_range (fun j : ℕ ↦
    (Ioc (j:ℝ) ((j:ℝ)+1)).indicator (a ∘ label) (sampleDistance c α s n i ω))]
  exact (indicator_integer_boxes M _ _).symm


theorem window_label_event_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) {J : Type*} [Fintype J]
    [MeasurableSpace J] [MeasurableSingletonClass J]
    (label : ℝ → J) (hm : Measurable label) (a : J → ℝ) (t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | t < sampleWindowSum (c:=c) (α:=α) s n M (a ∘ label) ω}) atTop
      (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M (a ∘ label) ω})) := by
  let C (l : J) := label ⁻¹' {l}
  have hC (l : J) : MeasurableSet (C l) := hm (measurableSet_singleton _)
  have hd : Pairwise (fun j k ↦ Disjoint (C j) (C k)) := by
    intro j k hne
    exact (disjoint_singleton.mpr hne).preimage _
  have hc (x : ℝ) : ∃ j, x ∈ C j := ⟨label x,rfl⟩
  let E : Set (Fin M × J → ℕ) := {k | t < ∑ jl, a jl.2 * (k jl:ℝ)}
  have h := window_count_event_limit h hpD hα s C hC hd hc E
  change Tendsto (fun n ↦ P.real {ω | t < ∑ jl : Fin M × J, a jl.2 *
    (sampleCellCounts (c:=c) (α:=α) s C n ω jl:ℝ)}) atTop
    (𝓝 ((poissonLaw α).real {ω | t < ∑ jl : Fin M × J, a jl.2 *
      (poissonCellCounts α C ω jl:ℝ)})) at h
  unfold C at h
  simp_rw [← sampleWindowSum_of_label (c:=c) (α:=α) s _ M label a, ← poissonWindowSum_of_label α M label a] at h
  exact h


private theorem sampleWindowSum_mono {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν) (n M : ℕ)
    {f g : ℝ → ℝ} (hfg : ∀ y, f y ≤ g y) (ω : Ω) :
    sampleWindowSum (c:=c) (α:=α) s n M f ω ≤ sampleWindowSum (c:=c) (α:=α) s n M g ω := by
  unfold sampleWindowSum
  apply Finset.sum_le_sum
  intro i _
  by_cases h : sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ)
  · simp only [indicator_of_mem h]
    exact hfg _
  · simp [indicator_of_notMem h]


theorem bounded_window_sum_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) (f : ℝ → ℝ) (hf : Measurable f)
    (K : ℕ) (hlo : ∀ y, 0 ≤ f y) (hhi : ∀ y, f y ≤ K)
    (t : ℝ) (hnull : (poissonLaw α) {ω | poissonWindowSum α M f ω = t} = 0) :
    Tendsto (fun n ↦ P.real {ω | t < sampleWindowSum (c:=c) (α:=α) s n M f ω}) atTop
      (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M f ω})) := by
  have := poissonLaw_probability α
  let d (q : ℕ) : ℝ := ((q+1:ℕ):ℝ)
  let L (q : ℕ) (y : ℝ) : ℝ := (⌊d q * f y⌋₊:ℝ)/d q
  let U (q : ℕ) (y : ℝ) : ℝ := L q y + 1/d q
  have hd (q : ℕ) : 0 < d q := by dsimp [d]; positivity
  have hl (q : ℕ) (y : ℝ) : L q y ≤ f y := by
    exact (div_le_iff₀ (hd q)).mpr (by
      simpa [mul_comm] using Nat.floor_le (mul_nonneg (hd q).le (hlo y)))
  have hu (q : ℕ) (y : ℝ) : f y ≤ U q y := by
    dsimp [U,L]
    rw [← add_div]
    apply (le_div_iff₀ (hd q)).mpr
    simpa [mul_comm] using (Nat.lt_floor_add_one (d q * f y)).le
  have hmeas (q : ℕ) : Measurable (L q) := by
    unfold L
    fun_prop
  have humeas (q : ℕ) : Measurable (U q) := (hmeas q).add_const _
  have htδ : Tendsto (fun q ↦ 1/d q) atTop (𝓝 0) := by
    have hdt : Tendsto d atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    rw [show (fun q ↦ 1/d q) = d⁻¹ from funext fun q ↦ one_div _]
    exact hdt.inv_tendsto_atTop
  have hlt (y : ℝ) : Tendsto (fun q ↦ L q y) atTop (𝓝 (f y)) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le
      (show Tendsto (fun q ↦ f y - 1/d q) atTop (𝓝 (f y)) by simpa using tendsto_const_nhds.sub htδ)
      tendsto_const_nhds
    · intro q
      linarith [hu q y]
    · intro q
      exact hl q y
  have hut (y : ℝ) : Tendsto (fun q ↦ U q y) atTop (𝓝 (f y)) := by
    simpa [U] using (hlt y).add htδ
  have hLL : Tendsto (fun q ↦ (poissonLaw α).real {ω | t < poissonWindowSum α M (L q) ω})
      atTop (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M f ω})) := by
    apply tailProb_of_ae_tendsto (fun q ↦ measurable_poissonWindowSum α M (hmeas q))
      (measurable_poissonWindowSum α M hf) _ hnull
    apply ae_of_all
    intro ω
    unfold poissonWindowSum
    exact tendsto_finsetSum _ fun j _ ↦ tendsto_finsetSum _ fun i _ ↦ hlt _
  have hUU : Tendsto (fun q ↦ (poissonLaw α).real {ω | t < poissonWindowSum α M (U q) ω})
      atTop (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M f ω})) := by
    apply tailProb_of_ae_tendsto (fun q ↦ measurable_poissonWindowSum α M (humeas q))
      (measurable_poissonWindowSum α M hf) _ hnull
    apply ae_of_all
    intro ω
    unfold poissonWindowSum
    exact tendsto_finsetSum _ fun j _ ↦ tendsto_finsetSum _ fun i _ ↦ hut _
  have hfinite (q : ℕ) :
      Tendsto (fun n ↦ P.real {ω | t < sampleWindowSum (c:=c) (α:=α) s n M (L q) ω}) atTop
        (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M (L q) ω})) ∧
      Tendsto (fun n ↦ P.real {ω | t < sampleWindowSum (c:=c) (α:=α) s n M (U q) ω}) atTop
        (𝓝 ((poissonLaw α).real {ω | t < poissonWindowSum α M (U q) ω})) := by
    have hbound (y : ℝ) : ⌊d q*f y⌋₊ < K*(q+1)+1 := by
      apply Nat.lt_succ_of_le
      apply Nat.floor_le_of_le
      have h := mul_le_mul_of_nonneg_left (hhi y) (hd q).le
      simpa [d, Nat.cast_mul, mul_comm] using h
    let label (y : ℝ) : Fin (K*(q+1)+1) := ⟨⌊d q*f y⌋₊, hbound y⟩
    let g (n : ℕ) : Fin (K*(q+1)+1) := if h : n < K*(q+1)+1 then ⟨n,h⟩ else 0
    have he : label = g ∘ (fun y ↦ ⌊d q*f y⌋₊) := by
      funext y
      change label y = g ⌊d q*f y⌋₊
      unfold g
      rw [dite_eq_left (hbound y)]
    have hm : Measurable label := by
      rw [he]
      exact (measurable_of_countable g).comp ((hf.const_mul (d q)).nat_floor)
    let a (j : Fin (K*(q+1)+1)) : ℝ := (j.val:ℝ)/d q
    let b (j : Fin (K*(q+1)+1)) : ℝ := a j + 1/d q
    exact ⟨window_label_event_limit h hpD hα s M label hm a t,
      window_label_event_limit h hpD hα s M label hm b t⟩
  apply tendsto_order.2
  constructor
  · intro b hb
    obtain ⟨q,hq⟩ := (hLL.eventually (Ioi_mem_nhds hb)).exists
    filter_upwards [((hfinite q).1.eventually (Ioi_mem_nhds hq))] with n hn
    exact hn.trans_le (measureReal_mono (s₁ := {ω | t < sampleWindowSum (c:=c) (α:=α) s n M (L q) ω})
      (s₂ := {ω | t < sampleWindowSum (c:=c) (α:=α) s n M f ω}) (fun ω h ↦
        (show t < sampleWindowSum (c:=c) (α:=α) s n M (L q) ω from h).trans_le
          (sampleWindowSum_mono (c:=c) (α:=α) s n M (hl q) ω)))
  · intro b hb
    obtain ⟨q,hq⟩ := (hUU.eventually (Iio_mem_nhds hb)).exists
    filter_upwards [((hfinite q).2.eventually (Iio_mem_nhds hq))] with n hn
    exact (measureReal_mono (s₁ := {ω | t < sampleWindowSum (c:=c) (α:=α) s n M f ω})
      (s₂ := {ω | t < sampleWindowSum (c:=c) (α:=α) s n M (U q) ω}) (fun ω h ↦
        (show t < sampleWindowSum (c:=c) (α:=α) s n M f ω from h).trans_le
          (sampleWindowSum_mono (c:=c) (α:=α) s n M (hu q) ω))).trans_lt hn


@[expose] noncomputable def sampleCutScore {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν) (n M : ℕ)
    (v : ℝ) (ω : Ω) : ℝ :=
  (α-1)*sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)

/-- Crossing test in a fixed window, with threshold t (zero is the MLE test). -/
@[expose] def sampleCutCrossing {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν) (n M : ℕ)
    (v t : ℝ) : Set Ω :=
  {ω | (∃ i < n, sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
      sampleDistance c α s n i ω+v ≤ 0) ∨ t < sampleCutScore (c:=c) (α:=α) s n M v ω}


theorem fixed_window_crossing_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} (h : EdgeLaw ν c α)
    {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p) (hα : 1 < α)
    (s : IIDSample P ν) (M : ℕ) (v t : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ P.real (sampleCutCrossing (c:=c) (α:=α) s n M v t)) atTop
      (𝓝 ((poissonLaw α).real (poissonCutCrossing α M v t))) := by
  classical
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  have hC' : 0 < (C:ℝ) := hH.trans hC
  have hs (n : ℕ) : sampleCutCrossing (c:=c) (α:=α) s n M v t =
      {ω | H < sampleWindowSum (c:=c) (α:=α) s n M (cappedInverse C v) ω} := by
    ext ω
    let A := (Finset.range n).filter (fun i ↦ sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ))
    let y := fun i ↦ sampleDistance c α s n i ω
    have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = sampleWindowSum (c:=c) (α:=α) s n M f ω := by
      unfold A
      rw [Finset.sum_filter]
      unfold sampleWindowSum
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
      · rw [ite_eq_left hi, indicator_of_mem hi]
      · rw [ite_eq_right hi, indicator_of_notMem hi]
    have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ↔
        (∃ i ∈ A, y i+v ≤ 0) := by
      simp [A, y, and_assoc]
    change ((∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ∨
      t < (α-1)*sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
      H < sampleWindowSum (c:=c) (α:=α) s n M (cappedInverse C v) ω
    rw [hbad, ← he, ← he]
    have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
        H < ∑ i ∈ A, (y i+v)⁻¹ := by
      unfold H
      rw [div_lt_iff₀ (sub_pos.mpr hα)]
      constructor <;> intro h <;> linarith
    rw [hh]
    exact cappedInverse_crossing A y hH hC
  have hp : poissonCutCrossing α M v t =
      {ω | H < poissonWindowSum α M (cappedInverse C v) ω} := by
    ext ω
    let A := (Finset.range M).sigma (fun j ↦ Finset.range (ω j).1)
    let y (ji : Σ _ : ℕ, ℕ) := location α ω ji.1 ji.2
    have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = poissonWindowSum α M f ω := by
      unfold A
      rw [Finset.sum_sigma]
      rfl
    have hbad : (∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0) ↔
        (∃ ji ∈ A, y ji+v ≤ 0) := by
      constructor
      · rintro ⟨j,hj,i,hi,h⟩
        exact ⟨⟨j,i⟩,Finset.mem_sigma.mpr ⟨Finset.mem_range.mpr hj,Finset.mem_range.mpr hi⟩,h⟩
      · rintro ⟨⟨j,i⟩,hji,h⟩
        exact ⟨j,Finset.mem_range.mp (Finset.mem_sigma.mp hji).1,
          i,Finset.mem_range.mp (Finset.mem_sigma.mp hji).2,h⟩
    change ((∃ j < M, ∃ i < (ω j).1, location α ω j i+v ≤ 0) ∨
      t < (α-1)*poissonWindowSum α M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
      H < poissonWindowSum α M (cappedInverse C v) ω
    rw [hbad, ← he, ← he]
    have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
        H < ∑ i ∈ A, (y i+v)⁻¹ := by
      unfold H
      rw [div_lt_iff₀ (sub_pos.mpr hα)]
      constructor <;> intro h <;> linarith
    rw [hh]
    exact cappedInverse_crossing A y hH hC
  simp_rw [hs,hp]
  exact bounded_window_sum_limit h hpD hα s M (cappedInverse C v) (measurable_cappedInverse C v)
    C (fun y ↦ (cappedInverse_bounds hC' v y).1) (fun y ↦ (cappedInverse_bounds hC' v y).2)
    H (poissonWindow_capped_no_atom hα hH hC M v)


@[expose] noncomputable def sampleTailInverse {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν)
    (n : ℕ) (M : ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, tailInverse M (sampleDistance c α s n i ω)

@[expose] noncomputable def sampleTailShiftError {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} {c α : ℝ} (s : IIDSample P ν)
    (n : ℕ) (M v : ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, (Ioi M).indicator
    (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) (sampleDistance c α s n i ω)


noncomputable def tailMean (ν : Measure ℝ) (r : ℝ) (n : ℕ) (M : ℝ) :=
  (n:ℝ)*∫ x, tailInverse M (r*x) ∂ν

noncomputable def tailSecond (ν : Measure ℝ) (r : ℝ) (n : ℕ) (M : ℝ) :=
  (n:ℝ)*∫ x, (tailInverse M (r*x))^2 ∂ν

theorem tailSecond_eq {r M : ℝ} (hr : 0 < r) (n : ℕ) :
    tailSecond ν r n M = (n:ℝ)*∫ x in Ioi (M/r), (r*x)⁻¹^2 ∂ν := by
  unfold tailSecond
  congr 1
  rw [← integral_indicator measurableSet_Ioi]
  apply integral_congr_ae
  apply ae_of_all
  intro x
  change (tailInverse M (r*x))^2 = (Ioi (M/r)).indicator (fun x ↦ (r*x)⁻¹^2) x
  have he : M < r*x ↔ M/r < x := by rw [div_lt_iff₀ hr,mul_comm]
  by_cases hx : M < r*x
  · have hx' : x ∈ Ioi (M/r) := he.mp hx
    rw [tailInverse,indicator_of_mem (show r*x ∈ Ioi M from hx),indicator_of_mem hx']
  · have hx' : x ∉ Ioi (M/r) := fun h ↦ hx (he.mpr h)
    rw [tailInverse,indicator_of_notMem (show r*x ∉ Ioi M from hx),indicator_of_notMem hx']
    simp

theorem tail_moments (s : IIDSample P ν) (n : ℕ) {M : ℝ} (hM : 0 < M) :
    MemLp (sampleTailInverse (c:=c) (α:=α) s n M) 2 P ∧
    (∫ ω, sampleTailInverse (c:=c) (α:=α) s n M ω ∂P) =
       tailMean ν (scale c α n) n M ∧
    variance (sampleTailInverse (c:=c) (α:=α) s n M) P ≤
       tailSecond ν (scale c α n) n M := by
  let R := scale c α n
  let μ := ν.map (fun x ↦ R*x)
  have hμ : IsProbabilityMeasure μ := (Measure.isProbabilityMeasure_map_iff (by fun_prop : AEMeasurable (fun x : ℝ ↦ R*x) ν)).mpr inferInstance
  let X (i : ℕ) (ω : Ω) := tailInverse M (sampleDistance c α s n i ω)
  have hX (i : ℕ) : MemLp (X i) 2 P :=
    (sampleDistance_law (c:=c) (α:=α) s n i).memLp_fun_comp (tailInverse_memLp hM μ)
  have hm (i : ℕ) : (∫ ω, X i ω ∂P) = ∫ x, tailInverse M (R*x) ∂ν := by
    exact (s.law i).integral_comp ((measurable_tailInverse M).comp
      (by fun_prop : Measurable (fun x : ℝ ↦ R*x))).aestronglyMeasurable
  have hs (i : ℕ) : (∫ ω, (X i ω)^2 ∂P) = ∫ x, (tailInverse M (R*x))^2 ∂ν := by
    exact (s.law i).integral_comp (((measurable_tailInverse M).comp
      (by fun_prop : Measurable (fun x : ℝ ↦ R*x))).pow_const 2).aestronglyMeasurable
  have hind : iIndepFun X P := s.independent.comp (fun _ x ↦ tailInverse M (R*x))
    (fun _ ↦ (measurable_tailInverse M).comp (by fun_prop))
  have he : sampleTailInverse (c:=c) (α:=α) s n M = ∑ i ∈ Finset.range n, X i := by
    funext ω
    simp [sampleTailInverse,X,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i), ?_,?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hm,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    rfl
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i ∈ Finset.range n, ∫ ω, (X i ω)^2 ∂P := by
        apply Finset.sum_le_sum
        intro i _
        rw [variance_eq_sub (hX i)]
        exact sub_le_self _ (sq_nonneg _)
      _ = _ := by simp_rw [hs,Finset.sum_const,Finset.card_range,nsmul_eq_mul]; rfl

theorem shift_moment (s : IIDSample P ν) (n : ℕ) {M v : ℝ}
    (hM : 0 < M) (hMv : 2*|v| ≤ M) :
    Integrable (sampleTailShiftError (c:=c) (α:=α) s n M v) P ∧
    (∫ ω, sampleTailShiftError (c:=c) (α:=α) s n M v ω ∂P) ≤
      2*|v| * tailSecond ν (scale c α n) n M := by
  let R := scale c α n
  let μ := ν.map (fun x ↦ R*x)
  have hμ : IsProbabilityMeasure μ := (Measure.isProbabilityMeasure_map_iff (by fun_prop : AEMeasurable (fun x : ℝ ↦ R*x) ν)).mpr inferInstance
  let D (i : ℕ) (ω : Ω) := (Ioi M).indicator
    (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) (sampleDistance c α s n i ω)
  let X (i : ℕ) (ω : Ω) := tailInverse M (sampleDistance c α s n i ω)
  have hX (i : ℕ) : MemLp (X i) 2 P :=
    (sampleDistance_law (c:=c) (α:=α) s n i).memLp_fun_comp (tailInverse_memLp hM μ)
  have hDmeas (i : ℕ) : AEMeasurable (D i) P := by
    have h : Measurable ((Ioi M).indicator (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|)) :=
      (show Measurable (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) by fun_prop).indicator measurableSet_Ioi
    exact h.comp_aemeasurable (sampleDistance_law (c:=c) (α:=α) s n i).aemeasurable
  have hnon (i : ℕ) (ω : Ω) : 0 ≤ D i ω :=
    indicator_nonneg (fun _ _ ↦ abs_nonneg _) _
  have hle (i : ℕ) (ω : Ω) : D i ω ≤ 2*|v| * (X i ω)^2 := by
    let y := sampleDistance c α s n i ω
    change (Ioi M).indicator _ y ≤ 2*|v| * (tailInverse M y)^2
    by_cases hy : y ∈ Ioi M
    · rw [indicator_of_mem hy, tailInverse, indicator_of_mem hy]
      exact shifted_inverse_error hM hMv hy
    · rw [indicator_of_notMem hy, tailInverse, indicator_of_notMem hy]
      simp
  have hi (i : ℕ) : Integrable (D i) P := by
    apply Integrable.mono' ((hX i).integrable_sq.const_mul (2*|v|))
      (hDmeas i).aestronglyMeasurable
    exact ae_of_all _ fun ω ↦ by rw [Real.norm_eq_abs, abs_of_nonneg (hnon i ω)]; exact hle i ω
  have hs (i : ℕ) : (∫ ω, (X i ω)^2 ∂P) = ∫ x, (tailInverse M (R*x))^2 ∂ν := by
    exact (s.law i).integral_comp (((measurable_tailInverse M).comp
      (by fun_prop : Measurable (fun x : ℝ ↦ R*x))).pow_const 2).aestronglyMeasurable
  have hE (i : ℕ) : ∫ ω, D i ω ∂P ≤ 2*|v| * (∫ x, (tailInverse M (R*x))^2 ∂ν) := by
    have hh := integral_mono (hi i) ((hX i).integrable_sq.const_mul (2*|v|)) (hle i)
    rwa [integral_const_mul,hs i] at hh
  unfold sampleTailShiftError
  refine ⟨integrable_finsetSum _ (fun i _ ↦ hi i),?_⟩
  rw [integral_finsetSum _ (fun i _ ↦ hi i)]
  calc
    _ ≤ ∑ i ∈ Finset.range n, 2*|v| *(∫ x, (tailInverse M (R*x))^2 ∂ν) :=
      Finset.sum_le_sum fun i _ ↦ hE i
    _ = _ := by simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,tailSecond]; ring

/-- The omitted-mean compensator converges to the same drift as the
canonical Poisson model. -/
theorem compensator_limit (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (hα : 1 < α) {M : ℝ} (hM : 0 < M) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν) -
      tailMean ν (scale c α n) n M) atTop
      (𝓝 (α/(α-1)*M^(α-1))) := by
  have hi : IntegrableOn (fun y : ℝ ↦ α*y^(α-1)*y⁻¹) (Ioc 0 M) := by
    apply (((intervalIntegral.intervalIntegrable_rpow' (show -1 < α-2 by linarith)
      (a:=0) (b:=M)).1.const_mul α).congr)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with y hy
    have he := inverse_power_mul hy.1 α 1
    simp only [Nat.cast_one, pow_one] at he
    rw [show α-1-1=α-2 by ring] at he
    rw [mul_assoc, he]
  have hw := window_integral_limit h hp hM measurableSet_Ioc (Subset.rfl : Ioc 0 M ⊆ Ioc 0 M)
    (fun y ↦ y⁻¹) measurable_inv (fun y hy ↦ inv_nonneg.mpr hy.1.le) hi
  have hvalue : (∫ y in Ioc 0 M, α*y^(α-1)*y⁻¹) = α/(α-1)*M^(α-1) := by
    calc
      _ = ∫ y in Ioc 0 M, α*y^(α-2) := by
        apply integral_congr_ae
        filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with y hy
        have he := inverse_power_mul hy.1 α 1
        simp only [Nat.cast_one, pow_one] at he
        rw [show α-1-1=α-2 by ring] at he
        rw [mul_assoc, he]
      _ = _ := by
        rw [← intervalIntegral.integral_of_le hM.le,intervalIntegral.integral_const_mul,
          integral_rpow (Or.inl (by linarith)),show α-2+1=α-1 by ring,
          Real.zero_rpow (by linarith : α-1 ≠ 0),sub_zero]
        ring
  rw [hvalue] at hw
  refine hw.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let r := scale c α n
  have hr := scale_pos h hn
  have hi' : Integrable (fun x : ℝ ↦ (r*x)⁻¹) ν := by
    simpa only [mul_inv,pow_one] using
      ((inverse_moment_integrable h hp 1 (by simpa using hα)).const_mul r⁻¹)
  let A := (fun x : ℝ ↦ r*x) ⁻¹' Ioc 0 M
  have hA : MeasurableSet A := (show Measurable (fun x : ℝ ↦ r*x) by fun_prop) measurableSet_Ioc
  have hsum : (∫ x in A, (r*x)⁻¹ ∂ν) + (∫ x, tailInverse M (r*x) ∂ν) =
      ∫ x, (r*x)⁻¹ ∂ν := by
    rw [← integral_indicator hA, ← integral_add (hi'.indicator hA) ?_]
    · apply integral_congr_ae
      filter_upwards [h.distance_pos] with x hx
      have hxpos : 0 < r*x := mul_pos hr hx
      change A.indicator _ x + tailInverse M (r*x) = (r*x)⁻¹
      by_cases hxM : M < r*x
      · have hxA : x ∉ A := fun ha ↦ hxM.not_ge ha.2
        rw [indicator_of_notMem hxA,tailInverse,indicator_of_mem (show r*x ∈ Ioi M from hxM),zero_add]
      · have hxA : x ∈ A := ⟨hxpos,le_of_not_gt hxM⟩
        rw [indicator_of_mem hxA,tailInverse,indicator_of_notMem (show r*x ∉ Ioi M from hxM),add_zero]
    · have he : (fun x : ℝ ↦ tailInverse M (r*x)) =
          ((fun x : ℝ ↦ r*x) ⁻¹' Ioi M).indicator (fun x ↦ (r*x)⁻¹) := by
        funext x
        by_cases hx : r*x ∈ Ioi M <;> simp [tailInverse,hx]
      rw [he]
      exact hi'.indicator ((show Measurable (fun x : ℝ ↦ r*x) by fun_prop) measurableSet_Ioi)
  have htotal : (∫ x, (r*x)⁻¹ ∂ν) = r⁻¹*(∫ x, x⁻¹ ∂ν) := by
    simp_rw [mul_inv]
    rw [integral_const_mul]
  rw [htotal] at hsum
  change (n:ℝ)*(∫ x in A, (r*x)⁻¹ ∂ν) =
    (n:ℝ)/r*(∫ x,x⁻¹ ∂ν)-tailMean ν r n M
  unfold tailMean
  rw [div_eq_mul_inv,mul_assoc,← mul_sub,← hsum]
  ring


theorem sampleDistance_ae_pos (h : EdgeLaw ν c α) (s : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, ∀ i, 0 < sampleDistance c α s n i ω := by
  apply ae_all_iff.mpr
  intro i
  have hh : ∀ᵐ ω ∂P, 0 < s.obs i ω :=
    ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr h.distance_pos
  filter_upwards [hh] with ω hw
  exact mul_pos (scale_pos h hn) hw

theorem raw_cut_error (hα : 1 < α) (s : IIDSample P ν) (n M : ℕ)
    (v : ℝ) (ω : Ω) (hpos : ∀ i, 0 < sampleDistance c α s n i ω) :
    |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
      sampleCutScore (c:=c) (α:=α) s n M v ω| ≤
      (α-1)*(|sampleTailInverse (c:=c) (α:=α) s n M ω -
          tailMean ν (scale c α n) n M| +
        sampleTailShiftError (c:=c) (α:=α) s n M v ω +
        |(n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν) -
          tailMean ν (scale c α n) n M - α/(α-1)*(M:ℝ)^(α-1)|) := by
  let r := scale c α n
  let Z := ∑ i ∈ Finset.range n, (Ioi (M:ℝ)).indicator
    (fun y : ℝ ↦ (y+v)⁻¹-y⁻¹) (sampleDistance c α s n i ω)
  have hsum : ∑ i ∈ Finset.range n, (sampleDistance c α s n i ω+v)⁻¹ =
      sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω +
      sampleTailInverse (c:=c) (α:=α) s n M ω + Z := by
    unfold sampleWindowSum sampleTailInverse Z
    rw [← Finset.sum_add_distrib,← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    let y := sampleDistance c α s n i ω
    have hy := hpos i
    change (y+v)⁻¹ = (Ioc (0:ℝ) (M:ℝ)).indicator _ y +
      tailInverse (M:ℝ) y + (Ioi (M:ℝ)).indicator _ y
    by_cases hM : (M:ℝ) < y
    · have hh : y ∉ Ioc (0:ℝ) (M:ℝ) := fun h ↦ hM.not_ge h.2
      rw [indicator_of_notMem hh,tailInverse,indicator_of_mem hM,indicator_of_mem hM]
      ring
    · have hh : y ∈ Ioc (0:ℝ) (M:ℝ) := ⟨hy,le_of_not_gt hM⟩
      rw [indicator_of_mem hh,tailInverse,indicator_of_notMem hM,indicator_of_notMem hM]
      ring
  have hz : |Z| ≤ sampleTailShiftError (c:=c) (α:=α) s n M v ω := by
    unfold Z sampleTailShiftError
    refine (Finset.abs_sum_le_sum_abs _ _).trans (le_of_eq ?_)
    apply Finset.sum_congr rfl
    intro i _
    by_cases hy : sampleDistance c α s n i ω ∈ Ioi (M:ℝ) <;> simp [hy]
  unfold score sampleCutScore
  change |(α-1)*(∑ i ∈ Finset.range n, (sampleDistance c α s n i ω+v)⁻¹) -
    (α-1)*(n:ℝ)/r*(∫ x,x⁻¹ ∂ν) -
    ((α-1)*sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω -
      α*(M:ℝ)^(α-1))| ≤ _
  rw [hsum]
  have he : (α-1)*(sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω +
      sampleTailInverse (c:=c) (α:=α) s n M ω + Z) -
      (α-1)*(n:ℝ)/r*(∫ x,x⁻¹ ∂ν) -
      ((α-1)*sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω -
        α*(M:ℝ)^(α-1)) =
      (α-1)*(sampleTailInverse (c:=c) (α:=α) s n M ω - tailMean ν r n M + Z -
        ((n:ℝ)/r*(∫ x,x⁻¹ ∂ν) - tailMean ν r n M - α/(α-1)*(M:ℝ)^(α-1))) := by
    field_simp [show α-1≠0 by linarith]
    ring
  rw [he,abs_mul,abs_of_pos (sub_pos.mpr hα)]
  apply mul_le_mul_of_nonneg_left _ (sub_nonneg.mpr hα.le)
  exact (abs_sub _ _).trans (add_le_add ((abs_add_le _ _).trans
    (add_le_add le_rfl hz)) le_rfl)

def cutError (s : IIDSample P ν) (n M : ℕ) (v ε : ℝ) : Set Ω :=
  {ω | ε ≤ |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
    sampleCutScore (c:=c) (α:=α) s n M v ω|}

noncomputable def errorBound (C α M v ε : ℝ) : ℝ :=
  let a := ε/(3*(α-1))
  C*M^(α-2)/a^2 + 2*|v| * (C*M^(α-2))/a

theorem cutError_bound (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (hα : 1 < α) (s : IIDSample P ν)
    {C : ℝ} (hC : 0 < C)
    (hbound : ∀ M : ℝ, 1 ≤ M → ∀ᶠ n : ℕ in atTop,
      tailSecond ν (scale c α n) n M ≤ C*M^(α-2))
    (M : ℕ) (hM : 0 < M) {v ε : ℝ} (hMv : 2*|v| ≤ (M:ℝ)) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, P.real (cutError (c:=c) (α:=α) s n M v ε) ≤
      errorBound C α M v ε := by
  let a := ε/(3*(α-1))
  have ha : 0 < a := div_pos hε (by linarith)
  have hMp : 0 < (M:ℝ) := Nat.cast_pos.mpr hM
  have hlim := compensator_limit h hp hα hMp
  have hd := (hlim.sub (tendsto_const_nhds (x:=α/(α-1)*(M:ℝ)^(α-1)))).norm
  rw [sub_self,norm_zero] at hd
  filter_upwards [hbound M (by exact_mod_cast hM),hd.eventually (Iio_mem_nhds ha),
    eventually_gt_atTop (0:ℕ)] with n hb hcomp hn
  let A : Set Ω := {ω | a ≤ |sampleTailInverse (c:=c) (α:=α) s n M ω -
      tailMean ν (scale c α n) n M|}
  let B : Set Ω := {ω | a ≤ sampleTailShiftError (c:=c) (α:=α) s n M v ω}
  have hsub : cutError (c:=c) (α:=α) s n M v ε ≤ᵐ[P] A∪B := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_contra hne
    have hA : |sampleTailInverse (c:=c) (α:=α) s n M ω -
      tailMean ν (scale c α n) n M| < a := lt_of_not_ge (fun h ↦ hne (Or.inl h))
    have hB : sampleTailShiftError (c:=c) (α:=α) s n M v ω < a :=
      lt_of_not_ge (fun h ↦ hne (Or.inr h))
    have hcomp' : |(n:ℝ)/scale c α n*(∫ x,x⁻¹ ∂ν) -
      tailMean ν (scale c α n) n M - α/(α-1)*(M:ℝ)^(α-1)| < a := hcomp
    have hh := mul_lt_mul_of_pos_left (add_lt_add (add_lt_add hA hB) hcomp') (sub_pos.mpr hα)
    have hsum : (α-1)*(a+a+a)=ε := by dsimp [a]; field_simp [show α-1≠0 by linarith]; ring
    rw [hsum] at hh
    exact (not_lt_of_ge he) ((raw_cut_error hα s n M v ω hw).trans_lt hh)
  obtain ⟨hm,he,hvar⟩ := tail_moments (c:=c) (α:=α) s n hMp
  have hA := meas_ge_le_variance_div_sq hm ha
  rw [he] at hA
  have hAr : P.real A ≤ C*(M:ℝ)^(α-2)/a^2 := by
    have hh := hA.trans (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right
      (hvar.trans hb) (sq_nonneg a)))
    have hh' := ENNReal.toReal_mono ENNReal.ofReal_ne_top hh
    rw [ENNReal.toReal_ofReal (by positivity)] at hh'
    exact hh'
  obtain ⟨hi,hE⟩ := shift_moment (c:=c) (α:=α) s n hMp hMv
  have hnon : 0 ≤ᵐ[P] sampleTailShiftError (c:=c) (α:=α) s n M v :=
    ae_of_all _ fun _ ↦ Finset.sum_nonneg fun _ _ ↦ indicator_nonneg (fun _ _ ↦ abs_nonneg _) _
  have hBr : P.real B ≤ 2*|v| * (C*(M:ℝ)^(α-2))/a :=
    (le_div_iff₀' ha).mpr ((mul_meas_ge_le_integral_of_nonneg hnon hi a).trans
      (hE.trans (mul_le_mul_of_nonneg_left hb (by positivity))))
  exact (measureReal_mono_ae' hsub).trans ((measureReal_union_le A B).trans
    (add_le_add hAr hBr))

theorem poissonThresholdCrossing_continuous {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (v level : ℝ) {t : ℕ → ℝ} (ht : Tendsto t atTop (𝓝 level)) :
    Tendsto (fun q ↦ (poissonLaw α).real (poissonThresholdCrossing α v (t q))) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v level))) := by
  have := poissonLaw_probability α
  have hne : ∀ᵐ ω ∂poissonLaw α, ¬ (poissonFeasible α ω v ∧ poissonScoreLimit α ω v = level) :=
    ae_iff.mpr (by simpa using poisson_score_level_no_atom hα hα2 v level)
  have h := tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop
    (measurableSet_poissonThresholdCrossing α v level)
    (fun q ↦ measurableSet_poissonThresholdCrossing α v (t q)) (by
      filter_upwards [hne] with ω hω
      by_cases hf : poissonFeasible α ω v
      · have hs : poissonScoreLimit α ω v ≠ level := fun h ↦ hω ⟨hf,h⟩
        rcases lt_or_gt_of_ne hs with hlt | hgt
        · filter_upwards [ht.eventually (Ioi_mem_nhds hlt)] with q hq
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ level < poissonScoreLimit α ω v)
          simp [hf, not_lt_of_ge hq.le, not_lt_of_ge hlt.le]
        · filter_upwards [ht.eventually (Iio_mem_nhds hgt)] with q hq
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ level < poissonScoreLimit α ω v)
          simp [hgt,hq]
      · exact Eventually.of_forall fun q ↦ by
          change (_ ∨ t q < poissonScoreLimit α ω v) ↔ (_ ∨ level < poissonScoreLimit α ω v)
          simp [hf])
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp h


theorem errorBound_dyadic (h2 : α < 2) (C v ε : ℝ) :
    Tendsto (fun q : ℕ ↦ errorBound C α ((2^q:ℕ):ℝ) v ε) atTop (𝓝 0) := by
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  have ht := (tendsto_rpow_neg_atTop (show 0<2-α by linarith)).comp hp
  change Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)^(-(2-α))) atTop (𝓝 0) at ht
  rw [neg_sub] at ht
  unfold errorBound
  simpa only [mul_zero,zero_div,add_zero] using
    ((ht.const_mul C).div_const ((ε/(3*(α-1)))^2)).add
      (((ht.const_mul C).const_mul (2*|v|)).div_const (ε/(3*(α-1))))

theorem crossing_squeeze (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (M : ℕ) (v t ε : ℝ) (hM : |v| ≤ (M:ℝ)) :
    ∀ᶠ n : ℕ in atTop,
      P.real (sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε)) ≤
        P.real {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
          t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v} +
        P.real (cutError (c:=c) (α:=α) s n M v ε) ∧
      P.real {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
          t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v} ≤
        P.real (sampleCutCrossing (c:=c) (α:=α) s n M v (t-ε)) +
        P.real (cutError (c:=c) (α:=α) s n M v ε) := by
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let E : Set Ω := {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
    t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v}
  let H := cutError (c:=c) (α:=α) s n M v ε
  have hb (ω : Ω) (hw : ∀ i, 0 < sampleDistance c α s n i ω) :
      (∃ i < n, sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
        sampleDistance c α s n i ω+v ≤ 0) ↔
      ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v := by
    unfold feasible
    push Not
    constructor
    · rintro ⟨i,hi,_,hh⟩
      exact ⟨i,hi,hh⟩
    · rintro ⟨i,hi,hh⟩
      have hh' : sampleDistance c α s n i ω+v ≤ 0 := hh
      have hmem : sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) :=
        ⟨hw i,by linarith [neg_abs_le v]⟩
      exact ⟨i,hi,hmem,hh⟩
  have hsub₁ : sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε) ≤ᵐ[P] E∪H := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_cases hh : ω ∈ H
    · exact Or.inr hh
    · left
      change (_ ∨ t+ε < sampleCutScore (c:=c) (α:=α) s n M v ω) at he
      rw [hb ω hw] at he
      rcases he with hbad | hs
      · exact Or.inl hbad
      · right
        have hlt : |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).1]
  have hsub₂ : E ≤ᵐ[P] sampleCutCrossing (c:=c) (α:=α) s n M v (t-ε) ∪ H := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_cases hh : ω ∈ H
    · exact Or.inr hh
    · left
      change (_ ∨ t-ε < sampleCutScore (c:=c) (α:=α) s n M v ω)
      rw [hb ω hw]
      rcases he with hbad | hs
      · exact Or.inl hbad
      · right
        have hlt : |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).2]
  exact ⟨(measureReal_mono_ae' hsub₁).trans (measureReal_union_le E H),
    (measureReal_mono_ae' hsub₂).trans (measureReal_union_le _ H)⟩

end Window

/-- Crossing probabilities, including the infeasible branch,
at each fixed shift and each fixed score level. -/
theorem fractional_crossing (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P ν) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
      t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v})
      atTop (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t))) := by
  obtain ⟨C,hC,hbound⟩ := inverse_tail_bound h hp h1 h2
  have hbound' (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      Window.tailSecond ν (scale c α n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0:ℕ)] with n hb hn
    rwa [Window.tailSecond_eq (scale_pos h hn)]
  let Q := poissonLaw α
  let L := Q.real (poissonThresholdCrossing α v t)
  change Tendsto _ atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa only [e,one_div] using hh'
  have heplus : Tendsto (fun k ↦ t+e k) atTop (𝓝 t) := by
    simpa using he.const_add t
  have heminus : Tendsto (fun k ↦ t-e k) atTop (𝓝 t) := by
    simpa using tendsto_const_nhds.sub he
  have hplus := Window.poissonThresholdCrossing_continuous h1 h2 v t heplus
  have hminus := Window.poissonThresholdCrossing_continuous h1 h2 v t heminus
  obtain ⟨k,hk₁,hk₂⟩ := ((hplus.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hminus.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hL : L-δ < Q.real (poissonThresholdCrossing α v (t+ε)) := hk₁
  have hU : Q.real (poissonThresholdCrossing α v (t-ε)) < L+δ := hk₂
  have hcut₁ := poissonCutCrossing_limit h1 h2 v (t+ε)
  have hcut₂ := poissonCutCrossing_limit h1 h2 v (t-ε)
  have herror := Window.errorBound_dyadic h2 C v ε
  have hpow : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  have hd : Tendsto (fun q : ℕ ↦ α*((2^q:ℕ):ℝ)^(α-1)) atTop atTop :=
    ((tendsto_rpow_atTop (sub_pos.mpr h1)).comp hpow).const_mul_atTop (by linarith)
  obtain ⟨q,hq₁,hq₂,hq₃,hq₄,hq₅⟩ :=
    ((hcut₁.eventually (Ioi_mem_nhds (show L-2*δ<
          Q.real (poissonThresholdCrossing α v (t+ε)) by linarith))).and
      ((hcut₂.eventually (Iio_mem_nhds (show
          Q.real (poissonThresholdCrossing α v (t-ε))<L+2*δ by linarith))).and
        ((herror.eventually (Iio_mem_nhds hδ)).and
          ((hpow.eventually (eventually_gt_atTop (2*|v|+1))).and
            (hd.eventually (eventually_gt_atTop (|t|+ε))))))).exists
  let M : ℕ := 2^q
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by
    change 2*|v|+1 < (M:ℝ) at hq₄
    linarith
  have hMsmall : |v| ≤ (M:ℝ) := by linarith [abs_nonneg v]
  have hMp : 0 < α*(M:ℝ)^(α-1)+(t+ε) := by
    change |t|+ε < α*(M:ℝ)^(α-1) at hq₅
    linarith [neg_abs_le t]
  have hMm : 0 < α*(M:ℝ)^(α-1)+(t-ε) := by
    change |t|+ε < α*(M:ℝ)^(α-1) at hq₅
    linarith [neg_abs_le t]
  have hc₁ : L-2*δ < Q.real (poissonCutCrossing α M v (t+ε)) := hq₁
  have hc₂ : Q.real (poissonCutCrossing α M v (t-ε)) < L+2*δ := hq₂
  have hb : Window.errorBound C α M v ε < δ := hq₃
  have hs₁ := Window.fixed_window_crossing_limit h hp h1 s M v (t+ε) hMp
  have hs₂ := Window.fixed_window_crossing_limit h hp h1 s M v (t-ε) hMm
  filter_upwards [
    hs₁.eventually (Ioi_mem_nhds (show L-3*δ<Q.real (poissonCutCrossing α M v (t+ε)) by linarith)),
    hs₂.eventually (Iio_mem_nhds (show Q.real (poissonCutCrossing α M v (t-ε))<L+3*δ by linarith)),
    Window.cutError_bound h hp h1 s hC hbound' M hM hMv hε,
    Window.crossing_squeeze h s M v t ε hMsmall] with n hn₁ hn₂ hn₃ hn₄
  rw [Real.dist_eq,abs_lt]
  have hn₁' : L-3*δ < P.real (Window.sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε)) := hn₁
  have hn₂' : P.real (Window.sampleCutCrossing (c:=c) (α:=α) s n M v (t-ε)) < L+3*δ := hn₂
  constructor <;> dsimp [δ] at * <;> linarith [hn₄.1,hn₄.2]


namespace Gaussian

/-- Clearance probability, for either Gaussian rate or any faster
scale with vanishing expected number of points in a bounded window. -/
theorem clearance (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (r : ℕ → ℝ) (hr : Tendsto r atTop atTop) (K : ℝ) (hK : 0 < K)
    (hsmall : Tendsto (fun n : ℕ ↦ (n:ℝ)*(K/r n)^α) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n, s.obs i ω ≤ K/r n}) atTop (𝓝 0) := by
  have hd : Tendsto (fun n ↦ K/r n) atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
    · simpa [div_eq_mul_inv] using hr.inv_tendsto_atTop.const_mul K
    · filter_upwards [hr.eventually (eventually_gt_atTop 0)] with n hn
      exact div_pos hK hn
  have hl := (h.tail.comp hd).mul hsmall
  rw [mul_zero] at hl
  have hm : Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Iic (K/r n))) atTop (𝓝 0) := by
    refine hl.congr' ?_
    filter_upwards [hr.eventually (eventually_gt_atTop 0)] with n hn
    dsimp only [Function.comp_apply]
    field_simp [(Real.rpow_pos_of_pos (div_pos hK hn) α).ne']
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ measureReal_nonneg) ?_
  intro n
  have he : {ω | ∃ i : Fin n, s.obs i ω ≤ K/r n} =
      ⋃ i : Fin n, s.obs i ⁻¹' Iic (K/r n) := by ext ω; simp
  change P.real {ω | ∃ i : Fin n, s.obs i ω ≤ K/r n} ≤ (n:ℝ)*ν.real (Iic (K/r n))
  rw [he,measureReal_def]
  have hp (i : Fin n) : P (s.obs i ⁻¹' Iic (K/r n)) = ν (Iic (K/r n)) := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable measurableSet_Iic,
      (s.law i).map_eq]
  have hb := measure_iUnion_le (μ:=P) (fun i : Fin n ↦ s.obs i ⁻¹' Iic (K/r n))
  simp_rw [hp,tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hb
  exact (ENNReal.toReal_mono (by simp [ENNReal.mul_ne_top,measure_ne_top]) hb).trans_eq
    (by rw [ENNReal.toReal_mul,ENNReal.toReal_natCast,measureReal_def])

theorem regular_clearance (h : EdgeLaw ν c α) (h2 : 2 < α)
    (s : IIDSample P ν) (K : ℝ) (hK : 0 < K) :
    Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n, s.obs i ω ≤ K/regularRate n})
      atTop (𝓝 0) := by
  apply clearance h s regularRate regularRate_atTop K hK
  have hl := ((tendsto_rpow_neg_atTop (show 0 < α/2-1 by linarith)).comp
    tendsto_natCast_atTop_atTop).const_mul (K^α)
  rw [mul_zero] at hl
  refine hl.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  unfold regularRate
  rw [Real.div_rpow hK.le (Real.sqrt_nonneg _),Real.sqrt_eq_rpow,
    ← Real.rpow_mul hn'.le]
  simp only [Function.comp_apply,div_eq_mul_inv,← Real.rpow_neg hn'.le]
  rw [show -(α*2⁻¹-1) = 1 + -(1*2⁻¹*α) by ring,Real.rpow_add hn',Real.rpow_one]
  ring

theorem critical_clearance (h : EdgeLaw ν c 2) (s : IIDSample P ν)
    (K : ℝ) (hK : 0 < K) :
    Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n, s.obs i ω ≤ K/criticalRate n})
      atTop (𝓝 0) := by
  apply clearance h s criticalRate criticalRate_atTop K hK
  have hl := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hh := hl.const_mul (K^2)
  rw [mul_zero] at hh
  refine hh.congr' ?_
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hp : 0 < (n:ℝ)*Real.log n := mul_pos (by linarith) (Real.log_pos hn')
  unfold criticalRate
  rw [show (2:ℝ) = (2:ℕ) by norm_num,Real.rpow_natCast,div_pow,Real.sq_sqrt hp.le]
  simp only [Pi.inv_apply,Function.comp_apply]
  field_simp [show (n:ℝ) ≠ 0 by positivity,(Real.log_pos hn').ne']

/-- The generic inverse-distance shift is controlled by the relative
clearance and the empirical inverse-square sum. -/
theorem shift_error {d z δ : ℝ} (hd : 0 < d) (hδ : 0 ≤ δ) (hδ2 : δ ≤ 1/2)
    (hz : |z| ≤ δ*d) :
    |(d*(d+z))⁻¹-(d⁻¹)^2| ≤ 2*δ*(d⁻¹)^2 := by
  have hf : d/2 ≤ d+z := by nlinarith [neg_abs_le z,mul_le_mul_of_nonneg_right hδ2 hd.le]
  have hfp : 0 < d+z := (by positivity : 0<d/2).trans_le hf
  have he : (d*(d+z))⁻¹-(d⁻¹)^2 = (-z/(d+z))*(d⁻¹)^2 := by
    field_simp [hd.ne',hfp.ne']
    ring
  rw [he,abs_mul,abs_div,abs_neg,abs_of_pos hfp,abs_of_nonneg (sq_nonneg d⁻¹)]
  apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
  apply (div_le_iff₀ hfp).mpr
  exact hz.trans (by nlinarith [mul_le_mul_of_nonneg_left hf (show 0 ≤ 2*δ by positivity)])

theorem score_shift (s : IIDSample P ν) (r : ℝ) (hr : 0 < r)
    (n : ℕ) (v : ℝ) (ω : Ω) (hd : ∀ i ∈ Finset.range n, 0 < s.obs i ω)
    (hf : ∀ i ∈ Finset.range n, 0 < s.obs i ω+v/r) :
    score ν α r n (fun i ↦ s.obs i ω) v -
      score ν α r n (fun i ↦ s.obs i ω) 0 =
      -v*((α-1)*(∑ i ∈ Finset.range n, (s.obs i ω*(s.obs i ω+v/r))⁻¹)/r^2) := by
  unfold score
  have he : (α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+v)⁻¹) -
      (α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+0)⁻¹) =
      (α-1)*(∑ i ∈ Finset.range n, ((r*s.obs i ω+v)⁻¹-(r*s.obs i ω+0)⁻¹)) := by
    rw [Finset.sum_sub_distrib,mul_sub]
  rw [show (α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+v)⁻¹) -
      (α-1)*(n:ℝ)/r*(∫ x,x⁻¹ ∂ν) -
      ((α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+0)⁻¹) -
      (α-1)*(n:ℝ)/r*(∫ x,x⁻¹ ∂ν)) =
      (α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+v)⁻¹) -
      (α-1)*(∑ i ∈ Finset.range n,(r*s.obs i ω+0)⁻¹) by ring,he]
  have hs : ∑ i ∈ Finset.range n, ((r*s.obs i ω+v)⁻¹-(r*s.obs i ω+0)⁻¹) =
      (-v/r^2)*∑ i ∈ Finset.range n, (s.obs i ω*(s.obs i ω+v/r))⁻¹ := by
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    have hp : 0 < r*s.obs i ω+v := by
      have hh := mul_pos hr (hf i hi)
      rw [mul_add,show r*(v/r)=v by field_simp] at hh
      exact hh
    field_simp [hr.ne', (hd i hi).ne', (hf i hi).ne', hp.ne']
    ring
  rw [hs]
  ring


/-- The empirical inverse-square LLN at truth and clearance suffice for
the shift correction, without any third inverse moment. -/
theorem local_drift (hα : 1 < α) (s : IIDSample P ν) (v : ℝ)
    (r : ℕ → ℝ) (hrpos : ∀ᶠ n in atTop, 0 < r n)
    (I : ℝ) (hI : 0 ≤ I)
    (hLLN : TendstoInMeasure P (fun n ω ↦ (α-1)*(∑ i ∈ Finset.range n,
      (s.obs i ω)⁻¹^2)/(r n)^2) atTop (fun _ ↦ I))
    (hfeas : ∀ K > 0, Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n,
      s.obs i ω ≤ K/r n}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ score ν α (r n) n (fun i ↦ s.obs i ω) v -
      score ν α (r n) n (fun i ↦ s.obs i ω) 0 + v*I) atTop 0 := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let δ := min (1/2:ℝ) (ε/(8*(|v|+1)*(I+1)))
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδ2 : δ ≤ 1/2 := min_le_left _ _
  have hδε : δ ≤ ε/(8*(|v|+1)*(I+1)) := min_le_right _ _
  let K := (|v|+1)/δ
  have hK : 0 < K := by dsimp [K]; positivity
  let A (n : ℕ) (ω : Ω) := (α-1)*(∑ i ∈ Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2
  let E (n : ℕ) := {ω | δ ≤ |A n ω-I|}
  let F (n : ℕ) := {ω | ∃ i : Fin n, s.obs i ω ≤ K/r n}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) := by
    simpa only [Real.norm_eq_abs,E,A] using
      (tendstoInMeasure_iff_measureReal_norm.mp hLLN δ hδ)
  have hF := hfeas K hK
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [hrpos] with n hr
    have hsub : {ω | ε ≤ ‖score ν α (r n) n (fun i ↦ s.obs i ω) v -
      score ν α (r n) n (fun i ↦ s.obs i ω) 0 + v*I - (0:ℝ)‖} ⊆ E n ∪ F n := by
      intro ω hb
      by_contra hc
      have hA : |A n ω-I| < δ := lt_of_not_ge (fun h ↦ hc (Or.inl h))
      have hF' (i : ℕ) (hi : i ∈ Finset.range n) : K/r n < s.obs i ω := by
        by_contra! hle
        apply hc
        exact Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,hle⟩
      have hd (i : ℕ) (hi : i ∈ Finset.range n) : 0 < s.obs i ω :=
        (div_pos hK hr).trans (hF' i hi)
      have hh (i : ℕ) (hi : i ∈ Finset.range n) : |v/r n| ≤ δ*s.obs i ω := by
        rw [abs_div,abs_of_pos hr]
        have he : δ*K = |v|+1 := by dsimp [K]; field_simp
        have hm := mul_lt_mul_of_pos_left (hF' i hi) hδ
        rw [← mul_div_assoc,he] at hm
        exact (div_le_div_of_nonneg_right (by linarith : |v| ≤ |v|+1) hr.le).trans hm.le
      have hf (i : ℕ) (hi : i ∈ Finset.range n) : 0 < s.obs i ω+v/r n := by
        nlinarith [hh i hi,neg_abs_le (v/r n),hd i hi,mul_le_mul_of_nonneg_right hδ2 (hd i hi).le]
      let B := (α-1)*(∑ i ∈ Finset.range n,(s.obs i ω*(s.obs i ω+v/r n))⁻¹)/(r n)^2
      have hB : |B-A n ω| ≤ 2*δ*A n ω := by
        unfold B A
        rw [← sub_div,abs_div,abs_of_nonneg (sq_nonneg (r n)),← mul_sub,abs_mul,
          abs_of_pos (sub_pos.mpr hα),← Finset.sum_sub_distrib]
        have hsum := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
            (fun i ↦ (s.obs i ω*(s.obs i ω+v/r n))⁻¹-(s.obs i ω)⁻¹^2)).trans
          (Finset.sum_le_sum (fun i hi ↦ shift_error (hd i hi) hδ.le hδ2 (hh i hi)))
        have hmul := mul_le_mul_of_nonneg_left hsum (sub_nonneg.mpr hα.le)
        apply (div_le_div_of_nonneg_right hmul (sq_nonneg (r n))).trans_eq
        rw [← Finset.mul_sum]
        ring
      have hAu : A n ω ≤ I+δ := by linarith [(abs_lt.mp hA).2]
      have hBI : |B-I| ≤ 2*δ*(I+1) := by
        calc
          _ ≤ |B-A n ω|+|A n ω-I| := by
            rw [show B-I=(B-A n ω)+(A n ω-I) by ring]
            exact abs_add_le _ _
          _ ≤ _ := by nlinarith [hB,hA.le,
            mul_le_mul_of_nonneg_left hAu (show 0 ≤ 2*δ by positivity),
            mul_le_mul_of_nonneg_left hδ2 (show 0 ≤ 2*δ by positivity)]
      change ε ≤ ‖score ν α (r n) n (fun i ↦ s.obs i ω) v -
        score ν α (r n) n (fun i ↦ s.obs i ω) 0 + v*I - (0:ℝ)‖ at hb
      rw [sub_zero, score_shift s (α:=α) (r n) hr n v ω hd hf] at hb
      change ε ≤ ‖-v*B+v*I‖ at hb
      rw [show -v*B+v*I= -v*(B-I) by ring,Real.norm_eq_abs,abs_mul,abs_neg] at hb
      have hbound := mul_le_mul_of_nonneg_left hBI (abs_nonneg v)
      have hs := (le_div_iff₀ (show 0 < 8*(|v|+1)*(I+1) by positivity)).mp hδε
      have hh' : |v| *(2*δ*(I+1)) < ε := by
        nlinarith [mul_nonneg hδ.le (show 0 ≤ I+1 by linarith)]
      linarith
    exact (measureReal_mono hsub).trans (measureReal_union_le _ _)

/-- The ordinary iid CLT for the centered inverse-distance component. -/
theorem regular_truth_clt (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h2 : 2 < α) (s : IIDSample P ν) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ score ν α (Real.sqrt n) n (fun i ↦ s.obs i ω) 0)
      atTop id (fun _ ↦ P) (gaussianReal 0 (Var[fun x ↦ (α-1)*x⁻¹; ν]).toNNReal) := by
  let f := fun x : ℝ ↦ (α-1)*x⁻¹
  let X := fun (i : ℕ) ω ↦ f (s.obs i ω)
  have hf : Measurable f := by unfold f; fun_prop
  have hi := inverse_moment_integrable h hp 2 (by simpa using h2)
  have hmem : MemLp (fun x : ℝ ↦ x⁻¹) 2 ν := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).2
    exact hi
  have hX := (s.law 0).memLp_fun_comp (hmem.const_mul (α-1))
  have hind : iIndepFun X P := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have hid : ∀ i, IdentDistrib (X i) (X 0) P P := fun i ↦ (s.identDistrib i 0).comp hf
  have hvar : Var[X 0;P] = Var[f;ν] := by
    have hh := variance_map hf.aemeasurable (s.law 0).aemeasurable
    rw [(s.law 0).map_eq] at hh
    exact hh.symm
  have hmean : (∫ ω, X 0 ω ∂P) = (α-1)*(∫ x, x⁻¹ ∂ν) := by
    change (∫ ω, (f ∘ s.obs 0) ω ∂P) = _
    rw [(s.law 0).integral_comp hf.aestronglyMeasurable]
    unfold f
    rw [integral_const_mul]
  have hl := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (show HasLaw id (gaussianReal 0 (Var[X 0;P]).toNNReal)
        (gaussianReal 0 (Var[f;ν]).toNNReal) from
      ⟨by fun_prop,by rw [Measure.map_id,hvar]⟩)
    hX hind hid
  apply hl.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun ω ↦ by
    rw [hmean]
    unfold score X f
    simp_rw [add_zero,mul_inv,← Finset.mul_sum]
    ring

theorem regular_square_lln (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h2 : 2 < α) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (α-1)*(∑ i ∈ Finset.range n,
      (s.obs i ω)⁻¹^2)/(regularRate n)^2) atTop
      (fun _ ↦ (α-1)*(∫ x,x⁻¹^2 ∂ν)) := by
  let f := fun x : ℝ ↦ (α-1)*x⁻¹^2
  have hf : Measurable f := by unfold f; fun_prop
  have hi : Integrable f ν := (inverse_moment_integrable h hp 2 (by simpa using h2)).const_mul _
  have hl := s.empiricalMean_tendsto_ae hf hi
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    apply AEMeasurable.aestronglyMeasurable
    exact ((Finset.aemeasurable_fun_sum _ (fun i _ ↦
      ((measurable_inv.pow_const 2).comp_aemeasurable (s.law i).aemeasurable))).const_mul _).div_const _
  filter_upwards [hl] with ω hw
  rw [show (∫ x,f x ∂ν)=(α-1)*(∫ x,x⁻¹^2 ∂ν) by unfold f; rw [integral_const_mul]] at hw
  apply hw.congr
  intro n
  unfold empiricalMean f regularRate
  rw [Real.sq_sqrt (Nat.cast_nonneg _)]
  simp only [smul_eq_mul,Fin.sum_univ_eq_sum_range,← Finset.mul_sum]
  ring


/-- Uniform relative density bounds on a sufficiently small positive interval. -/
theorem density_ratio_near (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (η : ℝ) (hη : 0 < η) :
    ∃ δ > 0, (ν.restrict (Ioc 0 δ) =
        (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d))) ∧
      ∀ d ∈ Ioc 0 δ, (1-η)*c*α*d^(α-1) ≤ p d ∧
        p d ≤ (1+η)*c*α*d^(α-1) := by
  obtain ⟨D,hD,hm⟩ := hp.local_density
  have he := hp.asymptotic.eventually (Ioo_mem_nhds (show 1-η<1 by linarith)
    (show (1:ℝ)<1+η by linarith))
  obtain ⟨δ,hδ,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp he
  let e := min D δ
  refine ⟨e,lt_min hD hδ,?_,?_⟩
  · have hset : Ioc 0 e ∩ Ioc 0 D = Ioc 0 e :=
      inter_eq_left.mpr (Ioc_subset_Ioc_right (min_le_left _ _))
    have hr := congrArg (fun μ : Measure ℝ ↦ μ.restrict (Ioc 0 e)) hm
    rw [Measure.restrict_restrict measurableSet_Ioc,restrict_withDensity measurableSet_Ioc,
      Measure.restrict_restrict measurableSet_Ioc,hset] at hr
    exact hr
  · intro d hd
    have hh := hsub (show d ∈ Ioc 0 δ from ⟨hd.1,hd.2.trans (min_le_right _ _)⟩)
    have hpos := mul_pos (mul_pos h.coefficient_pos h.exponent_pos)
      (Real.rpow_pos_of_pos hd.1 (α-1))
    constructor
    · have hh' := (lt_div_iff₀ hpos).mp hh.1
      linarith
    · have hh' := (div_lt_iff₀ hpos).mp hh.2
      linarith

theorem critical_local_second_bounds {p : ℝ → ℝ} (hp : EdgeDensity ν c 2 p)
    {δ a η : ℝ} (ha : 0 < a) (had : a ≤ δ)
    (hm : ν.restrict (Ioc 0 δ) =
      (volume.restrict (Ioc 0 δ)).withDensity (fun d ↦ ENNReal.ofReal (p d)))
    (hb : ∀ d ∈ Ioc 0 δ, (1-η)*c*2*d^((2:ℝ)-1) ≤ p d ∧
      p d ≤ (1+η)*c*2*d^((2:ℝ)-1)) :
    (1-η)*c*2*(Real.log δ-Real.log a) ≤ (∫ x in Ioc a δ,x⁻¹^2 ∂ν) ∧
      (∫ x in Ioc a δ,x⁻¹^2 ∂ν) ≤ (1+η)*c*2*(Real.log δ-Real.log a) := by
  rw [density_inverse_identity hp.measurable hp.nonnegative ha.le hm]
  have hpmeas := hp.measurable
  have hi : IntegrableOn (fun x : ℝ ↦ x⁻¹) (Ioc a δ) :=
    (by
      have hi := (intervalIntegral.intervalIntegrable_rpow (μ:=volume) (a:=a) (b:=δ) (r:=(-1:ℝ))
        (Or.inr (by rw [uIcc_of_le had]; exact fun hz ↦ ha.not_ge hz.1))).1
      simpa only [Real.rpow_neg_one] using hi)
  have hpoint (x : ℝ) (hx : x ∈ Ioc a δ) :
      (1-η)*c*2*x⁻¹ ≤ p x*x⁻¹^2 ∧ p x*x⁻¹^2 ≤ (1+η)*c*2*x⁻¹ := by
    have hx0 := ha.trans hx.1
    have hh := hb x ⟨hx0,hx.2⟩
    norm_num [Real.rpow_one] at hh
    have he : x*x⁻¹^2=x⁻¹ := by field_simp
    constructor
    · have hl := mul_le_mul_of_nonneg_right hh.1 (sq_nonneg x⁻¹)
      rw [mul_assoc ((1-η)*c*2),he] at hl
      exact hl
    · have hu := mul_le_mul_of_nonneg_right hh.2 (sq_nonneg x⁻¹)
      rw [mul_assoc ((1+η)*c*2),he] at hu
      exact hu
  have hpi : IntegrableOn (fun x : ℝ ↦ p x*x⁻¹^2) (Ioc a δ) := by
    apply (hi.const_mul ((1+η)*c*2)).mono (by fun_prop)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    have hnon : 0 ≤ p x*x⁻¹^2 := mul_nonneg (hp.nonnegative _) (sq_nonneg _)
    rw [Real.norm_of_nonneg hnon,Real.norm_eq_abs]
    exact (hpoint x hx).2.trans (le_abs_self _)
  have hlog (K : ℝ) : (∫ x in Ioc a δ,K*x⁻¹) = K*(Real.log δ-Real.log a) := by
    rw [← intervalIntegral.integral_of_le had,intervalIntegral.integral_const_mul,
      integral_inv_of_pos ha (ha.trans_le had),Real.log_div (ha.trans_le had).ne' ha.ne']
  rw [← hlog ((1-η)*c*2),← hlog ((1+η)*c*2)]
  constructor
  · apply integral_mono_ae (hi.const_mul _) hpi
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    exact (hpoint x hx).1
  · apply integral_mono_ae hpi (hi.const_mul _)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    exact (hpoint x hx).2

theorem critical_tail_second_split {a δ : ℝ} (ha : 0 < a) (had : a ≤ δ) :
    (∫ x, (tailInverse a x)^2 ∂ν) =
      (∫ x in Ioc a δ,x⁻¹^2 ∂ν) + ∫ x in Ioi δ,x⁻¹^2 ∂ν := by
  have he : (fun x ↦ (tailInverse a x)^2) =
      (Ioi a).indicator (fun x : ℝ ↦ x⁻¹^2) := by
    funext x
    by_cases hx : x ∈ Ioi a <;> simp [tailInverse,hx]
  rw [he,integral_indicator measurableSet_Ioi,← Ioc_union_Ioi_eq_Ioi had,setIntegral_union]
  · exact disjoint_left.mpr fun x hx hy ↦ not_lt_of_ge hx.2 hy
  · exact measurableSet_Ioi
  · exact (inverse_above_integrable a ha 2).mono_set fun x hx ↦ hx.1
  · exact inverse_above_integrable δ (ha.trans_le had) 2

/-- The asymptotic logarithmic second moment, with the CDF coefficient. -/
theorem critical_second_limit (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (fun n : ℕ ↦ (∫ x,(tailInverse (criticalCutoff n) x)^2 ∂ν)/Real.log n)
      atTop (𝓝 c) := by
  have hc := h.coefficient_pos
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  rw [Metric.tendsto_nhds]
  intro ε hε
  let η := ε/(2*c)
  have hη : 0 < η := by dsimp [η]; positivity
  have hηc : η*c=ε/2 := by dsimp [η]; field_simp
  obtain ⟨δ,hδ,hm,hb⟩ := density_ratio_near h hp η hη
  let F := ∫ x in Ioi δ,x⁻¹^2 ∂ν
  have hlogδ := hlog.inv_tendsto_atTop.const_mul (2*Real.log δ)
  have hrat := hlogδ.add criticalCutoff_log_ratio
  rw [mul_zero,zero_add] at hrat
  have hbase : Tendsto (fun n : ℕ ↦ 2*(Real.log δ-Real.log (criticalCutoff n))/Real.log n)
      atTop (𝓝 1) := by
    refine hrat.congr fun n ↦ ?_
    simp only [Pi.inv_apply,Function.comp_apply]
    ring
  have hlo := hbase.const_mul ((1-η)*c)
  have hhi := (hbase.const_mul ((1+η)*c)).add (hlog.inv_tendsto_atTop.const_mul F)
  simp only [mul_one,mul_zero,add_zero] at hlo hhi
  have hlo' : c-ε < (1-η)*c := by nlinarith
  have hhi' : (1+η)*c < c+ε := by nlinarith
  filter_upwards [hlo.eventually (Ioi_mem_nhds hlo'),hhi.eventually (Iio_mem_nhds hhi'),
    criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds hδ),
    eventually_ge_atTop (2:ℕ)] with n hnlo hnhi hnδ hn2
  have hln : 0 < Real.log n := Real.log_pos (by exact_mod_cast (show 1<n by omega))
  have hbnd := critical_local_second_bounds hp (criticalCutoff_pos n) hnδ.le hm hb
  have hf : 0 ≤ F := integral_nonneg fun _ ↦ sq_nonneg _
  rw [Real.dist_eq,abs_lt,critical_tail_second_split (criticalCutoff_pos n) hnδ.le]
  change -(ε) < ((∫ x in Ioc (criticalCutoff n) δ,x⁻¹^2 ∂ν)+F)/Real.log n-c ∧
    ((∫ x in Ioc (criticalCutoff n) δ,x⁻¹^2 ∂ν)+F)/Real.log n-c < ε
  have hlow := div_le_div_of_nonneg_right (hbnd.1.trans (le_add_of_nonneg_right hf)) hln.le
  have hupp := div_le_div_of_nonneg_right (add_le_add hbnd.2 (show F ≤ F from le_rfl)) hln.le
  have hnlo' : c-ε < (1-η)*c*(2*(Real.log δ-Real.log (criticalCutoff n))/Real.log n) := hnlo
  have hnhi' : (1+η)*c*(2*(Real.log δ-Real.log (criticalCutoff n))/Real.log n)+
      F*(Real.log n)⁻¹ < c+ε := hnhi
  ring_nf at hnlo' hnhi' hlow hupp ⊢
  constructor <;> linarith only [hnlo',hnhi',hlow,hupp]


noncomputable def truncatedMean (ν : Measure ℝ) (n : ℕ) : ℝ :=
  ∫ x, tailInverse (criticalCutoff n) x ∂ν

theorem critical_mean_limit (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (truncatedMean ν) atTop (𝓝 (∫ x,x⁻¹ ∂ν)) := by
  have hi : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    simpa using inverse_moment_integrable h hp 1 (by norm_num)
  unfold truncatedMean
  apply tendsto_integral_filter_of_dominated_convergence (fun x : ℝ ↦ x⁻¹)
  · exact Eventually.of_forall fun n ↦ (measurable_tailInverse _).aestronglyMeasurable
  · exact Eventually.of_forall fun n ↦ by
      filter_upwards [h.distance_pos] with x hx
      by_cases hx' : x ∈ Ioi (criticalCutoff n)
      · simp [tailInverse,indicator_of_mem hx',Real.norm_of_nonneg (inv_nonneg.mpr hx.le)]
      · simp [tailInverse,indicator_of_notMem hx',inv_nonneg.mpr hx.le]
  · exact hi
  · filter_upwards [h.distance_pos] with x hx
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds hx)] with n hn
    exact (indicator_of_mem (show x ∈ Ioi (criticalCutoff n) from hn) _).symm

theorem critical_cutoff_failure (h : EdgeLaw ν c 2) (s : IIDSample P ν) :
    Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n, s.obs i ω ≤ criticalCutoff n}) atTop (𝓝 0) := by
  let r (n : ℕ) := (criticalCutoff n)⁻¹
  have hcut : Tendsto criticalCutoff atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨criticalCutoff_tendsto_zero,Eventually.of_forall criticalCutoff_pos⟩
  have hr : Tendsto r atTop atTop := hcut.inv_tendsto_nhdsGT_zero
  have hsmall : Tendsto (fun n : ℕ ↦ (n:ℝ)*(1/r n)^(2:ℝ)) atTop (𝓝 0) := by
    simpa only [r,one_div,inv_inv,show (2:ℝ)=(2:ℕ) by norm_num,Real.rpow_natCast] using criticalCutoff_rare
  simpa only [r,one_div,inv_inv] using clearance h s r hr 1 one_pos hsmall

/-- The centering mass omitted by truncation is small even after
multiplying by n/r. -/
theorem critical_centering (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*((∫ x,x⁻¹ ∂ν)-truncatedMean ν n)/criticalRate n)
      atTop (𝓝 0) := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  have hc := h.coefficient_pos
  have hi : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    simpa using inverse_moment_integrable h hp 1 (by norm_num)
  have hlocal (b : ℝ) (hb : 0 < b) (hbδ : b ≤ δ) :
      (∫ x,x⁻¹ ∂ν)-(∫ x,tailInverse b x ∂ν) = ∫ x in Ioc 0 b,x⁻¹ ∂ν := by
    have he : (fun x ↦ tailInverse b x) = (Ioi b).indicator (fun x : ℝ ↦ x⁻¹) := rfl
    rw [he,integral_indicator measurableSet_Ioi]
    have hs : (∫ x in Ioc 0 b,x⁻¹ ∂ν)+(∫ x in Ioi b,x⁻¹ ∂ν) = ∫ x,x⁻¹ ∂ν := by
      have hd : Disjoint (Ioc (0:ℝ) b) (Ioi b) :=
        disjoint_left.mpr fun x hx hy ↦ not_lt_of_ge hx.2 hy
      rw [← setIntegral_union hd measurableSet_Ioi hi.integrableOn hi.integrableOn,
        Ioc_union_Ioi_eq_Ioi hb.le]
      exact (integral_eq_setIntegral h.distance_pos _).symm
    linarith
  have hnear (b : ℝ) (hb : 0 < b) (hbδ : b ≤ δ) :
      0 ≤ (∫ x in Ioc 0 b,x⁻¹ ∂ν) ∧ (∫ x in Ioc 0 b,x⁻¹ ∂ν) ≤ 4*c*b := by
    have hres : ν.restrict (Ioc 0 b) =
        (volume.restrict (Ioc 0 b)).withDensity (fun d ↦ ENNReal.ofReal (p d)) := by
      have hsub : Ioc 0 b ⊆ Ioc 0 δ := Ioc_subset_Ioc_right hbδ
      have hh := congrArg (fun μ : Measure ℝ ↦ μ.restrict (Ioc 0 b)) hm
      rw [restrict_withDensity measurableSet_Ioc,Measure.restrict_restrict_of_subset hsub,
        Measure.restrict_restrict_of_subset hsub] at hh
      exact hh
    have hmeas := hp.measurable
    have hval : (∫ x in Ioc 0 b,x⁻¹ ∂ν) = ∫ x in Ioc 0 b,p x*x⁻¹ := by
      simpa only [pow_one] using density_inverse_identity hmeas hp.nonnegative le_rfl hres 1
    rw [hval]
    have hpt : ∀ᵐ x ∂volume.restrict (Ioc 0 b), 0 ≤ p x*x⁻¹ ∧ p x*x⁻¹ ≤ 4*c := by
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      have hp' := hbound x ⟨hx.1,hx.2.trans hbδ⟩
      norm_num [Real.rpow_one] at hp'
      refine ⟨mul_nonneg (hp.nonnegative _) (inv_nonneg.mpr hx.1.le),?_⟩
      have hh := mul_le_mul_of_nonneg_right hp' (inv_nonneg.mpr hx.1.le)
      rw [mul_assoc, mul_inv_cancel₀ hx.1.ne',mul_one] at hh
      linarith
    have hf : IntegrableOn (fun x ↦ p x*x⁻¹) (Ioc 0 b) := by
      apply (integrable_const (4*c)).mono (by fun_prop)
      filter_upwards [hpt] with x hx
      rw [Real.norm_of_nonneg hx.1,Real.norm_of_nonneg (by positivity : 0 ≤ 4*c)]
      exact hx.2
    refine ⟨integral_nonneg_of_ae (hpt.mono fun _ hx ↦ hx.1),?_⟩
    calc
      _ ≤ ∫ _ in Ioc 0 b,(4*c) := integral_mono_ae hf (integrable_const _) (hpt.mono fun _ hx ↦ hx.2)
      _ = _ := by rw [integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,
        Real.volume_Ioc,sub_zero,ENNReal.toReal_ofReal hb.le]; ring
  have hlim := critical_centering_error.const_mul (2*c)
  rw [mul_zero] at hlim
  have hupper : Tendsto (fun n : ℕ ↦ (n:ℝ)*4*c*criticalCutoff n/criticalRate n)
      atTop (𝓝 0) := by
    refine hlim.congr fun n ↦ ?_
    ring
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hupper
  · filter_upwards [criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds hδ)] with n hn
    unfold truncatedMean
    rw [hlocal _ (criticalCutoff_pos n) hn.le]
    exact div_nonneg (mul_nonneg (Nat.cast_nonneg _) (hnear _ (criticalCutoff_pos n) hn.le).1)
      (Real.sqrt_nonneg _)
  · filter_upwards [criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds hδ)] with n hn
    unfold truncatedMean
    rw [hlocal _ (criticalCutoff_pos n) hn.le]
    have hb := (hnear _ (criticalCutoff_pos n) hn.le).2
    exact (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hb (Nat.cast_nonneg _))
      (Real.sqrt_nonneg _)).trans_eq (by unfold criticalRate; ring)


noncomputable def criticalRow (ν : Measure ℝ) (c : ℝ) (n : ℕ) (x : ℝ) : ℝ :=
  (tailInverse (criticalCutoff n) x - truncatedMean ν n) /
    (Real.sqrt (Real.log n)*Real.sqrt c)

theorem criticalRow_measurable (n : ℕ) :
    Measurable (criticalRow ν c n) :=
  ((measurable_tailInverse _).sub_const _).div_const _

theorem criticalRow_memLp (n : ℕ) : MemLp (criticalRow ν c n) 2 ν := by
  have hh := ((tailInverse_memLp (criticalCutoff_pos n) ν).sub
    (memLp_const (truncatedMean ν n))).const_mul (Real.sqrt (Real.log n)*Real.sqrt c)⁻¹
  refine MemLp.ae_eq (ae_of_all _ fun x ↦ ?_) hh
  simp only [criticalRow,Pi.sub_apply,div_eq_mul_inv]
  ring

theorem criticalRow_mean (n : ℕ) : (∫ x, criticalRow ν c n x ∂ν) = 0 := by
  unfold criticalRow
  rw [integral_div,integral_sub ((tailInverse_memLp (criticalCutoff_pos n) ν).integrable one_le_two)
    (integrable_const _),integral_const]
  simp [truncatedMean]

theorem criticalRow_second_limit (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) :
    Tendsto (fun n ↦ ∫ x,(criticalRow ν c n x)^2 ∂ν) atTop (𝓝 1) := by
  have hc := h.coefficient_pos
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hsmall := ((critical_mean_limit h hp).pow 2).mul hlog.inv_tendsto_atTop
  rw [mul_zero] at hsmall
  have hl := ((critical_second_limit h hp).sub hsmall).div_const c
  rw [sub_zero,div_self hc.ne'] at hl
  refine hl.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1<n by omega)
  have hln := Real.log_pos hn'
  let m := truncatedMean ν n
  let f := tailInverse (criticalCutoff n)
  have hf := tailInverse_memLp (criticalCutoff_pos n) ν
  have hf2 := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hf
  have hf1 := hf.integrable one_le_two
  change ((∫ x,f x^2 ∂ν)/Real.log n - m^2*(Real.log n)⁻¹)/c =
    ∫ x,((f x-m)/(Real.sqrt (Real.log n)*Real.sqrt c))^2 ∂ν
  simp_rw [div_pow,mul_pow,Real.sq_sqrt hln.le,Real.sq_sqrt hc.le,
    show ∀ x, (f x-m)^2=f x^2-2*m*f x+m^2 by intro; ring]
  rw [integral_div,integral_add (f := fun x ↦ f x^2-2*m*f x) (hf2.sub (hf1.const_mul _)) (integrable_const _),
    integral_sub hf2 (hf1.const_mul _),integral_const_mul,integral_const]
  change _ = ((∫ x,f x^2 ∂ν)-2*m*m+_)/_
  simp only [probReal_univ,smul_eq_mul,one_mul]
  ring

theorem critical_truncated_clt (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) :
    TendstoInDistribution (fun n ω ↦ Uniform.scale n *
      ∑ i ∈ Finset.range n,criticalRow ν c n (s.obs i ω)) atTop id (fun _ ↦ P)
      (gaussianReal 0 1) := by
  let Y := fun n i ω ↦ criticalRow ν c n (s.obs i ω)
  have hc := h.coefficient_pos
  let K := |∫ x,x⁻¹ ∂ν|+1
  have hK : 0 < K := by dsimp [K]; positivity
  have hbound : ∀ᶠ n in atTop, ∀ x : ℝ,
      |Uniform.scale n * criticalRow ν c n x| ≤
        ((criticalCutoff n)⁻¹/criticalRate n+K/criticalRate n)/Real.sqrt c := by
    have hmean := (critical_mean_limit h hp).abs
    filter_upwards [hmean.eventually (Iio_mem_nhds (show |∫ x,x⁻¹ ∂ν|<K by dsimp [K]; linarith)),
      eventually_ge_atTop (2:ℕ)] with n hm hn x
    have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
    have hn0 : 0 < (n:ℝ) := by linarith
    have hln := Real.log_pos hn'
    have hr : 0 < criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hln)
    have ht := tailInverse_bounds (criticalCutoff_pos n) x
    have he : Uniform.scale n*criticalRow ν c n x =
        (tailInverse (criticalCutoff n) x-truncatedMean ν n)/(criticalRate n*Real.sqrt c) := by
      unfold Uniform.scale criticalRow criticalRate
      rw [Real.sqrt_mul hn0.le]
      ring
    rw [he,abs_div,abs_of_pos (mul_pos hr (Real.sqrt_pos.mpr hc))]
    rw [← add_div,div_div]
    apply div_le_div_of_nonneg_right _ (mul_nonneg hr.le (Real.sqrt_nonneg _))
    exact (abs_sub _ _).trans (by rw [abs_of_nonneg ht.1]; linarith [ht.2])
  apply bounded_row_scalar_clt Y
    (fun n ↦ s.independent.comp (fun _ ↦ criticalRow ν c n) (fun _ ↦ criticalRow_measurable n))
    (fun n i ↦ (s.identDistrib i 0).comp (criticalRow_measurable n))
    (fun n ↦ (s.law 0).memLp_fun_comp (criticalRow_memLp n))
    _ _ (fun n ↦ ((criticalCutoff n)⁻¹/criticalRate n+K/criticalRate n)/Real.sqrt c) _ _
  · intro n
    exact ((s.law 0).integral_comp (criticalRow_measurable n).aestronglyMeasurable).trans
      (criticalRow_mean n)
  · refine (criticalRow_second_limit h hp).congr fun n ↦ ?_
    exact ((s.law 0).integral_comp ((criticalRow_measurable n).pow_const 2).aestronglyMeasurable).symm
  · have hh := (criticalCutoff_normalized_bound.add
      (criticalRate_atTop.inv_tendsto_atTop.const_mul K)).div_const (Real.sqrt c)
    simpa [div_eq_mul_inv] using hh
  · filter_upwards [hbound] with n hn ω
    exact hn _

theorem critical_truth_clt (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) :
    TendstoInDistribution (fun n ω ↦ score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0)
      atTop id (fun _ ↦ P) (gaussianReal 0 c.toNNReal) := by
  have hc := h.coefficient_pos
  let g := fun x : ℝ ↦ Real.sqrt c*x
  have hg : Continuous g := by unfold g; fun_prop
  have hclt := (critical_truncated_clt h hp s).continuous_comp hg
  have hmap : (gaussianReal 0 1).map g = gaussianReal 0 c.toNNReal := by
    unfold g
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.sq_sqrt hc.le,Real.coe_toNNReal _ hc.le]
  have hl : TendstoInDistribution (fun n ω ↦ g (Uniform.scale n *
      ∑ i ∈ Finset.range n,criticalRow ν c n (s.obs i ω))) atTop id (fun _ ↦ P)
      (gaussianReal 0 c.toNNReal) := by
    refine ⟨hclt.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using hclt.tendsto
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ hl
  · rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have he := (critical_centering h hp).norm.eventually (Iio_mem_nhds (by simpa using hε))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (critical_cutoff_failure h s)
    · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [he,eventually_ge_atTop (2:ℕ)] with n hn hn2
      have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
      have hn0 : 0 < (n:ℝ) := by linarith
      have hln := Real.log_pos hn'
      have hr : 0 < criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hln)
      refine measureReal_mono ?_ (measure_ne_top _ _)
      intro ω hw
      by_contra! hclear
      have htr (i : ℕ) (hi : i ∈ Finset.range n) :
          tailInverse (criticalCutoff n) (s.obs i ω) = (s.obs i ω)⁻¹ :=
        indicator_of_mem (show s.obs i ω ∈ Ioi (criticalCutoff n) from
          lt_of_not_ge (fun hb ↦ hclear ⟨⟨i,Finset.mem_range.mp hi⟩,hb⟩)) _
      have hz : g (Uniform.scale n * ∑ i ∈ Finset.range n,criticalRow ν c n (s.obs i ω)) =
          ((∑ i ∈ Finset.range n,(s.obs i ω)⁻¹)-(n:ℝ)*truncatedMean ν n)/criticalRate n := by
        unfold g Uniform.scale criticalRow
        rw [← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        rw [show (∑ i ∈ Finset.range n,tailInverse (criticalCutoff n) (s.obs i ω)) =
          ∑ i ∈ Finset.range n,(s.obs i ω)⁻¹ from Finset.sum_congr rfl htr]
        unfold criticalRate
        rw [Real.sqrt_mul hn0.le]
        field_simp [(Real.sqrt_pos.mpr hc).ne', (Real.sqrt_pos.mpr hln).ne',
          (Real.sqrt_pos.mpr hn0).ne']
      have hb := hw
      change ε ≤ ‖score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0 -
        g (Uniform.scale n * ∑ i ∈ Finset.range n,criticalRow ν c n (s.obs i ω)) - (0:ℝ)‖ at hb
      rw [sub_zero,hz] at hb
      have hval : score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0 -
          ((∑ i ∈ Finset.range n,(s.obs i ω)⁻¹)-(n:ℝ)*truncatedMean ν n)/criticalRate n =
          -((n:ℝ)*((∫ x,x⁻¹ ∂ν)-truncatedMean ν n)/criticalRate n) := by
        unfold score
        simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,← Finset.mul_sum]
        ring
      rw [hval,norm_neg] at hb
      exact (not_lt_of_ge hb) hn
  · intro n
    unfold score
    have hm (i : ℕ) := (s.law i).aemeasurable
    fun_prop


/-- Concentration of the truncated empirical inverse-square sum.
A fourth-moment formula is unnecessary: the square of the maximal
normalized retained inverse bounds the variance relative to the second moment. -/
theorem critical_truncated_square_lln (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i ∈ Finset.range n,
      (tailInverse (criticalCutoff n) (s.obs i ω))^2)/(criticalRate n)^2)
      atTop (fun _ ↦ c) := by
  let f (n : ℕ) := tailInverse (criticalCutoff n)
  let X (n i : ℕ) (ω : Ω) := ((criticalRate n)^2)⁻¹*(f n (s.obs i ω))^2
  let W (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n,X n i ω
  have hmf (n : ℕ) : Measurable (fun x ↦ (f n x)^2) :=
    (measurable_tailInverse _).pow_const 2
  have hmem (n : ℕ) : MemLp (fun x ↦ (f n x)^2) 2 ν := by
    apply memLp_of_bounded (a:=0) (b:=(criticalCutoff n)⁻¹^2) _ (hmf n).aestronglyMeasurable
    exact ae_of_all _ fun x ↦ ⟨sq_nonneg _,pow_le_pow_left₀
      (tailInverse_bounds (criticalCutoff_pos n) x).1
      (tailInverse_bounds (criticalCutoff_pos n) x).2 2⟩
  have hX (n i : ℕ) : MemLp (X n i) 2 P :=
    ((s.law i).memLp_fun_comp (hmem n)).const_mul _
  have hind (n : ℕ) : iIndepFun (X n) P :=
    s.independent.comp (fun _ x ↦ ((criticalRate n)^2)⁻¹*(f n x)^2)
      (fun _ ↦ (hmf n).const_mul _)
  have hW (n : ℕ) : MemLp (W n) 2 P := by
    rw [show W n = ∑ i ∈ Finset.range n,X n i by funext ω; simp only [W,Finset.sum_apply]]
    exact memLp_finsetSum' _ (fun i _ ↦ hX n i)
  have hmean : Tendsto (fun n ↦ ∫ ω,W n ω ∂P) atTop (𝓝 c) := by
    refine (critical_second_limit h hp).congr' ?_
    filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
    have hn0 : 0 < (n:ℝ) := by linarith
    have hl := Real.log_pos hn'
    have hr : criticalRate n^2 = (n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn0.le hl.le)
    have he (i : ℕ) : (∫ ω,X n i ω ∂P) = ((criticalRate n)^2)⁻¹*∫ x,(f n x)^2 ∂ν := by
      unfold X
      rw [integral_const_mul]
      congr 1
      exact (s.law i).integral_comp (hmf n).aestronglyMeasurable
    unfold W
    rw [integral_finsetSum _ (fun i _ ↦ (hX n i).integrable one_le_two)]
    simp_rw [he,Finset.sum_const,Finset.card_range,nsmul_eq_mul,hr]
    change (∫ x,(f n x)^2 ∂ν)/Real.log n =
      (n:ℝ)*((↑n*Real.log n)⁻¹*∫ x,(f n x)^2 ∂ν)
    field_simp [hn0.ne',hl.ne']
  have hvar : Tendsto (fun n ↦ Var[W n;P]) atTop (𝓝 0) := by
    have hlim := (criticalCutoff_normalized_bound.pow 2).mul (critical_second_limit h hp)
    rw [zero_pow (by norm_num : (2:ℕ)≠0),zero_mul] at hlim
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    · exact Eventually.of_forall fun _ ↦ variance_nonneg _ _
    · filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
      have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
      have hn0 : 0 < (n:ℝ) := by linarith
      have hl := Real.log_pos hn'
      have hr : 0 < criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hl)
      have hr2 : criticalRate n^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn0.le hl.le)
      have h4 : Integrable (fun x ↦ ((f n x)^2)^2) ν :=
        (memLp_two_iff_integrable_sq (hmem n).aestronglyMeasurable).mp (hmem n)
      have h2 := (hmem n).integrable one_le_two
      have hfour : (∫ x,((f n x)^2)^2 ∂ν) ≤
          (criticalCutoff n)⁻¹^2 * ∫ x,(f n x)^2 ∂ν := by
        rw [← integral_const_mul]
        apply integral_mono_ae h4 (h2.const_mul _)
        exact ae_of_all _ fun x ↦ by
          change ((f n x)^2)^2 ≤ (criticalCutoff n)⁻¹^2*(f n x)^2
          rw [pow_two ((f n x)^2)]
          exact mul_le_mul_of_nonneg_right
            (pow_le_pow_left₀ (tailInverse_bounds (criticalCutoff_pos n) x).1
              (tailInverse_bounds (criticalCutoff_pos n) x).2 2) (sq_nonneg _)
      rw [show W n = ∑ i ∈ Finset.range n,X n i by funext ω; simp only [W,Finset.sum_apply],
        IndepFun.variance_sum (fun i _ ↦ hX n i) (fun i _ j _ hij ↦ (hind n).indepFun hij)]
      have he (i : ℕ) : Var[X n i;P] ≤ ((criticalRate n)^2)⁻¹^2 *
          ((criticalCutoff n)⁻¹^2*∫ x,(f n x)^2 ∂ν) := by
        unfold X
        rw [variance_const_mul]
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
        have hmi := (s.law i).memLp_fun_comp (hmem n)
        rw [variance_eq_sub hmi]
        apply (sub_le_self _ (sq_nonneg _)).trans
        exact ((s.law i).integral_comp ((hmf n).pow_const 2).aestronglyMeasurable).le.trans hfour
      calc
        _ ≤ ∑ i ∈ Finset.range n,((criticalRate n)^2)⁻¹^2 *
            ((criticalCutoff n)⁻¹^2*∫ x,(f n x)^2 ∂ν) := Finset.sum_le_sum fun i _ ↦ he i
        _ = _ := by
          rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
          change (n:ℝ)*(((criticalRate n)^2)⁻¹^2 *
            ((criticalCutoff n)⁻¹^2*∫ x,(f n x)^2 ∂ν)) =
            ((criticalCutoff n)⁻¹/criticalRate n)^2 *((∫ x,(f n x)^2 ∂ν)/Real.log n)
          rw [div_pow,hr2]
          field_simp [hn0.ne',hl.ne']
  have hconv : TendstoInMeasure P W atTop (fun _ ↦ c) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hv := hvar.div_const ((ε/2)^2)
    rw [zero_div] at hv
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hv
    · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [(Metric.tendsto_nhds.mp hmean) (ε/2) (by linarith)] with n hn
      have hn' : |(∫ ω,W n ω ∂P)-c| < ε/2 := by simpa only [Real.dist_eq] using hn
      apply le_trans (measureReal_mono (show {ω | ε ≤ ‖W n ω-c‖} ⊆
          {ω | ε/2 ≤ |W n ω-(∫ ω,W n ω ∂P)|} from ?_))
        (by
          have hh := meas_ge_le_variance_div_sq (hW n) (show 0 < ε/2 by linarith)
          exact (ENNReal.toReal_mono ENNReal.ofReal_lt_top.ne hh).trans_eq
            (ENNReal.toReal_ofReal (div_nonneg (variance_nonneg _ _) (sq_nonneg _))))
      intro ω hω
      change ε ≤ ‖W n ω-c‖ at hω
      rw [Real.norm_eq_abs] at hω
      have hh := abs_add_le (W n ω-(∫ ω,W n ω ∂P)) ((∫ ω,W n ω ∂P)-c)
      rw [sub_add_sub_cancel] at hh
      change ε/2 ≤ |W n ω-(∫ ω,W n ω ∂P)|
      linarith
  apply hconv.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  unfold W X f
  rw [← Finset.mul_sum]
  ring

theorem critical_square_lln (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i ∈ Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2)
      atTop (fun _ ↦ c) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let E (n : ℕ) := {ω | ε ≤ ‖(∑ i ∈ Finset.range n,
    (tailInverse (criticalCutoff n) (s.obs i ω))^2)/(criticalRate n)^2-c‖}
  let F (n : ℕ) := {ω | ∃ i : Fin n,s.obs i ω ≤ criticalCutoff n}
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp (critical_truncated_square_lln h hp s) ε hε)
  have hF := critical_cutoff_failure h s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · exact Eventually.of_forall fun n ↦ by
      apply le_trans (measureReal_mono (show {ω | ε ≤ ‖(∑ i ∈ Finset.range n,
        (s.obs i ω)⁻¹^2)/(criticalRate n)^2-c‖} ⊆ E n ∪ F n from ?_))
        (measureReal_union_le _ _)
      intro ω hw
      by_cases hf : ω ∈ F n
      · exact Or.inr hf
      · left
        have hc (i : ℕ) (hi : i ∈ Finset.range n) : criticalCutoff n < s.obs i ω :=
          lt_of_not_ge (fun hb ↦ hf ⟨⟨i,Finset.mem_range.mp hi⟩,hb⟩)
        have he : (∑ i ∈ Finset.range n,(tailInverse (criticalCutoff n) (s.obs i ω))^2) =
            ∑ i ∈ Finset.range n,(s.obs i ω)⁻¹^2 := by
          apply Finset.sum_congr rfl
          intro i hi
          rw [tailInverse,indicator_of_mem (show s.obs i ω ∈ Ioi (criticalCutoff n) from hc i hi)]
        change ε ≤ ‖(∑ i ∈ Finset.range n,(tailInverse (criticalCutoff n) (s.obs i ω))^2)/
          (criticalRate n)^2-c‖
        rwa [he]

end Gaussian

/-- Critical centered inverse-distance score at fixed shifts.
The CDF coefficient gives information c at the sqrt(n log n) scale. -/
theorem critical_score (h : EdgeLaw ν c 2) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ score ν 2 (Real.sqrt ((n:ℝ)*Real.log n))
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-c*v) c.toNNReal) := by
  let g := fun x : ℝ ↦ x + (-c*v)
  have hg : Continuous g := by unfold g; fun_prop
  have hc := (Gaussian.critical_truth_clt h hp s).continuous_comp hg
  have hmap : (gaussianReal 0 c.toNNReal).map g = gaussianReal (-c*v) c.toNNReal := by
    unfold g
    rw [gaussianReal_map_add_const,zero_add]
  have hl : TendstoInDistribution (fun n ω ↦ g (score ν 2 (criticalRate n)
        n (fun i ↦ s.obs i ω) 0)) atTop id (fun _ ↦ P) (gaussianReal (-c*v) c.toNNReal) := by
    refine ⟨hc.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using hc.tendsto
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ hl
  · have hd := Gaussian.local_drift (by norm_num : (1:ℝ)<2) s v criticalRate
      (criticalRate_atTop.eventually (eventually_gt_atTop 0)) c h.coefficient_pos.le
      (by simpa only [show (2:ℝ)-1=1 by norm_num,one_mul] using Gaussian.critical_square_lln h hp s)
      (Gaussian.critical_clearance h s)
    convert hd using 2
    funext ω
    simp only [Pi.sub_apply,criticalRate,g]
    ring
  · intro n
    unfold score
    have hm (i : ℕ) := (s.law i).aemeasurable
    fun_prop


/-- Regular centered inverse-distance score. For an actual
likelihood a smooth part of the score may contribute to the information;
this is only the inverse-distance component. -/
theorem regular_score (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h2 : 2 < α) (s : IIDSample P ν) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ score ν α (Real.sqrt n)
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-(α-1)*v*(∫ x, x⁻¹^2 ∂ν))
        (Var[fun x ↦ (α-1)*x⁻¹; ν]).toNNReal) := by
  let I := (α-1)*(∫ x,x⁻¹^2 ∂ν)
  have hI : 0 ≤ I := mul_nonneg (by linarith) (integral_nonneg fun _ ↦ sq_nonneg _)
  let g := fun x : ℝ ↦ x + (-v*I)
  have hg : Continuous g := by unfold g; fun_prop
  have hc := (Gaussian.regular_truth_clt h hp h2 s).continuous_comp hg
  have hmap : (gaussianReal 0 (Var[fun x ↦ (α-1)*x⁻¹;ν]).toNNReal).map g =
      gaussianReal (-(α-1)*v*(∫ x,x⁻¹^2 ∂ν))
        (Var[fun x ↦ (α-1)*x⁻¹;ν]).toNNReal := by
    unfold g I
    rw [gaussianReal_map_add_const,zero_add]
    congr 1
    ring
  have hl : TendstoInDistribution (fun (n : ℕ) ω ↦ g (score ν α (Real.sqrt n)
        n (fun i ↦ s.obs i ω) 0))
      atTop id (fun _ ↦ P) (gaussianReal (-(α-1)*v*(∫ x,x⁻¹^2 ∂ν))
        (Var[fun x ↦ (α-1)*x⁻¹;ν]).toNNReal) := by
    refine ⟨hc.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using hc.tendsto
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ hl
  · have hd := Gaussian.local_drift (by linarith : 1 < α) s v regularRate
      (regularRate_atTop.eventually (eventually_gt_atTop 0)) I hI
      (Gaussian.regular_square_lln h hp h2 s) (Gaussian.regular_clearance h h2 s)
    convert hd using 2
    funext ω
    simp only [Pi.sub_apply,regularRate,g]
    ring
  · intro n
    unfold score
    have hm (i : ℕ) := (s.law i).aemeasurable
    fun_prop



@[expose] noncomputable def bulkChar (u : ℝ) (S : ℝ → ℝ) (n : ℕ) (x : ℝ) : ℂ :=
  Complex.exp ((↑((Real.sqrt (n:ℝ))⁻¹ * ⟪S x,u⟫) : ℂ)*Complex.I)

/-- The single-observation rare-score discrepancy vanishes for any L² bulk score. -/
theorem rare_score_char (h : EdgeLaw ν c α) (M : ℝ) (hM : 0 < M)
    (u : ℝ) (S : ℝ → ℝ) (hs : Measurable S) (h2 : MemLp S 2 ν) :
    let g := bulkChar u S
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (M/scale c α n),
      ‖g n x - ∫ y, g n y ∂ν‖ ∂ν) atTop (𝓝 0) := by
  let b (n : ℕ) := M/scale c α n
  let g := Threshold.scoreChar u S
  let a (n : ℕ) := ∫ y,g n y ∂ν
  have hmass := scaled_tail h M hM
  have hb : Tendsto b atTop (𝓝 0) := by
    simpa [b, div_eq_mul_inv] using (scale_tendsto h).inv_tendsto_atTop.const_mul M
  have hrare : ∀ᵐ d ∂ν, ∀ᶠ n in atTop, b n < d := by
    filter_upwards [h.distance_pos] with d hd
    exact hb.eventually (Iio_mem_nhds hd)
  have hrarechar := Threshold.scoreChar_rare_tendsto u hs
    h2 hrare hmass
  have hmean := Threshold.scoreChar_mean_tendsto (ν:=ν) u hs
  have hnmean := (hmean.sub (tendsto_const_nhds (x:=(1:ℂ)))).norm
  rw [sub_self,norm_zero] at hnmean
  have hlim := hrarechar.add (hmass.mul hnmean)
  rw [mul_zero,add_zero] at hlim
  change Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(∫ x in Iic (b n),‖g n x-a n‖ ∂ν)) atTop (𝓝 0)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
  · intro n
    positivity
  · intro n
    have gi := Threshold.scoreChar_integrable (ν:=ν) u hs n
    have hi : (∫ x in Iic (b n),‖g n x-a n‖ ∂ν) ≤
        (∫ x in Iic (b n),‖g n x-1‖ ∂ν)+ν.real (Iic (b n))*‖a n-1‖ := by
      calc
        _ ≤ ∫ x in Iic (b n), (‖g n x-1‖+‖a n-1‖) ∂ν := by
          apply integral_mono
          · exact (gi.sub (integrable_const (a n))).norm.integrableOn
          · exact ((gi.sub (integrable_const 1)).norm.add (integrable_const _)).integrableOn
          · intro x
            change ‖g n x-a n‖ ≤ ‖g n x-1‖+‖a n-1‖
            rw [show g n x-a n=(g n x-1)-(a n-1) by ring]
            exact norm_sub_le _ _
        _ = _ := by
          have hI : Integrable (fun x ↦ ‖g n x-1‖) (ν.restrict (Iic (b n))) :=
            (gi.sub (integrable_const 1)).norm.integrableOn
          rw [integral_add hI (integrable_const ‖a n-1‖),integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]
          rfl
    calc
      _ ≤ (n:ℝ)*((∫ x in Iic (b n),‖g n x-1‖ ∂ν)+ν.real (Iic (b n))*‖a n-1‖) :=
        mul_le_mul_of_nonneg_left hi (Nat.cast_nonneg _)
      _ = _ := by ring


/-- Product limit for any rare-window threshold mark event whose
marginal probability converges. A bounded mark is not required. -/
theorem window_mixed (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (M : ℝ) (hM : 0 < M) (w : ℕ → ℝ → ℝ)
    (hw : ∀ n, Measurable (w n))
    (hz : ∀ n x, x ∉ Iic (M/scale c α n) → w n x = 0)
    (t : ℕ → ℝ) (S : ℝ → ℝ) (hs : Measurable S) (h2 : MemLp S 2 ν)
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    (q : ℝ) (hq : Tendsto (fun n ↦ P.real {ω | t n <
      ∑ i ∈ Finset.range n, w n (s.obs i ω)}) atTop (𝓝 q)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n < ∑ i ∈ Finset.range n,w n (s.obs i ω)},
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun Q u)) := by
  let g := Threshold.scoreChar u S
  let a (n : ℕ) := ∫ x, g n x ∂ν
  let E (n : ℕ) := {ω | t n < ∑ i ∈ Finset.range n, w n (s.obs i ω)}
  have hrare := rare_score_char h M hM u S hs h2
  have hc := hclt.tendsto_charFun u
  rw [Measure.map_id] at hc
  have hpow : Tendsto (fun n ↦ (a n)^n) atTop (𝓝 (charFun Q u)) := by
    refine hc.congr fun n ↦ ?_
    rw [charFun_apply, integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    exact (Threshold.scoreChar_unrestricted s u hs n).symm
  have hprob : Tendsto (fun n ↦ (P.real (E n):ℂ)) atTop (𝓝 (q:ℂ)) :=
    Complex.continuous_ofReal.continuousAt.tendsto.comp hq
  have hmain := hprob.mul hpow
  let z := (q:ℂ)*charFun Q u
  have hdiff := (hmain.sub (tendsto_const_nhds (x:=z))).norm
  rw [sub_self,norm_zero] at hdiff
  have hsum := hrare.add hdiff
  rw [zero_add] at hsum
  apply (tendsto_iff_norm_sub_tendsto_zero).2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  apply Eventually.of_forall
  intro n
  have hbound := rare_window_mixed_bound s (w n) (g n) (hw n)
    (Threshold.scoreChar_measurable u hs n)
    (fun x ↦ (Threshold.scoreChar_norm u S n x).le)
    (Iic (M/scale c α n)) measurableSet_Iic (hz n) n (t n)
  have hprod (ω : Ω) : (∏ i ∈ Finset.range n,g n (s.obs i ω)) =
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) := by
    rw [← Fin.prod_univ_eq_prod_range]
    exact Threshold.scoreChar_prod s u S n ω
  simp_rw [hprod] at hbound
  let y := ∫ ω in E n,
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫ : ℂ)*Complex.I) ∂P
  let x := (P.real (E n):ℂ)*(a n)^n
  change ‖y-z‖ ≤ _
  calc
    _ ≤ ‖y-x‖+‖x-z‖ := by rw [show y-z=(y-x)+(x-z) by ring]; exact norm_add_le _ _
    _ ≤ _ := add_le_add hbound le_rfl


/-- Exact-law CDF instance. -/
theorem powerBeta_edge (hα : 1 < α) : EdgeLaw (distanceLaw α) 1 α := by
  let := distanceLaw_probability (show 0 < α by linarith)
  refine ⟨by linarith, by norm_num, ?_, ?_⟩
  · rw [distanceLaw, ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact ae_of_all _ fun x ↦ Real.exp_pos _
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      (Iio_mem_nhds (show (0:ℝ) < 1 by norm_num) :
        Iio (1:ℝ) ∈ 𝓝 (0:ℝ)) |> mem_nhdsWithin_of_mem_nhds] with d hd hd1
    rw [← cdf_eq_real, GPDJoint.distance_cdf hα hd hd1.le,
      div_self (Real.rpow_pos_of_pos hd α).ne']


/-- Exact power-beta local density instance. -/
theorem powerBeta_density (hα : 1 < α) :
    EdgeDensity (distanceLaw α) 1 α (fun d ↦ α*(max d 0)^(α-1)) := by
  refine ⟨by fun_prop, fun d ↦ mul_nonneg (by linarith)
    (Real.rpow_nonneg (le_max_right _ _) _), ?_, ?_⟩
  · refine ⟨1, by norm_num, ?_⟩
    rw [GPDJoint.distanceLaw_density hα, restrict_withDensity measurableSet_Ioc,
      Measure.restrict_restrict measurableSet_Ioc, inter_self]
    apply withDensity_congr_ae
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc (0:ℝ) 1))]
      with d hd
    rw [max_eq_left hd.1.le]
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
    rw [max_eq_left hd.le, one_mul,
      div_self (mul_ne_zero (by linarith : α ≠ 0) (Real.rpow_pos_of_pos hd _).ne')]

/-- The generic fractional crossing specializes to exactly the raw
PowerBeta compensated score. -/
theorem powerBeta_raw_crossing (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨
      t < sampleRawScore s n v ω}) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t))) := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have hl := fractional_crossing (powerBeta_edge hα) (powerBeta_density hα) hα hα2
    (GPDJoint.distanceSample s) v t
  have hm := gaussian_inverse_moment hα 1 (by simpa using hα)
  have hmap : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul, Measure.map_id']
  rw [hmap] at hm
  simp only [pow_one, Nat.cast_one] at hm
  refine hl.congr fun n ↦ ?_
  congr 1
  ext ω
  unfold feasible score sampleRawScore sampleDistance scale endpointScale GPDJoint.distanceSample
  simp only [one_mul, Function.comp_apply, hm, not_forall, not_lt]
  have he : (α-1)*(n:ℝ)/(n:ℝ)^α⁻¹*(α/(α-1)) =
      α*(n:ℝ)/(n:ℝ)^α⁻¹ := by
    field_simp [show α-1 ≠ 0 by linarith]
  rw [he]
  simp only [mem_ofPred_eq]
  constructor <;> rintro (⟨i,hi,h⟩ | h)
  · exact Or.inl ⟨i,hi,h⟩
  · exact Or.inr h
  · exact Or.inl ⟨i,hi,h⟩
  · exact Or.inr h

theorem powerBeta_crossing_from_generic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop
      (𝓝 ((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v))) := by
  let Q := poissonLaw α
  let L := Q.real (poissonThresholdCrossing α v 0)
  change Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have h : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have h' := h.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h'
    simpa [e,one_div] using h'
  have hplus := poissonThresholdCrossing_zero_continuous hα hα2 v he
  have hminus := poissonThresholdCrossing_zero_continuous hα hα2 v
    (show Tendsto (fun k ↦ - e k) atTop (𝓝 0) from by simpa only [neg_zero] using he.neg)
  obtain ⟨k,hk₁,hk₂⟩ := ((hplus.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hminus.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hL : L-δ < Q.real (poissonThresholdCrossing α v ε) := hk₁
  have hU : Q.real (poissonThresholdCrossing α v (-ε)) < L+δ := hk₂

  let E (n : ℕ) (t : ℝ) := {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨
      t < sampleRawScore s n v ω}
  have hs₁ := powerBeta_raw_crossing hα hα2 s v ε
  have hs₂ := powerBeta_raw_crossing hα hα2 s v (-ε)
  have hr := endpointScale_tendsto_atTop (show 0 < α by linarith)
  have hdiff := sampleLocalRaw_drift_limit hα hα2 v
  filter_upwards [
    hs₁.eventually (Ioi_mem_nhds (show L-2*δ<Q.real (poissonThresholdCrossing α v ε) by linarith)),
    hs₂.eventually (Iio_mem_nhds (show Q.real (poissonThresholdCrossing α v (-ε))<L+2*δ by linarith)),
    hr.eventually (eventually_gt_atTop (|v|+1)),
    hdiff.eventually (Ioo_mem_nhds (show -ε<0 by linarith) hε)] with n hlo hhi hrn hdn
  have hR : 0 < endpointScale α n := by linarith [abs_nonneg v]
  have hRv : 0 < endpointScale α n+v := by linarith [neg_abs_le v]
  have hEq := sampleLocal_crossing_eq s v hR hRv
  have hsub₁ : E n ε ⊆ crossingEvent s n v := by
    rw [hEq]
    intro ω hω
    change (_ ∨ ε < sampleRawScore s n v ω) at hω
    change (_ ∨ 0 < sampleLocalScore s n v ω)
    rcases hω with h | h
    · exact Or.inl h
    · right
      unfold sampleLocalScore sampleRawScore at *
      linarith [hdn.1]
  have hsub₂ : crossingEvent s n v ⊆ E n (-ε) := by
    rw [hEq]
    intro ω hω
    change (_ ∨ 0 < sampleLocalScore s n v ω) at hω
    change (_ ∨ -ε < sampleRawScore s n v ω)
    rcases hω with h | h
    · exact Or.inl h
    · right
      unfold sampleLocalScore sampleRawScore at *
      linarith [hdn.2]
  have hlo' : L-2*δ < P.real (E n ε) := hlo
  have hhi' : P.real (E n (-ε)) < L+2*δ := hhi
  rw [Real.dist_eq, abs_lt]
  constructor <;> dsimp [δ] at * <;>
    linarith [measureReal_mono (μ:=P) hsub₁, measureReal_mono (μ:=P) hsub₂]

/-- Re-derivation of the exact-law MLE result through the generic theorem. -/
theorem powerBeta_mle_from_generic (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  apply powerBeta_mle_limit_of_crossings hα s B hB (poissonRoot α) (poissonScoreLimit α)
    (measurable_poissonRoot α) _ (powerBeta_crossing_from_generic hα hα2 s)
  filter_upwards [poisson_path_limit hα hα2] with ω hw
  exact ⟨hw.1,hw.2.1,hw.2.2.1⟩

/-- GEV reflected distance CDF ratio: with a = -ξ/σ > 0 and
α = -1/ξ, the distance CDF is 1-exp(-(a*d)^α). -/
theorem gev_tail_ratio {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Tendsto (fun d : ℝ ↦ (1-Real.exp (-(a*d)^α))/d^α)
      (𝓝[>] 0) (𝓝 (a^α)) := by
  have he : Tendsto (fun z : ℝ ↦ (Real.exp z-1)/z) (𝓝[≠] 0) (𝓝 1) := by
    simpa [slope_fun_def_field] using (Real.hasDerivAt_exp 0).tendsto_slope
  have hz : Tendsto (fun d : ℝ ↦ -(a*d)^α) (𝓝[>] 0) (𝓝[≠] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · have hd : Tendsto (fun d : ℝ ↦ a*d) (𝓝[>] 0) (𝓝 0) := by
        simpa using (tendsto_id.const_mul a : Tendsto (fun d : ℝ ↦ a*d) (𝓝 0)
          (𝓝 (a*0))).mono_left (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
      have hh := (Real.continuousAt_rpow_const 0 α (Or.inr hα.le)).tendsto.comp hd
      simpa [Real.zero_rpow hα.ne'] using hh.neg
    · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
      exact neg_ne_zero.mpr (Real.rpow_pos_of_pos (mul_pos ha hd) α).ne'
  have hl := (he.comp hz).mul_const (a^α)
  rw [one_mul] at hl
  refine hl.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  dsimp only [Function.comp_apply]
  rw [Real.mul_rpow ha.le hd.le]
  field_simp [(Real.rpow_pos_of_pos ha α).ne', (Real.rpow_pos_of_pos hd α).ne']
  ring



/-- The reflected GEV density has the required asymptotic ratio. -/
theorem gev_density_ratio {a α : ℝ} (ha : 0 < a) (hα : 0 < α) :
    Tendsto (fun d : ℝ ↦
      (a^α*α*d^(α-1)*Real.exp (-(a*d)^α))/(a^α*α*d^(α-1)))
      (𝓝[>] 0) (𝓝 1) := by
  have hd : Tendsto (fun d : ℝ ↦ a*d) (𝓝[>] 0) (𝓝 0) := by
    simpa using (tendsto_id.const_mul a : Tendsto (fun d : ℝ ↦ a*d) (𝓝 0)
      (𝓝 (a*0))).mono_left (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
  have hh := (Real.continuousAt_rpow_const 0 α (Or.inr hα.le)).tendsto.comp hd
  have hz : Tendsto (fun d : ℝ ↦ -(a*d)^α) (𝓝[>] 0) (𝓝 0) := by
    simpa [Real.zero_rpow hα.ne'] using hh.neg
  have hl := Real.continuous_exp.continuousAt.tendsto.comp hz
  rw [Real.exp_zero] at hl
  refine hl.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  dsimp only [Function.comp_apply]
  field_simp [(Real.rpow_pos_of_pos ha α).ne', hα.ne',
    (Real.rpow_pos_of_pos hd (α-1)).ne']

end Asymptotics.Edge

