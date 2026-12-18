module

public import Asymptotics.Endpoint.TriangFit
public import Asymptotics.Endpoint.RareWindowMixed
import all Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

theorem collision_right_density {a b x : ℝ} (hab : a < b)
    (hx : a ≤ x) (hy : x ≤ b) :
    density (a,b,b) x = 2/(b-a)^2*(x-a) := by
  rw [← density_neg a b b x]
  rw [collision_left_density (a := -b) (b := -a) (x := -x)
    (by linarith) (by linarith) (by linarith)]
  congr 1 <;> ring


theorem collision_right_mass {a b z : ℝ} (hab : a < b)
    (hz : a ≤ z) (hzb : z ≤ b) :
    law (a,b,b) (Ioc a z) = ENNReal.ofReal ((z-a)^2/(b-a)^2) := by
  rw [law,withDensity_apply _ measurableSet_Ioc]
  have hEq : (fun x ↦ ENNReal.ofReal (density (a,b,b) x)) =ᵐ[volume.restrict (Ioc a z)]
      (fun x ↦ ENNReal.ofReal (2/(b-a)^2*(x-a))) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc a z))] with x hx
    rw [collision_right_density hab hx.1.le (hx.2.trans hzb)]
  rw [lintegral_congr_ae hEq]
  have hi : IntervalIntegrable (fun x ↦ 2/(b-a)^2*(x-a)) volume a z :=
    (by fun_prop : Continuous (fun x ↦ 2/(b-a)^2*(x-a))).intervalIntegrable _ _
  rw [← ofReal_integral_eq_lintegral_ofReal hi.1 (by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc a z))] with x hx
    exact mul_nonneg (div_nonneg (by norm_num) (sq_nonneg _)) (sub_nonneg.mpr hx.1.le))]
  rw [← intervalIntegral.integral_of_le hz, intervalIntegral.integral_const_mul,
    intervalIntegral.integral_sub (f := fun x : ℝ ↦ x) (g := fun _ ↦ a)
      (continuous_id.intervalIntegrable _ _) intervalIntegrable_const,
    integral_id, intervalIntegral.integral_const]
  congr 1
  field_simp [sub_ne_zero.mpr hab.ne']
  <;> ring

theorem collision_right_support {a b : ℝ} (hab : a < b) :
    ∀ᵐ x ∂law (a,b,b), x ∈ Ioo a b := by
  rw [ae_iff]
  change law (a,b,b) (Ioo a b)ᶜ = 0
  rw [law,withDensity_apply _ measurableSet_Ioo.compl]
  apply (lintegral_eq_zero_iff (density_measurable (a,b,b)).ennreal_ofReal).2
  have hne : ∀ᵐ x ∂(volume : Measure ℝ), x ≠ b := by
    rw [ae_iff]
    simpa using (measure_singleton b : volume {b} = 0)
  filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioo.compl : MeasurableSet (Ioo a b)ᶜ),
    ae_restrict_of_ae hne] with x hx hxb
  have he : density (a,b,b) x = 0 := by
    by_cases h : x<a ∨ b<x
    · simp [density,h]
    · push Not at h
      have he : x = a := by
        by_contra hn
        exact hx ⟨lt_of_le_of_ne h.1 (Ne.symm hn),lt_of_le_of_ne h.2 hxb⟩
      subst x
      rw [collision_right_density hab le_rfl hab.le,sub_self,mul_zero]
  simp [he]


theorem collision_right_inverse_mean {a b : ℝ} (hab : a < b) :
    (∫ x, (x-a)⁻¹ ∂law (a,b,b))=2/(b-a) := by
  have hR : (law (a,b,b)).restrict univ = (law (a,b,b)).restrict (Ioc a b) := by
    apply Measure.restrict_congr_set
    filter_upwards [collision_right_support hab] with x hx
    simp only [mem_univ,true_iff]
    exact ⟨hx.1,hx.2.le⟩
  rw [Measure.restrict_univ] at hR
  conv_lhs => rw [hR]
  rw [law,restrict_withDensity measurableSet_Ioc,
    integral_withDensity_eq_integral_toReal_smul (density_measurable _).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hEq : (fun x ↦ (ENNReal.ofReal (density (a,b,b) x)).toReal • (x-a)⁻¹)
      =ᵐ[volume.restrict (Ioc a b)] fun _ ↦ 2/(b-a)^2 := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc a b))] with x hx
    rw [ENNReal.toReal_ofReal (density_bounds (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ x).1,
      smul_eq_mul,collision_right_density hab hx.1.le hx.2,
      mul_assoc,mul_inv_cancel₀ (sub_ne_zero.mpr hx.1.ne'),mul_one]
  rw [integral_congr_ae hEq,integral_const,smul_eq_mul,Measure.real,
    Measure.restrict_apply_univ,Real.volume_Ioc,ENNReal.toReal_ofReal (sub_nonneg.mpr hab.le)]
  field_simp [sub_ne_zero.mpr hab.ne']
  <;> ring

theorem collision_right_cdf {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    (law (0,w,w)).real (Iic z) = z^2/w^2 := by
  have he : law (0,w,w) (Iic z) = law (0,w,w) (Ioc 0 z) := by
    apply measure_congr
    filter_upwards [collision_right_support hw] with x hx
    change (x ≤ z) ↔ (0 < x ∧ x ≤ z)
    exact ⟨fun h ↦ ⟨hx.1,h⟩,And.right⟩
  rw [measureReal_def,he,collision_right_mass hw hz hzw]
  simp [ENNReal.toReal_ofReal, div_nonneg (sq_nonneg z) (sq_nonneg w)]

theorem collision_right_edge {w : ℝ} (hw : 0 < w) :
    Edge.EdgeLaw (law (0,w,w)) (1/w^2) 2 := by
  refine ⟨by norm_num, by positivity, ?_, ?_⟩
  · filter_upwards [collision_right_support hw] with x hx
    exact hx.1
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hw)] with z hz hzw
    rw [collision_right_cdf hw hz.le hzw.le,Real.rpow_two]
    field_simp [ne_of_gt hz,ne_of_gt hw]

theorem collision_right_edgeDensity {w : ℝ} (hw : 0 < w) :
    Edge.EdgeDensity (law (0,w,w)) (1/w^2) 2 (density (0,w,w)) := by
  refine ⟨density_measurable _, fun x ↦ (density_bounds (p := (0,w,w)) ⟨hw,hw.le,le_rfl⟩ x).1,
    ⟨w,hw,?_⟩,?_⟩
  · rw [law,restrict_withDensity measurableSet_Ioc]
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hw)] with z hz hzw
    rw [collision_right_density hw hz.le hzw.le]
    simp only [sub_zero,show (2:ℝ)-1=1 by norm_num,Real.rpow_one]
    field_simp [ne_of_gt hz,ne_of_gt hw]


/-- CDF of the reflected distance, with its jump-edge linear term. -/
theorem collision_left_mass {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    law (0,w,0) (Ioc 0 z) = ENNReal.ofReal (2*z/w-z^2/w^2) := by
  rw [law,withDensity_apply _ measurableSet_Ioc]
  have he : (fun x ↦ ENNReal.ofReal (density (0,w,0) x)) =ᵐ[volume.restrict (Ioc 0 z)]
      (fun x ↦ ENNReal.ofReal (2/w^2*(w-x))) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc 0 z))] with x hx
    rw [collision_left_density hw hx.1.le (hx.2.trans hzw),sub_zero]
  rw [lintegral_congr_ae he]
  have hi : IntervalIntegrable (fun x ↦ 2/w^2*(w-x)) volume 0 z :=
    (by fun_prop : Continuous (fun x ↦ 2/w^2*(w-x))).intervalIntegrable _ _
  rw [← ofReal_integral_eq_lintegral_ofReal hi.1 (by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc 0 z))] with x hx
    exact mul_nonneg (div_nonneg (by norm_num) (sq_nonneg _)) (sub_nonneg.mpr (hx.2.trans hzw)))]
  rw [← intervalIntegral.integral_of_le hz,intervalIntegral.integral_const_mul,
    intervalIntegral.integral_sub (f := fun _ ↦ w) (g := fun x : ℝ ↦ x)
      intervalIntegrable_const (continuous_id.intervalIntegrable _ _),
    integral_id,intervalIntegral.integral_const]
  congr 1
  simp only [smul_eq_mul,sub_zero,zero_pow (by norm_num : (2:ℕ) ≠ 0)]
  field_simp [hw.ne']
  <;> ring

theorem collision_left_distance_positive {w : ℝ} (hw : 0 < w) :
    ∀ᵐ x ∂law (0,w,0), 0 < x := by
  rw [ae_iff]
  change law (0,w,0) {x | ¬ 0 < x} = 0
  rw [law,withDensity_apply _ (show MeasurableSet {x : ℝ | ¬ 0 < x} from measurableSet_Ioi.compl)]
  apply (lintegral_eq_zero_iff (density_measurable (0,w,0)).ennreal_ofReal).2
  have hn : ∀ᵐ x ∂(volume : Measure ℝ), x ≠ 0 := by
    rw [ae_iff]
    simpa using (measure_singleton (0:ℝ) : volume {0} = 0)
  filter_upwards [ae_restrict_mem (μ:=volume) (show MeasurableSet {x : ℝ | ¬ 0 < x} from measurableSet_Ioi.compl),ae_restrict_of_ae hn] with x hx hne
  have hlt : x < 0 := lt_of_le_of_ne (le_of_not_gt hx) hne
  simp [density,hlt]

theorem collision_left_cdf {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    (law (0,w,0)).real (Iic z) = 2*z/w-z^2/w^2 := by
  have he : law (0,w,0) (Iic z) = law (0,w,0) (Ioc 0 z) := by
    apply measure_congr
    filter_upwards [collision_left_distance_positive hw] with x hx
    change (x ≤ z) ↔ (0 < x ∧ x ≤ z)
    exact ⟨fun h ↦ ⟨hx,h⟩,And.right⟩
  rw [measureReal_def,he,collision_left_mass hw hz hzw,ENNReal.toReal_ofReal]
  have h : 0 ≤ z/w := div_nonneg hz hw.le
  have h' : z/w ≤ 1 := (div_le_one₀ hw).mpr hzw
  rw [show 2*z/w-z^2/w^2 = (z/w)*(2-z/w) by ring]
  exact mul_nonneg h (by linarith)

theorem collision_left_jump_edge {w : ℝ} (hw : 0 < w) :
    Edge.EdgeLaw (law (0,w,0)) (2/w) 1 := by
  refine ⟨by norm_num,by positivity,collision_left_distance_positive hw,?_⟩
  have hl : Tendsto (fun z : ℝ ↦ 2/w-z/w^2) (𝓝[>] 0) (𝓝 (2/w)) := by
    have h : Continuous (fun z : ℝ ↦ 2/w-z/w^2) := by fun_prop
    have hh : ContinuousWithinAt (fun z : ℝ ↦ 2/w-z/w^2) (Ioi 0) 0 :=
      h.continuousAt.continuousWithinAt
    simpa [ContinuousWithinAt] using hh
  refine hl.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hw)] with z hz hzw
  rw [collision_left_cdf hw hz.le hzw.le,Real.rpow_one]
  field_simp [ne_of_gt hz,hw.ne']
  <;> ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]


open Classical in
theorem collision_right_box_counts {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) {J : Type*} [Fintype J]
    (l r : J → ℝ) (hl : ∀ j, 0 ≤ l j) (hlr : ∀ j, l j ≤ r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : J → ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω ∈ Ioc (l j/Edge.scale (2/(b-a)) 1 n)
       (r j/Edge.scale (2/(b-a)) 1 n))).card = k j})
      atTop (𝓝 (∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j})) := by
  letI := collision_left_probability (sub_pos.mpr hab)
  let sr : IIDSample P (law (0,b-a,0)) :=
    { obs := fun i ω ↦ b-s.obs i ω
      independent := s.independent.comp (fun _ x ↦ b-x) (fun _ ↦ by fun_prop)
      law := fun i ↦ (show HasLaw (fun x ↦ b-x) (law (0,b-a,0)) (law (a,b,b)) from
        ⟨by fun_prop, by simpa only [sub_self] using law_reflect a b b⟩).comp (s.law i) }
  have he (i : ℕ) (ω : Ω) : sr.obs i ω = b-s.obs i ω := rfl
  have h := Edge.box_counts (collision_left_jump_edge (sub_pos.mpr hab))
    sr l r hl hlr hd k
  simpa only [he,Real.rpow_one] using h

theorem collision_right_critical_score {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,b-a)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ s.obs i ω-a) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/(b-a)^2)*v) (1/(b-a)^2).toNNReal) := by
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  exact Edge.critical_score (collision_right_edge (sub_pos.mpr hab))
    (collision_right_edgeDensity (sub_pos.mpr hab)) (leftSample s) v

theorem collision_right_square_lln {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/(b-a)^2) := by
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  exact Edge.Gaussian.critical_square_lln (collision_right_edge (sub_pos.mpr hab))
    (collision_right_edgeDensity (sub_pos.mpr hab)) (leftSample s)


/-- The exact extrapolated rising branch, also valid on the face. -/
theorem rising_density {a b c x : ℝ} (ha : a < c) (hb : c ≤ b)
    (hx : a ≤ x) (hc : x ≤ c) :
    density (a,b,c) x = 2/((b-a)*(c-a))*(x-a) := by
  rcases hb.eq_or_lt with h | h
  · subst c
    rw [collision_right_density (ha.trans_le le_rfl) hx hc]
    ring
  · exact density_left (p := (a,b,c)) ha h hx hc

/-- Exact likelihood-ratio correction for an observation above the proposed mode. -/
theorem falling_correction {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hc : c < x) (hx : x ≤ b) :
    density (a,b,c) x =
      (2/((b-a)*(c-a))*(x-a))*((b-x)/(b-c))*((c-a)/(x-a)) := by
  rw [density_right (p := (a,b,c)) ha hb hc.le hx]
  unfold rightSlope
  field_simp [sub_ne_zero.mpr (ha.trans hb).ne',sub_ne_zero.mpr ha.ne',
    sub_ne_zero.mpr hb.ne',sub_ne_zero.mpr (ha.trans hc).ne']
  <;> ring

/-- At a fixed mode above every observation, shrinking the upper endpoint to
the mode improves every positive density. -/
theorem upper_shrink_density {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hx : a < x) (hc : x ≤ c) :
    density (a,b,c) x < density (a,c,c) x := by
  rw [rising_density ha hb.le hx.le hc,rising_density ha le_rfl hx.le hc]
  apply mul_lt_mul_of_pos_right _ (sub_pos.mpr hx)
  apply div_lt_div_of_pos_left (by norm_num)
  · exact mul_pos (sub_pos.mpr ha) (sub_pos.mpr ha)
  · exact mul_lt_mul_of_pos_right (sub_lt_sub_right hb a) (sub_pos.mpr ha)


/-- Pointwise ratio against the extrapolated rising density, expressed in distances. -/
theorem rising_ratio {a b c B x : ℝ} (ha : a < c) (hb : c ≤ b)
    (hB : a < B) (hx : a < x) (hc : x ≤ c) (hxB : x ≤ B) :
    density (a,b,c) x / density (a,B,B) x =
      (B-a)^2/((b-a)*(c-a)) := by
  rw [rising_density ha hb hx.le hc,collision_right_density hB hx.le hxB]
  field_simp [sub_ne_zero.mpr (ha.trans_le hb).ne',sub_ne_zero.mpr ha.ne',
    sub_ne_zero.mpr hB.ne',sub_ne_zero.mpr hx.ne']
  <;> ring

/-- Exact finite-sample edge experiment before taking the logarithm. -/
theorem edge_likelihood_ratio {n : ℕ} (x : Fin n → ℝ)
    {a b c B : ℝ} (ha : a < c) (hb : c ≤ b) (hB : a < B)
    (hx : ∀ i, a < x i ∧ x i ≤ b ∧ x i ≤ B) :
    likelihood x (a,b,c) / likelihood x (a,B,B) =
      ((B-a)^2/((b-a)*(c-a)))^n *
      ∏ i, if c < x i then ((b-x i)/(b-c))*((c-a)/(x i-a)) else 1 := by
  unfold likelihood
  rw [← Finset.prod_div_distrib]
  rw [← Fin.prod_const, ← Finset.prod_mul_distrib]
  apply Finset.prod_congr rfl
  intro i _
  by_cases hi : c < x i
  · have hcb : c < b := hi.trans_le (hx i).2.1
    rw [if_pos hi,falling_correction ha hcb hi (hx i).2.1,
      collision_right_density hB (hx i).1.le (hx i).2.2]
    field_simp [sub_ne_zero.mpr (ha.trans_le hb).ne',sub_ne_zero.mpr ha.ne',
      sub_ne_zero.mpr hB.ne',sub_ne_zero.mpr (hx i).1.ne',sub_ne_zero.mpr hcb.ne']
    <;> ring
  · rw [if_neg hi,mul_one]
    exact rising_ratio ha hb hB (hx i).1 (le_of_not_gt hi) (hx i).2.2

/-- The face is the unique best upper endpoint at a fixed mode which is at
or above every observation. -/
theorem upper_shrink_likelihood {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a b c : ℝ} (ha : a < c) (hb : c < b)
    (hx : ∀ i, a < x i ∧ x i ≤ c) :
    likelihood x (a,b,c) < likelihood x (a,c,c) := by
  unfold likelihood
  apply Finset.prod_lt_prod₀
  · intro i _
    rw [rising_density ha hb.le (hx i).1.le (hx i).2]
    exact mul_pos (div_pos (by norm_num) (mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr ha))) (sub_pos.mpr (hx i).1)
  · intro i _
    exact (upper_shrink_density ha hb (hx i).1 (hx i).2).le
  · exact ⟨⟨0,hn⟩,Finset.mem_univ _,upper_shrink_density ha hb (hx _).1 (hx _).2⟩

/-- The finite Poisson-profile summands have a strictly decreasing derivative
contribution in the upper endpoint. -/
theorem profile_derivative_strict {y z u v : ℝ} (hy : y < z)
    (hu : -y < u) (huv : u < v) :
    (v+y)⁻¹-(v+z)⁻¹ < (u+y)⁻¹-(u+z)⁻¹ := by
  have h1 : 0 < u+y := by linarith
  have h2 : 0 < u+z := by linarith
  have h3 : 0 < v+y := by linarith
  have h4 : 0 < v+z := by linarith
  have hu' : (u+y)⁻¹-(u+z)⁻¹ = (z-y)/((u+y)*(u+z)) := by
    field_simp [h1.ne',h2.ne']
    <;> ring
  have hv' : (v+y)⁻¹-(v+z)⁻¹ = (z-y)/((v+y)*(v+z)) := by
    field_simp [h3.ne',h4.ne']
    <;> ring
  rw [hu',hv']
  apply div_lt_div_of_pos_left (sub_pos.mpr hy) (mul_pos h1 h2)
  apply mul_lt_mul (by linarith : u+y < v+y) (by linarith : u+z ≤ v+z) h2 h3.le


/-- Strict monotonicity of the profiled upper score for a nonempty list of
arrivals strictly preceding the proposed mode arrival. -/
theorem profile_score_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {z u v : ℝ} (hy : ∀ j ∈ S, y j < z)
    (hu : ∀ j ∈ S, -y j < u) (huv : u < v) :
    (∑ j ∈ S, ((v+y j)⁻¹-(v+z)⁻¹)) <
      ∑ j ∈ S, ((u+y j)⁻¹-(u+z)⁻¹) := by
  apply Finset.sum_lt_sum
  · intro j hj
    exact (profile_derivative_strict (hy j hj) (hu j hj) huv).le
  · obtain ⟨j,hj⟩ := hS
    exact ⟨j,hj,profile_derivative_strict (hy j hj) (hu j hj) huv⟩

theorem profile_root_unique {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {z u v t : ℝ} (hy : ∀ j ∈ S, y j < z)
    (hu : ∀ j ∈ S, -y j < u) (hv : ∀ j ∈ S, -y j < v)
    (hu' : ∑ j ∈ S, ((u+y j)⁻¹-(u+z)⁻¹) = t)
    (hv' : ∑ j ∈ S, ((v+y j)⁻¹-(v+z)⁻¹) = t) :
    u = v := by
  rcases lt_trichotomy u v with h | h | h
  · have hs := profile_score_strict S hS y hy hu h
    rw [hu',hv'] at hs
    exact (lt_irrefl _ hs).elim
  · exact h
  · have hs := profile_score_strict S hS y hy hv h
    rw [hu',hv'] at hs
    exact (lt_irrefl _ hs).elim

theorem collision_right_variance {a b : ℝ} (hab : a < b) :
    2 / leftSlope (a,b,b) = (b-a)^2 := by
  unfold leftSlope
  field_simp [sub_ne_zero.mpr hab.ne']
  <;> ring

theorem reflect_maximizer {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ}
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    IsMaxOn (likelihood (fun i ↦ -x i)) domain (-b,-a,-c) := by
  intro q hq
  rcases q with ⟨A,B,C⟩
  change A<B ∧ A≤C ∧ C≤B at hq
  have hd : (-B,-A,-C) ∈ domain :=
    ⟨by linarith [hq.1],by linarith [hq.2.2],by linarith [hq.2.1]⟩
  have he : likelihood (fun i ↦ -x i) (A,B,C)=likelihood x (-B,-A,-C) := by
    unfold likelihood
    apply Finset.prod_congr rfl
    intro i _
    simpa using density_neg (-B) (-A) (-C) (x i)
  have he' : likelihood (fun i ↦ -x i) (-b,-a,-c)=likelihood x (a,b,c) := by
    unfold likelihood
    exact Finset.prod_congr rfl fun i _ ↦ density_neg a b c (x i)
  change likelihood (fun i ↦ -x i) (A,B,C) ≤ likelihood (fun i ↦ -x i) (-b,-a,-c)
  rw [he,he']
  exact hm hd


theorem reflect_maximizer_iff {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ} :
    IsMaxOn (likelihood x) domain (a,b,c) ↔
      IsMaxOn (likelihood (fun i ↦ -x i)) domain (-b,-a,-c) := by
  constructor
  · exact reflect_maximizer
  · intro hm
    simpa only [neg_neg] using reflect_maximizer hm


theorem face_reciprocal_integrable {a b : ℝ} (hab : a<b) :
    Integrable (fun x ↦ (density (a,b,b) x)⁻¹) (law (a,b,b)) := by
  have hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable _).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he : (fun x ↦ (ENNReal.ofReal (density (a,b,b) x)).toReal • (density (a,b,b) x)⁻¹) =
      (Ioc a b).indicator (fun _ ↦ (1:ℝ)) := by
    funext x
    rw [ENNReal.toReal_ofReal (density_bounds hp x).1,smul_eq_mul]
    by_cases hx : x ∈ Ioc a b
    · rw [indicator_of_mem hx,collision_right_density hab hx.1.le hx.2]
      exact mul_inv_cancel₀ (mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))) (sub_pos.mpr hx.1)).ne'
    · rw [indicator_of_notMem hx]
      have hz : density (a,b,b) x=0 := by
        by_cases hout : x<a ∨ b<x
        · simp [density,hout]
        · push Not at hout
          have hh : x=a := by
            by_contra hn
            exact hx ⟨lt_of_le_of_ne hout.1 (Ne.symm hn),hout.2⟩
          rw [hh,collision_right_density hab le_rfl hab.le,sub_self,mul_zero]
      rw [hz,zero_mul]
  rw [he]
  exact integrable_indicator_iff measurableSet_Ioc |>.mpr
    (integrable_const_iff.mpr (Or.inr (by infer_instance)))

theorem domain_width_bound {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p q : Param}
    (hp : p ∈ domain)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    q.2.1-q.1 ≤ 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹) := by
  have ht (i : Fin n) : 0 < density p (x i) :=
    domain_density_positive hp (hx i).1 (hx i).2
  have hpos : 0 < likelihood x q :=
    (Finset.prod_pos fun i _ ↦ ht i).trans_le hmax
  have hqpos (i : Fin n) : 0 < density q (x i) := by
    by_contra! h
    have hz := le_antisymm h (density_bounds hq (x i)).1
    have hz' : likelihood x q = 0 := Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ ht i) hmax
  unfold likelihood at hlog
  rw [Real.log_prod (fun i _ ↦ (ht i).ne'),Real.log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  let f (i : Fin n) := density q (x i)/density p (x i)
  have hsum : 0 ≤ ∑ i, Real.log (f i) := by
    simp_rw [f,Real.log_div (hqpos _).ne' (ht _).ne',Finset.sum_sub_distrib]
    linarith
  have hsub := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦
    Real.log_le_sub_one_of_pos (div_pos (hqpos i) (ht i)))
  change (∑ i, Real.log (f i)) ≤ ∑ i, (f i-1) at hsub
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hsub
  have hf : (n:ℝ) ≤ ∑ i, f i := by linarith
  have hbound : (∑ i, f i) ≤ (2/(q.2.1-q.1))*∑ i, (density p (x i))⁻¹ := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    unfold f
    rw [div_eq_mul_inv]
    exact mul_le_mul_of_nonneg_right (density_bounds hq (x i)).2 (inv_nonneg.mpr (ht i).le)
  have hw : 0 < q.2.1-q.1 := sub_pos.mpr hq.1
  have hh := hf.trans hbound
  rw [div_mul_eq_mul_div,le_div_iff₀ hw] at hh
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  rw [show 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹) =
    2*(∑ i, (density p (x i))⁻¹)/(n:ℝ) by ring]
  exact (le_div_iff₀ hn').mpr (by linarith [mul_comm (n:ℝ) (q.2.1-q.1)])


/-- Global maximization at all sufficiently large sample sizes. Unlike
requiring an all-free maximum at n=1, this is not vacuous at the
triangular face: the singleton-sample likelihood is unbounded. -/
@[expose] def FaceGlobalFits {p : Param} (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω ∈ domain ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω)

theorem face_compact_containment {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K := by
  let ν := law (a,b,b)
  let hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  let := law_probability_domain hp
  let f := fun x ↦ (density (a,b,b) x)⁻¹
  let H := 2*(|(∫ x, f x ∂ν)|+1)
  let l := (b-a)/2
  have hl : 0 < l := by dsimp [l]; linarith
  have hH : 0 < H := by dsimp [H]; positivity
  let K : Set Param := (Icc (a-H) (b+H) ×ˢ
    Icc (a-H) (b+H) ×ˢ Icc (a-H) (b+H)) ∩
    {q | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1}
  have hclosed : IsClosed {q : Param | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1} :=
    (isClosed_le continuous_const (continuous_snd.fst.sub continuous_fst)).inter
      ((isClosed_le continuous_fst continuous_snd.snd).inter
        (isClosed_le continuous_snd.snd continuous_snd.fst))
  refine ⟨K,(isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right hclosed,?_,?_⟩
  · intro q hq
    exact ⟨by have h := hq.2.1; linarith, hq.2.2⟩
  have hleft : 0 < ν.real (Ioc a (a+(b-a)/4)) := by
    change 0 < (law (a,b,b)).real (Ioc a (a+(b-a)/4))
    rw [measureReal_def,collision_right_mass hab (by linarith) (by linarith),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _))]
    exact div_pos (sq_pos_of_pos (by linarith)) (sq_pos_of_pos (by linarith))
  have hright : 0 < ν.real (Ioc (b-(b-a)/4) b) := by
    change 0 < (law (a,b,b)).real (Ioc (b-(b-a)/4) b)
    rw [show Ioc (b-(b-a)/4) b = Ioc a b \ Ioc a (b-(b-a)/4) by
      ext x
      simp only [mem_Ioc,mem_diff]
      constructor
      · intro h
        exact ⟨⟨by linarith [h.1],h.2⟩,fun h' ↦ (not_le_of_gt h.1) h'.2⟩
      · rintro ⟨h,hn⟩
        exact ⟨lt_of_not_ge (fun hx ↦ hn ⟨h.1,hx⟩),h.2⟩]
    rw [measureReal_sdiff (Ioc_subset_Ioc_right (by linarith)) measurableSet_Ioc]
    simp only [measureReal_def]
    rw [collision_right_mass hab hab.le le_rfl,collision_right_mass hab (by linarith) (by linarith),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _)),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _))]
    have hd : b-a ≠ 0 := sub_ne_zero.mpr hab.ne'
    field_simp [hd]
    nlinarith [sq_pos_of_pos (sub_pos.mpr hab)]
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (collision_right_support hab)
  obtain ⟨N,hN⟩ := eventually_atTop.mp hm
  have hmax : ∀ᵐ ω ∂P, ∀ n : ℕ, N≤n → m.estimate n ω ∈ domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : N≤n
    · exact (hN n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun _ h ↦ (hn h).elim
  have hmean := s.empiricalMean_tendsto_ae (show Measurable f from (density_measurable _).inv)
    (face_reciprocal_integrable hab)
  filter_upwards [hsupp,hmax,hmean,band_eventually_hit s measurableSet_Ioc hleft,
    band_eventually_hit s measurableSet_Ioc hright] with ω hw hmax' hmean' hL hR
  have hu : (∫ x, f x ∂ν) < |(∫ x, f x ∂ν)|+1 := by linarith [le_abs_self (∫ x, f x ∂ν)]
  filter_upwards [eventually_gt_atTop (0:ℕ),eventually_ge_atTop N,hL,hR,hmean'.eventually (Iio_mem_nhds hu)] with n hn hnN hL' hR' hmean''
  let q := m.estimate n ω
  have hq := (hmax' n hnN).1
  have hqmax := (hmax' n hnN).2
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hqmax (show (a,b,b) ∈ domain from hp)
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ domain_density_positive hp (hw i).1 (hw i).2).trans_le hcompare
  have hfeas (i : Fin n) := feasible_of_positive hpos i
  have hwidth := domain_width_bound hn (p := (a,b,b)) hp (fun i ↦ hw i) hq hcompare
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (density (a,b,b) (s.obs i ω))⁻¹)] at hwidth
  change q.2.1-q.1 ≤ 2*empiricalMean s f n ω at hwidth
  have hupper : q.2.1-q.1 ≤ H := by
    have h := hmean''
    change empiricalMean s f n ω < |(∫ x, f x ∂ν)|+1 at h
    dsimp [H]
    linarith
  obtain ⟨i,hi⟩ := hL'
  obtain ⟨j,hj⟩ := hR'
  have hfi := hfeas i
  have hfj := hfeas j
  have hlow : l ≤ q.2.1-q.1 := by
    change a < s.obs i ω ∧ s.obs i ω ≤ a+(b-a)/4 at hi
    change b-(b-a)/4 < s.obs j ω ∧ s.obs j ω ≤ b at hj
    dsimp [l]
    linarith [hfi.1,hfj.2,hi.2,hj.1]
  have hobs := hw i
  have hbox : a-H ≤ q.1 ∧ q.2.1 ≤ b+H := by
    exact ⟨by linarith [hfi.2,hobs.1],by linarith [hfi.1,hobs.2]⟩
  exact ⟨⟨⟨hbox.1, hq.1.le.trans hbox.2⟩,
    ⟨hbox.1.trans hq.1.le,hbox.2⟩,
    ⟨hbox.1.trans hq.2.1,hq.2.2.trans hbox.2⟩⟩,
    hlow,hq.2⟩

theorem face_ratio_integrable_mean_le {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ density q x / density (a,b,b) x) (law (a,b,b)) ∧
      (∫ x, density q x / density (a,b,b) x ∂law (a,b,b)) ≤ 1 := by
  have hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  have hnon (x : ℝ) := (density_bounds hq x).1
  have hqI := density_integrable_mass hq
  let f := fun x ↦ density q x / density (a,b,b) x
  have hi : Integrable f (law (a,b,b)) := by
    apply ((face_reciprocal_integrable hab).const_mul (2/(q.2.1-q.1))).mono_nonneg
      ((density_measurable q).div (density_measurable (a,b,b))).aestronglyMeasurable
      (ae_of_all _ fun x ↦ div_nonneg (hnon x) (density_bounds hp x).1)
    exact ae_of_all _ fun x ↦ by
      change density q x / density (a,b,b) x ≤ (2/(q.2.1-q.1))*(density (a,b,b) x)⁻¹
      rw [div_eq_mul_inv]
      exact mul_le_mul_of_nonneg_right (density_bounds hq x).2 (inv_nonneg.mpr (density_bounds hp x).1)
  refine ⟨hi,?_⟩
  change (∫ x, f x ∂law (a,b,b)) ≤ 1
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable (a,b,b)).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hI : Integrable (fun x ↦ (ENNReal.ofReal (density (a,b,b) x)).toReal • f x) volume := by
    exact (integrable_withDensity_iff_integrable_smul' (density_measurable (a,b,b)).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)).mp hi
  rw [← hqI.2]
  apply integral_mono hI hqI.1
  intro x
  change (ENNReal.ofReal (density (a,b,b) x)).toReal • f x ≤ density q x
  rw [ENNReal.toReal_ofReal (density_bounds hp x).1,smul_eq_mul]
  unfold f
  by_cases h : density (a,b,b) x=0
  · simp [h,hnon x]
  · rw [show density (a,b,b) x*(density q x/density (a,b,b) x)=density q x by field_simp]

theorem face_density_agreement_of_nonseparation {a b : ℝ} {q : Param}
    (hab : a<b) (hq : q ∈ domain)
    (hbad : 1 ≤ ∫ x, Real.sqrt (density q x/density (a,b,b) x) ∂law (a,b,b)) :
    density q =ᵐ[law (a,b,b)] density (a,b,b) := by
  let := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let r := fun x ↦ density q x/density (a,b,b) x
  let f := fun x ↦ Real.sqrt (r x)
  have hr := face_ratio_integrable_mean_le hab hq
  have hr0 (x : ℝ) : 0 ≤ r x :=
    div_nonneg (density_bounds hq x).1 (density_bounds ⟨hab,hab.le,le_rfl⟩ x).1
  have hsq (x : ℝ) : f x^2=r x := Real.sq_sqrt (hr0 x)
  have hf0 (x : ℝ) : 0 ≤ f x := Real.sqrt_nonneg _
  have hfM : Measurable f := Real.continuous_sqrt.measurable.comp
    ((density_measurable q).div (density_measurable (a,b,b)))
  have hle (x : ℝ) : 2*f x ≤ r x+1 := by nlinarith [hsq x,sq_nonneg (f x-1)]
  have hfI : Integrable f (law (a,b,b)) := by
    apply (hr.1.add (integrable_const 1)).mono_nonneg hfM.aestronglyMeasurable (ae_of_all _ hf0)
    exact ae_of_all _ fun x ↦ by change f x ≤ r x+1; linarith [hle x,hf0 x]
  let g := fun x ↦ r x+1-2*f x
  have hg0 (x : ℝ) : 0 ≤ g x := by dsimp [g]; linarith [hle x]
  have hgI : Integrable g (law (a,b,b)) := (hr.1.add (integrable_const 1)).sub (hfI.const_mul 2)
  have hgZ : (∫ x, g x ∂law (a,b,b))=0 := by
    apply le_antisymm _ (integral_nonneg hg0)
    change (∫ x, (r+(fun _ : ℝ ↦ (1:ℝ))) x - 2*f x ∂law (a,b,b)) ≤ 0
    rw [integral_sub (hr.1.add (integrable_const 1)) (hfI.const_mul 2)]
    change (∫ x, r x+1 ∂law (a,b,b)) - (∫ x, 2*f x ∂law (a,b,b)) ≤ 0
    rw [integral_add hr.1 (integrable_const 1),integral_const,integral_const_mul]
    simp only [probReal_univ,smul_eq_mul,one_mul]
    change 1 ≤ ∫ x, f x ∂law (a,b,b) at hbad
    have hh := hr.2
    change (∫ x, r x ∂law (a,b,b)) ≤ 1 at hh
    linarith
  have hzero := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hg0) hgI).mp hgZ
  filter_upwards [hzero,collision_right_support hab] with x hx hx'
  have hxg : g x=0 := hx
  have hf1 : f x=1 := by
    have he : (f x-1)^2=0 := by dsimp [g] at hxg; nlinarith [hsq x]
    nlinarith
  have hr1 : r x=1 := by rw [← hsq x,hf1]; norm_num
  exact (div_eq_iff (domain_density_positive (q := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ hx'.1 hx'.2).ne').mp hr1 |>.trans (one_mul _)

theorem face_density_agreement_volume {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (he : density q =ᵐ[law (a,b,b)] density (a,b,b)) :
    density q =ᵐ[volume] density (a,b,b) := by
  have hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  have he' := he
  rw [Filter.EventuallyEq,law,ae_withDensity_iff (density_measurable (a,b,b)).ennreal_ofReal] at he'
  have hle : ∀ᵐ x ∂(volume : Measure ℝ), density (a,b,b) x ≤ density q x := by
    filter_upwards [he'] with x hx
    by_cases h : density (a,b,b) x=0
    · rw [h]; exact (density_bounds hq x).1
    · rw [hx (ENNReal.ofReal_ne_zero_iff.mpr (lt_of_le_of_ne (density_bounds hp x).1 (Ne.symm h)))]
  have hpI := density_integrable_mass hp
  have hqI := density_integrable_mass hq
  have hz : (∫ x, density q x-density (a,b,b) x)=0 := by
    rw [integral_sub hqI.1 hpI.1,hqI.2,hpI.2,sub_self]
  have hh := (integral_eq_zero_iff_of_nonneg_ae (hle.mono fun _ h ↦ sub_nonneg.mpr h)
    (hqI.1.sub hpI.1)).mp hz
  filter_upwards [hh] with x hx
  exact sub_eq_zero.mp hx

theorem face_density_identifiable {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (he : density q =ᵐ[law (a,b,b)] density (a,b,b)) : q=(a,b,b) := by
  have hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  have he' := face_density_agreement_volume hab hq he
  have hleft {r t : Param} (hr : r ∈ domain) (ht : t ∈ domain)
      (he : density r =ᵐ[volume] density t) : t.1 ≤ r.1 := by
    by_contra! hn
    obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he (lt_min hr.1 hn)
    have hpos := domain_density_positive hr hx.1 (hx.2.trans_le (min_le_left _ _))
    have hz : density t x=0 := by
      unfold density
      rw [ite_eq_left (Or.inl (hx.2.trans_le (min_le_right _ _)))]
    rw [hxE,hz] at hpos
    exact lt_irrefl _ hpos
  have hright {r t : Param} (hr : r ∈ domain) (ht : t ∈ domain)
      (he : density r =ᵐ[volume] density t) : r.2.1 ≤ t.2.1 := by
    by_contra! hn
    obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he (max_lt hr.1 hn)
    have hpos := domain_density_positive hr ((le_max_left _ _).trans_lt hx.1) hx.2
    have hz : density t x=0 := by
      unfold density
      rw [ite_eq_left (Or.inr ((le_max_right _ _).trans_lt hx.1))]
    rw [hxE,hz] at hpos
    exact lt_irrefl _ hpos
  have hA := le_antisymm (hleft hp hq he'.symm) (hleft hq hp he')
  have hB := le_antisymm (hright hq hp he') (hright hp hq he'.symm)

  rcases q with ⟨A,B,C⟩
  change A=a at hA
  change B=b at hB
  subst A
  subst B
  change a<b ∧ a≤C ∧ C≤b at hq
  by_cases hC : C=a
  · subst C
    obtain ⟨x,hx,hex⟩ := ae_exists_Ioo he' (show a<(a+b)/2 by linarith)
    obtain ⟨y,hy,hey⟩ := ae_exists_Ioo he' (show (a+b)/2<b by linarith)
    rw [collision_left_density hab hx.1.le (by linarith [hx.2]),
      collision_right_density hab hx.1.le (by linarith [hx.2])] at hex
    rw [collision_left_density hab (by linarith [hy.1]) hy.2.le,
      collision_right_density hab (by linarith [hy.1]) hy.2.le] at hey
    have hr : 0 < 2/(b-a)^2 := div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))
    have hxy : x<y := hx.2.trans hy.1
    have h1 := mul_pos hr (sub_pos.mpr hxy)
    exfalso
    nlinarith
  have hca : a<C := lt_of_le_of_ne hq.2.1 (Ne.symm hC)
  obtain ⟨x,hx,hxE⟩ := ae_exists_Ioo he' hca
  rw [rising_density hca hq.2.2 hx.1.le hx.2.le,
    collision_right_density hab hx.1.le (hx.2.le.trans hq.2.2)] at hxE
  have h := mul_right_cancel₀ (sub_ne_zero.mpr hx.1.ne') hxE
  have h1 : (b-a)*(C-a) ≠ 0 := mul_ne_zero (sub_ne_zero.mpr hab.ne') (sub_ne_zero.mpr hca.ne')
  have h2 : (b-a)^2 ≠ 0 := pow_ne_zero _ (sub_ne_zero.mpr hab.ne')
  have hh := (div_eq_div_iff h1 h2).mp h
  have hC' : C=b := by nlinarith [mul_pos (sub_pos.mpr hab) (show 0 < |C-b|+1 by positivity)]
  simp [hC']


theorem face_sqrt_ratio_strict {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (hne : q ≠ (a,b,b)) :
    (∫ x, Real.sqrt (density q x/density (a,b,b) x) ∂law (a,b,b)) < 1 := by
  by_contra! h
  exact hne (face_density_identifiable hab hq (face_density_agreement_of_nonseparation hab hq h))

theorem face_compact_sqrt_separation {a b : ℝ} (hab : a<b)
    (K : Set Param) (_hK : IsCompact K) (hdom : K ⊆ domain)
    {z : Param} (hz : z ∈ K) (hne : z ≠ (a,b,b)) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g (law (a,b,b)) ∧
      (∀ᵐ x ∂law (a,b,b), ∀ q ∈ K ∩ U, Real.sqrt (density q x / density (a,b,b) x) ≤ g x) ∧
      (∫ x, g x ∂law (a,b,b)) < 1 := by
  let ν := law (a,b,b)
  let := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let : NullSingletonClass ν := by unfold ν law; infer_instance
  have hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  have hzD := hdom hz
  let w := z.2.1-z.1
  have hw : 0 < w := sub_pos.mpr hzD.1
  let e : ℕ → ℝ := fun n ↦ w/(4*((n:ℝ)+1))
  have he (n : ℕ) : 0 < e n := by dsimp [e]; positivity
  have hew (n : ℕ) : 4*e n ≤ w := by
    dsimp [e]
    rw [← mul_div_assoc,div_le_iff₀ (by positivity : 0 < 4*((n:ℝ)+1))]
    nlinarith [Nat.cast_nonneg (α := ℝ) n]
  have helim : Tendsto e atTop (𝓝 0) := by
    have hnat : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
      by
        simpa [Function.comp_def,Nat.cast_add,Nat.cast_one] using (tendsto_natCast_atTop_atTop (R := ℝ)).comp (tendsto_add_atTop_nat 1)
    have h := (hnat.const_mul_atTop (by norm_num : 0 < (4:ℝ))).inv_tendsto_atTop.const_mul w
    simpa [e,div_eq_mul_inv] using h
  let f : ℕ → ℝ → ℝ := fun n x ↦ Real.sqrt (upperDensity z (e n) x/density (a,b,b) x)
  have hf (n : ℕ) : Measurable (f n) :=
    Real.continuous_sqrt.measurable.comp ((upperDensity_measurable z (e n)).div (density_measurable (a,b,b)))
  let B : ℝ → ℝ := fun x ↦ 1+4/w*(density (a,b,b) x)⁻¹
  have hB : Integrable B ν := (integrable_const 1).add ((face_reciprocal_integrable hab).const_mul _)
  have hfb (n : ℕ) : ∀ᵐ x ∂ν, ‖f n x‖ ≤ B x := by
    filter_upwards [collision_right_support hab] with x hx
    have hd := domain_density_positive hp hx.1 hx.2
    have hU := upperDensity_bounds (hew n) (he n) x
    have hq := div_nonneg hU.1 hd.le
    have hle := div_le_div_of_nonneg_right hU.2 hd.le
    have hsq := Real.sq_sqrt hq
    unfold B f
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    have heq : 4/w*(density (a,b,b) x)⁻¹ = 4/(z.2.1-z.1)/density (a,b,b) x := by dsimp [w]; ring
    rw [heq]
    nlinarith [sq_nonneg (Real.sqrt (upperDensity z (e n) x/density (a,b,b) x)-1),
      Real.sqrt_nonneg (upperDensity z (e n) x/density (a,b,b) x)]
  have hnotAtom (y : ℝ) : ∀ᵐ x ∂ν, x ≠ y := by
    rw [ae_iff]
    simp
  have hflim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ f n x) atTop
      (𝓝 (Real.sqrt (density z x/density (a,b,b) x))) := by
    filter_upwards [hnotAtom z.1,hnotAtom z.2.1,hnotAtom z.2.2] with x h1 h2 h3
    exact Real.continuous_sqrt.continuousAt.tendsto.comp
      (((upperDensity_tendsto hzD h1 h2 h3).comp helim).div_const _)
  have hint := tendsto_integral_of_dominated_convergence B (fun n ↦ (hf n).aestronglyMeasurable)
    hB hfb hflim
  have hstrict := face_sqrt_ratio_strict hab hzD hne
  obtain ⟨n,hn⟩ := (hint.eventually (Iio_mem_nhds hstrict)).exists
  refine ⟨Metric.ball z (e n), f n, Metric.isOpen_ball,Metric.mem_ball_self (he n),
    hf n,hB.mono' (hf n).aestronglyMeasurable (hfb n),?_,hn⟩
  exact ae_of_all _ fun x q hq ↦ Real.sqrt_le_sqrt
    (div_le_div_of_nonneg_right (density_le_upper (hdom hq.1) (hew n) (he n) hq.2 x)
      (density_bounds hp x).1)

theorem domain_sqrt_ratio_competitive {n : ℕ} {x : Fin n → ℝ} {p q : Param}
    (hp : p ∈ domain)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density q (x i)/density p (x i)) := by
  have ht (i : Fin n) : 0 < density p (x i) :=
    domain_density_positive hp (hx i).1 (hx i).2
  have hpos : 0 < likelihood x q :=
    (Finset.prod_pos fun i _ ↦ ht i).trans_le hmax
  have hqpos (i : Fin n) : 0 < density q (x i) := by
    by_contra! h
    have hz := le_antisymm h (density_bounds hq (x i)).1
    have hz' : likelihood x q = 0 := Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ ht i) hmax
  unfold likelihood at hlog
  rw [Real.log_prod (fun i _ ↦ (ht i).ne'),Real.log_prod (fun i _ ↦ (hqpos i).ne')] at hlog
  let f (i : Fin n) := Real.sqrt (density q (x i)/density p (x i))
  have hf (i : Fin n) : 0 < f i := Real.sqrt_pos.mpr (div_pos (hqpos i) (ht i))
  have he (i : Fin n) : Real.log (f i) =
      (Real.log (density q (x i))-Real.log (density p (x i)))/2 := by
    unfold f
    rw [Real.log_sqrt (div_nonneg (hqpos i).le (ht i).le),Real.log_div (hqpos i).ne' (ht i).ne']
  have hsum : 0 ≤ ∑ i, Real.log (f i) := by
    simp_rw [he,← Finset.sum_div,Finset.sum_sub_distrib]
    linarith
  have hsub := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ Real.log_le_sub_one_of_pos (hf i))
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hsub
  change (n:ℝ) ≤ ∑ i, f i
  linarith

theorem face_global_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) : Consistent P m.estimate (a,b,b) := by
  let := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  obtain ⟨K,hK,hdom,hcont⟩ := face_compact_containment hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let A := K ∩ (Metric.ball (a,b,b) ε)ᶜ
  have hAc : IsCompact A := hK.inter_right Metric.isOpen_ball.isClosed_compl
  have hsep (z : A) := face_compact_sqrt_separation hab K hK hdom z.prop.1
    (show z.val ≠ (a,b,b) from fun h ↦ z.prop.2 (h ▸ Metric.mem_ball_self hε))
  choose U g ho hz hmm hgi hbound hgap using hsep
  obtain ⟨F,hF⟩ := hAc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hall : ∀ᵐ ω ∂P, ∀ i : F, Tendsto (fun n ↦ empiricalMean s (g i) n ω)
      atTop (𝓝 (∫ x, g i x ∂law (a,b,b))) :=
    ae_all_iff.mpr fun i ↦ s.empiricalMean_tendsto_ae (hmm i) (hgi i)
  have henv : ∀ᵐ ω ∂P, ∀ (i : F) (j : ℕ), ∀ q ∈ K ∩ U i,
      Real.sqrt (density q (s.obs j ω)/density (a,b,b) (s.obs j ω)) ≤ g i (s.obs j ω) := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    have h := hbound i
    rw [← (s.law j).map_eq] at h
    exact ae_of_ae_map (s.law j).aemeasurable h
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (collision_right_support hab)
  obtain ⟨N,hN⟩ := eventually_atTop.mp hm
  have hmax : ∀ᵐ ω ∂P, ∀ n : ℕ, N≤n → m.estimate n ω ∈ domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : N≤n
    · exact (hN n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  let G (n : ℕ) : Set Ω := {ω | m.estimate n ω ∈ Metric.ball (a,b,b) ε}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact ((m.measurable_estimate n) Metric.isOpen_ball.measurableSet).nullMeasurableSet
    · filter_upwards [hcont,hall,henv,hsupp,hmax] with ω hSω hω henv' hx hmax'
      have hgood : ∀ᶠ n in atTop, ∀ i : F, empiricalMean s (g i) n ω < 1 :=
        eventually_all.mpr fun i ↦ (hω i).eventually (Iio_mem_nhds (hgap i))
      filter_upwards [hSω,hgood,eventually_gt_atTop (0:ℕ),eventually_ge_atTop N] with n hnS hng hn hnN
      by_contra hnot
      have hA : m.estimate n ω ∈ A := ⟨hnS,hnot⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
      obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
      let q := m.estimate n ω
      have hcompare : likelihood (fun j : Fin n ↦ s.obs j ω) (a,b,b) ≤
          likelihood (fun j : Fin n ↦ s.obs j ω) q :=
        (hmax' n hnN).2 (show (a,b,b) ∈ domain from ⟨hab,hab.le,le_rfl⟩)
      have hsum := domain_sqrt_ratio_competitive (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ (fun j ↦ hx j) (hmax' n hnN).1 hcompare
      have hsum' : (n:ℝ) ≤ ∑ j : Fin n, g i (s.obs j ω) := by
        apply hsum.trans
        apply Finset.sum_le_sum
        intro j _
        exact henv' ⟨i,hit⟩ j q ⟨hnS,hiU⟩
      have hmean : 1 ≤ empiricalMean s (g i) n ω := by
        unfold empiricalMean
        rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
        have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
        have hh := mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hn'.le)
        rwa [inv_mul_cancel₀ hn'.ne'] at hh
      exact (not_lt_of_ge hmean) (hng ⟨i,hit⟩)
  simpa only [G,Metric.mem_ball,Set.compl_ofPred,not_lt] using hG


/-- On the rising face, the upper support endpoint is the sample maximum. -/
theorem face_at_sample_max {n : ℕ} (hn : 0<n) {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : IsMaxOn (likelihood x) domain (a,b,b)) :
    ∃ i, x i=b := by
  classical
  by_contra! H
  have hn' : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨i,hi,hiMax⟩ := Finset.exists_max_image Finset.univ x hn'
  have ha := (hx i).1
  have hb := lt_of_le_of_ne (hx i).2 (H i)
  have hcmp := hm (show (a,x i,x i) ∈ domain from ⟨ha,ha.le,le_rfl⟩)
  have hstrict : likelihood x (a,b,b) < likelihood x (a,x i,x i) := by
    unfold likelihood
    apply Finset.prod_lt_prod₀
    · intro j _
      rw [collision_right_density hab (hx j).1.le (hx j).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))) (sub_pos.mpr (hx j).1)
    · intro j hj
      rw [collision_right_density hab (hx j).1.le (hx j).2,
        collision_right_density ha (hx j).1.le (hiMax j hj)]
      have hsq : (x i-a)^2 ≤ (b-a)^2 := by
        nlinarith [mul_nonneg (sub_nonneg.mpr hb.le) (show 0≤b-a+(x i-a) by linarith)]
      exact mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_left (by norm_num)
        (sq_pos_of_pos (sub_pos.mpr ha)) hsq) (sub_nonneg.mpr (hx j).1.le)
    · refine ⟨i,hi,?_⟩
      rw [collision_right_density hab ha.le hb.le,collision_right_density ha ha.le le_rfl]
      have hsq : (x i-a)^2 < (b-a)^2 := by
        nlinarith [mul_pos (sub_pos.mpr hb) (show 0<b-a+(x i-a) by linarith)]
      exact mul_lt_mul_of_pos_right (div_lt_div_of_pos_left (by norm_num)
        (sq_pos_of_pos (sub_pos.mpr ha)) hsq) (sub_pos.mpr ha)
  exact (not_lt_of_ge hcmp) hstrict

/-- Positive feasible observations at a maximizer with a noncolliding lower
endpoint have strictly positive left distances. -/
theorem feasible_left_strict {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ}
    (ha : a<c) (hb : c≤b) (hpos : 0<likelihood x (a,b,c)) :
    ∀ i, a<x i ∧ x i≤b := by
  intro i
  have h := feasible_of_positive hpos i
  have hne : x i ≠ a := by
    intro he
    have hz : density (a,b,c) (x i) = 0 := by
      rw [he,rising_density ha hb le_rfl ha.le,sub_self,mul_zero]
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  exact ⟨lt_of_le_of_ne h.1 hne.symm,h.2⟩

theorem face_left_score_zero {n : ℕ} {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : IsMaxOn (likelihood x) domain (a,b,b)) :
    (∑ i,leftRem (a,b,b) (x i))=∑ i,(x i-a)⁻¹ := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (t,b,b) (x i))
  have hD₁ (i : Fin n) : HasDerivAt (fun t ↦ Real.log (density (t,b,b) (x i)))
      (2/(b-a)-(x i-a)⁻¹) a := by
    have h1 := ((hasDerivAt_const a b).sub (hasDerivAt_id a)).log (sub_ne_zero.mpr hab.ne')
    have h2 := ((hasDerivAt_const a (x i)).sub (hasDerivAt_id a)).log (sub_ne_zero.mpr (hx i).1.ne')
    have h := (((hasDerivAt_const a (Real.log 2)).sub (h1.const_mul 2)).add h2)
    have h' : HasDerivAt (fun t : ℝ ↦ Real.log 2-2*Real.log (b-t)+Real.log (x i-t))
      (2/(b-a)-(x i-a)⁻¹) a := by
      convert h using 1
      · rfl
      · simp [div_eq_mul_inv]; ring
    apply h'.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hab,Iio_mem_nhds (hx i).1] with t ht htx
    rw [collision_right_density ht htx.le (hx i).2,
      Real.log_mul (div_ne_zero (by norm_num) (pow_ne_zero _ (sub_ne_zero.mpr ht.ne')))
        (sub_ne_zero.mpr htx.ne'),
      Real.log_div (by norm_num) (pow_ne_zero _ (sub_ne_zero.mpr ht.ne')),
      Real.log_pow]
    ring
  have hD : HasDerivAt f (∑ i, (2/(b-a)-(x i-a)⁻¹)) a := by
    convert HasDerivAt.sum (u := Finset.univ) (fun i _ ↦ hD₁ i) using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f a := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 a, ∀ i : Fin n, t<x i :=
      eventually_all.mpr fun i ↦ Iio_mem_nhds (hx i).1
    filter_upwards [Iio_mem_nhds hab,hnear] with t ht htx
    have hcmp := hm (show (t,b,b) ∈ domain from ⟨ht,ht.le,le_rfl⟩)
    have hp (i : Fin n) : 0<density (t,b,b) (x i) := by
      rw [collision_right_density ht (htx i).le (hx i).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr ht))) (sub_pos.mpr (htx i))
    have hq (i : Fin n) : 0<density (a,b,b) (x i) := by
      rw [collision_right_density hab (hx i).1.le (hx i).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))) (sub_pos.mpr (hx i).1)
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hp i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hp i).ne'),Real.log_prod (fun i _ ↦ (hq i).ne')] at hlog
    exact hlog
  have h := hloc.hasDerivAt_eq_zero hD
  rw [Finset.sum_sub_distrib,sub_eq_zero] at h
  rw [←h]
  apply Finset.sum_congr rfl
  intro i _
  rw [leftRem_max,max_eq_right (hx i).2]
  change (b-a)⁻¹+(b-a)⁻¹=2/(b-a)
  ring

/-- Lower score holds on both the interior and the right collision face. -/
theorem lower_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c≤b)
    (x : Fin n → ℝ) (hpos : 0<likelihood x (a,b,c))
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i))=∑ i,(x i-a)⁻¹ := by
  have hx := feasible_left_strict ha hb hpos
  rcases hb.eq_or_lt with h | h
  · subst c
    exact face_left_score_zero ha x hx hm
  · apply left_score_zero ha h x _ hm
    intro i
    refine ⟨(hx i).1,lt_of_le_of_ne (hx i).2 ?_⟩
    intro he
    have hz : density (a,b,c) (x i) = 0 := by
      rw [he,density_right (p := (a,b,c)) ha h h.le le_rfl,sub_self,mul_zero]
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)

end Asymptotics.Endpoint.Triang

end
