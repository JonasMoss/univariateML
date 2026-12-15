module

public import Asymptotics.Families.GenBetaEdge
public import Asymptotics.Families.GenBetaMovingLimit
public import Asymptotics.Families.GenBetaJointSign
import all Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Local strict concavity for a generalized beta fit with one moving endpoint

The coordinates are the change in negative log scale, power and lower
shape. The upper shape is held above one. At or below two, curvature
in a direction moving the endpoint has a negative pole with infinite
mean magnitude. A linear envelope controls the positive part uniformly.

## Deviations

The sample is in the true log distance coordinate. This theorem gives
strict concavity on feasible parameters in a fixed ball about truth.
Global localization is a separate argument.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJointCurvature

open GenBetaPowerLocal GenBetaMoving EndpointCurvature OneSidedCurvature

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V}

private def valid (x : ℝ) : Set V := {z | z 0 < x ∧ 0 < z 1 ∧ 0 < z 2}

private noncomputable def term (p : V) (x : ℝ) (z : V) :=
  logKernel !₂[z 1, z 2, p 2] (x - z 0)

private noncomputable def curv (p : V) (x : ℝ) (z w : V) :=
  betaH (p 2) (x - z 0) (z 1) (z 2) (-(w 0)) (w 1) (w 2)

private noncomputable def slope (p : V) (x : ℝ) (z w : V) : ℝ :=
  deriv (fun t : ℝ ↦ term p x (z + t • w)) 0

private theorem slope_eq (p : V) (x : ℝ) (z w : V) (t : ℝ) :
    slope p x (z + t • w) w = deriv (fun u : ℝ ↦ term p x (z + u • w)) t := by
  have he : (fun u : ℝ ↦ term p x (z + t • w + u • w)) =
      fun u ↦ term p x (z + (t + u) • w) := by
    funext u
    rw [add_smul, add_assoc]
  rw [slope, he, deriv_comp_const_add (f := fun u : ℝ ↦ term p x (z + u • w)), add_zero]

private theorem curv_hom (p : V) (x : ℝ) (z w : V) (hw : w ≠ 0) :
    ‖w‖ ^ 2 * curv p x z (‖w‖⁻¹ • w) = curv p x z w := by
  have hn := norm_ne_zero_iff.mpr hw
  simp only [curv, betaH, PiLp.smul_apply, smul_eq_mul, div_eq_mul_inv]
  field_simp

private theorem lines (hp : p ∈ positiveDomain) :
    LineDerivatives valid (term p) (slope p) (curv p) := by
  intro x z w t hw ht
  have hy : Jet (fun u : ℝ ↦ x - (z + u • w) 0) t (-(w 0)) 0 := by
    convert Jet.affine (x - z 0) (-(w 0)) t using 1
    funext u
    simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
    ring
  have hj (i : Fin 3) : Jet (fun u : ℝ ↦ (z + u • w) i) t (w i) 0 := by
    simpa only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul, mul_comm (w i)]
      using Jet.affine (z i) (w i) t
  obtain ⟨d,hd⟩ := beta_jet hy (hj 1) (hj 2) (sub_pos.mpr ht.1) ht.2.1 ht.2.2 hp.2.2
  have he : (fun u : ℝ ↦ term p x (z + u • w)) = fun u : ℝ ↦
      beta (p 2) (x - (z + u • w) 0) ((z + u • w) 1) ((z + u • w) 2) := by
    funext u
    simp [term, logKernel, beta]
    ring
  simp only [slope_eq, curv_hom p x _ w hw, he]
  exact ⟨hd.first.differentiableAt.hasDerivAt, hd.second⟩

private theorem cont (hp : p ∈ positiveDomain) (x : ℝ) (z : V × V) (hz : z.1 ∈ valid x) :
    ContinuousAt (fun u : V × V ↦ curv p x u.1 u.2) z := by
  have ha : 0 < z.1 1 := hz.2.1
  have hb : 0 < z.1 2 := hz.2.2
  have he := (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos ha (sub_pos.mpr hz.1)))).ne'
  have hn : ContinuousAt (fun u : V × V ↦ normal (u.1 2) (p 2)) z := by
    have h1 := (TrGamma.analyticAt_psi (add_pos hb hp.2.2)).deriv.continuousAt
    have h2 := (TrGamma.analyticAt_psi hb).deriv.continuousAt
    exact (h1.comp (f := fun u : V × V ↦ u.1 2 + p 2) (by fun_prop)).sub
      (h2.comp (f := fun u : V × V ↦ u.1 2) (by fun_prop))
  have ha' := ha.ne'
  simp only [curv, betaH]
  refine ((ContinuousAt.add ?_ (hn.mul ?_)).sub ?_).add ?_ <;> fun_prop

private noncomputable def rad (p : V) := min 1 (min (p 0 / 2) (p 1 / 2))

private theorem rad_pos (hp : p ∈ positiveDomain) : 0 < rad p :=
  lt_min one_pos (lt_min (half_pos hp.1) (half_pos hp.2.1))

private theorem bounds {z : V}
    (hz : z ∈ Metric.ball (!₂[0, p 0, p 1] : V) (rad p)) :
    -1 < z 0 ∧ z 1 ∈ Icc (rad p) (p 0 + p 1 + 1) ∧ z 2 ∈ Icc (rad p) (p 0 + p 1 + 1) := by
  have h (i : Fin 3) : |z i - (!₂[0, p 0, p 1] : V) i| < rad p := by
    rw [Metric.mem_ball, dist_eq_norm] at hz
    simpa [Real.norm_eq_abs] using (PiLp.norm_apply_le (z - (!₂[0, p 0, p 1] : V)) i).trans_lt hz
  have h0 : -rad p < z 0 - 0 := (abs_lt.mp (h 0)).1
  have h1 : -rad p < z 1 - p 0 ∧ z 1 - p 0 < rad p := abs_lt.mp (h 1)
  have h2 : -rad p < z 2 - p 1 ∧ z 2 - p 1 < rad p := abs_lt.mp (h 2)
  have hb : rad p ≤ 1 ∧ rad p ≤ p 0 / 2 ∧ rad p ≤ p 1 / 2 := by
    simp only [← le_min_iff, rad, le_refl]
  refine ⟨?_, ⟨?_,?_⟩, ⟨?_,?_⟩⟩ <;> linarith

private theorem integrable_id (hp : p ∈ positiveDomain) :
    Integrable (fun x ↦ x) (physicalLaw 0 p) := by
  rw [physicalLaw_map]
  apply (integrable_map_measure measurable_id.aestronglyMeasurable
    (show Measurable (fun y : ℝ ↦ 0 + exp y) by fun_prop).aemeasurable).mpr
  simpa [Function.comp_def] using integrable_exp hp (t := 1) (by linarith [hp.2.2])

omit [IsProbabilityMeasure P] in
private theorem negative (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (s : IIDSample P (physicalLaw 0 p)) :
    NegativeOn s !₂[0, p 0, p 1] valid (curv p) (Metric.sphere 0 1) := by
  let := physicalLaw_probability hp 0
  have edge := (GenBetaEdge.edge hp).1
  have hr := rad_pos hp
  have hA : 0 < (p 2 - 1) / 8 := by linarith
  obtain ⟨C,hC⟩ := beta_upper (B := p 0 + p 1 + 1) hr hq
  have hb (x : ℝ) (z : V) (hx : z 0 < x)
      (hz : z ∈ Metric.ball (!₂[0, p 0, p 1] : V) (rad p)) (v : V)
      (hv : v ∈ Metric.sphere (0 : V) 1) :
      curv p x z v ≤ C + 2 * (x + 1) - (p 2 - 1) / 8 * (-v 0 / (x - z 0)) ^ 2 := by
    rw [Metric.mem_sphere, dist_zero_right] at hv
    have h (i : Fin 3) : |v i| ≤ 1 := by
      simpa [Real.norm_eq_abs, hv] using PiLp.norm_apply_le v i
    obtain ⟨h0,h1,h2⟩ := bounds (p := p) hz
    refine (hC _ h1 _ h2 _ (sub_pos.mpr hx) (-(v 0)) (v 1) (v 2)
      (by simpa using h 0) (h 1) (h 2)).trans ?_
    gcongr
    linarith
  have hi : Integrable (fun x : ℝ ↦ C + 2 * (x + 1)) (physicalLaw 0 p) :=
    (integrable_const C).add (((integrable_id hp).add (integrable_const 1)).const_mul 2)
  apply uniform_negative_event s (isCompact_sphere _ _) hr _ _ _ _ _ hi
  · exact ae_of_all _ fun x z hz v hv ↦
      (hb x z hz.1.1 hz.2 v hv).trans (sub_le_self _ (by positivity))
  · intro v hv
    rcases le_or_gt (p 2) 2 with ha2 | ha2
    swap
    · exact fun _ ↦ by simpa [curv] using GenBetaJointSign.regular_negative hp ha2 v hv
    apply negative_test_of_power_edge (y := id) measurable_id edge.distance_pos
      edge.coefficient_pos ha2 edge.tail hi hA (u := -(v 0))
    · filter_upwards [edge.distance_pos] with x hx
      simpa using hb x !₂[0, p 0, p 1] hx (Metric.mem_ball_self hr) v hv
    · intro hzero _
      simpa [curv] using GenBetaJointSign.pure_negative hp hq v hv (neg_eq_zero.mp hzero)
  · filter_upwards [edge.distance_pos] with x hx
    exact ⟨hx, hp.1, hp.2.1⟩
  · intro x
    exact (isOpen_lt (PiLp.continuous_apply 2 _ 0) continuous_const).inter
      ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
        (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)))
  · intro z _
    change MeasurableSet ({x : ℝ | z 0 < x} ∩ ({x : ℝ | 0 < z 1} ∩ {x : ℝ | 0 < z 2}))
    exact (measurableSet_lt measurable_const measurable_id).inter
      ((measurableSet_lt measurable_const measurable_const).inter
        (measurableSet_lt measurable_const measurable_const))
  · intro z _ w _
    unfold curv betaH
    fun_prop
  · exact fun x z hz ↦ (cont hp x z hz.1.1).continuousWithinAt

omit [IsProbabilityMeasure P] in
private theorem feasible_eq (hp : p ∈ positiveDomain) (s : IIDSample P (physicalLaw 0 p))
    {r : ℝ} (hr : r ∈ Ioc 0 (rad p)) (n : ℕ) (ω : Ω) :
    feasible s valid !₂[0, p 0, p 1] r n ω =
      Metric.ball (!₂[0, p 0, p 1] : V) r ∩ {z | ∀ i : Fin n, z 0 < s.obs i ω} := by
  ext z
  constructor
  · exact fun h ↦ ⟨h.1, fun i ↦ (h.2 i.1 (Finset.mem_range.mpr i.2)).1⟩
  · intro h
    obtain ⟨_,h1,h2⟩ := bounds (p := p) (Metric.ball_subset_ball hr.2 h.1)
    exact ⟨h.1, fun i hi ↦ ⟨h.2 ⟨i,Finset.mem_range.mp hi⟩,
      (rad_pos hp).trans_le h1.1, (rad_pos hp).trans_le h2.1⟩⟩

/-- Almost surely, eventually the total log likelihood is strictly
concave on the feasible part of a common neighborhood of truth. -/
theorem strictConcave_event_all (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball (!₂[0, p 0, p 1] : V) r ∩ {z | ∀ i : Fin n, z 0 < s.obs i ω})
          (fun z ↦ ∑ i : Fin n, logKernel !₂[z 1, z 2, p 2] (s.obs i ω - z 0)) := by
  have hc : ∀ r ∈ Ioc 0 (rad p), ∀ n ω,
      Convex ℝ (feasible s valid !₂[0, p 0, p 1] r n ω) := by
    intro r hr n ω
    rw [feasible_eq hp s hr, ofPred_forall]
    refine (convex_ball _ _).inter (convex_iInter fun i ↦ ?_)
    intro u hu v hv a b ha hb hab
    exact (convex_Iio (𝕜 := ℝ) (s.obs i ω)) hu hv ha hb hab
  obtain ⟨r,hr,G,hG,hg,hstrict⟩ := (negative hp hq s).strictConcave_event
    (lines hp) (rad_pos hp) hc
  refine ⟨r,hr.1,G,hG,hg,fun n ω hω ↦ ?_⟩
  rw [← feasible_eq hp s hr]
  have he : (fun z ↦ ∑ i : Fin n, logKernel !₂[z 1, z 2, p 2] (s.obs i ω - z 0)) =
      fun z ↦ ∑ i ∈ Finset.range n, term p (s.obs i ω) z := by
    funext z
    exact Fin.sum_univ_eq_sum_range (fun i ↦ term p (s.obs i ω) z) n
  rw [he]
  exact hstrict n ω hω

end Asymptotics.GenBetaJointCurvature
end
