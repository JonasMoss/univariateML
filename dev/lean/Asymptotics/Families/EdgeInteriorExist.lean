module

public import Asymptotics.Families.EdgeInteriorBox
public import Asymptotics.Families.EdgeInteriorFit

set_option linter.style.header false

/-! # Existence of global fits in the free-shape mixed coordinates

Recover the scaled join, width, log broad width and shape from a
physical maximizer. A positive likelihood forces admissibility at
zero width. The log ratio identity then transfers optimality.

## Deviations

The selected fit maximizes with probability tending to one in the
oriented half law. The data-only physical rule is expressed in
coordinates centered at truth for its limit theory. No moment
constraints or uniqueness are assumed.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {L φ K : ℝ → ℝ → ℝ} {C : ℝ → ℝ} {v c m : ℝ} {n : ℕ}

noncomputable def shapeRegular (v : ℝ) (n : ℕ) (z : ShapeTrial) : JointParam :=
  sqrt n • (WithLp.toLp 2 ![log z.2.2.1, z.2.2.2⁻¹] - (jointPoint v).truth)

private theorem recover_meas (v : ℝ) (n : ℕ) : Measurable (shapeRegular v n) := by
  let q (z : ShapeTrial) : Fin 2 → ℝ := ![log z.2.2.1, z.2.2.2⁻¹]
  have hq : Measurable q := by
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact measurable_snd.snd.fst.log
    · exact measurable_snd.snd.snd.inv
  have ht := (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp hq
  exact (ht.sub (measurable_const (a := (jointPoint v).truth))).const_smul (sqrt n)

private theorem trial_recover (hn : 0 < n) (v : ℝ) (z : ShapeTrial) :
    jointTrial v n (shapeRegular v n z) = WithLp.toLp 2 ![log z.2.2.1, z.2.2.2⁻¹] := by
  rw [jointTrial, shapeRegular, inv_smul_smul₀ (by positivity : sqrt n ≠ 0), add_sub_cancel]

private theorem recovered_exact {x : Fin n → ℝ} {z : ShapeTrial}
    (hs : ShapeOptimal K (L v) c m x z) (hm : 0 < m) (hv : 0 < v)
    (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ t, K u⁻¹ t = exp (-φ u t))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ t, L u (c * t) = φ u t)
    (hn : 0 < n) :
    FreeExact L (fun u ↦ log (C u)) φ v c m x (z.1 * (n * c)) (z.2.1 * n) (shapeRegular v n z) := by
  obtain ⟨hvalid, hb, ht, hd, hmax⟩ := hs
  have hn' : 0 < (n : ℝ) := by positivity
  have hu : m ≤ jointTrial v n (shapeRegular v n z) 1 := by
    rw [trial_recover hn]
    exact (le_inv_comm₀ ht hm).mp hvalid.2.2.2.2
  have ha : Admissible (fun i ↦ c * n * x i) (z.1 * (n * c)) (z.2.1 * n) := by
    refine ⟨mul_nonneg hvalid.1 hn'.le, ?_⟩
    intro he i
    have ha := (mul_eq_zero.mp he).resolve_right hn'.ne'
    have hx : z.1 ≤ x i := by
      by_contra! h
      have h0 := hd i
      simp [shapeDensity, ha, h] at h0
    exact (mul_le_mul_of_nonneg_right hx (by positivity : 0 ≤ (n : ℝ) * c)).trans_eq (by ring)
  have he : shapeTrial v c n (z.1 * (n * c)) (z.2.1 * n) (shapeRegular v n z) = z := by
    simp [shapeTrial, trial_recover hn, hn'.ne', hc.ne', exp_log hb]
  have hg := (shape_gain hv hc hcv hpos hp hk hz hL (x := x) hn ha (hm.trans_le hu)).2
  rw [he] at hg
  refine ⟨ha, hu, ?_⟩
  intro d a r had hr
  obtain ⟨hq, hy⟩ := shape_gain hv hc hcv hpos hp hk hz hL (x := x) hn had (hm.trans_le hr)
  rw [hg, hy]
  exact hmax _ (shapeTrial_valid hm had.1 hr) hq

/-- Any measurable rule that selects physical maximizers on attainment
gives a fit in the mixed coordinates. The true shape and peak enter
only in the standardization of its output. -/
theorem ShapeRule.free_fit {s : IIDSample P (halfLaw (L v) c)}
    {f : ∀ j : ℕ, (Fin j → ℝ) → ShapeTrial} (hf : ShapeRule K m f)
    (hl : ShapeLocalized s K v m) (k : ShapeKernel K m) (hv : m ≤ v)
    (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ t, K u⁻¹ t = exp (-φ u t))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ t, L u (c * t) = φ u t) :
    let a := fun n ω ↦ f n (fun i ↦ s.obs i ω)
    FreeFit s L (fun u ↦ log (C u)) φ v c m
      (fun n ω ↦ (a n ω).1 * (n * c)) (fun n ω ↦ (a n ω).2.1 * n)
      (fun n ω ↦ shapeRegular v n (a n ω)) := by
  have hv' := k.min_pos.trans_le hv
  have he (x : ℝ) (hx : 0 < x) : shapeDensity K x (0, 0, 1, v⁻¹) =
      halfDensity (L v) c x := by
    simp [shapeDensity, hx.not_gt, max_eq_left hx.le, hp v hv', hk v hv',
      hcv, halfDensity, hL v hv']
  intro a
  have ha (j) : AEMeasurable (a j) P :=
    (hf j).1.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  have hm := hf.physical_fit hl k hc hv he
  constructor
  · intro n
    exact ((ha n).fst.mul_const _).prodMk (((ha n).snd.fst.mul_const _).prodMk
      ((recover_meas v n).comp_aemeasurable (ha n)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with j hj
  exact measure_mono fun ω hbad hg ↦
    hbad (recovered_exact hg k.min_pos hv' hc hcv hpos hp hk hz hL hj)

variable [IsProbabilityMeasure P]

theorem power_free_exists (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    ∃ D A r, FreeFit s (power (powerScale v)) (fun u ↦ log (powerScale u))
      powPhi v (powerScale v) 1 D A r := by
  have hc := powerScale_pos (zero_lt_one.trans_le hv)
  obtain ⟨f, hf⟩ := power_shape_kernel.fit_rule
  refine ⟨_, _, _, hf.free_fit (power_shape_localized hv s) power_shape_kernel hv hc rfl
    (fun _ hu ↦ powerScale_pos hu) (fun _ hu ↦ power_shape_peak hu) ?_ ?_ ?_⟩
  · intro u hu x
    simp [powerK, hu.ne']
  · exact fun _ hu ↦ zero_rpow hu.ne'
  · intro u _ x
    rw [power, powPhi, mul_div_cancel_left₀ _ hc.ne']

theorem student_free_exists (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    ∃ D A r, FreeFit s (student (studentScale v)) (fun u ↦ log (studentScale u))
      stuPhi v (studentScale v) 2 D A r := by
  have hc := studentScale_pos (two_pos.trans_le hv)
  obtain ⟨f, hf⟩ := student_shape_kernel.fit_rule
  refine ⟨_, _, _, hf.free_fit (student_shape_localized hv s) student_shape_kernel hv hc rfl
    (fun _ hu ↦ studentScale_pos hu) (fun _ hu ↦ student_shape_peak hu) ?_ ?_ ?_⟩
  · intro u hu x
    simp [studentK, hu.ne']
  · simp [stuPhi]
  · intro u _ x
    rw [student, stuPhi, mul_div_cancel_left₀ _ hc.ne']

end Asymptotics.ThinEdge
