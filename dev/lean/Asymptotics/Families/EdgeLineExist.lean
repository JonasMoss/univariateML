module

public import Asymptotics.Families.EdgeLineCompact
import all Asymptotics.Families.EdgeInteriorBox
import all Asymptotics.Families.EdgeInteriorExist

set_option linter.style.header false

/-! # Global existence for a locally smooth free-shape restriction

Choose a measurable maximizer on the compact part of the restriction
near truth. The unconstrained likelihood gap ensures that every
competitor matching the true value also belongs to this part. The
maximizer therefore beats all feasible trials with high probability.

## Deviations

The compact set and the resulting selector may depend on the fixed
truth. The statement concerns existence in oriented units with
positive broad width and finite shape. Selection need only succeed
with probability tending to one.
-/

public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {L φ K : ℝ → ℝ → ℝ} {C : ℝ → ℝ} {v c m : ℝ} {n : ℕ}
    {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

private theorem line_exact {x : Fin n → ℝ} {T : Set ShapeTrial} {z : ShapeTrial}
    (k : ShapeKernel K m) (hv : 0 < v)
    (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ t, K u⁻¹ t = exp (-φ u t))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ t, L u (c * t) = φ u t)
    (hn : 0 < n)
    (he : ∀ i, shapeDensity K (x i) (0, 0, 1, v⁻¹) = halfDensity (L v) c (x i))
    (htruth : (0, 0, 1, v⁻¹) ∈ T)
    (hbox : ∀ y, ValidShape m y → (∀ i, 0 < shapeDensity K (x i) y) →
      0 ≤ ∑ i, log (shapeDensity K (x i) y / halfDensity (L v) c (x i)) →
        OnLine S y → y ∈ T)
    (hvz : ValidShape m z ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧ OnLine S z)
    (hmax : IsMaxOn (fun y ↦ ∏ i, shapeDensity K (x i) y) T z) :
    LineExact L (fun u ↦ log (C u)) φ v c m S x
      (z.1 * (n * c)) (z.2.1 * n) (shapeRegular v n z) := by
  obtain ⟨hvalid, hb, ht, hS⟩ := hvz
  have hm := k.min_pos
  have hd : 0 < ∏ i, halfDensity (L v) c (x i) :=
    Finset.prod_pos fun _ _ ↦ mul_pos hc (exp_pos _)
  have hle : (∏ i, halfDensity (L v) c (x i)) ≤ ∏ i, shapeDensity K (x i) z := by
    simp_rw [← he]
    exact hmax htruth
  have hdens (i : Fin n) : 0 < shapeDensity K (x i) z := by
    refine lt_of_le_of_ne (k.density_bounds hvalid _).1 fun e ↦ ?_
    exact (hd.trans_le hle).ne' (Finset.prod_eq_zero (Finset.mem_univ i) e.symm)
  have hn' : 0 < (n : ℝ) := by positivity
  have hu : m ≤ jointTrial v n (shapeRegular v n z) 1 := by
    rw [trial_recover hn]
    exact (le_inv_comm₀ ht hm).mp hvalid.2.2.2.2
  have ha : Admissible (fun i ↦ c * n * x i) (z.1 * (n * c)) (z.2.1 * n) := by
    refine ⟨mul_nonneg hvalid.1 hn'.le, ?_⟩
    intro heq i
    have ha := (mul_eq_zero.mp heq).resolve_right hn'.ne'
    have hx : z.1 ≤ x i := by
      by_contra! h
      have h0 := hdens i
      simp [shapeDensity, ha, h] at h0
    exact (mul_le_mul_of_nonneg_right hx (by positivity : 0 ≤ (n : ℝ) * c)).trans_eq (by ring)
  have hr : shapeTrial v c n (z.1 * (n * c)) (z.2.1 * n) (shapeRegular v n z) = z := by
    simp [shapeTrial, trial_recover hn, hn'.ne', hc.ne', exp_log hb]
  have hg := (shape_gain hv hc hcv hpos hp hk hz hL (x := x) hn ha (hm.trans_le hu)).2
  rw [hr] at hg
  refine ⟨ha, hu, onLine_trial.mp (hr.symm ▸ hS), ?_⟩
  intro d a r had hshape hs
  obtain ⟨hq, hy⟩ := shape_gain hv hc hcv hpos hp hk hz hL (x := x) hn had (hm.trans_le hshape)
  rw [hg, hy, log_gain_eq hc x z hdens]
  by_cases hnonneg : 0 ≤ ∑ i, log (shapeDensity K (x i) (shapeTrial v c n d a r) /
      halfDensity (L v) c (x i))
  · have hmem := hbox _ (shapeTrial_valid hm had.1 hshape) hq hnonneg (onLine_trial.mpr hs)
    rw [log_gain_eq hc x _ hq]
    exact log_le_log (div_pos (Finset.prod_pos fun i _ ↦ hq i) hd)
      (div_le_div_of_nonneg_right (hmax hmem) hd.le)
  exact (not_le.mp hnonneg).le.trans (log_nonneg ((one_le_div hd).mpr hle))

/-- A compact set of valid constrained parameters containing all feasible
trials in an open neighborhood of truth. -/
@[expose] def CompactRestriction (v m : ℝ) (S : ℝ → ℝ → JointParam → Prop) : Prop :=
  ∃ T U : Set ShapeTrial, IsCompact T ∧ IsOpen U ∧
      (0, 0, 1, v⁻¹) ∈ T ∧ (0, 0, 1, v⁻¹) ∈ U ∧
      (∀ z ∈ T, ValidShape m z ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧ OnLine S z) ∧
      (∀ z ∈ U, ValidShape m z → OnLine S z → z ∈ T)

theorem CompactRestriction.fit_exists (h : CompactRestriction v m S)
    {s : IIDSample P (halfLaw (L v) c)}
    (hl : ShapeLocalized s K v m) (k : ShapeKernel K m) (hv : m ≤ v)
    (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ t, K u⁻¹ t = exp (-φ u t))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ t, L u (c * t) = φ u t) :
    ∃ D A r, LineFit s L (fun u ↦ log (C u)) φ v c m S D A r := by
  have hv' := k.min_pos.trans_le hv
  have he (x : ℝ) (hx : 0 < x) : shapeDensity K x (0, 0, 1, v⁻¹) =
      halfDensity (L v) c x := by
    simp [shapeDensity, hx.not_gt, max_eq_left hx.le, hp v hv', hk v hv',
      hcv, halfDensity, hL v hv']
  obtain ⟨T, U, ht, hu, ht₀, hu₀, hd, hsub⟩ := h
  have husc := (k.density_usc k.peak_cont (fun _ h ↦ k.peak_pos h)).mono
    (show univ ×ˢ T ⊆ univ ×ˢ {z | ValidShape m z} from fun _ h ↦ ⟨h.1, (hd _ h.2).1⟩)
  choose f hf hmax using exists_measurable_product_argmax ht ⟨_, ht₀⟩
    (fun z hz x ↦ (k.density_bounds (hd z hz).1 x).1) husc
  let a := fun n ω ↦ f n (fun i ↦ s.obs i ω)
  have ha (j) : AEMeasurable (a j) P :=
    (hf j).comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  refine ⟨fun n ω ↦ (a n ω).1 * (n * c), fun n ω ↦ (a n ω).2.1 * n,
    fun n ω ↦ shapeRegular v n (a n ω), ?_, ?_⟩
  · intro n
    exact ((ha n).fst.mul_const _).prodMk (((ha n).snd.fst.mul_const _).prodMk
      ((recover_meas v n).comp_aemeasurable (ha n)))
  obtain ⟨γ, hγ, hloc⟩ := hl U hu hu₀
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hloc
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with j hj
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hgood
  obtain ⟨hm, hm'⟩ := hmax j (fun i ↦ s.obs i ω)
  apply hbad
  refine line_exact k hv' hc hcv hpos hp hk hz hL hj (fun i ↦ he _ (hx i)) ht₀ ?_
    (hd _ hm) hm'
  intro y hy hq hg hs
  exact hsub _ (hgood y hy hq ((mul_nonpos_of_nonpos_of_nonneg
    (neg_nonpos.mpr (Nat.cast_nonneg j)) hγ.le).trans hg)) hy hs

theorem LineChart.fit_exists (h : LineChart v S G) {s : IIDSample P (halfLaw (L v) c)}
    (hl : ShapeLocalized s K v m) (k : ShapeKernel K m) (hv : m ≤ v)
    (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ t, K u⁻¹ t = exp (-φ u t))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ t, L u (c * t) = φ u t) :
    ∃ D A r, LineFit s L (fun u ↦ log (C u)) φ v c m S D A r :=
  CompactRestriction.fit_exists (h.compact k.min_pos hv) hl k hv hc hcv hpos hp hk hz hL

variable [IsProbabilityMeasure P]

theorem power_line_exists_of_compact (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v)))
    (h : CompactRestriction v 1 S) :
    ∃ D A r, LineFit s (power (powerScale v)) (fun u ↦ log (powerScale u))
      powPhi v (powerScale v) 1 S D A r := by
  have hc := powerScale_pos (zero_lt_one.trans_le hv)
  refine h.fit_exists (power_shape_localized hv s) power_shape_kernel hv hc rfl
    (fun _ hu ↦ powerScale_pos hu) (fun _ hu ↦ power_shape_peak hu) ?_ ?_ ?_
  · intro u hu x
    simp [powerK, hu.ne']
  · exact fun _ hu ↦ zero_rpow hu.ne'
  · intro u _ x
    rw [power, powPhi, mul_div_cancel_left₀ _ hc.ne']

theorem student_line_exists_of_compact (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    (h : CompactRestriction v 2 S) :
    ∃ D A r, LineFit s (student (studentScale v)) (fun u ↦ log (studentScale u))
      stuPhi v (studentScale v) 2 S D A r := by
  have hc := studentScale_pos (two_pos.trans_le hv)
  refine h.fit_exists (student_shape_localized hv s) student_shape_kernel hv hc rfl
    (fun _ hu ↦ studentScale_pos hu) (fun _ hu ↦ student_shape_peak hu) ?_ ?_ ?_
  · intro u hu x
    simp [studentK, hu.ne']
  · simp [stuPhi]
  · intro u _ x
    rw [student, stuPhi, mul_div_cancel_left₀ _ hc.ne']

theorem power_line_exists (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) (h : LineChart v S G) :
    ∃ D A r, LineFit s (power (powerScale v)) (fun u ↦ log (powerScale u))
      powPhi v (powerScale v) 1 S D A r :=
  power_line_exists_of_compact hv s (h.compact one_pos hv)

theorem student_line_exists (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    (h : LineChart v S G) :
    ∃ D A r, LineFit s (student (studentScale v)) (fun u ↦ log (studentScale u))
      stuPhi v (studentScale v) 2 S D A r :=
  student_line_exists_of_compact hv s (h.compact two_pos hv)

end Asymptotics.ThinEdge
