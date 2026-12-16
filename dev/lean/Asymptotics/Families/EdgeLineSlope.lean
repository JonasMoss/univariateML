module

public import Asymptotics.Families.EdgeLineMargins
public import Asymptotics.Families.EdgeMomentJoin
import all Asymptotics.Families.EdgeMomentJoin
import Asymptotics.Families.BroadPower
import Asymptotics.Families.BroadStudent
import Asymptotics.Confine.Basic

set_option linter.style.header false

/-! # A common join slope for varying shape

Minimize the positive radial derivative on a compact rectangle of
trial shapes and interior residuals. One empirical count based on the
true law then works simultaneously throughout the shape interval.

## Deviations

Each fixed positive true shape gives its own neighborhood and slope.
The lower bound concerns the broad log likelihood alone.
-/

public section

open Real Set MeasureTheory Filter Topology

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {φ g : ℝ → ℝ → ℝ} {C : ℝ → ℝ} {v : ℝ}

private theorem common_secant (hv : 0 < v) (h : SmoothLoss φ g)
    (hp : ∀ u > 0, ∀ x > 0, 0 < g u x) :
    ∃ m > 0, ∀ u ∈ Icc (v / 2) (2 * v), ∀ a b : ℝ, 1 / 4 ≤ a → b ≤ 6 → a ≤ b →
      m * (b - a) ≤ φ u b - φ u a := by
  let K := Icc (v / 2) (2 * v) ×ˢ Icc (1 / 4 : ℝ) 6
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hsub : K ⊆ Ioi 0 ×ˢ Ioi 0 :=
    fun _ hx ↦ ⟨(half_pos hv).trans_le hx.1.1, lt_of_lt_of_le (by norm_num) hx.2.1⟩
  obtain ⟨x, hx, hmin⟩ := hK.exists_isMinOn
    ⟨(v, 1), ⟨by linarith, by linarith⟩, by norm_num⟩ (h.grad.mono hsub)
  refine ⟨g x.1 x.2, hp _ (hsub hx).1 _ (hsub hx).2, ?_⟩
  intro u hu a b ha hb hab
  rcases hab.eq_or_lt with rfl | hab
  · simp
  have hu' := (half_pos hv).trans_le hu.1
  have ha' : 0 < a := by linarith
  have hc : ContinuousOn (φ u) (Icc a b) :=
    h.cont.comp (continuous_const.prodMk continuous_id).continuousOn
      (fun z hz ↦ ⟨hu', ha'.le.trans hz.1⟩)
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope (φ u) (g u) hab hc
    (fun z hz ↦ h.deriv u hu' z (ha'.trans hz.1))
  apply (le_div_iff₀ (sub_pos.mpr hab)).mp
  rw [← he]
  exact hmin (show (u, z) ∈ K from ⟨hu, ha.trans hz.1.le, hz.2.le.trans hb⟩)

theorem SmoothLoss.line_join_slope (h : SmoothLoss φ g) (hv : 0 < v)
    (hp : ∀ u > 0, ∀ x > 0, 0 < g u x) (hr : ∀ u > 0, RadialLoss (L u) (φ u) (C u))
    (s : IIDSample P (halfLaw (L v) (C v))) : LineJoinSlope s φ v := by
  let _ := (hr v hv).probability
  let H := (Icc (1 : ℝ) 2).indicator (fun _ ↦ (1 : ℝ))
  have hm : Measurable H := measurable_const.indicator measurableSet_Icc
  have hi : Integrable H (halfLaw (L v) (C v)) := (integrable_const _).indicator measurableSet_Icc
  let p := ∫ x, H x ∂halfLaw (L v) (C v)
  have hpos : 0 < p := by
    rw [show p = _ from integral_indicator_one measurableSet_Icc]
    exact count_pos (hr v hv)
  let G := fun n ↦ {ω | p / 2 ≤ empiricalMean s H n ω}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    apply nullMeasurableSet_le aemeasurable_const
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have ht : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
    exact (hω.eventually (lt_mem_nhds (half_lt_self hpos))).mono fun _ hn ↦ le_of_lt hn
  obtain ⟨m, hm', hs⟩ := common_secant hv h hp
  refine ⟨p / 2 * (m / 2), by positivity, min (v / 2) (min (1 / 2) (log 2)),
    lt_min (half_pos hv) (lt_min (by norm_num) (log_pos (by norm_num))), ?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (nullEvent_failure hG ht) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro u hu d e t hd he ht' hde
  have hu' : u ∈ Icc (v / 2) (2 * v) := by
    obtain ⟨h₁, h₂⟩ := abs_le.mp (le_min_iff.mp hu).1
    constructor <;> linarith
  have hfreq : p / 2 ≤ empiricalMean s H n ω := hgood
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range
    (fun i ↦ H (s.obs i ω)), ← div_eq_inv_mul, le_div_iff₀ (Nat.cast_pos.mpr hn)] at hfreq
  rw [← Finset.sum_sub_distrib]
  calc
    _ = p / 2 * n * (m / 2 * (e - d)) := by ring
    _ ≤ (∑ i : Fin n, H (s.obs i ω)) * (m / 2 * (e - d)) :=
      mul_le_mul_of_nonneg_right hfreq (mul_nonneg (by positivity) (sub_nonneg.mpr hde))
    _ ≤ _ := by
      rw [Finset.sum_mul]
      simp only [le_min_iff] at hd he ht'
      exact Finset.sum_le_sum fun i _ ↦ join_lower (hr u ((half_pos hv).trans_le hu'.1))
        (hs u hu') hm' hd.2.1 he.2.1 ht'.2.2 hde (s.obs i ω)

theorem power_line_join_slope (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    LineJoinSlope s powPhi v :=
  power_smooth.line_join_slope (L := fun u ↦ power (powerScale u) u)
    hv (fun u hu x hx ↦ by unfold powGrad; positivity) (fun _ hu ↦ power_radial hu) s

theorem student_line_join_slope (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    LineJoinSlope s stuPhi v :=
  student_smooth.line_join_slope (L := fun u ↦ student (studentScale u) u)
    hv (fun u hu x hx ↦ by unfold stuGrad; positivity) (fun _ hu ↦ student_radial hu) s

end Asymptotics.ThinEdge
