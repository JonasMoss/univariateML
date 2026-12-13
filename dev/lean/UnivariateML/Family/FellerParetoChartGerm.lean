module

public import UnivariateML.Family.FellerParetoChartLift
public import UnivariateML.Family.FellerParetoChartNormal
public import UnivariateML.Generic.DigammaSubstitutionSector
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sector expansions at the three singular Feller–Pareto charts

The singular variable is m or 1-m at the shape edges, and a at zero power.
Each vanishing digamma argument is that variable to the first or second
power times a positive analytic unit. Work on a sector with angle parameter
3/(2r), so that 1 < r * 3/(2r) < 2 for either order.

## Deviations

The proofs take local complexification and the two Stirling inputs
explicitly. Only agreement on the real slice with positive first
coordinate is required of the resulting complex extension.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart

open Set Filter Topology
open FellerParetoScores (U)
open SectorSeries (Germ)

noncomputable section

/-- Restriction of a sector germ to the positive side of the real chart. -/
def RealGerm (r : ℕ) (c : ℝ) (f : Point → ℝ) : Prop :=
  ∃ H : ℂ × ℂ → ℂ, Germ r (3 / (2 * (r : ℝ))) c H ∧
    ∀ᶠ z : Point in 𝓝 (0, c), 0 < z.1 → H (z.1, z.2) = (f z : ℂ)

variable (ext : ∀ {f : Point → ℝ} {c : ℝ}, AnalyticAt ℝ f (0, c) →
    ∃ H : ℂ × ℂ → ℂ, AnalyticAt ℂ H (0, (c : ℂ)) ∧
      ∀ᶠ z : Point in 𝓝 (0, c), H (z.1, z.2) = (f z : ℂ))
  (he : DigammaExpansion.EvenBound)
  (hd : ∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ DigammaExpansion.U s)
  {r : ℕ} {c : ℝ} {u v : Point → ℝ}

include ext in
theorem RealGerm.analytic (hr : 0 < r) (hu : AnalyticAt ℝ u (0, c)) : RealGerm r c u := by
  obtain ⟨H, hH, h⟩ := ext hu
  exact ⟨H, Germ.analytic hr _ hH, h.mono fun _ hz _ ↦ hz⟩

lemma RealGerm.add (hu : RealGerm r c u) (hv : RealGerm r c v) :
    RealGerm r c (fun z ↦ u z + v z) := by
  obtain ⟨H, hH, h⟩ := hu
  obtain ⟨K, hK, k⟩ := hv
  refine ⟨_, hH.add hK, ?_⟩
  filter_upwards [h, k] with z hz kz hp
  rw [hz hp, kz hp, Complex.ofReal_add]

lemma RealGerm.mul (hr : 0 < r) (hu : RealGerm r c u) (hv : RealGerm r c v) :
    RealGerm r c (fun z ↦ u z * v z) := by
  obtain ⟨H, hH, h⟩ := hu
  obtain ⟨K, hK, k⟩ := hv
  refine ⟨_, hH.mul (by positivity) hK, ?_⟩
  filter_upwards [h, k] with z hz kz hp
  rw [hz hp, kz hp, Complex.ofReal_mul]

include ext in
lemma RealGerm.sub (hr : 0 < r) (hu : RealGerm r c u) (hv : RealGerm r c v) :
    RealGerm r c (fun z ↦ u z - v z) := by
  have hm : RealGerm r c (fun _ ↦ -1) := RealGerm.analytic ext hr analyticAt_const
  simpa only [neg_one_mul, sub_eq_add_neg] using hu.add (hm.mul hr hv)

lemma RealGerm.sq (hr : 0 < r) (hu : RealGerm r c u) :
    RealGerm r c (fun z ↦ u z ^ 2) := by
  simpa only [pow_two] using hu.mul hr hu

include ext he hd in
lemma RealGerm.digamma (hr : r = 1 ∨ r = 2) (hu : AnalyticAt ℝ u (0, c))
    (hp : 0 < u (0, c)) (hv : ∀ᶠ z in 𝓝 ((0, c) : Point), v z = z.1 ^ r * u z) :
    RealGerm r c (fun z ↦ U (v z)) := by
  obtain ⟨H, hH, h⟩ := ext hu
  have h₀ : H (0, c) = (u (0, c) : ℂ) := by simpa using h.self_of_nhds
  have hr' : 0 < r := by omega
  refine ⟨_, Germ.digamma he hd hr (by positivity)
    (by rcases hr with rfl | rfl <;> norm_num) hH (by simpa [h₀] using hp) (by simp [h₀]), ?_⟩
  filter_upwards [h, hv, hu.continuousAt.eventually (lt_mem_nhds hp)] with z hz hvz huz ha
  have hpos : 0 < v z := hvz.symm ▸ mul_pos (pow_pos ha r) (show 0 < u z from huz)
  rw [hz, ← FellerParetoSector.U_real hpos, hvz, Complex.ofReal_mul, Complex.ofReal_pow]

variable {n : ℕ} (y : Fin n → ℝ)

include ext in
private lemma chart_germ (hn : 0 < n) (hr : 0 < r) (z : Point → Point)
    (hz : AnalyticAt ℝ z (0, c)) (hm : (z (0, c)).2 ∈ Icc (0 : ℝ) 1)
    (hl : RealGerm r c (fun t ↦ U ((1 - (z t).2) * g y (z t))))
    (hw : RealGerm r c (fun t ↦ U ((z t).2 * g y (z t))))
    (ht : RealGerm r c (fun t ↦ U ((z t).2 * (1 - (z t).2) * g y (z t)))) :
    RealGerm r c (fun t ↦ F y (z t)) := by
  have hL := RealGerm.analytic ext hr ((analytic_L y hn hm).comp (f := z) hz)
  have hR := RealGerm.analytic ext hr ((analytic_R y hn hm).comp (f := z) hz)
  exact ((hL.sub ext hr (hl.sub ext hr ht)).sq hr).add ((hR.sub ext hr (hw.sub ext hr ht)).sq hr)

include ext he hd in
private lemma shape_inputs (hu : AnalyticAt ℝ u (0, c)) (hp : 0 < u (0, c)) :
    RealGerm 1 c (fun z ↦ U ((1 - z.1) * u z)) ∧
    RealGerm 1 c (fun z ↦ U (z.1 * u z)) ∧
    RealGerm 1 c (fun z ↦ U (z.1 * (1 - z.1) * u z)) := by
  have hw : AnalyticAt ℝ (fun z : Point ↦ (1 - z.1) * u z) (0, c) :=
    (analyticAt_const.sub analyticAt_fst).mul hu
  have hw₀ : 0 < (1 - (0 : ℝ)) * u (0, c) := by simpa
  have han := (analytic_U hw₀).comp (f := fun z : Point ↦ (1 - z.1) * u z) hw
  refine ⟨RealGerm.analytic ext one_pos han, ?_, ?_⟩
  · exact RealGerm.digamma ext he hd (.inl rfl) hu hp (Eventually.of_forall fun _ ↦ by simp)
  · exact RealGerm.digamma ext he hd (.inl rfl) hw hw₀
      (Eventually.of_forall fun _ ↦ by simp [mul_assoc])

include ext he hd

/-- At m = 0 take x = m and transverse variable a. -/
theorem left_germ (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) {a : ℝ} (ha : 0 < a) :
    RealGerm 1 a (fun z ↦ F y (z.2, z.1)) := by
  let z : Point → Point := fun t ↦ (t.2, t.1)
  have hz : AnalyticAt ℝ z (0, a) := analyticAt_snd.prod analyticAt_fst
  have hm : (z (0, a)).2 ∈ Icc (0 : ℝ) 1 := ⟨le_rfl, zero_le_one⟩
  have h := shape_inputs ext he hd ((analytic_g y hn hm).comp (f := z) hz)
    (g_pos y hn hy ha hm)
  exact chart_germ ext y hn one_pos z hz hm h.1 h.2.1 h.2.2

/-- At m = 1 take x = 1-m and transverse variable a. -/
theorem right_germ (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) {a : ℝ} (ha : 0 < a) :
    RealGerm 1 a (fun z ↦ F y (z.2, 1 - z.1)) := by
  let z : Point → Point := fun t ↦ (t.2, 1 - t.1)
  have hz : AnalyticAt ℝ z (0, a) :=
    analyticAt_snd.prod (analyticAt_const.sub analyticAt_fst)
  have hm : (z (0, a)).2 ∈ Icc (0 : ℝ) 1 := by simp [z]
  have h := shape_inputs ext he hd ((analytic_g y hn hm).comp (f := z) hz)
    (g_pos y hn hy ha hm)
  refine chart_germ ext y hn one_pos z hz hm ?_ h.1 ?_
  · simpa only [z, sub_sub_cancel, Function.comp_apply] using h.2.1
  · simpa only [z, sub_sub_cancel, Function.comp_apply, mul_comm] using h.2.2

/-- At a = 0 all three digamma arguments have the common factor a². -/
theorem normal_germ (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) :
    RealGerm 2 (1 / 2) (F y) := by
  have hm : ((0, 1 / 2) : Point).2 ∈ Icc (0 : ℝ) 1 := by norm_num
  have hw : AnalyticAt ℝ (fun z : Point ↦ 1 - z.2) (0, 1 / 2) :=
    analyticAt_const.sub analyticAt_snd
  have hg := analytic_G y hn hm
  have hp := G_zero_pos y hn hy (1 / 2)
  have hq : 0 < (1 / 2 : ℝ) := by norm_num
  have hq' : 0 < 1 - (1 / 2 : ℝ) := by norm_num
  apply chart_germ ext y hn (by decide : 0 < 2) id analyticAt_id hm
  · apply RealGerm.digamma ext he hd (.inr rfl) (hw.mul hg) (mul_pos hq' hp)
    filter_upwards [eventually_g_factor y hn (1 / 2)] with z hz
    simp only [id_eq, hz, Pi.mul_apply]
    ring
  · apply RealGerm.digamma ext he hd (.inr rfl) (analyticAt_snd.mul hg) (mul_pos hq hp)
    filter_upwards [eventually_g_factor y hn (1 / 2)] with z hz
    simp only [id_eq, hz, Pi.mul_apply]
    ring
  · apply RealGerm.digamma ext he hd (.inr rfl) ((analyticAt_snd.mul hw).mul hg)
      (mul_pos (mul_pos hq hq') hp)
    filter_upwards [eventually_g_factor y hn (1 / 2)] with z hz
    simp only [id_eq, hz, Pi.mul_apply]
    ring

end
end UnivariateML.FellerParetoChart
