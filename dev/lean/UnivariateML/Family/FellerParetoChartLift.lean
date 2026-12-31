module

public import UnivariateML.Family.FellerParetoChart
public import UnivariateML.Family.FellerParetoSector
public import UnivariateML.Family.FellerParetoHighPower
import all UnivariateML.Family.MC3FellerPareto
import all UnivariateML.Family.FellerParetoScores
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Lifting the scalar Feller–Pareto zero set

The chart recovers log scale and both positive beta shapes analytically
in the open strip. Its scalar equation agrees with the complex sector
function on this real slice.

## Deviations

The transfer of finite local covers takes a cover in the planar chart as
input. This file does not prove existence of those covers. They are built in
`FellerParetoChart.finite_of_stirling` under two explicit digamma hypotheses.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart

open Real Set Filter Topology GB4Failure GB4FellerPareto FellerParetoComponents
open FellerParetoScores (avg avg_const avg_add avg_mul cov t U)

noncomputable section

variable {n : ℕ} (y : Fin n → ℝ)

def L (z : Point) : ℝ := -avg (fun i ↦ log (1 + (1 - z.2) * T y z i))

def R (z : Point) : ℝ := -avg (fun i ↦ log (1 - z.2 * T y z i))

def F (z : Point) : ℝ :=
  let total := U (z.2 * (1 - z.2) * g y z)
  (L y z - (U ((1 - z.2) * g y z) - total)) ^ 2 +
    (R y z - (U (z.2 * g y z) - total)) ^ 2

def zeros : Set Point := {z | 0 < z.1 ∧ z.2 ∈ Ioo (0 : ℝ) 1 ∧ F y z = 0}

def logScale (z : Point) : ℝ :=
  avg y - (log (h y z) + log (z.2 / (1 - z.2))) / z.1

def p (z : Point) : ℝ := 1 / ((1 - z.2) * g y z)

def q (z : Point) : ℝ := 1 / (z.2 * g y z)

def lift (z : Point) : Param := (logScale y z, z.1, p y z, q y z)

variable {z : Point}

theorem analytic_L (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : AnalyticAt ℝ (L y) z := by
  unfold L avg
  apply AnalyticAt.neg
  apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
  apply Finset.analyticAt_fun_sum
  intro i _
  apply (analyticAt_log (left_pos y hn hm i)).comp (f := fun u ↦ 1 + (1 - u.2) * T y u i)
  exact analyticAt_const.add ((analyticAt_const.sub analyticAt_snd).mul (analytic_T y hn hm i))

theorem analytic_R (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : AnalyticAt ℝ (R y) z := by
  unfold R avg
  apply AnalyticAt.neg
  apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
  apply Finset.analyticAt_fun_sum
  intro i _
  apply (analyticAt_log (right_pos y hn hm i)).comp (f := fun u ↦ 1 - u.2 * T y u i)
  exact analyticAt_const.sub (analyticAt_snd.mul (analytic_T y hn hm i))

lemma analytic_U {s : ℝ} (hs : 0 < s) : AnalyticAt ℝ U s := by
  have hx := one_div_pos.mpr hs
  have hd : AnalyticAt ℝ Gamma.digamma (1 / s) :=
    ((analyticAt_log (Gamma_pos_of_pos hx)).comp (MC3FellerPareto.gamma_analytic hx)).deriv
  have hi : AnalyticAt ℝ (fun v ↦ 1 / v) s :=
    analyticAt_const.div analyticAt_id hs.ne'
  exact (analyticAt_log hs).neg.sub (hd.comp (f := fun v ↦ 1 / v) hi)

theorem analytic_F (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) : AnalyticAt ℝ (F y) z := by
  have hm' := Ioo_subset_Icc_self hm
  have hg := analytic_g y hn hm'
  have hp := g_pos y hn hy ha hm'
  have hw := sub_pos.mpr hm.2
  have hm₁ : AnalyticAt ℝ (fun u : Point ↦ 1 - u.2) z := analyticAt_const.sub analyticAt_snd
  have hl := (analytic_U (mul_pos hw hp)).comp (f := fun u ↦ (1 - u.2) * g y u) (hm₁.mul hg)
  have hr := (analytic_U (mul_pos hm.1 hp)).comp (f := fun u ↦ u.2 * g y u)
    (analyticAt_snd.mul hg)
  have ht := (analytic_U (mul_pos (mul_pos hm.1 hw) hp)).comp
    (f := fun u ↦ u.2 * (1 - u.2) * g y u) ((analyticAt_snd.mul hm₁).mul hg)
  exact (((analytic_L y hn hm').sub (hl.sub ht)).pow 2).add
    (((analytic_R y hn hm').sub (hr.sub ht)).pow 2)

/-- The real equation is the restriction of the ordinary complex sum of squares. -/
theorem sector_eq (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    FellerParetoSector.F (fun i ↦ T y z i) z.2 (g y z) = (F y z : ℂ) := by
  have hm' := Ioo_subset_Icc_self hm
  have hg := g_pos y hn hy ha hm'
  have hw := sub_pos.mpr hm.2
  simp only [FellerParetoSector.F, F, L, R, avg, Complex.ofReal_add, Complex.ofReal_pow,
    Complex.ofReal_sub, Complex.ofReal_neg, Complex.ofReal_div, Complex.ofReal_sum,
    Complex.ofReal_natCast, Complex.ofReal_log (left_pos y hn hm' _).le,
    Complex.ofReal_log (right_pos y hn hm' _).le,
    ← FellerParetoSector.U_real (mul_pos hw hg), ← FellerParetoSector.U_real (mul_pos hm.1 hg),
    ← FellerParetoSector.U_real (mul_pos (mul_pos hm.1 hw) hg)]
  simp only [Complex.ofReal_mul, Complex.ofReal_sub,
    Complex.ofReal_one, neg_div]

theorem analytic_logScale (hn : 0 < n) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (logScale y) z := by
  have hm' := Ioo_subset_Icc_self hm
  have hw := sub_pos.mpr hm.2
  have hl := (analyticAt_log (h_pos y hn hm')).comp (f := h y) (analytic_h y hn hm')
  have hr := (analyticAt_log (div_pos hm.1 hw)).comp (f := fun u : Point ↦ u.2 / (1 - u.2))
    (analyticAt_snd.div (analyticAt_const.sub analyticAt_snd) hw.ne')
  exact analyticAt_const.sub ((hl.add hr).div analyticAt_fst ha.ne')

theorem analytic_lift (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) : AnalyticAt ℝ (lift y) z := by
  have hm' := Ioo_subset_Icc_self hm
  have hg := analytic_g y hn hm'
  have hgp := g_pos y hn hy ha hm'
  have hp : AnalyticAt ℝ (p y) z :=
    analyticAt_const.div ((analyticAt_const.sub analyticAt_snd).mul hg)
      (mul_pos (sub_pos.mpr hm.2) hgp).ne'
  have hq : AnalyticAt ℝ (q y) z :=
    analyticAt_const.div (analyticAt_snd.mul hg) (mul_pos hm.1 hgp).ne'
  exact (analytic_logScale y hn ha hm).prod (analyticAt_fst.prod (hp.prod hq))

theorem t_eq (hn : 0 < n) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) (i : Fin n) :
    t (y i) (logScale y z) z.1 = z.2 + z.2 * (1 - z.2) * T y z i := by
  have hm' := Ioo_subset_Icc_self hm
  have hw := sub_pos.mpr hm.2
  have h₀ := h_pos y hn hm'
  have h₁ := hm.1
  have h₂ : 0 < w y z (h y z) i := mul_pos h₀ (exp_pos _)
  have hd := (h_spec y hn hm').1.2 i
  have he : exp (z.1 * (y i - logScale y z)) =
      z.2 / (1 - z.2) * w y z (h y z) i := by
    unfold logScale w
    rw [show z.1 * (y i - (avg y - (log (h y z) + log (z.2 / (1 - z.2))) / z.1)) =
      log (z.2 / (1 - z.2)) + (log (h y z) + z.1 * (y i - avg y)) by field_simp; ring,
      exp_add, exp_add, exp_log (div_pos h₁ hw), exp_log h₀]
  have ht : t (y i) (logScale y z) z.1 = z.2 * w y z (h y z) i / denom y z (h y z) i := by
    rw [t, sigmoid_def, exp_neg, he, inv_eq_iff_eq_inv]
    field_simp
    unfold denom
    ring
  rw [ht, T, transform]
  field_simp
  unfold denom
  ring

theorem T_eq (hn : 0 < n) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) (i : Fin n) :
    FellerParetoScores.T (y i) (logScale y z) z.1 z.2 = T y z i := by
  rw [FellerParetoScores.T, t_eq y hn ha hm, add_sub_cancel_left,
    mul_div_cancel_left₀ _ (mul_pos hm.1 (sub_pos.mpr hm.2)).ne']

theorem g_eq (hn : 0 < n) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    FellerParetoScores.g y (logScale y z) z.1 z.2 = g y z := by
  simp only [FellerParetoScores.g, T_eq y hn ha hm, g]

theorem mean_eq (hn : 0 < n) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    avg (fun i ↦ t (y i) (logScale y z) z.1) = z.2 := by
  simp only [t_eq y hn ha hm, avg_add, avg_const hn, avg_mul, avg_T y hn (Ioo_subset_Icc_self hm),
    mul_zero, add_zero]

theorem lift_mem (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) : lift y z ∈ Domain := by
  have hg := g_pos y hn hy ha (Ioo_subset_Icc_self hm)
  exact ⟨mem_univ _, ha, one_div_pos.mpr (mul_pos (sub_pos.mpr hm.2) hg),
    one_div_pos.mpr (mul_pos hm.1 hg)⟩

theorem total_shape (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    p y z + q y z = 1 / (z.2 * (1 - z.2) * g y z) := by
  have hg := g_pos y hn hy ha (Ioo_subset_Icc_self hm)
  have hm₀ := hm.1
  have hm₁ := sub_pos.mpr hm.2
  unfold p q
  field_simp
  ring

theorem fraction_eq (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) : p y z / (p y z + q y z) = z.2 := by
  have hg := g_pos y hn hy ha (Ioo_subset_Icc_self hm)
  have hm₀ := hm.1
  have hm₁ := sub_pos.mpr hm.2
  rw [total_shape y hn hy ha hm, p]
  field_simp

theorem coordinates_lift (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) : coordinates (lift y z) = z :=
  Prod.ext rfl (fraction_eq y hn hy ha hm)

theorem power_eq (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    z.1 * (p y z + q y z) * cov y (logScale y z) z.1 = 1 := by
  have hg := g_pos y hn hy ha (Ioo_subset_Icc_self hm)
  rw [total_shape y hn hy ha hm, mul_comm z.1, mul_assoc,
    ← FellerParetoScores.scaled_g hn hm.1 hm.2, g_eq y hn ha hm,
    one_div, inv_mul_cancel₀ (mul_pos (mul_pos hm.1 (sub_pos.mpr hm.2)) hg).ne']

/-- The mean and power equations alone suffice to reconstruct all four
finite parameters from the two coordinates. -/
theorem recover (hn : 0 < n) {c a b d : ℝ} (ha : 0 < a) (hb : 0 < b) (hd : 0 < d)
    (hmean : avg (fun i ↦ t (y i) c a) = b / (b + d))
    (hpower : a * (b + d) * cov y c a = 1) :
    lift y (a, b / (b + d)) = (c, a, b, d) := by
  let v : Point := (a, b / (b + d))
  have hv : 0 < v.1 := ha
  have hm : v.2 ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos hb (add_pos hb hd), (div_lt_one (add_pos hb hd)).mpr (lt_add_of_pos_right _ hd)⟩
  have hc : logScale y v = c :=
    (FellerParetoScores.mean_strictAnti hn y ha).injective
      ((mean_eq y hn hv hm).trans hmean.symm)
  have hg := g_eq y hn hv hm
  rw [hc] at hg
  obtain ⟨hp, hq, _⟩ := FellerParetoScores.shape_inverses hn hb hd (y := y) (c := c)
    (a := a) hpower
  have hp' : p y v = b := by
    rw [p, ← hg]
    change 1 / ((1 - b / (b + d)) * FellerParetoScores.g y c a (b / (b + d))) = b
    rw [← hp, one_div, one_div, inv_inv]
  have hq' : q y v = d := by
    rw [q, ← hg]
    change 1 / (b / (b + d) * FellerParetoScores.g y c a (b / (b + d))) = d
    rw [← hq, one_div, one_div, inv_inv]
  change (logScale y v, a, p y v, q y v) = _
  rw [hc, hp', hq']

variable {x : Fin n → ℝ} {threshold : ℝ}

theorem nonconstant_logExcess (hx : ∀ i, threshold < x i) (hneq : ∃ i j, x i ≠ x j) :
    ∃ i j, logExcess x threshold i ≠ logExcess x threshold j := by
  obtain ⟨i, j, hij⟩ := hneq
  exact ⟨i, j, fun h ↦ hij (sub_left_injective (strictMonoOn_log.injOn
    (sub_pos.mpr (hx i)) (sub_pos.mpr (hx j)) h))⟩

theorem lift_stationary_iff (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j) (ha : 0 < z.1) (hm : z.2 ∈ Ioo (0 : ℝ) 1) :
    lift (logExcess x threshold) z ∈ stationary x threshold ↔
      F (logExcess x threshold) z = 0 := by
  let v := logExcess x threshold
  have hy := nonconstant_logExcess hx hneq
  have hd := lift_mem v hn hy ha hm
  have hp : 0 < p v z := hd.2.2.1
  have hq : 0 < q v z := hd.2.2.2
  have he := FellerParetoSector.stationary_iff_F hn hx (c := logScale v z) ha hp hq
    ((mean_eq v hn ha hm).trans (fraction_eq v hn hy ha hm).symm) (power_eq v hn hy ha hm)
  change lift v z ∈ stationary x threshold ↔ F v z = 0
  refine he.trans ?_
  change FellerParetoSector.F
    (fun i ↦ FellerParetoScores.T (v i) (logScale v z) z.1 (p v z / (p v z + q v z)))
    (p v z / (p v z + q v z) : ℝ)
    (FellerParetoScores.g v (logScale v z) z.1 (p v z / (p v z + q v z))) = 0 ↔ _
  simp only [fraction_eq v hn hy ha hm, T_eq v hn ha hm, g_eq v hn ha hm,
    sector_eq v hn hy ha hm, Complex.ofReal_eq_zero]

theorem lift_coordinates (hn : 0 < n) (hx : ∀ i, threshold < x i)
    {w : Param} (hw : w ∈ stationary x threshold) :
    lift (logExcess x threshold) (coordinates w) = w := by
  rcases w with ⟨c, a, b, d⟩
  have ha : 0 < a := hw.1.2.1
  have hb : 0 < b := hw.1.2.2.1
  have hd : 0 < d := hw.1.2.2.2
  have hs := (FellerParetoScores.stationary_iff hn hx ha hb hd).mp hw
  exact recover _ hn ha hb hd hs.mean hs.power

theorem coordinates_mem (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j) {w : Param} (hw : w ∈ stationary x threshold) :
    coordinates w ∈ zeros (logExcess x threshold) := by
  have hb : 0 < w.2.2.1 := hw.1.2.2.1
  have hd : 0 < w.2.2.2 := hw.1.2.2.2
  have ha : 0 < (coordinates w).1 := hw.1.2.1
  have hm : (coordinates w).2 ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos hb (add_pos hb hd), (div_lt_one (add_pos hb hd)).mpr (lt_add_of_pos_right _ hd)⟩
  refine ⟨ha, hm, (lift_stationary_iff hn hx hneq ha hm).mp ?_⟩
  rw [lift_coordinates hn hx hw]
  exact hw

theorem coordinates_image (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j) :
    coordinates '' stationary x threshold = zeros (logExcess x threshold) := by
  ext v
  constructor
  · rintro ⟨w, hw, rfl⟩
    exact coordinates_mem hn hx hneq hw
  · rintro ⟨ha, hm, he⟩
    exact ⟨_, (lift_stationary_iff hn hx hneq ha hm).mpr he,
      coordinates_lift _ hn (nonconstant_logExcess hx hneq) ha hm⟩

theorem analytic_coordinates {w : Param} (hw : w ∈ Domain) :
    AnalyticAt ℝ coordinates w := by
  have h₁ : AnalyticAt ℝ (fun u : Param ↦ u.2.1) w := analyticAt_fst.comp analyticAt_snd
  have hp : AnalyticAt ℝ (fun u : Param ↦ u.2.2.1) w :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_snd)
  have hq : AnalyticAt ℝ (fun u : Param ↦ u.2.2.2) w :=
    analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd)
  exact h₁.prod (hp.div (hp.add hq) (add_pos hw.2.2.1 hw.2.2.2).ne')

/-- The physical stationary set and the real scalar zero set have the
same topology, including at multiple roots of the shape equations. -/
def stationaryHomeomorph (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j) :
    stationary x threshold ≃ₜ zeros (logExcess x threshold) where
  toFun w := ⟨coordinates w, coordinates_mem hn hx hneq w.property⟩
  invFun z := ⟨lift (logExcess x threshold) z,
    (lift_stationary_iff hn hx hneq z.property.1 z.property.2.1).mpr z.property.2.2⟩
  left_inv w := Subtype.ext (lift_coordinates hn hx w.property)
  right_inv z := Subtype.ext (coordinates_lift _ hn (nonconstant_logExcess hx hneq)
    z.property.1 z.property.2.1)
  continuous_toFun := by
    apply Continuous.subtype_mk
    apply continuous_iff_continuousAt.mpr
    intro w
    exact (analytic_coordinates w.property.1).continuousAt.comp continuousAt_subtype_val
  continuous_invFun := by
    apply Continuous.subtype_mk
    apply continuous_iff_continuousAt.mpr
    intro u
    exact (analytic_lift _ hn (nonconstant_logExcess hx hneq) u.property.1
      u.property.2.1).continuousAt.comp continuousAt_subtype_val

/-- Preconnected pieces of the real scalar zero set lift to preconnected
pieces of the original stationary set over the very same neighborhood. -/
theorem lift_pieces (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j) {W : Set Point}
    (hW : ComponentCover.pieces (zeros (logExcess x threshold)) id W) :
    ComponentCover.pieces (stationary x threshold) coordinates W := by
  let v := logExcess x threshold
  obtain ⟨C, hf, hc, hcov⟩ := hW
  refine ⟨(fun B ↦ lift v '' B) '' C, hf.image _, ?_, ?_⟩
  · rintro _ ⟨B, hB, rfl⟩
    obtain ⟨hp, hs⟩ := hc B hB
    constructor
    · apply hp.image
      intro u hu
      obtain ⟨ha, hm, _⟩ := hs hu
      exact (analytic_lift v hn (nonconstant_logExcess hx hneq) ha hm).continuousAt
        |>.continuousWithinAt
    · rintro _ ⟨u, hu, rfl⟩
      obtain ⟨ha, hm, he⟩ := hs hu
      exact (lift_stationary_iff hn hx hneq ha hm).mpr he
  · rintro w ⟨hw, hu⟩
    obtain ⟨B, hB, hz⟩ := mem_sUnion.mp (hcov ⟨coordinates_mem hn hx hneq hw, hu⟩)
    exact mem_sUnion.mpr ⟨_, ⟨B, hB, rfl⟩, coordinates w, hz, lift_coordinates hn hx hw⟩

open FellerParetoMoments in
/-- Only planar covers at interior zeros, the two fraction edges and the
possible central zero-power limit remain for the global component bound. -/
theorem finite_of_zeros (hn : 0 < n) (hx : ∀ i, threshold < x i)
    (hneq : ∃ i j, x i ≠ x j)
    (hl : let y := logExcess x threshold
          let Y := fun i ↦ y i - avg y
          ∀ z : Point, z.2 ∈ Icc (0 : ℝ) 1 →
            (z ∈ zeros y ∨ (0 < z.1 ∧ (z.2 = 0 ∨ z.2 = 1)) ∨
              (z.1 = 0 ∧ z.2 = 1 / 2 ∧ moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2)) →
            ∃ W ∈ 𝓝 z, ComponentCover.pieces (zeros y) id W) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite := by
  apply FellerParetoHighPower.finite_of_charts hn hx
  intro v Y z hm hz
  suffices hp : ∃ W ∈ 𝓝 z, ComponentCover.pieces (zeros v) id W by
    obtain ⟨W,hw,hp⟩ := hp
    exact ⟨W,hw,lift_pieces hn hx hneq hp⟩
  rcases hz with ha | h₀
  · rcases hm.1.eq_or_lt with h | h
    · exact hl z hm (.inr (.inl ⟨ha,.inl h.symm⟩))
    rcases hm.2.eq_or_lt with h' | h'
    · exact hl z hm (.inr (.inl ⟨ha,.inr h'⟩))
    by_cases he : F v z = 0
    · exact hl z hm (.inl ⟨ha,⟨h,h'⟩,he⟩)
    have hc := (analytic_F v hn (nonconstant_logExcess hx hneq) ha ⟨h,h'⟩).continuousAt
    refine ⟨{u | F v u ≠ 0}, hc.eventually_ne he, ∅, finite_empty, by simp, ?_⟩
    exact fun _ hu ↦ (hu.2 hu.1.2.2).elim
  · exact hl z hm (.inr (.inr h₀))

end
end UnivariateML.FellerParetoChart
