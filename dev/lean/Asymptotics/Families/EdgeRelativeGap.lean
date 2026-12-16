module

public import Asymptotics.Families.EdgeFamily
public import Asymptotics.Basic.Model

set_option linter.style.header false

/-! # Relative separation above the first depth

For a bounded window of scaled depths, two observations with relative
gap below ρ lie in a strip of area at most 2ρ times the squared window
width in the original units. The density bound and a union over ordered
pairs give an estimate uniform in the sample size.

## Deviations

The estimate only controls strict gaps. Ties at the first depth are
included in the lower branch of the conclusion.
-/

public section

open MeasureTheory ProbabilityTheory Set

namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {c v : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem mass_bound (h : Family L c v) {S : Set ℝ} (hS : MeasurableSet S)
    {a b : ℝ} (hi : S ∩ Ioi 0 ⊆ Ioc a b) :
    halfLaw (L v) c S ≤ ENNReal.ofReal (c * (b - a)) := by
  rw [halfLaw, withDensity_apply _ hS, Measure.restrict_restrict hS]
  calc
    _ ≤ ∫⁻ _x in S ∩ Ioi 0, ENNReal.ofReal c := by
      apply lintegral_mono_ae
      filter_upwards [ae_restrict_mem (μ := volume) (hS.inter measurableSet_Ioi)] with x hx
      exact ENNReal.ofReal_le_ofReal (h.density_le x hx.2)
    _ = ENNReal.ofReal c * volume (S ∩ Ioi 0) := by
      rw [lintegral_const, Measure.restrict_apply_univ]
    _ ≤ ENNReal.ofReal c * volume (Ioc a b) := mul_le_mul_right (measure_mono hi) _
    _ = _ := by rw [Real.volume_Ioc, ENNReal.ofReal_mul h.peak.le]

private theorem strip_bound (h : Family L c v) {m ρ : ℝ} (hρ : 0 < ρ) (hr : ρ ≤ 1 / 2)
    (s : IIDSample P (halfLaw (L v) c)) (i j : ℕ) :
    P {ω | s.obs i ω ≤ m ∧ s.obs i ω < s.obs j ω ∧ s.obs j ω - s.obs i ω < ρ * s.obs j ω}
      ≤ ENNReal.ofReal (c * (2 * ρ * m)) * ENNReal.ofReal (c * m) := by
  by_cases hij : i = j
  · simp [hij]
  let μ := halfLaw (L v) c
  have : IsProbabilityMeasure (halfLaw (L v) c) := h.probability
  have : IsProbabilityMeasure P := (s.law 0).isProbabilityMeasure
  let B : Set (ℝ × ℝ) := {z | z.1 ≤ m ∧ z.1 < z.2 ∧ z.2 - z.1 < ρ * z.2}
  have hB : MeasurableSet B := (measurableSet_le measurable_fst measurable_const).inter
    ((measurableSet_lt measurable_fst measurable_snd).inter
      (measurableSet_lt (measurable_snd.sub measurable_fst) (measurable_const.mul measurable_snd)))
  have hpair := (s.independent.indepFun hij).hasLaw_prod (s.law i) (s.law j)
  refine (hpair.measure_eq (p := fun z ↦ z ∈ B) hB).trans_le ?_
  change μ.prod μ B ≤ _
  rw [Measure.prod_apply hB]
  calc
    _ ≤ ∫⁻ x, (Iic m).indicator (fun _ ↦ ENNReal.ofReal (c * (2 * ρ * m))) x ∂μ := by
      apply lintegral_mono
      intro x
      by_cases hx : x ∈ Iic m
      · rw [indicator_of_mem hx]
        refine le_trans (mass_bound h (hB.preimage measurable_prodMk_left)
          (a := x) (b := x + 2 * ρ * m) ?_) (by rw [add_sub_cancel_left])
        rintro y ⟨hy, hy0⟩
        change x ≤ m ∧ x < y ∧ y - x < ρ * y at hy
        have hym : y ≤ 2 * m := by
          linarith only [hy.1, hy.2.2, mul_le_mul_of_nonneg_right hr (mem_Ioi.mp hy0).le]
        exact ⟨hy.2.1, by linarith only [hy.2.2, mul_le_mul_of_nonneg_left hym hρ.le]⟩
      · rw [indicator_of_notMem hx]
        have hz : Prod.mk x ⁻¹' B = ∅ := by
          exact eq_empty_of_forall_notMem fun _ hy ↦ hx hy.1
        change μ (Prod.mk x ⁻¹' B) ≤ 0
        rw [hz, measure_empty]
    _ ≤ _ := by
      rw [lintegral_indicator measurableSet_Iic, lintegral_const, Measure.restrict_apply_univ]
      have hI := mass_bound h (measurableSet_Iic (a := m)) (a := 0) (b := m)
        (fun _ hx ↦ ⟨hx.2, hx.1⟩)
      rw [sub_zero] at hI
      exact mul_le_mul_right hI _

theorem Family.pair_gap (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    {M ρ : ℝ} (hM : 0 < M) (hρ : 0 < ρ) (hr : ρ ≤ 1 / 2) (n : ℕ) :
    P {ω | ∃ i j : Fin n, i ≠ j ∧ s.obs i ω ≤ M / (n * c) ∧ s.obs i ω < s.obs j ω ∧
      s.obs j ω - s.obs i ω < ρ * s.obs j ω} ≤ ENNReal.ofReal (2 * ρ * M ^ 2) := by
  rcases n.eq_zero_or_pos with hn | hn
  · simp [hn]
  let m := M / (n * c)
  have hc := h.peak
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hm : 0 < m := by unfold m; positivity
  let E (ij : Fin n × Fin n) : Set Ω := {ω | s.obs ij.1 ω ≤ m ∧ s.obs ij.1 ω < s.obs ij.2 ω ∧
    s.obs ij.2 ω - s.obs ij.1 ω < ρ * s.obs ij.2 ω}
  refine le_trans (b := P (⋃ ij, E ij)) (measure_mono ?_) ?_
  · rintro ω ⟨i, j, _, hω⟩
    exact mem_iUnion.mpr ⟨(i, j), hω⟩
  apply (measure_iUnion_fintype_le P E).trans
  calc
    _ ≤ ∑ _ij : Fin n × Fin n,
        ENNReal.ofReal (c * (2 * ρ * m)) * ENNReal.ofReal (c * m) :=
      Finset.sum_le_sum fun ij _ ↦ strip_bound h hρ hr s ij.1 ij.2
    _ = _ := by
      rw [Finset.sum_const, Finset.card_univ, Fintype.card_prod, Fintype.card_fin, nsmul_eq_mul,
        Nat.cast_mul, ← ENNReal.ofReal_natCast, ← ENNReal.ofReal_mul (by positivity),
        ← ENNReal.ofReal_mul (by positivity), ← ENNReal.ofReal_mul (by positivity)]
      congr 1
      unfold m
      field_simp

theorem Family.relative_gap (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    {M ρ : ℝ} (hM : 0 < M) (hρ : 0 < ρ) (hr : ρ ≤ 1 / 2) (n : ℕ) :
    P {ω | ¬ ∀ Y : ℝ, IsLeast (range (fun i : Fin n ↦ c * n * s.obs i ω)) Y → Y ≤ M →
      ∀ i : Fin n, s.obs i ω ≤ Y / (n * c) ∨ ρ * s.obs i ω ≤ s.obs i ω - Y / (n * c)}
      ≤ ENNReal.ofReal (2 * ρ * M ^ 2) := by
  apply le_trans _ (h.pair_gap s hM hρ hr n)
  apply measure_mono
  intro ω hω
  by_contra hno
  apply hω
  intro Y hY hM' j
  obtain ⟨i, hi⟩ := hY.1
  have hn : 0 < n := (Nat.zero_le _).trans_lt i.isLt
  have hc := h.peak
  have hxi : Y / (n * c) = s.obs i ω := by rw [← hi]; field_simp
  rw [hxi]
  refine or_iff_not_imp_left.mpr fun hlt ↦ le_of_not_gt fun hgap ↦ hno ?_
  have hij : i ≠ j := by rintro rfl; exact hlt le_rfl
  exact ⟨i, j, hij, hxi.ge.trans (div_le_div_of_nonneg_right hM' (by positivity)),
    lt_of_not_ge hlt, hgap⟩

end Asymptotics.ThinEdge

end
