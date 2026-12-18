module

public import Asymptotics.Families.TukeyAliasWinner
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# High probability inputs to the two Tukey profile comparisons

## Deviations

The tolerance is fixed before the sample size tends to infinity.
One bound truncates the two gaps and the shape score jointly.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

def edgeMean := ∫ u, edge (2*u)^(-power) ∂uniformLaw 0 1

def centered (U : IIDSample P (uniformLaw 0 1)) (ω : Ω) (i : ℕ) := 2*U.obs i ω - 1

theorem moment_event (U : IIDSample P (uniformLaw 0 1)) :
    Tendsto (fun n ↦ P {ω | ¬ (∀ i, |centered U ω i| < 1) ∨
      ¬ mass (centered U ω) n ≤ (n : ℝ) * (edgeMean + 1)}) atTop (𝓝 0) := by
  let f := fun u ↦ edge (2*u)^(-power)
  have hm (n) : AEMeasurable (empiricalMean U f n) P := by
    have hf : Measurable f := by unfold f edge; fun_prop
    exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
      hf.comp_aemeasurable (U.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)
  let G (n : ℕ) := {ω | (hm n).mk _ ω < edgeMean + 1}
  have hg (n) : MeasurableSet (G n) := measurableSet_lt (hm n).measurable_mk measurable_const
  have hw : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [edge_mean U (p := power) (by norm_num [power]),
      ae_all_iff.mpr fun n ↦ (hm n).ae_eq_mk] with ω h he
    filter_upwards [h.eventually (gt_mem_nhds (lt_add_one edgeMean))] with n hn
    change (hm n).mk _ ω < _
    rw [← he n]
    exact hn
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendsto_measure_compl_of_ae_eventually hg hw) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono_ae
  filter_upwards [unit_observations U, (hm n).ae_eq_mk] with ω hx he
  intro hbad hgood
  have hu (i) : |centered U ω i| < 1 := by
    unfold centered
    exact abs_lt.mpr ⟨by linarith [(hx i).1], by linarith [(hx i).2]⟩
  change (hm n).mk _ ω < _ at hgood
  rw [← he, empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ (Nat.cast_pos.mpr hn)] at hgood
  have heq : mass (centered U ω) n = ∑ i ∈ Finset.range n, f (U.obs i ω) := by
    simp [mass, centered, f, add_sub_cancel]
  exact hbad.elim (fun h ↦ h hu) (fun h ↦ h (heq.le.trans hgood.le))

theorem choose_tolerance {K ε : ℝ} (hk : 1 ≤ K) (he : 0 < ε) :
    ∃ a > 0, a ≤ 1 / 2 ∧ allowance K a ≤ ε := by
  have hp : 0 < K := by linarith
  let C := 2*(2*K^2+K+4)
  have hc : 0 < C := by unfold C; positivity
  refine ⟨min (1/2) (ε/C), by positivity, min_le_left _ _, ?_⟩
  have h := (le_div_iff₀ hc).mp (min_le_right (1/2) (ε/C))
  unfold allowance
  unfold C at *
  linarith

theorem prepare (U : IIDSample P (uniformLaw 0 1)) {a K : ℝ}
    (hk : 1 ≤ K) (ha : 0 < a) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ (∀ y ∈ Icc 0 (3 * δ), small K (inflate K a) a y) ∧
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i, |centered U ω i| < 1) ∧
        mass (centered U ω) n ≤ (n : ℝ) * (edgeMean + 1) ∧
        ∀ s ∈ Icc (1 - δ) 1, |raw (centered U ω) n s -
          quadratic (normalizedScore U score n ω) (localShape n s)| ≤ a * (localShape n s) ^ 2 := by
  obtain ⟨d, hd, hd', hlim⟩ := expansion_probability U ha
  obtain ⟨r, hr, hs⟩ := small_near hk ha (inflate K a)
  let δ := min d (r/3)
  refine ⟨δ, by unfold δ; positivity, (min_le_left _ _).trans hd', ?_, ?_⟩
  · intro y hy
    exact hs y ⟨hy.1, by linarith [hy.2, show δ ≤ r/3 from min_le_right _ _]⟩
  let A := fun n ↦ {ω | ¬ (∀ i, |centered U ω i| < 1) ∨
    ¬ mass (centered U ω) n ≤ (n : ℝ) * (edgeMean + 1)}
  let B := fun n ↦ {ω | ∀ s ∈ Icc (1-d) 1,
    |total U n ω s - quadratic (normalizedScore U score n ω) (localShape n s)| ≤
      a * (localShape n s) ^ 2}
  refine ⟨fun n ↦ (A n ∪ (B n)ᶜ)ᶜ, ?_, ?_⟩
  · have ht := (moment_event U).add hlim
    rw [zero_add] at ht
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
      (fun _ ↦ bot_le) fun n ↦ ?_
    rw [compl_compl]
    exact measure_union_le _ _
  intro n ω hw
  obtain ⟨hA,hB⟩ := not_or.mp hw
  obtain ⟨ho, hm⟩ := not_or.mp hA
  refine ⟨not_not.mp ho, not_not.mp hm, ?_⟩
  intro s h
  have he : raw (centered U ω) n s = total U n ω s := by
    simp [raw, centered, total]
  rw [he]
  exact (show ω ∈ B n from not_not.mp hB) s
    ⟨by linarith [h.1, show δ ≤ d from min_le_left _ _], h.2⟩

omit [IsProbabilityMeasure P] in
theorem data_from_input (U : IIDSample P (uniformLaw 0 1)) {ω : Ω} {n : ℕ}
    {F : Prop} {c h K a δ R : ℝ} (hn : 0 < n) (hk : 1 ≤ K)
    (hr : R ≤ K) (hr' : R / information ≤ K) (hm : edgeMean + 1 ≤ K)
    (ha : 0 < a) (ha' : a ≤ 1 / 2) (hd : 0 < δ) (hd' : δ ≤ 1 / 2)
    (hs : ∀ y ∈ Icc 0 (3 * δ), small K (inflate K a) a y)
    (hsize : K / n ≤ δ) (hrate : K / √(n : ℝ) ≤ δ)
    (ht : ‖input U n ω‖ ≤ R) (H : Hull F (centered U ω) n c h)
    (hg : (∀ i, |centered U ω i| < 1) ∧
        mass (centered U ω) n ≤ (n : ℝ) * (edgeMean + 1) ∧
        ∀ s ∈ Icc (1 - δ) 1, |raw (centered U ω) n s -
          quadratic (normalizedScore U score n ω) (localShape n s)| ≤ a * (localShape n s) ^ 2) :
    ProfileData F (centered U ω) n c h K a δ (normalizedScore U score n ω) := by
  simp only [input, Prod.norm_def, max_le_iff, Real.norm_eq_abs] at ht
  have hpos : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  refine ⟨hg.1, H, hpos, hk, ha, ha', hd, hd', ?_, hsize, ?_, hrate,
    hg.2.1.trans (mul_le_mul_of_nonneg_left hm hpos.le), hs, hg.2.2⟩
  · apply H.radius U hn (fun _ ↦ rfl)
    · rw [le_div_iff₀ hpos]
      linarith [(le_abs_self _).trans ht.1.1]
    · rw [le_div_iff₀ hpos]
      linarith [(le_abs_self _).trans ht.1.2]
  · apply le_trans _ hr'
    exact div_le_div_of_nonneg_right (max_le ((le_abs_self _).trans ht.2)
      ((abs_nonneg _).trans ht.2)) info_pos.le

theorem large_n {K δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, 0 < n ∧ K / n ≤ δ ∧ K / √(n : ℝ) ≤ δ := by
  have hh : Tendsto (fun n : ℕ ↦ K/(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hr : Tendsto (fun n : ℕ ↦ K / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [eventually_gt_atTop 0, hh.eventually (gt_mem_nhds hd),
    hr.eventually (gt_mem_nhds hd)] with n hn hh' hr' using ⟨hn, hh'.le, hr'.le⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
