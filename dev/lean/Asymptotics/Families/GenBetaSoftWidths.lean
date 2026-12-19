module

public import Asymptotics.Families.GenBetaSoftWindow

set_option linter.style.header false

/-! # Confining competitive widths at the generalized beta power face

Once the power is large and the rate is close to truth, a soft
competitor that beats the same-rate hard fit has width above one.
The existing uniform lower bound for the exponential layer sum
controls large widths simultaneously for all such competitors.

## Deviations

This isolates the sample-scale bound. Exclusion of bounded powers
and inconsistent rates is a separate global localization problem.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GenBetaSoft
open LeftGammaRace (profiled rawMarks localCriterion)
open Twopiece4GedProfilePath (first first_witness normalizedSum normalizedSum_bounds)
noncomputable section

variable {n : ℕ} {a p q c r d : ℝ} {x : Fin n → ℝ}

open MeasureTheory ProbabilityTheory
open scoped ENNReal

/-- A sharp fit can use the same rate and move the shift to the
minimum, so a soft winner must meet this benchmark. -/
def Competitive (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) (a p q : ℝ) : Prop :=
  (∀ i, 0 ≤ x i) ∧ 0 < p ∧ 0 < q ∧ r/2 ≤ p*a ∧ p*a ≤ 101*r/100 ∧
    profiled hn r x (p*a,0) ≤ sample (fun i ↦ c + x i) a p q

theorem mass_le_normalized (hn : 0 < n) (hr : 0 < r) (ha : 0 < a) (hx : ∀ i, 0 ≤ x i) :
    mass x a ≤ normalizedSum hn (rawMarks r x) (n*r/a) := by
  have hf : 0 ≤ first hn (rawMarks r x) := by
    obtain ⟨i,hi⟩ := first_witness hn (rawMarks r x)
    rw [hi]
    exact mul_nonneg (by positivity) (hx i)
  apply Finset.sum_le_sum
  intro i _
  apply exp_le_exp.mpr
  rw [le_div_iff₀ (by positivity : 0 < (n:ℝ)*r/a)]
  unfold rawMarks at hf ⊢
  field_simp
  linarith

theorem width_condition (hr : 0 < r) (hc : 0 < c) :
    ∀ᶠ a : ℝ in atTop, 0 < a ∧ r/a ≤ 1/20 ∧
      ∀ {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p q : ℝ}, Competitive hn r c x a p q →
        1 < n*r/a ∧ mass x a < (5/6)*(n*r/a) := by
  obtain ⟨b,hb,hb'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0 < b at hb
  have hlim : Tendsto (fun a : ℝ ↦ (101*r/100)/a) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_id
  filter_upwards [eventually_gt_atTop (0:ℝ), eventually_ge_atTop (20*r),
    hlim.eventually (gt_mem_nhds hb), error_small hr hc (show (0:ℝ)<1/100 by norm_num)]
      with a ha hlarge hl he
  have hw : r/a ≤ 1/20 := (div_le_iff₀ ha).mpr (by linarith)
  refine ⟨ha, hw, ?_⟩
  intro n hn x p q hcomp
  obtain ⟨hx,hp,hq,hlo,hhi,hfit⟩ := hcomp
  have hp' : p ≤ 1 := by nlinarith
  have hb0 : p < b := ((le_div_iff₀ ha).mpr hhi).trans_lt hl
  have hnorm : GammaPowerLayer.normalizer p ≤ 3/4*p :=
    hb' (show p ∈ Ioc 0 b from ⟨hp,hb0.le⟩)
  have hu := (comparison hn hr hc hx ha hp hp' he.1).2 q hq
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  let τ := n*r/a
  let Z := normalizedSum hn (rawMarks r x) τ
  have ht : 0 < τ := by unfold τ; positivity
  have ht₁ : τ/2 ≤ n*p := by
    unfold τ
    rw [div_right_comm, div_le_iff₀ ha]
    linarith [mul_le_mul_of_nonneg_left hlo hn'.le]
  have ht₂ : (n:ℝ)*p ≤ 101*τ/100 := by
    unfold τ
    rw [← mul_div_assoc, div_right_comm, le_div_iff₀ ha]
    linarith [mul_le_mul_of_nonneg_left hhi hn'.le]
  have hz : 1 ≤ Z := (normalizedSum_bounds hn _ ht.le).1
  have hz' : 0 < Z := zero_lt_one.trans_le hz
  have hk : 0 < (n:ℝ)*p := mul_pos hn' hp
  have hgain := hfit.trans hu
  unfold profiled at hgain
  rw [LeftGammaRace.local_zero] at hgain
  have hγ : Twopiece4GedProfilePath.gammaTerm n (n*p) = n*GammaPowerLayer.normalizer p := by
    unfold Twopiece4GedProfilePath.gammaTerm GammaPowerLayer.normalizer
    rw [show (n:ℝ)*p/n = p by field_simp]
    ring
  simp only [localCriterion, show p*a/r*(n*r/a) = (n:ℝ)*p by field_simp, hγ] at hgain
  have hlog : 23/100 ≤ log ((n:ℝ)*p/Z) := by
    rw [log_div hk.ne' hz'.ne']
    by_contra! h
    have h' := mul_lt_mul_of_pos_left h hk
    unfold Z τ at h'
    unfold τ at ht₁
    linarith only [hgain, he.2 n, ht₁, mul_le_mul_of_nonneg_left hnorm hn'.le, h']
  have hz₀ : (123/100)*Z ≤ (n:ℝ)*p := by
    apply (le_div_iff₀ hz').mp
    linarith [log_le_sub_one_of_pos (div_pos hk hz')]
  have hm : mass x a ≤ Z := mass_le_normalized hn hr ha hx
  change 1 < τ ∧ mass x a < (5/6)*τ
  constructor <;> linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem width_tail (hr : 0 < r) (hc : 0 < c) :
    ∃ A > 0, ∀ (s : IIDSample P (expMeasure r)) {n : ℕ} (hn : 0 < n) {M : ℝ}, 0 < M →
      P {ω | ∃ a ≥ A, ∃ p q, Competitive hn r c (fun i ↦ s.obs i ω) a p q ∧
        n*r/a ∉ Ioc (1:ℝ) (r*M)} ≤ ENNReal.ofReal (8400/(r*M)) := by
  obtain ⟨A,hA⟩ := eventually_atTop.1 (width_condition hr hc)
  refine ⟨A, (hA A le_rfl).1, ?_⟩
  intro s n hn M hM
  apply le_trans (measure_mono ?_) (PowerLayerWidthBounds.uniform_lower_failure hr hM s hn)
  rintro ω ⟨a,ha,p,q,hcomp,hbad⟩
  obtain ⟨ha',hw,ho⟩ := hA a ha
  obtain ⟨h₁,h₂⟩ := ho hn hcomp
  have hhi : r*M < n*r/a := lt_of_not_ge (fun h ↦ hbad ⟨h₁,h⟩)
  refine ⟨1/a, ?_, ?_, ?_⟩
  · rw [div_le_div_iff₀ (by positivity) ha']
    rw [lt_div_iff₀ ha'] at hhi
    apply le_of_mul_le_mul_left _ hr
    linarith
  · rwa [← mul_div_assoc, mul_one]
  · unfold PowerLayerWidthBounds.layerSum PowerLayerWidthBounds.mark
    rw [← Fin.sum_univ_eq_sum_range]
    simp only [div_one, div_div_eq_mul_div, mul_comm _ a]
    simpa [mass, div_eq_mul_inv, mul_comm, mul_assoc, mul_left_comm] using h₂

end
end Asymptotics.GenBetaSoft
end
