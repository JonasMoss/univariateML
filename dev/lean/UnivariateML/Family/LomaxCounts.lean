module

public import UnivariateML.Family.LomaxChart
public import UnivariateML.Family.LomaxSaturation
import UnivariateML.Family.LomaxScaleSmooth
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Prescribing the number of Lomax MLEs in a chart

Keep the target scores zero. Either raise the selected peaks above the
exponential height or lower all the other peaks below it.
The troughs remain lower by continuity, so saturation identifies exactly
the selected peaks as global fits.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open LomaxPeaks Lomax LomaxTwoPoint Filter Topology

variable {n k : ℕ}

private theorem Chart.nearby (a : Chart n k) :
    ∀ᶠ y in 𝓝 (0 : Target k),
      (∀ i, 0 < a.v i ∧ a.v i < a.r y i) ∧
      (∀ i j, i < j → a.r y j < a.v i) ∧
      (∀ i, F (a.x y) (a.v i) < 0) ∧
      ∀ i j, F (a.x y) (a.v i) < (y j).1 := by
  have hr := continuousAt_pi.mp a.rs.continuousAt
  have hF (i : Fin k) :
      ContinuousAt (fun y ↦ F (a.x y) (a.v i)) (0 : Target k) := by
    have h := old_smooth (p := fun _ ↦ 0) (h := fun _ ↦ 0) (r := fun _ ↦ a.v i)
      a.hn contDiffAt_const a.xs contDiffAt_const contDiffAt_const rfl a.pos (a.sep i).1
    simpa only [old_zero, residual] using h.continuousAt.fst
  refine Eventually.and (eventually_all.mpr fun i ↦ ?_) (Eventually.and
    (eventually_all.mpr fun i ↦ eventually_all.mpr fun j ↦ ?_) (Eventually.and
      (eventually_all.mpr fun i ↦ ?_) (eventually_all.mpr fun i ↦ eventually_all.mpr fun j ↦ ?_)))
  · exact (continuousAt_const.eventually_lt (hr i) (a.sep i).2).mono
      (fun _ h ↦ ⟨(a.sep i).1, h⟩)
  · by_cases hij : i < j
    · exact ((hr j).eventually_lt continuousAt_const (a.ord i j hij)).mono fun _ h _ ↦ h
    exact Eventually.of_forall fun _ h ↦ (hij h).elim
  · exact (hF i).eventually_lt continuousAt_const (a.low i)
  exact (hF i).eventually_lt (continuous_apply j).continuousAt.fst (a.low i)

private theorem score_of_residual {x : Fin n → ℝ} {r : ℝ}
    (hz : (residual x r).2 = 0) : H x r = 0 := by
  change (Ar x r + 1) * U x r - 1 = 0 at hz
  have hu : U x r ≠ 0 := by
    intro hu
    simp [hu] at hz
  unfold H B
  rw [sub_eq_zero, eq_div_iff hu]
  linarith only [hz]

private theorem small_targets (s : Finset (Fin k)) (b : ℝ) :
    Tendsto (fun δ : ℝ ↦ fun i ↦ (if i ∈ s then b * δ else b * δ - δ, (0 : ℝ))) (𝓝[>] 0)
      (𝓝 (0 : Target k)) := by
  apply tendsto_nhdsWithin_of_tendsto_nhds
  apply tendsto_pi_nhds.mpr
  intro i
  change Tendsto (fun δ : ℝ ↦ (if i ∈ s then b * δ else b * δ - δ, (0 : ℝ)))
    (𝓝 0) (𝓝 ((0 : ℝ), (0 : ℝ)))
  have hid : Tendsto (fun δ : ℝ ↦ δ) (𝓝 0) (𝓝 0) := tendsto_id
  have hb := hid.const_mul b
  by_cases h : i ∈ s
  · simpa [h] using hb.prodMk_nhds (tendsto_const_nhds (x := (0 : ℝ)))
  simpa [h] using (hb.sub hid).prodMk_nhds (tendsto_const_nhds (x := (0 : ℝ)))

/-- Select `j` heights at `b * δ` and place the remaining heights at `b * δ - δ`.
A positive selected height requires at least one selected rate. -/
private theorem Chart.prescribe (a : Chart n k) (j : ℕ) (hj : j ≤ k)
    (b : ℝ) (hb : 0 ≤ b) (hsel : b = 0 ∨ 0 < j) :
    ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧ (Finset.univ.image x).card = k + 1 ∧
      (winners x).ncard = j ∧ ∃ δ > (0 : ℝ), ∀ p ∈ winners x,
        logLik x p.1 p.2 - bestExp x = n * (b * δ) := by
  obtain ⟨s, _, hs⟩ := Finset.exists_subset_card_eq
    (show j ≤ (Finset.univ : Finset (Fin k)).card by simpa using hj)
  let y (δ : ℝ) : Target k := fun i ↦ (if i ∈ s then b * δ else b * δ - δ, 0)
  have hδ : ∀ᶠ δ : ℝ in 𝓝[>] 0, 0 < δ := self_mem_nhdsWithin
  obtain ⟨δ, hpos, ⟨hx, hc, he⟩, hv, ho, hl, hm⟩ :=
    (hδ.and ((small_targets s b).eventually (a.valid.and a.nearby))).exists
  let x := a.x (y δ)
  let r := a.r (y δ)
  have hf (i : Fin k) : F x (r i) = (y δ i).1 := congrArg Prod.fst (he i)
  have hz (i : Fin k) : H x (r i) = 0 :=
    score_of_residual (congrArg Prod.snd (he i))
  have hle (i : Fin k) : F x (r i) ≤ b * δ := by
    rw [hf]
    simp only [y]
    split <;> linarith only [hpos]
  have hbelow (i j : Fin k) : F x (a.v i) < F x (r j) := by
    rw [hf]
    exact hm i j
  have hset : {i | F x (r i) = b * δ} = (s : Set (Fin k)) := by
    ext i
    simp [hf, y, hpos.ne', sub_eq_self]
  have hatt : b * δ = 0 ∨ ∃ i, F x (r i) = b * δ := by
    rcases hsel with rfl | hj'
    · exact Or.inl (zero_mul _)
    obtain ⟨i, hi⟩ := Finset.card_pos.mp (hs.symm ▸ hj')
    exact Or.inr ⟨i, by simp [hf, y, hi]⟩
  have hw := saturated_at a.hn hx hc r a.v hv ho hz hl hbelow (mul_nonneg hb hpos.le) hle hatt
  change winners x = (fun i ↦ (shape x (r i), r i)) '' {i | F x (r i) = b * δ} at hw
  refine ⟨x, hx, hc, ?_, δ, hpos, ?_⟩
  · have hr : StrictAnti r := fun i j hij ↦ (ho i j hij).trans (hv i).2
    have hinj : Function.Injective (fun i ↦ (shape x (r i), r i)) :=
      fun _ _ h ↦ hr.injective (congrArg Prod.snd h)
    rw [hw, hset, Set.ncard_image_of_injective _ hinj, Set.ncard_coe_finset, hs]
  rw [hw]
  rintro _ ⟨i, hi, rfl⟩
  have hp : 0 < r i := (hv i).1.trans (hv i).2
  change logLik x (shape x (r i)) (r i) - bestExp x = n * (b * δ)
  rw [profile_gap a.hn hx hp, ← F_eq_gap a.hn hx, show F x (r i) = b * δ from hi]

/-- Every count from zero through the number of chart rates is realized on
the same number of observations and distinct levels. All selected finite
maxima have the height of the optimized exponential limit. -/
theorem Chart.realize (a : Chart n k) (j : ℕ) (hj : j ≤ k) :
    ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧ (Finset.univ.image x).card = k + 1 ∧
      (winners x).ncard = j ∧ ∀ p ∈ winners x, logLik x p.1 p.2 = bestExp x := by
  obtain ⟨x, hx, hc, hw, δ, _, he⟩ := a.prescribe j hj 0 le_rfl (Or.inl rfl)
  refine ⟨x, hx, hc, hw, fun p hp ↦ sub_eq_zero.mp ?_⟩
  simpa using he p hp

/-- Every positive count up to the number of chart rates is realized
strictly above the optimized exponential limit. -/
theorem Chart.realize_above (a : Chart n k) (j : ℕ) (hj0 : 0 < j) (hj : j ≤ k) :
    ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧ (Finset.univ.image x).card = k + 1 ∧
      (winners x).ncard = j ∧ ∀ p ∈ winners x, bestExp x < logLik x p.1 p.2 := by
  obtain ⟨x, hx, hc, hw, δ, hδ, he⟩ := a.prescribe j hj 1 zero_le_one (Or.inr hj0)
  refine ⟨x, hx, hc, hw, fun p hp ↦ sub_pos.mp ?_⟩
  rw [he p hp, one_mul]
  exact mul_pos (Nat.cast_pos.mpr a.hn) hδ

end UnivariateML.LomaxScale
