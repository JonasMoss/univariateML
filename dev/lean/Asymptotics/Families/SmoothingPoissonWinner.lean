module

public import Asymptotics.Basic.SmoothingSelector
public import Asymptotics.Families.LeftEMGEdgeUnique

set_option linter.style.header false

/-! # A measurable and almost surely unique winner for Poisson smoothing

A gap at zero precedes the rate-one arrivals. A continuous decreasing
integrable loss gives summable penalties on all good paths. The infimum
of finite contrasts is an upper semicontinuous envelope on positive widths,
which supplies a measurable selector. Varying adjacent spacings in opposite
directions then identifies every active trial by its far-mark scores.

## Deviations

Attainment on all good paths is an input. The trials range over all real
displacements and strictly positive widths plus the hard fit at zero.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SmoothingPoissonWinner

open Twopiece4GedRaceConvergence Twopiece4GedPathLaw SmoothingUnique
open LeftEMGEdgeWindow (Point smooth gap_upper_ae)
open LeftEMGEdgeUnique (line good good_ae gap_diverges gap_move)

open Real in
theorem smooth_sigma : IsSigmaCompact smooth := by
  have he : smooth = range (fun p : Point ↦ (p.1, exp p.2)) := by
    ext p
    constructor
    · intro hp
      exact ⟨(p.1, log p.2), Prod.ext rfl (exp_log hp)⟩
    · rintro ⟨q,rfl⟩
      exact exp_pos _
  rw [he]
  exact isSigmaCompact_range (continuous_fst.prodMk (Real.continuous_exp.comp continuous_snd))

noncomputable def contrast (ψ : ℝ → ℝ) (x : ℕ → ℝ) (p : Point) :=
  if 0 < p.2 then p.1 - (ψ (-p.1 / p.2) + ∑' i, ψ ((gap x i - p.1) / p.2)) else 0

variable {ψ : ℝ → ℝ}

theorem measurable_contrast (hψ : SmoothingPenalty.Kernel ψ) :
    Measurable (Function.uncurry (contrast ψ)) := by
  have hl := hψ.cont.measurable
  unfold Function.uncurry contrast
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.sub (by fun_prop) (Measurable.add (hl.comp (by fun_prop))
      (Measurable.tsum fun i ↦ hl.comp ?_))) measurable_const
  unfold gap
  fun_prop

private theorem summable (hψ : SmoothingPenalty.Kernel ψ) {x : ℕ → ℝ} (hx : x ∈ good)
    (p : Point) (hp : p ∈ smooth) :
    Summable fun i ↦ ψ ((gap x i - p.1) / p.2) := by
  obtain ⟨_,h⟩ := LeftEMGEdgePenalty.gap_bound hx.1 hx.2.1
  exact hψ.summable (by norm_num : (0 : ℝ) < 1 / 2) h p.1 hp

private noncomputable def finite (ψ : ℝ → ℝ) (n : ℕ) (x : ℕ → ℝ) (p : Point) :=
  p.1 - ψ (-p.1 / p.2) - ∑ i ∈ Finset.range n, ψ ((gap x i - p.1) / p.2)

private noncomputable def envelope (ψ : ℝ → ℝ) (x : ℕ → ℝ) (p : Point) : EReal :=
  ⨅ n : ℕ, (finite ψ n x p : EReal)

private theorem envelope_usc (hψ : SmoothingPenalty.Kernel ψ) :
    UpperSemicontinuousOn (Function.uncurry (envelope ψ)) (univ ×ˢ smooth) := by
  apply upperSemicontinuousOn_iInf (f := fun n (z : (ℕ → ℝ) × Point) ↦ (finite ψ n z.1 z.2 : EReal))
  intro n
  apply ContinuousOn.upperSemicontinuousOn
  apply continuous_coe_real_ereal.comp_continuousOn
  have hl := hψ.cont
  intro z hz
  have hp : 0 < z.2.2 := hz.2
  apply ContinuousAt.continuousWithinAt
  unfold finite gap
  fun_prop (disch := exact hp.ne')

private theorem envelope_eq (hψ : SmoothingPenalty.Kernel ψ) {x : ℕ → ℝ} (hx : x ∈ good)
    (p : Point) (hp : p ∈ smooth) : envelope ψ x p = contrast ψ x p := by
  have ht : 0 < p.2 := hp
  rw [contrast, ite_eq_left ht, ← sub_sub]
  apply iInf_eq_of_tendsto
  · intro a b hab
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hab)
      (fun _ _ _ ↦ hψ.nonneg _)
  · exact (continuous_coe_real_ereal.tendsto _).comp
      ((summable hψ hx p hp).hasSum.tendsto_sum_nat.const_sub _)

theorem exists_winner (hψ : SmoothingPenalty.Kernel ψ)
    (ha : ∀ x ∈ good, ∃ p ∈ insert (0 : Point) smooth,
      IsMaxOn (contrast ψ x) (insert 0 smooth) p) :
    ∃ a : (ℕ → ℝ) → Point, Measurable a ∧ ∀ x, a x ∈ insert 0 smooth ∧
      (x ∈ good → IsMaxOn (contrast ψ x) (insert 0 smooth) (a x)) := by
  obtain ⟨a, hm, hw⟩ := SmoothingWinner.selector (0 : Point) smooth_sigma
    ⟨(0,1), (zero_lt_one : (0 : ℝ) < 1)⟩ (measurable_contrast hψ) (envelope_usc hψ)
  exact ⟨a, hm, fun x ↦ ⟨(hw x).1, fun hx ↦
    ((hw x).2 (envelope_eq hψ hx) (ha x hx)).1⟩⟩

private theorem contrast_move (hψ : SmoothingPenalty.Kernel ψ) {x : ℕ → ℝ} (hx : x ∈ good)
    {p : Point} (hp : p ∈ smooth) (n : ℕ) (u : ℝ) (hy : move (n + 2) (n + 3) x u ∈ good) :
    contrast ψ (move (n + 2) (n + 3) x u) p =
      contrast ψ x p + ψ ((gap x (n + 1) - p.1) / p.2) -
        ψ ((gap x (n + 1) + u - p.1) / p.2) := by
  have h := gain_change (p.1 - ψ (-p.1 / p.2)) (n + 1)
    (summable hψ hx p hp) (summable hψ hy p hp)
    (fun k hk ↦ by simp [gap_move, Ne.symm hk])
  have ht : 0 < p.2 := hp
  simpa only [contrast, ite_eq_left ht, sub_sub, gap_move x u n (n + 1), ↓reduceIte] using h

theorem unique (hψ : SmoothingPenalty.Kernel ψ) (K : Penalty) (he : K.loss = ψ)
    {V : (ℕ → ℝ) → ℝ} (hm : Measurable V)
    (hopt : ∀ x ∈ good, IsLUB (contrast ψ x '' insert (0 : Point) smooth) (V x)) :
    ∀ᵐ x ∂stdExpSpace, {p | p ∈ insert (0 : Point) smooth ∧
      IsMaxOn (contrast ψ x) (insert 0 smooth) p}.Subsingleton := by
  let E : Experiment stdExpSpace Unit (0 : Point) smooth (contrast ψ) V :=
    { line i := line gap_upper_ae i.2
      mark x _ n := gap x (n + 1)
      diverges := (good_ae gap_upper_ae).mono fun _ hx _ ↦ gap_diverges hx
      admissible := (good_ae gap_upper_ae).mono fun _ hx _ ↦ hx
      kernel _ := K
      r _ := 1
      r_pos _ := one_pos
      d p _ := p.1
      t p := p.2
      t_pos _ hp := hp
      separate := lt_irrefl (0 : ℝ)
      injective _ _ _ _ hd ht := Prod.ext (congrFun hd ()) ht
      measurable := hm
      optimum _ x hx := hopt x hx
      hard _ _ _ := by simp [contrast]
      change _ n x hx p hp u hy := by
        simp only [one_mul, he]
        exact contrast_move hψ hx hp n u hy }
  exact E.ae_smoothing_unique

end Asymptotics.SmoothingPoissonWinner
