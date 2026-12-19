module

public import Asymptotics.Basic.SmoothingSelector
public import Asymptotics.Families.LeftEMGEdgeUnique

set_option linter.style.header false

/-! # A measurable and almost surely unique winner for Poisson smoothing

A gap at zero precedes the rate-one arrivals. A continuous decreasing
integrable loss gives summable penalties on all good paths, so the contrast
is a series criterion and `SmoothingWinner.series_winner` supplies a
measurable selector. Varying adjacent spacings in opposite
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

/-- A measurable winner on all good paths where the maximum is attained. -/
theorem exists_winner (hψ : SmoothingPenalty.Kernel ψ)
    (ha : ∀ x ∈ good, ∃ p ∈ insert (0 : Point) smooth,
      IsMaxOn (contrast ψ x) (insert 0 smooth) p) :
    Nonempty (SmoothingWinner.Winner (fun _ ↦ insert (0 : Point) smooth) good (contrast ψ)) := by
  have hl := hψ.cont
  refine SmoothingWinner.series_winner (0 : Point) smooth_sigma ⟨(0, 1), (zero_lt_one : (0 : ℝ) < 1)⟩
    (measurable_contrast hψ) (b := fun p ↦ p.1 - ψ (-p.1 / p.2)) (fun p (hp : 0 < p.2) ↦ ?_)
    (t := fun x p i ↦ ψ ((gap x i - p.1) / p.2)) (fun i z hz ↦ ?_) (fun _ _ _ ↦ hψ.nonneg _)
    fun x hx ↦ ⟨fun p (hp : 0 < p.2) ↦ ⟨summable hψ hx p hp, ?_⟩, ha x hx⟩
  · apply ContinuousAt.continuousWithinAt
    fun_prop (disch := exact hp.ne')
  · have hp : 0 < z.2.2 := hz.2
    apply ContinuousAt.continuousWithinAt
    unfold gap
    fun_prop (disch := exact hp.ne')
  · simp only [contrast, if_pos hp, sub_sub]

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
