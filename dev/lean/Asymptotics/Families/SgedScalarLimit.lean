module

public import Asymptotics.Families.SgedScalarSplit
import Asymptotics.Basic.IIDMixing

set_option linter.style.header false

/-! # Independence survives removing the order statistic normalization

On the marked representation the (k+1)-st left distance is bounded on
the scale of n times the endpoint error, for every fixed k. The
residual span therefore converges to one, so dividing the opposite
distances by this span does not affect the limiting sequence.

## Deviations

Both limits are taken in the countable product topology.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedThin
open BhattRace BhattExperiment

private theorem reverse_sorted {n i : ℕ} (hi : i < n) (x : Fin n → ℝ) :
    sorted n (fun j ↦ n - x j) i = n - sorted n x (n - 1 - i) := by
  let y (j : Fin n) := n - (x ∘ Tuple.sort x) j.rev
  have hm : Monotone y := fun _ _ h ↦
    sub_le_sub_left (Tuple.monotone_sort x (Fin.rev_le_rev.mpr h)) _
  have he : sorted n y = sorted n (fun j ↦ n - x j) :=
    sorted_perm (Fin.revPerm.trans (Tuple.sort x)) (fun j ↦ n - x j)
  rw [← he,sorted,sorted,dite_eq_left hi,dite_eq_left (show n-1-i < n by omega),
    Tuple.sort_eq_refl_iff_monotone.mpr hm]
  change n - (x ∘ Tuple.sort x) (⟨i,hi⟩ : Fin n).rev = _
  rw [show (⟨i,hi⟩ : Fin n).rev = ⟨n-1-i,by omega⟩ by
    apply Fin.ext
    rw [Fin.val_rev]
    simp only
    omega]

theorem marked_reverse {n i : ℕ} (hi : i < n) (w : Path) :
    marked false n w i = n - marked true n w (n - 1 - i) := by
  have he : (fun j : Fin n ↦ GedMoving.mark w false n j.val) =
      fun j : Fin n ↦ n - GedMoving.mark w true n j.val := by
    funext j
    unfold GedMoving.mark
    cases w.1 j.val <;> simp
  rw [marked,he,reverse_sorted hi,marked]

theorem back_limit {w : Path} (hw : Good w) (k : ℕ) :
    Tendsto (fun n ↦ back k n (marked true n w)) atTop (𝓝 (thinned false w)) := by
  apply tendsto_pi_nhds.mpr
  intro i
  have hl := tendsto_pi_nhds.mp (marked_limit true hw) k
  have hr := tendsto_pi_nhds.mp (marked_limit false hw) i
  have hd := (hl.div_atTop tendsto_natCast_atTop_atTop).const_sub 1
  rw [sub_zero] at hd
  have h := hr.div hd one_ne_zero
  rw [div_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (i+k+1)] with n hn
  rw [back,ite_eq_left hn,← marked_reverse (by omega : i < n)]
  rfl

theorem front_limit {w : Path} (hw : Good w) (k : ℕ) :
    Tendsto (fun n ↦ front k (marked true n w)) atTop (𝓝 (front k (thinned true w))) := by
  apply tendsto_pi_nhds.mpr
  intro i
  unfold front
  by_cases hi : i ≤ k
  · simp only [ite_eq_left hi]
    exact tendsto_pi_nhds.mp (marked_limit true hw) i
  · simp only [ite_eq_right hi]
    exact tendsto_const_nhds

theorem indep_of_ae_limit {Ω E F : Type*} [MeasurableSpace Ω]
    [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    [TopologicalSpace F] [PolishSpace F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure Ω} [IsProbabilityMeasure P] {X : ℕ → Ω → E} {Y : ℕ → Ω → F}
    {U : Ω → E} {V : Ω → F} (hX : ∀ n, Measurable (X n))
    (hY : ∀ n, Measurable (Y n)) (hU : Measurable U) (hV : Measurable V)
    (hL : ∀ᵐ w ∂P, Tendsto (fun n ↦ X n w) atTop (𝓝 (U w)))
    (hR : ∀ᵐ w ∂P, Tendsto (fun n ↦ Y n w) atTop (𝓝 (V w)))
    (hI : ∀ᶠ n in atTop, IndepFun (X n) (Y n) P) : IndepFun U V P := by
  have hl := tendstoInDistribution_of_ae_tendsto (fun n ↦ (hX n).aemeasurable)
    hU.aemeasurable hL
  have hr := tendstoInDistribution_of_ae_tendsto (fun n ↦ (hY n).aemeasurable)
    hV.aemeasurable hR
  have hp := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ ((hX n).prodMk (hY n)).aemeasurable) (hU.prodMk hV).aemeasurable
    ((hL.and hR).mono fun _ hw ↦ hw.1.prodMk_nhds hw.2)
  have ht := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
    (hl.tendsto.prodMk_nhds hr.tendsto)
  have he := tendsto_nhds_unique_of_eventuallyEq hp.tendsto ht
    (hI.mono fun n hn ↦ Subtype.ext
      (hn.map_prod_eq_prod_map_map (hX n).aemeasurable (hY n).aemeasurable))
  exact (indepFun_iff_map_prod_eq_prod_map_map hU.aemeasurable hV.aemeasurable).mpr
    (congrArg Subtype.val he)

end Asymptotics.SgedThin
