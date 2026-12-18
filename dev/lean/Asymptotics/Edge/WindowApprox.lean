module

public import Asymptotics.Basic.WindowWinner
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Convergence through expanding windows

Use two limits in order. First let sample size tend to infinity at a fixed
cutoff, then remove the cutoff. The approximations can be paired or stacked
on a finite list before taking the limit.

## Deviations

The error condition uses outer probability. Only the final statistics
and the approximating laws need measurability.
-/

public section

open MeasureTheory ProbabilityTheory Filter Set Metric Topology
open scoped ENNReal
namespace Asymptotics.Edge

variable {Ω Ξ E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} {Q : Measure Ξ} [MetricSpace E] [MetricSpace F]

@[expose] def WindowApprox (P : Measure Ω) (X : ℕ → Ω → E) (A : ℕ → ℕ → Ω → E) : Prop :=
  ∀ δ > 0, ∀ ε > 0, ∀ᶠ k in atTop, ∀ᶠ n in atTop,
    P.real {w | δ ≤ dist (A k n w) (X n w)} ≤ ε

namespace WindowApprox

variable {X : ℕ → Ω → E} {A : ℕ → ℕ → Ω → E} {Y : ℕ → Ω → F}
  {B : ℕ → ℕ → Ω → F}

theorem same (P : Measure Ω) (X : ℕ → Ω → E) : WindowApprox P X (fun _ ↦ X) := by
  intro δ hd ε he
  exact .of_forall fun _ ↦ .of_forall fun _ ↦ by simp [hd.not_ge,he.le]

theorem pair [IsProbabilityMeasure P] (hx : WindowApprox P X A) (hy : WindowApprox P Y B) :
    WindowApprox P (fun n w ↦ (X n w,Y n w)) (fun k n w ↦ (A k n w,B k n w)) := by
  intro δ hd ε he
  filter_upwards [hx δ hd _ (half_pos he),hy δ hd _ (half_pos he)] with k h1 h2
  filter_upwards [h1,h2] with n hn hm
  apply le_trans _ ((add_le_add hn hm).trans (by linarith))
  apply le_trans _ (measureReal_union_le _ _)
  refine measureReal_mono ?_
  intro w hw
  simpa only [mem_union,mem_ofPred_eq,Prod.dist_eq,le_max_iff] using hw

theorem list [IsProbabilityMeasure P] {ι : Type*} [Fintype ι]
    {X : ℕ → Ω → ι → E} {A : ℕ → ℕ → Ω → ι → E}
    (h : ∀ i, WindowApprox P (fun n w ↦ X n w i) (fun k n w ↦ A k n w i)) :
    WindowApprox P X A := by
  intro δ hd ε he
  let a := ε / (Fintype.card ι + 1 : ℝ)
  have ha : 0 < a := by unfold a; positivity
  filter_upwards [eventually_all.mpr fun i ↦ h i δ hd a ha] with k hk
  filter_upwards [eventually_all.mpr hk] with n hn
  let S (i : ι) := {w | δ ≤ dist (A k n w i) (X n w i)}
  have hs : {w | δ ≤ dist (A k n w) (X n w)} ⊆ ⋃ i, S i := by
    intro w hw
    by_contra h'
    apply (show δ ≤ dist (A k n w) (X n w) from hw).not_gt
    exact (dist_pi_lt_iff hd).mpr fun i ↦ lt_of_not_ge fun hi ↦ h' (mem_iUnion.mpr ⟨i,hi⟩)
  calc
    _ ≤ P.real (⋃ i, S i) := measureReal_mono hs
    _ ≤ ∑ i, P.real (S i) := measureReal_iUnion_fintype_le _
    _ ≤ ∑ _ : ι, a := Finset.sum_le_sum fun i _ ↦ hn i
    _ ≤ ε := by
      simp only [Finset.sum_const,Finset.card_univ,nsmul_eq_mul,a]
      field_simp
      linarith

variable [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [MeasurableSpace E] [BorelSpace E] {Z : Ξ → E} {T : ℕ → Ξ → E}

theorem transfer (ha : WindowApprox P X A) (hm : ∀ n, AEMeasurable (X n) P)
    (hw : ∀ k, TendstoInDistribution (A k) atTop (T k) (fun _ ↦ P) Q)
    (ht : TendstoInDistribution T atTop Z (fun _ ↦ Q) Q) :
    TendstoInDistribution X atTop Z (fun _ ↦ P) Q := by
  apply winner_of_windows hm ht.aemeasurable_limit
  intro ε he S hs
  obtain ⟨b,_,hb,hb'⟩ := ENNReal.lt_iff_exists_real_btwn.mp he
  have hb0 := ENNReal.ofReal_pos.mp hb
  have hS := tendsto_measure_cthickening_of_isClosed (μ := Q.map Z)
    ⟨1,one_pos,measure_ne_top _ _⟩ hs
  have hd : ∀ δ > 0, limsup (fun n ↦ P {w | X n w ∈ S}) atTop ≤
      (Q.map Z) (cthickening δ S) + ε := by
    intro δ hδ
    have h : ∀ᶠ k in atTop, limsup (fun n ↦ P {w | X n w ∈ S}) atTop ≤
        (Q.map (T k)) (cthickening δ S) + ε := by
      filter_upwards [ha δ hδ b hb0] with k hk
      have he' : ∀ᶠ n in atTop, P {w | X n w ∈ S} ≤
          (P.map (A k n)) (cthickening δ S) + ε := by
        filter_upwards [hk] with n hn
        rw [Measure.map_apply_of_aemeasurable ((hw k).forall_aemeasurable n)
          isClosed_cthickening.measurableSet]
        have hn' := (ENNReal.ofReal_le_ofReal hn).trans hb'.le
        rw [ofReal_measureReal] at hn'
        refine le_trans ?_ (add_le_add le_rfl hn')
        apply le_trans _ (measure_union_le _ _)
        apply measure_mono
        intro w hw'
        exact or_iff_not_imp_right.mpr fun h' ↦ mem_cthickening_of_dist_le _ _ _ _ hw'
          (lt_of_not_ge h').le
      have hlim := limsup_le_limsup he'
      rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at hlim
      exact hlim.trans (add_le_add
        (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto (hw k).tendsto
          isClosed_cthickening) le_rfl)
    have hlim := limsup_le_limsup h
    rw [limsup_const,limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at hlim
    exact hlim.trans (add_le_add (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto
      ht.tendsto isClosed_cthickening) le_rfl)
  have h0 := hS.mono_left (show 𝓝[>] (0 : ℝ) ≤ 𝓝 0 from nhdsWithin_le_nhds)
  have h := ge_of_tendsto (h0.add_const ε)
    ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).mono fun δ hδ ↦ hd δ hδ)
  rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit hs.measurableSet] at h
  exact h.trans le_self_add

end WindowApprox
end Asymptotics.Edge
