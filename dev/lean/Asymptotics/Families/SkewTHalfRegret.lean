module

public import Asymptotics.Families.SkewTHalfAgreement
import all Asymptotics.Families.SkewTHalfAgreement

set_option linter.style.header false

/-! # Reoptimizing skew-Student nuisance parameters on the hard face

At any consistent competing scale and inverse degrees of freedom,
realize the limiting edge winner as a finite-sample trial. Its gain over
the competing hard fit has the same limit as the gain of the global
maximizer over its own hard fit. Global optimality therefore makes any
positive improvement in the hard fit vanish.

## Deviations

The theorem is pathwise under the empirical limits in `SkewTHalfBulk.Good`.
It requires consistency of the competing nuisance parameters. For
measurability outside the parameter domain, inverse degrees of freedom
are clipped to [0,1].
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfRegret

open TwoPieceStudentRegular (V)
open HalfSkewStudentConfine (D truth)
open HalfStudentFiniteTruth (H)
open LeftEMGEdgeWindow (Point smooth gap_upper_ae)
open LeftEMGEdgeUnique (good good_ae)
open Twopiece4GedProfilePath
open SkewTHalfLocalization SkewTHalfProfile SkewTHalfQuantile SkewTHalfRace
open SkewTHalfAgreement SkewTHalfUnique
open SkewTHalfBulk (Good)

noncomputable def hardLog (n : ℕ) (y : Fin n → ℝ) (q : V) :=
  ∑ i, log (H (q 1) (min 1 (max 0 (q 3))) (y i - low n y))

noncomputable def regret (n : ℕ) (y : Fin n → ℝ) (q r : V) :=
  max 0 (hardLog n y r - hardLog n y q)

variable {n : ℕ} {b t : ℝ} {q r : V}

theorem hardLog_eq (hn : 0 < n) (y : Fin n → ℝ) (hq : q ∈ D) :
    hardLog n y q = ∑ i, log (H (q 1) (q 3) (y i - first hn y)) := by
  simp only [hardLog, low, dite_eq_left hn, max_eq_right hq.2.2.1, min_eq_right hq.2.2.2]

theorem hardLog_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : V) :
    hardLog n (y ∘ σ) q = hardLog n y q := by
  have he : low n (y ∘ σ) = low n y := by
    unfold low
    split <;> simp [first_perm]
  unfold hardLog
  rw [he]
  exact Equiv.sum_comp σ (fun i ↦ log (H (q 1) (min 1 (max 0 (q 3))) (y i - low n y)))

theorem regret_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q r : V) :
    regret n (y ∘ σ) q r = regret n y q r := by simp only [regret, hardLog_perm]

theorem measurable_hardLog (n : ℕ) : Measurable (Function.uncurry (hardLog n)) := by
  have hl : Measurable (low n) := by
    unfold low
    by_cases hn : 0 < n
    · simp only [dite_eq_left hn]
      exact (first_continuous hn).measurable
    · simp only [dite_eq_right hn]
      exact measurable_const
  unfold Function.uncurry hardLog H
  apply Finset.measurable_fun_sum
  intro i _
  fun_prop

theorem measurable_regret (n : ℕ) :
    Measurable (fun z : (Fin n → ℝ) × V × V ↦ regret n z.1 z.2.1 z.2.2) :=
  measurable_const.max
    (((measurable_hardLog n).comp (measurable_fst.prodMk measurable_snd.snd)).sub
      ((measurable_hardLog n).comp (measurable_fst.prodMk measurable_snd.fst)))

/-- A realized trial at the competitor bounds the difference of hard
log likelihoods by the difference of edge gains. -/
theorem regret_le {C : ℝ} (hC : 0 < C) (hn : 0 < n) {y : Fin n → ℝ}
    (hq : win y q) (hr : r ∈ D) {p : Point} (hp : p ∈ insert (0 : Point) smooth) :
    regret n y q r ≤ max 0 ((report C n y q).2.2.1 - sample C n y r p) := by
  obtain ⟨v,hv,hvp,he⟩ := realize hC hn y hr.1 hr.2.2 hp
  have hlog := log_le_log hvp (hq.2.2.2 v hv)
  have hq' := profile_eq hC hn hq.1 hq.2.1 hq.2.2.1 hq.2.2.2
  unfold regret
  apply max_le_max le_rfl
  simp only [hardLog_eq hn y hr, hardLog_eq hn y hq.1, report, sample_eq _ hn _ hq.1,
    sample_eq _ hn _ hr, low, dite_eq_left hn, hq', he]
  linarith only [hlog]

/-- The same full-measure event works for all consistent competitors,
including a separately maximizing hard fit if it is consistent. -/
theorem regret_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    ∀ᵐ x ∂stdExpSpace, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      Good b t (N := N) (fun j ↦ obs b t (N j) x) → ∀ q : ℕ → V,
      Tendsto q atTop (𝓝 (truth b t)) → (∀ᶠ j in atTop, win (obs b t (N j) x) (q j)) →
      ∀ r : ℕ → V, Tendsto r atTop (𝓝 (truth b t)) → (∀ᶠ j in atTop, r j ∈ D) →
      Tendsto (fun j ↦ regret (N j) (obs b t (N j) x) (q j) (r j)) atTop (𝓝 0) := by
  filter_upwards [good_ae gap_upper_ae, agreement hb ht] with x hx ha
  intro N hN hy q hq hf r hr hrD
  have h := (ha N hN hy q hq hf).snd_nhds.snd_nhds.fst_nhds
  have hp := (winner_spec ht x hx).1
  have htrial : Tendsto (fun j ↦ sample (c b t) (N j) (obs b t (N j) x) (r j)
      (winner ht x)) atTop (𝓝 (value ht x)) := by
    rcases hp with hzero | hsm
    · simp only [value, hzero, SkewTHalfWindow.limit, Prod.snd_zero, lt_self_iff_false,
        ite_false]
      apply tendsto_const_nhds.congr'
      filter_upwards with j
      unfold sample
      split <;> simp [trial]
    · exact moving hb ht hx hN hy hr hrD hsm tendsto_const_nhds
  have hdiff := (tendsto_const_nhds (x := (0 : ℝ))).max (h.sub htrial)
  change Tendsto _ atTop (𝓝 (max 0 (value ht x - value ht x))) at hdiff
  rw [sub_self, max_self] at hdiff
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hdiff
    (.of_forall fun _ ↦ le_max_left _ _) ?_
  filter_upwards [hf, hrD, hN.eventually (eventually_gt_atTop 0)] with j hj hjr hn
  exact regret_le (c_pos hb t) hn hj hjr hp

end Asymptotics.SkewTHalfRegret
