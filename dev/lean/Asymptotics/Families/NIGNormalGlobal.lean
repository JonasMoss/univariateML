module

public import Asymptotics.Families.NIGNormalSelection
public import Asymptotics.Families.NIGNormalTransport
public import Asymptotics.Families.NIGNormalRefitLimit
public import Asymptotics.Families.NIGIGSup
import Mathlib.Tactic

set_option linter.style.header false

/-! # The global NIG estimator and both gains at normal truth

The report keeps the scaled fitted moment vector, twice the gain over
the best compatible normal, twice the gain over the specified normal
and the four component indicators. Both gains use the ordinary
likelihood supremum and are independent of the selector.

## Deviations

The fit uses standardized observations. The finite attainment statement
is also given in the original units. Supremum and refit statistics are
totalized on exceptional samples. The result allows within-branch ties.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open NIGDistinctEscape hiding V score
open Face (highProbability highProbability_iff)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m : Mask} {n : ℕ}

noncomputable def supGain (m : Mask) (y : Fin n → ℝ) :=
  sSup (finLogLikelihood nigLog y '' trials m) - ∑ i, truth (y i)

noncomputable def statistic (m : Mask) (y : Fin n → ℝ) :=
  2 * (supGain m y - refitGain m y)

theorem trials_nonempty (m : Mask) : (trials m).Nonempty := by
  have h := closure_nonempty_iff.mp (show (closure (coords '' trials m)).Nonempty from
    ⟨0,zero_mem m⟩)
  exact h.of_image

theorem measurable_supGain (m : Mask) (n : ℕ) : Measurable (supGain m (n := n)) := by
  apply Measurable.sub
  · apply ApproxSelector.measurable_sup (trials_nonempty m) (finLogLikelihood nigLog)
    · intro p hp
      unfold finLogLikelihood nigLog
      exact Finset.measurable_fun_sum _ fun i _ ↦
        ((observationDensity_continuous hp.1).measurable.comp (measurable_pi_apply i)).log
    · intro x
      unfold finLogLikelihood nigLog
      exact continuousOn_finsetSum _ fun i _ ↦
        (log_continuousOn_param (x i)).mono fun _ hp ↦ hp.1
  · unfold truth
    fun_prop

theorem Win.gain {y : Fin n → ℝ} {u : V} (hw : Win m y u) :
    supGain m y = contrast y u := by
  unfold supGain contrast
  congr 1
  refine IsLUB.csSup_eq ?_ ((trials_nonempty m).image _)
  rcases hw with ⟨p,hp,rfl,hb⟩ | ⟨hu,hz,hv,hs,hb⟩
  · simp only [closedLog_coords hp.1]
    exact IsGreatest.isLUB ⟨⟨p,hp,rfl⟩,by rintro _ ⟨q,hq,rfl⟩; exact hb q hq⟩
  · constructor
    · rintro _ ⟨q,hq,rfl⟩
      simpa only [closedLog,hz,ite_true] using hb q hq
    · intro b hb
      exact closed_le y hu hv hz.ge hs (fun q hq ↦ hb ⟨q,hq,rfl⟩)

noncomputable def Rule.report (r : Rule m) (y : Fin n → ℝ) : Report :=
  (√(n:ℝ) • r.fit n y,statistic m y,2 * supGain m y,flags (component (r.fit n y)))

theorem Rule.measurable_report (r : Rule m) (n : ℕ) : Measurable (r.report (n := n)) := by
  have hg := measurable_supGain m n
  exact ((r.meas n).const_smul (√(n:ℝ))).prodMk
    ((measurable_const.mul (hg.sub (measurable_refitGain m n))).prodMk
      ((measurable_const.mul hg).prodMk (measurable_component.comp (r.meas n))))

variable [IsProbabilityMeasure P] (s : IIDSample P (gaussianReal 0 1))

theorem attained (m : Mask) : ∀ᶠ i in highProbability P, ∃ u, Win m (data s i.1 i.2) u :=
  of_exact m s one_pos (fun n ↦ (measurable_data s n).nullMeasurable (measurable_win m n))
    (fun _ _ h ↦ h.1)

theorem Rule.global (r : Rule m) :
    TendstoInDistribution (fun n ω ↦ r.report (data s n ω)) atTop
      (result m) (fun _ ↦ P) law := by
  apply NIGNormalDecision.transfer m s
  · exact fun n ↦ (r.measurable_report n).comp_aemeasurable (measurable_data s n)
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  let z := normalizedScore s score
  have he' : 0 < ε/4 := by positivity
  have hn : ∀ᶠ i in highProbability P, |refitGain m (data s i.1 i.2) -
      objective (z i.1 i.2) (bestNormal m (z i.1 i.2))| < ε/4 := by
    rw [highProbability_iff]
    simpa only [not_lt,sub_zero,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (refit_limit m s) _ he')
  have hh : ∀ᶠ i in highProbability P,
      ‖r.report (data s i.1 i.2) - result m (z i.1 i.2)‖ < ε := by
    filter_upwards [r.approximation s he',hn,attained s m] with i hi hn hw
    obtain ⟨hc,hd,hg⟩ := hi
    rw [← (r.spec _ _ hw).gain] at hg
    simp only [report,result,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,max_lt_iff,
      Real.norm_eq_abs,statistic,z,hc,sub_self,norm_zero]
    refine ⟨hd.trans (by linarith only [he]),?_,?_,he⟩
    all_goals
      unfold z at hn
      rw [abs_lt] at hg hn ⊢
      constructor <;> linarith
  simpa only [not_lt,sub_zero] using highProbability_iff.mp hh

theorem raw_finite_probability {M σ : ℝ} (hσ : 0 < σ) (m : Mask)
    (x : IIDSample P (gaussianReal M (σ ^ 2).toNNReal)) :
    Tendsto (fun n ↦ P {ω | ∃ p ∈ rawTrials m M σ, ∀ q ∈ rawTrials m M σ,
      sampleLogLikelihood x nigLog n ω q ≤ sampleLogLikelihood x nigLog n ω p})
      atTop (𝓝 (1/2)) := by
  simp_rw [← raw_iff hσ m (gaussian_standardize hσ M) x]
  exact probability_limit m _ .finite

end Asymptotics.NIGNormalFit
