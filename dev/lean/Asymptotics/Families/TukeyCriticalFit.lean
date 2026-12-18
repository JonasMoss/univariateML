module

public import Asymptotics.Families.TukeyCriticalWindow
import all Asymptotics.Families.TukeyCriticalChart
public import Asymptotics.Families.TukeyGainMeasurable
import all Asymptotics.Families.TukeyGainMeasurable
import all Asymptotics.Families.TukeyValueExpansion
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyCriticalWindow
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeySubuniformEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical Tukey maximizers on successful samples

Concavity of the chart objective pulls back to the local coordinates
on the exact sample domain. The limiting Gaussian optimum eventually
fits inside this domain. Sphere comparison also controls maximizers
that were initially known only to lie in a fixed neighborhood.

## Deviations

This is a deterministic sequence argument. It includes the actual
reported log likelihood gain on samples with global attainment.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Critical

variable {k n : ℕ} {e : Fin k ↪ Fin 3} {q z : E}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {r : ℝ} (hp : 0 < p 1) (hs : p 2 = 1 / 2) (s : IIDSample P (law p))

def standard (hp : 0 < p 1) (hs : p 2 = 1 / 2) (s : IIDSample P (law p)) :
    IIDSample P (law (subuniformParam (1 / 2))) where
  obs i ω := normalize p (s.obs i ω)
  independent :=
    (Threshold.mapSample s (normalize p) (by unfold normalize; fun_prop)).independent
  law i := by
    rw [← hs,← normalize_law hp (by linarith only [hs]) (by linarith only [hs])]
    exact (Threshold.mapSample s (normalize p) (by unfold normalize; fun_prop)).law i

def domain (e : Fin k ↪ Fin 3) (r : ℝ) (n : ℕ) (ω : Ω) :=
  space e ∩ trial e n ⁻¹' window e p r n (fun i ↦ s.obs i ω)

theorem concave {ω : Ω} (h : Selection e p r n (fun i ↦ s.obs i ω)) :
    ConcaveOn ℝ (domain s e r n ω)
      (fun z ↦ contrast (standard hp hs s) n ω (trial e n z)) := by
  constructor
  · intro x hx y hy a b ha hb hab
    refine ⟨convex e hx.1 hy.1 ha hb hab,?_⟩
    rw [mem_preimage,mix e n x y hab]
    exact h.strict.1 hx.2 hy.2 ha hb hab
  · intro x hx y hy a b ha hb hab
    have hm := h.strict.concaveOn.2 (show trial e n x ∈ _ from hx.2)
      (show trial e n y ∈ _ from hy.2) ha hb hab
    let c := ∑ i ∈ Finset.range n, log (density (normalize p (s.obs i ω)) (subuniformParam (1/2)))
    let f := objective p n (fun i ↦ s.obs i ω)
    change a • (f (trial e n x)-c) + b • (f (trial e n y)-c) ≤
      f (trial e n (a • x + b • y))-c
    rw [mix e n x y hab,smul_eq_mul,smul_eq_mul]
    simp only [smul_eq_mul] at hm
    change a * f (trial e n x) + b * f (trial e n y) ≤ _ at hm
    linarith [congrArg (· * c) hab]

private theorem term_report {x : ℝ} (hb : 0 < radius p) (hq : q ∈ valid (normalize p x)) :
    log (density x (report p q)) = term (normalize p x) q - log (radius p) := by
  have h := log_report hb hq
  unfold logE at h
  split at h
  · exact (EReal.coe_ne_bot _ h.symm).elim
  · exact EReal.coe_injective h

variable (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))

def fitted {p : V} (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) := slice e p (m.estimate n ω)

theorem gain_eq {ω : Ω} (hx : ∀ i, normalize p (s.obs i ω) ∈ Ioo (0 : ℝ) 2)
    (hg : Global e p n (fun i ↦ s.obs i ω) (m.estimate n ω))
    (he : report p q = fitted (p := p) m e n ω)
    (hv : ∀ i ∈ Finset.range n, q ∈ valid (normalize p (s.obs i ω))) :
    Seam.reportedGain e s m n ω = contrast (standard hp hs s) n ω q := by
  have hb : 0 < radius p := div_pos hp (by linarith)
  have ht : report p (truth (p 2)) = p := by
    rw [← encode_truth hp (by linarith)]
    exact report_encode hb hp (by linarith)
  unfold Seam.reportedGain
  rw [ite_eq_left (trialDomain_wide e hg.1)]
  unfold Seam.logGain sampleLogLikelihood contrast
  rw [← Finset.sum_sub_distrib,← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i hi
  have h := term_report hb (hv i hi)
  have h' := term_report hb (truth_valid (s := p 2) (by linarith) (by linarith) (hx i))
  rw [he] at h
  rw [ht,term,param_truth,hs] at h'
  exact (congrArg₂ (· - ·) h h').trans (sub_sub_sub_cancel_right _ _ _)

structure Success (e : Fin k ↪ Fin 3) (r : ℝ) (l n : ℕ) (ω : Ω) : Prop where
  lan : Good (standard hp hs s) l n ω
  select : Selection e p r n (fun i ↦ s.obs i ω)
  global : Global e p n (fun i ↦ s.obs i ω) (m.estimate n ω)
  support : ∀ i, normalize p (s.obs i ω) ∈ Ioo (0 : ℝ) 2

def localFit (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) :=
  coords e n (encode p (fitted (p := p) m e n ω))

theorem fit_limit (he : 2 ∈ range e) (hr : 0 < r) {K N : ℕ → ℕ} {ω : ℕ → Ω} {g : E}
    (hK : Tendsto K atTop atTop) (hN : Tendsto N atTop atTop)
    (hg : ∀ j, Success hp hs s m e r (K j) (N j) (ω j))
    (hsco : Tendsto (fun j ↦ score (standard hp hs s) (N j) (ω j)) atTop (𝓝 g)) :
    Tendsto (fun j ↦ localFit m p e (N j) (ω j)) atTop (𝓝 (peak e g)) ∧
    Tendsto (fun j ↦ Seam.reportedGain e s m (N j) (ω j)) atTop (𝓝 (quad g (peak e g))) ∧
    (∀ᶠ j in atTop, report p (trial e (N j) (localFit m p e (N j) (ω j))) =
      fitted (p := p) m e (N j) (ω j)) := by
  let Y := standard hp hs s
  let a j := localFit m p e (N j) (ω j)
  let q j := encode p (fitted (p := p) m e (N j) (ω j))
  let D j := domain s e r (N j) (ω j)
  let f j x := contrast Y (N j) (ω j) (trial e (N j) x)
  have hi j := (hg j).select.inside _ (hg j).global
  have hh (j : ℕ) : q j ∈ holds e (1/2) := by
    rw [← hs]
    exact (hi j).2.1.2
  have hq : ∀ᶠ j in atTop, trial e (N j) (a j) = q j := by
    filter_upwards [hN.eventually (eventually_gt_atTop 0),
      (criticalRate_atTop.comp hN).eventually (eventually_gt_atTop 0)] with j hn hR
    exact trial_coords hn hR (hh j)
  have hb := peak_mem e g
  have hb' : ∀ᶠ j in atTop, peak e g ∈ D j := by
    have hv := (expansion Y hK hN (fun j ↦ (hg j).lan) hsco tendsto_const_nhds hb).1
    have ht := trial_limit e hN (tendsto_const_nhds (x := peak e g))
    filter_upwards [hv,ht.eventually (Metric.ball_mem_nhds _ hr)] with j hj htj
    refine ⟨hb,⟨?_,hj⟩,?_⟩
    · rw [hs]; exact htj
    · rw [hs]; exact trial_holds he hb
  have hc : ∀ᶠ j in atTop, ConcaveOn ℝ (D j) (f j) ∧ D j ⊆ space e ∧
      a j ∈ D j ∧ IsMaxOn (f j) (D j) (a j) ∧ peak e g ∈ D j := by
    filter_upwards [hq,hb'] with j hj hbj
    refine ⟨concave hp hs s (hg j).select,inter_subset_left,⟨coords_mem (hh j),?_⟩,?_,hbj⟩
    · rw [mem_preimage,hj]
      exact (hi j).2.1
    · intro x hx
      unfold f
      rw [hj]
      exact sub_le_sub_right (show objective p (N j) (fun i ↦ s.obs i (ω j))
        (trial e (N j) x) ≤ objective p (N j) (fun i ↦ s.obs i (ω j)) (q j) from
          (hi j).2.2 hx.2) _
  have ht : ∀ (v : ℕ → ℕ) (x : ℕ → E) (y : E), Tendsto v atTop atTop →
      Tendsto x atTop (𝓝 y) → (∀ᶠ j in atTop, x j ∈ space e) →
      Tendsto (fun j ↦ f (v j) (x j)) atTop (𝓝 (quad g y)) := by
    intro v x y hv hx hy
    exact (expansion Y (ω := ω ∘ v) (hK.comp hv) (hN.comp hv)
      (fun j ↦ (hg (v j)).lan) (hsco.comp hv) hx ((closed e).mem_of_tendsto hx hy)).2
  obtain ⟨ha,hf⟩ := MovingPeak.maximize (closed e) hb (peak_strict e g) hc ht
  refine ⟨ha,hf.congr' ?_,?_⟩
  · filter_upwards [hq] with j hj
    change contrast Y (N j) (ω j) (trial e (N j) (a j)) = _
    rw [hj]
    exact (gain_eq hp hs s m (hg j).support (hg j).global (hi j).1 (hi j).2.1.1.2).symm
  · filter_upwards [hq] with j hj
    exact (congrArg (report p) hj).trans (hi j).1

end Asymptotics.TukeyLambdaRegular.Joint.Critical
