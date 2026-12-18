module

public import Asymptotics.Families.TukeyFractionalChart
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyGainMeasurable
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeySubuniformEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From fractional likelihood tests to global maximizers

On the global selection event the estimator is a maximizer on the local
convex window. At each feasible limit test, a positive limiting ratio
forces eventual membership of that test in the sample window.

## Deviations

The deterministic transfer uses convergence at a countable collection
of tests. No assertion is made for a sequence of moving truths.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {r : ℝ}
  (hp : 0 < p 1) (h0 : 0 < p 2) (h1 : p 2 < 1) (s : IIDSample P (law p))
  (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))

def domain (e : Fin k ↪ Fin 3) (r : ℝ) (n : ℕ) (ω : Ω) : Set (plane e) :=
  {x | chart e (p 2) n x.val ∈ window e p r n (fun i ↦ s.obs i ω)}

def contrast (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) (x : plane e) :=
  let f := objective p n (fun i ↦ s.obs i ω)
  f (chart e (p 2) n x.val) - f (truth (p 2))

theorem concave {ω : Ω} (h : Selection e p r n (fun i ↦ s.obs i ω)) :
    ConcaveOn ℝ (domain s e r n ω) (contrast s e n ω) := by
  let f := objective p n (fun i ↦ s.obs i ω)
  let c := f (truth (p 2))
  let g := fun x : plane e ↦ chart e (p 2) n x.val
  have hm (x y : plane e) {a b : ℝ} (hab : a+b=1) :
      g (a • x + b • y) = a • g x + b • g y := mix e (p 2) n x.val y.val hab
  constructor
  · intro x hx y hy a b ha hb hab
    change g (a • x + b • y) ∈ window e p r n (fun i ↦ s.obs i ω)
    rw [hm x y hab]
    exact h.strict.1 hx hy ha hb hab
  intro x hx y hy a b ha hb hab
  have hh := h.strict.concaveOn.2 (show g x ∈ _ from hx) (show g y ∈ _ from hy) ha hb hab
  change a • (f (g x)-c) + b • (f (g y)-c) ≤ f (g (a • x + b • y))-c
  rw [hm x y hab,smul_eq_mul,smul_eq_mul]
  change a * f (g x) + b * f (g y) ≤ f (a • g x + b • g y) at hh
  linarith [congrArg (· * c) hab]

include hp h0 h1 in
theorem positive_test (he : 1 ∈ range e ∨ 2 ∈ range e)
    {ω : Ω} {x : plane e} (hn : 0 < n) (ha : 0 < slope (p 2) n x.val)
    (hb : chart e (p 2) n x.val ∈ Metric.ball (truth (p 2)) r)
    (h : 0 < test (normalized hp h0 h1 s) e n ω x) :
    x ∈ domain s e r n ω ∧
    log (test (normalized hp h0 h1 s) e n ω x) = contrast s e n ω x := by
  classical
  unfold test trial at h ⊢
  split at h
  case isFalse => exact (lt_irrefl _ h).elim
  case isTrue hgood =>
    rw [ite_eq_left hgood,log_exp]
    refine ⟨⟨⟨hb,?_⟩,chart_holds he x.property⟩,?_⟩
    · intro i hi
      exact chart_valid e ha hgood.1.1 (hgood.2 ⟨i,Finset.mem_range.mp hi⟩)
    unfold contrast objective
    simp only [term,param_truth,chart_param e (rate_pos h0 hn) ha]
    rw [← Finset.sum_sub_distrib]
    exact Fin.sum_univ_eq_sum_range (fun i : ℕ ↦
      log (density (normalize p (s.obs i ω)) (MovingShape.param (left (p 2) n x.val)
        (right (p 2) n x.val) (chart e (p 2) n x.val).1)) -
      log (density (normalize p (s.obs i ω)) (subuniformParam (p 2)))) n

structure Success (e : Fin k ↪ Fin 3) (r : ℝ) (n : ℕ) (ω : Ω) : Prop where
  pos : 0 < n
  select : Selection e p r n (fun i ↦ s.obs i ω)
  global : Global e p n (fun i ↦ s.obs i ω) (m.estimate n ω)
  support : ∀ i, normalize p (s.obs i ω) ∈ Ioo (0 : ℝ) 2

open Classical in
def localFit (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (ω : Ω) : plane e :=
  let q := encode p (slice e p (m.estimate n ω))
  if h : q ∈ holds e (p 2) then ⟨coords e (p 2) n q,coords_mem h⟩ else 0

include h0 in
theorem fit_eq {ω : Ω} (h : Success s m e r n ω) :
    chart e (p 2) n (localFit m p e n ω).val = encode p (slice e p (m.estimate n ω)) := by
  have hi := h.select.inside _ h.global
  simp only [localFit,dite_eq_left hi.2.1.2]
  exact chart_coords h.pos h0 hi.2.1.2

include hp h0 h1 in
theorem gain_eq {ω : Ω} (h : Success s m e r n ω) :
    Seam.reportedGain e s m n ω = contrast s e n ω (localFit m p e n ω) := by
  have hb : 0 < radius p := div_pos hp h0
  have ht : report p (truth (p 2)) = p := by
    rw [← encode_truth hp h0]
    exact report_encode hb hp h0
  obtain ⟨hr,hv,_⟩ := h.select.inside _ h.global
  unfold Seam.reportedGain
  rw [ite_eq_left (trialDomain_wide e h.global.1)]
  unfold Seam.logGain sampleLogLikelihood contrast objective
  simp only [fit_eq h0 s m h]
  rw [← Finset.sum_sub_distrib,← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i hi
  have H := Critical.term_report hb (hv.1.2 i hi)
  have H' := Critical.term_report hb (truth_valid h0 h1 (h.support i))
  rw [hr] at H
  rw [ht] at H'
  exact (congrArg₂ (· - ·) H H').trans (sub_sub_sub_cancel_right _ _ _)

include hp h0 h1 in
theorem fit_limit (he : 1 ∈ range e ∨ 2 ∈ range e) (hr : 0 < r)
    {t : ℕ → plane e} (ht : RandomDomain.Surrounds t) {w : Space}
    (hb : Peak (support e (p 2) w) (fun x ↦ value h0 w x.val)
      ⟨peak e h0 w, peak_mem e h0 w⟩)
    {N : ℕ → ℕ} {ω : ℕ → Ω} (hN : Tendsto N atTop atTop)
    (hg : ∀ j, Success s m e r (N j) (ω j))
    (hv : ∀ i, Tendsto (fun j ↦ test (normalized hp h0 h1 s) e (N j) (ω j) (t i))
      atTop (𝓝 (target h0 e w (t i)))) :
    Tendsto (fun j ↦ ((localFit m p e (N j) (ω j)).val,Seam.reportedGain e s m (N j) (ω j)))
      atTop (𝓝 (peak e h0 w,value h0 w (peak e h0 w))) := by
  let a j := localFit m p e (N j) (ω j)
  let D j := domain s e r (N j) (ω j)
  let f j := contrast s e (N j) (ω j)
  have ha (j : ℕ) : a j ∈ D j ∧ IsMaxOn (f j) (D j) (a j) := by
    have hi := (hg j).select.inside _ (hg j).global
    unfold D f a domain contrast
    simp only [mem_ofPred_eq,fit_eq h0 s m (hg j)]
    refine ⟨hi.2.1,?_⟩
    intro x hx
    change contrast s e (N j) (ω j) x ≤ contrast s e (N j) (ω j) (a j)
    unfold contrast a
    rw [fit_eq h0 s m (hg j)]
    exact sub_le_sub_right (show objective p (N j) (fun i ↦ s.obs i (ω j))
      (chart e (p 2) (N j) x.val) ≤ objective p (N j) (fun i ↦ s.obs i (ω j))
      (encode p (slice e p (m.estimate (N j) (ω j)))) from hi.2.2 hx) _
  have h := RandomDomain.maximize ht (D := D) (f := f)
    (fun j ↦ concave s (hg j).select) hb.isOpen hb.cont
    (a := a) (ha := ha) (hb := hb.mem) (hu := hb.strict)
  have hh := h (by
    intro i hi
    have htest := hv i
    rw [target_eq h0 hi] at htest
    have hpos := htest.eventually (lt_mem_nhds (exp_pos _))
    have hball := (chart_limit e h0 hN (tendsto_const_nhds (x := (t i).val))).eventually
      (Metric.ball_mem_nhds _ hr)
    have hs := (slope_limit h0 hN (tendsto_const_nhds (x := (t i).val))).eventually
      (lt_mem_nhds zero_lt_one)
    have H : ∀ᶠ j in atTop, t i ∈ D j ∧
        log (test (normalized hp h0 h1 s) e (N j) (ω j) (t i)) = f j (t i) := by
      filter_upwards [hpos,hball,hs] with j hj hj' hj'' using
        positive_test hp h0 h1 s he (hg j).pos hj'' hj' hj
    have hl := (continuousAt_log (exp_pos _).ne').tendsto.comp htest
    rw [log_exp] at hl
    exact ⟨H.mono (fun _ hj ↦ hj.1),hl.congr' (H.mono fun _ hj ↦ hj.2)⟩)
  refine ((continuous_subtype_val.continuousAt.tendsto.comp hh.fst_nhds).prodMk_nhds
    hh.snd_nhds).congr ?_
  intro j
  exact Prod.ext rfl (gain_eq hp h0 h1 s m (hg j)).symm

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
