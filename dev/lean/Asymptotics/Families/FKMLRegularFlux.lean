module

public import Asymptotics.Families.FKMLRegularExpansion
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Analysis.InnerProductSpace.Calculus
import Mathlib.Analysis.Calculus.FDeriv.Symmetric
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A probability derivative for the second Bartlett identity

## Deviations
Issue #114. The mixed derivative identity is local in probability. The
two endpoint limits are needed separately before integration.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLRegular

def direction (w : Input) (f : Input → ℝ) (z : Input) := fderiv ℝ f z w

variable {q : Chart} {p : ℝ} {z : Input} {f : Input → ℝ}

theorem analytic_direction (hf : AnalyticAt ℝ f z) (w : Input) :
    AnalyticAt ℝ (direction w f) z :=
  ((ContinuousLinearMap.apply ℝ ℝ w).analyticAt _).comp (x := z) hf.fderiv

private theorem commute (hf : AnalyticAt ℝ f z) (w u : Input) :
    direction w (direction u f) z = direction u (direction w f) z := by
  have hd (v : Input) : fderiv ℝ (direction v f) z =
      (ContinuousLinearMap.apply ℝ ℝ v).comp (fderiv ℝ (fderiv ℝ f) z) :=
    ((ContinuousLinearMap.apply ℝ ℝ v).hasFDerivAt.comp z
      hf.fderiv.differentiableAt.hasFDerivAt).fderiv
  change fderiv ℝ (direction u f) z w = fderiv ℝ (direction w f) z u
  rw [hd, hd]
  exact hf.contDiffAt.isSymmSndFDerivAt_of_omega w u

private theorem commute_twice (hf : AnalyticAt ℝ f z) (w u : Input) :
    direction w (direction u (direction u f)) z = direction u (direction u (direction w f)) z := by
  rw [commute (analytic_direction hf u)]
  have he : direction w (direction u f) =ᶠ[𝓝 z] direction u (direction w f) := by
    filter_upwards [(isOpen_analyticAt ℝ f).mem_nhds hf] with t ht
    exact commute ht w u
  exact congrArg (fun L : Input →L[ℝ] ℝ ↦ L u) (he.fderiv (𝕜 := ℝ)).eq_of_nhds

open Classical in
def transport (q : Chart) (z : Input) : ℝ :=
  if h : ∃ u ∈ Ioo (0 : ℝ) 1, physical (move q z.1) u = physical q z.2 then h.choose else 0

theorem transport_eq (hs : 0 < q.1.2) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (move q z.1) u = physical q z.2) : transport q z = u := by
  have hm : StrictMonoOn (physical (move q z.1)) (Ioo (0 : ℝ) 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioo 0 1)
    · exact fun t ht ↦ (physical_deriv _ ht).continuousAt.continuousWithinAt
    intro t ht
    have h := interior_subset ht
    rw [(physical_deriv _ h).deriv]
    exact mul_pos (mul_pos hs (exp_pos _))
      (add_pos (rpow_pos_of_pos h.1 _) (rpow_pos_of_pos (sub_pos.mpr h.2) _))
  have hx : ∃ v ∈ Ioo (0 : ℝ) 1, physical (move q z.1) v = physical q z.2 := ⟨u, hu, he⟩
  rw [transport, dite_eq_left hx]
  exact hm.injOn hx.choose_spec.1 hu (hx.choose_spec.2.trans he.symm)

theorem transport_local (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (transport q) (0, p) ∧ transport q (0, p) = p ∧
    ∀ᶠ z in 𝓝 ((0 : ScoreSpace), p), transport q z ∈ Ioo (0 : ℝ) 1 ∧
      physical (move q z.1) (transport q z) = physical q z.2 := by
  obtain ⟨G, ha, hz, he⟩ := joint_inverse hs hp
  have h : transport q =ᶠ[𝓝 ((0 : ScoreSpace), p)] G :=
    he.mono fun _ ht ↦ transport_eq hs ht.1 ht.2
  refine ⟨ha.congr h.symm, h.eq_of_nhds.trans hz, ?_⟩
  filter_upwards [he, h] with t ht ht'
  rwa [ht']

theorem prob_deriv (hf : AnalyticAt ℝ f z) :
    HasDerivAt (fun t ↦ f (z.1, t)) (direction (0, 1) f z) z.2 := by
  have h : HasDerivAt (fun t ↦ (z.1, t)) (0, (1 : ℝ)) z.2 :=
    (hasDerivAt_const _ _).prodMk (hasDerivAt_id' _)
  exact hf.differentiableAt.hasFDerivAt.comp_hasDerivAt z.2 h

theorem line_deriv (hf : AnalyticAt ℝ f (0, p)) (v : ScoreSpace) :
    HasDerivAt (fun t : ℝ ↦ f (t • v, p)) (direction (v, 0) f (0, p)) 0 := by
  have h : HasDerivAt (fun t : ℝ ↦ (t • v, p)) (v, 0) 0 :=
    (((hasDerivAt_id' (0 : ℝ)).smul_const v).congr_deriv (by simp)).prodMk
      (hasDerivAt_const _ _)
  exact hf.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 h (by simp)

private theorem transport_ratio (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ z in 𝓝 ((0 : ScoreSpace), p), direction (0, 1) (transport q) z =
      exp (jointLog q z - logAt q z.2 0) := by
  obtain ⟨ha, _, he⟩ := transport_local hs hp
  filter_upwards [eventually_eventually_nhds.mpr he,
    (isOpen_analyticAt ℝ (transport q)).mem_nhds ha,
    (continuousAt_snd (p := ((0 : ScoreSpace), p))).eventually (isOpen_Ioo.mem_nhds hp)]
    with z hz hA hP
  obtain ⟨hu, heq⟩ := hz.self_of_nhds
  have hσ : 0 < (move q z.1).1.2 := mul_pos hs (exp_pos _)
  have hc : ContinuousAt (fun t : ℝ ↦ (z.1, t)) z.2 := continuousAt_const.prodMk continuousAt_id
  have h := (physical_deriv (move q z.1) hu).comp z.2 (prob_deriv hA)
  have h' := h.congr_of_eventuallyEq (f₁ := physical q)
    ((hc.eventually hz).mono fun _ ht ↦ ht.2.symm)
  have hd := h'.unique (physical_deriv q hP)
  have h₁ := mul_pos hσ (slopeQ_pos (move q z.1).2.1 (move q z.1).2.2 hu)
  have h₂ := mul_pos hs (slopeQ_pos q.2.1 q.2.2 hP)
  unfold slopeQ at h₁ h₂
  rw [jointLog, logAt, logAt, move_zero, density_formula hs hP, ← heq,
    density_formula hσ hu, exp_sub, FKMLGlobal.weight, FKMLGlobal.weight, exp_log (inv_pos.mpr h₁),
    exp_log (inv_pos.mpr h₂), inv_div_inv, eq_div_iff h₁.ne', mul_comm]
  exact hd

private theorem ratio_direction (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (v : ScoreSpace) :
    ∀ᶠ t : ℝ in 𝓝 0, direction (v, 0) (direction (0, 1) (transport q)) (t • v, p) =
      exp (logAt q p (t • v) - logAt q p 0) * ⟪jointGradient q (t • v, p), v⟫ := by
  have hc : Tendsto (fun t : ℝ ↦ (t • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun t : ℝ ↦ (t • v, p)) by fun_prop).tendsto 0
  filter_upwards [hc.eventually (eventually_eventually_nhds.mpr (transport_ratio hs hp)),
    hc.eventually ((isOpen_analyticAt ℝ (jointLog q)).mem_nhds (jointLog_analytic hs hp)),
    hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds (transport_local hs hp).1)]
    with t ht hL hT
  have hd : HasDerivAt (fun r : ℝ ↦ r • v) v t :=
    ((hasDerivAt_id' t).smul_const v).congr_deriv (by simp)
  have hline := hd.prodMk (hasDerivAt_const t p)
  have h₁ := (analytic_direction hT (0, 1)).differentiableAt.hasFDerivAt.comp_hasDerivAt t hline
  have h₂ := (((partial_log hL).comp_hasDerivAt t hd).sub_const (logAt q p 0)).exp
  exact h₁.unique (h₂.congr_of_eventuallyEq (hline.continuousAt.eventually ht))

def flux (q : Chart) (v : ScoreSpace) (p : ℝ) :=
  direction (v, 0) (direction (v, 0) (transport q)) (0, p)

theorem flux_deriv (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    HasDerivAt (flux q v)
      (⟪jointHessian q (0, p) v, v⟫ + ⟪scoreVector q.2.1 q.2.2 p, v⟫ ^ 2) p := by
  have ha := (transport_local hs hp).1
  have h := prob_deriv (analytic_direction (analytic_direction ha (v, 0)) (v, 0))
  rw [commute_twice ha] at h
  have h₁ := line_deriv (analytic_direction (analytic_direction ha (0, 1)) (v, 0)) v
  have hline : HasDerivAt (fun t : ℝ ↦ t • v) v 0 :=
    ((hasDerivAt_id' (0 : ℝ)).smul_const v).congr_deriv (by simp)
  have hg := (partial_gradient (jointLog_analytic hs hp)).comp_hasDerivAt_of_eq
    0 hline (by simp)
  have h₂ := ((logAt_deriv hs hp v).sub_const (logAt q p 0)).exp.mul
    (HasDerivAt.inner ℝ hg (hasDerivAt_const (0 : ℝ) v))
  have he := h₁.unique (h₂.congr_of_eventuallyEq (ratio_direction hs hp v))
  rw [he] at h
  unfold flux
  simpa [Function.comp_def, gradient_zero hs hp, sq, add_comm] using h

end Asymptotics.FKMLRegular
