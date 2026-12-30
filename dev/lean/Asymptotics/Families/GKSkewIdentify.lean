module

public import Asymptotics.Families.GKSkewLevels
public import Asymptotics.Basic.UnimodalRatio
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separation from finite and infinite g-and-k skew

The two opposite unit quantiles determine skew after centering. At
infinite skew the limiting density jumps at the median. A continuous
finite-skew density cannot equal this limit almost everywhere.

## Deviations

The comparison uses almost-everywhere equality under the true law.
The assigned density value at the jump has no effect on this test.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


theorem Q_injective (hp : p ∈ D) (hq : q ∈ D) (he : Q a q = Q g p) :
    (q,a) = (p,g) := by
  have hm : q.1.1 = p.1.1 := by simpa [Q,forward,GK.shape] using congrFun he 0
  have h1 : HasDerivAt (Q a q) (jac (GK.shape a) q.1.2 q.2 0) 0 :=
    (GKConsistency.transport a hq.2).deriv (loc q) 0
  have h2 : HasDerivAt (Q g p) (jac (GK.shape g) p.1.2 p.2 0) 0 :=
    (GKConsistency.transport g hp.2).deriv (loc p) 0
  rw [he] at h1
  have hs : q.1.2 = p.1.2 := by
    simpa only [(GK.regular a).at_zero,(GK.regular g).at_zero] using h1.unique h2
  have h (z : ℝ) := congrFun he z
  simp only [Q,forward,hm,hs,add_right_inj,mul_assoc,mul_right_inj' hp.1.ne'] at h
  have hy (g : ℝ) : (GK.shape g).B 1 - (GK.shape g).B (-1) = 2 := by
    norm_num [GK.shape,exp_neg]
    field_simp
    ring
  have h' := h (-1)
  have hl (g : ℝ) : (GK.shape g).L (-1) = log 2 := by norm_num [GK.shape]
  have hu (g : ℝ) : (GK.shape g).L 1 = log 2 := by norm_num [GK.shape]
  have hh := h 1
  rw [hl,hl] at h'
  rw [hu,hu] at hh
  have hh' : exp (q.2 * log 2) = exp (p.2 * log 2) := by
    have hb := congrArg₂ (· - ·) hh h'
    rw [← mul_sub,← mul_sub,hy,hy] at hb
    linarith
  have hk : q.2 = p.2 :=
    mul_right_cancel₀ (log_pos (by norm_num : (1:ℝ) < 2)).ne' (exp_injective hh')
  rw [hh'] at hh
  have he' := mul_left_cancel₀ (exp_pos _).ne' hh
  refine Prod.ext (Prod.ext (Prod.ext hm hs) hk) (exp_injective ?_)
  simp only [GK.shape,one_mul,mul_one] at he'
  field_simp at he'
  linarith

theorem identify (hp : p ∈ D) (hq : q ∈ D)
    (he : ∀ᵐ x ∂μ g p, L a x q = L g x p) : (q,a) = (p,g) := by
  have h : ∀ᵐ z ∂gaussianReal 0 1, L a (Q g p z) q = L g (Q g p z) p :=
    ae_of_ae_map (Q_cont hp g).measurable.aemeasurable he
  have hv : (fun z ↦ L a (Q g p z) q) =ᵐ[volume] (fun z ↦ L g (Q g p z) p) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hd : dens a q = dens g p := by
    have hf := Measure.eq_of_ae_eq hv ((L_cont hq a).comp (Q_cont hp g))
      ((L_cont hp g).comp (Q_cont hp g))
    funext x
    obtain ⟨z,rfl⟩ := surj hp g x
    unfold dens
    rw [show L a (Q g p z) q = L g (Q g p z) p from congrFun hf z]
  apply Q_injective hp hq
  funext z
  obtain ⟨y,hy⟩ := surj hq a (Q g p z)
  have h' := cdf_eq hq a y
  rw [hd,hy,cdf_eq hp] at h'
  exact (Φ_strict.injective h' ▸ hy)

theorem jump (hp : p ∈ D) (hq : q ∈ D) (ha : a ≠ 0) :
    ¬ ∀ᵐ x ∂μ g p, endScore a x q = L g x p := by
  intro he
  obtain ⟨z,hz⟩ := surj hp g q.1.1
  have h : ∀ᵐ y ∂gaussianReal 0 1, endScore a (Q g p y) q = L g (Q g p y) p :=
    ae_of_ae_map (Q_cont hp g).measurable.aemeasurable he
  have hv : ∀ᵐ y ∂(volume : Measure ℝ), endScore a (Q g p y) q = L g (Q g p y) p :=
    ae_iff.mpr (gaussianReal_absolutelyContinuous' 0 one_ne_zero (ae_iff.mp h))
  let R := if 0 < a then (9/5 : ℝ) else 1/5
  let T := if 0 < a then (1/5 : ℝ) else 9/5
  have hR : 0 < R := by unfold R; split <;> norm_num
  have hT : 0 < T := by unfold T; split <;> norm_num
  let f (c y : ℝ) := L 0 (Q g p y) (resized q c)
  let v (y : ℝ) := L g (Q g p y) p
  have hc {c : ℝ} (hc : 0 < c) : Continuous (f c) :=
    (L_cont (p := resized q c) ⟨mul_pos hq.1 hc,hq.2⟩ 0).comp (Q_cont hp g)
  have hv' : Continuous v := (L_cont hp g).comp (Q_cont hp g)
  have h₁ : f R =ᵐ[volume.restrict (Ici z)] v := by
    apply (ae_restrict_iff' measurableSet_Ici).mpr
    filter_upwards [hv,volume.ae_ne z] with y hy hn hy'
    have hlt := hz.symm.trans_lt ((mono hp g) (lt_of_le_of_ne hy' hn.symm))
    simpa only [endScore,ite_eq_right hlt.ne',mul_pos_iff_of_pos_right (sub_pos.mpr hlt),
      f,R,v] using hy
  have h₂ : f T =ᵐ[volume.restrict (Iic z)] v := by
    apply (ae_restrict_iff' measurableSet_Iic).mpr
    filter_upwards [hv,volume.ae_ne z] with y hy hn hy'
    have hlt := ((mono hp g) (lt_of_le_of_ne hy' hn)).trans_eq hz
    simp only [endScore,ite_eq_right hlt.ne,mul_pos_iff,not_lt.mpr (sub_neg.mpr hlt).le,
      sub_neg.mpr hlt,and_false,false_or,and_true] at hy
    rcases lt_or_gt_of_ne ha with ha|ha
    · simpa only [f,T,v,ite_eq_right ha.not_gt,ite_eq_left ha] using hy
    · simpa only [f,T,v,ite_eq_right ha.not_gt,ite_eq_left ha] using hy
  have hr := Measure.eqOn_of_ae_eq h₁ (hc hR).continuousOn hv'.continuousOn
    (by rw [interior_Ici,closure_Ioi]) (mem_Ici.mpr le_rfl)
  have ht := Measure.eqOn_of_ae_eq h₂ (hc hT).continuousOn hv'.continuousOn
    (by rw [interior_Iic,closure_Iio]) (mem_Iic.mpr le_rfl)
  have hf {c : ℝ} (hc : 0 < c) : f c z = -log (q.1.2 * c) := by
    have hmem : resized q c ∈ D := ⟨mul_pos hq.1 hc,hq.2⟩
    unfold f
    rw [hz,L_inv hmem]
    exact UnivariateML.GKTail.median_score _ _ hmem.1 hmem.2 (eval_inv hmem 0 _)
  have heq := (hf hR).symm.trans (hr.trans (ht.symm.trans (hf hT)))
  have he' := mul_left_cancel₀ hq.1.ne'
    (log_injOn_pos (mul_pos hq.1 hR) (mul_pos hq.1 hT) (neg_injective heq))
  unfold R T at he'
  split at he' <;> norm_num at he'

end
end Asymptotics.GKSkew
end
