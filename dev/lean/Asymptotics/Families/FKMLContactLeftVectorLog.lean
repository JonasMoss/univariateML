module

public import Asymptotics.Families.FKMLContactLeftVectorInverse
public import Asymptotics.Families.FKMLContactVectorStep
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML log likelihood in the analytic probability ratio chart, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

theorem step_line (v : V) : HasDerivAt (fun y : ℝ ↦ step (y • v)) (axis v) 0 := by
  let e : ScoreSpace := !₂[1,0,0,0]
  let f : ScoreSpace := !₂[0,1,0,0]
  have he : (fun y : ℝ ↦ step (y • v)) =
      fun y : ℝ ↦ y • axis v + ((1+y*v 0)/(1+y*v 1)-1-y*(v 0-v 1)) • e +
        (log (1+y*v 0)-y*v 0) • f := by
    ext y i
    fin_cases i <;> simp [step,axis,e,f]
  rw [he]
  have h (c : ℝ) := (hasDerivAt_id' (0:ℝ)).mul_const c
  have h₁ := ((((h (v 0)).const_add 1).div ((h (v 1)).const_add 1)
    (by simp)).sub_const 1).sub (h (v 0-v 1))
  have h₂ := (((h (v 0)).const_add 1).log (by simp)).sub (h (v 0))
  simpa using (((hasDerivAt_id' (0:ℝ)).smul_const (axis v)).fun_add
    (h₁.smul_const e)).fun_add (h₂.smul_const f)

def liftProb (p : ℝ) (z : V) : Box := ((z,z 1*log p),p)

private theorem density_interior {q : Chart} {u : ℝ} (hs : 0 < q.1.2)
    (hu : u ∈ Ioo (0:ℝ) 1) : density (physical q u) q = FKMLGlobal.weight q u := by
  have hm : StrictMonoOn (physical q) (Ioo 0 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioo _ _)
    · exact fun p hp ↦ (physical_deriv q hp).continuousAt.continuousWithinAt
    intro p hp
    have h := interior_subset hp
    rw [(physical_deriv q h).deriv]
    have := h.1
    have := sub_pos.mpr h.2
    positivity
  have h : ∃ p ∈ Ioo (0 : ℝ) 1, physical q p = physical q u := ⟨u,hu,rfl⟩
  rw [density,dite_eq_left h,hm.injOn h.choose_spec.1 hu h.choose_spec.2]

private theorem ratio_physical {t p y : ℝ} {z : V} (hp : p ∈ Ioo (0:ℝ) 1)
    (ha : 0 < 1+z 1) (hy : 0 < 1+y) (hu : p*(1+y) < 1)
    (he : ratioEq t (liftProb p z) y = 0) :
    physical (shifted t z) (p*(1+y)) = physical (trueParam 1 t) p := by
  have hpow : (p*(1+y))^(1+z 1) = p*exp (z 1*log p)*(1+y)^(1+z 1) := by
    rw [Real.mul_rpow hp.1.le hy.le,rpow_add hp.1,rpow_one,rpow_def_of_pos hp.1 (z 1),mul_comm (log p)]
  have hv : physical (shifted t z) (p*(1+y)) =
      (1+z 0)*((p*(1+y))^(1+z 1)/(1+z 1) + tail (t+z 2) (1-p*(1+y))) := by
    simp only [physical,shifted,show tail (1+z 1) (p*(1+y)) =
      (1-(p*(1+y))^(1+z 1))/(1+z 1) by rw [tail,ite_eq_right ha.ne']]
    ring
  rw [hv,hpow,← factor_eq _ hu]
  simp only [physical,trueParam,show tail 1 p = 1-p by simp [tail],← factor_eq t hp.2]
  simp only [ratioEq,liftProb] at he
  linear_combination p*he

def ratioLog (t : ℝ) (G : Box → ℝ) (x : Box) :=
  -log (1+x.1.1 0)-log (exp x.1.2*(1+G x)^(x.1.1 1)+(1-x.2*(1+G x))^(t+x.1.1 2-1))

private theorem ratio_log_eq {t p : ℝ} {G : Box → ℝ} {z : V} (hp : p ∈ Ioo (0:ℝ) 1)
    (hs : 0 < 1+z 0) (ha : 0 < 1+z 1) (hy : 0 < 1+G (liftProb p z))
    (hu : p*(1+G (liftProb p z)) < 1)
    (he : ratioEq t (liftProb p z) (G (liftProb p z)) = 0) :
    logAt (trueParam 1 t) p (step z) = ratioLog t G (liftProb p z) := by
  let y := G (liftProb p z)
  have hv : p*(1+y) ∈ Ioo (0:ℝ) 1 := ⟨mul_pos hp.1 hy,hu⟩
  have hq : 0 < (shifted t z).1.2 := hs
  rw [logAt,move_step t hs,← ratio_physical hp ha hy hu he,density_interior hq hv]
  have hp₀ := hv.1
  have hp₁ := sub_pos.mpr hv.2
  simp only [FKMLGlobal.weight,shifted,add_sub_cancel_left,ratioLog,liftProb]
  rw [log_inv,log_mul hs.ne' (by positivity),Real.mul_rpow hp.1.le hy.le,
    rpow_def_of_pos hp.1 (z 1),mul_comm (log p)]
  simp only [y,liftProb]
  ring

theorem left_log (t : ℝ) :
    ∃ F : Box → ℝ, AnalyticAt ℝ F 0 ∧ ∃ r > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1, ∀ z : V,
      ‖liftProb p z‖ ≤ r → logAt (trueParam 1 t) p (step z) = F (liftProb p z) := by
  obtain ⟨G,hG,h₀,hE⟩ := ratio_inverse t
  have hσ : AnalyticAt ℝ (fun x : Box ↦ 1+x.1.1 0) 0 := analyticAt_const.add (box_coord 0)
  have ha : AnalyticAt ℝ (fun x : Box ↦ 1+x.1.1 1) 0 := analyticAt_const.add (box_coord 1)
  have hy : AnalyticAt ℝ (fun x : Box ↦ 1+G x) 0 := analyticAt_const.add hG
  have hu : AnalyticAt ℝ (fun x : Box ↦ x.2*(1+G x)) 0 := analyticAt_snd.mul hy
  have hw : AnalyticAt ℝ (fun x : Box ↦ x.1.2) 0 := analyticAt_snd.comp analyticAt_fst
  have hd : AnalyticAt ℝ (fun x : Box ↦ exp x.1.2*(1+G x)^(x.1.1 1)+
      (1-x.2*(1+G x))^(t+x.1.1 2-1)) 0 :=
    (hw.rexp'.mul (pow_analytic hy (box_coord 1) (by simp [h₀]))).add
      (pow_analytic (analyticAt_const.sub hu) ((analyticAt_const.add (box_coord 2)).sub
        analyticAt_const) (by simp))
  have hF : AnalyticAt ℝ (ratioLog t G) 0 :=
    ((analyticAt_log (by simp)).comp hσ).neg.sub ((analyticAt_log (by simp [h₀])).comp hd)
  obtain ⟨r,hr,h⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (hE.and ((hσ.continuousAt.eventually (lt_mem_nhds (show (0:ℝ) < _ by simp))).and
      ((ha.continuousAt.eventually (lt_mem_nhds (show (0:ℝ) < _ by simp))).and
       ((hy.continuousAt.eventually (lt_mem_nhds (show (0:ℝ) < _ by simp [h₀]))).and
        (hu.continuousAt.eventually (gt_mem_nhds (show _ < (1:ℝ) by simp)))))))
  refine ⟨ratioLog t G,hF,r,hr,?_⟩
  intro p hp z hz
  obtain ⟨he,hs,h₁,h₂,h₃⟩ := h (show liftProb p z ∈ Metric.closedBall 0 r by simpa using hz)
  exact ratio_log_eq hp hs h₁ h₂ h₃ he

end Asymptotics.FKMLContact.Vector
