module

public import Asymptotics.Families.FKMLContactLeftVectorLog
public import Asymptotics.Families.FKMLContactVectorCorrection
public import Asymptotics.Families.FKMLRegularTail
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform quadratic remainder at a varying FKML contact, issue #142

The enlarged chart uses a shape increment multiplied by the log
probability. Its squared norm contributes the logarithmic envelope.
-/

public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

variable {t p : ℝ} {F : Box → ℝ}

private theorem lift_norm (p : ℝ) (z : V) :
    ‖liftProb p z-liftProb p 0‖ ≤ ‖z‖*(1+|log p|) := by
  simp only [liftProb,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,PiLp.zero_apply,
    zero_mul,sub_zero,sub_self,norm_zero,norm_mul,Real.norm_eq_abs,max_le_iff]
  have h := mul_nonneg (norm_nonneg z) (abs_nonneg (log p))
  exact ⟨⟨by linarith,(mul_le_mul_of_nonneg_right (PiLp.norm_apply_le z 1)
    (abs_nonneg (log p))).trans (by linarith [norm_nonneg z])⟩,by positivity⟩

private theorem first (hp : p ∈ Ioo (0:ℝ) 1) (hF : AnalyticAt ℝ F (liftProb p 0))
    (hi : ∀ᶠ z in 𝓝 (0:V), F (liftProb p z) = logAt (trueParam 1 t) p (step z)) (v : V) :
    fderiv ℝ F (liftProb p 0) (liftProb p v-liftProb p 0) = ⟪scores t p,v⟫ := by
  have hline : HasDerivAt (fun y : ℝ ↦ y • v) v 0 := by
    simpa using (hasDerivAt_id' (0:ℝ)).smul_const v
  have hpath : HasDerivAt (fun y : ℝ ↦ liftProb p (y • v)) (liftProb p v-liftProb p 0) 0 := by
    simpa [liftProb] using (hline.prodMk (((hasDerivAt_id' (0:ℝ)).mul_const (v 1)).mul_const
      (log p))).prodMk (hasDerivAt_const (0:ℝ) p)
  have h := hF.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hpath (by simp)
  have hl : Tendsto (fun y : ℝ ↦ y • v) (𝓝 0) (𝓝 0) := by
    simpa using hline.continuousAt.tendsto
  have hd := (logAt_analytic (q:=trueParam 1 t) one_pos hp).differentiableAt.hasFDerivAt
    |>.comp_hasDerivAt_of_eq 0 (step_line v) (by ext i; fin_cases i <;> simp [step])
  rw [logAt_fderiv (q:=trueParam 1 t) one_pos hp] at hd
  apply (h.unique (hd.congr_of_eventuallyEq (hl.eventually hi))).trans
  simp [trueParam,vector_inner,fullScore,projection,axis,scores_inner,anchoredScore,contactScore]
  ring

theorem left_linear (t : ℝ) :
    ∃ C > (0:ℝ), ∃ d > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) d, ∀ z : V, ‖z‖*(1+|log p|) ≤ d →
      |logAt (trueParam 1 t) p (step z) - logAt (trueParam 1 t) p 0 - ⟪scores t p,z⟫| ≤
        ‖z‖^2*(C*(1+|log p|)^2) := by
  obtain ⟨F,hF,r,hr,hlog⟩ := left_log t
  obtain ⟨K,U,hU,hK⟩ := (hF.fderiv.contDiffAt (n:=1)).exists_lipschitzOnWith
  obtain ⟨b,hb,hb'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (inter_mem ((isOpen_analyticAt ℝ F).mem_nhds hF) hU)
  refine ⟨(K:ℝ)+1,by positivity,min (min b r/3) 1,by positivity,?_⟩
  intro p hp z hz
  have hp' : p ∈ Ioo (0:ℝ) 1 := ⟨hp.1,hp.2.trans_le (min_le_right _ _)⟩
  have hp₀ : ‖liftProb p 0‖ = p := by simp [liftProb,Prod.norm_def,abs_of_pos hp.1,hp.1.le]
  let L := ‖z‖*(1+|log p|)
  let S := Metric.closedBall (liftProb p 0) L
  have hL : 0 ≤ L := by unfold L; positivity
  have h₀ : liftProb p 0 ∈ S := Metric.mem_closedBall_self hL
  have h₁ : liftProb p z ∈ S := by
    unfold S; rw [Metric.mem_closedBall,dist_eq_norm]
    exact lift_norm p z
  have hp₂ := hp.2.trans_le (min_le_left _ _)
  have hs (x : Box) (hx : x ∈ S) : ‖x‖ ≤ min b r := by
    apply (norm_le_norm_sub_add x (liftProb p 0)).trans
    rw [hp₀,← dist_eq_norm]
    have hdist : dist x (liftProb p 0) ≤ L := hx
    have hL' : L ≤ min b r/3 := hz.trans (min_le_left _ _)
    linarith
  have hh (x : Box) (hx : x ∈ S) := hb' (show x ∈ Metric.closedBall 0 b by
    simpa using (hs x hx).trans (min_le_left _ _))
  have hf (x : Box) (hx : x ∈ S) :
      ‖fderiv ℝ F x - fderiv ℝ F (liftProb p 0)‖ ≤ ((K:ℝ)+1)*L := by
    apply (hK.norm_sub_le (hh x hx).2 (hh _ h₀).2).trans
    exact mul_le_mul (by linarith) (by rw [← dist_eq_norm]; exact hx) (norm_nonneg _) (by positivity)
  have hc : Convex ℝ S := convex_closedBall _ _
  have htay := hc.norm_image_sub_le_of_norm_fderiv_le'
    (fun x hx ↦ (hh x hx).1.differentiableAt) hf h₀ h₁
  have hi : ∀ᶠ y in 𝓝 (0:V), F (liftProb p y) = logAt (trueParam 1 t) p (step y) := by
    have hcont : Continuous (fun y ↦ ‖liftProb p y‖) := by unfold liftProb; fun_prop
    have hr' : ‖liftProb p 0‖ < r := by rw [hp₀]; linarith [min_le_right b r]
    filter_upwards [hcont.continuousAt.eventually (gt_mem_nhds hr')] with y hy
    exact (hlog p hp' y hy.le).symm
  rw [first hp' (hh _ h₀).1 hi,norm_eq_abs] at htay
  have he := hi.self_of_nhds
  rw [show step 0 = 0 by ext i; fin_cases i <;> simp [step]] at he
  rw [hlog p hp' z ((hs _ h₁).trans (min_le_right _ _)),← he]
  apply htay.trans
  apply (mul_le_mul_of_nonneg_left (lift_norm p z) (by positivity : 0 ≤ ((K:ℝ)+1)*L)).trans_eq
  unfold L
  ring

private theorem correction_local (t : ℝ) :
    ∃ C > (0:ℝ), ∃ r > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) r,
      |scaleScore 1 t p|+4*|locationScore 1 t p| ≤ C := by
  have hl : ContinuousAt (fun p ↦ locationScore 1 t p) 0 := by
    simp only [locationScore,contribution,sub_self,zero_mul,zero_div,sub_zero,sub_sub_cancel,rpow_zero]
    fun_prop (disch := norm_num)
  have hq : ContinuousAt (fun p ↦ quantile 1 t p) 0 := by
    have hy : ContinuousAt (fun p : ℝ ↦ tail t (1-p)) 0 := by
      by_cases ht : t = 0
      · simp only [tail,ht,↓reduceIte]
        fun_prop (disch := norm_num)
      simp only [tail,ite_eq_right ht]
      fun_prop (disch := norm_num)
    simp only [quantile,show tail 1 = fun p ↦ 1-p by ext p; simp [tail]]
    exact hy.sub (continuousAt_const.sub continuousAt_id)
  have hs : ContinuousAt (scaleScore 1 t) 0 := (hq.mul hl).sub continuousAt_const
  let C := |scaleScore 1 t 0|+4*|locationScore 1 t 0|+1
  have h : ∀ᶠ p in 𝓝[>] (0:ℝ), |scaleScore 1 t p|+4*|locationScore 1 t p| < C :=
    mem_nhdsWithin_of_mem_nhds ((hs.abs.add (continuousAt_const.mul hl.abs)).eventually
      (gt_mem_nhds (show |scaleScore 1 t 0|+4*|locationScore 1 t 0| < C by unfold C; linarith)))
  obtain ⟨r,hr,hr'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp h
  exact ⟨C,by unfold C; positivity,r,hr,fun _ hp ↦ (hr' hp).le⟩

theorem left_bound (t : ℝ) :
    ∃ C > (0:ℝ), ∃ d > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) d, ∀ z : V, ‖z‖*(1+|log p|) ≤ d →
      |FKMLRegular.residual (trueParam 1 t) (step z) p| ≤ ‖z‖^2*(C*(1+|log p|)^2) := by
  obtain ⟨C,hC,d,hd,h⟩ := left_linear t
  obtain ⟨B,hB,r,hr,hb⟩ := correction_local t
  refine ⟨C+B,by positivity,min d (min r (1/4)),by positivity,?_⟩
  intro p hp z hz
  obtain ⟨h₁,h₂,h₃⟩ := show p < d ∧ p < r ∧ p < 1/4 by simpa only [lt_min_iff] using hp.2
  have h₀ := h p ⟨hp.1,h₁⟩ z (le_min_iff.mp hz).1
  have hv : ‖z‖ ≤ 1/4 :=
    (le_mul_of_one_le_right (norm_nonneg z) (le_add_of_nonneg_right (abs_nonneg (log p)))).trans
      (le_min_iff.mp (le_min_iff.mp hz).2).2
  have he := mul_le_mul_of_nonneg_left (hb p ⟨hp.1,h₂⟩) (sq_nonneg ‖z‖)
  have hs := mul_le_mul_of_nonneg_right (logCorrection_bound hv).2 (abs_nonneg (scaleScore 1 t p))
  have hl := mul_le_mul_of_nonneg_right (loc_bound hv).2 (abs_nonneg (locationScore 1 t p))
  have hw := mul_le_mul_of_nonneg_left
    (one_le_pow₀ (le_add_of_nonneg_right (abs_nonneg (log p))) (n:=2)) (show 0 ≤ ‖z‖^2*B by positivity)
  rw [FKMLRegular.residual,show (trueParam 1 t).2.1 = 1 from rfl,
    show (trueParam 1 t).2.2 = t from rfl,step_inner,← sub_sub,← sub_sub]
  apply (abs_sub _ _).trans
  apply (add_le_add (abs_sub _ _) le_rfl).trans
  rw [abs_mul,abs_mul]
  linarith only [h₀,hs,hl,he,hw]

end Asymptotics.FKMLContact.Vector
