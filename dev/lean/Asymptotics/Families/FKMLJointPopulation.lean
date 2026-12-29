module

public import Asymptotics.Families.FKMLJointFlux
public import Asymptotics.Families.FKMLJointInformation
public import Asymptotics.Families.FKMLJointBounds
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.Calculus.Deriv.Mul
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Population shape Hessian at fixed FKML endpoints

Direct variation of the quantile score integrates to zero. The term
coming from motion of the probability integrates to minus the score
covariance by integration by parts on the open unit interval.

## Deviations
The derivative bounds are uniform on the open square (1/3, 1)².
The mean identity here is stated for directions in the closed unit ball.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

structure Bounds : Prop where
  direct : ∀ {a b p : ℝ}, a ∈ ShapeRange → b ∈ ShapeRange → p ∈ Ioo (0 : ℝ) 1 →
    ∀ {v : Pair}, ‖v‖ ≤ 1 → ‖D a b p (v,0)‖ ≤ 2000 * L p ^ 2
  quantile : ∀ {a b p : ℝ}, a ∈ ShapeRange → b ∈ ShapeRange → p ∈ Ioo (0 : ℝ) 1 →
    ‖D a b p (0,1)‖ * p * (1 - p) ≤ 1000 * L p

variable {a b p : ℝ} {v : Pair}

theorem Bounds.H_le (h : Bounds) (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hv : ‖v‖ ≤ 1) :
    ‖H a b p v‖ ≤ 50000 * L p ^ 2 := by
  rw [D_split]
  apply (norm_add_le _ _).trans
  rw [norm_smul,Real.norm_eq_abs]
  have hm := mul_le_mul_of_nonneg_right (velocity_bound ha hb hp hv) (norm_nonneg (D a b p (0,1)))
  have hq := mul_le_mul_of_nonneg_right (h.quantile ha hb hp) (L_pos p).le
  linarith only [hm,hq,h.direct ha hb hp hv]

theorem Bounds.integrable_H (h : Bounds) (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hv : ‖v‖ ≤ 1) :
    Integrable (fun p ↦ H a b p v) unitLaw := by
  have hc : ContinuousOn (fun p ↦ H a b p v) (Ioo (0:ℝ) 1) := by
    intro p hp
    exact ((cont_H ha hb hp v).comp (f := fun p ↦ ((a,b),p)) (by fun_prop)).continuousWithinAt
  apply (L_integrable.const_mul 50000).mono' (hc.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp using h.H_le ha hb hp hv

theorem Bounds.direct_mean (h : Bounds) (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hv : ‖v‖ ≤ 1) :
    Integrable (fun p ↦ D a b p (v,0)) unitLaw ∧ (∫ p, D a b p (v,0) ∂unitLaw) = 0 := by
  let F (x : ℝ) := score (a + x*v.1) (b + x*v.2)
  let G (x p : ℝ) := D (a + x*v.1) (b + x*v.2) p (v,0)
  let S : Set ℝ := {x | a + x*v.1 ∈ ShapeRange ∧ b + x*v.2 ∈ ShapeRange}
  have hs : S ∈ 𝓝 0 := by
    have ho : IsOpen S := (isOpen_Ioo.preimage (show Continuous (fun x ↦ a+x*v.1) by
      fun_prop)).inter (isOpen_Ioo.preimage (by fun_prop : Continuous (fun x ↦ b+x*v.2)))
    exact ho.mem_nhds (by simpa [S] using And.intro ha hb)
  have hc : ContinuousOn (fun p ↦ D a b p (v,0)) (Ioo (0:ℝ) 1) := by
    intro p hp
    have hd := ((raw_smooth ha hb hp).continuousAt_fderiv one_ne_zero).clm_apply
      (continuousAt_const (y := (v,(0:ℝ))))
    exact (hd.comp (f := fun p ↦ ((a,b),p)) (by fun_prop)).continuousWithinAt
  have hd := hasDerivAt_integral_of_dominated_loc_of_deriv_le (F := F) (F' := G)
    hs (Eventually.of_forall fun _ ↦ (measurable_score _ _).aestronglyMeasurable)
    (by simpa [F] using (score_memLp_wide ha hb).integrable (by norm_num))
    (by simp only [G,zero_mul,add_zero]; exact hc.aestronglyMeasurable measurableSet_Ioo)
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp x hx
      exact h.direct hx.1 hx.2 hp hv)
    (L_integrable.const_mul 2000)
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp x hx
      have hh := direct_deriv hx.1 hx.2 hp v
      rw [← sub_self x] at hh
      convert hh.comp_sub_const x x using 1
      · funext y
        simp only [F]
        congr 1 <;> ring
      · simp [G])
  have he : (fun x ↦ ∫ p, F x p ∂unitLaw) =ᶠ[𝓝 0] fun _ ↦ (0 : Pair) := by
    filter_upwards [hs] with x hx using score_mean_wide hx.1 hx.2
  have h0 := hd.2.unique ((hasDerivAt_const (0:ℝ) (0:Pair)).congr_of_eventuallyEq he)
  simpa [G] using And.intro hd.1 h0

theorem bounds : Bounds := ⟨fun ha hb hp _ hv ↦ direct_bound ha hb hp hv,
  fun ha hb hp ↦ quantile_bound ha hb hp⟩

theorem outer_integrable (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (v : Pair) :
    Integrable (fun p ↦ project v (score a b p) • score a b p) unitLaw := by
  rw [← memLp_one_iff_integrable]
  have hs := score_memLp_wide ha hb
  exact ((hs.fst.const_mul v.1).add (hs.snd.const_mul v.2)).smul hs

theorem population (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hv : ‖v‖ ≤ 1) :
    (∫ p, H a b p v ∂unitLaw) = -(∫ p, project v (score a b p) • score a b p ∂unitLaw) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  let f (p : ℝ) := project v (displacement a b p) • score a b p
  let g (p : ℝ) := H a b p v - D a b p (v,0) + project v (score a b p) • score a b p
  have hd (p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) : HasDerivAt f (g p) p := by
    have hu := displacement_deriv ha0 hb0 hp
    have hh : HasDerivAt (fun x ↦ project v (displacement a b x))
        (project v (score a b p)) p :=
      (((ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt p hu).const_mul v.1).add
        (((ContinuousLinearMap.snd ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt p hu).const_mul v.2)
    unfold g
    rw [D_split,add_sub_cancel_left]
    exact hh.smul (prob_score_deriv ha hb hp)
  obtain ⟨hi,hz⟩ := bounds.direct_mean ha hb hv
  have hh := bounds.integrable_H ha hb hv
  have ho := outer_integrable ha hb v
  have hg : IntervalIntegrable g volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (hh.sub hi).add ho
  obtain ⟨hl,hr⟩ := boundary_score ha hb hv
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hd hg hl hr
  rw [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at h
  change (∫ p, g p ∂unitLaw) = 0 at h
  unfold g at h
  have hsub : Integrable (fun p ↦ H a b p v - D a b p (v,0)) unitLaw := hh.sub hi
  rw [integral_add hsub ho,integral_sub hh hi,hz,sub_zero] at h
  exact eq_neg_of_add_eq_zero_left h

theorem mean_info_wide (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (v : Pair) (hv : ‖v‖ ≤ 1) :
    vec (∫ p, H a b p v ∂unitLaw) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (info a b) (vec v) := by
  have hs := score_memLp_wide ha hb
  have hi := hs.integrable (by norm_num)
  have hm (i : Fin 2) : MemLp (fun p ↦ central a b p i) 2 unitLaw := by
    fin_cases i
    · exact (ContinuousLinearMap.fst ℝ ℝ ℝ).comp_memLp' hs
    · exact (ContinuousLinearMap.snd ℝ ℝ ℝ).comp_memLp' hs
  have hz (i : Fin 2) : (∫ p, central a b p i ∂unitLaw) = 0 := by
    fin_cases i
    · exact (fst_integral hi).symm.trans (congrArg Prod.fst (score_mean_wide ha hb))
    · exact (snd_integral hi).symm.trans (congrArg Prod.snd (score_mean_wide ha hb))
  have he (i j : Fin 2) :
      info a b i j = ∫ p, central a b p i * central a b p j ∂unitLaw := by
    unfold info scoreCovariance
    rw [covariance_eq_sub (hm i) (hm j),hz i,zero_mul,sub_zero]
    rfl
  rw [population ha hb hv]
  ext i
  have ho := outer_integrable ha hb v
  have hc : vec (∫ p, project v (score a b p) • score a b p ∂unitLaw) i =
      ∫ p, project v (score a b p) * central a b p i ∂unitLaw := by
    fin_cases i
    · exact fst_integral ho
    · exact snd_integral ho
  have hneg (x : Pair) : vec (-x) i = -vec x i := by fin_cases i <;> rfl
  rw [hneg,hc]
  change -_ = -((info a b).mulVec (vec v) i)
  congr 1
  have hi2 (j : Fin 2) : Integrable (fun p ↦ central a b p i * central a b p j * vec v j)
      unitLaw := ((hm i).integrable_mul (hm j)).mul_const _
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_two,he,he,← integral_mul_const,← integral_mul_const,
    ← integral_add (hi2 0) (hi2 1)]
  refine integral_congr_ae (ae_of_all _ fun p ↦ ?_)
  change (v.1 * (score a b p).1 + v.2 * (score a b p).2) * central a b p i =
    central a b p i * (score a b p).1 * v.1 + central a b p i * (score a b p).2 * v.2
  ring

theorem mean_info (ha : a ∈ Frac) (hb : b ∈ Frac) (v : Pair) (hv : ‖v‖ ≤ 1) :
    vec (∫ p, H a b p v ∂unitLaw) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (info a b) (vec v) :=
  mean_info_wide (inShapeRange ha) (inShapeRange hb) v hv

end Asymptotics.FKMLJoint
