module

public import Asymptotics.Families.FKMLContactGapRows
public import Asymptotics.Families.FKMLTransitionWindow
import all Asymptotics.Families.FKMLTransitionWindow
import all Asymptotics.Families.FKMLCriticalJoint
import all Asymptotics.Edge.General
import Asymptotics.Families.FKMLRegularWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Contact gap and opposite critical pole

Issue #142. The pole score is bounded on shrinking contact windows.
For a further regular score use a marginal CLT and an absolute mixed
first moment with the critical pole.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Edge.Joint
open Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {Q : Measure E} [IsProbabilityMeasure Q]
  {g : ℝ → E}

private def summand (g : ℝ → E) (n : ℕ) (p : ℝ) :=
  ((criticalRate n)⁻¹ * basePole c 1 (1-p), (√(n:ℝ))⁻¹ • g p)

omit [FiniteDimensional ℝ E] in
private theorem summand_measurable (hg : Measurable g) (n : ℕ) : Measurable (summand g n) :=
  (measurable_const.mul ((basePole_measurable c 1).comp (measurable_const.sub measurable_id))).prodMk
    (hg.const_smul _)

private theorem critical_oscillation (hg : Measurable g) (h2 : MemLp g 2 unitLaw)
    (t : ℝ) (M : StrongDual ℝ (ℝ × E)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in window c t n,
      ‖phase (M (summand g n x)) - ∫ y, phase (M (summand g n y)) ∂unitLaw‖ ∂unitLaw)
      atTop (𝓝 0) := by
  let L : StrongDual ℝ E := M.comp (ContinuousLinearMap.inr ℝ ℝ E)
  let f (n : ℕ) (x : ℝ) := L ((√(n:ℝ))⁻¹ • g x)
  have hf (n) : Measurable (f n) :=
    L.continuous.measurable.comp (hg.const_smul ((√(n:ℝ))⁻¹))
  have h (n : ℕ) (x : ℝ) :
      ‖phase (M (summand g n x)) - phase (f n x)‖ ≤
      ‖M‖ * (|(criticalRate n)⁻¹| * |basePole c 1 (1-x)|) := by
    let y := ((criticalRate n)⁻¹ * basePole c 1 (1-x),(0 : E))
    have he : M (summand g n x) = M y + f n x := by
      change _ = M y + M (0, (√(n:ℝ))⁻¹ • g x)
      rw [← map_add]; simp [summand,y]
    rw [he,phase_add,← sub_one_mul,norm_mul,norm_phase,mul_one]
    apply (phase_bound _).trans
    have hy := M.le_opNorm y
    rw [Prod.norm_def,show ‖y.2‖ = 0 from norm_zero,max_eq_left (norm_nonneg _)] at hy
    simpa [y] using hy
  let C := 2+|∫ x, x⁻¹ ∂gapLaw c 1|
  have hu (a : ℝ) : Tendsto (fun n ↦ ‖M‖ * (|(criticalRate n)⁻¹| * a)) atTop (𝓝 0) := by
    simpa using (criticalRate_atTop.inv_tendsto_atTop.abs.mul_const a).const_mul ‖M‖
  refine FKMLTransition.oscillation (measurable_window c t) (window_mass FKMLDouble.half_domain t) (fun n ↦ M.continuous.measurable.comp (summand_measurable hg n))
    hf (hu C) ?_ (fun x ↦ squeeze_zero_norm (fun n ↦ h n x) (hu _)) ?_
  · have hs := (tendsto_const_nhds (x:=t)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))
    filter_upwards [hs.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/2))] with n hn x hx hp
    apply (h n x).trans
    apply mul_le_mul_of_nonneg_left _ (norm_nonneg _)
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    have hd : 1/2 ≤ gap c 1 (1-x) := by
      have hi : gap 1 c (inside x) ≤ t / (n:ℝ) := hx
      rw [inside,ite_eq_left hp] at hi
      have hx' := (power_le_gap one_pos FKMLDouble.half_domain ⟨hp.1.le,hp.2⟩).trans hi
      rw [rpow_one] at hx'
      have hq : 1/2 ≤ 1-x := by linarith
      exact hq.trans ((self_le_rpow_of_le_one (by linarith) (by linarith [hp.1]) half_mem.2.le).trans
        (power_le_gap half_mem.1 (by constructor <;> norm_num) ⟨by linarith,by linarith [hp.1]⟩))
    rw [basePole,poleTerm,add_zero,show 1/c-1 = 1 by norm_num,one_mul]
    apply (abs_sub _ _).trans
    rw [abs_of_pos (inv_pos.mpr (by linarith : 0 < gap c 1 (1-x)))]
    exact add_le_add_left ((inv_anti₀ (by norm_num) hd).trans (by norm_num)) _
  obtain ⟨u,hu⟩ := (InnerProductSpace.toDual ℝ E).surjective L
  have he (n : ℕ) (x : ℝ) : phase (f n x) = Threshold.scoreChar u g n x := by
    unfold f
    rw [← hu,InnerProductSpace.toDual_apply_apply,real_inner_comm]
    unfold phase Threshold.scoreChar
    rw [real_inner_smul_left,mul_comm]
  simp_rw [he]
  exact scoreChar_oscillation hg h2 (window_mass FKMLDouble.half_domain t) u

theorem critical_joint (hg : Measurable g) (h2 : MemLp g 2 unitLaw)
    (hc : TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P) Q)
    (hx : Integrable (fun p ↦ |basePole c 1 (1-p)| * ‖g p‖) unitLaw) :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      reference (rightGaps s 1 c) n w,normalizedScore s g n w)) atTop id
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod Q)) := by
  let u := fun n ↦ (criticalRate n)⁻¹
  let f := fun p ↦ basePole c 1 (1-p)
  have he (n : ℕ) : rowSum s f u n =ᵐ[P] reference (rightGaps s 1 c) n := by
    filter_upwards [FKMLRegular.sample_interior s] with w hw
    simp only [rowSum,reference,Edge.score,rightGaps,u,f,basePole,poleTerm,inside,hw,ite_true,
      add_zero,mul_inv,show 1/c-1 = 1 by norm_num,one_mul,← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  have ha : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hF := (reference_limit (rightGaps s 1 c) ha).congr
    (fun n ↦ (he n).symm) (ae_of_all _ fun _ ↦ rfl)
  have hf : Measurable f := (basePole_measurable c 1).comp (measurable_const.sub measurable_id)
  have hi := FKMLDouble.reflected (basePole_integrable half_mem ha)
  have hj := rowSum_score s hf hg hi (h2.integrable one_le_two) (fun v ↦ by
    apply (hx.mul_const ‖v‖).mono' (by fun_prop)
    filter_upwards with p
    rw [Real.norm_eq_abs,abs_mul,abs_abs,abs_abs,mul_assoc]
    exact mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) (abs_nonneg _))
    u FKMLCritical.cross_scale hF hc
  have hu (n : ℕ) (w : Ω) :
      rows s (summand g) n w = (rowSum s f u n w,normalizedScore s g n w) := by
    apply Prod.ext <;> simp only [rows,summand,Prod.fst_sum,Prod.snd_sum,normalizedScore,
      Finset.smul_sum,← Finset.mul_sum,rowSum,u,f]
  have h := gap_joint s (summand_measurable hg)
    (hj.congr (Y:=rows s (summand g)) (fun n ↦ ae_of_all _ fun w ↦ (hu n w).symm)
      (ae_of_all _ fun _ ↦ rfl)) (critical_oscillation hg h2) FKMLDouble.half_domain
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [he n] with w hw
  rw [hu,hw]

theorem null_score :
    TendstoInDistribution (normalizedScore s (fun _ ↦ (0:ℝ))) atTop id
      (fun _ ↦ P) (Measure.dirac (0:ℝ)) := by
  have he : normalizedScore s (fun _ ↦ (0:ℝ)) = fun _ _ ↦ 0 := by
    funext n w
    simp [normalizedScore]
  rw [he]
  refine ⟨fun _ ↦ aemeasurable_const,aemeasurable_id,?_⟩
  apply tendsto_const_nhds.congr
  intro n
  apply Subtype.ext
  simp

theorem critical_limit :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,reference (rightGaps s 1 c) n w))
      atTop id (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  have h := critical_joint s measurable_const (memLp_const _) (null_score s) (by simp)
  have hl := h.continuous_comp (continuous_id.prodMap continuous_fst)
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  refine Tendsto.mono_right hl.tendsto (le_of_eq ?_)
  congr 1
  apply Subtype.ext
  change Measure.map (Prod.map id Prod.fst ∘ id) _ = Measure.map id _
  rw [Function.comp_id,← Measure.map_prod_map _ _ measurable_id measurable_fst]
  simp [Measure.map_fst_prod]

end Asymptotics.FKMLContact
