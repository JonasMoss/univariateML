module

public import Asymptotics.Families.FKMLContactScaleTail
public import Asymptotics.Families.FKMLContactShapeNoise
public import Asymptotics.Families.FKMLContactRegularScore
import all Asymptotics.Families.FKMLContactShapeNoise
import all Asymptotics.Families.FKMLContactScaleTail
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLMixedScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint scale and opposite shape directions at an FKML contact

Issue #142. Any fixed combination of the scale score and a multiple of
the opposite shape score has mean minus one half. A one-sided bound
suffices for uniform negativity near the truth.
-/

@[expose] public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {t u : ℝ} (ht : t ∈ Ico (-1:ℝ) 1)

include ht in
theorem opposite_centered : Integrable (rightScore 1 t) unitLaw ∧
    (∫ p, rightScore 1 t p ∂unitLaw) = 0 := by
  rcases lt_or_ge t (1/2) with hl|hl
  · exact ⟨(rightScore_memLp_closed le_rfl hl).integrable (by norm_num),rightScore_contact_mean hl⟩
  have hf : t ∈ Ico (1/2:ℝ) 1 := ⟨hl,ht.2⟩
  have ht0 : 0 < t := by linarith
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨ht0,ht.2⟩
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  have hi : Integrable (noise t) unitLaw :=
    (noise_lp hf (q:=1) (by constructor <;> norm_num) (by linarith [ht.2])).integrable (by simp)
  have hb := basePole_integrable ht' hr
  have he : leftScore t 1 = fun p ↦ (-t)⁻¹*(noise t p + basePole t 1 p) := by
    funext p
    simp only [noise,FKMLMixed.remainder,FKMLMixed.shift_eq]
    change _ = (-t)⁻¹*(-locationScore t 1 p/t - basePole t 1 p -
      t*(leftScore t 1 p-locationScore t 1 p / t^2) + _)
    field_simp
    ring
  have hj : Integrable (leftScore t 1) unitLaw := by
    rw [he]
    exact (hi.add hb).const_mul _
  refine ⟨(reflection.integrable_comp hj.aestronglyMeasurable).mpr hj,?_⟩
  refine ((HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
    (measurable_leftScore t 1).aestronglyMeasurable).trans ?_
  rw [he,integral_const_mul,integral_add hi hb,noise_mean hf hi,basePole_mean_zero ht' hr]
  simp

private theorem velocity_joint (t : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ velocity z.1 z.2) (t,u) := by
  let f := fun z : ℝ × ℝ ↦ -tail z.1 z.2
  have ha : AnalyticAt ℝ f (t,u) := (tail_analytic analyticAt_fst analyticAt_snd hu.1).neg
  have hc := ha.fderiv.continuousAt.clm_apply (continuousAt_const (y:=((1,0):ℝ × ℝ)))
  refine hc.congr ?_
  filter_upwards [ha.eventually_analyticAt,continuousAt_snd.tendsto.eventually
    (Ioo_mem_nhds hu.1 hu.2)] with z hz hp
  have hd := hz.differentiableAt.hasFDerivAt.comp_hasDerivAt z.1
    ((hasDerivAt_id' z.1).prodMk (hasDerivAt_const z.1 z.2))
  exact hd.unique (shape_deriv ⟨hp.1,hp.2.le⟩ z.1)

def directionScore (c b p : ℝ) := scaleScore 1 b p + c * rightScore 1 b p

theorem direction_cont (c t : ℝ) (hu : u ∈ Ioo (0:ℝ) 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ directionScore c z.1 z.2) (t,u) := by
  have h := sub_pos.mpr hu.2
  have ha := hu.1
  have hp : 1-u ∈ Ioo (0:ℝ) 1 := ⟨h,sub_lt_self _ ha⟩
  have hv : ContinuousAt (fun z : ℝ × ℝ ↦ velocity z.1 (1-z.2)) (t,u) :=
    (velocity_joint t hp).comp (x:=(t,u)) (f:=fun z : ℝ × ℝ ↦ (z.1,1-z.2)) (by fun_prop)
  have ht' : ContinuousAt (fun z : ℝ × ℝ ↦ tail z.1 (1-z.2)) (t,u) :=
    (tail_continuousAt (a:=t) (.inl h)).comp (x:=(t,u)) (f:=fun z : ℝ × ℝ ↦ (z.1,1-z.2)) (by fun_prop)
  have hq : ContinuousAt (fun z : ℝ × ℝ ↦ quantile 1 z.1 z.2) (t,u) :=
    ht'.sub ((tail_deriv 1 ha).continuousAt.comp (x:=(t,u)) (f:=Prod.snd) continuousAt_snd)
  unfold directionScore scaleScore rightScore leftScore locationScore contribution displacement
  simp only [sub_self,Real.rpow_zero,zero_mul,zero_div,sub_zero,zero_sub,sub_sub_cancel]
  have hw (a : ℝ) : ContinuousAt (fun z : ℝ × ℝ ↦ (1-z.2) ^ (z.1-a)) (t,u) :=
    (continuousAt_const.sub continuousAt_snd).rpow (continuousAt_fst.sub continuousAt_const) (.inl h.ne')
  fun_prop (disch := first | left; positivity | positivity)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

include ht in
theorem direction_negative (c M : ℝ) :
    ∃ d > (0:ℝ), ∀ᶠ i in highProbability P, ∀ b : ℝ, ∀ v : ℕ → ℝ,
      (∀ j < i.1, directionScore c b (v j) ≤ M ∧
        (s.obs j i.2 ∈ core d →
          |directionScore c b (v j)-directionScore c t (s.obs j i.2)| < 1/8)) →
      ∑ j ∈ Finset.range i.1, directionScore c b (v j) < 0 := by
  have hs := scale_integrable ht
  obtain ⟨hr,hr'⟩ := opposite_centered ht
  have hi : Integrable (directionScore c t) unitLaw := hs.add (hr.const_mul c)
  have hm : (∫ p, directionScore c t p ∂unitLaw) = -(1/2) := by
    unfold directionScore
    rw [integral_add hs (hr.const_mul c),scale_mean ht,integral_const_mul,hr',mul_zero,add_zero]
  let B := fun u ↦ |M| + |directionScore c t u|
  have hB : Integrable B unitLaw := (integrable_const _).add hi.abs
  obtain ⟨d,hd,_,htail⟩ := outside_small hB (by norm_num : (0:ℝ)<1/8)
  refine ⟨d,hd,?_⟩
  let f := fun u ↦ directionScore c t u + outside d B u + 1/8
  have ho : Integrable (outside d B) unitLaw := hB.indicator measurableSet_Icc.compl
  have hf : Integrable f unitLaw := (hi.add ho).add (integrable_const _)
  have hn : (∫ u, f u ∂unitLaw) < -(1/8) := by
    unfold f
    have ha : Integrable (fun u ↦ directionScore c t u + outside d B u) unitLaw := hi.add ho
    rw [integral_add ha (integrable_const _),integral_add hi ho,hm]
    simp only [integral_const,probReal_univ,one_smul]
    linarith
  filter_upwards [negative_sum s hf hn] with i h b v hv
  refine lt_of_le_of_lt (Finset.sum_le_sum ?_) h
  intro j hj
  obtain ⟨ha,he⟩ := hv j (Finset.mem_range.mp hj)
  by_cases hx : s.obs j i.2 ∈ core d
  · simp only [f,outside,indicator_of_notMem (notMem_compl_iff.mpr hx),add_zero]
    linarith [(abs_lt.mp (he hx)).2]
  simp only [f,outside,indicator_of_mem (mem_compl hx),B]
  linarith [le_abs_self M,neg_le_abs (directionScore c t (s.obs j i.2))]

end Asymptotics.FKMLContact
