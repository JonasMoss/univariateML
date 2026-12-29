module

public import Asymptotics.Families.FKMLContactGapFastScore
public import Asymptotics.Families.FKMLContactGapFastTriple
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reconstructing FKML coefficients at a fast opposite endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact.Fast

def target (t : ℝ) (x : ℝ × ℝ × ℝ) :=
  (x.1,x.2.1,x.2.2 / info t / (t*(1+t)),x.2.2 / info t / (t*(1+t)),x.2.2 / info t)

def mirror (y : ℝ × ℝ × ℝ × ℝ × ℝ) := (y.1,y.2.1,-y.2.2.1,y.2.2.2)

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
theorem shift_meas (hm : ∀ n, AEMeasurable (Q n) P) (t : ℝ) (n : ℕ) :
    AEMeasurable (tripleShift s t Q n) P := by
  have h₁ := hm n
  have h₂ := aemeasurable_sampleMin (leftGaps s 1 t) n
  unfold tripleShift
  fun_prop

private theorem scale_identity {a b m σ r n : ℝ} (ht : 0 < t) (hb : 0 < b) (ha : 0 < a)
    (hn : 0 < n) :
    (r/a*(a*(t*m+t*σ*(1+1/b)-(1+t)))-t*(r/n)*(n*m)+σ/b*(r*(b-t)))/(1+t) =
      r*(σ-1) := by
  field_simp
  ring

private theorem transfer_shape {a : ℕ → ℝ} {Z : Ω' → ℝ × ℝ × ℝ}
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hl : TendstoInDistribution (fun n w ↦ (spacing s t n w,a n * tripleShift s t Q n w,
      normalizedScore s (S t) n w)) atTop Z (fun _ ↦ P) ν)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      normalizedScore s (S t) n w / info t) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,a n * tripleShift s t Q n w,
      √(n:ℝ)*((Q n w).2.2-t))) atTop (fun z ↦ ((Z z).1,(Z z).2.1,(Z z).2.2 / info t))
        (fun _ ↦ P) ν := by
  have hc := hl.continuous_comp (show Continuous
    (fun x : ℝ × ℝ × ℝ ↦ (x.1,x.2.1,x.2.2 / info t)) by fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ (hl.forall_aemeasurable n).fst.prodMk
    ((hl.forall_aemeasurable n).snd.fst.prodMk (aemeasurable_const.mul
      ((hm n).snd.snd.sub aemeasurable_const)))) ?_
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  simpa only [Function.comp_apply,Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,
    max_eq_right (norm_nonneg _)] using he ε hε

theorem triple_transfer {a : ℕ → ℝ} {Z : Ω' → ℝ × ℝ × ℝ}
    (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q)
    (ha : ∀ᶠ n in atTop, 0 < a n)
    (hr : Tendsto (fun n : ℕ ↦ √(n:ℝ)/a n) atTop (𝓝 0))
    (hl : TendstoInDistribution (fun n w ↦ (spacing s t n w,a n * tripleShift s t Q n w,
      normalizedScore s (S t) n w)) atTop Z (fun _ ↦ P) ν)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      normalizedScore s (S t) n w / info t) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      a n * tripleShift s t Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-t))) atTop (fun z ↦ target t (Z z)) (fun _ ↦ P) ν := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hf := fit_tendsto s ⟨ht'.1,ht'.2.le⟩ h
  have hn : Tendsto (fun n : ℕ ↦ √(n:ℝ)/(n:ℝ)) atTop (𝓝 0) := by
    apply (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    change (√(n:ℝ))⁻¹ = _
    have hn' : (0:ℝ) < n := by exact_mod_cast hn
    field_simp
    rw [sq_sqrt hn'.le]
  let U := fun (n : ℕ) w ↦ (√(n:ℝ)/a n,√(n:ℝ)/(n:ℝ),(Q n w).1.2/(Q n w).2.2)
  have hu (n) : AEMeasurable (U n) P :=
    aemeasurable_const.prodMk (aemeasurable_const.prodMk ((hm n).fst.snd.div (hm n).snd.snd))
  have hc : TendstoInMeasure P U atTop (fun _ ↦ (0,0,1/t)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hu n).aestronglyMeasurable)
    filter_upwards [hf] with w hw
    exact hr.prodMk_nhds (hn.prodMk_nhds (hw.fst_nhds.snd_nhds.div hw.snd_nhds.snd_nhds ht0.ne'))
  let F := fun x : (ℝ × ℝ × ℝ) × ℝ × ℝ × ℝ ↦
    let d := (x.2.1*x.1.2.1-t*x.2.2.1*x.1.1+x.2.2.2*x.1.2.2)/(1+t)
    (x.1.1,x.1.2.1,d+x.2.2.1*x.1.1,d,x.1.2.2)
  have hj := (transfer_shape s hm hl he).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous F by unfold F; fun_prop) hc hu
  have hx (n : ℕ) : AEMeasurable (fun w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      a n * tripleShift s t Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-t))) P := by
    have hq := hm n
    have hd := shift_meas s hm t n
    fun_prop
  refine (limit_of_sub_tendstoInMeasure hj hx ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ ?_)
  rotate_left
  · simp [F,target,div_eq_mul_inv]
    ring
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hx n).sub (hj.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [pin_ae ht' s (f:=locScaleOpposite) rfl rfl h,hf] with w hp hw
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := hw.snd_nhds.snd_nhds
  apply tendsto_const_nhds.congr'
  filter_upwards [hp,hb.eventually_const_lt ht0,ha,eventually_gt_atTop 0] with n hm' hb' ha' hn'
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn'
  symm
  apply sub_eq_zero.mpr
  simp only [F,U,spacing,tripleShift,← hm',scale_identity ht0 hb' ha' hn0,
    Prod.mk.injEq,true_and,and_true]
  field_simp
  ring

end Asymptotics.FKMLContact.Fast
