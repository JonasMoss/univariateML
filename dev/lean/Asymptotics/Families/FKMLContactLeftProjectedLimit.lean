module

public import Asymptotics.Families.FKMLContactLeftProjection
public import Asymptotics.Families.FKMLContactFreeTight
public import Asymptotics.Families.FKMLContactGapRows
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML projected profile limit with a moving feasibility boundary

Issue #142. At either profile rate the fixed contact edge vanishes in
probability, leaving a projection onto a half-line with endpoint zero.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def clipPair (L : Bool) (z : ℝ × ℝ) := (z.1,if L then max 0 z.2 else min 0 z.2)

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
    (s : IIDSample P unitLaw) {t : ℝ} {Y Z : ℕ → Ω → ℝ} {F : Ω' → ℝ × ℝ}

omit [IsProbabilityMeasure P] in
private theorem edge_small (ht : t ∈ Ico (1/2:ℝ) 1)
    (hb : BoundedInProbability P (spacing s t)) :
    TendstoInMeasure P (fun n w ↦ profileRate t n * fixedEdge s t n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  suffices ∀ᶠ i in highProbability P, ‖profileRate t i.1 * fixedEdge s t i.1 i.2‖ < ε by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded hb
  intro R hR
  have h := (profileRate_sublinear ht).abs.mul_const (R+1)
  rw [abs_zero,zero_mul] at h
  filter_upwards [highProbability_atTop P (h.eventually_lt_const he),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn hB
  have hn' : 0 < (i.1:ℝ) := Nat.cast_pos.mpr hn
  have h₁ : margin i.1 ≤ (i.1:ℝ)⁻¹ := by
    rw [margin,← rpow_neg_one]
    exact rpow_le_rpow_of_exponent_le (by exact_mod_cast hn) (by norm_num)
  have h₂ : ‖(i.1:ℝ)*margin i.1‖ ≤ 1 := by
    rw [norm_of_nonneg (mul_nonneg hn'.le (margin_mem hn).1.le)]
    exact (mul_le_mul_of_nonneg_left h₁ hn'.le).trans_eq (mul_inv_cancel₀ hn'.ne')
  rw [show profileRate t i.1 * fixedEdge s t i.1 i.2 =
    (profileRate t i.1 / (i.1:ℝ)) * (spacing s t i.1 i.2 - (i.1:ℝ)*margin i.1) by
      rw [fixedEdge,spacing,← mul_sub,← mul_assoc,div_mul_cancel₀ _ hn'.ne'],norm_mul]
  exact (mul_le_mul_of_nonneg_left ((norm_sub_le _ _).trans (add_le_add hB h₂))
    (norm_nonneg _)).trans_lt hi

theorem projected_limit (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1)
    (hZ : TendstoInDistribution (fun n w ↦ (spacing s t n w,Z n w)) atTop F (fun _ ↦ P) ν)
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hclose : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      |Y i.1 i.2 - projectShift L t (fixedEdge s t i.1 i.2) (profileRate t i.1) (Z i.1 i.2)| < ε) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,Y n w)) atTop
      (clipPair L ∘ F) (fun _ ↦ P) ν := by
  have hs := edge_small s ht (boundedInProbability_of_limit (hZ.continuous_comp continuous_fst))
  let G := fun x : (ℝ × ℝ) × ℝ ↦
    (x.1.1,if L then max (t*x.2) x.1.2 else min (-x.2) x.1.2)
  have hc := hZ.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous G by unfold G; cases L <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop)
    hs (fun n ↦ aemeasurable_const.mul ((aemeasurable_sampleMin _ n).sub aemeasurable_const))
  have hx (n : ℕ) : AEMeasurable (fun w ↦ (spacing s t n w,Y n w)) P :=
    (hZ.forall_aemeasurable n).fst.prodMk (hm n)
  refine (limit_of_sub_tendstoInMeasure hc hx ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun w ↦ by simp [G,clipPair])
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  have hh := hclose ε he
  simp only [G,sub_zero,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_self,norm_zero,max_eq_right (abs_nonneg (_:ℝ)),norm_eq_abs]
  simpa only [projectShift,mul_neg,mul_left_comm (profileRate t _) t,not_lt] using
    highProbability_iff.mp hh

end Asymptotics.FKMLContact
