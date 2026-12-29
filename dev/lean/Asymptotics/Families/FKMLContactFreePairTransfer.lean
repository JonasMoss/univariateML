module

public import Asymptotics.Families.FKMLContactProfilePath
public import Asymptotics.Families.FKMLContactFreeTight
public import Asymptotics.Families.FKMLContactGapRows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transfer from the opposite shift to fitted contact pairs, issue #142

The physical edge is negligible at the opposite endpoint rate, while its
own limit at rate n is that of the minimum spacing.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*}

def pairStat (L : Bool) (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  let r := profileRate t n
  ((n:ℝ)*edge q,r*(if L then q.1.1-1 else q.1.2-1),r*(q.2.1-1))

def pairReport (L : Bool) (t : ℝ) (z : ℝ × ℝ) :=
  if L then (z.1,z.2/t,-(z.2/t)) else (z.1,z.2,z.2)

private theorem pair_error {L : Bool} {q : Chart} {t r n m ε R : ℝ}
    (ht : 0 < t) (hq : q ∈ holds t (pairMask L)) (ha : 0 < q.2.1)
    (hn : 0 < n) (hr : 0 < r) (he : 0 < ε)
    (hm : n*(m-edge q) ∈ Ico 0 ε) (hR : |n*m| ≤ R ∧ |r*shift t q| ≤ R)
    (hs : r/n*(R+ε) < ε/2) (hs' : |q.2.1-1| * (R/t) < ε/2) :
    ‖(n*edge q,r*(if L then q.1.1-1 else q.1.2-1),r*(q.2.1-1)) -
      pairReport L t (n*m,r*shift t q)‖ < ε := by
  have h₁ : |n*edge q-n*m| < ε := by
    rw [abs_sub_comm,← mul_sub,abs_of_nonneg hm.1]
    exact hm.2
  have hb : |r*q.2.1*edge q| < ε/2 := by
    have hb' : |n*edge q| ≤ R+ε := by
      rw [abs_le]
      obtain ⟨hl,hu⟩ := abs_le.mp hR.1
      constructor <;> linarith [hm.1,hm.2]
    rw [show r*q.2.1*edge q = r/n* (n*edge q)*q.2.1 by field_simp,
      abs_mul,abs_of_pos ha,abs_mul,abs_of_pos (div_pos hr hn)]
    exact lt_of_le_of_lt ((mul_le_of_le_one_right (by positivity) hq.1.2.1.2).trans
      (mul_le_mul_of_nonneg_left hb' (by positivity))) hs
  have hid : q.2.1*edge q = q.2.1*q.1.1-q.1.2 := by
    unfold edge
    field_simp
  cases L with
  | false =>
    have hμ := hq.2.1 rfl
    have hH : shift t q = q.1.2-1 := by simp [shift,hμ]
    simp only [pairReport,Bool.false_eq_true,↓reduceIte,Prod.mk_sub_mk,Prod.norm_def,
      max_lt_iff,norm_eq_abs,hH,sub_self,abs_zero]
    refine ⟨h₁,he,?_⟩
    rw [hμ,mul_one] at hid
    rw [show r*(q.2.1-1)-r*(q.1.2-1) = r*q.2.1*edge q by rw [mul_assoc,hid]; ring]
    exact hb.trans (half_lt_self he)
  | true =>
    have hσ := hq.2.2.1 rfl
    have hH : r*shift t q/t = r*(q.1.1-1) := by unfold shift; rw [hσ]; field_simp; ring
    simp only [pairReport,↓reduceIte,Prod.mk_sub_mk,Prod.norm_def,max_lt_iff,norm_eq_abs]
    refine ⟨h₁,by rw [hH,sub_self,abs_zero]; exact he,?_⟩
    have hd : |(q.2.1-1)*(r*shift t q/t)| < ε/2 := by
      rw [abs_mul,abs_div,abs_of_pos ht]
      exact lt_of_le_of_lt (mul_le_mul_of_nonneg_left
        (div_le_div_of_nonneg_right hR.2 ht.le) (abs_nonneg _)) hs'
    rw [hσ] at hid
    rw [show r*(q.2.1-1)- -(r*shift t q/t) =
        r*q.2.1*edge q-(q.2.1-1)*(r*shift t q/t) by
      rw [hH, mul_assoc r q.2.1,hid]; ring]
    exact (abs_sub _ _).trans_lt (by linarith)

variable [MeasurableSpace Ω] [MeasurableSpace Ω'] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure Ω'} [IsProbabilityMeasure ν] (s : IIDSample P unitLaw)
  {t : ℝ} {Q : ℕ → Ω → Chart} {L : Bool} {Z : Ω' → ℝ × ℝ}

theorem pair_transfer (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q)
    (hjoint : TendstoInDistribution (fun n w ↦ (spacing s t n w,profileRate t n*shift t (Q n w)))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (pairStat L t Q) atTop (pairReport L t ∘ Z) (fun _ ↦ P) ν := by
  have hc := hjoint.continuous_comp (show Continuous (pairReport L t) by
    cases L <;> unfold pairReport <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_
  · have hq := hm n
    cases L <;> unfold pairStat edge <;> simp <;> fun_prop
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  suffices ∀ᶠ i in highProbability P, ‖pairStat L t Q i.1 i.2 -
      pairReport L t (spacing s t i.1 i.2,profileRate t i.1*shift t (Q i.1 i.2))‖ < ε by
    simpa only [Function.comp_apply,sub_zero,not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit hjoint)
  intro R hR
  have hl : (pairMask L).loc = true ∨ (pairMask L).scale = true := by cases L <;> simp [pairMask]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hu := free_clearance s ht' hm h rfl hl he
  have ha : Tendsto (fun i ↦ (Q i.1 i.2).2.1) (highProbability P) (𝓝 1) :=
    (highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
      (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht'.1,ht'.2.le⟩ h))).snd_nhds.fst_nhds
  have hh : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t (pairMask L) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw using (hw n hn).1
  have hs := (profileRate_sublinear ht).mul_const (R+ε)
  have hs' := (ha.sub_const 1).abs.mul_const (R/t)
  rw [zero_mul] at hs
  rw [sub_self,abs_zero,zero_mul] at hs'
  filter_upwards [hu,hh,ha.eventually_const_lt zero_lt_one,highProbability_atTop P
      (eventually_gt_atTop 0),highProbability_atTop P (profileRate_pos t),
      highProbability_atTop P (hs.eventually_lt_const (half_pos he)),
      hs'.eventually_lt_const (half_pos he)] with i hi hq ha' hn hr h₁ h₂ hb
  rw [Prod.norm_def,max_le_iff,norm_eq_abs,norm_eq_abs] at hb
  exact pair_error (by linarith [ht.1]) hq ha' (Nat.cast_pos.mpr hn) hr he hi hb h₁ h₂

end Asymptotics.FKMLContact
