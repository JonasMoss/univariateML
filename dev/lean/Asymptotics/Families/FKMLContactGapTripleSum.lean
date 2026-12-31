module

public import Asymptotics.Families.FKMLContactGapTripleInverse
public import Asymptotics.Families.FKMLContactFastDistance
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-! # Aggregate change in the normalized FKML endpoint distance, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Fast

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht

theorem shift_min_zero (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScaleOpposite Q) :
    Tendsto (fun i ↦ |tripleShift s t Q i.1 i.2| + sampleMin (leftGaps s 1 t) i.1 i.2)
      (highProbability P) (𝓝 0) := by
  let X := fun n w ↦ |tripleShift s t Q n w| + sampleMin (leftGaps s 1 t) n w
  have hx (n : ℕ) : AEMeasurable (X n) P := by
    have h₁ := hm n
    have h₂ := aemeasurable_sampleMin (leftGaps s 1 t) n
    unfold X tripleShift
    fun_prop
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht0 : 0 < t := by linarith [ht.1]
  apply highProbability_tendsto (X:=X)
  apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hx n).aestronglyMeasurable)
  filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h,pin_ae hr s (f:=locScaleOpposite) rfl rfl h]
    with w hw hp
  have hl : Tendsto (fun n ↦ (Q n w).1.1) atTop (𝓝 1) := hw.fst_nhds.fst_nhds
  have hs : Tendsto (fun n ↦ (Q n w).1.2) atTop (𝓝 1) := hw.fst_nhds.snd_nhds
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := hw.snd_nhds.snd_nhds
  have he := ((((hl.sub hs).const_mul t).add ((hs.const_mul t).mul
    ((tendsto_const_nhds.div hb ht0.ne' (a:=1)).const_add 1))).sub_const (1+t)).abs.add (hl.sub hs)
  rw [show |t*(1-1)+t*1*(1+1/t)-(1+t)|+(1-1)=0 by
    rw [show t*(1-1)+t*1*(1+1/t)-(1+t)=0 by field_simp; ring];simp] at he
  apply he.congr'
  filter_upwards [hp] with n hn
  simp only [X,tripleShift,hn,Pi.div_apply]

theorem gap_sum (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScaleOpposite Q) :
    ∃ C > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let p := fun j ↦ (fromSide s true).obs j w
      let b := (Q n w).2.2
      let σ := (Q n w).1.2
      let H := tripleShift s t Q n w
      let m := sampleMin (leftGaps s 1 t) n w
      ∀ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧
        gap t 1 (p j)+H = t*σ/b*gap b 1 (v j)) →
        ∑ j ∈ Finset.range n, |G b (log (v j)) - G t (log (p j))| ≤ C*n*(|H|+m) := by
  let f := fun p ↦ (gap t 1 p)⁻¹
  have hi : Integrable f unitLaw := inv_integrable ⟨by linarith [ht.1],ht.2⟩ ⟨by norm_num,le_rfl⟩
  obtain ⟨A,hA,ha⟩ := triple_inverse s ht hm h
  let B := 1 + |∫ p, f p ∂unitLaw|
  have hB : 0 < B := by unfold B; positivity
  refine ⟨B+A+2,by positivity,?_⟩
  filter_upwards [triple_sample s ht hm h,ha,
    (fromSide s true).empiricalMean_highProbability (measurable_gap t 1).inv hi one_pos,
    (shift_min_zero s ht hm h).eventually_lt_const (by norm_num : (0:ℝ) < 1/2)]
    with i hfit hinv he hsmall
  intro n w p b σ H m v hv
  obtain ⟨hn,hm₀,hb,hσ,_,hg,hp,_⟩ := hfit
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h₁ : ∑ j ∈ Finset.range n, (gap t 1 (p j))⁻¹ ≤ B*n := by
    rw [mul_comm,← inv_mul_le_iff₀ hn']
    change empiricalMean (fromSide s true) f n w ≤ B
    change |empiricalMean (fromSide s true) f n w - ∫ x, f x ∂unitLaw| < 1 at he
    unfold B
    linarith only [(abs_lt.mp he).2,le_abs_self (∫ x, f x ∂unitLaw)]
  have h₂ : ∑ j ∈ Finset.range n, (gap t 1 (p j)+H)⁻¹ ≤ A*n := by
    simp only [hg] at hinv
    exact hinv
  calc
    _ ≤ ∑ j ∈ Finset.range n, (|H|+m)*((gap t 1 (p j))⁻¹ + (gap t 1 (p j)+H)⁻¹ + 2) := by
      apply Finset.sum_le_sum
      intro j hj
      have hj' := Finset.mem_range.mp hj
      exact gap_change ht hb.1 hσ hm₀ (hp j hj').1 (hv j hj').1.1 rfl hsmall.le (hv j hj').2
    _ ≤ _ := by
      rw [← Finset.mul_sum,mul_comm (|H|+m),Finset.sum_add_distrib,Finset.sum_add_distrib,
        Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      apply mul_le_mul_of_nonneg_right _ (add_nonneg (abs_nonneg _) hm₀)
      linarith only [h₁,h₂]

end Asymptotics.FKMLContact.Fast
