module

public import Asymptotics.Families.EdgeFitMeas

set_option linter.style.header false

/-! # Global sample attainment at a half face

Physical consistency confines every trial matching the true gain to a
compact box in scaled coordinates. The upper semicontinuous extended
criterion therefore attains its global maximum with probability tending
to one, including fits at zero thin width.

## Deviations

The assertion concerns existence only. It needs no selected optimizer
and bounds the exceptional set by outer probability.
-/

@[expose] public section

open Filter Topology Set Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

/-- Positive thin width supplies a finite comparison on every sample. -/
theorem exact_of_max {l : ℝ → ℝ} {n : ℕ} {x : Fin n → ℝ} {z : ℝ × ℝ × ℝ}
    (hm : IsMaxOn (exactGain l φ c x) univ z) : Exact l φ c x z.1 z.2.1 z.2.2 := by
  have cmp (q : ℝ × ℝ × ℝ) (ha : Admissible (fun i ↦ c * n * x i) q.1 q.2.1) :
      (heldGain l φ c x q.1 q.2.1 q.2.2 : EReal) ≤ exactGain l φ c x z :=
    (exactGain_eq (z := q) ha).ge.trans (hm (mem_univ q))
  have had : Admissible (fun i ↦ c * n * x i) z.1 z.2.1 := by
    by_contra ha
    have ht := cmp (0,1,0) ⟨zero_le_one,fun he ↦ (one_ne_zero he).elim⟩
    rw [exactGain_bot (z := z) ha] at ht
    exact (EReal.bot_lt_coe _).not_ge ht
  refine ⟨had,fun d a t ha ↦ EReal.coe_le_coe_iff.mp ?_⟩
  exact (cmp (d,a,t) ha).trans (exactGain_eq (z := z) had).le

private theorem Family.attain_of_confined (h : Family L c v) {n : ℕ} (hn : 0 < n)
    {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hu : UpperSemicontinuous (exactGain (L v) φ c x))
    (hbox : ∀ D A r : ℝ, Admissible (fun i ↦ c * n * x i) D A →
      0 ≤ heldGain (L v) φ c x D A r →
      |D / (n * c)| < 1 ∧ A / n < 1 ∧ |r / sqrt n| < 1) :
    ∃ z, IsMaxOn (exactGain (L v) φ c x) univ z := by
  have hc := h.peak
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs : 0 < sqrt n := sqrt_pos.mpr hn'
  have hd : 0 < n * c := mul_pos hn' hc
  let K := Icc (-(n * c)) (n * c) ×ˢ Icc 0 (n : ℝ) ×ˢ Icc (-(sqrt n)) (sqrt n)
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hz : (0,0,0) ∈ K :=
    ⟨⟨neg_nonpos.mpr hd.le,hd.le⟩,⟨le_rfl,hn'.le⟩,neg_nonpos.mpr hs.le,hs.le⟩
  obtain ⟨z,_,hm⟩ := UpperSemicontinuousOn.exists_isMaxOn ⟨_,hz⟩ hk
    (hu.upperSemicontinuousOn K)
  have had : Admissible (fun i ↦ c * n * x i) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg hc.le hn'.le) (hx i).le⟩
  have hzero : exactGain (L v) φ c x (0,0,0) = 0 := by
    rw [exactGain_eq (z := (0,0,0)) had]
    have hmax (i : Fin n) := max_eq_left (hx i).le
    simp [heldGain, sampleGain, broadGain, hmax, h.zero _ h.shape]
  have hbound : 0 ≤ exactGain (L v) φ c x z := hzero.ge.trans (hm hz)
  refine ⟨z,isMaxOn_iff.mpr ?_⟩
  rintro ⟨D,A,r⟩ _
  by_cases ha : Admissible (fun i ↦ c * n * x i) D A
  · rcases le_total (heldGain (L v) φ c x D A r) 0 with hg | hg
    · rw [exactGain_eq (z := (D,A,r)) ha]
      exact le_trans (by simpa using EReal.coe_le_coe_iff.mpr hg) hbound
    obtain ⟨hD,hA,hr⟩ := hbox D A r ha hg
    rw [abs_div,abs_of_pos hd,div_lt_one hd] at hD
    rw [abs_div,abs_of_pos hs,div_lt_one hs] at hr
    exact hm (show (D,A,r) ∈ K from
      ⟨abs_le.mp hD.le, ⟨ha.1,((div_lt_one hn').mp hA).le⟩, abs_le.mp hr.le⟩)
  rw [exactGain_bot (z := (D,A,r)) ha]
  exact bot_le

theorem Family.exactGain_attain [IsProbabilityMeasure P] (h : Family L c v)
    (hd : RadialLoss (L v) φ c) (s : IIDSample P (halfLaw (L v) c)) :
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∃ z, IsMaxOn
      (exactGain (L v) φ c (fun i : Fin n ↦ s.obs i ω)) univ z}) atTop (𝓝 0) := by
  obtain ⟨γ,hγ,ht⟩ := hd.consistent s 1 one_pos
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx
  intro hno hbox
  apply hno
  let x := fun i : Fin n ↦ s.obs i ω
  have hu : UpperSemicontinuous (exactGain (L v) φ c x) :=
    (h.exactGain_usc hd.cont n).comp (continuous_const (y := x) |>.prodMk continuous_id)
  apply h.attain_of_confined hn (fun i ↦ hx i) hu
  intro D A r ha hg
  exact hbox D A r ha ((mul_nonpos_of_nonpos_of_nonneg
    (neg_nonpos.mpr (Nat.cast_nonneg _)) hγ.le).trans hg)

end Asymptotics.ThinEdge
