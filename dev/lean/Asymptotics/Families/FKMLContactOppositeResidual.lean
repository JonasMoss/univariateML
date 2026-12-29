module

public import Asymptotics.Families.FKMLContactResidualBound
public import Asymptotics.Families.FKMLContactLocOpposite
public import Asymptotics.Families.FKMLContactLocScaleFractionalControls
public import Asymptotics.Families.FKMLContactRegularAbsorb
import all Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite shape score with an estimated FKML location

Issue #142. A small translation enters the pole displacement. In the
smooth part of the score its cost vanishes at both fast rates.
-/

@[expose] public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def ProfileDrift (t : ℝ) (D A : ℝ → ℝ → ℝ) : Prop :=
  ∀ k ∈ Ioc (0:ℝ) (1/2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
    ∃ C > (0:ℝ), ∀ᶠ z : ℝ × ℝ in 𝓝 (t,0),
      let b := z.1
      let m := z.2
      let H := D b m
      0 ≤ m → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1,
        gap t 1 p+H=A b m*gap b 1 v →
        |-b*leftScore b 1 v - (poleTerm t 1 p H + remainder t 1 p - t*FKMLMixed.score t 1 p 1)| ≤
          k*|poleTerm t 1 p H - basePole t 1 p| + |H| * W p + C*(|H|+m)*(gap t 1 p+H)⁻¹

def OppositeDrift (t : ℝ) := ProfileDrift t (fun b m ↦ t*m+t/b-1) (fun b _ ↦ t/b)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht in
theorem profile_relative (Q : ℕ → Ω → Chart) (D A : ℝ → ℝ → ℝ)
    (hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t))
    (hmin : Tendsto (fun i ↦ sampleMin (leftGaps s 1 t) i.1 i.2) (highProbability P) (𝓝 0))
    (hH : Tendsto (fun i ↦ D (Q i.1 i.2).2.2 (sampleMin (leftGaps s 1 t) i.1 i.2))
      (highProbability P) (𝓝 0))
    (hd : ProfileDrift t D A)
    (hsample : ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      let b := (Q n w).2.2
      let p := fun j ↦ (fromSide s true).obs j w
      0 < n ∧ 0 ≤ m ∧ 0 < b ∧ 0 < A b m ∧
      (∀ j, (rightGaps s 1 t).obs j w = gap t 1 (p j)) ∧
      (∀ j < n, p j ∈ Ioo (0:ℝ) 1) ∧
      ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧
        gap t 1 (p j) + D b m = A b m * gap b 1 (v j)) ∧
      ∑ j ∈ Finset.range n, leftScore b 1 (v j) = 0) :
    RelativePole s t (fun n w ↦ D (Q n w).2.2 (sampleMin (leftGaps s 1 t) n w)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  let u := fromSide s true
  let g := rightGaps s 1 t
  let m := sampleMin (leftGaps s 1 t)
  let H := fun n w ↦ D (Q n w).2.2 (m n w)
  have hi : ∀ᶠ i in highProbability P,
      Interior t 1 (fun j ↦ u.obs j i.2) i.1 (H i.1 i.2) ∧
      (i.1:ℝ)^t*H i.1 i.2 ∈ FKMLJoint.region t 1 g i.1 i.2 := by
    filter_upwards [hsample] with i h
    obtain ⟨hn,_,hb0,ha,hg,hp,v,hv,_⟩ := h
    have hi' : Interior t 1 (fun j ↦ u.obs j i.2) i.1 (H i.1 i.2) := by
      intro j hj
      have h₁ := (hp j hj).1
      have h₂ := (hv j hj).1.1
      dsimp only [u,H,m]
      rw [(hv j hj).2,opposite_contact_gap,opposite_contact_gap]
      constructor <;> positivity
    refine ⟨hi',fun j hj ↦ ?_⟩
    simp only [g,hg,rate,← mul_add]
    exact mul_pos (by positivity) (hi' j hj).2
  intro ε he
  let k := min (1/2) (ε/4)
  have hk : 0 < k := by unfold k; positivity
  obtain ⟨W,hW,hI,C,hC,hdr⟩ := hd k ⟨hk,min_le_left _ _⟩
  let V := fun p ↦ |W p| + C*(gap t 1 p)⁻¹
  have hv : Measurable V := hW.norm.add (measurable_const.mul (measurable_gap t 1).inv)
  have hvi : Integrable V unitLaw := hI.abs.add
    ((inv_integrable ⟨ht0,ht.2⟩ ⟨by norm_num,le_rfl⟩).const_mul C)
  let B := |∫ p, V p ∂unitLaw|+1
  have hB : 0 < B := by unfold B; positivity
  have hw := u.empiricalMean_highProbability hv hvi one_pos
  have hsmall := (hH.abs.add hmin).const_mul C
  rw [abs_zero,add_zero,mul_zero] at hsmall
  have hα := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have ha := fractional_absorb_closed s ht (H:=H) hH (hi.mono fun _ a ↦ a.2)
    (show 0 < k/B by positivity)
  filter_upwards [hi,ha,hw,(hb.prodMk_nhds hmin).eventually hdr,
    hsmall.eventually (ge_mem_nhds (mul_pos hk hα)),
    (fractional_min_small s ht).eventually (ge_mem_nhds (div_pos he hB)),
    hsample] with i hInt hAbs hV hDr hSm hM hFit
  obtain ⟨hn,hm0,hb',_,hg,hp,v,hv',hz⟩ := hFit
  let b := (Q i.1 i.2).2.2
  let E := fun j ↦ -b * leftScore b 1 (v j)
  let F := fun p ↦ remainder t 1 p - t*FKMLMixed.score t 1 p 1
  have hzero : ∑ j ∈ Finset.range i.1, E j = 0 := by
    unfold E b
    rw [← Finset.mul_sum,hz,mul_zero]
  have hsum := contact_score_sum u g ht hn (W:=V) (F:=F) (m:=m i.1 i.2)
    (k:=2*k) hg hInt.1 hzero (by
      intro j hj
      let p := u.obs j i.2
      have h₁ := hDr hm0 _ (hp j hj) _ (hv' j hj).1 (hv' j hj).2
      have h₂ := contact_inverse_cost (p:=p) ht hC hm0 hSm
      have h₃ := mul_le_mul_of_nonneg_left (le_abs_self (W p)) (abs_nonneg (H i.1 i.2))
      dsimp only [E,F,V,b,H,m,p,u] at h₁ h₂ h₃ ⊢
      rw [← add_sub_assoc]
      linarith only [h₁,h₂,h₃,mul_nonneg hm0 (abs_nonneg (W ((fromSide s true).obs j i.2)))])
  refine ⟨hInt.2,hsum.trans ?_⟩
  have hMean : empiricalMean u V i.1 i.2 ≤ B := by
    unfold B
    linarith [(abs_lt.mp hV).2,le_abs_self (∫ p, V p ∂unitLaw)]
  let X := |residualAt g i.1 i.2 ((i.1:ℝ)^t*H i.1 i.2) - residualAt g i.1 i.2 0|
  have h₁ : (i.1:ℝ)*|H i.1 i.2|/(i.1:ℝ)^t*B ≤ k*X := by
    rw [div_mul_eq_mul_div] at hAbs
    exact (le_div_iff₀ hB).mp hAbs
  have h₂ := (le_div_iff₀ hB).mp hM
  have h₃ := mul_le_mul_of_nonneg_left hMean
    (show 0 ≤ (|H i.1 i.2|+m i.1 i.2)*i.1/(i.1:ℝ)^t from
      div_nonneg (mul_nonneg (add_nonneg (abs_nonneg _) hm0) (by positivity)) (by positivity))
  change 2*k*X + _ ≤ ε*X + ε
  have h₄ := mul_le_mul_of_nonneg_right (show k ≤ ε/4 from min_le_right _ _)
    (show 0 ≤ X from abs_nonneg _)
  simp only [H,m,div_eq_mul_inv] at h₁ h₂ h₃ ⊢
  linarith only [h₁,h₂,h₃,h₄,mul_nonneg hk.le (show 0 ≤ X from abs_nonneg _)]

include ht in
theorem opposite_relative (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) (hd : OppositeDrift t) :
    RelativePole s t (oppositeShift s t Q) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith,ht.2.le⟩
  let m := sampleMin (leftGaps s 1 t)
  let H := oppositeShift s t Q
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s hr h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) := hc.snd_nhds.snd_nhds
  have hmin : Tendsto (fun i ↦ m i.1 i.2) (highProbability P) (𝓝 0) := by
    have he : Tendsto (fun i ↦ (Q i.1 i.2).1.1) (highProbability P) (𝓝 1) := hc.fst_nhds.fst_nhds
    rw [← sub_self (1:ℝ)]
    apply (he.sub_const 1).congr'
    filter_upwards [loc_opposite_sample s ht hm h] with i hi
    rw [hi.2.2.2.1]
    simp [m]
  have hH : Tendsto (fun i ↦ H i.1 i.2) (highProbability P) (𝓝 0) := by
    simpa only [H,m,oppositeShift,Pi.div_apply,mul_zero,div_self ht0.ne',zero_add,sub_self] using
      ((hmin.const_mul t).add (tendsto_const_nhds.div hb ht0.ne' (a:=t))).sub_const 1
  apply profile_relative s ht Q (fun b m ↦ t*m+t/b-1) (fun b _ ↦ t/b) hb hmin hH hd
  filter_upwards [loc_opposite_sample s ht hm h] with i hi
  obtain ⟨hn,hm0,hb',_,hg,hp,hv⟩ := hi
  exact ⟨hn,hm0,hb'.1,div_pos ht0 hb'.1,hg,hp,hv⟩

end Asymptotics.FKMLContact
