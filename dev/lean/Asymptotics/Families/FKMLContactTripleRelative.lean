module

public import Asymptotics.Families.FKMLContactResidualBound
public import Asymptotics.Families.FKMLContactGapFastTriple
public import Asymptotics.Families.FKMLContactTripleDrift
public import Asymptotics.Families.FKMLContactLocScaleFractionalControls
public import Asymptotics.Families.FKMLContactRegularAbsorb
import all Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Relative pole bound for the fit with both endpoints free

Issue #142. The smooth shape coordinate contributes an extra term
of order √n / n^t. The drift proportional to the endpoint shift
is absorbed by the diverging slope of the pole sum.
-/

@[expose] public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht in
theorem triple_relative (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) {K : ℝ} (hK : 0 < K) :
    ∀ k > (0:ℝ), ∃ C > (0:ℝ), ∀ B > (0:ℝ), ∀ᶠ i in highProbability P,
      √(i.1:ℝ)*|(Q i.1 i.2).2.2-t| ≤ B + K*√(i.1:ℝ)*|tripleShift s t Q i.1 i.2| →
      let z := (i.1:ℝ)^t*tripleShift s t Q i.1 i.2
      let g := rightGaps s 1 t
      let X := residualAt g i.1 i.2 z
      z ∈ FKMLJoint.region t 1 g i.1 i.2 ∧
      |X+shapeNoise s t i.1 i.2| ≤ k*|X-residualAt g i.1 i.2 0| + k + C*B*√(i.1:ℝ)/(i.1:ℝ)^t := by
  have ht0 : 0 < t := by linarith [ht.1]
  let u := fromSide s true
  let g := rightGaps s 1 t
  let m := sampleMin (leftGaps s 1 t)
  let H := tripleShift s t Q
  have hsample := triple_sample s ht hm h
  have hr : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith,ht.2.le⟩
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s hr h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) := hc.snd_nhds.snd_nhds
  have hs : Tendsto (fun i ↦ (Q i.1 i.2).1.2) (highProbability P) (𝓝 1) := hc.fst_nhds.snd_nhds
  have hmin : Tendsto (fun i ↦ m i.1 i.2) (highProbability P) (𝓝 0) := by
    have he : Tendsto (fun i ↦ (Q i.1 i.2).1.1) (highProbability P) (𝓝 1) := hc.fst_nhds.fst_nhds
    rw [← sub_self (1:ℝ)]
    apply (he.sub hs).congr'
    filter_upwards [hsample] with i hi using hi.2.2.2.2.1
  have hH : Tendsto (fun i ↦ H i.1 i.2) (highProbability P) (𝓝 0) := by
    have H₀ : t*0+t*1*(1+1/t)-(1+t) = 0 := by field_simp;ring
    rw [← H₀]
    exact ((hmin.const_mul t).add ((hs.const_mul t).mul
      ((tendsto_const_nhds.div hb ht0.ne' (a:=(1:ℝ))).const_add 1))).sub_const _
  have hi : ∀ᶠ i in highProbability P,
      Interior t 1 (fun j ↦ u.obs j i.2) i.1 (H i.1 i.2) ∧
      (i.1:ℝ)^t*H i.1 i.2 ∈ FKMLJoint.region t 1 g i.1 i.2 := by
    filter_upwards [hsample] with i h
    obtain ⟨hn,_,hb0,ha,_,hg,hp,v,hv,_⟩ := h
    have hb' := hb0.1
    have hi' : Interior t 1 (fun j ↦ u.obs j i.2) i.1 (H i.1 i.2) := by
      intro j hj
      have h₁ := (hp j hj).1
      have h₂ := (hv j hj).1.1
      dsimp only [u,H]
      rw [(hv j hj).2,opposite_contact_gap,opposite_contact_gap]
      constructor <;> positivity
    refine ⟨hi',fun j hj ↦ ?_⟩
    simp only [g,hg,rate,← mul_add]
    exact mul_pos (by positivity) (hi' j hj).2
  intro ε he
  let k := min (1/2) (ε/4)
  have hk : 0 < k := by unfold k; positivity
  obtain ⟨W,hW,hI,C,hC,hdr⟩ := triple_drift ht ⟨hk,min_le_left _ _⟩
  let V := fun p ↦ |W p| + C*(gap t 1 p)⁻¹
  have hv : Measurable V := hW.norm.add (measurable_const.mul (measurable_gap t 1).inv)
  have hvi : Integrable V unitLaw := hI.abs.add
    ((inv_integrable ⟨ht0,ht.2⟩ ⟨by norm_num,le_rfl⟩).const_mul C)
  let B := |∫ p, V p ∂unitLaw|+1
  have hB : 0 < B := by unfold B; positivity
  have hw := u.empiricalMean_highProbability hv hvi one_pos
  have hsmall := (hH.abs.add (hmin.add (hb.sub_const t).abs)).const_mul C
  simp only [sub_self,abs_zero,add_zero,mul_zero] at hsmall
  have hα := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have ha := fractional_absorb_closed s ht (H:=H) hH (hi.mono fun _ a ↦ a.2)
    (show 0 < k/((1+K)*B) by positivity)
  refine ⟨B,hB,?_⟩
  intro R _hR
  filter_upwards [hi,ha,hw,(hb.prodMk_nhds (hs.prodMk_nhds hmin)).eventually hdr,
    hsmall.eventually (ge_mem_nhds (mul_pos hk hα)),
    (fractional_min_small s ht).eventually (ge_mem_nhds (div_pos he hB)),
    hsample] with i hInt hAbs hV hDr hSm hM hFit
  obtain ⟨hn,hm0,_,_,_,hg,hp,v,hv',hz,_⟩ := hFit
  intro hR
  let b := (Q i.1 i.2).2.2
  have hm₁ := add_nonneg hm0 (abs_nonneg (b-t))
  let E := fun j ↦ -b * leftScore b 1 (v j)
  let F := fun p ↦ remainder t 1 p - t*FKMLMixed.score t 1 p 1
  have hzero : ∑ j ∈ Finset.range i.1, E j = 0 := by
    unfold E b
    rw [← Finset.mul_sum,hz,mul_zero]
  have hsum := contact_score_sum u g ht hn (W:=V) (F:=F) (m:=m i.1 i.2+|b-t|)
    (k:=2*k) hg hInt.1 hzero (by
      intro j hj
      let p := u.obs j i.2
      have h₁ := hDr hm0 _ (hp j hj) _ (hv' j hj).1 (hv' j hj).2
      have h₂ := contact_inverse_cost (p:=p) ht hC hm₁ hSm
      have h₃ := mul_le_mul_of_nonneg_left (le_abs_self (W p)) (abs_nonneg (H i.1 i.2))
      dsimp only [E,F,V,b,H,m,p,u,tripleShift] at h₁ h₂ h₃ hm₁ ⊢
      rw [← add_sub_assoc]
      linarith only [h₁,h₂,h₃,mul_nonneg hm₁ (abs_nonneg (W ((fromSide s true).obs j i.2)))])
  refine ⟨hInt.2,hsum.trans ?_⟩
  have hMean : empiricalMean u V i.1 i.2 ≤ B := by
    unfold B
    linarith [(abs_lt.mp hV).2,le_abs_self (∫ p, V p ∂unitLaw)]
  let X := |residualAt g i.1 i.2 ((i.1:ℝ)^t*H i.1 i.2) - residualAt g i.1 i.2 0|
  have h₁ : (i.1:ℝ)*|H i.1 i.2|/(i.1:ℝ)^t*((1+K)*B) ≤ k*X := by
    rw [div_mul_eq_mul_div] at hAbs
    exact (le_div_iff₀ (by positivity : 0 < (1+K)*B)).mp hAbs
  have h₂ := (le_div_iff₀ hB).mp hM
  have h₃ := mul_le_mul_of_nonneg_left hMean
    (show 0 ≤ (|H i.1 i.2|+(m i.1 i.2+|b-t|))*i.1/(i.1:ℝ)^t from
      div_nonneg (mul_nonneg (add_nonneg (abs_nonneg _) hm₁) (by positivity)) (by positivity))
  change 2*k*X + _ ≤ ε*X + ε + _
  have h₄ := mul_le_mul_of_nonneg_right (show k ≤ ε/4 from min_le_right _ _)
    (show 0 ≤ X from abs_nonneg _)
  have h₅ := mul_le_mul_of_nonneg_left hR (Real.sqrt_nonneg (i.1:ℝ))
  rw [mul_add,← mul_assoc,Real.mul_self_sqrt (by positivity),← mul_assoc,
    mul_left_comm _ K,Real.mul_self_sqrt (by positivity)] at h₅
  have h₆ := mul_le_mul_of_nonneg_right h₅
    (show 0 ≤ B*((i.1:ℝ)^t)⁻¹ by positivity)
  simp only [H,m,b,div_eq_mul_inv] at h₁ h₂ h₃ h₆ ⊢
  linarith only [h₁,h₂,h₃,h₄,h₆,mul_nonneg hk.le (show 0 ≤ X from abs_nonneg _)]

end Asymptotics.FKMLContact
