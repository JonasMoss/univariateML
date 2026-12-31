module

public import Asymptotics.Families.FKMLContactLeftJointUniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform gradient expansion for the two FKML shapes at fitted endpoints, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact.Both

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

private theorem radial_deriv {n : ℕ} {w : Ω} {Y : ℝ} (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hY : openAt s t n w Y)
    (x : Pair) (u : ℝ) (ha : 0 < 1+(√(n:ℝ))⁻¹*(u*x.1)) (hb : 0 < t+(√(n:ℝ))⁻¹*(u*x.2)) :
    let r := (√(n:ℝ))⁻¹
    HasDerivAt (fun y : ℝ ↦ r • jointSum s t n w Y (1+r*(y*x.1)) (t+r*(y*x.2)))
      ((n:ℝ)⁻¹ • jointDeriv s t n w Y (1+r*(u*x.1)) (t+r*(u*x.2)) x) u := by
  intro r
  have hd := joint_deriv s ht hn hp hY ha hb x
  have hc := (hd.scomp_of_eq (h:=fun y ↦ r*(y-u)) u
    (((hasDerivAt_id' u).sub_const u).const_mul r) (by simp)).const_smul r
  rw [mul_one,smul_smul,show r*r = (n:ℝ)⁻¹ by
    unfold r; rw [← mul_inv, mul_self_sqrt (Nat.cast_nonneg n)]] at hc
  convert hc using 1
  funext y
  unfold r
  congr 2 <;> ring

variable [IsProbabilityMeasure P]

theorem gradient_at (ht : t ∈ Ico (1/2:ℝ) 1) (Y : ℕ → Ω → ℝ)
    (hfloor : ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+Y i.1 i.2)
    (hsmall : ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ δ ∧ √(i.1:ℝ)*|Y i.1 i.2| ≤ δ) {ε : ℝ} (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let Y := Y n w
      ∀ a b : ℝ, |a-1| ≤ d → |b-t| ≤ d → a ≤ 1 →
      let x := (√(n:ℝ)*(a-1),√(n:ℝ)*(b-t))
      ‖(√(n:ℝ))⁻¹ • jointSum s t n w Y a b -
        (normalizedScore s (FKMLJoint.score 1 t) n w - fisher t x)‖ ≤ ε*(1+‖x‖) := by
  obtain ⟨d,hd,hs⟩ := joint_uniform s ht hε
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨d,hd,?_⟩
  filter_upwards [hs,hu,highProbability_atTop P (eventually_gt_atTop 0),
    gradient_zero_at s ht Y hfloor hsmall hε,
    hsmall _ one_pos,
    hfloor] with i hs' hp hn h₀ hsmall hf
  intro n w Y a b ha hb ha' x
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
  have hn₀ := zero_lt_one.trans_le hn'
  have hsn := sqrt_pos.mpr hn₀
  have hopen : openAt s t n w Y := fun j hj ↦
    lt_of_lt_of_le (rpow_pos_of_pos hn₀ _) (hf j hj)
  have hpow (z : ℝ) (hz : √(n:ℝ)*|z| ≤ 1) : |z| ≤ (n:ℝ)^(-(1:ℝ)/3) := by
    apply le_trans _ (rpow_le_rpow_of_exponent_le hn' (by norm_num : -(1/2:ℝ) ≤ -1/3))
    rw [rpow_neg hn₀.le,← sqrt_eq_rpow,← one_div,le_div_iff₀ hsn,mul_comm]
    exact hz
  have hbound := hs' (hpow _ hsmall.1) Y (hpow _ hsmall.2) hf
  let r := (√(n:ℝ))⁻¹
  let G := fun z : Pair ↦ r • jointSum s t n w Y (1+r*z.1) (t+r*z.2)
  have hG : G x = r • jointSum s t n w Y a b := by
    simp [G,x,r,hsn.ne']
  rw [← hG]
  apply shape_gradient
  · simpa only [G,Prod.fst_zero,Prod.snd_zero,mul_zero,add_zero] using h₀
  intro u hu'
  have hA : 1+r*(u*x.1)-1 = u*(a-1) := by
    simp only [r,x]
    field_simp
    ring
  have hB : t+r*(u*x.2)-t = u*(b-t) := by
    simp only [r,x]
    field_simp
    ring
  have h₁ : |1+r*(u*x.1)-1| ≤ d := by
    rw [hA,abs_mul,abs_of_nonneg hu'.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hu'.2).trans ha
  have h₂ : |t+r*(u*x.2)-t| ≤ d := by
    rw [hB,abs_mul,abs_of_nonneg hu'.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hu'.2).trans hb
  have h₃ : 1+r*(u*x.1) ≤ 1 := by
    rw [← sub_nonpos,hA]
    exact mul_nonpos_of_nonneg_of_nonpos hu'.1 (sub_nonpos.mpr ha')
  refine ⟨_,radial_deriv s (by linarith [ht.1]) hn hp hopen x u ?_ ?_,hbound _ _ h₁ h₂ h₃ x⟩
  · change 0 < 1+r*(u*x.1)
    linarith [hd.2,(abs_le.mp h₁).1]
  change 0 < t+r*(u*x.2)
  linarith [hd.2,ht.1,(abs_le.mp h₂).1]

theorem gradient_uniform (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) {ε : ℝ} (hε : 0 < ε) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let Y := bothShift t (Q n w)
      ∀ a b : ℝ, |a-1| ≤ d → |b-t| ≤ d → a ≤ 1 →
      let x := (√(n:ℝ)*(a-1),√(n:ℝ)*(b-t))
      ‖(√(n:ℝ))⁻¹ • jointSum s t n w Y a b -
        (normalizedScore s (FKMLJoint.score 1 t) n w - fisher t x)‖ ≤ ε*(1+‖x‖) := by
  exact gradient_at s ht (fun n w ↦ bothShift t (Q n w))
    (both_rate s ht hm h hfast hslow hfree).2
    (fun _ ↦ both_root_small s ht hm h hfast hslow hfree) hε

end Asymptotics.FKMLContact.Both
