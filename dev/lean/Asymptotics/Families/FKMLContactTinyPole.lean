module

public import Asymptotics.Families.FKMLContactPoleWindow
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Families.FKMLContactPoleGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# No opposite gain from the FKML contact translation

On a displacement of order one over sample size, even the smallest
opposite gap dominates the displacement in probability. A multiplicative
comparison of reciprocal distances then controls the entire log gain.

## Deviations
The shift is nonnegative, as for translation by the minimum less a margin.
The opposite shape ranges from one half up to but excluding one.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem dominates (ht : t ∈ Ico (1/2:ℝ) 1) {k : ℝ} (hk : 0 < k) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, R/(i.1:ℝ) ≤ k*gap t 1 (1-s.obs j i.2) := by
  apply away s
  intro a ha
  have hh := (tendsto_rpow_atTop (sub_pos.mpr ht.2)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hh.eventually (eventually_ge_atTop (R/(k*a^t))))]
    with i hn hr h j hj
  let n := (i.1:ℝ)
  let p := 1-s.obs j i.2
  have hn' : 0 < n := Nat.cast_pos.mpr hn
  have ht0 : 0 < t := by linarith [ht.1]
  have hp : a/n ≤ p := (div_le_iff₀' hn').mpr (h j hj)
  have hp' := (div_pos ha hn').trans_le hp
  change R/(k*a^t) ≤ n^(1-t) at hr
  rw [div_le_iff₀ (by positivity),Real.rpow_sub hn',Real.rpow_one] at hr
  rw [opposite_contact_gap]
  apply le_trans _ (mul_le_mul_of_nonneg_left
    (le_add_of_nonneg_right (mul_nonneg ht0.le hp'.le)) hk.le)
  apply le_trans _ (mul_le_mul_of_nonneg_left (rpow_le_rpow (by positivity) hp ht0.le) hk.le)
  rw [Real.div_rpow ha.le hn'.le,div_le_iff₀ hn']
  apply hr.trans_eq
  field_simp

private theorem reciprocal {x y k : ℝ} (hx : 0 < x) (hy : 0 ≤ y) (h : y ≤ k*x) :
    (1-k)*x⁻¹ ≤ (x+y)⁻¹ := by
  have hk := nonneg_of_mul_nonneg_left (hy.trans h) hx
  rw [← div_eq_mul_inv,div_le_iff₀ hx,inv_mul_eq_div,le_div_iff₀ (by positivity)]
  nlinarith [mul_nonneg hk hy]

private theorem small_score {n : ℕ} {w : Ω} {k η : ℝ}
    (ht : t ∈ Ico (1/2:ℝ) 1) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hk : k ∈ Ioc (0:ℝ) 1)
    (hη : k*((1/t-1)*(∫ x, x⁻¹ ∂gapLaw t 1)) ≤ η)
    (h0 : |rawPole s t n w 0| ≤ η*n) {y : ℝ} (hy : 0 ≤ y)
    (h : ∀ j < n, y ≤ k*gap t 1 (1-s.obs j w)) :
    |rawPole s t n w y| ≤ 2*η*n := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hc : 0 ≤ 1/t-1 := sub_nonneg.mpr ((le_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have h₁ := open_zero s (n:=n) ht0 hp
  have h₂ : openAt s t n w y := fun j hj ↦ (h₁ j hj).trans_le (add_le_add_right hy _)
  have hf (j : ℕ) (hj : j ∈ Finset.range n) :
      (1-k)*poleTerm t 1 (1-s.obs j w) 0 - η ≤ poleTerm t 1 (1-s.obs j w) y := by
    have hh := reciprocal (Fast.gap_pos ht0 (sub_pos.mpr (hp j).2)) hy
      (h j (Finset.mem_range.mp hj))
    simp only [poleTerm,add_zero]
    linarith only [mul_le_mul_of_nonneg_left hh hc,hη]
  have hh := Finset.sum_le_sum hf
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hh
  have hlo : (1-k)*rawPole s t n w 0 - n*η ≤ rawPole s t n w y := hh
  have hle := (abs_nonneg _).trans h0
  rw [abs_le] at h0 ⊢
  constructor
  · linarith only [hlo,mul_le_mul_of_nonneg_left h0.1 (sub_nonneg.mpr hk.2),
      mul_nonneg hk.1.le hle]
  · linarith only [pole_antitone s ht h₁ h₂ hy,h0.2,hle]

theorem tiny_pole [IsProbabilityMeasure P] (ht : t ∈ Ico (1/2:ℝ) 1)
    (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ H ∈ Icc 0 (R/(i.1:ℝ)),
      |poleGain s t i.1 i.2 H| ≤ ε := by
  let η := ε/(2*R)
  have hη : 0 < η := by unfold η; positivity
  let c := (1/t-1)*(∫ x, x⁻¹ ∂gapLaw t 1)
  let k := min 1 (η/(1+|c|))
  have hk : k ∈ Ioc (0:ℝ) 1 := ⟨by unfold k; positivity,min_le_left _ _⟩
  have hη' : k*c ≤ η := (mul_le_mul_of_nonneg_left
    (show c ≤ 1+|c| by linarith [le_abs_self c]) hk.1.le).trans
    ((le_div_iff₀ (by positivity)).mp (min_le_right _ _))
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  apply highProbability_of_bounded (raw_tight s ht)
  intro B hB
  filter_upwards [hp,dominates s (R:=R) ht hk.1,highProbability_atTop P (profileRate_pos t),
    highProbability_atTop P ((profileRate_sublinear ht).eventually
      (ge_mem_nhds (div_pos hη hB))),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hp hh hr hs hn hb H hH
  let n := i.1
  let w := i.2
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h0 : |rawPole s t n w 0| ≤ η*n := by
    rw [norm_eq_abs,abs_div,abs_of_pos hr,div_le_iff₀ hr] at hb
    apply hb.trans
    rw [div_le_iff₀ hn',div_mul_eq_mul_div,le_div_iff₀ hB] at hs
    linarith only [hs]
  suffices h : |poleGain s t n w (1*H)-poleGain s t n w (0*H)| ≤ 1*ε-0*ε by
    simpa only [one_mul,zero_mul,poleGain_zero,sub_zero] using h
  apply segment_gain (F:=fun u ↦ poleGain s t n w (u*H)) (G:=fun u ↦ u*ε)
  intro u hu
  have hy := mul_nonneg hu.1 hH.1
  have ht' : 0 < t := by linarith [ht.1]
  have ho : openAt s t n w (u*H) :=
    fun j hj ↦ (open_zero s ht' hp j hj).trans_le (add_le_add_right hy _)
  have hD := (poleGain_deriv s ht' hn hp ho).comp u ((hasDerivAt_id' u).mul_const H)
  refine ⟨_,_,hD,(hasDerivAt_id' u).mul_const ε,?_⟩
  rw [one_mul,one_mul,abs_mul,abs_of_nonneg hH.1]
  apply (mul_le_mul (small_score s ht hp hk hη' h0 hy (fun j hj ↦
    ((mul_le_of_le_one_left hH.1 hu.2).trans hH.2).trans (hh j hj))) hH.2 hH.1
      (by positivity)).trans
  change 2*η*n*(R/(n:ℝ)) ≤ ε
  unfold η
  field_simp
  exact le_rfl

end Asymptotics.FKMLContact
