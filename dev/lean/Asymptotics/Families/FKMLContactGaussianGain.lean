module

public import Asymptotics.Families.FKMLContactLeftGradientUniform
public import Asymptotics.Families.FKMLContactLeftBothArgmax
public import Asymptotics.Families.FKMLContactFreeFullPath
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Families.FKMLContactPoleGain
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Gaussian gains at the translated FKML support

The reference chart translates both endpoints by the same displacement.
Holding them fixed, integrate the bivariate score along the segment
joining the true shapes to the proposed shapes.

## Deviations
One contact and a critical or fractional opposite shape. The contact
shape can only decrease. Both shape increments use root sample size
units here, irrespective of the faster opposite endpoint rate.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
open Asymptotics.Face hiding project
open Asymptotics.FKMLJoint (Pair project)
namespace Asymptotics.FKMLContact.Both

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem integrate_shape {n : ℕ} {w : Ω} {Y a b d η : ℝ}
    (ht : t ∈ Ico (1/2:ℝ) 1) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (ho : openAt s t n w Y)
    (hd : d ≤ 1/4) (ha : |a-1| ≤ d) (hb : |b-t| ≤ d) (ha' : a ≤ 1)
    {Z : Pair} (hη : 0 < η)
    (h : ∀ a b : ℝ, |a-1| ≤ d → |b-t| ≤ d → a ≤ 1 →
      let x := (√(n:ℝ)*(a-1),√(n:ℝ)*(b-t))
      ‖(√(n:ℝ))⁻¹ • jointSum s t n w Y a b - (Z - fisher t x)‖ ≤ η*(1+‖x‖)) :
    let x := (√(n:ℝ)*(a-1),√(n:ℝ)*(b-t))
    |fullTotal s t n w Y a b-fullTotal s t n w Y 1 t-gain t Z x| ≤
      2*‖x‖*(η*(1+‖x‖)) := by
  intro x
  let r := √(n:ℝ)
  have hr : 0 < r := by unfold r; positivity
  let v := (a-1,b-t)
  let F := fun u : ℝ ↦ fullTotal s t n w Y (1+u*v.1) (t+u*v.2)
  let G := fun u : ℝ ↦ u*project x Z - u*u*project x (fisher t x)/2
  let K := 2*‖x‖*(η*(1+‖x‖))
  suffices hh : |(F 1-G 1)-(F 0-G 0)| ≤ 1*K-0*K by
    simpa [F,G,v,gain,sub_right_comm] using hh
  apply segment_gain (F:=fun u ↦ F u-G u) (G:=fun u ↦ u*K)
  intro u hu
  have hA : |1+u*v.1-1| ≤ d := by
    rw [add_sub_cancel_left,abs_mul,abs_of_nonneg hu.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hu.2).trans ha
  have hB : |t+u*v.2-t| ≤ d := by
    rw [add_sub_cancel_left,abs_mul,abs_of_nonneg hu.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hu.2).trans hb
  have he := h _ _ hA hB (add_le_of_nonpos_right
    (mul_nonpos_of_nonneg_of_nonpos hu.1 (sub_nonpos.mpr ha')))
  have hx : (√(n:ℝ)*(1+u*v.1-1),√(n:ℝ)*(t+u*v.2-t)) = u • x := by
    ext <;> simp [x,v] <;> ring
  simp only [hx] at he
  let J := jointSum s t n w Y (1+u*v.1) (t+u*v.2)
  have hF : HasDerivAt F (project x (r⁻¹ • J)) u := by
    rw [show project x (r⁻¹ • J) = project v J by
      simp [FKMLJoint.project,x,v,r]; field_simp]
    exact full_curve_deriv s (by linarith [ht.1]) hn hp ho v u
      (by linarith [(abs_le.mp hA).1]) (by linarith [(abs_le.mp hB).1,ht.1])
  have hG : HasDerivAt G (project x (Z-fisher t (u • x))) u := by
    have h₁ := hasDerivAt_id' u
    convert (h₁.mul_const (project x Z)).sub
      (((h₁.mul h₁).mul_const (project x (fisher t x))).div_const 2) using 1
    simp [FKMLJoint.project,fisher]
    ring
  refine ⟨_,_,hF.sub hG,(hasDerivAt_id' u).mul_const K,?_⟩
  rw [one_mul,show project x (r⁻¹ • J)-project x (Z-fisher t (u • x)) =
    project x (r⁻¹ • J-(Z-fisher t (u • x))) by simp [FKMLJoint.project]; ring]
  apply (project_bound _ _).trans
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact he.trans (mul_le_mul_of_nonneg_left (by
    rw [norm_smul,Real.norm_eq_abs,abs_of_nonneg hu.1]
    gcongr
    exact mul_le_of_le_one_left (norm_nonneg _) hu.2) hη.le)

variable [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem opposite_floor (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2) := by
  apply away s
  intro δ hδ
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P ((tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).eventually (ge_mem_nhds hδ))]
    with i hp hn hd hh j hj
  have hn' : 0 < (i.1:ℝ) := by positivity
  have ht' : 0 < t := by linarith [ht.1]
  have hx := sub_pos.mpr (hp j).2
  rw [opposite_contact_gap]
  apply le_trans _ (le_add_of_nonneg_right (mul_nonneg ht'.le hx.le))
  apply le_trans _ (self_le_rpow_of_le_one hx.le (sub_le_self _ (hp j).1.le) ht.2.le)
  apply le_of_mul_le_mul_left _ hn'
  have he : (i.1:ℝ)*(i.1:ℝ)^(-2:ℝ) = (i.1:ℝ)⁻¹ := by
    rw [Real.rpow_neg hn'.le,Real.rpow_two]
    field_simp
  rw [he]
  exact hd.trans (hh j hj)

theorem shape_window (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let Y := t*fixedEdge s t n w
      ∀ a b : ℝ, a ≤ 1 →
        let x := (√(n:ℝ)*(a-1),√(n:ℝ)*(b-t))
        ‖x‖ ≤ R →
        |fullTotal s t n w Y a b-fullTotal s t n w Y 1 t-
          gain t (normalizedScore s (FKMLJoint.score 1 t) n w) x| ≤ ε := by
  let η := ε/(2*R*(1+R))
  have hη : 0 < η := by unfold η; positivity
  let Y := fun n w ↦ t*fixedEdge s t n w
  have ht' : 0 < t := by linarith [ht.1]
  have hf : ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+Y i.1 i.2 := by
    filter_upwards [opposite_floor s ht,fixed_nonneg s
      (show t ∈ Ico (-1:ℝ) 1 from ⟨by linarith,ht.2⟩)] with i hi he j hj
    exact (hi j hj).trans (le_add_of_nonneg_right (mul_nonneg ht'.le he))
  have hs (δ : ℝ) (hδ : 0 < δ) : ∀ᶠ i in highProbability P,
      √(i.1:ℝ)*|fixedEdge s t i.1 i.2| ≤ δ ∧ √(i.1:ℝ)*|Y i.1 i.2| ≤ δ := by
    filter_upwards [fixed_root_small s ht hδ] with i hi
    unfold Y
    rw [abs_mul,abs_of_pos ht']
    exact ⟨hi,(mul_le_mul_of_nonneg_left (mul_le_of_le_one_left (abs_nonneg _) ht.2.le)
      (sqrt_nonneg _)).trans hi⟩
  obtain ⟨d,hd,hg⟩ := gradient_at s ht Y hf hs hη
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hf,hg,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (htop.eventually (eventually_ge_atTop (R/d)))]
    with i hf hg hp hn hr
  intro n w y a b ha x hx
  have h : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hR' : R ≤ √(n:ℝ)*d := (div_le_iff₀ hd.1).mp hr
  have ho : openAt s t n w y :=
    fun j hj ↦ lt_of_lt_of_le (rpow_pos_of_pos h _) (hf j hj)
  have h₁ : |a-1| ≤ d := by
    apply le_of_mul_le_mul_left _ (sqrt_pos.mpr h)
    rw [← abs_of_nonneg (sqrt_nonneg (n:ℝ)),← abs_mul,abs_of_nonneg (sqrt_nonneg (n:ℝ))]
    exact (norm_fst_le x).trans (hx.trans hR')
  have h₂ : |b-t| ≤ d := by
    apply le_of_mul_le_mul_left _ (sqrt_pos.mpr h)
    rw [← abs_of_nonneg (sqrt_nonneg (n:ℝ)),← abs_mul,abs_of_nonneg (sqrt_nonneg (n:ℝ))]
    exact (norm_snd_le x).trans (hx.trans hR')
  apply (integrate_shape s ht hn hp ho hd.2 h₁ h₂ ha hη hg).trans
  change 2*‖x‖*(η*(1+‖x‖)) ≤ ε
  calc
    _ ≤ 2*R*(η*(1+R)) := by gcongr
    _ = ε := by unfold η; field_simp

end Asymptotics.FKMLContact.Both
