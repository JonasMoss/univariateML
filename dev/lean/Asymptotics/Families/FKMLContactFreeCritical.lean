module

public import Asymptotics.Families.FKMLContactGapDrift
public import Asymptotics.Families.FKMLCriticalTangent
import all Asymptotics.Families.FKMLCriticalTangent
import all Asymptotics.Families.FKMLCriticalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Tangent inequality for the free critical FKML contact

Issue #142. Express the critical contrast tangent in physical endpoint
units. The same normalization identifies the reference score exactly.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw)
local notation "c" => (1/2:ℝ)

private theorem raw_units :
    ∀ᶠ i in highProbability P,
      let g := rightGaps s 1 c
      let n := i.1
      let w := i.2
      1 < n ∧ (∀ j, g.obs j w = gap c 1 (1-s.obs j w)) ∧
      (∀ j, 0 < g.obs j w) ∧
      ∀ H : ℝ, residualAt g n w ((n:ℝ)^c*H) =
        factor n * (rawPole s c n w H/criticalRate n) := by
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop 1)] with i hp hn
  let g := rightGaps s 1 c
  have hg (j) : g.obs j i.2 = gap c 1 (1-s.obs j i.2) := by
    simp only [g,rightGaps,inside,ite_eq_left (hp j)]
  refine ⟨hn,hg,?_,?_⟩
  · intro j
    rw [hg]
    have h := sub_pos.mpr (hp j).2
    exact (rpow_pos_of_pos h _).trans_le
      (power_le_gap (by norm_num : 0 < c) ⟨by norm_num,le_rfl⟩ ⟨h.le,sub_lt_self _ (hp j).1⟩)
  intro H
  have hn' : 0 < i.1 := by omega
  have hx : 0 < (i.1:ℝ)^c := by positivity
  obtain ⟨hf,he⟩ := units hn
  rw [rate] at he
  rw [residualAt,score_identity g hn' i.2 _ hg,mul_div_cancel_left₀ _ hx.ne',← he,rawPole]
  field_simp

theorem free_critical_zero :
    ∀ᶠ i in highProbability P, rawPole s c i.1 i.2 0 / criticalRate i.1 =
      reference (rightGaps s 1 c) i.1 i.2 := by
  filter_upwards [raw_units s] with i hi
  obtain ⟨hn,_,_,h⟩ := hi
  have h₀ := h 0
  rw [mul_zero,score_units _ hn] at h₀
  exact mul_left_cancel₀ (units hn).1.ne' h₀.symm

theorem free_critical [IsProbabilityMeasure P] {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let r := criticalRate n
      let Z := reference (rightGaps s 1 c) n w
      (∀ j < n, 0 < gap c 1 (1-s.obs j w)+Z/r) ∧
      ∀ H : ℝ, (∀ j < n, 0 < gap c 1 (1-s.obs j w)+H) → δ ≤ |r*H-Z| →
        δ/4 * |r*H-Z| ≤ (Z-r*H)*(rawPole s c n w H/r) := by
  let g := rightGaps s 1 c
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  filter_upwards [raw_units s,global_loss g hr hδ one_pos] with i hi hl
  obtain ⟨hn,hg,hp,hraw⟩ := hi
  intro n w r Z
  have hn' : 0 < n := by change 1 < n at hn;omega
  have hx : 0 < (n:ℝ)^c := by positivity
  obtain ⟨hf,he⟩ := units hn
  rw [rate] at he
  have he' : factor n*(n:ℝ)^c = r := he
  have hr' : 0 < r := he' ▸ mul_pos hf hx
  have h0 : allowed g n w 0 := fun j _ ↦ by
    rw [add_zero]
    exact mul_pos hr' (hp j)
  have hZ : allowed g n w Z := hl.1
  constructor
  · intro j hj
    rw [← hg j]
    apply pos_of_mul_pos_right _ hr'.le
    rw [mul_add,mul_div_cancel₀ _ hr'.ne']
    exact hZ j hj
  intro H hH hd
  let x := (n:ℝ)^c*H
  let y := Z/factor n
  have hx' : x ∈ FKMLJoint.region c 1 g n w := by
    intro j hj
    change 0 < Edge.scale 1 (1/c) n * (rightGaps s 1 c).obs j w + (n:ℝ)^c*H
    rw [rate,← mul_add,hg j]
    exact mul_pos hx (hH j hj)
  have hy : factor n*y = Z := mul_div_cancel₀ _ hf.ne'
  have hxe : factor n*x = r*H := by unfold x; rw [← mul_assoc,he']
  have hfit : allowed g n w (r*H) := by
    rw [← hxe]
    exact (convert_allowed g hn w x).mpr hx'
  have htan := FKMLCritical.tangent g hn h0 hx' (y:=y) (by rwa [hy])
  have heq : residualAt g n w x = factor n * (rawPole s c n w H/r) := hraw H
  rw [hy,hxe,heq,← mul_assoc,mul_comm (y-x),mul_sub,hy,hxe] at htan
  exact (hl.2.2 _ hfit hd).trans htan

end Asymptotics.FKMLContact
