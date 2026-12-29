module

public import Asymptotics.Families.FKMLContactGapDrift
public import Asymptotics.Families.FKMLContactGapFractional
import all Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Families.FKMLJointGainTight
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform drift away from the empirical FKML fractional root, issue #142

Every term in the score difference has the same sign. The nearest
observation alone supplies a lower bound on a bounded clearance window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Edge Asymptotics.Endpoint
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1) {δ B : ℝ}

open Classical in
def empiricalRoot (t : ℝ) (n : ℕ) (w : Ω) :=
  if h : t ∈ Ioo (1/2:ℝ) 1 then fractionalFit s h n w else 0

include ht in
theorem empiricalRoot_eq : empiricalRoot s t = fractionalFit s ht := by
  funext n w
  rw [empiricalRoot,dite_eq_left ht]

include ht in
theorem empirical_meas (n : ℕ) : AEMeasurable (empiricalRoot s t n) P := by
  rw [empiricalRoot_eq s ht]
  exact ae_poleFit _ _ _ n

private theorem term_lower {x z v : ℝ} (hz : 0 < x+z) (hv : 0 < x+v)
    (hB : x+z ≤ B) (hδ : 0 < δ) (hd : δ ≤ |v-z|) :
    δ/(B*(B+δ))*|v-z| ≤ (z-v)*((x+v)⁻¹-(x+z)⁻¹) := by
  have hB' := hz.trans_le hB
  have hh := hδ.trans_le hd
  have he : (z-v)*((x+v)⁻¹-(x+z)⁻¹) = |v-z|/((x+z)*(x+v))*|v-z| := by
    rw [inv_sub_inv hv.ne' hz.ne',show x+z-(x+v)=z-v by ring,
      div_mul_eq_mul_div,← sq,sq_abs]
    field_simp
    ring
  rw [he]
  apply mul_le_mul_of_nonneg_right _ hh.le
  apply le_trans (b:=|v-z|/(B*(B+|v-z|)))
  · rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left hd (sq_nonneg B)]
  exact div_le_div_of_nonneg_left hh.le (mul_pos hz hv)
    (mul_le_mul hB (by linarith [le_abs_self (v-z)]) hv.le hB'.le)

private theorem score_drift {n : ℕ} {x : ℕ → ℝ} {z v : ℝ}
    (ha : 0 < 1/t-1)
    (hz : ∀ j < n, 0 < x j+z) (hv : ∀ j < n, 0 < x j+v)
    {j : ℕ} (hj : j < n) (hB : x j+z ≤ B) (hδ : 0 < δ) (hd : δ ≤ |v-z|) :
    (1/t-1)*δ/(B*(B+δ))*|v-z| ≤
      (z-v)*((1/t-1)*((∑ i ∈ Finset.range n, (x i+v)⁻¹) -
        (∑ i ∈ Finset.range n, (x i+z)⁻¹))) := by
  let f := fun i ↦ (z-v)*((x i+v)⁻¹-(x i+z)⁻¹)
  have hf (i) (hi : i ∈ Finset.range n) : 0 ≤ f i := by
    have hi' := Finset.mem_range.mp hi
    unfold f
    rw [inv_sub_inv (hv i hi').ne' (hz i hi').ne',show x i+z-(x i+v)=z-v by ring,
      ← mul_div_assoc,← sq]
    exact div_nonneg (sq_nonneg _) (mul_pos (hv i hi') (hz i hi')).le
  have hh := (term_lower (hz j hj) (hv j hj) hB hδ hd).trans
    (Finset.single_le_sum (f:=f) hf (Finset.mem_range.mpr hj))
  unfold f at hh
  rw [← Finset.mul_sum,Finset.sum_sub_distrib] at hh
  linear_combination (1/t-1)*hh

variable [IsProbabilityMeasure P]
include ht

omit [IsProbabilityMeasure P] in
theorem empirical_accurate {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (rightGaps s 1 t) i.1 i.2 (empiricalRoot s t i.1 i.2) ε := by
  rw [empiricalRoot_eq s ht]
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  obtain ⟨hf,hs⟩ := poleFit_spec ht' (by constructor <;> norm_num) (rightGaps s 1 t) hi i.2
  exact ⟨hf,by unfold fractionalFit; rw [hs,abs_zero];exact hε⟩

theorem empirical_tight :
    BoundedInProbability P (fun (n : ℕ) w ↦
      (n:ℝ)^t*sampleMin (rightGaps s 1 t) n w + empiricalRoot s t n w) := by
  rw [empiricalRoot_eq s ht]
  apply FKMLJoint.add_tight
  · exact FKMLMixed.min_tight ht (by constructor <;> norm_num) _
  exact boundedInProbability_of_limit ((fractional_limit s ht).continuous_comp
    (continuous_fst.fst))

omit [IsProbabilityMeasure P] in
theorem empirical_drift (hδ : 0 < δ) (hB : 0 < B) :
    ∃ c > (0:ℝ), ∀ᶠ i in highProbability P,
      let n : ℕ := i.1
      let w := i.2
      let r := (n:ℝ)^t
      let Z := empiricalRoot s t n w
      (∀ j < n, 0 < gap t 1 (1-s.obs j w)+Z/r) ∧
      (r*sampleMin (rightGaps s 1 t) n w + Z ≤ B →
        ∀ H : ℝ, (∀ j < n, 0 < gap t 1 (1-s.obs j w)+H) → δ ≤ |r*H-Z| →
          c * |r*H-Z| ≤ (Z-r*H)*(rawPole s t n w H/r)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  refine ⟨(1/t-1)*δ/(B*(B+δ)),by positivity,?_⟩
  rw [empiricalRoot_eq s ht]
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hu hn
  intro n w r Z
  let g := rightGaps s 1 t
  have hr : 0 < r := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hg (j) : g.obs j w = gap t 1 (1-s.obs j w) := by
    simp only [g,w,rightGaps,inside,ite_eq_left (hu j)]
  have hn' : 0 < n := hn
  obtain ⟨hf,hs⟩ := poleFit_spec ⟨ht0,ht.2⟩ (by constructor <;> norm_num) g hn' w
  rw [rate] at hf hs
  have hz (j) (hj : j < n) : 0 < r*g.obs j w + Z := hf j hj
  constructor
  · intro j hj
    apply pos_of_mul_pos_right _ hr.le
    rw [mul_add,mul_div_cancel₀ _ hr.ne',← hg]
    exact hz j hj
  intro hm H hH hd
  have hv (j) (hj : j < n) : 0 < r*g.obs j w + r*H := by
    rw [← mul_add,hg]
    exact mul_pos hr (hH j hj)
  obtain ⟨j,hj,he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn'.ne') (fun j ↦ g.obs j w)
  have hj' : r*g.obs j w + Z ≤ B := by
    rw [← he]
    change r*sampleMin g n w + Z ≤ B at hm
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')] at hm
    exact hm
  have hl := score_drift ha hz hv (Finset.mem_range.mp hj) hj' hδ hd
  have hscore := score_identity g hn' w (r*H) (p:=fun j ↦ 1-s.obs j w) hg
  rw [rate,show (n:ℝ)^t = r from rfl,mul_div_cancel_left₀ _ hr.ne'] at hscore
  unfold rawPole
  rw [← hscore]
  change Edge.score (gapLaw t 1) (1/t) r n (fun j ↦ g.obs j w) Z = 0 at hs
  rw [← sub_zero (Edge.score _ _ _ _ _ _),← hs]
  unfold Edge.score
  rw [sub_sub_sub_cancel_right,← mul_sub]
  exact hl

end Asymptotics.FKMLContact
