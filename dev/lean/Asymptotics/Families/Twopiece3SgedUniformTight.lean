module
public import Asymptotics.Families.Twopiece3SgedUniformRate
public import Asymptotics.Families.Twopiece3SgedUniformEndpoints
public import Asymptotics.Families.Twopiece2MovingUniformGeometry

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3SgedUniformTight
open Threshold UnivariateML.TwoPiece2SGED Twopiece3SgedUniformEndpoints

noncomputable def coordinates (n : ℕ) (a b c W v w : ℝ) :=
  ((n:ℝ)*(c-w*W-a),(n:ℝ)*(c+(1-w)*W-b),(n:ℝ)/v)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Joint n-rate tightness of the actual physical endpoints and inverse
shape for every competitive finite fit, uniformly over all width
ratios. Held mean and held skew are just restricted subsets of this
event. No width or join stationarity hypothesis is imposed. -/
theorem competitive_coordinates_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ K>0, ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧
        0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a) ∧
        K<‖coordinates n a b c W v w‖}<η := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B0,hB0,hshape⟩ := Twopiece3SgedUniformRate.reciprocal_shape_tight hab s e he
  let B := max 1 B0
  have hB : 1≤B := le_max_left _ _
  have hBp : 0<B := zero_lt_one.trans_le hB
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
  have hlim := uniform_joint_limit hab s
  obtain ⟨R,hR,hend⟩ := boundedInProbability_of_limit hlim e he
  let K := max B (endpointBound (b-a) B R)
  have hK : 0<K := hBp.trans_le (le_max_left _ _)
  let N := max (4*R/(b-a)) (max B (B*log (max (8*R/(b-a)) (16*B^2+B)+B)))
  refine ⟨K,hK,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hshape,hend,
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop N)] with n hn hnS hnE hnlarge
  let L := {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧ v≤(n:ℝ)/B0 ∧
    0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a)}
  let H := {ω | R<‖((n:ℝ)*(sampleMin s n ω-a),(n:ℝ)*(b-sampleMax s n ω))‖}
  have hsub : {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧
        0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a) ∧
        K<‖coordinates n a b c W v w‖}⊆L∪H := by
    rintro ω ⟨c,W,v,w,hW,hv,hw,hcomp,hbad⟩
    by_contra! hnot
    have hnl : ω∉L := fun h ↦ hnot (Or.inl h)
    have hnh : ω∉H := fun h ↦ hnot (Or.inr h)
    have hnv : (n:ℝ)/B0<v := by
      by_contra! h
      exact hnl ⟨c,W,v,w,hW,hv,hw,h,hcomp⟩
    have hvp := zero_lt_one.trans_le hv
    have hτ : (n:ℝ)/v≤B := by
      have h := (div_lt_iff₀ hB0).mp hnv
      exact ((div_lt_iff₀ hvp).2 (by simpa only [mul_comm] using h)).le.trans (le_max_right _ _)
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hbound : ‖((n:ℝ)*(sampleMin s n ω-a),(n:ℝ)*(b-sampleMax s n ω))‖≤R := le_of_not_gt hnh
    have hl : (n:ℝ)*(sampleMin s n ω-a)≤R :=
      (le_abs_self _).trans ((norm_fst_le _).trans hbound)
    have hh : (n:ℝ)*(b-sampleMax s n ω)≤R :=
      (le_abs_self _).trans ((norm_snd_le _).trans hbound)
    obtain ⟨_,⟨i,hi⟩,⟨j,hj⟩⟩ := Twopiece2MovingUniformGeometry.extreme_witness s hn ω
    have hL : ∃ i : Fin n,s.obs i ω≤a+R/n := by
      refine ⟨i,?_⟩
      rw [hi]
      have h := (le_div_iff₀' hn').2 hl
      linarith
    have hH : ∃ i : Fin n,b-R/n≤s.obs i ω := by
      refine ⟨j,?_⟩
      rw [hj]
      have h := (le_div_iff₀' hn').2 hh
      linarith
    obtain ⟨hleft,hright⟩ := endpoint_bounds hn (fun i : Fin n ↦ s.obs i ω)
      hab hB hR hW hvp hw hτ hL hH hcomp
      ((le_max_left _ _).trans_lt hnlarge) ((le_max_right _ _).trans hnlarge.le)
    have hnrm : ‖coordinates n a b c W v w‖≤K := by
      unfold coordinates
      simp only [Prod.norm_def,Prod.fst,Prod.snd,Real.norm_eq_abs,abs_mul,
        abs_of_nonneg hn'.le,abs_of_nonneg (div_nonneg hn'.le hvp.le)]
      apply max_le
      · exact hleft.trans (le_max_right _ _)
      · apply max_le
        · exact hright.trans (le_max_right _ _)
        · exact hτ.trans (le_max_left _ _)
    exact (not_lt_of_ge hnrm) hbad
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have h := ENNReal.add_lt_add hnS hnE
  refine h.trans_le ?_
  rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact min_le_left _ _

#print axioms competitive_coordinates_tight
end Asymptotics.Twopiece3SgedUniformTight
