module
public import Asymptotics.Families.Twopiece2MovingUniformConfine
public import Asymptotics.Families.Twopiece2MovingUniformWindow
public import Asymptotics.Families.Twopiece2MovingUniformPeel

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformRate
open Threshold

/-- The held-SD, free-location GED estimator escapes faster than n in
shape. Every fit at least as competitive as the uniform trace has
reciprocal df o_P(1/n). -/
theorem competitive_reciprocal_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {a : ℝ} (ha : 0<a) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ m v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) := by
  obtain ⟨V,hV,hlarge⟩ := Twopiece2MovingUniformPeel.large_window_probability hσ sample
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/3
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  obtain ⟨B,hB⟩ := exists_gt (max a (64/e.toReal))
  have haB : a≤B := (le_max_left _ _).trans hB.le
  have hBp : 0<B := ha.trans_le haB
  have hsmall : ENNReal.ofReal (64/B)<e := by
    rw [← ENNReal.ofReal_toReal het]
    apply (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos he.ne' het)).mpr
    exact (div_lt_iff₀ hBp).2 (by
      have h := (div_lt_iff₀ (ENNReal.toReal_pos he.ne' het)).mp ((le_max_right _ _).trans_lt hB)
      nlinarith)
  let L (n : ℕ) := {w | ∃ m : ℝ, ∃ v∈Icc (1:ℝ) V,
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  let C (n : ℕ) := {w | ∃ m v : ℝ, (n:ℝ)/B≤v ∧ v≤(n:ℝ)/a ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  let H (n : ℕ) := {w | ∃ m v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  have hL : Tendsto (fun n ↦ P (L n)) atTop (𝓝 0) :=
    Twopiece2MovingUniformConfine.competitive_finite_shape_probability hσ V sample
  have hC : Tendsto (fun n ↦ P (C n)) atTop (𝓝 0) :=
    Twopiece2MovingUniformWindow.competitive_window_probability ha haB hσ sample
  filter_upwards [eventually_gt_atTop (0:ℕ),hL.eventually (Iio_mem_nhds he),
    hC.eventually (Iio_mem_nhds he)] with n hn hnL hnC
  have hsub : {w | ∃ m v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}⊆ (L n ∪ C n)∪H n := by
    rintro w ⟨m,v,hv,hv',hcomp⟩
    by_cases h : v≤V
    · exact Or.inl (Or.inl ⟨m,v,⟨hv,h⟩,hcomp⟩)
    · by_cases ht : v≤(n:ℝ)/B
      · exact Or.inr ⟨m,v,le_of_not_ge h,ht,hcomp⟩
      · exact Or.inl (Or.inr ⟨m,v,le_of_not_ge ht,hv',hcomp⟩)
  have hH : P (H n)<e := (hlarge B hBp n hn).trans_lt hsmall
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have hh : P (L n ∪ C n)<e+e :=
    (measure_union_le _ _).trans_lt (ENNReal.add_lt_add hnL hnC)
  have hsum : P (L n∪C n)+P (H n)<e+e+e :=
    ENNReal.add_lt_add hh hH
  refine hsum.trans_le ?_
  have heq : e+e+e=min η 1 := by
    rw [← two_mul,← add_one_mul,show (2:ℝ≥0∞)+1=3 by norm_num]
    exact ENNReal.mul_div_cancel (by norm_num) (by norm_num)
  rw [heq]
  exact min_le_left _ _

end Asymptotics.Twopiece2MovingUniformRate
