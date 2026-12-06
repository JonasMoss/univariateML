module
public import Asymptotics.Families.Twopiece3FreeUniformProfile
public import Asymptotics.Families.Twopiece3FreeUniformSidePeel
public import Asymptotics.Families.Twopiece3FreeUniformShift
public import Asymptotics.Families.Twopiece3FreeUniformConfine
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3FreeUniformRate
open Threshold Twopiece2MovingUniformPeel Twopiece3FreeUniformShift
open UnivariateML.TwoPieceGED

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

/-- Large reciprocal-shape windows are uniformly excluded for arbitrary
positive widths and arbitrary locations. -/
theorem large_window_probability (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∃ V≥20, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ m b v : ℝ, 0<b ∧ V≤v ∧ v≤(n:ℝ)/B ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}
        ≤ENNReal.ofReal (64000/B) := by
  obtain ⟨V,hV,hnegl⟩ := central_negligible
  refine ⟨V,hV,fun B hB n hn ↦ ?_⟩
  let Bad (r : Bool) := {w | ∃ v : ℝ, 20≤v ∧ v≤(n:ℝ)/B ∧ sideSum r s n v w<21/50*((n:ℝ)/v)}
  have hbad (r : Bool) : P (Bad r)≤ENNReal.ofReal (32000/B) :=
    Twopiece3FreeUniformSidePeel.fine_relative_lower r hρ s hn hB
  have hunion : P (Bad false∪Bad true)≤ENNReal.ofReal (64000/B) := by
    refine (measure_union_le _ _).trans ((add_le_add (hbad false) (hbad true)).trans_eq ?_)
    rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
    congr 1
    ring
  refine (measure_mono_ae ?_).trans hunion
  have hobs (i : ℕ) : ∀ᵐ w ∂P, s.obs i w∈Ioo (μ-ρ) (μ+ρ) :=
    ((s.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-ρ) (μ+ρ)))).mpr
      (Twopiece2HeldUniformPeel.uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨m,b,v,hb,hv,hvB,hcomp⟩
  by_contra! hnot
  have hVv : 20≤v := hV.trans hv
  have hv1 : 1≤v := (by norm_num : (1:ℝ)≤20).trans hVv
  have hvp : 0<v := zero_lt_one.trans_le hv1
  let x : Fin n → ℝ := fun i ↦ s.obs i w
  have hside (r : Bool) : 21/50*((n:ℝ)/v)≤∑ i,(sideRadial r μ ρ (x i))^v := by
    have h : w∉Bad r := by
      cases r
      · exact fun hm ↦ hnot (Or.inl hm)
      · exact fun hm ↦ hnot (Or.inr hm)
    dsimp [x]
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sideRadial r μ ρ (s.obs i w))^v)]
    by_contra! hl
    exact h ⟨v,hVv,hvB,hl⟩
  have hcentral : (n:ℝ)*(9/10:ℝ)^v≤1/50*((n:ℝ)/v) := by
    have hh := mul_le_mul_of_nonneg_right (hnegl v hv) (div_nonneg (Nat.cast_nonneg n) hvp.le)
    convert hh using 1
    field_simp [hvp.ne']
  have htrunc (r : Bool) : 2/5*((n:ℝ)/v)≤∑ i,trunc r μ ρ v (x i) := by
    have hh := (hside r).trans (trunc_sum_bound x hρ hvp r)
    linarith only [hh,hcentral]
  have hlow := all_location_lower hn x hρ hv1 (fun i ↦ hw i) htrunc m
  have hne : ∃ i,x i≠m := by
    by_contra! h
    have hz : (∑ i,(|x i-m|/ρ)^v)=0 := by simp [h,zero_rpow hvp.ne']
    rw [hz] at hlow
    exact (not_lt_of_ge (by positivity : 0≤3/4*((n:ℝ)/v))) hlow
  obtain ⟨_,_,hmax⟩ := freeSdProfile_scales hn hvp hne
  have hcomp' : 0≤freeSdProfile x (v,m)+(n:ℝ)*log (2*ρ) := by
    have h := hmax b hb
    linarith only [hcomp,h]
  exact (not_lt_of_ge hlow.le) (Twopiece3FreeUniformProfile.competitive_power_bound hn x hρ hvp hne hcomp')

/-- n/shape is stochastically bounded for every competitive positive-width
finite fit, without any assumed localization of the location or scale. -/
theorem reciprocal_shape_tight (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∀ η : ℝ≥0∞, 0<η → ∃ B>0, ∀ᶠ n : ℕ in atTop,
      P {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧ v≤(n:ℝ)/B ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}<η := by
  obtain ⟨V,hV,hlarge⟩ := large_window_probability hρ s
  have hV1 : 1≤V := (by norm_num : (1:ℝ)≤20).trans hV
  have hfinite := Twopiece3FreeUniformConfine.finite_shape_probability hρ hV1 s
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  obtain ⟨B,hB⟩ := exists_gt (64000/e.toReal)
  have hBp : 0<B := (by positivity : 0≤64000/e.toReal).trans_lt hB
  have hsmall : ENNReal.ofReal (64000/B)<e := by
    rw [← ENNReal.ofReal_toReal het]
    apply (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos he.ne' het)).2
    exact (div_lt_iff₀ hBp).2 (by
      have h := (div_lt_iff₀ (ENNReal.toReal_pos he.ne' het)).mp hB
      nlinarith)
  refine ⟨B,hBp,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hfinite.eventually (Iio_mem_nhds he)] with n hn hnF
  let L := {w | ∃ m b v : ℝ, 0<b ∧ v∈Icc (1:ℝ) V ∧
      0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}
  let H := {w | ∃ m b v : ℝ, 0<b ∧ V≤v ∧ v≤(n:ℝ)/B ∧
      0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}
  have hsub : {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧ v≤(n:ℝ)/B ∧
      0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}⊆L∪H := by
    rintro w ⟨m,b,v,hb,hv,hvB,hc⟩
    by_cases h : v≤V
    · exact Or.inl ⟨m,b,v,hb,⟨hv,h⟩,hc⟩
    · exact Or.inr ⟨m,b,v,hb,le_of_not_ge h,hvB,hc⟩
  have hh : P H<e := (hlarge B hBp n hn).trans_lt hsmall
  have hsum : P L+P H<e+e := ENNReal.add_lt_add hnF hh
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt (hsum.trans_le ?_))
  rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact min_le_left _ _

#print axioms reciprocal_shape_tight
end Asymptotics.Twopiece3FreeUniformRate
