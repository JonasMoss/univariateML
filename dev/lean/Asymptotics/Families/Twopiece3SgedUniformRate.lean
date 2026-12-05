module
public import Asymptotics.Families.Twopiece3UniformPopulation
public import Asymptotics.Families.Twopiece3SgedUniformLayer

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3SgedUniformRate
open Threshold Twopiece3SgedUniformChart Twopiece3SgedUniformLayer Twopiece3UniformCounts
open UnivariateML.TwoPiece2SGED

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A single probability bound confines the inverse-shape coordinate
for all positive width ratios, joins, and total widths, even for
non-profiled fits. In particular it applies to any of the four
reported SGED uniform slices. -/
theorem reciprocal_shape_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ C>0, ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧ v≤(n:ℝ)/C ∧
        0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a)}<η := by
  let _ := uniformLaw_probability hab
  obtain ⟨r,hr,hgap⟩ := Twopiece3UniformPopulation.uniform_relative_gap
  have hsqrt : sqrt r < (1:ℝ) := by simpa only [sqrt_one] using sqrt_lt_sqrt hr.1.le hr.2
  obtain ⟨δ,hδ,hδ'⟩ := exists_between hsqrt
  have hδp : 0<δ := (sqrt_nonneg r).trans_lt hδ
  have hδ2 : r<δ^2 := by
    have h := pow_lt_pow_left₀ hδ (sqrt_nonneg r) (by norm_num : (2:ℕ)≠0)
    rwa [sq_sqrt hr.1.le] at h
  have hδmem : δ∈Ioo (0:ℝ) 1 := ⟨hδp,hδ'⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  let A := 1/(1-δ)^3
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨B,hB⟩ := exists_gt (A/e.toReal)
  have hBp : 0<B := (by positivity : 0≤A/e.toReal).trans_lt hB
  have hsmall : ENNReal.ofReal (A/B)<e := by
    rw [← ENNReal.ofReal_toReal het]
    apply (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos he.ne' het)).2
    exact (div_lt_iff₀ hBp).2 (by
      have h := (div_lt_iff₀ (ENNReal.toReal_pos he.ne' het)).mp hB
      nlinarith)
  let C := 8*B/(δ^2-r)
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let Bad (side : Bool) := {ω | ∃ u∈Icc (0:ℝ) 1,
    count s n (edge side a b u) ω<δ^2*(n:ℝ)*u-B}
  have hbad (side : Bool) : P (Bad side)<e :=
    (edge_count_uniform_general hab s hn hBp hδmem side).trans_lt hsmall
  have hsub : {ω | ∃ c W v w : ℝ, 0<W ∧ 1≤v ∧ w∈Ioo (0:ℝ) 1 ∧ v≤(n:ℝ)/C ∧
        0≤freeShapeLogLik (fun i : Fin n ↦ s.obs i ω) w v c W+(n:ℝ)*log (b-a)}
      ⊆Bad false∪Bad true := by
    rintro ω ⟨c,W,v,w,hW,hv,hw,hvC,hcomp⟩
    by_contra! hnot
    have hct (side : Bool) (u : ℝ) (hu : u∈Icc (0:ℝ) 1) :
        δ^2*(n:ℝ)*u-B≤finiteCount (fun i : Fin n ↦ s.obs i ω) (edge side a b u) := by
      have hnB : ω∉Bad side := by
        cases side
        · exact fun h ↦ hnot (Or.inl h)
        · exact fun h ↦ hnot (Or.inr h)
      unfold finiteCount
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (edge side a b u).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      change _≤count s n (edge side a b u) ω
      by_contra! h
      exact hnB ⟨u,hu,h⟩
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    let y : Fin n → ℝ := fun i ↦ distance w (x i-c)
    have hlow := all_ratio_power_lower x (c:=c) hab hw hv (sq_nonneg δ) hct
    change (δ^2*(n:ℝ))/(v+1)-2*B≤∑ i,(y i/(b-a))^v at hlow
    have hvp := zero_lt_one.trans_le hv
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hlarge : C/2≤(n:ℝ)/(v+1) := by
      have h := (le_div_iff₀ hC).mp hvC
      apply (le_div_iff₀ (by positivity : 0<v+1)).2
      nlinarith only [h,mul_le_mul_of_nonneg_left hv hC.le]
    have hmargin : 2*B<(δ^2-r)*((n:ℝ)/(v+1)) := by
      have h := mul_le_mul_of_nonneg_left hlarge (sub_nonneg.mpr hδ2.le)
      have he : (δ^2-r)*(C/2)=4*B := by dsimp [C]; field_simp [sub_ne_zero.mpr hδ2.ne']; ring
      rw [he] at h
      linarith
    have hstrong : r*((n:ℝ)/(v+1))<∑ i,(y i/(b-a))^v := by
      rw [mul_div_assoc] at hlow
      linarith only [hmargin,hlow]
    have hy (i : Fin n) : 0≤y i := by
      dsimp [y,distance]
      exact add_nonneg (div_nonneg (le_max_right _ _) hw.1.le)
        (div_nonneg (le_max_right _ _) (sub_nonneg.mpr hw.2.le))
    have hne : ∃ i,y i≠0 := by
      by_contra! h
      have hz : (∑ i,(y i/(b-a))^v)=0 := by simp [h,zero_rpow hvp.ne']
      rw [hz] at hstrong
      exact (not_lt_of_ge (mul_nonneg hr.1.le (by positivity) : 0≤r*((n:ℝ)/(v+1)))) hstrong
    have hc : 0≤UnivariateML.TwoPieceGED.kernelLogLik v y 0 W+(n:ℝ)*log (2*(b-a)) := by
      rw [log_mul (by norm_num : (2:ℝ)≠0) (sub_ne_zero.mpr hab.ne')]
      rw [as_ged_eq x hvp hw hW] at hcomp
      linarith only [hcomp]
    have hupper := Twopiece3UniformPopulation.competitive_relative_upper hn y (sub_pos.mpr hab) hW hvp hne hc
    unfold Twopiece3FreeUniformProfile.powerSum at hupper
    simp only [sub_zero,abs_of_nonneg (hy _)] at hupper
    have hu := hupper.trans (mul_le_mul_of_nonneg_right (hgap v hv) (by positivity : 0≤(n:ℝ)/(v+1)))
    exact (not_lt_of_ge hu) hstrong
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have hh := ENNReal.add_lt_add (hbad false) (hbad true)
  refine hh.trans_le ?_
  rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact min_le_left _ _

#print axioms reciprocal_shape_tight
end Asymptotics.Twopiece3SgedUniformRate
