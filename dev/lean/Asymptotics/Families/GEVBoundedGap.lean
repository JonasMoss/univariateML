module

public import Asymptotics.Families.GEVNegativeMajorant
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false
public section
open Set Filter Topology

namespace Asymptotics.GEVRegular

/-- A bounded-below C² floor: constant below zero, a polynomial bridge
on [0,1], and the original gap above one. Unlike the light-edge floor,
it never grows at a negative competitor gap. -/
@[expose] noncomputable def unitFloor (t : ℝ) : ℝ :=
  if t≤0 then 1/2 else if t≤1 then 1/2+t^3-t^4/2 else t

@[expose] noncomputable def unitFloorD (t : ℝ) : ℝ :=
  if t≤0 then 0 else if t≤1 then 3*t^2-2*t^3 else 1

@[expose] noncomputable def unitFloorDD (t : ℝ) : ℝ :=
  if t≤0 then 0 else if t≤1 then 6*t-6*t^2 else 0

/-- Glue derivatives at a single cut, using one-sided neighborhoods. -/
private theorem hasDerivAt_join {f g : ℝ→ℝ} {c x D : ℝ}
    (hf : HasDerivAt f D x) (hg : HasDerivAt g D x) (he : f c=g c) :
    HasDerivAt (fun t ↦ if t≤c then f t else g t) D x := by
  rcases lt_trichotomy x c with h|rfl|h
  · apply hf.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds h] with t ht
    simp [ht.le]
  · rw [← hasDerivWithinAt_univ,← Iic_union_Ici (a:=x)]
    apply HasDerivWithinAt.union
    · apply hf.hasDerivWithinAt.congr
      · intro t ht
        simp [show t ≤ x from ht]
      · simp
    · apply hg.hasDerivWithinAt.congr
      · intro t ht
        rcases eq_or_lt_of_le ht with rfl|ht
        · simp [he]
        · simp [not_le.mpr ht]
      · simp [he]
  · apply hg.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds h] with t ht
    simp [not_le.mpr ht]

theorem unitFloor_hasDerivAt (t : ℝ) :
    HasDerivAt unitFloor (unitFloorD t) t := by
  let f : ℝ→ℝ := fun z ↦ 1/2+z^3-z^4/2
  have hf (x : ℝ) : HasDerivAt f (3*x^2-2*x^3) x := by
    convert (((hasDerivAt_id x).pow 3).const_add (1/2)).sub
      (((hasDerivAt_id x).pow 4).div_const 2) using 1
    · rfl
    · simp; ring
  rcases lt_trichotomy t 0 with ht|rfl|ht
  · have he : (fun _ : ℝ ↦ (1/2:ℝ))=ᶠ[𝓝 t] unitFloor := by
      filter_upwards [Iio_mem_nhds ht] with z hz
      simp [unitFloor,hz.le]
    simpa [unitFloorD,ht.le] using (hasDerivAt_const t (1/2:ℝ)).congr_of_eventuallyEq he.symm
  · have h₁ : HasDerivAt f 0 0 := by simpa using hf 0
    have h := hasDerivAt_join (c:=0) (hasDerivAt_const (0:ℝ) (1/2:ℝ)) h₁ (by norm_num [f])
    have he : (fun z : ℝ ↦ if z≤0 then 1/2 else f z)=ᶠ[𝓝 0] unitFloor := by
      filter_upwards [Iio_mem_nhds (by norm_num : (0:ℝ)<1)] with z hz
      simp [unitFloor,f,hz.le]
    simpa [unitFloorD] using h.congr_of_eventuallyEq he.symm
  · rcases lt_trichotomy t 1 with h|rfl|h
    · have he : f =ᶠ[𝓝 t] unitFloor := by
        filter_upwards [Ioi_mem_nhds ht,Iio_mem_nhds h] with z hz hz'
        simp [unitFloor,f,not_le.mpr hz,hz'.le]
      simpa [unitFloorD,not_le.mpr ht,h.le] using (hf t).congr_of_eventuallyEq he.symm
    · have h₁ : HasDerivAt f 1 1 := by convert hf 1 using 1 <;> norm_num
      have h := hasDerivAt_join (c:=1) h₁ (hasDerivAt_id (1:ℝ)) (by norm_num [f])
      have he : (fun z : ℝ ↦ if z≤1 then f z else id z)=ᶠ[𝓝 1] unitFloor := by
        filter_upwards [Ioi_mem_nhds (by norm_num : (0:ℝ)<1)] with z hz
        simp [unitFloor,f,not_le.mpr hz]
      rw [show unitFloorD 1=1 by norm_num [unitFloorD]]
      exact h.congr_of_eventuallyEq he.symm
    · have he : id =ᶠ[𝓝 t] unitFloor := by
        filter_upwards [Ioi_mem_nhds h] with z hz
        simp [unitFloor,not_le.mpr hz,not_le.mpr (zero_lt_one.trans hz)]
      simpa [unitFloorD,not_le.mpr ht,not_le.mpr h] using (hasDerivAt_id t).congr_of_eventuallyEq he.symm

theorem unitFloorD_hasDerivAt (t : ℝ) :
    HasDerivAt unitFloorD (unitFloorDD t) t := by
  let f : ℝ→ℝ := fun z ↦ 3*z^2-2*z^3
  have hf (x : ℝ) : HasDerivAt f (6*x-6*x^2) x := by
    convert (((hasDerivAt_id x).pow 2).const_mul 3).sub
      (((hasDerivAt_id x).pow 3).const_mul 2) using 1
    · rfl
    · simp; ring
  rcases lt_trichotomy t 0 with ht|rfl|ht
  · have he : (fun _ : ℝ ↦ (0:ℝ))=ᶠ[𝓝 t] unitFloorD := by
      filter_upwards [Iio_mem_nhds ht] with z hz
      simp [unitFloorD,hz.le]
    simpa [unitFloorDD,ht.le] using (hasDerivAt_const t (0:ℝ)).congr_of_eventuallyEq he.symm
  · have h₁ : HasDerivAt f 0 0 := by simpa using hf 0
    have h := hasDerivAt_join (c:=0) (hasDerivAt_const (0:ℝ) (0:ℝ)) h₁ (by norm_num [f])
    have he : (fun z : ℝ ↦ if z≤0 then 0 else f z)=ᶠ[𝓝 0] unitFloorD := by
      filter_upwards [Iio_mem_nhds (by norm_num : (0:ℝ)<1)] with z hz
      simp [unitFloorD,f,hz.le]
    simpa [unitFloorDD] using h.congr_of_eventuallyEq he.symm
  · rcases lt_trichotomy t 1 with h|rfl|h
    · have he : f =ᶠ[𝓝 t] unitFloorD := by
        filter_upwards [Ioi_mem_nhds ht,Iio_mem_nhds h] with z hz hz'
        simp [unitFloorD,f,not_le.mpr hz,hz'.le]
      simpa [unitFloorDD,not_le.mpr ht,h.le] using (hf t).congr_of_eventuallyEq he.symm
    · have h₁ : HasDerivAt f 0 1 := by convert hf 1 using 1 <;> norm_num
      have h := hasDerivAt_join (c:=1) h₁ (hasDerivAt_const (1:ℝ) (1:ℝ)) (by norm_num [f])
      have he : (fun z : ℝ ↦ if z≤1 then f z else 1)=ᶠ[𝓝 1] unitFloorD := by
        filter_upwards [Ioi_mem_nhds (by norm_num : (0:ℝ)<1)] with z hz
        simp [unitFloorD,f,not_le.mpr hz]
      simpa [unitFloorDD] using h.congr_of_eventuallyEq he.symm
    · have he : (fun _ : ℝ ↦ (1:ℝ))=ᶠ[𝓝 t] unitFloorD := by
        filter_upwards [Ioi_mem_nhds h] with z hz
        simp [unitFloorD,not_le.mpr hz,not_le.mpr (zero_lt_one.trans hz)]
      simpa [unitFloorDD,not_le.mpr ht,not_le.mpr h] using
        (hasDerivAt_const t (1:ℝ)).congr_of_eventuallyEq he.symm

theorem unitFloor_bounds (t : ℝ) :
    1/2≤unitFloor t ∧ unitFloor t≤max 1 t ∧ t≤unitFloor t := by
  by_cases h : t≤0
  · rw [unitFloor,if_pos h,max_eq_left (h.trans (by norm_num))]
    exact ⟨le_rfl,by norm_num,h.trans (by norm_num)⟩
  by_cases h' : t≤1
  · have h0 := lt_of_not_ge h
    have ht2 : 0≤t^2 := sq_nonneg _
    have ht3 : 0≤t^3 := by positivity
    have ht4 : 0≤t^4 := by positivity
    have h3 : t^4≤t^3 := by nlinarith [mul_nonneg ht3 (sub_nonneg.mpr h')]
    have h2 : t^3≤t^2 := by nlinarith [mul_nonneg ht2 (sub_nonneg.mpr h')]
    have h1 : t^2≤1 := by nlinarith
    have hd : 0≤(1-t)^3*(1+t) := by positivity
    have hh : 0≤(1-t)^3*(1+t)/2 := by positivity
    have hh' : 0≤(1-t)^3*(1+t)/2 := hh
    rw [unitFloor,if_neg h,if_pos h',max_eq_left h']
    refine ⟨by linarith,?_,?_⟩
    · nlinarith [sq_nonneg (1-t^2),h2]
    · nlinarith [hh']
  · have ht := lt_of_not_ge h'
    simp [unitFloor,h,h',max_eq_right ht.le]
    linarith

theorem unitFloorD_bound (t : ℝ) : |unitFloorD t|≤1 := by
  by_cases h : t≤0
  · simp [unitFloorD,h]
  by_cases h' : t≤1
  · have ht := lt_of_not_ge h
    rw [unitFloorD,if_neg h,if_pos h',abs_le]
    constructor
    · nlinarith [mul_nonneg (sq_nonneg t) (show 0≤3-2*t by linarith)]
    · nlinarith [mul_nonneg (sq_nonneg (1-t)) (show 0≤1+2*t by linarith)]
  · simp [unitFloorD,h,h']

theorem unitFloorDD_bound (t : ℝ) : |unitFloorDD t|≤6 := by
  by_cases h : t≤0
  · simp [unitFloorDD,h]
  by_cases h' : t≤1
  · have ht := lt_of_not_ge h
    rw [unitFloorDD,if_neg h,if_pos h',abs_le]
    constructor <;> nlinarith
  · simp [unitFloorDD,h,h']

@[expose] noncomputable def boundedGap (c y : ℝ) : ℝ := c*unitFloor (y/c)
@[expose] noncomputable def boundedGapD (c y : ℝ) : ℝ := unitFloorD (y/c)
@[expose] noncomputable def boundedGapDD (c y : ℝ) : ℝ := unitFloorDD (y/c)/c

theorem boundedGap_hasDerivAt {c : ℝ} (hc : 0<c) (y : ℝ) :
    HasDerivAt (boundedGap c) (boundedGapD c y) y := by
  have H := ((unitFloor_hasDerivAt (y/c)).comp y ((hasDerivAt_id y).div_const c)).const_mul c
  convert H using 1
  · rfl
  · unfold boundedGapD
    simp
    field_simp

theorem boundedGapD_hasDerivAt {c : ℝ} (hc : 0<c) (y : ℝ) :
    HasDerivAt (boundedGapD c) (boundedGapDD c y) y := by
  convert (unitFloorD_hasDerivAt (y/c)).comp y ((hasDerivAt_id y).div_const c) using 1
  · rfl
  · simp [boundedGapDD,div_eq_mul_inv]

theorem boundedGap_bounds {c : ℝ} (hc : 0<c) (y : ℝ) :
    c/2≤boundedGap c y ∧ boundedGap c y≤max c y ∧ y≤boundedGap c y := by
  obtain ⟨h₁,h₂,h₃⟩ := unitFloor_bounds (y/c)
  have he : c*(y/c)=y := by field_simp
  have hmax : c*max 1 (y/c)=max c y := by rw [mul_max_of_nonneg _ _ hc.le,mul_one,he]
  unfold boundedGap
  refine ⟨?_,?_,?_⟩
  · linarith [mul_le_mul_of_nonneg_left h₁ hc.le]
  · rw [← hmax]
    exact mul_le_mul_of_nonneg_left h₂ hc.le
  · have hh := mul_le_mul_of_nonneg_left h₃ hc.le
    rw [he] at hh
    exact hh

theorem boundedGap_eq {c y : ℝ} (hc : 0<c) (hy : c≤y) :
    boundedGap c y=y := by
  have h : 1≤y/c := (le_div_iff₀ hc).mpr (by simpa using hy)
  rcases eq_or_lt_of_le h with he|he
  · unfold boundedGap
    rw [← he,unitFloor]
    norm_num
    have h' := (eq_div_iff hc.ne').mp he
    linarith
  · unfold boundedGap unitFloor
    rw [if_neg (not_le.mpr (zero_lt_one.trans he)),if_neg (not_le.mpr he)]
    field_simp

theorem boundedGapD_bound (c y : ℝ) : |boundedGapD c y|≤1 :=
  unitFloorD_bound _

theorem boundedGapDD_bound {c : ℝ} (hc : 0<c) (y : ℝ) :
    |boundedGapDD c y|≤6/c := by
  rw [boundedGapDD,abs_div,abs_of_pos hc]
  exact div_le_div_of_nonneg_right (unitFloorDD_bound _) hc.le

end Asymptotics.GEVRegular
end
