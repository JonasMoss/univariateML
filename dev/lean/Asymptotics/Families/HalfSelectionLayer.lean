module
public import Asymptotics.Families.HalfNormalSelectionMargin
public import Asymptotics.Families.HalfEdgeCountLower

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfSelectionLayer
open HalfNormalSelectionMargin
open UnivariateML.SkewLSGaussian (Φ φ cdf_hasDerivAt phi_pos)
open Singular.SkewNormal (phi_continuous)
open Twopiece3UniformCounts

noncomputable def derivativeMark (d a x : ℝ) :=
  (1+defect d a x/2)*φ ((x-d)/a)/a

theorem derivativeMark_cont (d a : ℝ) : Continuous (derivativeMark d a) := by
  unfold derivativeMark
  exact (((defect_cont d a).div_const 2).const_add 1 |>.mul
    (phi_continuous.comp (by fun_prop))).div_const _

theorem derivativeMark_nonneg {d a : ℝ} (ha : 0<a) (x : ℝ) : 0≤derivativeMark d a x := by
  unfold derivativeMark
  positivity [(defect_bounds d a x).1,phi_pos ((x-d)/a)]

theorem mark_deriv (d a x : ℝ) : HasDerivAt (mark d a) (-derivativeMark d a x) x := by
  have hu := ((hasDerivAt_id x).sub_const d).div_const a
  have hd := ((cdf_hasDerivAt ((x-d)/a)).comp x hu).const_sub 1
  have h := hd.add ((hd.pow 2).div_const 4)
  convert h using 1
  · rfl
  · simp only [derivativeMark,defect,Function.comp_apply,id_eq]
    ring

noncomputable def finiteCount {n : ℕ} (x : Fin n→ℝ) (y : ℝ) :=
  ∑ i,(Iic y).indicator (fun _ ↦ (1:ℝ)) (x i)

theorem count_mono_integrable {n : ℕ} (x : Fin n→ℝ) {g : ℝ→ℝ} (hg : Continuous g) (D : ℝ) :
    IntervalIntegrable (fun y ↦ finiteCount x y*g y) volume 0 D := by
  have hi (i : Fin n) : IntervalIntegrable (fun y ↦ (Ici (x i)).indicator g y) volume 0 D :=
    ⟨(hg.intervalIntegrable (μ:=volume) 0 D).1.indicator measurableSet_Ici,(hg.intervalIntegrable (μ:=volume) 0 D).2.indicator measurableSet_Ici⟩
  have he : (fun y ↦ finiteCount x y*g y)=(fun y ↦ ∑ i,(Ici (x i)).indicator g y) := by
    funext y
    unfold finiteCount
    rw [Finset.sum_mul]
    apply Finset.sum_congr rfl
    intro i hi
    by_cases h : x i≤y <;> simp [h]
  rw [he]
  exact ⟨integrable_finsetSum _ (fun i _ ↦ (hi i).1),integrable_finsetSum _ (fun i _ ↦ (hi i).2)⟩

/-- Integrate the cumulative count bound against a decreasing
mark's derivative. The same allowance applies to every monotone
mark, so no grid of skew/width ratios is needed. -/
theorem decreasing_mark_lower {n : ℕ} (x : Fin n→ℝ) (hx : ∀ i,0<x i)
    {f g : ℝ→ℝ} (hf : Continuous f) (hg : Continuous g)
    (hder : ∀ y,HasDerivAt f (-g y) y) (hfn : ∀ y,0≤f y) (hgn : ∀ y,0≤g y)
    {D C B : ℝ} (hD : 0<D)
    (hc : ∀ y∈Ioc (0:ℝ) D,C*y-B≤finiteCount x y) :
    C*(∫ y in 0..D,f y)-B*f 0≤∑ i,f (x i) := by
  have hi (u v : ℝ) : IntervalIntegrable g volume u v := hg.intervalIntegrable _ _
  have hInt (u v : ℝ) : (∫ y in u..v,g y)=f u-f v := by
    have H := intervalIntegral.integral_eq_sub_of_hasDerivAt
      (a:=u) (b:=v) (f:=f) (f':=fun y ↦ -g y) (fun y _ ↦ hder y) (hi u v).neg
    rw [intervalIntegral.integral_neg] at H
    linarith
  have hpoint (i : Fin n) :
      f D*(Iic D).indicator (fun _ ↦ (1:ℝ)) (x i)+
        (∫ y in 0..D,(Ici (x i)).indicator g y)≤f (x i) := by
    by_cases h : x i≤D
    · have he : (∫ y in 0..D,(Ici (x i)).indicator g y)=∫ y in x i..D,g y := by
        rw [intervalIntegral.integral_of_le hD.le,intervalIntegral.integral_of_le h,
          integral_indicator measurableSet_Ici,Measure.restrict_restrict measurableSet_Ici]
        have hset : Ici (x i)∩Ioc 0 D=Icc (x i) D := by
          ext y
          simp only [mem_inter_iff,mem_Ici,mem_Ioc,mem_Icc]
          constructor
          · rintro ⟨hy,_,hy'⟩; exact ⟨hy,hy'⟩
          · rintro ⟨hy,hy'⟩; exact ⟨hy,(hx i).trans_le hy,hy'⟩
        rw [hset,integral_Icc_eq_integral_Ioc]
      rw [he,hInt,indicator_of_mem h]
      linarith
    · have he : (∫ y in 0..D,(Ici (x i)).indicator g y)=0 := by
        rw [intervalIntegral.integral_of_le hD.le,integral_indicator measurableSet_Ici,Measure.restrict_restrict measurableSet_Ici]
        have hset : Ici (x i)∩Ioc 0 D=∅ := by
          apply eq_empty_iff_forall_notMem.mpr
          intro y hy
          exact h (hy.1.trans hy.2.2)
        rw [hset,setIntegral_empty]
      rw [he,indicator_of_notMem h,mul_zero,add_zero]
      exact hfn _
  have hsum := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hpoint i)
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← intervalIntegral.integral_finsetSum] at hsum
  · have he : (fun y ↦ ∑ i,(Ici (x i)).indicator g y)=(fun y ↦ finiteCount x y*g y) := by
      funext y
      unfold finiteCount
      rw [Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro i hi
      by_cases h : x i≤y <;> simp [h]
    rw [he] at hsum
    change f D*finiteCount x D+(∫ y in 0..D,finiteCount x y*g y)≤_ at hsum
    have hC := mul_le_mul_of_nonneg_left (hc D ⟨hD,le_rfl⟩) (hfn D)
    have hI : (∫ y in 0..D,(C*y-B)*g y)≤∫ y in 0..D,finiteCount x y*g y := by
      rw [intervalIntegral.integral_of_le hD.le,intervalIntegral.integral_of_le hD.le]
      apply integral_mono_ae
      · exact ((continuous_const.mul continuous_id |>.sub continuous_const).mul hg).integrableOn_Icc.mono_set Ioc_subset_Icc_self
      · exact (count_mono_integrable x hg D).1
      · filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
        exact mul_le_mul_of_nonneg_right (hc y hy) (hgn y)
    have hprod (y : ℝ) : HasDerivAt (fun y ↦ y*f y) (f y-y*g y) y := by
      convert (hasDerivAt_id y).mul (hder y) using 1
      · rfl
      · simp; ring
    have hfg : (∫ y in 0..D,f y-y*g y)=D*f D-0*f 0 :=
      intervalIntegral.integral_eq_sub_of_hasDerivAt (fun y _ ↦ hprod y)
        ((hf.sub (continuous_id.mul hg)).intervalIntegrable _ _)
    have hcont : Continuous (fun y ↦ y*g y) := continuous_id.mul hg
    rw [intervalIntegral.integral_sub (hf.intervalIntegrable _ _) (hcont.intervalIntegrable _ _)] at hfg
    have hm : (∫ y in 0..D,y*g y)=(∫ y in 0..D,f y)-D*f D := by linarith
    have heq : (∫ y in 0..D,(C*y-B)*g y)=C*((∫ y in 0..D,f y)-D*f D)-B*(f 0-f D) := by
      simp_rw [sub_mul,mul_assoc]
      have hcont : Continuous (fun y ↦ y*g y) := continuous_id.mul hg
      rw [intervalIntegral.integral_sub ((hcont.const_mul C).intervalIntegrable _ _)
        ((hg.const_mul B).intervalIntegrable _ _),intervalIntegral.integral_const_mul,
        intervalIntegral.integral_const_mul,hm,hInt]
    rw [heq] at hI
    linarith only [hsum,hC,hI]
  · intro i hi'
    exact ⟨(hi 0 D).1.indicator measurableSet_Ici,(hi 0 D).2.indicator measurableSet_Ici⟩

theorem mark_layer {n : ℕ} (x : Fin n→ℝ) (hx : ∀ i,0<x i) {d a C B : ℝ}
    (hd : 0≤d) (ha : 0<a) (hC : 0≤C) (hB : 0≤B)
    (hc : ∀ y∈Ioc (0:ℝ) (2*max d a), C*y-B≤finiteCount x y) :
    C*(d+((1-Φ 1)/32)*max d a)-(5/4)*B≤∑ i,mark d a (x i) := by
  have h := decreasing_mark_lower x hx (mark_cont d a) (derivativeMark_cont d a)
    (mark_deriv d a) (mark_nonneg d a) (derivativeMark_nonneg ha)
    (mul_pos two_pos (ha.trans_le (le_max_right _ _))) hc
  have hpop := mul_le_mul_of_nonneg_left (uniform_population_margin hd ha) hC
  have hdef := defect_bounds d a 0
  have hM : mark d a 0≤5/4 := by
    unfold mark
    nlinarith [pow_le_pow_left₀ hdef.1 hdef.2 2]
  have hb := mul_le_mul_of_nonneg_left hM hB
  linarith

#print axioms mark_layer
#print axioms decreasing_mark_lower
end Asymptotics.HalfSelectionLayer
end
