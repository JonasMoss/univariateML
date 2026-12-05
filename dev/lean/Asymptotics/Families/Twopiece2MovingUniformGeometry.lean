module
public import Asymptotics.Families.Twopiece2HeldUniformDepth
public import Asymptotics.Families.Twopiece2HeldUniformSharp
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformGeometry
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

noncomputable def midpoint (s : IIDSample P ν) (n : ℕ) (w : Ω) :=
  (sampleMax s n w+sampleMin s n w)/2

noncomputable def radius (s : IIDSample P ν) (ρ : ℝ) (n : ℕ) (w : Ω) :=
  (sampleMax s n w-sampleMin s n w)/(2*ρ)

noncomputable def depth (s : IIDSample P ν) (ρ : ℝ) (n : ℕ) (w : Ω) :=
  -log (radius s ρ n w)

/-- Both extremal observations are attained. -/
theorem extreme_witness (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω) :
    (∀ i : Fin n,sampleMin s n w≤s.obs i w ∧ s.obs i w≤sampleMax s n w) ∧
      (∃ i : Fin n,s.obs i w=sampleMin s n w) ∧
      (∃ i : Fin n,s.obs i w=sampleMax s n w) := by
  have h (i : Fin n) : sampleMin s n w≤s.obs i w ∧ s.obs i w≤sampleMax s n w := by
    constructor
    · by_contra! h
      exact lt_irrefl _ ((lt_sampleMin_iff s hn w _).mp h i i.isLt)
    · by_contra! h
      exact lt_irrefl _ ((sampleMax_lt_iff s hn w _).mp h i i.isLt)
  refine ⟨h,?_,?_⟩
  · by_contra! hh
    exact lt_irrefl _ ((lt_sampleMin_iff s hn w _).mpr
      (fun i hi ↦ lt_of_le_of_ne (h ⟨i,hi⟩).1 (Ne.symm (hh ⟨i,hi⟩))))
  · by_contra! hh
    exact lt_irrefl _ ((sampleMax_lt_iff s hn w _).mpr
      (fun i hi ↦ lt_of_le_of_ne (h ⟨i,hi⟩).2 (hh ⟨i,hi⟩)))

theorem mid_radius_bound (s : IIDSample P ν) {ρ : ℝ} (hρ : 0<ρ)
    {n : ℕ} (hn : 0<n) (w : Ω) :
    ∀ i : Fin n, |s.obs i w-midpoint s n w|/ρ≤radius s ρ n w := by
  intro i
  obtain ⟨h,_,_⟩ := extreme_witness s hn w
  unfold midpoint radius
  rw [show (sampleMax s n w-sampleMin s n w)/(2*ρ)=(sampleMax s n w-sampleMin s n w)/2/ρ by ring]
  apply div_le_div_of_nonneg_right _ hρ.le
  have hm := (abs_le.mpr (show -((sampleMax s n w-sampleMin s n w)/2)≤
      s.obs i w-(sampleMax s n w+sampleMin s n w)/2 ∧
      s.obs i w-(sampleMax s n w+sampleMin s n w)/2≤
        (sampleMax s n w-sampleMin s n w)/2 from ⟨by linarith [(h i).1],by linarith [(h i).2]⟩))
  exact hm

/-- An extremal observation has radius at least the half-range plus
the displacement from the midpoint. -/
theorem trial_radius_witness (s : IIDSample P ν) {ρ : ℝ} (hρ : 0<ρ)
    {n : ℕ} (hn : 0<n) (w : Ω) (m : ℝ) :
    ∃ i : Fin n, radius s ρ n w+|m-midpoint s n w|/ρ≤|s.obs i w-m|/ρ := by
  obtain ⟨h,⟨i,hi⟩,⟨j,hj⟩⟩ := extreme_witness s hn w
  by_cases hm : midpoint s n w≤m
  · refine ⟨i,?_⟩
    rw [hi,abs_of_nonneg (sub_nonneg.mpr hm)]
    unfold radius midpoint
    have hh := neg_abs_le (sampleMin s n w-m)
    field_simp [hρ.ne']
    linarith
  · refine ⟨j,?_⟩
    rw [hj,abs_of_nonpos (sub_nonpos.mpr (le_of_not_ge hm))]
    unfold radius midpoint
    have hh := le_abs_self (sampleMax s n w-m)
    field_simp [hρ.ne']
    linarith

/-- A width-independent deterministic approximation bound for the
maximizing location. It is sharper than the elementary log(n)/v
comparison because it uses the reference sample power sum at shape n. -/
theorem location_error {n : ℕ} {ρ u v M m c : ℝ}
    (hρ : 0<ρ) (hu : 0<u) (hn : 0<n) (hv : (n:ℝ)≤v)
    (x : Fin n → ℝ)
    (hc : ∀ i, |x i-c|/ρ≤exp (-u))
    (hm : ∃ i, exp (-u)+|m-c|/ρ≤|x i-m|/ρ)
    (hM : (∑ i,(|x i-c|/ρ)^(n:ℝ))≤M)
    (hmin : (∑ i,(|x i-m|/ρ)^v)≤∑ i,(|x i-c|/ρ)^v) :
    |m-c|≤ρ*M*exp ((n:ℝ)*u)/v := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hvp : 0<v := hn'.trans_le hv
  let r := exp (-u)
  have hr : 0<r := exp_pos _
  let d := |m-c|/ρ
  have hd : 0≤d := by dsimp [d]; positivity
  let R (i : Fin n) := |x i-c|/ρ
  have hR (i : Fin n) : 0≤R i ∧ R i≤exp (-u) := ⟨by dsimp [R]; positivity,hc i⟩
  have hshift := Twopiece2HeldUniformSharp.sum_power_shift hu hv R hR hn'
  obtain ⟨i,hi⟩ := hm
  have hcost : (r+d)^v≤∑ j : Fin n,(|x j-m|/ρ)^v :=
    (rpow_le_rpow (by positivity) hi hvp.le).trans
      (Finset.single_le_sum (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/ρ) _) (Finset.mem_univ i))
  have htotal : (r+d)^v≤exp (-(v-(n:ℝ))*u)*M :=
    ((hcost.trans hmin).trans hshift).trans (mul_le_mul_of_nonneg_left hM (exp_pos _).le)
  have hbern := one_add_mul_self_le_rpow_one_add (s:=d/r) (by linarith [div_nonneg hd hr.le])
    (show 1≤v from (by exact_mod_cast hn : (1:ℝ)≤n).trans hv)
  have hfac : (1+d/r)^v*r^v=(r+d)^v := by
    rw [← mul_rpow (by positivity) hr.le]
    congr 1
    field_simp [hr.ne']
  have h := (mul_le_mul_of_nonneg_right hbern (rpow_nonneg hr.le _)).trans (hfac.symm ▸ htotal)
  have he : exp (-(v-(n:ℝ))*u)*M=r^v*(M*exp ((n:ℝ)*u)) := by
    dsimp [r]
    rw [← exp_mul]
    rw [show -(v-(n:ℝ))*u= -u*v+(n:ℝ)*u by ring,exp_add]
    ring
  rw [he] at h
  have hh : 1+v*(d/r)≤M*exp ((n:ℝ)*u) :=
    le_of_mul_le_mul_right (by simpa only [mul_comm] using h) (rpow_pos_of_pos hr _)
  have h1 : v*d≤M*exp ((n:ℝ)*u)*r := by
    have h2 := mul_le_mul_of_nonneg_right hh hr.le
    rw [add_mul,one_mul,show v*(d/r)*r=v*d by field_simp [hr.ne']] at h2
    linarith
  have hM0 : 0≤M := by
    have hsum : 0≤∑ i,R i^(n:ℝ) := Finset.sum_nonneg fun j _ ↦ rpow_nonneg (hR j).1 _
    exact hsum.trans hM
  have h2 : v*d≤M*exp ((n:ℝ)*u) := h1.trans
    (mul_le_of_le_one_right (by positivity) (exp_le_one_iff.mpr (neg_nonpos.mpr hu.le)))
  unfold d at h2
  apply (le_div_iff₀ hvp).2
  have h3 := mul_le_mul_of_nonneg_right h2 hρ.le
  rw [show v*(|m-c|/ρ)*ρ=|m-c| *v by field_simp [hρ.ne']] at h3
  nlinarith only [h3,show M*exp ((n:ℝ)*u)*ρ=ρ*M*exp ((n:ℝ)*u) by ring]

end Asymptotics.Twopiece2MovingUniformGeometry
