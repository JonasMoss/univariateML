module
public import Asymptotics.Families.Twopiece4SgedMarkedUniform
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Rate2UniformCounts
open Threshold Endpoint

/-- Both physical endpoints use units of the full support width.
The midpoint truncation guarantees disjointness for every n. -/
noncomputable def box {J : Type*} (a b : J→ℝ) (n : ℕ) (j : Bool×J) : Set ℝ :=
  if j.1 then (fun x : ℝ ↦ 1-x) ⁻¹' (Ioc (a j.2/n) (b j.2/n) ∩ Iio (1/2))
  else Ioc (a j.2/n) (b j.2/n) ∩ Iio (1/2)

theorem uniform_box_mass {a b : ℝ} (ha : 0≤a) (hab : a≤b) (hb : b<1) :
    (uniformLaw 0 1).real (Ioc a b)=b-a := by
  have he : Ioc a b ∩ Ioo (0:ℝ) 1=Ioc a b := by
    apply inter_eq_left.mpr
    intro x hx
    exact ⟨ha.trans_lt hx.1,hx.2.trans_lt hb⟩
  rw [measureReal_def,uniformLaw]
  rw [smul_apply,Measure.restrict_apply measurableSet_Ioc,he,Real.volume_Ioc]
  simp [ENNReal.toReal_ofReal (sub_nonneg.mpr hab)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Classical in
/-- Joint counts at both uniform edges converge to independent
unit-rate Poisson counts on all disjoint finite physical cells. -/
theorem marked_box_counts (s : IIDSample P (uniformLaw 0 1))
    {J : Type*} [Fintype J] (a b : J→ℝ) (ha : ∀ j,0≤a j)
    (hab : ∀ j,a j≤b j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (b j)) (Ioc (a k) (b k))))
    (k : Bool×J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : Bool×J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈box a b n j)).card=k j})
      atTop (𝓝 (∏ j : Bool×J,(poissonMeasure (b j.2-a j.2).toNNReal).real {k j})) := by
  let ν := uniformLaw 0 1
  let _ : IsProbabilityMeasure ν := uniformLaw_probability (by norm_num)
  let B := box a b
  have hBm (n : ℕ) (j : Bool×J) : MeasurableSet (B n j) := by
    rcases j with ⟨c,j⟩
    cases c
    · exact measurableSet_Ioc.inter measurableSet_Iio
    · exact (measurableSet_Ioc.inter measurableSet_Iio).preimage (by fun_prop)
  have hboxDis (n : ℕ) (j k : J) (hne : j≠k) :
      Disjoint (Ioc (a j/n) (b j/n)) (Ioc (a k/n) (b k/n)) := by
    by_cases hn : 0<n
    · have hr : 0<(n:ℝ) := Nat.cast_pos.mpr hn
      apply disjoint_left.mpr
      intro x hx hy
      exact disjoint_left.mp (hdis hne)
        (show x*n∈Ioc (a j) (b j) from ⟨(div_lt_iff₀ hr).mp hx.1,(le_div_iff₀ hr).mp hx.2⟩)
        (show x*n∈Ioc (a k) (b k) from ⟨(div_lt_iff₀ hr).mp hy.1,(le_div_iff₀ hr).mp hy.2⟩)
    · have h : n=0 := by omega
      subst n
      simp
  have hD (n : ℕ) : Pairwise (fun j k : Bool×J ↦ Disjoint (B n j) (B n k)) := by
    intro j k hne
    rcases j with ⟨cj,j⟩
    rcases k with ⟨ck,k⟩
    apply disjoint_left.mpr
    intro x hx hy
    cases cj <;> cases ck
    · have hj : j≠k := fun h ↦ hne (by rw [h])
      exact disjoint_left.mp (hboxDis n j k hj) hx.1 hy.1
    · have hx' : x<1/2 := hx.2
      have hy' : 1-x<1/2 := hy.2
      linarith
    · have hx' : 1-x<1/2 := hx.2
      have hy' : x<1/2 := hy.2
      linarith
    · have hj : j≠k := fun h ↦ hne (by rw [h])
      exact disjoint_left.mp (hboxDis n j k hj) hx.1 hy.1
  have hM (j : Bool×J) : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*ν.real (B n j)) atTop
      (𝓝 (((b j.2-a j.2).toNNReal:ℝ≥0):ℝ)) := by
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (hab j.2))]
    apply tendsto_const_nhds.congr'
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2*b j.2)),
      eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hr : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
    have hlt : b j.2/n<1/2 := (div_lt_iff₀ hr).2 (by linarith)
    have hsub : Ioc (a j.2/n) (b j.2/n) ⊆ Iio (1/2) :=
      fun x hx ↦ hx.2.trans_lt hlt
    have he : Ioc (a j.2/n) (b j.2/n)∩Iio (1/2)=Ioc (a j.2/n) (b j.2/n) :=
      inter_eq_left.mpr hsub
    have hmass := uniform_box_mass (div_nonneg (ha j.2) hr.le)
      (div_le_div_of_nonneg_right (hab j.2) hr.le) (hlt.trans (by norm_num))
    rcases j with ⟨c,j⟩
    cases c
    · change b j-a j=(n:ℝ)*ν.real (Ioc (a j/n) (b j/n)∩Iio (1/2))
      rw [he,hmass]
      field_simp [hr.ne']
    · change b j-a j=(n:ℝ)*ν.real ((fun x : ℝ ↦ 1-x) ⁻¹' (Ioc (a j/n) (b j/n)∩Iio (1/2)))
      rw [he]
      simp only [measureReal_def]
      rw [← Measure.map_apply (by fun_prop : Measurable fun x : ℝ ↦ 1-x) measurableSet_Ioc]
      have hreflect := Twopiece4SgedMarkedUniform.reflected_uniform (a:=0) (b:=1) (by norm_num)
      simp only [zero_add] at hreflect
      rw [hreflect]
      change b j-a j=(n:ℝ)*(uniformLaw 0 1).real (Ioc (a j/n) (b j/n))
      rw [hmass]
      field_simp [hr.ne']
  exact rare_box_counts_limit s B hBm hD (fun j ↦ (b j.2-a j.2).toNNReal) k hM

#print axioms marked_box_counts
end Asymptotics.Rate2UniformCounts
