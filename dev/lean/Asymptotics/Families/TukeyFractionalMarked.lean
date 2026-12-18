module
public import Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Endpoint

/-- Disjoint marked edge boxes, truncated at the midpoint so that
they are disjoint even for the initial finite sample sizes. -/
noncomputable def tukeyMarkedBox (l : ℝ) {J : Type*} (a b : J→ℝ) (n : ℕ) (j : Bool×J) : Set ℝ :=
  let r := Edge.scale 1 (1/l) n
  if j.1 then (fun x : ℝ ↦ 2-x) ⁻¹' (Ioc (a j.2/r) (b j.2/r) ∩ Iio 1)
  else Ioc (a j.2/r) (b j.2/r) ∩ Iio 1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Classical in
/-- The actual left and right edge populations have independent Poisson
finite-cell limits, with equal intensity powers. Independence is a
joint count assertion from a single sample, not two marginal limits. -/
theorem subuniform_marked_box_counts {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) {J : Type*} [Fintype J]
    (a b : J→ℝ) (ha : ∀ j,0≤a j) (hab : ∀ j,a j≤b j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (b j)) (Ioc (a k) (b k))))
    (k : Bool×J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : Bool×J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈tukeyMarkedBox l a b n j)).card=k j})
      atTop (𝓝 (∏ j : Bool×J,(poissonMeasure (b j.2^(1/l)-a j.2^(1/l)).toNNReal).real {k j})) := by
  let ν := law (subuniformParam l)
  let r := Edge.scale 1 (1/l)
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  have he := (subuniform_edge_law hl h1).1
  let B := tukeyMarkedBox l a b
  have hBm (n : ℕ) (j : Bool×J) : MeasurableSet (B n j) := by
    rcases j with ⟨c,j⟩
    cases c
    · exact measurableSet_Ioc.inter measurableSet_Iio
    · exact (measurableSet_Ioc.inter measurableSet_Iio).preimage (by fun_prop)
  have hz : r 0=0 := by unfold r Edge.scale; simp [Real.zero_rpow hl.ne']
  have hboxDis (n : ℕ) (j k : J) (hne : j≠k) :
      Disjoint (Ioc (a j/r n) (b j/r n)) (Ioc (a k/r n) (b k/r n)) := by
    by_cases hn : 0<n
    · have hr := Edge.scale_pos he hn
      apply disjoint_left.mpr
      intro x hx hy
      exact disjoint_left.mp (hdis hne) (show x*r n∈Ioc (a j) (b j) from ⟨(div_lt_iff₀ hr).mp hx.1,(le_div_iff₀ hr).mp hx.2⟩) (show x*r n∈Ioc (a k) (b k) from ⟨(div_lt_iff₀ hr).mp hy.1,(le_div_iff₀ hr).mp hy.2⟩)
    · have h : n=0 := by omega
      subst n
      simp [hz]
  have hD (n : ℕ) : Pairwise (fun j k : Bool×J ↦ Disjoint (B n j) (B n k)) := by
    intro j k hne
    rcases j with ⟨cj,j⟩
    rcases k with ⟨ck,k⟩
    apply disjoint_left.mpr
    intro x hx hy
    cases cj <;> cases ck
    · have hj : j≠k := fun h ↦ hne (by rw [h])
      exact disjoint_left.mp (hboxDis n j k hj) hx.1 hy.1
    · have hx' : x<1 := hx.2
      have hy' : 2-x<1 := hy.2
      linarith
    · have hx' : 2-x<1 := hx.2
      have hy' : x<1 := hy.2
      linarith
    · have hj : j≠k := fun h ↦ hne (by rw [h])
      exact disjoint_left.mp (hboxDis n j k hj) hx.1 hy.1
  have hm (j : Bool×J) : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*ν.real (B n j)) atTop
      (𝓝 (((b j.2^(1/l)-a j.2^(1/l)).toNNReal:ℝ≥0):ℝ)) := by
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (rpow_le_rpow (ha j.2) (hab j.2) he.exponent_pos.le))]
    have hbase := Edge.scaled_box he (ha j.2) (hab j.2)
    apply hbase.congr'
    filter_upwards [(Edge.scale_tendsto he).eventually (eventually_gt_atTop (b j.2)),eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hr := Edge.scale_pos he hn0
    have hsub : Ioc (a j.2/r n) (b j.2/r n) ⊆ Iio 1 := by
      intro x hx
      exact hx.2.trans_lt ((div_lt_iff₀ hr).mpr (by simpa using hn))
    have ht : Ioc (a j.2/r n) (b j.2/r n) ∩ Iio 1=Ioc (a j.2/r n) (b j.2/r n) :=
      inter_eq_left.mpr hsub
    rcases j with ⟨c,j⟩
    cases c
    · change _= (n:ℝ)*ν.real (Ioc (a j/r n) (b j/r n)∩Iio 1)
      rw [ht]
    · change _=(n:ℝ)*ν.real ((fun x : ℝ ↦ 2-x) ⁻¹' (Ioc (a j/r n) (b j/r n)∩Iio 1))
      rw [ht]
      simp only [measureReal_def]
      rw [←Measure.map_apply (by fun_prop : Measurable fun x : ℝ ↦ 2-x) measurableSet_Ioc,
        subuniform_reflect_law hl h1]
  exact rare_box_counts_limit s B hBm hD (fun j ↦ (b j.2^(1/l)-a j.2^(1/l)).toNNReal) k hm

end Asymptotics.TukeyLambdaRegular
end
