module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.Discrete4CMP
import all UnivariateML.Family.CMP
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.CMPAtoms

open UnivariateML.CMP

noncomputable def cellMass (η ν : ℝ) (k : ℕ) := weight η ν k / ∑' j, weight η ν j

noncomputable def law (η ν : ℝ) (h : (η,ν) ∈ domain) : ProbabilityMeasure ℕ :=
  Lattice.weightLaw (weight η ν) (fun _ ↦ (Real.exp_pos _).le)
    (summable_weight h) (partition_pos _ h)

theorem law_mass (η ν : ℝ) (h : (η,ν) ∈ domain) (k : ℕ) :
    (law η ν h : Measure ℕ).real {k} = cellMass η ν k :=
  Lattice.weightLaw_mass _ _ _ _ _

theorem weight_zero (η ν : ℝ) : weight η ν 0 = 1 := by simp [weight, logFactorial]

theorem partition_continuousAt {η ν : ℝ} (hν : 0 < ν) :
    ContinuousAt (fun p : ℝ × ℝ ↦ ∑' j, weight p.1 p.2 j) (η,ν) := by
  apply tendsto_tsum_of_dominated_convergence
    (summable_weight (η := η+1) (ν := ν/2) (Or.inl (by linarith)))
  · intro k
    exact (show ContinuousAt (fun p : ℝ × ℝ ↦ weight p.1 p.2 k) (η,ν) by
      unfold weight; fun_prop).tendsto
  · have hη : ∀ᶠ p : ℝ × ℝ in 𝓝 (η,ν), p.1 < η+1 :=
      continuous_fst.continuousAt.tendsto.eventually (Iio_mem_nhds (by linarith))
    have hν' : ∀ᶠ p : ℝ × ℝ in 𝓝 (η,ν), ν/2 < p.2 :=
      continuous_snd.continuousAt.tendsto.eventually (Ioi_mem_nhds (by linarith))
    filter_upwards [hη,hν'] with p hp hq
    intro k
    unfold weight
    rw [Real.norm_of_nonneg (Real.exp_pos _).le]
    apply Real.exp_le_exp.mpr
    have hl : 0 ≤ logFactorial k := Real.log_natCast_nonneg _
    exact sub_le_sub (mul_le_mul_of_nonneg_right hp.le (Nat.cast_nonneg _))
      (mul_le_mul_of_nonneg_right hq.le hl)

theorem cellMass_continuousAt {η ν : ℝ} (hν : 0 < ν) (k : ℕ) :
    ContinuousAt (fun p : ℝ × ℝ ↦ cellMass p.1 p.2 k) (η,ν) :=
  (show ContinuousAt (fun p : ℝ × ℝ ↦ weight p.1 p.2 k) (η,ν) by
    unfold weight; fun_prop).div (partition_continuousAt hν)
      (partition_pos _ (Or.inl hν)).ne'

/-- The held-dispersion zero-rate path has singleton mass tending to one,
including dispersion zero (the geometric member). -/
theorem zero_atom_path {ν : ℝ} (hν : 0 ≤ ν) :
    Tendsto (fun η : ℝ ↦ cellMass η ν 0) atBot (𝓝 1) := by
  have hs : Summable (weight (-1) ν) := summable_weight (hν.lt_or_eq.imp
    id (fun h ↦ ⟨h.symm,by norm_num⟩))
  have h : Tendsto (fun η : ℝ ↦ ∑' k, weight η ν k) atBot
      (𝓝 (∑' k : ℕ, if k = 0 then (1:ℝ) else 0)) := by
    apply tendsto_tsum_of_dominated_convergence hs
    · intro k
      by_cases hk : k = 0
      · subst k
        simp [weight_zero]
      · rw [ite_eq_right hk]
        unfold weight
        apply Real.tendsto_exp_atBot.comp
        simpa only [sub_eq_add_neg, id_eq] using tendsto_atBot_add_const_right atBot
          (-(ν * logFactorial k))
          (tendsto_id.atBot_mul_const (show 0 < (k:ℝ) by exact_mod_cast Nat.pos_of_ne_zero hk))
    · filter_upwards [eventually_le_atBot (-1:ℝ)] with η hη
      intro k
      unfold weight
      rw [Real.norm_of_nonneg (Real.exp_pos _).le]
      exact Real.exp_le_exp.mpr (sub_le_sub_right
        (mul_le_mul_of_nonneg_right hη (Nat.cast_nonneg _)) _)
  have hsum : (∑' k : ℕ, if k = 0 then (1:ℝ) else 0) = 1 := by
    rw [tsum_eq_single 0]
    · simp
    · intro k hk
      simp [hk]
  rw [hsum] at h
  simpa [cellMass,weight_zero] using h.inv₀ one_ne_zero

/-- Positive point atoms on the exposed CMP ray. -/
theorem positive_atom_path {c : ℕ} (hc : 0 < c) :
    let slope := (Real.log (c:ℝ)+Real.log ((c:ℝ)+1))/2
    Tendsto (fun t : ℝ ↦ cellMass (t*slope) (1+t) c) atTop (𝓝 1) := by
  dsimp
  simpa [cellMass, likelihood, Real.exp_ne_zero, Real.log_exp] using
    (UnivariateML.Discrete4CMP.positive_point_path c hc c)

/-- Every sufficiently small leakage is actually realized on that positive
point ray, not just approximated by a formal Poisson path. -/
theorem positive_atom_chart {c : ℕ} (hc : 0 < c) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ η ν, ∃ h : (η,ν) ∈ domain,
      (law η ν h : Measure ℕ).real {c} = 1-q := by
  let slope := (Real.log (c:ℝ)+Real.log ((c:ℝ)+1))/2
  let f : ℝ → ℝ := fun t ↦ cellMass (t*slope) (1+t) c
  have hf : Tendsto f atTop (𝓝 1) := positive_atom_path hc
  have h0 : f 0 < 1 := by
    simpa [f,cellMass] using (probability_pos_lt_one (0,1) (Or.inl zero_lt_one) c).2
  refine ⟨1-f 0,sub_pos.mpr h0,?_⟩
  intro q hq
  obtain ⟨t, ht, htf⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (hf.eventually (Ioi_mem_nhds (by linarith [hq.1] : 1-q < 1)))).exists
  have hcon : ContinuousOn f (Icc 0 t) := by
    intro u hu
    have hpos : 0 < 1+u := by linarith [hu.1]
    have h := cellMass_continuousAt (η := u*slope) hpos c
    have hcont : ContinuousAt (fun v : ℝ ↦ (v*slope,1+v)) u := by fun_prop
    exact (ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cellMass p.1 p.2 c)
      (f := fun v : ℝ ↦ (v*slope,1+v)) h hcont).continuousWithinAt
  obtain ⟨u,hu,he⟩ := intermediate_value_Icc ht.le hcon
    (show 1-q ∈ Icc (f 0) (f t) from ⟨by linarith [hq.2],htf.le⟩)
  have h : (u*slope,1+u) ∈ domain := Or.inl (by linarith [hu.1])
  exact ⟨u*slope,1+u,h,(law_mass _ _ h _).trans he⟩

/-- Local leakage is attained at any held nonnegative dispersion. -/
theorem zero_atom_chart {ν : ℝ} (hν : 0 ≤ ν) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ η, ∃ h : (η,ν) ∈ domain,
      (law η ν h : Measure ℕ).real {0} = 1-q := by
  rcases hν.eq_or_lt with hν | hν
  · subst ν
    refine ⟨1,zero_lt_one,?_⟩
    intro q hq
    have h : (Real.log q,0) ∈ domain := Or.inr ⟨rfl, Real.log_neg hq.1 hq.2⟩
    refine ⟨Real.log q,h,?_⟩
    rw [law_mass, cellMass, weight_zero]
    have he (k : ℕ) : weight (Real.log q) 0 k = q^k := by
      rw [weight, zero_mul, sub_zero, mul_comm, Real.exp_nat_mul,
        Real.exp_log hq.1]
    simp_rw [he]
    rw [tsum_geometric_of_lt_one hq.1.le hq.2]
    simp
  · let f : ℝ → ℝ := fun η ↦ cellMass η ν 0
    have h0 : f 0 < 1 := (probability_pos_lt_one (0,ν) (Or.inl hν) 0).2
    refine ⟨1-f 0,sub_pos.mpr h0,?_⟩
    intro q hq
    have hf : Tendsto f atBot (𝓝 1) := zero_atom_path hν.le
    obtain ⟨η,hη,hfq⟩ := ((eventually_lt_atBot (0:ℝ)).and
      (hf.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
    have hcon : Continuous f := by
      refine continuous_iff_continuousAt.mpr fun x ↦ ?_
      exact ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cellMass p.1 p.2 0)
        (f := fun x : ℝ ↦ (x,ν)) (cellMass_continuousAt hν 0) (by fun_prop)
    obtain ⟨x,_,he⟩ := intermediate_value_Icc' hη.le hcon.continuousOn
      (show 1-q ∈ Icc (f 0) (f η) from ⟨by linarith [hq.2],hfq.le⟩)
    exact ⟨x,Or.inl hν,(law_mass x ν (Or.inl hν) 0).trans he⟩

end Asymptotics.CMPAtoms
end
