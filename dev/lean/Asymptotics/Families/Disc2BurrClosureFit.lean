module

public import Asymptotics.Families.Disc2BurrGlobalLimit
import all Asymptotics.Families.Disc2BurrMixedRate
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrClosureFit
open Disc2BurrGlobalRate Disc2BurrMixedRate

local notation "sp" => UnivariateML.BurrHeld.softplus

/-- The sharp supported trace at an endpoint contact is the actual
finite Burr supremum limit: approach the endpoint from below by more
than the shrinking width, rather than setting the endpoint exactly
equal to the contacting observation at every positive width. -/
theorem sharp_approximable {n : ℕ} (d : Fin n→ℝ) {A b : ℝ} (hA : 0<A)
    (hb : ∀ i,b≤d i) :
    ∃ q : ℕ→Burr.Chart,(∀ j,q j∈Burr.domain) ∧
      Tendsto (fun j ↦ ∑ i,Burr.logDensity (d i) (q j)) atTop (𝓝 (value d (A,b,0))) := by
  let u (j : ℕ) : ℝ := ((j:ℝ)+1)⁻¹
  let w (j : ℕ) := (u j)^2
  let q (j : ℕ) := BurrParetoEdge.chart A (b-u j) (w j)
  have hu (j : ℕ) : 0<u j := by unfold u; positivity
  have hw (j : ℕ) : 0<w j := sq_pos_of_pos (hu j)
  refine ⟨q,fun j ↦ BurrParetoEdge.chart_mem hA (hw j),?_⟩
  have hJ : Tendsto (fun j : ℕ ↦ (j:ℝ)+1) atTop atTop := by
    apply tendsto_atTop.2
    intro r
    filter_upwards [(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop r)] with j hj
    linarith
  have hU : Tendsto u atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hJ
  have hW : Tendsto w atTop (𝓝 0) := by simpa [w] using hU.pow 2
  have hB : Tendsto (fun j ↦ b-u j) atTop (𝓝 b) := by simpa using tendsto_const_nhds.sub hU
  have hE : Tendsto (fun j : ℕ ↦ exp (-((j:ℝ)+1))) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hJ)
  have hS (i : Fin n) : Tendsto (fun j ↦ sp ((b-u j-d i)/w j)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun j ↦ BurrParetoEdge.softplus_nonneg _)
    apply Eventually.of_forall
    intro j
    apply (BurrParetoEdge.softplus_le_exp _).trans
    apply exp_le_exp.mpr
    apply (div_le_iff₀ (hw j)).mpr
    have H : -((j:ℝ)+1)*w j= -u j := by
      unfold w u
      field_simp
    rw [H]
    linarith [hb i]
  have H (i : Fin n) : Tendsto (fun j ↦ Burr.logDensity (d i) (q j)) atTop
      (𝓝 (log A-A*(d i-b))) := by
    have H := ((tendsto_const_nhds (x:=log A)).sub
      ((tendsto_const_nhds (x:=A)).mul ((tendsto_const_nhds (x:=d i)).sub hB))).sub
      (((tendsto_const_nhds (x:=(1:ℝ))).add (hW.const_mul A)).mul (hS i))
    simp only [mul_zero,add_zero,sub_zero] at H
    apply H.congr
    intro j
    exact (BurrParetoEdge.logDensity_eq hA (hw j) (d i)).symm
  have he : value d (A,b,0)=∑ i, (log A-A*(d i-b)) := by
    simp [value,Finset.sum_sub_distrib,Finset.sum_const,← Finset.mul_sum]
    ring
  rw [he]
  exact tendsto_finsetSum Finset.univ (fun i _ ↦ H i)

/-- The completed optimizer attains the actual all-free finite Burr
log-likelihood supremum, even when its fit is reported as sharp Pareto. -/
theorem fit_isLUB {n : ℕ} (d : Fin n→ℝ) {p : Burr.Chart}
    (hp : admissible d p) (hf : IsMaxOn (value d) {p | admissible d p} p) :
    IsLUB ((fun q : Burr.Chart ↦ ∑ i : Fin n,Burr.logDensity (d i) q) '' Burr.domain)
      (value d p) := by
  let S := (fun q : Burr.Chart ↦ ∑ i : Fin n,Burr.logDensity (d i) q) '' Burr.domain
  have hub : value d p∈upperBounds S := by
    rintro _ ⟨q,hq,rfl⟩
    let A := q.1*q.2.1
    let w := q.2.1⁻¹
    let b := q.2.2
    have hA : 0<A := mul_pos hq.1 hq.2.1
    have hw : 0<w := inv_pos.mpr hq.2.1
    have he : BurrParetoEdge.chart A b w=q := by
      rcases q with ⟨k,c,m⟩
      simp [A,b,w,BurrParetoEdge.chart,hq.2.1.ne']
    have H := hf (show admissible d (A,b,w) from ⟨hA,hw.le,fun h ↦ False.elim (hw.ne' h)⟩)
    change value d (A,b,w)≤value d p at H
    rwa [value_finite d hA hw,he] at H
  refine ⟨hub,?_⟩
  intro U hU
  rcases eq_or_lt_of_le hp.2.1 with h|h
  · obtain ⟨q,hq,hlim⟩ := sharp_approximable d hp.1 (hp.2.2 h.symm)
    have H : value d (p.1,p.2.1,0)≤U :=
      le_of_tendsto hlim (Eventually.of_forall fun j ↦ hU ⟨q j,hq j,rfl⟩)
    have he : (p.1,p.2.1,0)=p := by rcases p with ⟨A,b,w⟩; simp_all
    rwa [he] at H
  · rw [← show (p.1,p.2.1,p.2.2)=p from rfl,value_finite d hp.1 h]
    exact hU ⟨_,BurrParetoEdge.chart_mem hp.1 h,rfl⟩

#print axioms fit_isLUB
end Asymptotics.Disc2BurrClosureFit
end
