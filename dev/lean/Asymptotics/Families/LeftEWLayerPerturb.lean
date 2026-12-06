module
public import Asymptotics.Families.LeftEWLayerEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEWLayerPerturb
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open Twopiece4GedPathLaw Twopiece4GedRaceConvergence Twopiece4UniformSoftmin
open LeftEWLayerProcess LeftEWLayerLaw LeftEWLayerSlope LeftEWLayerEnvelope LeftLayerRace

def adjust (x : ℕ→ℝ) (j : ℕ) (a : ℝ) (k : ℕ) :=
  if k=j+2 then a else if k=j+3 then x (j+2)+x (j+3)-a else x k

theorem adjust_gap (x : ℕ→ℝ) (j i : ℕ) (a : ℝ) :
    gap (adjust x j a) i = gap x i + if i=j+1 then a-x (j+2) else 0 := by
  have h (k : ℕ) : adjust x j a (k+1) = x (k+1)+(if k=j+1 then a-x (j+2) else 0)-
      (if k=j+2 then a-x (j+2) else 0) := by
    unfold adjust
    by_cases h1 : k=j+1
    · subst k
      simp [show j+1+1=j+2 by omega,show j+1≠j+2 by omega]
    · by_cases h2 : k=j+2
      · subst k
        simp [show j+2+1≠j+2 by omega,show j+2+1=j+3 by omega,show j+2≠j+1 by omega]
        ring
      · simp [h1,h2,show k+1≠j+2 by omega,show k+1≠j+3 by omega]
  unfold gap
  simp_rw [h]
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib]
  simp only [Finset.sum_ite_eq',Finset.mem_range]
  split_ifs
  all_goals first | omega | ring

theorem adjust_pos {x : ℕ→ℝ} (hx : ∀ j,0<x j) (j : ℕ) {a : ℝ}
    (ha : 0<a) (hb : a<x (j+2)+x (j+3)) :
    ∀ k,0<adjust x j a k := by
  intro k
  unfold adjust
  split_ifs <;> linarith [hx k]

theorem adjust_good {x : ℕ→ℝ} (hx : x∈good) (j : ℕ) {a : ℝ}
    (ha : 0<a) (hb : a<x (j+2)+x (j+3)) : adjust x j a∈good := by
  have hp := adjust_pos hx.1 j ha hb
  obtain ⟨N,hN⟩ := hx.2
  refine ⟨hp,⟨max N (j+2),fun i hi ↦ ?_⟩⟩
  have he := adjust_gap x j i a
  have h0 : adjust x j a 1=x 1 := by simp [adjust,show 1≠j+2 by omega,show 1≠j+3 by omega]
  rw [gap_eq (adjust x j a) hp,gap_eq x hx.1,h0,ite_eq_right (show i≠j+1 by omega),add_zero] at he
  have H := hN i ((le_max_left _ _).trans hi)
  linarith

variable {d R S : ℝ}
local notation "T" => Window d R S

noncomputable def restPath (hd : 0<d) (hR : 0<R) (hS : 0≤S) (x : ℕ→ℝ) (j : ℕ) : C(T,ℝ) :=
  limitPath d R S hd hR hS x+LeftEWLayerEnvelope.markPath hd (gap x (j+1))

theorem gap_measurable (i : ℕ) : Measurable (fun x : ℕ→ℝ ↦ gap x i) := by
  unfold gap
  exact Finset.measurable_fun_sum _ fun j _ ↦ measurable_pi_apply _

theorem restPath_measurable (hd : 0<d) (hR : 0<R) (hS : 0≤S) (j : ℕ) :
    Measurable (fun x ↦ restPath hd hR hS x j) :=
  (limitPath_measurable d R S hd hR hS).add
    ((LeftEWLayerEnvelope.markPath_measurable hd).comp (gap_measurable (j+1)))

theorem tail_summable (hd : 0<d) (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good) (p : T) :
    Summable (fun i ↦ loss (exp ((p.2:ℝ)-gap x i/(p.1:ℝ)))) := by
  apply Summable.of_norm_bounded (g:=fun i ↦ exp (p.2:ℝ)*exp (-gap x i/R))
    ((gap_summable x hx.1 hx.2 hR).mul_left _)
  intro i
  apply (loss_norm _ (exp_pos _).le).trans
  rw [sub_eq_add_neg,exp_add,neg_div]
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  apply exp_le_exp.mpr
  exact neg_le_neg (div_le_div_of_nonneg_left (gap_pos hx.1 i).le
    (hd.trans_le p.1.prop.1) p.1.prop.2)

theorem restPath_eval (hd : 0<d) (hR : 0<R) (hS : 0≤S) {x : ℕ→ℝ} (hx : x∈good)
    (j : ℕ) (p : T) :
    restPath hd hR hS x j p =
      (p.1:ℝ)*(p.2:ℝ)-loss (exp (p.2:ℝ))-
        ∑' i, if i=j+1 then 0 else loss (exp ((p.2:ℝ)-gap x i/(p.1:ℝ))) := by
  classical
  unfold restPath
  rw [ContinuousMap.add_apply]
  simp only [limitPath,dite_eq_left hx,ContinuousMap.coe_mk,LeftEWLayerEnvelope.markPath,limitGain,transformedLimit,heat,
    Prod.fst,Prod.snd,ite_eq_right (hd.trans_le p.1.prop.1).ne']
  simp_rw [← exp_add,neg_div, ← sub_eq_add_neg]
  rw [(tail_summable hd hR hx p).tsum_eq_add_tsum_ite (j+1)]
  ring

theorem restPath_adjust (hd : 0<d) (hR : 0<R) (hS : 0≤S) {x : ℕ→ℝ} (hx : x∈good)
    (j : ℕ) {a : ℝ} (ha : 0<a) (hb : a<x (j+2)+x (j+3)) :
    restPath hd hR hS (adjust x j a) j=restPath hd hR hS x j := by
  ext p
  rw [restPath_eval hd hR hS (adjust_good hx j ha hb),restPath_eval hd hR hS hx]
  congr 1
  apply tsum_congr
  intro i
  by_cases h : i=j+1
  · simp [h]
  · rw [ite_eq_right h,ite_eq_right h,adjust_gap,ite_eq_right h,add_zero]

#print axioms restPath_adjust
end Asymptotics.LeftEWLayerPerturb
