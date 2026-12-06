module

public import Asymptotics.Families.Disc2BurrCompactJoint
public import Asymptotics.Families.RateupArgmaxUnique
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrArgmaxUnique
open Disc2BurrPoissonPath Disc2BurrUnique Disc2BurrCompact Disc2BurrCriterion
open Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4GedRaceConvergence
local notation "sp" => UnivariateML.BurrHeld.softplus

noncomputable def sharp (R : ℝ) : K R := ⟨(0,0),Or.inl (mem_singleton _)⟩

noncomputable def unchart (q : ℝ×ℝ) := (decode q.1,q.2)
noncomputable def rechart (p : ℝ×ℝ) := (encode p.1,p.2)

theorem rechart_mem {R : ℝ} {p : ℝ×ℝ} (hp : p∈domain R) : rechart p∈K R := by
  rcases hp with h|h
  · have he : p=(0,0) := h
    left; simp [rechart,encode,he]
  · exact Or.inr ⟨⟨(encode_mem h.1).1,(encode_mem h.1).2.le⟩,h.2⟩

theorem unchart_mem {R : ℝ} {q : ℝ×ℝ} (hq : q∈K R) : unchart q∈domain R := by
  rcases hq with h|h
  · have he : q=(0,0) := h
    left; simp [unchart,decode,he]
  · exact Or.inr ⟨decode_nonneg h.1,h.2⟩

theorem unchart_rechart {R : ℝ} {p : ℝ×ℝ} (hp : p∈domain R) :
    unchart (rechart p)=p := by
  have ht : 0≤p.1 := by
    rcases hp with h|h
    · have he : p=(0,0) := h; simp [he]
    · exact h.1
  exact Prod.ext (decode_encode ht) rfl

theorem rechart_unchart {R : ℝ} {q : ℝ×ℝ} (hq : q∈K R) (h1 : q.1≠1) :
    rechart (unchart q)=q := by
  have ht : q.1∈Ico (0:ℝ) 1 := by
    rcases hq with h|h
    · have he : q=(0,0) := h; simp [he]
    · exact ⟨h.1.1,lt_of_le_of_ne h.1.2 h1⟩
  exact Prod.ext (encode_decode ht) rfl

theorem rechart_eval {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good)
    {p : ℝ×ℝ} (hp : p∈domain R) :
    Disc2BurrCriterion.poissonPath R hR x ⟨rechart p,rechart_mem hp⟩ =
      exp (criterion (offset (headTail x).1) (x 1) p) := by
  rw [poissonPath_eval hR hx]
  rcases hp with h|h
  · have he : p=(0,0) := h
    simp [he,rechart,encode,extended,criterion]
  · have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
    have ht : 0≤p.1 := h.1
    unfold extended
    change (if p.2=0 then 1 else if encode p.1=1 then 0 else limitValue x (decode (encode p.1),p.2))=_
    rw [if_neg hv.ne',if_neg (encode_mem ht).2.ne,decode_encode ht]
    unfold limitValue criterion
    rw [if_neg hv.ne']
    congr 2
    rw [limitSoft_eq hv]
    unfold tailLoss
    apply tsum_congr
    intro i
    rw [gap_eq x hx.1 i]
    congr 2
    ring

theorem max_not_infty {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good)
    {q : K R} (hm : IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ q) :
    q.val.1≠1 := by
  by_contra h1
  have hv : 0<q.val.2 := by
    rcases q.property with h|h
    · have he : q.val=(0,0) := h
      simp [he] at h1
    · exact (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  have H := hm (mem_univ (sharp R))
  change Disc2BurrCriterion.poissonPath R hR x (sharp R)≤Disc2BurrCriterion.poissonPath R hR x q at H
  rw [poissonPath_eval hR hx,poissonPath_eval hR hx] at H
  simp [sharp,extended,h1,hv.ne'] at H
  norm_num at H

theorem max_unchart {R : ℝ} (hR : 0<R) {x : ℕ→ℝ} (hx : x∈good)
    {q : K R} (hm : IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ q) :
    IsMaxOn (criterion (offset (headTail x).1) (x 1)) (domain R) (unchart q.val) := by
  intro p hp
  have H := hm (mem_univ (⟨rechart p,rechart_mem hp⟩:K R))
  change Disc2BurrCriterion.poissonPath R hR x ⟨rechart p,rechart_mem hp⟩≤
    Disc2BurrCriterion.poissonPath R hR x q at H
  have hq : (⟨rechart (unchart q.val),rechart_mem (unchart_mem q.property)⟩:K R)=q :=
    Subtype.ext (rechart_unchart q.property (max_not_infty hR hx hm))
  rw [← hq,rechart_eval hR hx hp,rechart_eval hR hx (unchart_mem q.property)] at H
  exact exp_le_exp.mp H

def assemble (z : Z) (i : ℕ) : ℝ := if i=0 then z.2.1 else if i=1 then z.2.2 else z.1 (i-2)

theorem assemble_meas : Measurable assemble := by
  apply Measurable.of_eval
  intro i
  by_cases h0 : i=0
  · simp [assemble,h0]; exact measurable_fst.comp measurable_snd
  by_cases h1 : i=1
  · simp [assemble,h0,h1]; exact measurable_snd.comp measurable_snd
  · simp [assemble,h0,h1]; exact (measurable_pi_apply (i-2)).comp measurable_fst

theorem assemble_headTail (x : ℕ→ℝ) : assemble (headTail x)=x := by
  funext i
  by_cases h0 : i=0
  · simp [assemble,headTail,h0]
  by_cases h1 : i=1
  · simp [assemble,headTail,h0,h1]
  · simp [assemble,headTail,h0,h1,show i-2+2=i by omega]

theorem headTail_assemble (z : Z) : headTail (assemble z)=z := by
  apply Prod.ext
  · funext i
    simp [headTail,assemble,show i+2≠0 by omega,show i+2≠1 by omega]
  · apply Prod.ext <;> simp [headTail,assemble]

/-- The conditional first-gap argument gives a.s. uniqueness on
every compact width window, including the sharp branch. -/
theorem poisson_unique (R : ℝ) (hR : 0<R) :
    ∀ᵐ x ∂stdExpSpace,∀ p q : K R,
      IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ p →
      IsMaxOn (Disc2BurrCriterion.poissonPath R hR x) univ q → p=q := by
  let bad : Set C(K R,ℝ) := {f | ∃ p q : K R,p≠q ∧ IsMaxOn f univ p ∧ IsMaxOn f univ q}
  have hM : MeasurableSet {z : Z | Disc2BurrCriterion.poissonPath R hR (assemble z)∉bad} :=
    RateupArgmaxUnique.measurable_nonunique_max.compl.preimage ((poissonPath_meas R hR).comp assemble_meas)
  have h : ∀ᵐ z ∂law,Disc2BurrCriterion.poissonPath R hR (assemble z)∉bad := by
    unfold law
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    apply (Measure.ae_prod_iff_ae_ae hM).2
    filter_upwards [goodTail_ae,raw_positive] with w hw hraw
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    have hcond := conditional_unique (offset w) (offset_nonneg w) (fun r hr ↦ offset_summable hw hr) R
    apply (Measure.ae_prod_iff_ae_ae (hM.preimage (measurable_const.prodMk measurable_id))).2
    filter_upwards [TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure 1))] with l hl
    filter_upwards [TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure 1)),hcond] with x hx hu
    let z : Z := (w,(l,x))
    have hz : assemble z∈good := by
      refine ⟨?_,?_⟩
      · intro i
        by_cases h0 : i=0
        · simpa [assemble,z,h0] using hl
        by_cases h1 : i=1
        · simpa [assemble,z,h0,h1] using hx
        · simp [assemble,z,h0,h1]; exact hraw _
      · rw [headTail_assemble]; exact hw
    rintro ⟨p,q,hne,hp,hq⟩
    have hp' := max_unchart hR hz hp
    have hq' := max_unchart hR hz hq
    rw [headTail_assemble] at hp' hq'
    have he : assemble z 1=x := by simp [assemble,z]
    rw [he] at hp' hq'
    have H := hu hx _ (unchart_mem p.property) _ (unchart_mem q.property) hp' hq'
    apply hne
    apply Subtype.ext
    rw [← rechart_unchart p.property (max_not_infty hR hz hp),← rechart_unchart q.property (max_not_infty hR hz hq),H]
  have h' : ∀ᵐ x ∂stdExpSpace,Disc2BurrCriterion.poissonPath R hR (assemble (headTail x))∉bad :=
    ae_of_ae_map headTail_measurable.aemeasurable (by rw [headTail_law]; exact h)
  filter_upwards [h'] with x hx p q hp hq
  rw [assemble_headTail] at hx
  by_contra H
  exact hx ⟨p,q,H,hp,hq⟩

#print axioms poisson_unique
end Asymptotics.Disc2BurrArgmaxUnique
end
