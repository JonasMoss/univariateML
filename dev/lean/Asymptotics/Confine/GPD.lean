module

public import Asymptotics.Confine.Basic
public import Asymptotics.Endpoint.GPDJoint

set_option linter.style.header false

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint

/-- The existing GPD containment and square-root envelopes can be assembled
by compact Wald even though the original likelihood changes support. -/
theorem global_consistency_via_confinement {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) : Consistent P m.estimate (unchart 1 α) := by
  classical
  let t := unchart 1 α
  let L (x : ℝ) (p : ℝ × ℝ) := if p = t then 1 else
    Real.sqrt (density x p.1 p.2 / truthDensity α x)
  let := powerBetaLaw_probability (show 0 < α by linarith)
  obtain ⟨lo,hi,K,hlo,hhi,hK,hcont⟩ := global_compact_containment hα s m hm
  let S : Set (ℝ × ℝ) := Icc lo hi ×ˢ Icc (-1) K
  have hSc : IsCompact S := isCompact_Icc.prod isCompact_Icc
  have hS (p : ℝ × ℝ) (hp : p ∈ S) : lo ≤ p.1 ∧ p ∈ fitDomain :=
    ⟨hp.1.1,⟨hlo.trans_le hp.1.1,hp.2.1⟩⟩
  have ht : (fun x ↦ L x t) = fun _ ↦ 1 := by funext x; simp [L]
  refine consistent_confined s (L := L) (truth := t) (domain := S) (K := S) hSc
    (by rw [ht]; exact measurable_const) (by rw [ht]; exact integrable_const _)
    ?_ ?_ m (slack := fun _ _ ↦ 0) ?_ ?_
  · refine ⟨1,one_pos,fun _ ↦ Set.univ,?_,?_⟩ <;> simp
  · intro z hz hne
    obtain ⟨U,g,hU,hzU,hmg,hig,hb,hgap⟩ := compact_sqrt_separation hα hlo S hS hz hne
    refine ⟨U \ {t},g,hU.inter isClosed_singleton.isOpen_compl,⟨hzU,hne⟩,hmg,hig,?_,?_⟩
    · filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx p hp
      have hpt : p ≠ t := hp.2.2
      simpa [L,hpt] using hb p ⟨hp.1,hp.2.1⟩ x hx.1 hx.2
    · rw [ht,integral_const]
      simpa using hgap
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
      apply ae_all_iff.mpr
      intro i
      apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
      exact powerBetaLaw_support (by linarith)
    have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω) := by
      apply ae_all_iff.mpr
      intro n
      by_cases hn : 0 < n
      · exact (hm n hn).mono fun ω hw _ ↦ hw
      · exact ae_of_all _ fun ω h ↦ (hn h).elim
    let G (n : ℕ) := {ω | m.estimate n ω ∈ S ∧ 0 < n}
    have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
      apply nullEvent_failure
      · intro n
        by_cases hn : 0 < n
        · have heq : G n = m.estimate n ⁻¹' S := by ext ω; simp [G,hn]
          rw [heq]
          exact ((m.measurable_estimate n) hSc.isClosed.measurableSet).nullMeasurableSet
        · simp [G,hn]
      · filter_upwards [hcont] with ω hw
        filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn'
        exact ⟨hn,hn'⟩
    let E : Set Ω := {ω | (∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1) ∧
      ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)}
    have he : P Eᶜ = 0 := mem_ae_iff.mp (hsupp.and hmax)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
    refine (measure_mono (t := (G n)ᶜ ∪ Eᶜ) ?_).trans
      ((measure_union_le _ _).trans_eq (by rw [he,add_zero]))
    intro ω hw
    by_contra hn
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hn
    have hgn : m.estimate n ω ∈ S ∧ 0 < n := hn.1
    have hen := hn.2
    apply hw
    refine ⟨hgn.1,?_⟩
    let p := m.estimate n ω
    by_cases hp : p = t
    · change empiricalMean s (fun x ↦ L x t) n ω ≤
        empiricalMean s (fun x ↦ L x p) n ω + 0
      rw [hp,add_zero]
    · have hsum := global_sqrt_ratio_sum (fun i : Fin n ↦ s.obs i ω) hα
        (fun i ↦ hen.1 i) (hen.2 n hgn.2).2
      change empiricalMean s (fun x ↦ L x t) n ω ≤
        empiricalMean s (fun x ↦ L x p) n ω + 0
      rw [ht,add_zero]
      simp only [L,hp,ite_false,empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range]
      simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
      exact mul_le_mul_of_nonneg_left hsum (by positivity)

end Asymptotics.Endpoint.GPDJoint

end
