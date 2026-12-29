module

public import Asymptotics.Families.FKMLContactGapTriple
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML moments of the pair of scores at fixed contact, issue #142 -/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

theorem pair_measurable (t : ℝ) : Measurable (pairScore t) := by
  change Measurable (WithLp.toLp 2 ∘ fun u ↦ ![anchoredScore t u,rightScore 1 t u])
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i
  · exact anchored_measurable t
  · exact (measurable_leftScore t 1).comp (measurable_const.sub measurable_id)

theorem pair_inner (t u : ℝ) (v : V) :
    ⟪pairScore t u, v⟫ = anchoredScore t u * v 0 + rightScore 1 t u * v 1 := by
  simp [pairScore,PiLp.inner_apply,Fin.sum_univ_succ]
  ring

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))
include ht

theorem pair_memLp : MemLp (pairScore t) 2 unitLaw := by
  apply memLp_piLp_iff.mpr
  intro i
  fin_cases i
  · exact anchored_memLp ht
  · exact rightScore_memLp_closed le_rfl ht.2

theorem pair_inner_memLp (v : V) :
    MemLp (fun u ↦ ⟪pairScore t u,v⟫) 2 unitLaw := by
  simp_rw [pair_inner]
  exact ((anchored_memLp ht).mul_const _).add ((rightScore_memLp_closed le_rfl ht.2).mul_const _)

theorem pair_inner_mean (v : V) : (∫ u, ⟪pairScore t u,v⟫ ∂unitLaw) = 0 := by
  simp_rw [pair_inner]
  rw [integral_add (((anchored_memLp ht).integrable (by norm_num)).mul_const _)
    (((rightScore_memLp_closed le_rfl ht.2).integrable (by norm_num)).mul_const _),
    integral_mul_const,integral_mul_const,anchored_mean ht,rightScore_contact_mean ht.2]
  ring

end Asymptotics.FKMLContact.Triple
