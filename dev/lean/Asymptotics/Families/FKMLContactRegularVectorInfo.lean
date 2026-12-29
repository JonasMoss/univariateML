module

public import Asymptotics.Families.FKMLContactRegularVector
import all Asymptotics.Families.FKMLContactTripleInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular information at an FKML contact, issue #142

Dividing by the log probability at the left edge isolates the singular
contact shape score. The remaining pair has full rank by the regular
scale and opposite shape information theorem.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

variable {t : ℝ}

private theorem limit_zero {f : ℝ → ℝ} {u : ℝ} (hl : Tendsto f (𝓝[>] 0) (𝓝 u))
    (hf : ∀ᵐ p ∂unitLaw, f p = 0) : u = 0 := by
  by_contra hn
  obtain ⟨δ,hδ,h⟩ := (nhdsGT_basis (0:ℝ)).eventually_iff.mp
    (hl.eventually (eventually_ne_nhds hn))
  have hm : volume (Ioo (0:ℝ) (min 1 δ)) = 0 := by
    apply measure_mono_null _ (show volume ({p | ¬ f p = 0} ∩ Ioo 0 1) = 0 by
      simpa only [unitLaw,Measure.restrict_apply' measurableSet_Ioo] using ae_iff.mp hf)
    intro p hp
    obtain ⟨hp1,hpδ⟩ := lt_min_iff.mp hp.2
    exact ⟨h ⟨hp.1,hpδ⟩,hp.1,hp1⟩
  rw [Real.volume_Ioo,sub_zero] at hm
  exact (ENNReal.ofReal_pos.mpr (lt_min one_pos hδ)).ne' hm

theorem contact_ratio (t : ℝ) :
    Tendsto (fun p ↦ contactScore t p * (log p)⁻¹) (𝓝[>] 0) (𝓝 (-(1+1:ℝ)⁻¹)) := by
  have hD := ((displacement_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
  have hL := ((location_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
  have h := hD.add ((velocity_near_zero.mul hL).mul tendsto_log_nhdsGT_zero.inv_tendsto_atBot)
  simp only [mul_zero,add_zero,displacement,sub_self,rpow_zero,sub_zero,one_rpow] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have hn := (log_neg hp.1 hp.2).ne
  rw [contact_eq,add_mul,mul_comm (log p),mul_assoc (displacement 1 t p),mul_inv_cancel₀ hn,mul_one]
  simp [displacement]

variable (ht : t ∈ Ico (-1:ℝ) (1/2))
include ht

theorem scores_memLp : MemLp (scores t) 2 unitLaw := by
  apply memLp_piLp_iff.mpr
  intro i
  fin_cases i
  · exact anchored_memLp ht
  · exact contact_memLp ht.2
  · exact rightScore_memLp_closed le_rfl ht.2

theorem scores_inner_memLp (v : V) :
    MemLp (fun p ↦ ⟪scores t p,v⟫) 2 unitLaw := by
  simp_rw [scores_inner]
  exact (((anchored_memLp ht).mul_const _).add ((contact_memLp ht.2).mul_const _)).add
    ((rightScore_memLp_closed le_rfl ht.2).mul_const _)

theorem scores_inner_mean (v : V) : (∫ p, ⟪scores t p,v⟫ ∂unitLaw) = 0 := by
  have h₀ := ((anchored_memLp ht).integrable one_le_two).mul_const (v 0)
  have h₁ := ((contact_memLp ht.2).integrable one_le_two).mul_const (v 1)
  have h₂ := ((rightScore_memLp_closed le_rfl ht.2).integrable one_le_two).mul_const (v 2)
  simp_rw [scores_inner]
  rw [integral_add (show Integrable (fun p ↦ anchoredScore t p*v 0 + contactScore t p*v 1) unitLaw from h₀.add h₁) h₂,integral_add h₀ h₁,
    integral_mul_const,integral_mul_const,integral_mul_const,anchored_mean ht,
    contact_mean ht.2,rightScore_contact_mean ht.2]
  ring

theorem scores_rank (v : V) (h : ∀ᵐ p ∂unitLaw, ⟪scores t p,v⟫ = 0) : v = 0 := by
  have h₁ : v 1 = 0 := by
    have ha := ((Triple.anchored_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
    have hb := ((Triple.shape_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
    have hz := tendsto_log_nhdsGT_zero.inv_tendsto_atBot
    have hl := (((ha.mul hz).mul_const (v 0)).add ((contact_ratio t).mul_const (v 1))).add
      ((hb.mul hz).mul_const (v 2))
    have he := limit_zero hl (by
      filter_upwards [h] with p hp
      rw [scores_inner] at hp
      dsimp
      linear_combination (log p)⁻¹ * hp)
    norm_num at he
    linarith
  have h₀ := Triple.pair_rank ht !₂[v 0,v 2] (by
    filter_upwards [h] with p hp
    simpa [Triple.pair_inner,scores_inner,h₁] using hp)
  ext i
  fin_cases i
  · exact congrArg (fun x : Triple.V ↦ x 0) h₀
  · exact h₁
  · exact congrArg (fun x : Triple.V ↦ x 1) h₀

theorem moments : ScoreMoments unitLaw (scores t) (info t) :=
  ScoreMoments.of_projections (scores_measurable t) (scores_inner_memLp ht)
    (scores_inner_mean ht) (scores_rank ht)

theorem info_pos : (info t).PosDef := (moments ht).posDef

theorem joint_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,normalizedScore s (scores t) n w))
      atTop id (fun _ ↦ P) (contactLaw.prod (multivariateGaussian 0 (info t))) :=
  gap_score s ⟨ht.1, by linarith [ht.2]⟩ (scores_measurable t) (scores_memLp ht) ((moments ht).clt s)

end Asymptotics.FKMLContact.Vector
