module

public import Asymptotics.Families.FKMLRegularLocalize
public import Asymptotics.Families.FKMLStrong
public import Asymptotics.Basic.Limit
import all Asymptotics.Families.FKMLGlobalMass
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global root-n localization on the regular FKML square

## Deviations
Issue #114. The sample uses the true uniform quantile probabilities.
The global comparison uses the original extended log likelihood in
physical coordinates. The result is pointwise in the true parameter.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem physical_measurable (q : Chart) : Measurable (physical q) := by
  unfold physical tail
  fun_prop

theorem physical_law (hq : q ∈ domain) : HasLaw (physical q) (Strong.law q) unitLaw := by
  have hm := physical_measurable q
  refine ⟨hm.aemeasurable, ?_⟩
  ext s hs
  let A := physical q ⁻¹' s ∩ Ioo 0 1
  have ha : MeasurableSet A := (hm hs).inter measurableSet_Ioo
  have he : physical q '' A = physical q '' Ioo 0 1 ∩ s := by
    ext x
    constructor
    · rintro ⟨v,⟨hv,hv'⟩,rfl⟩
      exact ⟨⟨v,hv',rfl⟩,hv⟩
    · rintro ⟨⟨v,hv,rfl⟩,hx⟩
      exact ⟨v,⟨hx,hv⟩,rfl⟩
  have hi : Integrable (fun x ↦ density x q) (volume.restrict s) :=
    (density_integrable hq).restrict
  have hfin : volume A ≠ ⊤ :=
    ((measure_mono (show A ⊆ Ioo (0:ℝ) 1 from inter_subset_right)).trans_lt measure_Ioo_lt_top).ne
  rw [unitLaw, Strong.law, Measure.map_apply hm hs, Measure.restrict_apply
    (hm hs), withDensity_apply _ hs,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (density_nonneg hq)),
    ← setIntegral_eq_integral_of_ae_compl_eq_zero (ae_restrict_of_ae (off_image q)),
    Measure.restrict_restrict' hs, ← he, (image_mass hq ha inter_subset_right).2,
    Measure.real, ENNReal.ofReal_toReal hfin]

def observed (s : IIDSample P unitLaw) (hq : q ∈ domain) : IIDSample P (Strong.law q) where
  obs i ω := physical q (s.obs i ω)
  independent := s.independent.comp (fun _ ↦ physical q) (fun _ ↦ physical_measurable q)
  law i := (physical_law hq).comp (s.law i)

def offset (q z : Chart) : ScoreSpace :=
  WithLp.toLp 2 ![(z.1.1 - q.1.1) / q.1.2, log (z.1.2 / q.1.2),
    z.2.1 - q.2.1, z.2.2 - q.2.2]

theorem move_offset (hs : 0 < q.1.2) {z : Chart} (hz : z ∈ domain) :
    move q (offset q z) = z := by
  have h := hz.1
  simp [move, offset, exp_log (div_pos h hs), mul_div_cancel₀ _ hs.ne']

theorem offset_continuous (hs : 0 < q.1.2) : ContinuousAt (offset q) q := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> simp only [Matrix.cons_val, Fin.reduceFinMk, Fin.mk_one,
    Matrix.cons_val_zero, Matrix.cons_val_one] <;> fun_prop (disch := positivity)

private theorem total_real {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (ω : Ω) (z : Chart)
    (hf : ∀ i < n, 0 < density (s.obs i ω) z) :
    extendedTotal s logE n ω z =
      ((∑ i ∈ Finset.range n, log (density (s.obs i ω) z) : ℝ) : EReal) := by
  unfold extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom
    (fun i ↦ log (density (s.obs i ω) z)) (Finset.range n)).symm
  apply Finset.sum_congr rfl
  intro i hi
  exact ite_eq_right (hf i (Finset.mem_range.mp hi)).ne'

private theorem total_positive {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (ω : Ω)
    {z : Chart} (hz : z ∈ domain) (hf : extendedTotal s logE n ω z ≠ ⊥) :
    ∀ i < n, 0 < density (s.obs i ω) z := by
  intro i hi
  apply lt_of_le_of_ne (density_nonneg hz _)
  intro h
  apply hf
  have he : logE (s.obs i ω) z = ⊥ := ite_eq_left h.symm
  rw [extendedTotal, ← Finset.add_sum_erase _ _ (Finset.mem_range.mpr hi), he, EReal.bot_add]

variable [IsProbabilityMeasure P]

/-- A common bound for every competitor beating or tying truth, across
all restrictions containing the true parameter. -/
theorem global_radius (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ k > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ z ∈ domain,
      extendedTotal (observed s hq) logE n ω q ≤ extendedTotal (observed s hq) logE n ω z →
      k * ‖√(n : ℝ) • offset q z‖ ≤ ‖normalizedScore s (scoreVector q.2.1 q.2.2) n ω‖ := by
  obtain ⟨r, hr, k, hk, hlocal⟩ := local_radius s hq.1 ha hb
  have hz : offset q q = 0 := by ext i; fin_cases i <;> simp [offset, hq.1.ne']
  have hn := (offset_continuous hq.1).preimage_mem_nhds
    (Metric.ball_mem_nhds (offset q q) hr)
  obtain ⟨S, hsub, ho, hqS⟩ := mem_nhds_iff.mp hn
  obtain ⟨δ, hδ, hglobal⟩ := Strong.global_exclusion hq (observed s hq) ho hqS
  refine ⟨k, hk, ?_⟩
  filter_upwards [hglobal, hlocal, sample_interior s] with ω hg hl hu
  filter_upwards [hg, hl, eventually_gt_atTop (0 : ℕ)] with n hn' hL hn0 z hzd hfit
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i ω) q := by
    change 0 < density (physical q (s.obs i ω)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  rw [total_real _ _ _ _ htrue] at hfit
  have hin : z ∈ S := by
    by_contra hbad
    apply (hn' z ⟨hzd, hbad⟩).not_ge
    apply extendedMeanGap_le_of_competitive _ hn0 hδ.le
    exact hfit.trans (le_add_of_nonneg_right (EReal.coe_nonneg.mpr (by positivity)))
  have hsmall : ‖offset q z‖ ≤ r := by
    have hmem : offset q z ∈ Metric.ball (offset q q) r := hsub hin
    rw [hz, Metric.mem_ball, dist_zero_right] at hmem
    exact hmem.le
  have hpos := total_positive (observed s hq) n ω hzd
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) hfit))
  rw [total_real _ _ _ _ hpos, EReal.coe_le_coe_iff] at hfit
  apply hL _ hsmall
  · rwa [move_offset hq.1 hzd]
  · rw [move_offset hq.1 hzd]
    exact hpos
  · simp only [logAt, move_zero, move_offset hq.1 hzd]
    exact hfit

omit [IsProbabilityMeasure P] in
theorem offset_measurable (q : Chart) : Measurable (offset q) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp only [Matrix.cons_val, Fin.reduceFinMk, Fin.mk_one,
    Matrix.cons_val_zero, Matrix.cons_val_one] <;> fun_prop

/-- A measurable sequence that eventually matches or beats truth is
root-n bounded in probability. No score equation is assumed. -/
theorem global_localization (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (z : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, z n ω ∈ domain ∧
      extendedTotal (observed s hq) logE n ω q ≤ extendedTotal (observed s hq) logE n ω (z n ω)) :
    BoundedInProbability P (fun n ω ↦ √(n : ℝ) • offset q (z n ω)) := by
  obtain ⟨k, hk, hbound⟩ := global_radius s hq ha hb
  let X := normalizedScore s (scoreVector q.2.1 q.2.2)
  let Y (n : ℕ) (ω : Ω) := √(n : ℝ) • offset q (z n ω)
  have hclt := vector_clt ha hb s
  have hx (n : ℕ) : AEMeasurable (X n) P := hclt.forall_aemeasurable n
  have hy (n : ℕ) : AEMeasurable (Y n) P :=
    (aemeasurable_const (b := √(n : ℝ))).smul ((offset_measurable q).comp_aemeasurable (hm n))
  let F (n : ℕ) (ω : Ω) := max (k * ‖Y n ω‖ - ‖X n ω‖) 0
  have hF : TendstoInMeasure P F atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      exact (((aemeasurable_const.mul (hy n).norm).sub
        (hx n).norm).max aemeasurable_const).aestronglyMeasurable
    filter_upwards [hf, hbound] with ω hω hw
    apply tendsto_const_nhds.congr'
    filter_upwards [hω, hw] with n hn hN
    exact (max_eq_right (sub_nonpos.mpr (hN _ hn.1 hn.2))).symm
  intro η hη
  let e := min η 1 / 2
  have he : 0 < e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ := boundedInProbability_of_limit hclt e he
  refine ⟨(B + 1) / k, by positivity, ?_⟩
  have hsmall := (tendstoInMeasure_iff_dist.mp hF) 1 one_pos
  filter_upwards [hBt, hsmall.eventually (Iio_mem_nhds he)] with n hn hn'
  have hsub : {ω | (B + 1) / k < ‖Y n ω‖} ⊆
      {ω | B < ‖X n ω‖} ∪ {ω | 1 ≤ dist (F n ω) 0} := by
    intro ω hω
    by_cases h : B < ‖X n ω‖
    · exact Or.inl h
    apply Or.inr
    change 1 ≤ dist (F n ω) 0
    rw [dist_zero_right, Real.norm_eq_abs]
    refine le_trans ?_ (le_abs_self _)
    apply le_max_of_le_left
    have ht := (div_lt_iff₀ hk).mp (show (B + 1) / k < ‖Y n ω‖ from hω)
    linarith
  apply (measure_mono hsub).trans_lt
  refine (measure_union_le _ _).trans_lt ((ENNReal.add_lt_add hn hn').trans_le ?_)
  change min η 1 / 2 + min η 1 / 2 ≤ η
  rw [ENNReal.add_halves]
  exact min_le_left _ _

/-- Includes every free/held coordinate pattern with correctly specified
holds and any measurable choice among tied maximizers. -/
theorem restricted_mle_localization (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {K : Set Chart} (hK : q ∈ K) (z : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, z n ω ∈ domain ∩ K ∧
      IsMaxOn (extendedTotal (observed s hq) logE n ω) (domain ∩ K) (z n ω)) :
    BoundedInProbability P (fun n ω ↦ √(n : ℝ) • offset q (z n ω)) := by
  apply global_localization s hq ha hb z hm
  filter_upwards [hf] with ω hw
  filter_upwards [hw] with n hn
  exact ⟨hn.1.1, isMaxOn_iff.mp hn.2 q ⟨hq, hK⟩⟩

end Asymptotics.FKMLRegular
