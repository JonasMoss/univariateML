module

public import Asymptotics.Threshold.Extreme
import Mathlib.MeasureTheory.Measure.Portmanteau

set_option linter.style.header false

/-! # Joint weak convergence from quadrant probabilities -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

private theorem ioc_inside {u : Set ℝ} {x : ℝ} (hx : u ∈ 𝓝 x) :
    ∃ a b : ℝ, a < b ∧ Ioc a b ∈ 𝓝 x ∧ Ioc a b ⊆ u := by
  obtain ⟨⟨a, b⟩, hab, hsub⟩ := (nhds_basis_Ioo x).mem_iff.mp hx
  obtain ⟨d, hxd, hdb⟩ := exists_between hab.2
  exact ⟨a, d, hab.1.trans hxd,
    mem_of_superset (Ioo_mem_nhds hab.1 hxd) Ioo_subset_Ioc_self,
    fun y hy ↦ hsub ⟨hy.1, hy.2.trans_lt hdb⟩⟩

private theorem rectangle_mass (M : Measure (ℝ × ℝ)) [IsProbabilityMeasure M]
    {a b c d : ℝ} (hab : a < b) (hcd : c < d) :
    M.real (Ioc a b ×ˢ Ioc c d) =
      M.real (Ioi a ×ˢ Ioi c) - M.real (Ioi a ×ˢ Ioi d) -
        (M.real (Ioi b ×ˢ Ioi c) - M.real (Ioi b ×ˢ Ioi d)) := by
  have h₁ (s : Set ℝ) (hs : MeasurableSet s) :
      M.real (s ×ˢ Ioc c d) = M.real (s ×ˢ Ioi c) - M.real (s ×ˢ Ioi d) := by
    have he : s ×ˢ Ioi c \ (s ×ˢ Ioi d) = s ×ˢ Ioc c d := by
      rw [prod_sdiff_prod, sdiff_self, empty_prod, union_empty, Ioi_sdiff_Ioi]
    rw [← he, measureReal_sdiff (prod_mono_right (Ioi_subset_Ioi hcd.le))
      (hs.prod measurableSet_Ioi)]
  have he : Ioi a ×ˢ Ioc c d \ (Ioi b ×ˢ Ioc c d) = Ioc a b ×ˢ Ioc c d := by
    rw [prod_sdiff_prod, sdiff_self, prod_empty, empty_union, Ioi_sdiff_Ioi]
  rw [← he, measureReal_sdiff (prod_mono_left (Ioi_subset_Ioi hab.le))
    (measurableSet_Ioi.prod measurableSet_Ioc), h₁ _ measurableSet_Ioi, h₁ _ measurableSet_Ioi]

omit [IsProbabilityMeasure ν] in
/-- Convergence of all upper-right quadrant probabilities implies joint weak convergence. -/
theorem distribution_of_joint_tails {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ × ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (h : ∀ s t, Tendsto (fun n ↦ P.real (Y n ⁻¹' (Ioi s ×ˢ Ioi t))) atTop
      (𝓝 (Q.real (Ioi s ×ˢ Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q := by
  refine ⟨hY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × ℝ) := ⟨P.map (Y n), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × ℝ) := ⟨Q, inferInstance⟩
  have hq : (⟨Q.map id, inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  have htail (s t : ℝ) :
      Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioi s ×ˢ Ioi t)) atTop
        (𝓝 (Q.real (Ioi s ×ˢ Ioi t))) := by
    apply (h s t).congr
    intro n
    exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hY n)
      (measurableSet_Ioi.prod measurableSet_Ioi))).symm
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  apply (hS.prod hS).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨a, b, _, rfl⟩, _, ⟨c, d, _, rfl⟩, rfl⟩
    exact measurableSet_Ioc.prod measurableSet_Ioc
  · intro u hu x hx
    obtain ⟨v, hv, w, hw, hsub⟩ := mem_nhds_prod_iff.mp (hu.mem_nhds hx)
    obtain ⟨a, b, hab, h₁, h₂⟩ := ioc_inside hv
    obtain ⟨c, d, hcd, h₃, h₄⟩ := ioc_inside hw
    exact ⟨Ioc a b ×ˢ Ioc c d, ⟨_, ⟨a, b, hab, rfl⟩, _, ⟨c, d, hcd, rfl⟩, rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_, h₁, _, h₃, subset_rfl⟩, (prod_mono h₂ h₄).trans hsub⟩
  · rintro _ ⟨_, ⟨a, b, hab, rfl⟩, _, ⟨c, d, hcd, rfl⟩, rfl⟩
    have ht := ((htail a c).sub (htail a d)).sub ((htail b c).sub (htail b d))
    have he (M : ProbabilityMeasure (ℝ × ℝ)) :=
      rectangle_mass (M : Measure (ℝ × ℝ)) hab hcd
    have ht' : Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioc a b ×ˢ Ioc c d)) atTop
        (𝓝 (Q.real (Ioc a b ×ˢ Ioc c d))) := by
      rw [rectangle_mass Q hab hcd]
      exact ht.congr fun n ↦ (he (μ n)).symm
    change Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioc a b ×ˢ Ioc c d)) atTop
      (𝓝 ((q : Measure (ℝ × ℝ)).real (Ioc a b ×ˢ Ioc c d))) at ht'
    have hc := continuous_real_toNNReal.continuousAt.tendsto.comp ht'
    simpa only [Function.comp_def, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using hc

private theorem tails_of_distribution {Y : ℕ → Ω → ℝ} {Q : Measure ℝ}
    [IsProbabilityMeasure Q] [NullSingletonClass Q]
    (h : TendstoInDistribution Y atTop id (fun _ ↦ P) Q) (t : ℝ) :
    Tendsto (fun n ↦ P.real (Y n ⁻¹' Ioi t)) atTop (𝓝 (Q.real (Ioi t))) := by
  have hb : Q.map id (frontier (Ioi t)) = 0 := by
    rw [Measure.map_id, frontier_Ioi, measure_singleton]
  have hx := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hb
  have ht := (ENNReal.tendsto_toReal (measure_ne_top (Q.map id) (Ioi t))).comp hx
  rw [Measure.map_id] at ht
  refine ht.congr fun n ↦ ?_
  exact congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable
    (h.forall_aemeasurable n) measurableSet_Ioi)

/-- Independent coordinates with atomless marginal limits have the product limit. -/
theorem joint_of_independent {Y Z : ℕ → Ω → ℝ} {Q R : Measure ℝ}
    [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [NullSingletonClass Q] [NullSingletonClass R]
    (hy : TendstoInDistribution Y atTop id (fun _ ↦ P) Q)
    (hz : TendstoInDistribution Z atTop id (fun _ ↦ P) R)
    (hi : ∀ᶠ n in atTop, Y n ⟂ᵢ[P] Z n) :
    TendstoInDistribution (fun n ω ↦ (Y n ω, Z n ω)) atTop id (fun _ ↦ P) (Q.prod R) := by
  apply distribution_of_joint_tails (fun n ↦ (hy.forall_aemeasurable n).prodMk
    (hz.forall_aemeasurable n))
  intro s t
  rw [measureReal_prod_prod]
  apply ((tails_of_distribution hy s).mul (tails_of_distribution hz t)).congr'
  filter_upwards [hi] with n hn
  have he : (fun ω ↦ (Y n ω, Z n ω)) ⁻¹' (Ioi s ×ˢ Ioi t) =
      Y n ⁻¹' Ioi s ∩ Z n ⁻¹' Ioi t := rfl
  rw [he]
  simp only [measureReal_def]
  rw [hn.measure_inter_preimage_eq_mul _ _ measurableSet_Ioi measurableSet_Ioi, ENNReal.toReal_mul]

end Asymptotics.Threshold

end
