module
public import Asymptotics.Endpoint.GEVCritical
import all Asymptotics.Endpoint.GEVConfine
set_option linter.style.header false

/-!
# Consistency under a GEV restriction

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem held_competitive {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (S : Set Param) (hS : S ⊆ fitDomain) (htruth : unchart (0,a,α) ∈ S)
    (hm : ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fitDomain ∧
      gap s n ω (m.estimate n ω) ≤ 0)}) atTop (𝓝 0) := by
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hnon (d : ℝ) (p : Param) (hp : p ∈ fitDomain) : 0 ≤ density d p := by
    have hs : 0 < p.2.1 := hp.1
    unfold density
    split
    · positivity
    · dsimp only; split
      · rename_i hb
        positivity
      · split <;> positivity
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn1
  have hn : 0 < n := by omega
  have hw : ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧ gap s n ω (m.estimate n ω) ≤ 0 := by
    filter_upwards [hsupport, hm n hn1] with ω hω hfit
    let p := m.estimate n ω
    let q := unchart (0,a,α)
    have ht (i : Fin n) : 0 < density (s.obs i ω) q := by
      have hd := hω i
      rw [show q = unchart (0,a,α) from rfl, density_chart ha h1 (by simpa using hd), zero_add,
        distanceDensity, ite_eq_left hd]
      unfold coefficient
      positivity
    have hprod : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) q :=
      Finset.prod_pos fun i _ ↦ ht i
    have hle := hfit.2 htruth
    have hfpos : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) p := hprod.trans_le hle
    have hfp (i : Fin n) : 0 < density (s.obs i ω) p := by
      refine lt_of_le_of_ne (hnon _ _ (hS hfit.1)) ?_
      intro he
      exact hfpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)
    have hsum := Real.strictMonoOn_log.monotoneOn hprod hfpos hle
    unfold fitLikelihood at hsum
    rw [Real.log_prod (fun i _ ↦ (ht i).ne'), Real.log_prod (fun i _ ↦ (hfp i).ne')] at hsum
    have hs : (∑ i ∈ Finset.range n, Real.log (distanceDensity a α (s.obs i ω))) ≤
        ∑ i ∈ Finset.range n, Real.log (density (s.obs i ω) p) := by
      rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
      convert hsum using 1
      apply Finset.sum_congr rfl
      intro i _
      rw [show q = unchart (0,a,α) from rfl, density_chart ha h1 (by simpa using hω i), zero_add]
    refine ⟨hS hfit.1, ?_⟩
    apply extendedMeanGap_le_of_competitive s hn (by norm_num)
    have hlog : (∑ i ∈ Finset.range n, logDensity (s.obs i ω) p) =
        ((∑ i ∈ Finset.range n, Real.log (density (s.obs i ω) p)) : ℝ) := by
      change _ = Real.toERealAddHom _
      rw [map_sum]
      apply Finset.sum_congr rfl
      intro i hi
      simp [logDensity, hfp ⟨i, Finset.mem_range.mp hi⟩]
    rw [hlog]
    simpa using (EReal.coe_le_coe_iff.mpr hs)
  exact (ae_iff.mp hw).symm

theorem held_consistency {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (S : Set Param) (hS : S ⊆ fitDomain) (htruth : unchart (0,a,α) ∈ S)
    (hm : ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)) :
    Consistent P m.estimate (unchart (0,a,α)) := by
  obtain ⟨K,hK,hdom,hconf⟩ := confinement_above_one ha h1 s
  exact consistent_of_positive_excludes m hconf
    (compact_separation_above_one ha h1 s K hK hdom)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)) (held_competitive ha h1 s m S hS htruth hm)




/-- In endpoint coordinates the location hold fixes the difference e-a. -/
theorem heldLocation_relation {e a α e₀ a₀ α₀ : ℝ}
    (h : (unchart (e,a,α)).1 = (unchart (e₀,a₀,α₀)).1) :
    a-a₀ = e-e₀ := by
  change e-a = e₀-a₀ at h
  linarith

/-- The scale hold fixes a/alpha, hence the shape tangent is exactly linear
in the physical endpoint-chart nuisance coordinates. -/
theorem heldScale_relation {e a α e₀ a₀ α₀ : ℝ}
    (hα : α ≠ 0) (hα₀ : α₀ ≠ 0)
    (h : (unchart (e,a,α)).2.1 = (unchart (e₀,a₀,α₀)).2.1) :
    a-a₀ = (a₀/α₀)*(α-α₀) := by
  change a/α = a₀/α₀ at h
  have h' := (div_eq_div_iff hα hα₀).mp h
  field_simp [hα₀]
  nlinarith

/-- The shape hold is a literal constant-alpha slice in endpoint coordinates. -/
theorem heldShape_relation {e a α e₀ a₀ α₀ : ℝ}
    (hα : α ≠ 0) (hα₀ : α₀ ≠ 0)
    (h : (unchart (e,a,α)).2.2 = (unchart (e₀,a₀,α₀)).2.2) :
    α = α₀ := by
  change -1/α = -1/α₀ at h
  have h' := (div_eq_div_iff hα hα₀).mp h
  linarith

end Asymptotics.Endpoint.GEV
end
