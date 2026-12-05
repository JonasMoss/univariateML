module

public import Asymptotics.Families.GEVNegativeLimit

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

theorem gev_slice_consistent_near {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (D : Set V) (hD : D ⊆ gevVectorDomain) (ht : gevReport p ∈ D)
    (hm : Frechet.ExtendedNearMaximizes s gevVectorLog D m slack) :
    Consistent P m.estimate (gevReport p) := by
  have hpD := vectorInterior_subset hp
  let C := extendedMeanGap s (fun d ↦ Real.log (Endpoint.GEV.distanceDensity (p 2) (-p 0) d)) gevVectorLog
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈D ∧ ∀ q∈D,
    (∑ i∈Finset.range n,gevVectorLog (s.obs i w) q)≤
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w))+(slack n w:EReal)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae hpD hzero s)]
    exact tendsto_const_nhds
  have hcons : Consistent P m.estimate (gevReport p) := by
    apply consistent_of_positive_excludes m (K:=D) (C:=C)
      (domain:=D) (slack:=slack) ?_ ?_ hs ?_
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · intro ε hε
      obtain ⟨δ,hδ,H⟩ := gev_vector_full_excludes hpD hzero s hε
      exact ⟨δ,hδ,H.mono (fun q hq ↦ ⟨hD hq.1,hq.2⟩) le_rfl⟩
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (good_inter hF hT) (Eventually.of_forall fun _ ↦ bot_le)
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      apply measure_mono
      intro w hw hgood
      have hfit := hgood.1
      have hobs := hgood.2
      have he := hfit.2 (gevReport p) ht
      have hsum : (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p)) =
          ((∑ i∈Finset.range n,Real.log (Endpoint.GEV.distanceDensity (p 2) (-p 0) (s.obs i w))):ℝ) := by
        rw [Frechet.coe_sum_ereal]
        apply Finset.sum_congr rfl
        intro i hi
        have hd : 0<s.obs i w := by simpa [hzero] using hobs i
        have hα : 1< -p 0 := by linarith [hp.1]
        have hpos : 0<Endpoint.GEV.distanceDensity (p 2) (-p 0) (s.obs i w) := by
          rw [Endpoint.GEV.distanceDensity,ite_eq_left hd]
          unfold Endpoint.GEV.coefficient
          have hs := hp.2
          have hα' : 0< -p 0 := by linarith
          positivity
        unfold gevVectorLog
        rw [gevReport_truth hpD hzero,Endpoint.GEV.logDensity,
          Endpoint.GEV.density_chart hp.2 hα (by simpa using hd),zero_add,
          ite_eq_left hpos]
      rw [hsum] at he
      apply hw
      refine ⟨hfit.1,?_⟩
      apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
      apply he.trans
      apply add_le_add_right
      apply EReal.coe_le_coe_iff.mpr
      have hnR : (1:ℝ)≤n := by exact_mod_cast hn
      nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]
  exact hcons


end Asymptotics.GEVRegular.Negative
end
