module

public import Asymptotics.Families.LocalDensity
public import Asymptotics.Families.NearLocalAnyDim
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.WeibullClan
open Asymptotics.Held
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Uniform positive exclusion of every fixed exterior neighborhood
implies consistency for vanishing-total-loss fits. -/
theorem near_consistent_full (s : IIDSample P ν) {L : X → V → ℝ}
    {D : Set V} {p : V} (hp : p∈D)
    (hsep : ∀ ε>0, ∃ δ>0, Excludes P (meanGap s L p) (D∩{q | ε≤dist q p}) δ)
    (m : EstimatorSequence Ω V) (hm : NearLocal.NearMaximizes s L D m) :
    Consistent P m.estimate p := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,H⟩ := hsep ε hε
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈D ∧ ∀ q∈D,
    sampleLogLikelihood s L n w q≤sampleLogLikelihood s L n w (m.estimate n w)+δ}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm δ hδ
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hF) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono (t:=(G n)ᶜ∪(F n)ᶜ) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra! h
  have hG' : w∈G n := by
    by_contra! hh
    exact h (Or.inl hh)
  have hF' : w∈F n := by
    by_contra! hh
    exact h (Or.inr hh)
  have hg := H n w hG' (m.estimate n w) ⟨hF'.1,hw⟩
  have hfit := hF'.2 p hp
  have hnR : (1:ℝ)≤n := by exact_mod_cast hn
  unfold meanGap empiricalMean at hg
  unfold sampleLogLikelihood at hfit
  simp only [smul_eq_mul] at hg
  have hnpos : (0:ℝ)<n := by positivity
  rw [← mul_sub,← div_eq_inv_mul,lt_div_iff₀ hnpos] at hg
  nlinarith [mul_nonneg hδ.le (sub_nonneg.mpr hnR)]

/-- The generic smooth local density route, restricted to an arbitrary
coordinate slice and allowing vanishing total likelihood slack. -/
theorem regular_held_near {L : ℝ → V → ℝ}
    {S : ℝ → V → V} {H : ℝ → V → V →L[ℝ] V} {D : Set V}
    (R : LocalDensity.RegularDensity D L S H) {p : V} (hp : p∈D)
    (s : IIDSample P (LocalDensity.law L p))
    (sep : ∀ ε>0, ∃ δ>0, Excludes P (meanGap s L p) (D∩{q | ε≤dist q p}) δ)
    {k : ℕ} (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : NearLocal.NearMaximizes s
      (fun y z ↦ L y (chart (includeCoordinates e) p (freeTruth e p) z))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' D) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((LocalDensity.information L S p).submatrix e e) := by
  let A := includeCoordinates e
  let t := freeTruth e p
  let f := chart A p t
  have hf := chart_isometry A (includeCoordinates_isometry e) p t
  have ht : f t=p := by simp [f,chart]
  have hc : Consistent P m.estimate t := by
    apply near_consistent_full s (L:=fun y z ↦ L y (f z)) (D:=f ⁻¹' D)
      (p:=t) (by change f t∈D; rwa [ht]) ?_ m hm
    intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := sep ε hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    have hzD : f z∈D := hz.1
    have hdist : ε≤dist (f z) p := by rw [← ht,hf.dist_eq]; exact hz.2
    have H := h n w hw (f z) ⟨hzD,hdist⟩
    unfold meanGap at H ⊢
    change δ<empiricalMean s (fun y ↦ L y (f t)) n w-empiricalMean s (fun y ↦ L y (f z)) n w
    rwa [ht]
  let hloc := LocalDensity.localLikelihood R hp
  have hR := LocalDensity.scoreMoments R hp
  have hs := scoreMoments_restrict hR A (includeCoordinates_isometry e).injective
  have hloc' := local_restrict hloc A (includeCoordinates_isometry e) t
  have hmean := mean_hessian_restrict hloc A (LocalDensity.mean_hessian R hp)
  have lim := NearLocal.efficient_near (sample:=s) hloc' m hs.posDef
    (by simpa [point,chart,LocalDensity.interior] using hmean)
    (by simpa [point,chart,LocalDensity.interior] using hs.measurable_score)
    (by simpa [point,chart,LocalDensity.interior] using hs.square_integrable)
    (by simpa [point,chart,LocalDensity.interior] using hs.centered)
    (by simpa [point,chart,LocalDensity.interior] using hs.variance) hc hm
  refine ⟨hc,?_⟩
  simpa only [A,includeCoordinates_information,point] using lim.2

end Asymptotics.WeibullClan
end
