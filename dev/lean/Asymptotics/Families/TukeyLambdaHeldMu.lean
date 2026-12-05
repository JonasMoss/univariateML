module

public import Asymptotics.Families.TukeyLambdaHeld
public import Asymptotics.Families.TukeyLambdaHeldMuConfine

set_option linter.style.header false

/-! # Held-location likelihood limits on the actual unbounded lower shape domain -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes ExtendedNearMaximizes coe_sum_ereal)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
abbrev F := EuclideanSpace ℝ (Fin 2)

def eMu : Fin 2 ↪ Fin 3 := twoFree 1 2 (by decide)

theorem mu_slice_held (p : V) (z : F) : slice eMu p z 0=p 0 := by
  apply Held.chart_held
  rintro ⟨i,hi⟩
  fin_cases i <;> simp [eMu,twoFree] at hi

theorem mu_slice_consistent_near {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (slice eMu p z))
      (slice eMu p ⁻¹' wideDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth eMu p) := by
  let f := slice eMu p
  let t := Held.freeTruth eMu p
  let D := f ⁻¹' wideDomain
  let C := extendedMeanGap s (fun x ↦ logDensity x p) (fun x z ↦ logE x (f z))
  have hf : Isometry f := Held.chart_isometry _ (Held.includeCoordinates_isometry eMu) _ _
  have hft : f t=p := by simp [f,t,slice,Held.chart]
  apply consistent_of_positive_excludes m (K:=D) (C:=C) (domain:=D)
    (slack:=slack) ?_ ?_ hs ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := held_mu_excludes_outside_ball hp s hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    exact h n w hw (f z) ⟨⟨hz.1,mu_slice_held p z⟩,by
      rw [Metric.mem_ball,← hft,hf.dist_eq]
      exact not_lt_of_ge hz.2⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hfit
    apply hw
    have ht : t∈D := by change f t∈wideDomain; rw [hft]; exact fit_wide (truth_fit hp)
    have hcomp := hfit.2 t ht
    change (∑ i∈Finset.range n,logE (s.obs i w) (f t))≤_ at hcomp
    rw [hft] at hcomp
    have he : (∑ i∈Finset.range n,logE (s.obs i w) p)=
        ((∑ i∈Finset.range n,logDensity (s.obs i w) p):ℝ) := by
      rw [coe_sum_ereal]
      exact Finset.sum_congr rfl fun i _ ↦ logE_eq hp _
    rw [he] at hcomp
    refine ⟨hfit.1,?_⟩
    apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
    apply hcomp.trans
    apply add_le_add_right
    apply EReal.coe_le_coe_iff.mpr
    have hnR : (1:ℝ)≤n := by exact_mod_cast hn
    nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]

theorem hold_mu_near {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (slice eMu p z))
      (slice eMu p ⁻¹' wideDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth eMu p) ∧
      Efficient P m.estimate (Held.freeTruth eMu p) ((information p).submatrix eMu eMu) := by
  have hcons := mu_slice_consistent_near hp s m slack hs0 hs hm
  let f := slice eMu p
  let t := Held.freeTruth eMu p
  have hf : Isometry f := Held.chart_isometry _ (Held.includeCoordinates_isometry eMu) _ _
  have hft : f t=p := by simp [f,t,slice,Held.chart]
  have ht : t∈f ⁻¹' domain := by change f t∈domain; rwa [hft]
  have hopen : IsOpen (f ⁻¹' domain) := domain_open.preimage hf.continuous
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hopen.mem_nhds ht)
  have hc := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hsum := hm.add hc
  have hm' : ExtendedNearMaximizes s (fun x z ↦ logE x (f z))
      (f ⁻¹' fitDomain) m slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
      (by simpa only [zero_add,Pi.zero_apply] using hsum) (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hbad
    have hfit : m.estimate n w∈f ⁻¹' wideDomain ∧ ∀ q∈f ⁻¹' wideDomain,
      (∑ i∈Finset.range n,logE (s.obs i w) (f q))≤
      (∑ i∈Finset.range n,logE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal) :=
      not_not.mp fun h ↦ hbad (Or.inl h)
    have hnear : dist (m.estimate n w) t<r := lt_of_not_ge fun h ↦ hbad (Or.inr h)
    have hmd : f (m.estimate n w)∈domain := hball (Metric.mem_ball.mpr hnear)
    apply hw
    exact ⟨truth_fit hmd,fun q hq ↦ hfit.2 q (fit_wide hq)⟩
  exact held_near_mle_limit hp s eMu m slack hs0 hs hm'

theorem hold_mu {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice eMu p z))
      (slice eMu p ⁻¹' wideDomain) m) :
    Consistent P m.estimate (Held.freeTruth eMu p) ∧
      Efficient P m.estimate (Held.freeTruth eMu p) ((information p).submatrix eMu eMu) :=
  hold_mu_near hp s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

end Asymptotics.TukeyLambdaRegular
