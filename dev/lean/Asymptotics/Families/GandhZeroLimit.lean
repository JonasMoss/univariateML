module

public import Asymptotics.Families.GandhZeroOracle
public import Asymptotics.Held.CoordinateGeneral

/-!
# Pointwise efficient limits for Tukey g-and-h with h = 0 and nonzero g

A consistent maximizer can be compared directly to the quadratic oracle
by bounding the negative Taylor error from below at the estimate and
from above at the trial. This avoids assuming differentiability on a
common neighborhood of all sample points.

## Deviations

The shape parameters are held fixed. The theorem permits any linear
isometry of the free coordinates into the location-scale plane.
-/

@[expose] public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GandhZeroScore Asymptotics.GandhZeroDisplacement
open Asymptotics.GandhZeroTaylor Asymptotics.GandhZeroLaw Asymptotics.GandhZeroConsistency
open Asymptotics.GandhZeroOracle Asymptotics.LocalLaw

namespace Asymptotics.GandhZeroLimit

noncomputable section

variable {d : ℕ} {g : ℝ} {p : V}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {e : EuclideanSpace ℝ (Fin d) →L[ℝ] V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def Maximizes (s : IIDSample P (μ g p)) (e : E →L[ℝ] V) (θ : E)
    (m : EstimatorSequence Ω E) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (p + e (m.estimate n ω - θ) ∈ D ∧
    ∀ c : E, p + e c ∈ D → lik g (obs s n ω) (p + e c) ≤
      lik g (obs s n ω) (p + e (m.estimate n ω - θ)))}) atTop (𝓝 0)

theorem consistent (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) (θ : E) (m : EstimatorSequence Ω E)
    (hm : Maximizes s e θ m) : Consistent P m.estimate θ := by
  let S := D ∩ range (fun u ↦ p + e u)
  let a : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ p + e (m.estimate n ω - θ),fun n ↦ measurable_const.add
      (e.continuous.measurable.comp ((m.measurable_estimate n).sub_const _))⟩
  have hs : p ∈ S := ⟨hp,0,by simp⟩
  have hf : Fits s g S a := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω hb h
    apply hb
    refine ⟨⟨h.1,_,rfl⟩,?_⟩
    rintro _ ⟨hc,c,rfl⟩
    exact h.2 c hc
  have hc := GandhZeroConsistency.consistent hg inter_subset_left hs s a hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  have hh (n : ℕ) (ω : Ω) : dist (a.estimate n ω) p = dist (m.estimate n ω) θ := by
    rw [dist_eq_norm,dist_eq_norm]
    change ‖p + e (m.estimate n ω - θ) - p‖ = _
    rw [add_sub_cancel_left]
    simpa [dist_eq_norm] using he.dist_eq (m.estimate n ω - θ) 0
  simpa only [hh] using hc ε hε

def oracle (s : IIDSample P (μ g p)) (e : E →L[ℝ] V) (n : ℕ) (ω : Ω) :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (information g p e)⁻¹
    (normalizedScore s (score g p e) n ω)

omit [IsProbabilityMeasure P] in
private theorem gap (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) : ∃ k > 0, ∀ n ω (a : E),
      k/2 * ‖a - oracle s e n ω‖^2 ≤ curve e s n ω a - curve e s n ω (oracle s e n ω) := by
  have hm := moments hg hp he
  have hpos (a : E) (ha : a ≠ 0) : 0 < ⟪J g p e a, a⟫ := by
    rw [real_inner_comm,J,Matrix.inner_toEuclideanCLM]
    simpa using hm.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp a ≠ 0 from fun h ↦ ha (WithLp.ofLp_injective 2 h))
  have hsym (a b : E) : ⟪J g p e a, b⟫ = ⟪J g p e b, a⟫ :=
    (information_inner_comm hm.posDef.isHermitian a b).trans (real_inner_comm _ _)
  obtain ⟨k,hk,hb⟩ := exists_quadratic_lower_bound (J g p e) hpos
  refine ⟨k,hk,fun n ω a ↦ ?_⟩
  have hm' : J g p e (oracle s e n ω) = normalizedScore s (score g p e) n ω := by
    rw [J,oracle,← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hm.posDef.isUnit),map_one]
    rfl
  exact quadratic_growth _ hsym hb hm' a

theorem expansion (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) (θ : E) (m : EstimatorSequence Ω E)
    (hm : Maximizes s e θ m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate θ n ω - oracle s e n ω)
      atTop (fun _ ↦ 0) := by
  have hc := consistent hg hp he s θ m hm
  have hclt := (moments hg hp he).inverse_information_clt s
  have hbounded : BoundedInProbability P (oracle s e) := boundedInProbability_of_limit hclt
  obtain ⟨k,hk,hgap⟩ := gap hg hp he s
  let a := rootNError m.estimate θ
  let b := oracle s e
  let u := fun n ω ↦ m.estimate n ω - θ
  let v := fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ • b n ω
  let qa := fun n ω ↦ curve e s n ω (a n ω)
  let qb := fun n ω ↦ curve e s n ω (b n ω)
  refine (LocalLaw.tendsto_of_comparison (a := a) (qa := qa) (qb := qb)
    (Aa := fun n ω ↦ min (qa n ω) (-total g p e (obs s n ω) (u n ω)))
    (Ab := fun n ω ↦ max (qb n ω) (-total g p e (obs s n ω) (v n ω)))
    hk hbounded ?_).1
  intro ε hε R η hη
  obtain ⟨M,hM,hgood⟩ := good_event hg hp e s
  obtain ⟨δ,hδ,r,hr,hr'⟩ := radii (d := d) hM hε (K_pos g p e)
  have hnear := tendstoInMeasure_iff_dist.mp hc r hr
  let C := fun n ↦ {ω | r ≤ dist (m.estimate n ω) θ}
  let F := fun n ↦ {ω | ¬ (p + e (u n ω) ∈ D ∧
    ∀ c : E, p + e c ∈ D → lik g (obs s n ω) (p + e c) ≤
      lik g (obs s n ω) (p + e (u n ω)))}
  let G := fun n ↦ {ω | ¬ Good g p e (obs s n ω) δ M}
  have hbad : Tendsto (fun n ↦ P (C n) + P (F n) + P (G n)) atTop (𝓝 0) := by
    have hh := (hnear.add (show Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) from hm)).add
      (hgood δ hδ)
    simpa only [zero_add] using hh
  filter_upwards [hbad.eventually (Iio_mem_nhds hη),trial (d := d) (R := R) hM hr]
    with n hn ht
  refine ⟨(C n ∪ F n ∪ G n)ᶜ,?_,fun ω hω hR ↦ ?_⟩
  · rw [compl_compl]
    exact ((measure_union_le _ _).trans
      (add_le_add (measure_union_le _ _) le_rfl)).trans_lt hn
  simp only [C,F,G,mem_compl_iff,mem_union,mem_ofPred_eq,not_or,not_le,not_not] at hω
  obtain ⟨⟨hC,hF⟩,hG⟩ := hω
  refine ⟨hgap n ω (a n ω),?_⟩
  have hn' : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (by exact_mod_cast ht.1)
  have hb : sqrt (n:ℝ) • v n ω = b n ω := by
    simp [v,smul_smul,mul_inv_cancel₀ hn'.ne']
  obtain ⟨hv,hv',hv''⟩ := ht.2 (v n ω) (by rw [hb]; exact hR)
  have hu : ‖u n ω‖ < r := by rwa [dist_eq_norm] at hC
  have hc' := compare_trial hg hp he s ω ht.1 (u n ω) (v n ω) hδ hε hG (hr' _ hu).1
    (hr' _ hu).2 (hr' _ hv).2 (clearance hG hM.le hv' hv'') hF.1 hF.2
  dsimp only at hc'
  rw [hb] at hc'
  exact hc'

theorem efficient (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) (θ : E) (m : EstimatorSequence Ω E)
    (hm : Maximizes s e θ m) :
    Consistent P m.estimate θ ∧ Efficient P m.estimate θ (information g p e) := by
  have mom := moments hg hp he
  refine ⟨consistent hg hp he s θ m hm,mom.posDef,?_⟩
  exact limit_of_sub_tendstoInMeasure (mom.inverse_information_clt s)
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable)
    (expansion hg hp he s θ m hm)

end
end Asymptotics.GandhZeroLimit
end
