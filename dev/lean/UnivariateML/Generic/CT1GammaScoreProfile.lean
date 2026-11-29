module

public import UnivariateML.Generic.GG4ScoreGap
public import Mathlib.Topology.Order.IntermediateValue

/-! Nuisance shape for a positive cumulant supplied directly by a
weighted log-moment. -/

@[expose] public section

namespace UnivariateML.CT1GammaScoreProfile

open Real Filter Set
open scoped Topology

private noncomputable def core (K k : ℝ) : ℝ :=
  k*log k-k-log (Gamma k)-k*K

private theorem core_deriv (K : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (core K) (UnivariateML.Gamma.scoreGap k-K) k := by
  have hg : HasDerivAt (log ∘ Gamma) (UnivariateML.Gamma.digamma k) k :=
    ((Real.hasDerivAt_Gamma_of_pos hk).log (Gamma_pos_of_pos hk).ne').differentiableAt.hasDerivAt
  have h := ((((hasDerivAt_id k).mul (hasDerivAt_log hk.ne')).sub
    (hasDerivAt_id k)).sub hg).sub ((hasDerivAt_id k).mul_const K)
  convert h using 1
  · funext t
    rfl
  · simp only [UnivariateML.Gamma.scoreGap,id_eq,one_mul]
    field_simp [hk.ne']
    <;> ring

private theorem root_exists {K : ℝ} (hK : 0 < K) :
    ∃ k > 0, UnivariateML.Gamma.scoreGap k=K := by
  have hleft : ∀ᶠ k : ℝ in 𝓝[>] 0,
      0 < k ∧ k < 1 ∧ K < UnivariateML.Gamma.scoreGap k := by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (zero_lt_one : (0:ℝ) < 1)),
      UnivariateML.Gamma.scoreGap_tendsto_zero.eventually (eventually_gt_atTop K)]
        with k hk h₁ h₂
    exact ⟨hk,h₁,h₂⟩
  obtain ⟨a,ha,ha₁,ha₂⟩ := hleft.exists
  have hright : ∀ᶠ k : ℝ in atTop, 1 < k ∧ UnivariateML.Gamma.scoreGap k < K := by
    filter_upwards [eventually_gt_atTop (1 : ℝ),
      UnivariateML.Gamma.scoreGap_tendsto_atTop.eventually (Iio_mem_nhds hK)]
        with k hk h₁
    exact ⟨hk,h₁⟩
  obtain ⟨b,hb₁,hb₂⟩ := hright.exists
  have hab := ha₁.trans hb₁
  have hc : ContinuousOn UnivariateML.Gamma.scoreGap (Icc a b) := by
    intro k hk
    exact (GG4ScoreGap.analyticAt_gap (ha.trans_le hk.1)).continuousAt.continuousWithinAt
  obtain ⟨k,hk,he⟩ := intermediate_value_Icc' hab.le hc ⟨hb₂.le,ha₂.le⟩
  exact ⟨k,ha.trans_le hk.1,he⟩

/-- Every positive cumulant has an attained optimum in gamma shape;
this uses the same inverse score as the ordinary-sample profile. -/
theorem exists_score_profile {K : ℝ} (hK : 0 < K) :
    ∃ k > 0, UnivariateML.Gamma.scoreGap k=K ∧
      ∀ b > 0, b*log b-b-log (Gamma b)-b*K ≤ k*log k-k-log (Gamma k)-k*K := by
  obtain ⟨k,hk,he⟩ := root_exists hK
  refine ⟨k,hk,he,fun b hb ↦ ?_⟩
  change core K b ≤ core K k
  by_cases hbk : b ≤ k
  · have hM : MonotoneOn (core K) (Ioc 0 k) := by
      apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
      · exact fun x hx ↦ (core_deriv K hx.1).continuousAt.continuousWithinAt
      · exact fun x hx ↦ (core_deriv K (interior_subset hx).1).differentiableAt.differentiableWithinAt
      · intro x hx
        have hx' := interior_subset hx
        rw [(core_deriv K hx'.1).deriv,sub_nonneg,← he]
        exact UnivariateML.Gamma.scoreGap_strictAnti.antitoneOn hx'.1 hk hx'.2
    exact hM ⟨hb,hbk⟩ ⟨hk,le_rfl⟩ hbk
  · have hkb := le_of_not_ge hbk
    have hM : AntitoneOn (core K) (Ici k) := by
      apply antitoneOn_of_deriv_nonpos (convex_Ici _)
      · exact fun x hx ↦ (core_deriv K (hk.trans_le hx)).continuousAt.continuousWithinAt
      · exact fun x hx ↦ (core_deriv K (hk.trans_le (interior_subset hx))).differentiableAt.differentiableWithinAt
      · intro x hx
        have hx' : k ≤ x := interior_subset hx
        rw [(core_deriv K (hk.trans_le hx')).deriv,sub_nonpos,← he]
        exact UnivariateML.Gamma.scoreGap_strictAnti.antitoneOn hk (hk.trans_le hx') hx'
    exact hM le_rfl hkb hkb

end UnivariateML.CT1GammaScoreProfile

end
