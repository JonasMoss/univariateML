module

public import Asymptotics.Families.PearsonIVCollapse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact equality comparisons for Pearson IV scale collapse

A point beating every excluded face strictly has compact likelihood
superlevel. A point merely tying one of the best excluded faces is
also sufficient for attainment. If it is not maximal, an improvement
gives the required strict comparison.

## Deviations

The criterion requires an actual finite witness for weak comparison.
It is not an algorithm for deciding a numerical tie. Both shape
parameters are fixed and the scale is positive.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Collapse

variable {n : ℕ} {x : Fin n → ℝ} {m ν h B : ℝ} {C : Set ℝ}

def Fits (x : Fin n → ℝ) (m ν : ℝ) (C : Set ℝ) : Prop :=
  ∃ μ ∈ C, ∃ σ : ℝ, 0 < σ ∧ ∀ b ∈ C, ∀ t : ℝ, 0 < t →
    logLik x b t m ν ≤ logLik x μ σ m ν

def adequate (x : Fin n → ℝ) (m ν : ℝ) (C : Set ℝ) (B : ℝ) :=
  {p : ℝ × ℝ | p.1 ∈ C ∧ 0 < p.2 ∧ B ≤ logLik x p.1 p.2 m ν}

private theorem bounded (hn : 0 < n) (hm : 1 / 2 < m) :
    Bornology.IsBounded (adequate x m ν C B) := by
  let d := exp (2 * (ceilingTerm m ν - B/n))
  have hd : 0 < d := exp_pos _
  apply isBounded_iff_forall_norm_le.mpr
  refine ⟨‖x‖ + sqrt d, ?_⟩
  rintro ⟨μ, σ⟩ ⟨_, hs, hb⟩
  change 0 < σ at hs
  have hne : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨i, _, hmax⟩ := Finset.exists_max_image Finset.univ
    (fun j ↦ logDensity μ σ m ν (x j)) Finset.univ_nonempty
  have hle : B / n ≤ logDensity μ σ m ν (x i) := by
    rw [div_le_iff₀' (by positivity)]
    refine hb.trans ?_
    simpa only [logLik, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
      using (Finset.sum_le_sum hmax)
  have hh : σ^2 + (x i - μ)^2 ≤ d := by
    unfold d
    apply (log_le_iff_le_exp (by positivity)).mp
    have hu := hle.trans (density_upper (x i) μ ν m σ)
    linarith [log_quadratic hs (x i - μ), mul_le_mul_of_nonneg_right hm.le
      (log_nonneg (le_add_of_nonneg_right (sq_nonneg ((x i - μ)/σ))))]
  have ha : |x i - μ| ≤ sqrt d := by
    rw [← sqrt_sq_eq_abs]
    exact sqrt_le_sqrt ((le_add_of_nonneg_left (sq_nonneg _)).trans hh)
  have hx : |x i| ≤ ‖x‖ := by rw [← Real.norm_eq_abs]; exact norm_le_pi_norm x i
  rw [Prod.norm_def, max_le_iff, Real.norm_eq_abs, Real.norm_eq_abs, abs_of_pos hs]
  constructor
  · convert (abs_sub (x i) (x i - μ)).trans (add_le_add hx ha) using 2
    ring
  exact (le_sqrt_of_sq_le ((le_add_of_nonneg_right (sq_nonneg _)).trans hh)).trans
    (le_add_of_nonneg_left (norm_nonneg _))

private theorem closed (hc : IsClosed C)
    (hc' : ∀ t ∈ C, ∀ μ ∈ C, ∀ σ > 0, central m ν ((μ - t) / σ) ≤ central m ν h)
    (hm : ∀ t ∈ C, 0 ≤ margin x t m)
    (hf : ∀ t ∈ C, margin x t m = 0 → face x t h m ν < B) :
    IsClosed (adequate x m ν C B) := by
  apply IsSeqClosed.isClosed
  intro p q hp hq
  have ht : q.1 ∈ C := hc.mem_of_tendsto hq.fst_nhds (.of_forall fun j ↦ (hp j).1)
  have hs : 0 ≤ q.2 := ge_of_tendsto hq.snd_nhds (.of_forall fun j ↦ (hp j).2.1.le)
  rcases hs.eq_or_lt with h0|h0
  · have hz : Tendsto (fun j ↦ (p j).2) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨h0.symm ▸ hq.snd_nhds, .of_forall fun j ↦ (hp j).2.1⟩
    have hf' : Tendsto (fun j ↦ smoothPart x q.1 h m ν (p j).1 (p j).2) atTop
        (𝓝 (face x q.1 h m ν)) :=
      (smooth_cont x q.1 h m ν).tendsto.comp
        (hq.fst_nhds.prodMk_nhds (tendsto_nhds_of_tendsto_nhdsWithin hz))
    have hu : ∀ᶠ j in atTop, B ≤ smoothPart x q.1 h m ν (p j).1 (p j).2 +
        margin x q.1 m * log (p j).2 := by
      filter_upwards [hq.fst_nhds.eventually (eventually_near x q.1)] with j hj
      exact (hp j).2.2.trans (upper (hp j).2.1 hj
        (hc' _ ht _ (hp j).1 _ (hp j).2.1))
    exfalso
    rcases (hm _ ht).eq_or_lt with he|he
    · simp only [← he, zero_mul, add_zero] at hu
      exact (hf _ ht he.symm).not_ge (ge_of_tendsto hf' hu)
    obtain ⟨j,h1,h2,h3⟩ := (hu.and ((hf'.eventually
      (eventually_lt_nhds (lt_add_one _))).and ((Real.tendsto_log_nhdsGT_zero.comp hz).eventually
        (eventually_lt_atBot ((B - face x q.1 h m ν - 1) / margin x q.1 m))))).exists
    have hl := (lt_div_iff₀' he).mp h3
    dsimp [Function.comp] at hl
    linarith
  have hcont : ContinuousAt (fun p : ℝ × ℝ ↦ logLik x p.1 p.2 m ν) q := by
    unfold logLik logDensity tilt
    fun_prop (disch := positivity)
  exact ⟨ht, h0, ge_of_tendsto (hcont.tendsto.comp hq) (.of_forall fun j ↦ (hp j).2.2)⟩

theorem fits_iff (hn : 0 < n) (hp : 1 / 2 < m) (hc : IsClosed C)
    (hc' : ∀ t ∈ C, ∀ μ ∈ C, ∀ σ > 0, central m ν ((μ - t) / σ) ≤ central m ν h)
    (hpath : ∀ t ∈ C, ∀ σ > 0, t + σ * h ∈ C) :
    Fits x m ν C ↔ (∀ t ∈ C, 0 ≤ margin x t m) ∧
      ∃ μ ∈ C, ∃ σ > 0, ∀ t ∈ C, margin x t m = 0 → face x t h m ν ≤ logLik x μ σ m ν := by
  constructor
  · rintro ⟨μ, hμ, σ, hs, hu⟩
    constructor
    · intro t ht
      by_contra! hneg
      obtain ⟨s, hs', hl⟩ := scale_unbounded x t ν hp (sub_neg.mp hneg) (logLik x μ σ m ν)
      exact hl.not_ge (hu t ht s hs')
    refine ⟨μ,hμ,σ,hs,fun t ht he ↦ ?_⟩
    exact le_of_tendsto (path_limit he h ν)
      (eventually_mem_nhdsWithin.mono fun s hs ↦ hu _ (hpath t ht s hs) s hs)
  rintro ⟨hm, μ, hμ, σ, hs, hu⟩
  by_cases ha : ∀ b ∈ C, ∀ s : ℝ, 0 < s → logLik x b s m ν ≤ logLik x μ σ m ν
  · exact ⟨μ,hμ,σ,hs,ha⟩
  push Not at ha
  obtain ⟨b, hb, s, hs', hbetter⟩ := ha
  let B := logLik x b s m ν
  let K := adequate x m ν C B
  have hf (t) (ht : t ∈ C) (he : margin x t m = 0) : face x t h m ν < B :=
    (hu t ht he).trans_lt hbetter
  have hk : IsCompact K := Metric.isCompact_iff_isClosed_bounded.mpr
    ⟨closed hc hc' hm hf, bounded hn hp⟩
  have hcont : ContinuousOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2 m ν) K := by
    intro p h
    have hs : 0 < p.2 := h.2.1
    apply ContinuousAt.continuousWithinAt
    unfold logLik logDensity tilt
    fun_prop (disch := positivity)
  obtain ⟨p, hp', hmax⟩ := hk.exists_isMaxOn ⟨(b,s),hb,hs',le_rfl⟩ hcont
  refine ⟨p.1,hp'.1,p.2,hp'.2.1,fun a ha u hu' ↦ ?_⟩
  rcases le_total B (logLik x a u m ν) with h|h
  · exact @hmax (a,u) ⟨ha,hu',h⟩
  exact h.trans hp'.2.2

theorem scale_iff (hn : 0 < n) (x : Fin n → ℝ) (μ ν : ℝ) (hm : 1 / 2 < m) :
    (∃ σ > 0, IsMaxOn (fun t ↦ logLik x μ t m ν) (Ioi 0) σ) ↔
    0 ≤ margin x μ m ∧ ∃ σ > 0, margin x μ m = 0 → face x μ 0 m ν ≤ logLik x μ σ m ν := by
  have h := fits_iff (x := x) (ν := ν) (h := 0) hn hm (isClosed_singleton (x := μ))
    (by simp) (by simp)
  simp only [Fits, Set.mem_singleton_iff, exists_eq_left, forall_eq] at h
  refine Iff.trans ?_ h
  exact ⟨fun ⟨σ, hs, hu⟩ ↦ ⟨σ, hs, fun t ht ↦ hu ht⟩,
    fun ⟨σ, hs, hu⟩ ↦ ⟨σ, hs, fun t ht ↦ hu t ht⟩⟩

theorem location_scale_iff (hn : 0 < n) (x : Fin n → ℝ) (ν : ℝ) (hm : 1 / 2 < m) :
    (∃ μ σ : ℝ, 0 < σ ∧ ∀ b t : ℝ, 0 < t → logLik x b t m ν ≤ logLik x μ σ m ν) ↔
    (∀ t, 0 ≤ margin x t m) ∧ ∃ μ σ : ℝ, 0 < σ ∧ ∀ t, margin x t m = 0 →
      face x t (ν/(2*m)) m ν ≤ logLik x μ σ m ν := by
  simpa [Fits] using fits_iff (x := x) (ν := ν) (h := ν/(2*m)) hn hm isClosed_univ
    (fun _ _ _ _ _ _ ↦ central_max hm ν _) (by simp)

end Collapse

end
end Asymptotics.PearsonIV.Mixed
end
