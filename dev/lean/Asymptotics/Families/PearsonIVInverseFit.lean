module

public import Asymptotics.Families.PearsonIVInverseCompact
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact attainment with fixed power, free scale and free skew

For fixed location, the only competing limits are finite-skew
collapse at an observed threshold and oriented inverse gamma
likelihoods supported strictly on one side of that threshold.
With location also free, compare every threshold and include the
joint collapse and infinite-skew endpoints.

## Deviations

This is a necessary and sufficient variational comparison. It
allows equality at a finite fit and does not provide a numerical
procedure for certifying it. All powers strictly above one half
are covered when held.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {n : ℕ} {x : Fin n → ℝ} {m h B t e : ℝ} {C : Set ℝ}

def Fits (x : Fin n → ℝ) (m : ℝ) (C : Set ℝ) : Prop :=
  ∃ μ ∈ C, ∃ σ > 0, ∃ ν, ∀ b ∈ C, ∀ s > 0, ∀ v, logLik x b s m v ≤ logLik x μ σ m ν

def Beats (x : Fin n → ℝ) (m h : ℝ) (C : Set ℝ) (B : ℝ) : Prop :=
  (∀ t ∈ C, margin x t m = 0 → ∀ ν, Collapse.face x t (ν * h) m ν ≤ B) ∧
  (∀ t ∈ C, ∀ e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp B) ∧
  (∀ t ∈ C, margin x t m = 0 → ∀ e, |e| = 1 → corner x m e t h ≤ exp B)

theorem fits_iff (hn : 0 < n) (hm : 1 / 2 < m) (hc : Policy C m h) :
    Fits x m C ↔ (∀ t ∈ C, 0 ≤ margin x t m) ∧
      ∃ μ ∈ C, ∃ σ > 0, ∃ ν, Beats x m h C (logLik x μ σ m ν) := by
  constructor
  · rintro ⟨μ,hμ,σ,hs,ν,hu⟩
    constructor
    · intro t ht
      by_contra! hneg
      obtain ⟨s, hs', hl⟩ := scale_unbounded x t ν hm (sub_neg.mp hneg) (logLik x μ σ m ν)
      exact hl.not_ge (hu t ht s hs' ν)
    refine ⟨μ,hμ,σ,hs,ν,?_,?_,?_⟩
    · intro t ht he v
      apply le_of_tendsto (Collapse.path_limit he (v*h) v)
      filter_upwards [self_mem_nhdsWithin] with s hs'
      rw [← mul_assoc]
      exact hu _ (hc.path _ ht _) _ hs' _
    · intro t ht e he w hw
      have hl := limit (l := 𝓝[>] (0:ℝ)) (M := fun _ ↦ t) (W := fun _ ↦ w) hm he
        tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ hw) hw tendsto_const_nhds x
      apply le_of_tendsto hl
      filter_upwards [self_mem_nhdsWithin] with d hd
      exact exp_le_exp.mpr (hu _ ht _ (mul_pos hd hw) _)
    intro t ht hk e he
    apply le_of_tendsto (path_limit hm he hk h)
    filter_upwards [self_mem_nhdsWithin] with d hd
    exact exp_le_exp.mpr (hu _ (hc.path _ ht _) _ (mul_pos hd hd) _)
  rintro ⟨hmar,μ,hμ,σ,hs,ν,hf,hi,hj⟩
  by_cases ha : ∀ b ∈ C, ∀ s > 0, ∀ v, logLik x b s m v ≤ logLik x μ σ m ν
  · exact ⟨μ,hμ,σ,hs,ν,ha⟩
  push Not at ha
  obtain ⟨b,hb,s,hs',v,hbetter⟩ := ha
  let B := logLik x b s m v
  have hk := compact hn hm hc (B := B) ⟨hmar,
    fun t ht he u ↦ (hf t ht he u).trans_lt hbetter,
    fun t ht e he w hw ↦ (hi t ht e he w hw).trans_lt (exp_lt_exp.mpr hbetter),
    fun t ht hk e he ↦ (hj t ht hk e he).trans_lt (exp_lt_exp.mpr hbetter)⟩
  have hl (a) (ha : a ∈ C) (r) (hr : 0 < r) (u) (hle : B ≤ logLik x a r m u) :
      ∃ p ∈ level x m C B, logLik x a r m u = scoreAt x m p := by
    obtain ⟨p,hp,hw,hd,he,hs'',hv⟩ := repr a u hr
    have hval : logLik x a r m u = scoreAt x m p := by rw [scoreAt, hp, hs'', hv]
    exact ⟨p,⟨hp.symm ▸ ha,hw,hd,he,hle.trans_eq hval⟩,hval⟩
  obtain ⟨p,hp,_⟩ := hl b hb s hs' v le_rfl
  have hcont : ContinuousOn (scoreAt x m) (level x m C B) :=
    fun _ h ↦ (score_cont hm h.2.2.1.1 h.2.1 x).continuousWithinAt
  obtain ⟨q,hq,hmax⟩ := hk.exists_isMaxOn ⟨p,hp⟩ hcont
  refine ⟨q.1,hq.1,scale q,mul_pos hq.2.2.1.1 hq.2.1,skew q, fun a ha r hr u ↦ ?_⟩
  rcases le_total B (logLik x a r m u) with h|h
  · obtain ⟨z,hz,hval⟩ := hl a ha r hr u h
    exact hval.trans_le (hmax hz)
  exact h.trans hq.2.2.2.2

theorem hit_of_critical (hn : 0 < n) (hm : 1 / 2 < m) (hk : margin x t m = 0) :
    ∃ j, x j = t := by
  by_contra! h
  have h' : (Finset.univ.filter fun i ↦ x i ≠ t) = Finset.univ :=
    Finset.filter_true_of_mem fun i _ ↦ h i
  rw [margin,h',Finset.card_univ,Fintype.card_fin] at hk
  have hn' : (0:ℝ) < n := by positivity
  nlinarith

theorem corner_held (hn : 0 < n) (hm : 1 / 2 < m) (hk : margin x t m = 0) (e : ℝ) :
    corner x m e t 0 = 0 := by
  obtain ⟨j,hj⟩ := hit_of_critical hn hm hk
  unfold corner
  exact Finset.prod_eq_zero (Finset.mem_univ j) (by simp [hj,endpoint])

theorem unsupported {w : ℝ} (hu : ¬∀ i, 0 < e * (x i - t)) :
    Vlike x t e m w = 0 := by
  push Not at hu
  obtain ⟨j,hj⟩ := hu
  unfold Vlike
  exact Finset.prod_eq_zero (Finset.mem_univ j) (by simp [vDensity,endpoint,hj.not_gt])

/-- Fixed location, free positive scale and unrestricted skew. -/
theorem scale_skew_iff (hn : 0 < n) (hm : 1 / 2 < m) (x : Fin n → ℝ) (t : ℝ) :
    (∃ σ > 0, ∃ ν, ∀ s > 0, ∀ v, logLik x t s m v ≤ logLik x t σ m ν) ↔
    0 ≤ margin x t m ∧ ∃ σ > 0, ∃ ν,
      (margin x t m = 0 → ∀ v, Collapse.face x t 0 m v ≤ logLik x t σ m ν) ∧
      (∀ e, |e| = 1 → (∀ i, 0 < e * (x i - t)) → ∀ w > 0,
        Vlike x t e m w ≤ exp (logLik x t σ m ν)) := by
  have hc : Policy {t} m 0 := ⟨isClosed_singleton,by simp,Or.inr ⟨rfl,by simp⟩⟩
  have hh := fits_iff (x := x) hn hm hc
  simp only [Fits,Beats,Set.mem_singleton_iff,exists_eq_left,forall_eq,mul_zero] at hh
  rw [hh]
  apply and_congr_right
  intro _
  refine exists_congr fun σ ↦ and_congr_right fun _ ↦ exists_congr fun ν ↦
    and_congr_right fun _ ↦ ?_
  constructor
  · exact fun ⟨hi,_⟩ e he _ ↦ hi e he
  intro hh
  constructor
  · intro e he w hw
    by_cases hu : ∀ i, 0 < e * (x i - t)
    · exact hh e he hu w hw
    rw [unsupported hu]
    exact (exp_pos _).le
  intro hk e _
  rw [corner_held hn hm hk]
  exact (exp_pos _).le

/-- Free location, free positive scale and unrestricted skew. -/
theorem location_scale_skew_iff (hn : 0 < n) (hm : 1 / 2 < m) (x : Fin n → ℝ) :
    (∃ μ σ : ℝ, 0 < σ ∧ ∃ ν, ∀ b : ℝ, ∀ s > 0, ∀ v,
      logLik x b s m v ≤ logLik x μ σ m ν) ↔
    (∀ t, 0 ≤ margin x t m) ∧ ∃ μ σ : ℝ, 0 < σ ∧ ∃ ν,
      (∀ t, margin x t m = 0 → ∀ v, Collapse.face x t (v / (2*m)) m v ≤ logLik x μ σ m ν) ∧
      (∀ t e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp (logLik x μ σ m ν)) ∧
      (∀ t, margin x t m = 0 → ∀ e, |e| = 1 →
        corner x m e t (1 / (2*m)) ≤ exp (logLik x μ σ m ν)) := by
  have hc : Policy univ m (1 / (2*m)) := ⟨isClosed_univ,by simp,Or.inl rfl⟩
  simpa [Fits,Beats,div_eq_mul_inv] using fits_iff (x := x) hn hm hc

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
