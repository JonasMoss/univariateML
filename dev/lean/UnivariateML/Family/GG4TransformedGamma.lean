module

public import UnivariateML.Family.GT3TransformedGamma
public import UnivariateML.Generic.GG4FiniteZeros
public import UnivariateML.Generic.GG4NormalEnd

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Finite stationary lists and the all-free transformed-gamma criterion. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GG4TransformedGamma

noncomputable section

variable {n : ℕ}

private def M (x : Fin n → ℝ) (p : ℝ) : ℝ :=
  Gamma.avg (TransformedGamma.powerSample x p)

private def K (x : Fin n → ℝ) (p : ℝ) : ℝ :=
  log (M x p) - p * Gamma.avgLog x

private def W (x : Fin n → ℝ) (p : ℝ) : ℝ :=
  p * deriv (K x) p

-- At a stationary power the fitted shape is the reciprocal of W.
private def comparison (x : Fin n → ℝ) (p : ℝ) : ℝ :=
  K x p - Gamma.scoreGap (W x p)⁻¹

/-- A stationary power with shape and scale chosen by conditional maximization. -/
def Stationary (x : Fin n → ℝ) (p : ℝ) : Prop :=
  0 < p ∧ ∃ k > 0, ∃ a > 0,
    (∀ k' > 0, ∀ a' > 0, TransformedGamma.logLik x k' p a' ≤
      TransformedGamma.logLik x k p a) ∧
    HasDerivAt (fun t ↦ TransformedGamma.logLik x k t a) 0 p

private theorem M_pos (hn : 0 < n) (x : Fin n → ℝ) (p : ℝ) : 0 < M x p := by
  unfold M Gamma.avg
  apply div_pos
  · exact Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  · exact_mod_cast hn

private theorem gap_eq (x : Fin n → ℝ) (p : ℝ) :
    Gamma.jensenGap (TransformedGamma.powerSample x p) = K x p := by
  simp only [Gamma.jensenGap, K, M, Gamma.avgLog, Gamma.avg,
    TransformedGamma.powerSample, log_exp, ← Finset.mul_sum]
  ring

private theorem K_analytic (hn : 0 < n) (x : Fin n → ℝ) (p : ℝ) :
    AnalyticAt ℝ (K x) p := by
  have hm : AnalyticAt ℝ (M x) p := by
    unfold M Gamma.avg TransformedGamma.powerSample
    apply AnalyticAt.div_const
    apply Finset.analyticAt_fun_sum
    intro i _
    exact (analyticAt_id.mul analyticAt_const).rexp'
  exact ((analyticAt_log (M_pos hn x p)).comp hm).sub
    (analyticAt_id.mul analyticAt_const)

private theorem K_deriv (hn : 0 < n) (x : Fin n → ℝ) (p : ℝ) :
    HasDerivAt (K x)
      (Gamma.avg (fun i ↦ exp (p * log (x i)) * log (x i)) / M x p -
        Gamma.avgLog x) p := by
  have hsum := HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦
    (((hasDerivAt_id p).mul_const (log (x i))).exp)
  have hm := hsum.div_const (n : ℝ)
  unfold K
  simpa only [M, Gamma.avg, TransformedGamma.powerSample, id_eq, one_mul] using
    ((hm.log (M_pos hn x p).ne').fun_sub ((hasDerivAt_id p).mul_const (Gamma.avgLog x)))

private theorem W_pos (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) {p : ℝ} (hp : 0 < p) : 0 < W x p := by
  let μ := Gamma.avgLog x
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨i, hi⟩ : ∃ i, log (x i) ≠ μ := by
    by_contra! h
    obtain ⟨i, j, hij⟩ := hne
    exact hij (log_injOn_pos (hx i) (hx j) ((h i).trans (h j).symm))
  have hterm (j : Fin n) :
      0 ≤ (exp (p * log (x j)) - exp (p * μ)) * (log (x j) - μ) := by
    rcases le_total μ (log (x j)) with h | h
    · exact mul_nonneg (sub_nonneg.mpr (exp_le_exp.mpr (mul_le_mul_of_nonneg_left h hp.le)))
        (sub_nonneg.mpr h)
    · exact mul_nonneg_of_nonpos_of_nonpos
        (sub_nonpos.mpr (exp_le_exp.mpr (mul_le_mul_of_nonneg_left h hp.le))) (sub_nonpos.mpr h)
  have hpos : 0 < (exp (p * log (x i)) - exp (p * μ)) * (log (x i) - μ) := by
    rcases lt_or_gt_of_ne hi with h | h
    · exact mul_pos_of_neg_of_neg
        (sub_neg.mpr (exp_lt_exp.mpr (mul_lt_mul_of_pos_left h hp))) (sub_neg.mpr h)
    · exact mul_pos (sub_pos.mpr (exp_lt_exp.mpr (mul_lt_mul_of_pos_left h hp))) (sub_pos.mpr h)
  have hsum := Finset.sum_pos' (fun j _ ↦ hterm j) ⟨i, Finset.mem_univ _, hpos⟩
  have hμ : (∑ i, log (x i)) = (n : ℝ) * μ := by
    dsimp [μ, Gamma.avgLog, Gamma.avg]
    field_simp
  simp only [sub_mul, mul_sub, Finset.sum_sub_distrib, ← Finset.mul_sum,
    ← Finset.sum_mul, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hsum
  rw [hμ] at hsum
  have hcancel : 0 < (∑ i, exp (p * log (x i)) * log (x i)) -
        (∑ i, exp (p * log (x i))) * μ := by
    linarith only [hsum, show exp (p * μ) * (↑n * μ) = ↑n * (exp (p * μ) * μ) by ring]
  rw [W, (K_deriv hn x p).deriv]
  apply mul_pos hp
  apply sub_pos.mpr
  apply (lt_div_iff₀ (M_pos hn x p)).mpr
  dsimp [M, Gamma.avg, TransformedGamma.powerSample]
  apply (lt_div_iff₀ hnR).mpr
  rw [show μ * ((∑ i, exp (p * log (x i))) / n) * n =
    (∑ i, exp (p * log (x i))) * μ by field_simp]
  exact sub_pos.mp hcancel

private theorem comparison_analytic (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) :
    AnalyticOnNhd ℝ (comparison x) (Ioi 0) := by
  intro p hp
  have hK := K_analytic hn x p
  have hW : AnalyticAt ℝ (W x) p := analyticAt_id.mul hK.deriv
  have hw := W_pos hn hx hne hp
  have hi : AnalyticAt ℝ (fun t ↦ (W x t)⁻¹) p := hW.fun_inv hw.ne'
  have hg : AnalyticAt ℝ (Gamma.scoreGap ∘ (fun t ↦ (W x t)⁻¹)) p :=
    AnalyticAt.comp (g := Gamma.scoreGap) (f := fun t ↦ (W x t)⁻¹)
      (GG4ScoreGap.analyticAt_gap (inv_pos.mpr hw)) hi
  exact hK.fun_sub hg

private theorem scale_score (hn : 0 < n) (x : Fin n → ℝ) {p k : ℝ}
    (hp : 0 < p) (hk : 0 < k) :
    HasDerivAt (fun t ↦ TransformedGamma.logLik x k t (TransformedGamma.scale x k p))
      (p⁻¹ - k * deriv (K x) p) p := by
  let a := TransformedGamma.scale x k p
  let L := fun t ↦ TransformedGamma.logLik x k t a
  let F := GBTTrGamma.scaleProfile x k
  have hF : HasDerivAt F (p⁻¹ - k * deriv (K x) p) p := by
    have h₀ := (hasDerivAt_log hp.ne').sub_const (Gamma.avgLog x)
    have h₁ := ((h₀.add_const (k * log k)).sub_const k).sub_const (log (Real.Gamma k))
    unfold F GBTTrGamma.scaleProfile
    simp only [gap_eq]
    exact h₁.fun_sub ((K_analytic hn x p).differentiableAt.hasDerivAt.const_mul k)
  have hL : DifferentiableAt ℝ L p := by
    have hsum : DifferentiableAt ℝ
        (fun t : ℝ ↦ ∑ i, (exp (t * (log (x i) - log a)) -
          k * (t * (log (x i) - log a)))) p :=
      DifferentiableAt.fun_sum fun i _ ↦ by fun_prop
    have h₀ := (Real.hasDerivAt_log hp.ne').differentiableAt.sub_const (log (Real.Gamma k))
    simpa only [L, TransformedGamma.logLik, TransformedGamma.loss, Gamma.avg] using
      (h₀.sub_const (Gamma.avgLog x)).fun_sub (hsum.div_const (n : ℝ))
  have ht : IsLocalMin (fun t ↦ F t - L t) p := by
    apply (show IsMinOn (fun t ↦ F t - L t) (Ioi 0) p from ?_).isLocalMin (Ioi_mem_nhds hp)
    intro t ht
    change F p - L p ≤ F t - L t
    rw [show L p = F p from (GBTTrGamma.scaleProfile_spec hn x hk hp).1, sub_self]
    exact sub_nonneg.mpr ((GBTTrGamma.scaleProfile_spec hn x hk ht).2 a (exp_pos _))
  exact hL.hasDerivAt.congr_deriv (sub_eq_zero.mp
    (ht.hasDerivAt_eq_zero (hF.sub hL.hasDerivAt))).symm

private theorem stationary_iff (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) {p : ℝ} (hp : 0 < p) :
    Stationary x p ↔ comparison x p = 0 := by
  obtain ⟨k, ⟨hk, hg, hm⟩, _⟩ := GBTTrGamma.conditional_score hn hx hne hp
  rw [gap_eq] at hg
  let a := TransformedGamma.scale x k p
  have hfit (k' : ℝ) (hk' : 0 < k') (a' : ℝ) (ha' : 0 < a') :
      TransformedGamma.logLik x k' p a' ≤ TransformedGamma.logLik x k p a := by
    rw [(GBTTrGamma.scaleProfile_spec hn x hk hp).1]
    exact ((GBTTrGamma.scaleProfile_spec hn x hk' hp).2 a' ha').trans (hm hk')
  have hscore := scale_score hn x hp hk
  have hzero : comparison x p = 0 ↔ p⁻¹ - k * deriv (K x) p = 0 := by
    have hw := W_pos hn hx hne hp
    rw [comparison, ← hg, sub_eq_zero]
    constructor
    · intro he
      have hk' := Gamma.scoreGap_strictAnti.injOn hk (inv_pos.mpr hw) he
      rw [hk', W]
      have hd : deriv (K x) p ≠ 0 := by
        intro hz
        simp [W, hz] at hw
      field_simp
      ring
    · intro he
      congr 1
      apply eq_inv_of_mul_eq_one_left
      have hd := sub_eq_zero.mp he
      rw [W, mul_left_comm, ← hd, mul_inv_cancel₀ hp.ne']
  constructor
  · rintro ⟨_, b, hb, c, hc, hbc, hd⟩
    have hu := TransformedGamma.heldPower hn hx hne hp
    have he : (b, c) = (k, a) :=
      hu.unique ⟨⟨hb, hc⟩, fun q hq ↦ hbc q.1 hq.1 q.2 hq.2⟩
        ⟨⟨hk, exp_pos _⟩, fun q hq ↦ hfit q.1 hq.1 q.2 hq.2⟩
    have hb' := congrArg Prod.fst he
    have hc' := congrArg Prod.snd he
    dsimp at hb' hc'
    subst b c
    exact hzero.mpr (hscore.unique hd)
  · intro h
    exact ⟨hp, k, hk, a, exp_pos _, hfit, hscore.congr_deriv (hzero.mp h)⟩

private theorem exists_tail (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) :
    ∃ B > 0, ∀ p > B, ¬ Stationary x p := by
  classical
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ (fun i ↦ log (x i))
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hj' (i : Fin n) := hj i (Finset.mem_univ i)
  let D := log (x j) - Gamma.avgLog x
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨i, hi⟩ : ∃ i, log (x i) < log (x j) := by
    by_contra! h
    obtain ⟨i, l, hil⟩ := hne
    exact hil (log_injOn_pos (hx i) (hx l)
      ((le_antisymm (hj' i) (h i)).trans (le_antisymm (hj' l) (h l)).symm))
  have hsum : (∑ i, log (x i)) < ∑ _i : Fin n, log (x j) :=
    Finset.sum_lt_sum (fun i _ ↦ hj' i) ⟨i, Finset.mem_univ _, hi⟩
  have hD : 0 < D := by
    apply sub_pos.mpr
    apply (div_lt_iff₀ hnR).mpr
    simpa [nsmul_eq_mul, mul_comm] using hsum
  let B := (n : ℝ) * exp (-Gamma.digamma 1) / D
  have hB : 0 < B := div_pos (mul_pos hnR (exp_pos _)) hD
  refine ⟨B, hB, fun p hp hs ↦ ?_⟩
  have hp' := hB.trans hp
  obtain ⟨k, ⟨hk, hg, _⟩, _⟩ := GBTTrGamma.conditional_score hn hx hne hp'
  have hl := GT3TransformedGamma.tail_score_positive hn x j hj' hp' hk hg
    ((div_lt_iff₀ hD).mp hp)
  have hd := scale_score hn x hp' hk
  rw [hd.deriv] at hl
  have hz := (stationary_iff hn hx hne hp').mp hs
  rw [comparison, ← gap_eq, ← hg, sub_eq_zero] at hz
  have he := Gamma.scoreGap_strictAnti.injOn hk (inv_pos.mpr (W_pos hn hx hne hp')) hz
  have hw := W_pos hn hx hne hp'
  rw [he, W] at hl
  have hder : deriv (K x) p ≠ 0 := by
    intro hh
    simp [W, hh] at hw
  have hcancel : (p * deriv (K x) p)⁻¹ * deriv (K x) p = p⁻¹ := by field_simp
  rw [hcancel, sub_self] at hl
  exact (lt_irrefl 0) hl

/-- For every positive lower power cutoff, the list of stationary
profiles above that cutoff is finite. -/
private theorem finite_stationary_above (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) {a : ℝ} (ha : 0 < a) :
    {p | a ≤ p ∧ Stationary x p}.Finite := by
  obtain ⟨B, hB, htail⟩ := exists_tail hn hx hne
  have hne' : ∃ p ∈ Ioi (0 : ℝ), comparison x p ≠ 0 := by
    have hp : 0 < B + 1 := by positivity
    exact ⟨B + 1, hp, fun hz ↦ htail _ (lt_add_one B)
      ((stationary_iff hn hx hne hp).mpr hz)⟩
  refine (GG4FiniteZeros.finite_on_compact (comparison_analytic hn hx hne)
    (convex_Ioi _).isPreconnected isCompact_Icc
    (fun p hp ↦ ha.trans_le (show p ∈ Icc a B from hp).1) hne').subset ?_
  intro p hp
  exact ⟨⟨hp.1, le_of_not_gt fun h ↦ htail p h hp.2⟩,
    (stationary_iff hn hx hne hp.2.1).mp hp.2⟩

private theorem finite_stationary_of_normal_collar (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j)
    (hcollar : ∃ a > 0, ∀ p ∈ Ioo 0 a, ¬ Stationary x p) :
    {p | Stationary x p}.Finite := by
  obtain ⟨a, ha, h⟩ := hcollar
  exact (finite_stationary_above hn hx hne ha).subset fun p hp ↦
    ⟨le_of_not_gt fun hpa ↦ h p ⟨hp.1, hpa⟩ hp, hp⟩

private theorem normal_collar (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    ∃ a > 0, ∀ p ∈ Ioo 0 a, ¬ Stationary x p := by
  let μ := Gamma.avgLog x
  let u (i : Fin n) := log (x i) - μ
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast Nat.ne_of_gt hn
  have hu : Gamma.avg u = 0 := by
    simp only [u, μ, Gamma.avgLog, Gamma.avg, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    field_simp
    ring
  have hun : ∃ i, u i ≠ 0 := by
    by_contra! h
    obtain ⟨i, j, hij⟩ := hne
    exact hij (log_injOn_pos (hx i) (hx j)
      ((sub_eq_zero.mp (h i)).trans (sub_eq_zero.mp (h j)).symm))
  have hE (t : ℝ) : GG4NormalEnd.E u 0 t = exp (-t * μ) * M x t := by
    simp only [GG4NormalEnd.E, u, pow_zero, one_mul, Gamma.avg, M,
      TransformedGamma.powerSample, mul_sub, exp_sub]
    rw [← Finset.sum_div, neg_mul, exp_neg]
    ring
  have hK : K x = fun t ↦ log (GG4NormalEnd.E u 0 t) := by
    funext t
    rw [hE, log_mul (exp_pos _).ne' (M_pos hn x t).ne', log_exp]
    dsimp [K, μ]
    ring
  have hW (t : ℝ) : W x t = t * GG4NormalEnd.E u 1 t / GG4NormalEnd.E u 0 t := by
    have ht : 0 < GG4NormalEnd.E u 0 t := by rw [hE]; exact mul_pos (exp_pos _) (M_pos hn x t)
    rw [W, hK, ((GG4NormalEnd.E_hasDeriv u 0 t).log ht.ne').deriv, mul_div_assoc]
  have he : ∀ᶠ t : ℝ in 𝓝[>] 0, ¬ Stationary x t := by
    filter_upwards [GG4NormalEnd.eventually_comparison_ne hn hu hun, self_mem_nhdsWithin]
      with t ht ht0 hs
    have hp : 0 < t := ht0
    have hpos := W_pos hn hx hne hp
    rw [hW] at hpos
    have hz := (stationary_iff hn hx hne hp).mp hs
    rw [comparison, hK, hW] at hz
    exact ht hpos hz
  exact (nhdsGT_basis 0).mem_iff.mp he

/-- Every stationary power of a nonconstant positive sample belongs to
one finite set, including degenerate stationary roots. -/
theorem finite_stationary (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    {p | Stationary x p}.Finite :=
  finite_stationary_of_normal_collar hn hx hne (normal_collar hn hx hne)

/-- A finite fit exists exactly when an entry of the complete stationary
list reaches the better excluded face, including a tie. Constant data
give unbounded likelihood. -/
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ j : Fin n, (∀ i, log (x i) ≤ log (x j)) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, TransformedGamma.logLik x k' t a' ≤
                TransformedGamma.logLik x k t a) ∧
              max N P ≤ TransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a) := by
  classical
  obtain ⟨j, _, hj'⟩ := Finset.exists_max_image Finset.univ (fun i ↦ log (x i))
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hj i := hj' i (Finset.mem_univ i)
  refine ⟨j, hj, ?_⟩
  intro V N P
  have h := GT3TransformedGamma.criterion hn hx j hj
  refine ⟨fun hne ↦ ?_, h.2⟩
  have hf := finite_stationary hn hx hne
  refine ⟨hf.toFinset, fun t ↦ hf.mem_toFinset, (h.1 hne).trans ?_⟩
  constructor
  · rintro ⟨k, hk, t, ht, a, ha, hm, hd, hv⟩
    exact ⟨k, hk, t, hf.mem_toFinset.mpr ⟨ht, k, hk, a, ha, hm, hd⟩, a, ha, hm, hv⟩
  · rintro ⟨k, hk, t, ht, a, ha, hm, hv⟩
    obtain ⟨ht', b, hb, c, hc, hfit, hd⟩ := hf.mem_toFinset.mp ht
    have he : (k, a) = (b, c) :=
      (TransformedGamma.heldPower hn hx hne ht').unique
        ⟨⟨hk, ha⟩, fun q hq ↦ hm q.1 hq.1 q.2 hq.2⟩
        ⟨⟨hb, hc⟩, fun q hq ↦ hfit q.1 hq.1 q.2 hq.2⟩
    have hk' := congrArg Prod.fst he
    have ha' := congrArg Prod.snd he
    dsimp at hk' ha'
    subst b c
    exact ⟨k, hk, t, ht', a, ha, hm, hd, hv⟩

end
end UnivariateML.GG4TransformedGamma
end
