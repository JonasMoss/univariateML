module

public import UnivariateML.Family.TiesParalogistic
public import UnivariateML.Generic.AE3WeightedChart

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Real MeasureTheory ContinuousLinearMap
open scoped Topology

namespace UnivariateML.J3Paralogistic

variable {n : ℕ}

private noncomputable def density (δ s a t : ℝ) : ℝ :=
  log a + log a - log t + a * (δ * log (t / s)) -
    (a + 1) * BurrHeld.softplus (a * (δ * log (t / s)))

private noncomputable def score (δ s a t : ℝ) : ℝ :=
  let u := exp (a * (δ * log (t / s)))
  (δ * a - 1 - δ * a * (a + 1) * (u / (1 + u))) / t

private theorem density_deriv (δ : ℝ) {s a t : ℝ} (hs : 0 < s) (ht : 0 < t) :
    HasDerivAt (density δ s a) (score δ s a t) t := by
  have hd : HasDerivAt (fun r : ℝ ↦ log (r / s)) t⁻¹ t := by
    convert ((hasDerivAt_id t).div_const s).log (div_pos ht hs).ne' using 1
    simp only [id_eq]
    field_simp
    simp [id_eq, ht.ne']
  have he := ((hd.const_mul δ).const_mul a).exp
  have hl := (he.const_add 1).log (by positivity : 1 + exp (a * (δ * log (t / s))) ≠ 0)
  convert (((hasDerivAt_log ht.ne').neg.const_add (log a + log a)).add
    ((hd.const_mul δ).const_mul a)).sub (hl.const_mul (a + 1)) using 1
  · ext r
    rfl
  · unfold score
    dsimp
    field_simp
    ring

private theorem score_identifies (δ : ℝ) (hδ : δ = 1 ∨ δ = -1)
    {s a b : ℝ} (hs : 0 < s) (ha : 0 < a) (hb : 0 < b)
    (he : ∀ t > 0, score δ s a t = score δ s b t) : a = b := by
  have hsq : δ * δ = 1 := by rcases hδ with h | h <;> norm_num [h]
  let r (u : ℝ) := s * exp (δ * u)
  have hr (u : ℝ) : 0 < r u := mul_pos hs (exp_pos _)
  have hlog (u : ℝ) : δ * log (r u / s) = u := by
    have h : r u / s = exp (δ * u) := by dsimp [r]; field_simp
    rw [h, log_exp, ← mul_assoc, hsq, one_mul]
  have hlimit (c : ℝ) (hc : 0 < c) :
      Tendsto (fun u ↦ r u * score δ s c (r u)) atBot (𝓝 (δ * c - 1)) := by
    have h := tendsto_exp_atBot.comp ((tendsto_const_mul_atBot_of_pos hc).mpr tendsto_id)
    have hq := h.div (h.const_add 1) (by norm_num : 1 + (0 : ℝ) ≠ 0)
    have hL := (hq.const_mul (δ * c * (c + 1))).const_sub (δ * c - 1)
    convert hL using 1
    · ext u
      dsimp [score]
      rw [hlog]
      field_simp [(hr u).ne']
    · simp
  have eq : (fun u ↦ r u * score δ s a (r u)) = fun u ↦ r u * score δ s b (r u) :=
    funext fun u ↦ congrArg (fun t ↦ r u * t) (he _ (hr u))
  have ht := hlimit a ha
  rw [eq] at ht
  have he' := tendsto_nhds_unique ht (hlimit b hb)
  rcases hδ with h | h <;> rw [h] at he' <;> linarith

private theorem weighted_unique (δ : ℝ) (hδ : δ = 1 ∨ δ = -1)
    {s : ℝ} (hs : 0 < s) (hn : 2 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      ∀ a b : ℝ, a ∈ Ioi (0 : ℝ) → b ∈ Ioi (0 : ℝ) →
      IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * density δ s c (x i)) (Ioi 0) a →
      IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * density δ s c (x i)) (Ioi 0) b → a = b := by
  let P := Fin 1 → ℝ
  let U : Set (P × ℝ) := {z | 0 < z.1 0 ∧ 0 < z.2}
  let f (z : P × ℝ) := density δ s (z.1 0) z.2
  let d (z : P × ℝ) := score δ s (z.1 0) z.2
  let ev : P × ℝ →L[ℝ] ℝ := (ContinuousLinearMap.proj 0).comp
    (ContinuousLinearMap.fst ℝ P ℝ)
  have ho : IsOpen U :=
    (isOpen_lt continuous_const ev.continuous).inter (isOpen_lt continuous_const continuous_snd)
  have han (z : P × ℝ) (hz : z ∈ U) :
      AnalyticAt ℝ (fun y : P × ℝ ↦ exp (y.1 0 * (δ * log (y.2 / s)))) z := by
    have ht := (ContinuousLinearMap.snd ℝ P ℝ).analyticAt z
    have hl := (analyticAt_log (div_pos hz.2 hs)).comp (g := log) (x := z)
      (ht.div analyticAt_const hs.ne')
    exact ((ev.analyticAt z).mul (analyticAt_const.mul hl)).rexp'
  have hf : AnalyticOnNhd ℝ f U := by
    intro z hz
    have ha := ev.analyticAt z
    have ht := (ContinuousLinearMap.snd ℝ P ℝ).analyticAt z
    have hl := (analyticAt_log hz.1).comp (g := log) (x := z) ha
    have hx := (analyticAt_log hz.2).comp (g := log) (x := z) ht
    have hr := (analyticAt_log (div_pos hz.2 hs)).comp (g := log) (x := z)
      (ht.div analyticAt_const hs.ne')
    have he := (analyticAt_log (by positivity : 0 < 1 + exp (z.1 0 * (δ * log (z.2 / s))))).comp
      (g := log) (x := z) (analyticAt_const.add (han z hz))
    exact (((hl.add hl).sub hx).add (ha.mul (analyticAt_const.mul hr))).sub
      ((ha.add analyticAt_const).mul he)
  have hd : AnalyticOnNhd ℝ d U := by
    intro z hz
    have ha := ev.analyticAt z
    have ht := (ContinuousLinearMap.snd ℝ P ℝ).analyticAt z
    have he := han z hz
    have hq := he.div (analyticAt_const.add he)
      (by positivity : 1 + exp (z.1 0 * (δ * log (z.2 / s))) ≠ 0)
    exact (((analyticAt_const.mul ha).sub analyticAt_const).sub
      (((analyticAt_const.mul ha).mul (ha.add analyticAt_const)).mul hq)).div ht hz.2.ne'
  have hconn (p q : P) : IsPreconnected {t | (p,t) ∈ U ∧ (q,t) ∈ U} := by
    by_cases hp : 0 < p 0 ∧ 0 < q 0
    · have he : {t | (p,t) ∈ U ∧ (q,t) ∈ U} = Ioi 0 := by ext t; simp [U, hp.1, hp.2]
      rw [he]
      exact (convex_Ioi (0 : ℝ)).isPreconnected
    · have he : {t | (p,t) ∈ U ∧ (q,t) ∈ U} = ∅ := by
        ext t
        exact ⟨fun ht ↦ (hp ⟨ht.1.1, ht.2.1⟩).elim, False.elim⟩
      rw [he]
      exact isPreconnected_empty
  have hident (p q : P) (hne : p ≠ q) (h : ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U) :
      ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U ∧ d (p,t) ≠ d (q,t) := by
    obtain ⟨t, hp, hq⟩ := h
    by_contra! hc
    apply hne
    have he := score_identifies δ hδ hs hp.1 hq.1
      (fun u hu ↦ hc u ⟨hp.1, hu⟩ ⟨hq.1, hu⟩)
    funext i
    fin_cases i
    exact he
  have H := AE3WeightedChart.ae_unique_of_analytic_score (m := 1) (by omega)
    ho hf.continuousOn hd (c := fun _ ↦ 0) continuousOn_const
    (fun _ _ hz ↦ density_deriv δ hs hz.2) hconn hident w hw
  filter_upwards [H] with x hx hxpos a b ha hb hma hmb
  have hwinner (c : ℝ) (hc : 0 < c)
      (hm : IsMaxOn (fun a ↦ ∑ i, (w i : ℝ) * density δ s a (x i)) (Ioi 0) c) :
      UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x (fun _ ↦ c) := by
    refine ⟨fun i ↦ ⟨hc, hxpos i⟩, fun q hq ↦ ?_⟩
    have hq0 : 0 < q 0 := (hq ⟨0, by omega⟩).1
    simpa [AE3WeightedChart.likelihood, f] using hm hq0
  exact congrFun (hx _ _ (hwinner a ha hma) (hwinner b hb hmb)) 0

private theorem occupied_count (x : Fin n → ℝ) (h : 4 ≤ (Finset.univ.image x).card) :
    2 < n := by
  have hle := Finset.card_image_le (s := (Finset.univ : Finset (Fin n))) (f := x)
  simp only [Finset.card_univ, Fintype.card_fin] at hle
  omega

/-- Atlas paralogis, scale, uniqueness: fixed-count almost-everywhere
uniqueness on four or more levels, and the named exact two-winner crossing. -/
theorem held_scale {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ∀ a b : ℝ, a ∈ Ioi (0 : ℝ) → b ∈ Ioi (0 : ℝ) →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * BurrHeld.logDensity c c s (x i)) (Ioi 0) a →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) * BurrHeld.logDensity c c s (x i)) (Ioi 0) b →
        a = b) ∧
    (∃! r, r ∈ Ioo (3 / 1000 : ℝ) (5 / 1000) ∧
      ∃ a ∈ Icc (2 : ℝ) 4, ∃ b ∈ Icc (6500 : ℝ) 10000,
        {k ∈ Ioi 0 | IsMaxOn (fun t ↦ Paralogistic.logLik
          (fun i ↦ exp (Paralogistic.tieLogs r i)) t 1) (Ioi 0) k} = {a, b}) := by
  refine ⟨?_, TiesParalogistic.held_scale_global_tie⟩
  by_cases hn : 2 < n
  · filter_upwards [weighted_unique 1 (Or.inl rfl) hs hn w hw] with x hx hp _ a b ha hb hma hmb
    exact hx hp a b ha hb (by simpa [density, BurrHeld.logDensity] using hma)
      (by simpa [density, BurrHeld.logDensity] using hmb)
  · filter_upwards [] with x _ h
    exact (hn (occupied_count x h)).elim

/-- Atlas invparalogis, scale, uniqueness: fixed-count almost-everywhere
uniqueness on four or more levels, and the reciprocal exact crossing. -/
theorem inverse_held_scale {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ∀ a b : ℝ, a ∈ Ioi (0 : ℝ) → b ∈ Ioi (0 : ℝ) →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) *
          (log c + log c - log (x i) + c * log (s / x i) -
            (c + 1) * BurrHeld.softplus (c * log (s / x i)))) (Ioi 0) a →
        IsMaxOn (fun c ↦ ∑ i, (w i : ℝ) *
          (log c + log c - log (x i) + c * log (s / x i) -
            (c + 1) * BurrHeld.softplus (c * log (s / x i)))) (Ioi 0) b → a = b) ∧
    (∃! r, r ∈ Ioo (3 / 1000 : ℝ) (5 / 1000) ∧
      ∃ a ∈ Icc (2 : ℝ) 4, ∃ b ∈ Icc (6500 : ℝ) 10000,
        {k ∈ Ioi 0 | IsMaxOn (fun t ↦ InvParalogistic.logLik
          (fun i ↦ exp (-(Paralogistic.tieLogs r i))) t 1) (Ioi 0) k} = {a, b}) := by
  refine ⟨?_, TiesParalogistic.inverse_held_scale_global_tie⟩
  by_cases hn : 2 < n
  · filter_upwards [weighted_unique (-1) (Or.inr rfl) hs hn w hw] with x hx hp _ a b ha hb hma hmb
    have he (t : ℝ) (ht : 0 < t) : (-1 : ℝ) * log (t / s) = log (s / t) := by
      rw [log_div ht.ne' hs.ne', log_div hs.ne' ht.ne']
      ring
    exact hx hp a b ha hb (by simpa only [density, he _ (hp _)] using hma)
      (by simpa only [density, he _ (hp _)] using hmb)
  · filter_upwards [] with x _ h
    exact (hn (occupied_count x h)).elim

end UnivariateML.J3Paralogistic

end
