module

public import UnivariateML.Family.TiesParalogisticJoint
public import UnivariateML.Family.ExpSumSeparation
public import UnivariateML.Generic.AE5Weighted

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Fixed-count uniqueness and the exact two-level paralogistic crossings. -/

@[expose] public section

namespace UnivariateML.J4Paralogistic

open Set Filter Real
open scoped Topology

open MeasureTheory ExpSumSeparation
open scoped BigOperators

noncomputable section

private abbrev Params := ℝ × ℝ

private def support : Set (Params × ℝ) := {z | z.1 ∈ Weibull.domain ∧ 0 < z.2}

private def logDensity (inverse : Bool) (z : Params × ℝ) : ℝ :=
  let a := z.1.1
  let s := z.1.2
  if inverse then
    (log a + log a + a * log s) + invburrKernel a a s z.2
  else
    (log a + log a - a * log s) + gb2Kernel 0 a a 1 s z.2

private theorem support_open : IsOpen support :=
  ((isOpen_lt continuous_const continuous_fst.fst).inter
    (isOpen_lt continuous_const continuous_fst.snd)).inter
    (isOpen_lt continuous_const continuous_snd)

private theorem density_analytic (inverse : Bool) :
    AnalyticOnNhd ℝ (logDensity inverse) support := by
  intro z hz
  have hA : 0 < z.1.1 := hz.1.1
  have hS : 0 < z.1.2 := hz.1.2
  have hX : 0 < z.2 := hz.2
  let a : Params × ℝ → ℝ := fun p ↦ p.1.1
  let s : Params × ℝ → ℝ := fun p ↦ p.1.2
  let x : Params × ℝ → ℝ := Prod.snd
  have af := (ContinuousLinearMap.fst ℝ Params ℝ).analyticAt z
  have aa : AnalyticAt ℝ a z :=
    ((ContinuousLinearMap.fst ℝ ℝ ℝ).analyticAt z.1).comp af
  have as' : AnalyticAt ℝ s z :=
    ((ContinuousLinearMap.snd ℝ ℝ ℝ).analyticAt z.1).comp af
  have ax : AnalyticAt ℝ x z := (ContinuousLinearMap.snd ℝ Params ℝ).analyticAt z
  have la : AnalyticAt ℝ (fun q ↦ log (a q)) z :=
    (analyticAt_log hA).comp (g := log) (x := z) aa
  have ls : AnalyticAt ℝ (fun q ↦ log (s q)) z :=
    (analyticAt_log hS).comp (g := log) (x := z) as'
  have lx : AnalyticAt ℝ (fun q ↦ log (x q)) z :=
    (analyticAt_log hX).comp (g := log) (x := z) ax
  have aone : AnalyticAt ℝ (fun _ : Params × ℝ ↦ (1 : ℝ)) z := analyticAt_const
  have logOnePlus {e : Params × ℝ → ℝ} (he : AnalyticAt ℝ e z) (h : 0 < 1 + e z) :
      AnalyticAt ℝ (fun q ↦ log (1 + e q)) z :=
    (analyticAt_log h).comp (g := log) (x := z) (aone.add he)
  cases inverse
  · have hf := (aa.neg.mul ls).rexp'.mul (aa.mul lx).rexp'
    have hfpos : 0 < 1 + exp (-(a z) * log (s z)) * exp (a z * log (x z)) := add_pos zero_lt_one
      (mul_pos (exp_pos (-(a z) * log (s z))) (exp_pos (a z * log (x z))))
    have ht := logOnePlus hf hfpos
    apply (((la.add la).sub (aa.mul ls)).add
      (((aa.sub aone).mul lx).sub ((aone.add aa).mul ht))).congr
    exact Filter.Eventually.of_forall fun q ↦ by
      change (_ + (_ - _)) = logDensity false q
      simp [logDensity, gb2Kernel, a, s, x]
  · have hf := (aa.mul (ls.sub lx)).rexp'
    have ht := logOnePlus hf (add_pos zero_lt_one (exp_pos (a z * (log (s z) - log (x z)))))
    apply (((la.add la).add (aa.mul ls)).add
      (((aa.neg.sub aone).mul lx).sub ((aa.add aone).mul ht))).congr
    exact Filter.Eventually.of_forall fun q ↦ by
      change (_ + (_ - _)) = logDensity true q
      rfl

private theorem score_eq_deriv (inverse : Bool) {p : Params} {t : ℝ}
    (ht : (p, t) ∈ support) :
    AE5Weighted.score (logDensity inverse) p t =
      deriv (fun x ↦ logDensity inverse (p,x)) t := by
  have ha : HasDerivAt (fun x : ℝ ↦ (p,x)) (0,1) t :=
    (hasDerivAt_const t p).prodMk (hasDerivAt_id t)
  have h := (density_analytic inverse _ ht).differentiableAt.hasFDerivAt
  exact (h.comp_hasDerivAt t ha).deriv.symm

private theorem score_identifies (inverse : Bool) (p q : Params) (s : Finset ℝ)
    (hs : 4 ≤ s.card)
    (he : ∀ t ∈ s, (p, t) ∈ support ∧ (q, t) ∈ support ∧
      AE5Weighted.score (logDensity inverse) p t = AE5Weighted.score (logDensity inverse) q t) :
    p = q := by
  obtain ⟨t, ht⟩ := Finset.card_pos.mp (by omega : 0 < s.card)
  have hp : p ∈ Weibull.domain := (he t ht).1.1
  have hq : q ∈ Weibull.domain := (he t ht).2.1.1
  have hpos (u : ℝ) (hu : u ∈ s) : 0 < u := (he u hu).1.2
  have hd (u : ℝ) (hu : u ∈ s) := (score_eq_deriv inverse (he u hu).1).symm.trans
    ((he u hu).2.2.trans (score_eq_deriv inverse (he u hu).2.1))
  cases inverse
  · obtain ⟨ha, _, hscale⟩ := burr_separation hp.1 hp.1 hp.2 hq.1 hq.1 hq.2 s hs hpos
      (fun u hu ↦ by simpa [logDensity, deriv_const_add] using hd u hu)
    exact Prod.ext ha hscale
  · obtain ⟨ha, _, hscale⟩ := invburr_separation hp.1 hp.1 hp.2 hq.1 hq.1 hq.2 s hs hpos
      (fun u hu ↦ by simpa [logDensity, deriv_const_add] using hd u hu)
    exact Prod.ext ha hscale

private theorem density_matches (inverse : Bool) {p : Params} (hp : p ∈ Weibull.domain)
    {x : ℝ} (hx : 0 < x) :
    logDensity inverse (p,x) =
      log p.1 + log p.1 - log x + p.1 * log (if inverse then p.2 / x else x / p.2) -
        (p.1 + 1) * BurrHeld.softplus (p.1 * log (if inverse then p.2 / x else x / p.2)) := by
  have hS : 0 < p.2 := hp.2
  cases inverse
  · simp only [logDensity, Bool.false_eq_true, ite_false, gb2Kernel, sub_zero, one_mul,
      BurrHeld.softplus, log_div hx.ne' hS.ne', ← exp_add]
    rw [show -p.1 * log p.2 + p.1 * log x = p.1 * (log x - log p.2) by ring]
    ring
  · simp only [logDensity, ite_true, invburrKernel, BurrHeld.softplus, log_div hS.ne' hx.ne']
    ring

private theorem ae_fixed_counts {n : ℕ} (inverse : Bool) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card → (∀ i, 0 < x i) →
      let L := fun p : Params ↦ ∑ i, (w i : ℝ) *
        (log p.1 + log p.1 - log (x i) +
          p.1 * log (if inverse then p.2 / x i else x i / p.2) -
          (p.1 + 1) * BurrHeld.softplus
            (p.1 * log (if inverse then p.2 / x i else x i / p.2)))
      ∀ p ∈ Weibull.domain, ∀ q ∈ Weibull.domain,
        IsMaxOn L Weibull.domain p → IsMaxOn L Weibull.domain q → p = q := by
  classical
  filter_upwards [AE5Weighted.ae_unique_of_distinct_scores support_open
    (density_analytic inverse) 4 (score_identifies inverse) w hw] with x he hn hx
  intro L p hp q hq hpm hqm
  have winner (r : Params) (hr : r ∈ Weibull.domain) (hm : IsMaxOn L Weibull.domain r) :
      UniqueAE.Winner (AE3WeightedChart.domain support)
        (AE3WeightedChart.likelihood (logDensity inverse) (fun _ ↦ 0) w) x r := by
    refine ⟨fun i ↦ ⟨hr, hx i⟩, ?_⟩
    intro s hs
    obtain ⟨t, ht⟩ := Finset.card_pos.mp (by omega : 0 < (Finset.univ.image x).card)
    obtain ⟨i, _, _⟩ := Finset.mem_image.mp ht
    have hs' : s ∈ Weibull.domain := (hs i).1
    have hL (v : Params) (hv : v ∈ Weibull.domain) :
        AE3WeightedChart.likelihood (logDensity inverse) (fun _ ↦ 0) w v x = L v := by
      simp only [AE3WeightedChart.likelihood, L, zero_add]
      exact Finset.sum_congr rfl fun i _ ↦ by rw [density_matches inverse hv (hx i)]
    rw [hL r hr, hL s hs']
    exact hm hs'
  exact he hn p q (winner p hp hpm) (winner q hq hqm)

/-- Atlas paralogis / all free / uniqueness. Four distinct
levels suffice almost everywhere on every fixed-count stratum, while
the exact two-level crossing has two winners. -/
theorem paralogis :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
        (log p.1 + log p.1 - log (x i) + p.1 * log (x i / p.2) -
          (p.1 + 1) * BurrHeld.softplus (p.1 * log (x i / p.2)))
      ∀ p ∈ Weibull.domain, ∀ q ∈ Weibull.domain,
        IsMaxOn L Weibull.domain p → IsMaxOn L Weibull.domain q → p = q) ∧
    (∃! K, K ∈ Ioo (7 / 5 : ℝ) (8 / 5) ∧
      let x : Fin 10000 → ℝ := fun i ↦ if i = 0 then 1 else exp (100000000 * K)
      ∃ p q : ℝ × ℝ, p.1 < 1 / 10000 ∧ 1 / 10000 < q.1 ∧
        {v ∈ Weibull.domain | IsMaxOn (fun b : ℝ × ℝ ↦
          Paralogistic.logLik x b.1 b.2) Weibull.domain v} = {p, q}) := by
  refine ⟨fun {n} w hw ↦ ?_, TiesParalogisticJoint.joint_global_tie⟩
  filter_upwards [ae_fixed_counts false w hw] with x h
  simpa using h

/-- Atlas invparalogis / all free / uniqueness. Four distinct
levels suffice almost everywhere on every fixed-count stratum, while
the exact two-level crossing has two winners. -/
theorem invparalogis :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
        (log p.1 + log p.1 - log (x i) + p.1 * log (p.2 / x i) -
          (p.1 + 1) * BurrHeld.softplus (p.1 * log (p.2 / x i)))
      ∀ p ∈ Weibull.domain, ∀ q ∈ Weibull.domain,
        IsMaxOn L Weibull.domain p → IsMaxOn L Weibull.domain q → p = q) ∧
    (∃! K, K ∈ Ioo (7 / 5 : ℝ) (8 / 5) ∧
      let x : Fin 10000 → ℝ := fun i ↦ if i = 0 then 1 else exp (-(100000000 * K))
      ∃ p q : ℝ × ℝ, p.1 < 1 / 10000 ∧ 1 / 10000 < q.1 ∧
        {v ∈ Weibull.domain | IsMaxOn (fun b : ℝ × ℝ ↦
          InvParalogistic.logLik x b.1 b.2) Weibull.domain v} = {p, q}) := by
  refine ⟨fun {n} w hw ↦ ?_, TiesParalogisticJoint.inverse_joint_global_tie⟩
  filter_upwards [ae_fixed_counts true w hw] with x h
  simpa using h

end

end UnivariateML.J4Paralogistic
end
