module

public import UnivariateML.Family.GG4InverseTransformedGamma
public import UnivariateML.Family.GT3GeneralizedGamma

import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.SpecialFunctions.Sqrt

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Signed stationary lists and the all-free generalized-gamma criterion. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GG4GeneralizedGamma

noncomputable section

variable {n : ℕ}

private def positiveChart (k t a : ℝ) : ℝ × ℝ × ℝ :=
  (log a + log k / t, (sqrt k)⁻¹ / t, (sqrt k)⁻¹)

private def negativeChart (k t a : ℝ) : ℝ × ℝ × ℝ :=
  (log a - log k / t, (sqrt k)⁻¹ / t, -(sqrt k)⁻¹)

/-- The positive and negative shape charts applied to the two families'
stationary powers and their fitted nuisance coefficients. -/
def SignedCandidates (x : Fin n → ℝ) : Set (ℝ × ℝ × ℝ) :=
  {q | (∃ t > 0, ∃ k > 0, ∃ a > 0,
      (∀ b > 0, ∀ c > 0, TransformedGamma.logLik x b t c ≤ TransformedGamma.logLik x k t a) ∧
      HasDerivAt (fun s ↦ TransformedGamma.logLik x k s a) 0 t ∧
      q = (log a + log k / t, (sqrt k)⁻¹ / t, (sqrt k)⁻¹)) ∨
    (∃ t > 0, ∃ k > 0, ∃ a > 0,
      (∀ b > 0, ∀ c > 0, InverseTransformedGamma.logLik x b t c ≤
        InverseTransformedGamma.logLik x k t a) ∧
      HasDerivAt (fun s ↦ InverseTransformedGamma.logLik x k s a) 0 t ∧
      q = (log a - log k / t, (sqrt k)⁻¹ / t, -(sqrt k)⁻¹))}

/-- The complete signed lists give finitely many generalized-gamma candidates. -/
theorem finite_signed_candidates (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    (SignedCandidates x).Finite := by
  classical
  let P := {t | GG4TransformedGamma.Stationary x t}
  let M := {t | GG4InverseTransformedGamma.Stationary x t}
  let p (t : P) := Classical.choose (TransformedGamma.heldPower hn hx hne t.property.1)
  let m (t : M) := Classical.choose (InverseTransformedGamma.heldPower hn hx hne t.property.1)
  let f (t : ℝ) : ℝ × ℝ × ℝ :=
    if ht : t ∈ P then positiveChart (p ⟨t, ht⟩).1 t (p ⟨t, ht⟩).2 else (0, 0, 0)
  let g (t : ℝ) : ℝ × ℝ × ℝ :=
    if ht : t ∈ M then negativeChart (m ⟨t, ht⟩).1 t (m ⟨t, ht⟩).2 else (0, 0, 0)
  have hp : P.Finite := GG4TransformedGamma.finite_stationary hn hx hne
  have hm : M.Finite := GG4InverseTransformedGamma.finite_stationary hn hx hne
  apply ((hp.image f).union (hm.image g)).subset
  intro q hq
  rcases hq with ⟨t, ht, k, hk, a, ha, hfit, hd, rfl⟩ |
      ⟨t, ht, k, hk, a, ha, hfit, hd, rfl⟩
  · have hmem : t ∈ P := ⟨ht, k, hk, a, ha, hfit, hd⟩
    have hu := TransformedGamma.heldPower hn hx hne ht
    have he : p ⟨t, hmem⟩ = (k, a) :=
      hu.unique (Classical.choose_spec hu).1 ⟨⟨hk, ha⟩, fun r hr ↦ hfit r.1 hr.1 r.2 hr.2⟩
    exact Or.inl ⟨t, hmem, by simp [f, hmem, he, positiveChart]⟩
  · have hmem : t ∈ M := ⟨ht, k, hk, a, ha, hfit, hd⟩
    have hu := InverseTransformedGamma.heldPower hn hx hne ht
    have he : m ⟨t, hmem⟩ = (k, a) :=
      hu.unique (Classical.choose_spec hu).1 ⟨⟨hk, ha⟩, fun r hr ↦ hfit r.1 hr.1 r.2 hr.2⟩
    exact Or.inr ⟨t, hmem, by simp [g, hmem, he, negativeChart]⟩

private theorem stationary_of_max {L : ℝ → ℝ} {p : ℝ} (hp : 0 < p)
    (hd : DifferentiableAt ℝ L p) (hm : ∀ t > 0, L t ≤ L p) :
    HasDerivAt L 0 p := by
  have hmax : IsMaxOn L (Ioi 0) p := isMaxOn_iff.mpr hm
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hp)).hasDerivAt_eq_zero hd.hasDerivAt
  simpa only [hz] using hd.hasDerivAt

private theorem chart_cases (q : ℝ × ℝ × ℝ) (hq : q ∈ GenGammaTwoPoint.domain)
    (hQ : q.2.2 ≠ 0) :
    (∃ k > 0, ∃ t > 0, ∃ a > 0, q = positiveChart k t a) ∨
    (∃ k > 0, ∃ t > 0, ∃ a > 0, q = negativeChart k t a) := by
  rcases q with ⟨μ, σ, Q⟩
  have hσ : 0 < σ := hq
  change Q ≠ 0 at hQ
  let k := 1 / Q ^ 2
  let t := |Q| / σ
  have ha : 0 < |Q| := abs_pos.mpr hQ
  have hk : 0 < k := by dsimp [k]; positivity
  have ht : 0 < t := div_pos ha hσ
  have hroot : (sqrt k)⁻¹ = |Q| := by
    dsimp [k]
    rw [sqrt_div zero_le_one, sqrt_one, sqrt_sq_eq_abs, one_div, inv_inv]
  have hs : |Q| / t = σ := by dsimp [t]; field_simp [ha.ne', hσ.ne']
  rcases lt_or_gt_of_ne hQ with h | h
  · right
    refine ⟨k, hk, t, ht, exp (μ + log k / t), exp_pos _, ?_⟩
    rw [negativeChart, log_exp, add_sub_cancel_right, hroot, hs, abs_of_neg h, neg_neg]
  · left
    refine ⟨k, hk, t, ht, exp (μ - log k / t), exp_pos _, ?_⟩
    rw [positiveChart, log_exp, sub_add_cancel, hroot, hs, abs_of_pos h]

private theorem positive_coordinates (z : ℝ × ℝ × ℝ) :
    (0 < z.1 ∧ 0 < z.2.1 ∧ 0 < z.2.2) →
      {w : ℝ × ℝ × ℝ | 0 < w.1 ∧ 0 < w.2.1 ∧ 0 < w.2.2} ∈ 𝓝 z := by
  intro hz
  exact (isOpen_lt continuous_const continuous_fst |>.inter
    ((isOpen_lt continuous_const (continuous_fst.comp continuous_snd)).inter
      (isOpen_lt continuous_const (continuous_snd.comp continuous_snd)))).mem_nhds hz

private def objective (x : Fin n → ℝ) (z : ℝ × ℝ × ℝ) : ℝ :=
  TransformedGamma.logLik x z.1 z.2.1 z.2.2

private theorem objective_diff (x : Fin n → ℝ) (z : ℝ × ℝ × ℝ)
    (hk : 0 < z.1) (ht : 0 < z.2.1) (ha : 0 < z.2.2) :
    DifferentiableAt ℝ (objective x) z := by
  have hga := ((Real.hasDerivAt_Gamma_of_pos hk).log (Gamma_pos_of_pos hk).ne').differentiableAt
  have hd : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ log (Real.Gamma w.1)) z :=
    hga.comp z differentiableAt_fst
  have hd₁ : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ log w.2.1) z :=
    ((differentiableAt_fst.comp z differentiableAt_snd).log ht.ne')
  have hd₂ : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ log w.2.2) z :=
    ((differentiableAt_snd.comp z differentiableAt_snd).log ha.ne')
  unfold objective TransformedGamma.logLik TransformedGamma.loss Gamma.avg
  fun_prop

private theorem zero_of_partials {F : (ℝ × ℝ × ℝ) → ℝ} {k t a : ℝ}
    (h : DifferentiableAt ℝ F (k, t, a))
    (hk : HasDerivAt (fun b ↦ F (b, t, a)) 0 k)
    (ht : HasDerivAt (fun b ↦ F (k, b, a)) 0 t)
    (ha : HasDerivAt (fun b ↦ F (k, t, b)) 0 a) :
    HasFDerivAt (𝕜 := ℝ) F 0 (k, t, a) := by
  let d := fderiv ℝ F (k, t, a)
  have h1 := h.hasFDerivAt.comp_hasDerivAt k
    ((hasDerivAt_id k).prodMk (hasDerivAt_const k (t, a)))
  have h2 := h.hasFDerivAt.comp_hasDerivAt t
    ((hasDerivAt_const t k).prodMk ((hasDerivAt_id t).prodMk (hasDerivAt_const t a)))
  have h3 := h.hasFDerivAt.comp_hasDerivAt a
    ((hasDerivAt_const a k).prodMk ((hasDerivAt_const a t).prodMk (hasDerivAt_id a)))
  have e1 : d (1, 0, 0) = 0 := h1.unique hk
  have e2 : d (0, 1, 0) = 0 := h2.unique ht
  have e3 : d (0, 0, 1) = 0 := h3.unique ha
  have hzero : d = 0 := by
    apply ContinuousLinearMap.ext
    rintro ⟨u, v, w⟩
    have e : (u, v, w) = u • ((1, 0, 0) : ℝ × ℝ × ℝ) + v • ((0, 1, 0) : ℝ × ℝ × ℝ) +
        w • ((0, 0, 1) : ℝ × ℝ × ℝ) := by simp
    rw [e, map_add, map_add, map_smul, map_smul, map_smul, e1, e2, e3]
    simp
  simpa only [← hzero] using h.hasFDerivAt

private theorem objective_zero_of_fitted {x : Fin n → ℝ} {k t a : ℝ}
    (hk : 0 < k) (ht : 0 < t) (ha : 0 < a)
    (hfit : ∀ b > 0, ∀ c > 0, TransformedGamma.logLik x b t c ≤
      TransformedGamma.logLik x k t a)
    (hd : HasDerivAt (fun b ↦ TransformedGamma.logLik x k b a) 0 t) :
    HasFDerivAt (𝕜 := ℝ) (objective x) 0 (k, t, a) := by
  have hF := objective_diff x (k, t, a) hk ht ha
  have hk' := hF.hasFDerivAt.comp_hasDerivAt k
    ((hasDerivAt_id k).prodMk (hasDerivAt_const k (t, a)))
  have ha' := hF.hasFDerivAt.comp_hasDerivAt a
    ((hasDerivAt_const a k).prodMk ((hasDerivAt_const a t).prodMk (hasDerivAt_id a)))
  exact zero_of_partials hF
    (stationary_of_max hk hk'.differentiableAt (fun b hb ↦ hfit b hb a ha))
    hd (stationary_of_max ha ha'.differentiableAt (fun c hc ↦ hfit k hk c hc))

private theorem fitted_of_objective_zero (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j)
    {k t a : ℝ} (hk : 0 < k) (ht : 0 < t) (ha : 0 < a)
    (h : HasFDerivAt (𝕜 := ℝ) (objective x) 0 (k, t, a)) :
    (∀ b > 0, ∀ c > 0, TransformedGamma.logLik x b t c ≤
        TransformedGamma.logLik x k t a) ∧
      HasDerivAt (fun b ↦ TransformedGamma.logLik x k b a) 0 t := by
  let y := TransformedGamma.powerSample x t
  let β := TransformedGamma.powerRate t a
  let J := log t + (t - 1) * Gamma.avgLog x
  have hβ : 0 < β := exp_pos _
  have hy : 0 < Gamma.avg y := by
    apply div_pos
    · exact Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    · exact_mod_cast hn
  have hz {f : ℝ → ℝ × ℝ × ℝ} {b : ℝ} (hb : f b = (k, t, a))
      (hf : DifferentiableAt ℝ f b) : HasDerivAt (objective x ∘ f) 0 b := by
    simpa using h.comp_hasDerivAt_of_eq b hf.hasDerivAt hb.symm
  have hp := hz (f := fun b ↦ (k, b, a)) (b := t) rfl (by fun_prop)
  refine ⟨?_, hp⟩
  let A (r : ℝ) := exp (-log r / t)
  have hA : A β = a := by
    dsimp [A, β, TransformedGamma.powerRate]
    rw [log_exp, show -(-t * log a) / t = log a by field_simp, exp_log ha]
  have hr : HasDerivAt (fun r ↦ Gamma.logLik y k r + J) 0 β := by
    have hf : DifferentiableAt ℝ (fun r ↦ (k, t, A r)) β := by
      have hlog := (hasDerivAt_log hβ.ne').differentiableAt
      unfold A
      fun_prop
    apply (hz (f := fun r ↦ (k, t, A r)) (b := β) (by rw [hA]) hf).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hβ] with r hr
    have hrate : TransformedGamma.powerRate t (A r) = r := by
      dsimp [A, TransformedGamma.powerRate]
      rw [log_exp, show -t * (-log r / t) = log r by field_simp, exp_log hr]
    simpa only [objective, Function.comp_apply, hrate, y, J] using
      (TransformedGamma.logLik_power hn x k t (A r)).symm
  have hdr : HasDerivAt (fun r ↦ Gamma.logLik y k r + J) (k / β - Gamma.avg y) β := by
    have hlog := (hasDerivAt_log hβ.ne').const_mul k
    have hd := (hlog.add_const (-log (Real.Gamma k) + (k - 1) * Gamma.avgLog y)).sub
      ((hasDerivAt_id β).mul_const (Gamma.avg y))
    convert hd.add_const J using 1
    · funext r
      dsimp [Gamma.logLik]
      ring
    · simp [div_eq_mul_inv]
  have hrate : β = Gamma.rate y k := by
    have he := sub_eq_zero.mp (hdr.unique hr)
    apply (eq_div_iff hy.ne').mpr
    calc
      β * Gamma.avg y = Gamma.avg y * β := mul_comm _ _
      _ = k := ((div_eq_iff hβ.ne').mp he).symm
  have hdk : HasDerivAt (fun b ↦ Gamma.logLik y b β + J) 0 k := by
    apply (hz (f := fun b ↦ (b, t, a)) (b := k) rfl (by fun_prop)).congr_of_eventuallyEq
    exact Eventually.of_forall fun b ↦ (TransformedGamma.logLik_power hn x b t a).symm
  have hlG : HasDerivAt (log ∘ Real.Gamma) (Gamma.digamma k) k :=
    ((Real.hasDerivAt_Gamma_of_pos hk).log (Gamma_pos_of_pos hk).ne').differentiableAt.hasDerivAt
  have hds : HasDerivAt (fun b ↦ Gamma.logLik y b β + J)
      (log β - Gamma.digamma k + Gamma.avgLog y) k := by
    have hi := hasDerivAt_id k
    convert ((((hi.mul_const (log β)).sub hlG).add
      ((hi.sub_const 1).mul_const (Gamma.avgLog y))).sub_const (β * Gamma.avg y)).add_const J
      using 1 <;> simp [Gamma.logLik, Function.comp_def]
  have hgap : Gamma.scoreGap k = Gamma.jensenGap y := by
    have hd := hds.unique hdk
    rw [hrate, Gamma.rate, log_div hk.ne' hy.ne'] at hd
    unfold Gamma.scoreGap Gamma.jensenGap
    linarith
  obtain ⟨b, ⟨hb, hg, hm⟩, _⟩ := GBTTrGamma.conditional_score hn hx hne ht
  have e := Gamma.scoreGap_strictAnti.injOn hk hb (hgap.trans hg.symm)
  subst b
  have hval : TransformedGamma.logLik x k t a = GBTTrGamma.scaleProfile x k t := by
    rw [TransformedGamma.logLik_power hn]
    change Gamma.logLik y k β + J = _
    rw [hrate, ← Gamma.profile, Gamma.profile_eq hn (x := y) (fun _ ↦ exp_pos _) hk]
    have hh : Gamma.avgLog y = t * Gamma.avgLog x := by
      simp only [y, Gamma.avgLog, Gamma.avg, TransformedGamma.powerSample, log_exp,
        ← Finset.mul_sum]
      ring
    rw [hh]
    dsimp [J, GBTTrGamma.scaleProfile, y]
    ring
  intro b hb c hc
  rw [hval]
  exact ((GBTTrGamma.scaleProfile_spec hn x hb ht).2 c hc).trans (hm hb)

private def chart (ε : ℝ) (z : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ :=
  (ε * (log z.2.2 + log z.1 / z.2.1), (sqrt z.1)⁻¹ / z.2.1, ε * (sqrt z.1)⁻¹)

private def unchart (ε : ℝ) (q : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ :=
  let k := 1 / q.2.2 ^ 2
  let t := ε * q.2.2 / q.2.1
  (k, t, exp (ε * q.1 - log k / t))

private theorem chart_diff (ε : ℝ) (z : ℝ × ℝ × ℝ) (hk : 0 < z.1)
    (ht : 0 < z.2.1) (ha : 0 < z.2.2) :
    DifferentiableAt ℝ (chart ε) z := by
  have f : DifferentiableAt ℝ (fun z : ℝ × ℝ × ℝ ↦ z.1) z := differentiableAt_fst
  have g : DifferentiableAt ℝ (fun z : ℝ × ℝ × ℝ ↦ z.2.2) z :=
    differentiableAt_snd.comp z differentiableAt_snd
  have hlog := f.log hk.ne'
  have halog := g.log ha.ne'
  have hk' : z.1 ≠ 0 := hk.ne'
  have ha' : z.2.2 ≠ 0 := ha.ne'
  have hroot : sqrt z.1 ≠ 0 := (sqrt_pos.mpr hk).ne'
  have hrt := (f.sqrt hk').fun_inv hroot
  have ht' : (fun z : ℝ × ℝ × ℝ ↦ z.2.1) z ≠ 0 := ht.ne'
  unfold chart
  fun_prop (disch := assumption)

private theorem unchart_diff (ε : ℝ) (q : ℝ × ℝ × ℝ)
    (hs : 0 < q.2.1) (hQ : 0 < ε * q.2.2) :
    DifferentiableAt ℝ (unchart ε) q := by
  let k (q : ℝ × ℝ × ℝ) : ℝ := 1 / q.2.2 ^ 2
  let t (q : ℝ × ℝ × ℝ) : ℝ := ε * q.2.2 / q.2.1
  have hne : q.2.2 ≠ 0 := fun he ↦ by rw [he, mul_zero] at hQ; exact hQ.false
  have hne' : (fun q : ℝ × ℝ × ℝ ↦ q.2.2 ^ 2) q ≠ 0 := pow_ne_zero _ hne
  have hs' : (fun q : ℝ × ℝ × ℝ ↦ q.2.1) q ≠ 0 := hs.ne'
  have hk : DifferentiableAt ℝ k q := by unfold k; fun_prop
  have ht : DifferentiableAt ℝ t q := by unfold t; fun_prop
  have hlog := hk.log (div_pos one_pos (sq_pos_of_ne_zero hne)).ne'
  have ht' : t q ≠ 0 := (div_pos hQ hs).ne'
  change DifferentiableAt ℝ (fun q ↦ (k q, t q, exp (ε * q.1 - log (k q) / t q))) q
  fun_prop

private theorem chart_properties (ε : ℝ) (he : ε ^ 2 = 1) (q : ℝ × ℝ × ℝ)
    (hs : 0 < q.2.1) (hQ : 0 < ε * q.2.2) :
    0 < (unchart ε q).1 ∧ 0 < (unchart ε q).2.1 ∧ 0 < (unchart ε q).2.2 ∧
      chart ε (unchart ε q) = q := by
  obtain ⟨μ, σ, Q⟩ := q
  change 0 < σ at hs
  change 0 < ε * Q at hQ
  have hne : Q ≠ 0 := fun h ↦ by rw [h, mul_zero] at hQ; exact hQ.false
  let k := 1 / Q ^ 2
  let t := ε * Q / σ
  have hk : 0 < k := div_pos one_pos (sq_pos_of_ne_zero hne)
  have ht : 0 < t := div_pos hQ hs
  refine ⟨hk, ht, exp_pos _, ?_⟩
  have hroot : (sqrt k)⁻¹ = ε * Q := by
    have hsq : (ε * Q) ^ 2 = Q ^ 2 := by rw [mul_pow, he, one_mul]
    dsimp [k]
    rw [sqrt_div zero_le_one, sqrt_one, one_div, inv_inv, ← hsq, sqrt_sq hQ.le]
  change (ε * (log (exp (ε * μ - log k / t)) + log k / t),
    (sqrt k)⁻¹ / t, ε * (sqrt k)⁻¹) = _
  have hh (v : ℝ) : ε * (ε * v) = v := by rw [← mul_assoc, ← pow_two, he, one_mul]
  rw [log_exp, sub_add_cancel, hroot, hh μ, hh Q]
  congr 2
  have heps : ε ≠ 0 := fun h ↦ by rw [h, zero_mul] at hQ; exact hQ.false
  dsimp [t]
  field_simp [hQ.ne', heps, hne]

private theorem unchart_chart (ε : ℝ) (he : ε ^ 2 = 1)
    (k t a : ℝ) (hk : 0 < k) (ht : 0 < t) (ha : 0 < a) :
    unchart ε (chart ε (k, t, a)) = (k, t, a) := by
  have hs := sqrt_pos.mpr hk
  have h₁ : 1 / (ε * (sqrt k)⁻¹) ^ 2 = k := by
    rw [mul_pow, he, one_mul, inv_pow, one_div, inv_inv, sq_sqrt hk.le]
  have h₂ : (sqrt k)⁻¹ / ((sqrt k)⁻¹ / t) = t := by
    field_simp [hs.ne']
  have h₃ (v : ℝ) : ε * (ε * v) = v := by rw [← mul_assoc, ← pow_two, he, one_mul]
  simp only [unchart, chart, h₁, h₂, h₃, add_sub_cancel_right, exp_log ha]

private theorem transport_stationarity (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) (hne : ∃ i j, y i ≠ y j)
    {F : (ℝ × ℝ × ℝ) → ℝ} (ε J : ℝ) (he : ε ^ 2 = 1)
    (hF : ∀ z : ℝ × ℝ × ℝ, 0 < z.1 → 0 < z.2.1 → 0 < z.2.2 →
      F (chart ε z) = objective y z + J)
    (k t a : ℝ) (hk : 0 < k) (ht : 0 < t) (ha : 0 < a) :
    HasFDerivAt (𝕜 := ℝ) F 0 (chart ε (k, t, a)) ↔
      (∀ b > 0, ∀ c > 0, TransformedGamma.logLik y b t c ≤
        TransformedGamma.logLik y k t a) ∧
      HasDerivAt (fun b ↦ TransformedGamma.logLik y k b a) 0 t := by
  let z : ℝ × ℝ × ℝ := (k, t, a)
  let q := chart ε z
  have hqS : 0 < q.2.1 := div_pos (inv_pos.mpr (sqrt_pos.mpr hk)) ht
  have hqQ : 0 < ε * q.2.2 := by
    change 0 < ε * (ε * (sqrt k)⁻¹)
    rw [← mul_assoc, ← pow_two, he, one_mul]
    exact inv_pos.mpr (sqrt_pos.mpr hk)
  constructor
  · intro h
    apply fitted_of_objective_zero hn hy hne hk ht ha
    have d := h.comp z (chart_diff ε z hk ht ha).hasFDerivAt
    have d' : HasFDerivAt (𝕜 := ℝ) (fun w ↦ (F ∘ chart ε) w - J) 0 z := by
      simpa using d.sub_const J
    apply d'.congr_of_eventuallyEq
    filter_upwards [positive_coordinates z ⟨hk, ht, ha⟩] with w hw
    simp only [Function.comp_apply, hF w hw.1 hw.2.1 hw.2.2, add_sub_cancel_right]
  · rintro ⟨hfit, hd⟩
    have h := objective_zero_of_fitted hk ht ha hfit hd
    have hI : unchart ε q = z := unchart_chart ε he k t a hk ht ha
    have hbase : HasFDerivAt (𝕜 := ℝ) (fun w ↦ objective y (unchart ε w) + J) 0 q := by
      change HasFDerivAt (𝕜 := ℝ) ((fun w ↦ objective y w + J) ∘ unchart ε) 0 q
      simpa only [ContinuousLinearMap.zero_comp] using
        ((show HasFDerivAt (𝕜 := ℝ) (fun w ↦ objective y w + J) 0 (unchart ε q) by
          rw [hI]; exact h.add_const J).comp q (unchart_diff ε q hqS hqQ).hasFDerivAt)
    apply hbase.congr_of_eventuallyEq
    have hsN : ∀ᶠ w : ℝ × ℝ × ℝ in 𝓝 q, 0 < w.2.1 :=
      ((continuous_fst.comp continuous_snd).tendsto q).eventually (Ioi_mem_nhds hqS)
    have hQN : ∀ᶠ w : ℝ × ℝ × ℝ in 𝓝 q, 0 < ε * w.2.2 :=
      ((continuous_const.mul (continuous_snd.comp continuous_snd)).tendsto q).eventually
        (Ioi_mem_nhds hqQ)
    filter_upwards [hsN, hQN] with w hwS hwQ
    obtain ⟨hwk, hwt, hwa, heq⟩ := chart_properties ε he w hwS hwQ
    exact (congrArg F heq).symm.trans (hF _ hwk hwt hwa)

private theorem positive_stationarity (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) {k t a : ℝ} (hk : 0 < k) (ht : 0 < t) (ha : 0 < a) :
    HasFDerivAt (𝕜 := ℝ) (GenGammaTwoPoint.sampleLogLik x) 0 (positiveChart k t a) ↔
      (∀ b > 0, ∀ c > 0, TransformedGamma.logLik x b t c ≤
        TransformedGamma.logLik x k t a) ∧
      HasDerivAt (fun b ↦ TransformedGamma.logLik x k b a) 0 t := by
  have hF (z : ℝ × ℝ × ℝ) (hk : 0 < z.1) (ht : 0 < z.2.1) (_ : 0 < z.2.2) :
      GenGammaTwoPoint.sampleLogLik x (chart 1 z) = objective x z + 0 := by
    simpa only [chart, objective, one_mul, add_zero] using
      (GT3GeneralizedGamma.trgamma_failure hn hx).1 z.1 z.2.1 z.2.2 hk ht
  simpa only [chart, positiveChart, one_mul] using
    transport_stationarity hn hx hne 1 0 (by norm_num) hF k t a hk ht ha

private theorem negative_stationarity (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) {k t a : ℝ} (hk : 0 < k) (ht : 0 < t) (ha : 0 < a) :
    HasFDerivAt (𝕜 := ℝ) (GenGammaTwoPoint.sampleLogLik x) 0 (negativeChart k t a) ↔
      (∀ b > 0, ∀ c > 0, InverseTransformedGamma.logLik x b t c ≤
        InverseTransformedGamma.logLik x k t a) ∧
      HasDerivAt (fun b ↦ InverseTransformedGamma.logLik x k b a) 0 t := by
  let y := InverseTransformedGamma.reciprocal x
  let J := -2 * Gamma.avgLog x
  have hy (i : Fin n) : 0 < y i := inv_pos.mpr (hx i)
  have hyne : ∃ i j, y i ≠ y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (inv_injective h)⟩
  have he (z : ℝ × ℝ × ℝ) : chart (-1) z = negativeChart z.1 z.2.1 z.2.2⁻¹ := by
    simp only [chart, negativeChart, neg_one_mul, log_inv]
    congr 2
    ring
  have hF (z : ℝ × ℝ × ℝ) (hk : 0 < z.1) (ht : 0 < z.2.1) (_ : 0 < z.2.2) :
      GenGammaTwoPoint.sampleLogLik x (chart (-1) z) = objective y z + J := by
    rw [he]
    change GenGammaTwoPoint.sampleLogLik x _ =
      TransformedGamma.logLik y z.1 z.2.1 z.2.2 + J
    have hval : GenGammaTwoPoint.sampleLogLik x (negativeChart z.1 z.2.1 z.2.2⁻¹) =
        InverseTransformedGamma.logLik x z.1 z.2.1 z.2.2⁻¹ :=
      (GT3GeneralizedGamma.invtrgamma_failure hn hx).1 z.1 z.2.1 z.2.2⁻¹ hk ht
    rw [hval, InverseTransformedGamma.logLik_reciprocal, inv_inv]
  have hchart : chart (-1) (k, t, a⁻¹) = negativeChart k t a := by
    simpa only [inv_inv] using he (k, t, a⁻¹)
  rw [← hchart]
  refine (transport_stationarity hn hy hyne (-1) J (by norm_num) hF k t a⁻¹ hk ht
    (inv_pos.mpr ha)).trans ?_
  constructor
  · rintro ⟨hfit, hd⟩
    refine ⟨fun b hb c hc ↦ ?_, ?_⟩
    · simp only [InverseTransformedGamma.logLik_reciprocal, add_le_add_iff_right]
      exact hfit b hb c⁻¹ (inv_pos.mpr hc)
    · simpa only [J, y, InverseTransformedGamma.logLik_reciprocal] using hd.add_const J
  · rintro ⟨hfit, hd⟩
    refine ⟨fun b hb c hc ↦ ?_, ?_⟩
    · have h := hfit b hb c⁻¹ (inv_pos.mpr hc)
      simpa only [y, InverseTransformedGamma.logLik_reciprocal, inv_inv, add_le_add_iff_right] using
        h
    · simpa only [J, y, InverseTransformedGamma.logLik_reciprocal, add_sub_cancel_right] using
        hd.sub_const J

/-- The two signed scalar lists give exactly all nonzero-shape stationary
points of the generalized-gamma likelihood on nonconstant data. -/
theorem signed_stationary_iff (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) (q : ℝ × ℝ × ℝ) :
    q ∈ SignedCandidates x ↔ q ∈ GenGammaTwoPoint.domain ∧ q.2.2 ≠ 0 ∧
      HasFDerivAt (𝕜 := ℝ) (GenGammaTwoPoint.sampleLogLik x) 0 q := by
  constructor
  · rintro (⟨t, ht, k, hk, a, ha, hfit, hd, rfl⟩ |
        ⟨t, ht, k, hk, a, ha, hfit, hd, rfl⟩)
    · have h := inv_pos.mpr (sqrt_pos.mpr hk)
      exact ⟨div_pos h ht, h.ne', (positive_stationarity hn hx hne hk ht ha).mpr ⟨hfit, hd⟩⟩
    · have h := inv_pos.mpr (sqrt_pos.mpr hk)
      exact ⟨div_pos h ht, (neg_lt_zero.mpr h).ne,
        (negative_stationarity hn hx hne hk ht ha).mpr ⟨hfit, hd⟩⟩
  · rintro ⟨hq, hQ, hd⟩
    rcases chart_cases q hq hQ with ⟨k, hk, t, ht, a, ha, rfl⟩ |
        ⟨k, hk, t, ht, a, ha, rfl⟩
    · have h := (positive_stationarity hn hx hne hk ht ha).mp hd
      exact Or.inl ⟨t, ht, k, hk, a, ha, h.1, h.2, rfl⟩
    · have h := (negative_stationarity hn hx hne hk ht ha).mp hd
      exact Or.inr ⟨t, ht, k, hk, a, ha, h.1, h.2, rfl⟩

/-- A finite generalized-gamma fit exists exactly when the fitted
normal seam or a member of the two complete signed stationary lists
reaches both excluded faces. Constant data have unbounded likelihood. -/
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ lo hi : Fin n, (∀ i, x lo ≤ x i) ∧ (∀ i, x i ≤ x hi) ∧
      let F := GenGammaTwoPoint.sampleLogLik x
      let μ := Gamma.avgLog x
      let V := Gamma.avg (fun i ↦ (log (x i) - μ) ^ 2)
      let P := log (log (x hi) - μ)⁻¹ - μ - 1
      let R := log (μ - log (x lo))⁻¹ - μ - 1
      ((∀ i j, x i = x j) → ∀ C : ℝ, ∃ p ∈ GenGammaTwoPoint.domain, C < F p) ∧
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset (ℝ × ℝ × ℝ), (∀ p, p ∈ S ↔ p ∈ SignedCandidates x) ∧
          ((∃ p ∈ GenGammaTwoPoint.domain, IsMaxOn F GenGammaTwoPoint.domain p) ↔
            ∃ p ∈ insert (μ, sqrt V, 0) S, max P R ≤ F p)) := by
  classical
  have hne : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  obtain ⟨lo, _, hmin⟩ := Finset.exists_min_image Finset.univ x hne
  obtain ⟨hi, _, hmax⟩ := Finset.exists_max_image Finset.univ x hne
  have hlo i := hmin i (Finset.mem_univ i)
  have hhi i := hmax i (Finset.mem_univ i)
  refine ⟨lo, hi, hlo, hhi, ?_⟩
  intro F μ V P R
  have hgt := GT3GeneralizedGamma.stationary_criterion hn hx lo hi hlo hhi
  refine ⟨hgt.1, fun hne ↦ ?_⟩
  have hf := finite_signed_candidates hn hx hne
  refine ⟨hf.toFinset, fun _ ↦ hf.mem_toFinset, (hgt.2 hne).trans ?_⟩
  constructor
  · rintro ⟨p, hp, hB, rfl | ⟨hQ, hd⟩⟩
    · exact ⟨_, Finset.mem_insert_self _ _, hB⟩
    · exact ⟨p, Finset.mem_insert_of_mem (hf.mem_toFinset.mpr
        ((signed_stationary_iff hn hx hne p).mpr ⟨hp, hQ, hd⟩)), hB⟩
  · rintro ⟨p, hp, hB⟩
    rcases Finset.mem_insert.mp hp with rfl | hp
    · have hs := ((Lognormal.jointMLE hn hx hne (μ, sqrt V)).mpr rfl).1.2
      exact ⟨_, hs, hB, Or.inl rfl⟩
    · obtain ⟨hdom, hQ, hd⟩ := (signed_stationary_iff hn hx hne p).mp
        (hf.mem_toFinset.mp hp)
      exact ⟨p, hdom, hB, Or.inr ⟨hQ, hd⟩⟩

end
end UnivariateML.GG4GeneralizedGamma
end
