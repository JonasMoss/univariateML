module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE3Frechet
public import UnivariateML.Family.EVFrechet
public import UnivariateML.Family.Shape3Frechet
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false

/-! The public fitted Fréchet branch on fixed-count charts.

## Deviations

The two-level shape-one and Gumbel comparison is exact at a strict
minimum minority. The held-scale crossing sample is
`CX1Frechet.held_sigma_crossing`. The all-free multi-level crossing and the
off-null separation from Gumbel remain open.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6Frechet

noncomputable section

variable {n : ℕ}

private theorem winner {P : Type*} {D : Set P} {w : Fin n → ℕ} {x : Fin n → ℝ} {m : ℝ}
    (hm : ∀ i, m ≤ x i) (hmin : ∃ i, x i = m) (e : P ≃ P)
    (param : P → AE3Frechet.Parameters) (b d s : P → ℝ)
    (he : ∀ p, param (e.symm p) = (b p, m - d p, s p))
    (hD : ∀ p, p ∈ D ↔ 1 ≤ b p ∧ 0 < d p ∧ 0 < s p) (p : P) :
    UniqueAE.Winner (AE3Frechet.fittedDomain param)
      (AE3WeightedChart.likelihood (AE3Frechet.density param) (fun _ ↦ 0) w) x (e.symm p) ↔
    p ∈ D ∧ IsMaxOn (fun q ↦ Frechet.logLik (expanded w (fun i ↦ x i - m))
      (b q) (d q) (s q)) D p := by
  apply AE6Counts.winner_equiv e id strictMono_id _ _ p
  · intro q
    obtain ⟨i, hi⟩ := hmin
    change (1 ≤ (param (e.symm q)).1 ∧ (∀ j, (e.symm q, x j) ∈ AE3Frechet.support param)) ↔ _
    simp only [AE3Frechet.support, mem_ofPred_eq, he, hD]
    constructor
    · rintro ⟨hb, h⟩
      exact ⟨hb, by linarith [(h i).2.2], (h i).2.1⟩
    · rintro ⟨hb, hd, hs⟩
      exact ⟨hb, fun j ↦ ⟨by linarith, hs, by linarith [hm j]⟩⟩
  · intro q hq
    have ⟨_, hd, hs⟩ := (hD q).mp hq
    simp only [AE3WeightedChart.likelihood, zero_add, id_eq]
    rw [← AE6Counts.sum_expanded w x (fun t ↦ AE3Frechet.density param (e.symm q, t))]
    apply Finset.sum_congr rfl
    intro j _
    let i := ((Fintype.equivFin (Σ i, Fin (w i))).symm j).1
    have hx : 0 < (x i - m + d q) / s q := div_pos (by linarith [hm i]) hs
    simp only [AE3Frechet.density, he, Frechet.logDensity]
    change _ - exp (-b q * log ((x i - (m - d q)) / s q)) =
      _ - ((x i - m + d q) / s q) ^ (-b q)
    rw [rpow_def_of_pos hx, mul_comm (log _) (-b q)]
    have harg : x i - (m - d q) = x i - m + d q := by ring
    simp only [expanded, i, harg]

private def gapEquiv (m : ℝ) : (ℝ × ℝ) ≃ (ℝ × ℝ) where
  toFun p := (p.1, m - p.2)
  invFun p := (p.1, m - p.2)
  left_inv _ := Prod.ext rfl (sub_sub_cancel _ _)
  right_inv _ := Prod.ext rfl (sub_sub_cancel _ _)

private def gapEquivAll (m : ℝ) : AE3Frechet.Parameters ≃ AE3Frechet.Parameters where
  toFun p := (p.1, m - p.2.1, p.2.2)
  invFun p := (p.1, m - p.2.1, p.2.2)
  left_inv _ := Prod.ext rfl (Prod.ext (sub_sub_cancel _ _) rfl)
  right_inv _ := Prod.ext rfl (Prod.ext (sub_sub_cancel _ _) rfl)

/-- Held scale admits finite fits exactly on nonconstant samples. The
conditional location is unique for every shape, and the full finite fit
is unique almost everywhere on a chart with five free levels. -/
theorem held_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Frechet.logLik g p.1 p.2 s
      let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
      ((∃ p ∈ D, IsMaxOn ell D p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) → Tendsto (fun k ↦ ell (k, s)) atTop atTop) ∧
      ((∃ i, m < x i) → ∀ v, IsCompact (D ∩ ell ⁻¹' Ici v)) ∧
      ∀ k ≥ 1, ∃! d, d ∈ Ioi 0 ∧ IsMaxOn (fun e ↦ ell (k, e)) (Ioi 0) d) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Frechet.logLik g p.1 p.2 s
      let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
      (∃! p, p ∈ D ∧ IsMaxOn ell D p) ↔ ∃ i, m < x i) := by
  have criterion (x : Fin n → ℝ) (m : ℝ) (hm : ∀ i, m ≤ x i) (hmin : ∃ i, x i = m) :
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Frechet.logLik g p.1 p.2 s
      let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
      ((∃ p ∈ D, IsMaxOn ell D p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) → Tendsto (fun k ↦ ell (k, s)) atTop atTop) ∧
      ((∃ i, m < x i) → ∀ v, IsCompact (D ∩ ell ⁻¹' Ici v)) ∧
      ∀ k ≥ 1, ∃! d, d ∈ Ioi 0 ∧ IsMaxOn (fun e ↦ ell (k, e)) (Ioi 0) d := by
    intro g ell D
    have hN := AE6Counts.expanded_card_pos hw hn
    have hg (i) : 0 ≤ g i := sub_nonneg.mpr (hm _)
    have hz : ∃ i, g i = 0 := (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
      (by obtain ⟨i, hi⟩ := hmin; exact ⟨i, sub_eq_zero.mpr hi⟩)
    have hp : (∃ j, 0 < g j) ↔ ∃ j, m < x j :=
      (AE6Counts.exists_expanded_iff hw _ (0 < ·)).trans (by simp only [sub_pos])
    have hne : (∃ i j, g i ≠ g j) ↔ ∃ j, 0 < g j := by
      obtain ⟨i₀, hi₀⟩ := hz
      constructor
      · rintro ⟨i, j, hij⟩
        by_contra! h
        exact hij ((le_antisymm (h i) (hg i)).trans (le_antisymm (h j) (hg j)).symm)
      · rintro ⟨j, hj⟩
        exact ⟨j, i₀, hi₀ ▸ hj.ne'⟩
    obtain ⟨hc, hk⟩ := Shape3Frechet.held_scale_classification hN hg hz hs
    exact ⟨(Shape3Frechet.held_scale_attains_iff hN hg hz hs).trans (hne.trans hp),
      fun h ↦ hc (fun i ↦ sub_eq_zero.mpr (h _)),
      fun h ↦ (hk (hp.mpr h)).1,
      fun k hk ↦ Shape3Frechet.held_shape_scale_location_mle hN hg hz
        (zero_lt_one.trans_le hk) hs⟩
  refine ⟨criterion, ?_⟩
  intro hfive
  filter_upwards [AE3Frechet.held_sigma_ae_unique s hfive w hw] with x hu m hm hmin g ell D
  have he := winner (D := D) (w := w) hm hmin (gapEquiv m)
    (fun p : ℝ × ℝ ↦ (p.1, p.2, s)) Prod.fst Prod.snd (fun _ ↦ s) (fun _ ↦ rfl)
    (fun p ↦ by change (1 ≤ p.1 ∧ 0 < p.2) ↔ _; simp [hs])
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    (gapEquiv m).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq)))).trans
      (criterion x m hm hmin).1

private def fitted : Set AE3Frechet.Parameters := Ici 1 ×ˢ Frechet.domain

private theorem greatest_iff {g : Fin n → ℝ} :
    (∃ v, IsGreatest (EVFrechet.fittedValues g) v) ↔
      ∃ p ∈ fitted, IsMaxOn (fun p ↦ Frechet.logLik g p.1 p.2.1 p.2.2) fitted p := by
  constructor
  · rintro ⟨_, ⟨a, ha, p, hp, rfl⟩, h⟩
    exact ⟨(a, p), ⟨ha, hp⟩, fun q hq ↦ h ⟨q.1, hq.1, q.2, hq.2, rfl⟩⟩
  · rintro ⟨p, hp, hm⟩
    exact ⟨_, ⟨p.1, hp.1, p.2, hp.2, rfl⟩,
      by rintro _ ⟨a, ha, q, hq, rfl⟩; exact hm (show (a, q) ∈ fitted from ⟨ha, hq⟩)⟩

private def logChord (t b : ℝ) : ℝ :=
  if b = 0 then log t else log ((exp (b*t)-1)/b)

private theorem logChord_first {t b : ℝ} (ht : 0 < t) (hb : 0 < b) :
    HasDerivAt (logChord t) (t * exp (b*t) / (exp (b*t)-1) - b⁻¹) b := by
  have hp : 0 < exp (b*t)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hb ht))
  have h₁ := (((hasDerivAt_id b).mul_const t).exp.sub_const 1).log hp.ne'
  have h₂ := hasDerivAt_log hb.ne'
  have he : logChord t =ᶠ[𝓝 b] (fun u ↦ log (exp (u*t)-1)) - log := by
    filter_upwards [Ioi_mem_nhds hb] with u hu
    have hu' : 0 < u := hu
    rw [logChord, ite_eq_right hu'.ne',
      log_div (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hu' ht))).ne' hu'.ne']
    rfl
  convert (h₁.sub h₂).congr_of_eventuallyEq he using 1
  simp only [id_eq,one_mul,mul_comm t]

private theorem logChord_second {t b : ℝ} (ht : 0 < t) (hb : 0 < b) :
    deriv (deriv (logChord t)) b =
      (b^2)⁻¹ - t^2 * exp (b*t) / (exp (b*t)-1)^2 := by
  have hp : 0 < exp (b*t)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hb ht))
  have h := ((hasDerivAt_id b).mul_const t).exp
  have hd := ((h.const_mul t).div (h.sub_const 1) hp.ne').sub (hasDerivAt_inv hb.ne')
  have he : (deriv (logChord t)) =ᶠ[𝓝 b]
      fun y ↦ t * exp (y*t) / (exp (y*t)-1) - y⁻¹ :=
    (show ∀ᶠ y : ℝ in 𝓝 b, 0 < y from Ioi_mem_nhds hb).mono fun _ hy ↦
      (logChord_first ht hy).deriv
  rw [(hd.congr_of_eventuallyEq he).deriv]
  simp only [id_eq, one_mul]
  field_simp [hp.ne',hb.ne']
  ring

private theorem logChord_continuous {t : ℝ} (ht : 0 < t) : ContinuousOn (logChord t) (Icc 0 1) := by
  intro b hb
  rcases hb.1.eq_or_lt with he | he
  · subst b
    have h : HasDerivAt (fun b : ℝ ↦ exp (b*t)) t 0 := by
      simpa only [id_eq, zero_mul, exp_zero, one_mul] using
        ((hasDerivAt_id (0 : ℝ)).mul_const t).exp
    have hz : Tendsto (fun b : ℝ ↦ (exp (b*t)-1)/b) (𝓝[≠] 0) (𝓝 t) := by
      simpa only [zero_mul, exp_zero, zero_add, smul_eq_mul, div_eq_inv_mul] using
        h.tendsto_slope_zero
    apply ContinuousAt.continuousWithinAt
    rw [continuousAt_iff_punctured_nhds]
    have ht' := (continuousAt_log ht.ne').tendsto.comp hz
    simpa only [logChord, ite_true] using ht'.congr'
      ((show ∀ᶠ u : ℝ in 𝓝[≠] 0, u ≠ 0 from self_mem_nhdsWithin).mono
        fun u hu ↦ by simp only [Function.comp_apply, logChord, ite_eq_right hu])
  · exact (logChord_first ht he).continuousAt.continuousWithinAt

private theorem logChord_strictConvex {t : ℝ} (ht : 0 < t) :
    StrictConvexOn ℝ (Icc 0 1) (logChord t) := by
  apply strictConvexOn_of_deriv2_pos (convex_Icc 0 1) (logChord_continuous ht)
  intro b hb
  rw [interior_Icc] at hb
  change 0 < deriv (deriv (logChord t)) b
  rw [logChord_second ht hb.1, sub_pos, inv_eq_one_div, div_lt_div_iff₀
    (sq_pos_of_pos (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hb.1 ht)))) (sq_pos_of_pos hb.1),
    one_mul]
  have hs : b*t/2 < sinh (b*t/2) := self_lt_sinh_iff.mpr (by positivity [hb.1])
  have he : 2 * sinh (b*t/2) * exp (b*t/2) = exp (b*t)-1 := by
    rw [sinh_eq]
    have h₁ : exp (b*t/2) * exp (b*t/2) = exp (b*t) := by rw [← exp_add]; congr 1; ring
    have h₂ : exp (-(b*t/2)) * exp (b*t/2) = 1 := by rw [← exp_add, neg_add_cancel, exp_zero]
    linarith only [show (exp (b*t/2) - exp (-(b*t/2))) * exp (b*t/2) =
      exp (b*t) - 1 by rw [sub_mul,h₁,h₂]]
  have hgt : b*t*exp (b*t/2) < exp (b*t)-1 := by
    rw [← he]
    nlinarith only [mul_lt_mul_of_pos_right hs (exp_pos (b*t/2))]
  have hsq := (sq_lt_sq₀ (mul_nonneg (mul_pos hb.1 ht).le (exp_pos _).le)
    (sub_nonneg.mpr (one_le_exp_iff.mpr (mul_pos hb.1 ht).le))).2 hgt
  have hexp : exp (b*t/2)^2 = exp (b*t) := by rw [pow_two, ← exp_add]; congr 1; ring
  rw [mul_pow,mul_pow,hexp] at hsq
  nlinarith only [hsq]


private theorem two_sum {g : Fin n → ℝ} {d : ℝ}
    (htwo : ∀ i, g i = 0 ∨ g i = d) (f : ℝ → ℝ) :
    ∑ i, f (g i) =
      (Frechet.minimumCount g : ℝ) * f 0 + ((n : ℝ) - Frechet.minimumCount g) * f d := by
  classical
  have hg (i : Fin n) : f (g i) = if g i = 0 then f 0 else f d := by
    by_cases hz : g i = 0
    · simp [hz]
    · rw [ite_eq_right hz, (htwo i).resolve_left hz]
  simp_rw [hg]
  have hc : ((Finset.univ.filter (fun i ↦ ¬ g i = 0)).card : ℝ) =
      (n : ℝ) - (Frechet.minimumCount g : ℝ) := by
    have hh : (Finset.univ.filter (fun i ↦ ¬ g i = 0)).card =
        n - Frechet.minimumCount g := by
      have h := Finset.card_filter_add_card_filter_not (s := (Finset.univ : Finset (Fin n)))
        (fun i ↦ g i = 0)
      simp only [Finset.card_univ, Fintype.card_fin] at h
      unfold Frechet.minimumCount
      omega
    rw [hh, Nat.cast_sub]
    unfold Frechet.minimumCount
    exact (Finset.card_filter_le _ _).trans_eq (by simp)
  simp only [Finset.sum_ite, Finset.sum_const, nsmul_eq_mul, hc, Frechet.minimumCount]

private def twoHeight (n k : ℕ) (d t b : ℝ) : ℝ :=
  n * logChord t b - ((n : ℝ)-k)*(1+b)*t -
    n * log (((k : ℝ)+((n : ℝ)-k)*exp (-t))/n) - n - n*log d

private theorem twoHeight_convex {d t : ℝ} (hn : 0 < n) (k : ℕ) (ht : 0 < t) :
    StrictConvexOn ℝ (Icc 0 1) (twoHeight n k d t) := by
  refine ⟨convex_Icc 0 1, ?_⟩
  intro x hx y hy hxy a b ha hb hab
  have hh := mul_lt_mul_of_pos_left ((logChord_strictConvex ht).2 hx hy hxy ha hb hab)
    (Nat.cast_pos.mpr hn : (0 : ℝ) < n)
  simp only [smul_eq_mul] at hh ⊢
  unfold twoHeight
  have hlinear : ((n : ℝ) - k) * (1 + (a*x+b*y)) * t =
      a * (((n : ℝ)-k)*(1+x)*t) + b * (((n : ℝ)-k)*(1+y)*t) := by
    rw [show b = 1-a by linarith]
    ring
  rw [hlinear]
  rw [show b = 1-a by linarith] at hh ⊢
  linear_combination hh

private theorem profile_formula (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) {a e : ℝ} (ha : 0 < a) (he : 0 < e) :
    Frechet.profile g a e = n * log a + n * log (n / Frechet.powerSum g a e) -
      (a+1) * (∑ i, log (g i+e)) - n := by
  obtain ⟨hs, hp, _⟩ := Frechet.heldShape hn hg ha he
  have hpos (i : Fin n) : 0 < g i+e := add_pos_of_nonneg_of_pos (hg i) he
  have hsum : 0 < Frechet.powerSum g a e := Finset.sum_pos
    (fun i _ ↦ rpow_pos_of_pos (hpos i) _) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hl (s : ℝ) (hs : 0 < s) :
      Frechet.logLik g a e s = n * log a + n * log (s ^ a) -
        (a + 1) * (∑ i, log (g i + e)) - s ^ a * Frechet.powerSum g a e := by
    unfold Frechet.logLik Frechet.logDensity Frechet.powerSum
    simp only [log_div (hpos _).ne' hs.ne', div_rpow (hpos _).le hs.le, rpow_neg hs.le,
      div_inv_eq_mul]
    simp only [Finset.sum_sub_distrib, ← Finset.mul_sum, ← Finset.sum_mul,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, log_rpow hs]
    ring
  unfold Frechet.profile
  rw [hl _ hs, hp, div_mul_cancel₀ _ hsum.ne']

private theorem two_finite_formula (hn : 0 < n) {g : Fin n → ℝ} {d t b : ℝ}
    (hd : 0 < d) (ht : 0 < t) (hb : 0 < b) (htwo : ∀ i, g i = 0 ∨ g i = d)
    (hk : Frechet.minimumCount g ≠ 0) :
    Frechet.profile g b⁻¹ (d / (exp (b*t)-1)) =
      twoHeight n (Frechet.minimumCount g) d t b := by
  classical
  let k : ℝ := Frechet.minimumCount g
  let q : ℝ := (n : ℝ) - k
  let e := d / (exp (b*t)-1)
  have hnR : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hkR : 0 < k := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hk)
  have hq : 0 ≤ q := by
    apply sub_nonneg.mpr
    change (Frechet.minimumCount g : ℝ) ≤ (n : ℝ)
    unfold Frechet.minimumCount
    exact_mod_cast (Finset.card_filter_le Finset.univ (fun i ↦ g i = 0)).trans_eq
      (by simp : (Finset.univ : Finset (Fin n)).card = n)
  have hden : 0 < exp (b*t)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hb ht))
  have he : 0 < e := div_pos hd hden
  have hed : e+d = e*exp (b*t) := by dsimp [e]; field_simp; ring
  have hc : 0 < k+q*exp (-t) := add_pos_of_pos_of_nonneg hkR (mul_nonneg hq (exp_pos _).le)
  have hlogsum : ∑ i, log (g i+e) = n*log e+q*(b*t) := by
    rw [two_sum htwo (fun x ↦ log (x+e))]
    simp only [zero_add, add_comm d e, hed, log_mul he.ne' (exp_pos _).ne', log_exp]
    dsimp [q,k]
    ring
  have hsum : Frechet.powerSum g b⁻¹ e = e ^ (-b⁻¹) * (k+q*exp (-t)) := by
    unfold Frechet.powerSum
    rw [two_sum htwo (fun x ↦ (x+e)^(-b⁻¹))]
    simp only [zero_add, add_comm d e, hed, mul_rpow he.le (exp_pos _).le,
      ← exp_mul]
    have hh : (b*t) * -b⁻¹ = -t := by field_simp
    rw [hh]
    dsimp [q,k]
    ring
  rw [profile_formula hn (fun i ↦ (htwo i).elim (fun h ↦ h ▸ le_rfl) (fun h ↦ h ▸ hd.le))
    (inv_pos.mpr hb) he, hsum, hlogsum, log_inv,
    log_div hnR.ne' (mul_pos (rpow_pos_of_pos he _) hc).ne',
    log_mul (rpow_pos_of_pos he _).ne' hc.ne', log_rpow he]
  unfold twoHeight logChord
  rw [ite_eq_right hb.ne', log_div hden.ne' hb.ne',
    log_div hc.ne' hnR.ne']
  change _ = _
  have hh : log e = log d - log (exp (b*t)-1) := log_div hd.ne' hden.ne'
  rw [hh]
  dsimp [q,k]
  field_simp [hb.ne']
  ring

private theorem two_gumbel_bound (hn : 0 < n) {g : Fin n → ℝ} {d t : ℝ}
    (hd : 0 < d) (ht : 0 < t) (htwo : ∀ i, g i = 0 ∨ g i = d)
    (hz : ∃ i, g i = 0) (hk : 2 * Frechet.minimumCount g < n) :
    twoHeight n (Frechet.minimumCount g) d t 0 ≤ EVFrechet.profile g 0 := by
  let k : ℝ := Frechet.minimumCount g
  let q : ℝ := (n : ℝ) - k
  let C := (k+q*exp (-t))/n
  let s := d/t
  have hnR : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hks : 0 < k := by
    obtain ⟨i,hi⟩ := hz
    exact Nat.cast_pos.mpr (Finset.card_pos.mpr ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ _,hi⟩⟩)
  have hq : 0 ≤ q := by
    have h : (Frechet.minimumCount g : ℝ) < n := by
      exact_mod_cast (by omega : Frechet.minimumCount g < n)
    exact sub_nonneg.mpr h.le
  have hC : 0 < C := div_pos (add_pos_of_pos_of_nonneg hks (mul_nonneg hq (exp_pos _).le)) hnR
  have hs : 0 < s := div_pos hd ht
  let v : ℝ × ℝ := (-(s*log C),s)
  have hv : v ∈ GEV.domain g 0 := by
    exact ⟨hs,fun i ↦ by simp [GEV.supportArg]⟩
  have hne : LocationScale.Nonconstant g := by
    obtain ⟨i,hi⟩ := hz
    unfold LocationScale.Nonconstant
    by_contra! h
    have hz' (j : Fin n) : g j = 0 := (h j i).trans hi
    have hc : Frechet.minimumCount g = n := by simp [Frechet.minimumCount,hz']
    omega
  obtain ⟨p,hp,hm⟩ := (GEV.zero_unique hne).exists
  have hBound : BddAbove (GEV.logLik g 0 '' GEV.domain g 0) :=
    ⟨GEV.logLik g 0 p,by rintro _ ⟨r,hr,rfl⟩; exact hm hr⟩
  have he : GEV.logLik g 0 v = twoHeight n (Frechet.minimumCount g) d t 0 := by
    unfold GEV.logLik
    simp only [ite_true]
    rw [two_sum htwo (fun x ↦ -log v.2 - ((x-v.1)/v.2) - exp (-((x-v.1)/v.2)))]
    have h₀ : (0-v.1)/v.2 = log C := by dsimp [v]; field_simp; ring
    have h₁ : (d-v.1)/v.2 = t+log C := by dsimp [v,s]; field_simp; ring
    change k * _ + q * _ = _
    rw [h₀,h₁,neg_add,exp_add,exp_neg (log C),exp_log hC]
    unfold twoHeight logChord
    simp only [ite_true,add_zero]
    have hnc : (k+q*exp (-t))*C⁻¹ = n := by
      have hh : k+q*exp (-t) = n*C := by unfold C; field_simp
      rw [hh,mul_inv_cancel_right₀ hC.ne']
    have hlog : log v.2 = log d - log t := log_div hd.ne' ht.ne'
    rw [hlog]
    change _ = n*log t - q*1*t - n*log C - n - n*log d
    have hkn : k+q = n := by dsimp [q]; ring
    linear_combination -hnc - hkn*(log d-log t+log C)
  rw [← he]
  exact le_csSup hBound ⟨v,hv,rfl⟩


private theorem two_level_winner (hn : 0 < n) {g : Fin n → ℝ} {d : ℝ} (hd : 0 < d)
    (htwo : ∀ i, g i = 0 ∨ g i = d) (hz : ∃ i, g i = 0) (hk : 2 * Frechet.minimumCount g < n) :
    let L := fun p : AE3Frechet.Parameters ↦ Frechet.logLik g p.1 p.2.1 p.2.2
    ∃ q ∈ Frechet.domain,
      (∀ p ∈ Frechet.domain,
        IsMaxOn (fun v ↦ Frechet.logLik g 1 v.1 v.2) Frechet.domain p ↔ p = q) ∧
      ((∃ p ∈ fitted, IsMaxOn L fitted p) ↔ EVFrechet.profile g 0 ≤ L (1,q)) ∧
      ∀ p ∈ fitted, IsMaxOn L fitted p ↔ EVFrechet.profile g 0 ≤ L (1,q) ∧ p = (1,q) := by
  intro L
  have hg (i : Fin n) : 0 ≤ g i := (htwo i).elim (fun h ↦ h ▸ le_rfl) (fun h ↦ h ▸ hd.le)
  have hE : 0 < Frechet.collapseExponent g 1 := by
    have he : (2 : ℝ) * (Frechet.minimumCount g : ℝ) < n := by exact_mod_cast hk
    unfold Frechet.collapseExponent
    linarith
  obtain ⟨q,⟨hq,hmax⟩,hu⟩ := Frechet.heldShape_joint_unique hn hg hz one_pos hE
  have hqmem : (1,q) ∈ fitted := ⟨le_rfl,hq⟩
  have bound (p : AE3Frechet.Parameters) (hp : p ∈ fitted) (ha : 1 < p.1) :
      L p < max (EVFrechet.profile g 0) (L (1,q)) := by
    let b := p.1⁻¹
    let e := p.2.1
    have hb : 0 < b := inv_pos.mpr (zero_lt_one.trans ha)
    have hb' : b < 1 := by dsimp [b]; exact inv_lt_one_of_one_lt₀ ha
    have he : 0 < e := hp.2.1
    have hpval : L p ≤ Frechet.profile g p.1 e := by
      by_cases h : p.2.2 = Frechet.scale g p.1 e
      · change Frechet.logLik g p.1 e p.2.2 ≤ _
        rw [h]
        exact le_rfl
      · exact ((Frechet.heldShape hn hg (zero_lt_one.trans ha) he).2.2 _ hp.2.2 h).le
    let t := log (1+d/e)/b
    have ht : 0 < t := div_pos (log_pos (by linarith [div_pos hd he])) hb
    have ht' : b*t = log (1+d/e) := by dsimp [t]; field_simp
    have he' : d / (exp (b*t)-1) = e := by
      rw [ht', exp_log (by positivity : 0 < 1+d/e), add_sub_cancel_left]
      field_simp
    have hcount : Frechet.minimumCount g ≠ 0 := by
      obtain ⟨i,hi⟩ := hz
      exact (Finset.card_pos.mpr ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ _,hi⟩⟩).ne'
    have hf := two_finite_formula hn hd ht hb htwo hcount
    rw [he', show b⁻¹ = p.1 from inv_inv _] at hf
    have hstrict := (twoHeight_convex (d := d) hn (Frechet.minimumCount g) ht).2
      (show (0 : ℝ) ∈ Icc 0 1 from ⟨le_rfl,zero_le_one⟩)
      (show (1 : ℝ) ∈ Icc 0 1 from ⟨zero_le_one,le_rfl⟩)
      zero_ne_one (sub_pos.mpr hb') hb (show 1-b+b=1 by ring)
    simp only [smul_eq_mul,mul_zero,mul_one,zero_add] at hstrict
    have hright (r : ℝ) (hr : 0 < r) : Frechet.profile g 1 r ≤ L (1,q) := by
      have hs := (Frechet.heldShape hn hg one_pos hr).1
      exact hmax (show (r,Frechet.scale g 1 r) ∈ Frechet.domain from ⟨hr,hs⟩)
    have h1 : twoHeight n (Frechet.minimumCount g) d t 1 ≤ L (1,q) := by
      rw [← two_finite_formula hn hd ht one_pos htwo hcount, inv_one]
      exact hright _ (div_pos hd (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos one_pos ht))))
    have h0 := two_gumbel_bound hn hd ht htwo hz hk
    let A := max (EVFrechet.profile g 0) (L (1,q))
    have h0' : twoHeight n (Frechet.minimumCount g) d t 0 ≤ A := h0.trans (le_max_left _ _)
    have h1' : twoHeight n (Frechet.minimumCount g) d t 1 ≤ A := h1.trans (le_max_right _ _)
    have hs := add_le_add (mul_le_mul_of_nonneg_left h0' (sub_nonneg.mpr hb'.le))
      (mul_le_mul_of_nonneg_left h1' hb.le)
    rw [← add_mul, show 1-b+b=1 by ring, one_mul] at hs
    exact hpval.trans_lt (hf ▸ hstrict.trans_le hs)
  have reach (p : AE3Frechet.Parameters) (hp : p ∈ fitted) (hm : IsMaxOn L fitted p) :
      EVFrechet.profile g 0 ≤ L p := by
    have hev : ∃ v, IsGreatest (EVFrechet.fittedValues g) v :=
      greatest_iff.mpr ⟨p,hp,hm⟩
    obtain ⟨_, b, hb, h⟩ := (EVFrechet.all_free_criterion hn hg hz).2.mp hev
    apply h.trans
    rw [EVFrechet.profile_eq_frechet hg hz hb.1]
    have he : {v | ∃ q ∈ Frechet.domain, Frechet.logLik g b⁻¹ q.1 q.2 = v}.Nonempty :=
      ⟨Frechet.logLik g b⁻¹ 1 1, (1,1), ⟨one_pos,one_pos⟩, rfl⟩
    apply csSup_le he
    rintro _ ⟨r,hr,rfl⟩
    exact hm (show (b⁻¹,r) ∈ fitted from
      ⟨(one_le_inv₀ hb.1).mpr hb.2,hr⟩)
  have force (p : AE3Frechet.Parameters) (hp : p ∈ fitted) (hm : IsMaxOn L fitted p) :
      EVFrechet.profile g 0 ≤ L (1,q) ∧ p = (1,q) := by
    have hF := reach p hp hm
    have hQ := isMaxOn_iff.mp hm (1,q) hqmem
    have hshape : p.1 = 1 := by
      by_contra h
      have hgt : 1 < p.1 := lt_of_le_of_ne hp.1 (Ne.symm h)
      exact (bound p hp hgt).not_ge (max_le hF hQ)
    have hsub : IsMaxOn (fun v ↦ Frechet.logLik g 1 v.1 v.2) Frechet.domain p.2 := by
      intro v hv
      have h := isMaxOn_iff.mp hm (1,v) (show (1,v) ∈ fitted from ⟨le_rfl,hv⟩)
      change Frechet.logLik g 1 v.1 v.2 ≤ Frechet.logLik g 1 p.2.1 p.2.2
      simpa only [L,hshape] using h
    have hpq : p = (1,q) := Prod.ext hshape (hu p.2 ⟨hp.2,hsub⟩)
    exact ⟨by simpa only [hpq] using hF,hpq⟩
  have hfit (h : EVFrechet.profile g 0 ≤ L (1,q)) : IsMaxOn L fitted (1,q) := by
    intro p hp
    rcases hp.1.eq_or_lt with he | hgt
    · have hh := hmax (show p.2 ∈ Frechet.domain from hp.2)
      change L p ≤ L (1,q)
      change Frechet.logLik g 1 p.2.1 p.2.2 ≤ L (1,q) at hh
      simpa only [L,← he] using hh
    · exact ((bound p hp hgt).trans_le (max_le h le_rfl)).le
  exact ⟨q,hq,fun p hp ↦ ⟨fun h ↦ hu p ⟨hp,h⟩,fun h ↦ h.symm ▸ hmax⟩,
    ⟨fun ⟨p,hp,hm⟩ ↦ (force p hp hm).1, fun h ↦ ⟨(1,q),hqmem,hfit h⟩⟩,
    fun p hp ↦ ⟨force p hp, fun ⟨h,he⟩ ↦ he.symm ▸ hfit h⟩⟩


/-- The fitted branch starts at shape one. It attains exactly for a
strict minimum minority with a finite height reaching the Gumbel profile,
and has a singleton almost everywhere on each chart of seven free levels. -/
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let N := Fintype.card (Σ i, Fin (w i))
      let k := Frechet.minimumCount g
      let D : Set AE3Frechet.Parameters := Ici 1 ×ˢ Frechet.domain
      let ell := fun p : AE3Frechet.Parameters ↦ Frechet.logLik g p.1 p.2.1 p.2.2
      (¬ BddAbove {v | ∃ a > 0, ∃ p ∈ Frechet.domain, Frechet.logLik g a p.1 p.2 = v}) ∧
      ((∃ p ∈ D, IsMaxOn ell D p) ↔
        2 * k < N ∧ ∃ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g 0 ≤ EVFrechet.profile g b) ∧
      (N < 2 * k → ¬ BddAbove (EVFrechet.fittedValues g)) ∧
      (N = 2 * k →
        let A := (N : ℝ) * (log 2 - 1) - 2 * ∑ i, log (g i)
        IsLUB (EVFrechet.fittedValues g) A ∧ (∀ v ∈ EVFrechet.fittedValues g, v < A) ∧
        Tendsto (Frechet.profile g 1) (𝓝[>] 0) (𝓝 A) ∧ EVFrechet.profile g 0 < A) ∧
      (2 * k < N →
        ((∀ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g b < EVFrechet.profile g 0) ↔
          IsLUB (EVFrechet.fittedValues g) (EVFrechet.profile g 0) ∧
            ¬ ∃ p ∈ D, IsMaxOn ell D p) ∧
        (∃! p : ℝ × ℝ, p ∈ Frechet.domain ∧
          IsMaxOn (fun q ↦ Frechet.logLik g 1 q.1 q.2) Frechet.domain p) ∧
        (∀ d > 0, (∀ i, x i = m ∨ x i = m+d) →
          ∃ q ∈ Frechet.domain,
            (∀ p ∈ Frechet.domain,
              IsMaxOn (fun v ↦ Frechet.logLik g 1 v.1 v.2) Frechet.domain p ↔ p = q) ∧
            ((∃ p ∈ D, IsMaxOn ell D p) ↔ EVFrechet.profile g 0 ≤ ell (1,q)) ∧
            ∀ p ∈ D, IsMaxOn ell D p ↔ EVFrechet.profile g 0 ≤ ell (1,q) ∧ p = (1,q)))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D : Set AE3Frechet.Parameters := Ici 1 ×ˢ Frechet.domain
      let ell := fun p : AE3Frechet.Parameters ↦ Frechet.logLik g p.1 p.2.1 p.2.2
      (∃! p, p ∈ D ∧ IsMaxOn ell D p) ↔
        2 * Frechet.minimumCount g < Fintype.card (Σ i, Fin (w i)) ∧
          ∃ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g 0 ≤ EVFrechet.profile g b) := by
  have hN := AE6Counts.expanded_card_pos hw hn
  have gaps (x : Fin n → ℝ) (m : ℝ) (hm : ∀ i, m ≤ x i) (hmin : ∃ i, x i = m) :
      (∀ j, 0 ≤ expanded w (fun i ↦ x i - m) j) ∧
        ∃ j, expanded w (fun i ↦ x i - m) j = 0 :=
    ⟨fun _ ↦ sub_nonneg.mpr (hm _), (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
      (by obtain ⟨i, hi⟩ := hmin; exact ⟨i, sub_eq_zero.mpr hi⟩)⟩
  constructor
  · intro x m hm hmin g N k D ell
    obtain ⟨hg, hz⟩ := gaps x m hm hmin
    obtain ⟨hu, hv⟩ := EVFrechet.all_free_criterion hN hg hz
    obtain ⟨hmajor, hhalf, hminor⟩ := EVFrechet.all_free_failure hN hg hz
    rw [greatest_iff] at hv
    refine ⟨hu, hv, hmajor, hhalf, fun hk ↦ ⟨?_, ?_, ?_⟩⟩
    · have h := hminor hk
      rw [greatest_iff] at h
      exact h
    · apply Frechet.heldShape_joint_unique hN hg hz one_pos
      have hk' : (2 : ℝ) * (k : ℝ) < (N : ℝ) := by exact_mod_cast hk
      change 0 < 1 * ((N : ℝ) - (k : ℝ)) - (k : ℝ)
      linarith
    · intro d hd htwo
      exact two_level_winner hN hd
        (fun j ↦ (htwo _).imp sub_eq_zero.mpr (fun h ↦ by
          change _ - m = d
          rw [h]
          ring)) hz hk
  intro hseven
  filter_upwards [AE3Frechet.all_free_ae_unique hseven w hw] with x hu m hm hmin g D ell
  obtain ⟨hg, hz⟩ := gaps x m hm hmin
  have hc := (EVFrechet.all_free_criterion hN hg hz).2
  rw [greatest_iff] at hc
  have he := winner (D := D) (w := w) hm hmin (gapEquivAll m) id Prod.fst
    (fun p ↦ p.2.1) (fun p ↦ p.2.2) (fun _ ↦ rfl) (fun _ ↦ Iff.rfl)
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    (gapEquivAll m).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq)))).trans hc

end

end UnivariateML.AE6Frechet

end
