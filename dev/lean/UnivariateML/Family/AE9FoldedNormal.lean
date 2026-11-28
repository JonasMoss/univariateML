module

public import UnivariateML.Family.LocScaleFoldedNormal
public import UnivariateML.Family.TiesFoldedNormal
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

public import Mathlib.Analysis.SpecialFunctions.Artanh
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

/-!
# Folded-normal spatial-score comparison

The comparison includes the half-normal and any fixed count at zero.
For samples with zeros and one positive level, an integral ratio gives
pointwise uniqueness and the threshold for a positive fitted location.
-/

@[expose] public section

namespace UnivariateML.AE9FoldedNormal

open Set Filter Real MeasureTheory
open scoped Topology

noncomputable section

private def H (u : ℝ) := tanh u - u / cosh u ^ 2

private theorem tanh_deriv (u : ℝ) : HasDerivAt tanh (1 / cosh u ^ 2) u := by
  rw [show tanh = fun t ↦ sinh t / cosh t from funext tanh_eq_sinh_div_cosh]
  convert (hasDerivAt_sinh u).div (hasDerivAt_cosh u) (cosh_pos u).ne' using 1
  have E := cosh_sq_sub_sinh_sq u
  convert congrArg (fun r : ℝ ↦ r / cosh u ^ 2) E.symm using 1; ring

private theorem H_deriv (u : ℝ) :
    HasDerivAt H (2 * u * sinh u / cosh u ^ 3) u := by
  unfold H
  convert (tanh_deriv u).sub
    ((hasDerivAt_id u).div ((hasDerivAt_cosh u).pow 2)
      (pow_ne_zero _ (cosh_pos u).ne')) using 1
  · rfl
  · simp only [Pi.pow_apply, id_eq, Nat.reduceSub, pow_one, Nat.cast_ofNat]
    field_simp [(cosh_pos u).ne']; ring

private theorem H_mono : StrictMonoOn H (Ici 0) := by
  apply strictMonoOn_of_deriv_pos (convex_Ici _)
  · exact fun u _ ↦ (H_deriv u).continuousAt.continuousWithinAt
  · intro u hu
    rw [interior_Ici] at hu
    rw [(H_deriv u).deriv]
    have hu' : 0 < u := hu
    have hp : 0 < sinh u := by simpa only [sinh_zero] using sinh_strictMono hu'
    positivity

private theorem H_zero : H 0 = 0 := by simp [H, tanh_eq_sinh_div_cosh]

private theorem scaled_strictAnti {a b : ℝ} (hb : 0 ≤ b) (hab : b < a) :
    StrictAntiOn (fun x ↦ (a * tanh (a * x) - b * tanh (b * x)) / x) (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
  · apply ContinuousOn.div
    · simp only [tanh_eq_sinh_div_cosh]
      exact ((continuous_const.mul
        ((continuous_sinh.comp (continuous_const.mul continuous_id)).div
          (continuous_cosh.comp (continuous_const.mul continuous_id)) (fun _ ↦ (cosh_pos _).ne'))).sub
        (continuous_const.mul
        ((continuous_sinh.comp (continuous_const.mul continuous_id)).div
          (continuous_cosh.comp (continuous_const.mul continuous_id))
          (fun _ ↦ (cosh_pos _).ne')))).continuousOn
    · exact continuousOn_id
    · exact fun x hx ↦ (show 0 < x from hx).ne'
  · intro x hx
    rw [interior_Ioi] at hx
    have hx' : 0 < x := hx
    have ha : 0 < a := hb.trans_lt hab
    have hp := (tanh_deriv (a*x)).comp x ((hasDerivAt_id x).const_mul a)
    have hq := (tanh_deriv (b*x)).comp x ((hasDerivAt_id x).const_mul b)
    have hd : HasDerivAt (fun x ↦ (a * tanh (a*x) - b * tanh (b*x)) / x)
        ((-a * H (a*x) + b * H (b*x)) / x ^ 2) x := by
      convert ((hp.const_mul a).sub (hq.const_mul b)).div (hasDerivAt_id x) hx'.ne' using 1
      · rfl
      · simp only [H, id_eq, Function.comp_apply, Pi.sub_apply]
        ring
    rw [hd.deriv]
    apply div_neg_of_neg_of_pos _ (sq_pos_of_pos hx')
    have h₁ := H_mono (show b*x ∈ Ici 0 from mul_nonneg hb hx'.le)
      (show a*x ∈ Ici 0 from mul_nonneg ha.le hx'.le) (mul_lt_mul_of_pos_right hab hx')
    have h₂ : 0 ≤ H (b*x) := by
      rw [← H_zero]
      exact H_mono.monotoneOn (show 0 ∈ Ici (0 : ℝ) from le_rfl)
        (show b*x ∈ Ici 0 from mul_nonneg hb hx'.le) (mul_nonneg hb hx'.le)
    nlinarith [mul_lt_mul_of_pos_left h₁ ha, mul_le_mul_of_nonneg_right hab.le h₂]

/-- At two distinct positive observations equal folded-normal spatial scores
identify physical location and variance, including location zero. -/
private theorem identify_of_two_scores {μ ν s t x y : ℝ}
    (hμ : 0 ≤ μ) (hν : 0 ≤ ν) (hs : 0 < s) (ht : 0 < t)
    (hx : 0 < x) (hxy : x < y)
    (he : ∀ z ∈ ({x, y} : Set ℝ),
      -z / s + (μ / s) * tanh (μ / s * z) =
        -z / t + (ν / t) * tanh (ν / t * z)) :
    μ = ν ∧ s = t := by
  let a := μ / s
  let b := ν / t
  have hb : 0 ≤ b := div_nonneg hν ht.le
  have ha : 0 ≤ a := div_nonneg hμ hs.le
  have hy : 0 < y := hx.trans hxy
  have E (z : ℝ) (hz : 0 < z) (hm : z ∈ ({x, y} : Set ℝ)) :
      (a * tanh (a*z) - b * tanh (b*z)) / z = s⁻¹ - t⁻¹ := by
    apply (div_eq_iff hz.ne').mpr
    have h := he z hm
    change -z / s + a * tanh (a*z) = -z / t + b * tanh (b*z) at h
    simp only [div_eq_mul_inv] at h
    linear_combination h
  have e₁ := E x hx (by simp)
  have e₂ := E y hy (by simp)
  have hab : a = b := by
    rcases lt_trichotomy a b with h | h | h
    · have hh := scaled_strictAnti ha h (show x ∈ Ioi 0 from hx)
        (show y ∈ Ioi 0 from hy) hxy
      have e₁' : (b * tanh (b*x) - a * tanh (a*x)) / x = -(s⁻¹ - t⁻¹) := by
        rw [← e₁, ← neg_div, neg_sub]
      have e₂' : (b * tanh (b*y) - a * tanh (a*y)) / y = -(s⁻¹ - t⁻¹) := by
        rw [← e₂, ← neg_div, neg_sub]
      dsimp only at hh
      rw [e₁', e₂'] at hh
      exact (lt_irrefl _ hh).elim
    · exact h
    · have hh := scaled_strictAnti hb h (show x ∈ Ioi 0 from hx)
        (show y ∈ Ioi 0 from hy) hxy
      dsimp only at hh
      rw [e₁, e₂] at hh
      exact (lt_irrefl _ hh).elim
  have hst : s = t := by
    rw [hab, sub_self, zero_div] at e₁
    exact inv_injective (sub_eq_zero.mp e₁.symm)
  exact ⟨(div_left_inj₀ hs.ne').mp (by simpa only [a, b, ← hst] using hab), hst⟩

private def region : Set ((ℝ × ℝ) × ℝ) := {z | 0 < z.1.2 ∧ 0 < z.2}

private def kernel (μ t x : ℝ) : ℝ :=
  -log t / 2 - (x ^ 2 + μ ^ 2) / (2 * t) + log (2 * cosh (μ / t * x))

private theorem kernel_formula (μ t x : ℝ) :
    kernel μ t x = -log t / 2 - (x - μ) ^ 2 / (2 * t) +
      log (1 + exp (-(2 * μ * x) / t)) := by
  let z := μ / t * x
  have E : 2 * cosh z = exp z * (1 + exp (-2 * z)) := by
    rw [cosh_eq, mul_add, mul_one, ← exp_add, show z + -2 * z = -z by ring]
    ring
  unfold kernel
  change _ + log (2 * cosh z) = _
  rw [E, log_mul (exp_pos _).ne' (by positivity), log_exp]
  rw [show -2 * z = -(2 * μ * x) / t by dsimp [z]; ring]
  dsimp [z]
  ring

private theorem kernel_neg (μ t x : ℝ) : kernel (-μ) t x = kernel μ t x := by
  unfold kernel
  rw [neg_sq, show -μ / t * x = -(μ / t * x) by ring, cosh_neg]

private def weightedKernel (c : ℝ) (z : (ℝ × ℝ) × ℝ) : ℝ :=
  kernel z.1.1 z.1.2 z.2 + c * kernel z.1.1 z.1.2 0

private theorem analytic_kernel (c : ℝ) : AnalyticOnNhd ℝ (weightedKernel c) region := by
  intro z hz
  have ht : 0 < z.1.2 := hz.1
  have hμ : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.1) z := analyticAt_fst.comp analyticAt_fst
  have ht' : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.2) z := analyticAt_snd.comp analyticAt_fst
  have hx : AnalyticAt ℝ Prod.snd z := analyticAt_snd
  have harg := (hμ.div ht' ht.ne').mul hx
  have hcosh : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ 2 * cosh (y.1.1 / y.1.2 * y.2)) z :=
    analyticAt_const.mul (analyticAt_cosh.comp harg)
  have hlog : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ log (2 * cosh (y.1.1 / y.1.2 * y.2))) z :=
    (analyticAt_log (mul_pos two_pos (cosh_pos (z.1.1 / z.1.2 * z.2)))).comp
      (f := fun y : (ℝ × ℝ) × ℝ ↦ 2 * cosh (y.1.1 / y.1.2 * y.2)) (x := z) hcosh
  have hden : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ 2 * y.1.2) z :=
    analyticAt_const.mul ht'
  have hlogt : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ log y.1.2) z :=
    (analyticAt_log ht).comp (f := fun y : (ℝ × ℝ) × ℝ ↦ y.1.2) (x := z) ht'
  have hbase : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ -log y.1.2 / 2) z :=
    hlogt.neg.div_const
  have hz0 : AnalyticAt ℝ (fun y : (ℝ × ℝ) × ℝ ↦ kernel y.1.1 y.1.2 0) z := by
    simp only [kernel, zero_pow (by decide : (2 : ℕ) ≠ 0), zero_add, mul_zero, cosh_zero, mul_one]
    exact (hbase.sub ((hμ.pow 2).div hden (mul_pos two_pos ht).ne')).add analyticAt_const
  exact (((hbase.sub (((hx.pow 2).add (hμ.pow 2)).div hden
    (mul_pos two_pos ht).ne')).add hlog).add (analyticAt_const.mul hz0))

private theorem score_eq (c μ t x : ℝ) (ht : 0 < t) (hx : 0 < x) :
    AE5Weighted.score (weightedKernel c) (μ, t) x =
      -x / t + (μ / t) * tanh (μ / t * x) := by
  have h := hasDerivAt_id x
  have harg := h.const_mul (μ / t)
  have hc := ((hasDerivAt_cosh (μ / t * x)).comp x harg).const_mul 2
  have hl := hc.log (mul_ne_zero (by norm_num) (cosh_pos _).ne')
  have hq := (((h.pow 2).add_const (μ ^ 2)).div_const (2 * t)).const_sub (-log t / 2)
  have hd : HasDerivAt (fun y ↦ weightedKernel c ((μ,t), y))
      (-x / t + (μ / t) * tanh (μ / t * x)) x := by
    convert ((hq.add hl).add_const (c * kernel μ t 0)) using 1
    · rfl
    · simp only [tanh_eq_sinh_div_cosh, id_eq, Function.comp_apply, Nat.reduceSub, pow_one, Nat.cast_ofNat]
      field_simp [ht.ne', (cosh_pos (μ / t * x)).ne']
  have he : HasDerivAt (fun y ↦ weightedKernel c ((μ,t), y))
      (AE5Weighted.score (weightedKernel c) (μ,t) x) x :=
    ((analytic_kernel c ((μ,t), x) ⟨ht,hx⟩).differentiableAt.hasFDerivAt).comp_hasDerivAt x
      ((hasDerivAt_const x (μ,t)).prodMk (hasDerivAt_id x))
  exact he.unique hd

private theorem sum_kernel {N : ℕ} (hN : 0 < N) (z : Fin N → ℝ) (p : ℝ × ℝ) :
    (∑ j, kernel p.1 p.2 (z j)) = (N : ℝ) * FoldedNormal.logLik z p.1 p.2 := by
  simp_rw [kernel_formula, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div]
  unfold FoldedNormal.logLik FoldedNormal.D FoldedNormal.avg
  field_simp [show (N : ℝ) ≠ 0 by exact_mod_cast hN.ne']

/-- Two distinct free positive levels give a.e. attainment of exactly one
folded-normal pair on a chart with any fixed number of zeros. -/
private theorem all_free_two_positive {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (k : ℕ) :
    let W := Fin.append (fun _ : Fin 1 ↦ k) w
    let z := fun x ↦ AE5Lomax.expanded W (Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x)
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ) ↦ FoldedNormal.logLik (z x) p.1 p.2
    (∀ x, (∀ i, 0 < x i) →
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, z x i ≠ z x j)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i < x j) →
      ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) := by
  intro W z S L
  have hwpos : 0 < ∑ i, (w i : ℝ) := by
    exact Finset.sum_pos' (fun i _ ↦ by positivity)
      ⟨⟨0, hn⟩, Finset.mem_univ _, by exact_mod_cast hw ⟨0, hn⟩⟩
  have hN : 0 < Fintype.card (Σ i, Fin (W i)) := by
    let i : Fin n := ⟨0, hn⟩
    exact Fintype.card_pos_iff.mpr ⟨⟨Fin.natAdd 1 i, ⟨0, by simpa [W] using hw i⟩⟩⟩
  have znonneg (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) (j) : 0 ≤ z x j := by
    change 0 ≤ Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x _
    exact Fin.addCases (motive := fun j ↦ 0 ≤ Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x j)
      (fun i ↦ by simp) (fun i ↦ by simpa using (hx i).le) _
  have existence (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
      (∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, z x i ≠ z x j := by
    rw [← LocScaleFoldedNormal.joint_criterion hN (z x) (znonneg x hx)]
    constructor
    · rintro ⟨⟨a,t⟩, hp, hm⟩
      exact ⟨a,t,hp.1,hp.2,fun b s hb hs ↦ hm (show (b,s) ∈ S from ⟨hb,hs⟩)⟩
    · rintro ⟨a,t,ha,ht,hm⟩
      exact ⟨(a,t), ⟨ha,ht⟩, fun q hq ↦ hm q.1 q.2 hq.1 hq.2⟩
  refine ⟨existence, ?_⟩
  let c := (k : ℝ) / ∑ i, (w i : ℝ)
  have ho : IsOpen region := (isOpen_lt continuous_const
    (continuous_snd.comp continuous_fst)).inter (isOpen_lt continuous_const continuous_snd)
  filter_upwards [AE6Compete.ae_weighted_cross_scores ho (analytic_kernel c)
    ho (analytic_kernel c) w hw] with x Hx hx hxy
  obtain ⟨i,j,hij⟩ := hxy
  have expand (i : Fin n) : ∃ j, z x j = x i := by
    let a : Σ l, Fin (W l) := ⟨Fin.natAdd 1 i, ⟨0, by simpa [W] using hw i⟩⟩
    exact ⟨Fintype.equivFin _ a, by simp [z, AE5Lomax.expanded, a]⟩
  obtain ⟨i', hi⟩ := expand i
  obtain ⟨j', hj⟩ := expand j
  apply (AE6Counts.existsUnique_iff_exists ?_).mpr
    ((existence x hx).mpr ⟨i',j',by rw [hi,hj]; exact hij.ne⟩)
  intro p q hp hq
  let K := AE3WeightedChart.likelihood (weightedKernel c) (fun _ ↦ 0) w
  have E (v : ℝ × ℝ) : K v x = (Fintype.card (Σ i, Fin (W i)) : ℝ) * L x v := by
    rw [← sum_kernel hN (z x) v]
    change _ = ∑ j, kernel v.1 v.2 (AE5Lomax.expanded W _ j)
    rw [AE6Counts.sum_expanded W _ (kernel v.1 v.2), Fin.sum_univ_add, Fin.sum_univ_one]
    simp only [W, Fin.append_left, Fin.append_right]
    dsimp [K, AE3WeightedChart.likelihood, weightedKernel]
    simp only [zero_add, mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    have hc : (∑ i, (w i : ℝ)) * c = k := by
      dsimp [c]
      field_simp [hwpos.ne']
    rw [← mul_assoc, hc]
    ring
  have toWinner (v : ℝ × ℝ) (hv : v ∈ S) (hm : IsMaxOn (L x) S v) :
      UniqueAE.Winner (AE3WeightedChart.domain region) K x v := by
    refine ⟨fun i ↦ ⟨hv.2, hx i⟩, fun u hu ↦ ?_⟩
    let i : Fin n := ⟨0,hn⟩
    have hU : 0 < u.2 := (hu i).1
    let r := (|u.1|, u.2)
    have hr : r ∈ S := ⟨abs_nonneg _, hU⟩
    have Eq : K u x = K r x := by
      unfold K AE3WeightedChart.likelihood weightedKernel
      rcases le_total 0 u.1 with h | h
      · simp [r, abs_of_nonneg h]
      · simp [r, abs_of_nonpos h, kernel_neg]
    rw [Eq, E, E]
    exact mul_le_mul_of_nonneg_left (hm hr) (by positivity)
  have hpq : K p x = K q x := by
    rw [E,E]
    congr 1
    exact le_antisymm (hq.2 hp.1) (hp.2 hq.1)
  have hscore := Hx p q (toWinner p hp.1 hp.2) (toWinner q hq.1 hq.2) hpq
  have hsep := identify_of_two_scores hp.1.1 hq.1.1 hp.1.2 hq.1.2 (hx i) hij
  obtain ⟨hμ,ht⟩ := hsep (by
    intro t ht
    simp only [mem_insert_iff, mem_singleton_iff] at ht
    rcases ht with rfl | rfl
    · simpa only [score_eq c p.1 p.2 _ hp.1.2 (hx i), score_eq c q.1 q.2 _ hq.1.2 (hx i)]
        using hscore i
    · simpa only [score_eq c p.1 p.2 _ hp.1.2 (hx j), score_eq c q.1 q.2 _ hq.1.2 (hx j)]
        using hscore j)
  exact Prod.ext hμ ht

private theorem kernel_scale {d t : ℝ} (hd : 0 < d) (ht : 0 < t) (μ x : ℝ) :
    kernel (d * μ) (d ^ 2 * t) (d * x) = kernel μ t x - log d := by
  unfold kernel
  rw [log_mul (pow_ne_zero _ hd.ne') ht.ne', log_pow]
  have E : d * μ / (d ^ 2 * t) * (d * x) = μ / t * x := by
    field_simp [hd.ne', ht.ne']
  rw [E]
  field_simp [hd.ne', ht.ne']; ring

private theorem logLik_scale {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {d t : ℝ} (hd : 0 < d) (ht : 0 < t) (μ : ℝ) :
    FoldedNormal.logLik (fun j ↦ d * x j) (d * μ) (d ^ 2 * t) =
      FoldedNormal.logLik x μ t - log d := by
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  apply (mul_left_cancel₀ hN)
  rw [← sum_kernel hn (fun j ↦ d * x j) (d * μ, d ^ 2 * t), mul_sub,
    ← sum_kernel hn x (μ,t)]
  simp only [kernel_scale hd ht, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]

private theorem max_scale_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {d μ t : ℝ} (hd : 0 < d) (ht : 0 < t) :
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    IsMaxOn (fun p : ℝ × ℝ ↦ FoldedNormal.logLik (fun j ↦ d * x j) p.1 p.2)
      S (d * μ, d ^ 2 * t) ↔
    IsMaxOn (fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2) S (μ,t) := by
  intro S
  constructor
  · intro H p hp
    have hv : (d * p.1, d ^ 2 * p.2) ∈ S :=
      ⟨mul_nonneg hd.le hp.1, mul_pos (sq_pos_of_pos hd) hp.2⟩
    have E :
        FoldedNormal.logLik (fun j ↦ d * x j) (d * p.1) (d ^ 2 * p.2) ≤
          FoldedNormal.logLik (fun j ↦ d * x j) (d * μ) (d ^ 2 * t) := H hv
    rw [logLik_scale hn x hd hp.2, logLik_scale hn x hd ht] at E
    exact (sub_le_sub_iff_right _).mp E
  · intro H p hp
    have hq : (p.1 / d, p.2 / d ^ 2) ∈ S :=
      ⟨div_nonneg hp.1 hd.le, div_pos hp.2 (sq_pos_of_pos hd)⟩
    have E : FoldedNormal.logLik x (p.1 / d) (p.2 / d ^ 2) ≤ FoldedNormal.logLik x μ t :=
      H hq
    have F : d * (p.1 / d) = p.1 := by field_simp
    have G : d ^ 2 * (p.2 / d ^ 2) = p.2 := by field_simp
    change FoldedNormal.logLik (fun j ↦ d * x j) p.1 p.2 ≤
      FoldedNormal.logLik (fun j ↦ d * x j) (d * μ) (d ^ 2 * t)
    rw [← F, ← G, logLik_scale hn x hd hq.2, logLik_scale hn x hd ht]
    exact sub_le_sub_right E _

private theorem moment_scale {n : ℕ} (x : Fin n → ℝ) (d : ℝ) :
    FoldedNormal.m₂ (fun j ↦ d * x j) = d ^ 2 * FoldedNormal.m₂ x := by
  unfold FoldedNormal.m₂ FoldedNormal.avg
  simp only [mul_pow, ← Finset.mul_sum, mul_div_assoc]

private def ties {n : ℕ} (x : Fin n → ℝ) : Prop :=
  let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
  let L := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
  (0, FoldedNormal.m₂ x) ∈ S ∧ IsMaxOn L S (0, FoldedNormal.m₂ x) ∧
    ∃ μ > 0, ∃ t > 0, IsMaxOn L S (μ,t)

private theorem scale_ties {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {d : ℝ} (hd : 0 < d) :
    ties (fun j ↦ d * x j) ↔ ties x := by
  have forward (y : Fin n → ℝ) {c : ℝ} (hc : 0 < c) (hy : ties y) :
      ties (fun j ↦ c * y j) := by
    obtain ⟨h0, hmax, μ, hμ, t, ht, hfit⟩ := hy
    have ht0 : 0 < FoldedNormal.m₂ y := h0.2
    have hm := (max_scale_iff hn y hc ht0).mpr hmax
    have hf := (max_scale_iff hn y hc ht).mpr hfit
    refine ⟨⟨le_rfl, ?_⟩, ?_, c*μ, mul_pos hc hμ, c^2*t, mul_pos (sq_pos_of_pos hc) ht, hf⟩
    · change 0 < FoldedNormal.m₂ (fun j ↦ c * y j)
      rw [moment_scale]
      exact mul_pos (sq_pos_of_pos hc) ht0
    · simpa only [moment_scale, mul_zero] using hm
  refine ⟨fun h ↦ ?_, forward x hd⟩
  have H := forward (fun j ↦ d * x j) (inv_pos.mpr hd) h
  simpa only [← mul_assoc, inv_mul_cancel₀ hd.ne', one_mul] using H

/-- In units where the 99 replicated observations are one, there is
exactly one outlying level above five with a half-normal and a positive
location among its global maximizers. -/
private theorem half_normal_crossing :
    ∃! c, c ∈ Ioi (5 : ℝ) ∧
      let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
      let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
      (0,FoldedNormal.m₂ x) ∈ S ∧ IsMaxOn L S (0,FoldedNormal.m₂ x) ∧
        ∃ μ > 0, ∃ t > 0, IsMaxOn L S (μ,t) := by
  let sample (e : ℝ) : Fin 100 → ℝ := fun i ↦ if i = 0 then 1 else e
  let scaled (c : ℝ) : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
  have hN : 0 < (100 : ℕ) := by decide
  have convert_sample (c : ℝ) (hc : 0 < c) : ties (scaled c) ↔ ties (sample c⁻¹) := by
    have E : scaled c = fun i ↦ c * sample c⁻¹ i := by
      funext i
      by_cases h : i = 0 <;> simp [scaled,sample,h,hc.ne']
    rw [E]
    exact scale_ties hN _ hc
  obtain ⟨e, he, hu⟩ := (show ∃! e, e ∈ Ioo (0 : ℝ) (1/5) ∧ ties (sample e) from
    TiesFoldedNormal.half_normal_positive_location_tie)
  change ∃! c, c ∈ Ioi (5 : ℝ) ∧ ties (scaled c)
  have hc : 5 < e⁻¹ := by
    have H := (inv_lt_inv₀ (by norm_num : (0 : ℝ) < 1/5) (show 0 < e from he.1.1)).mpr he.1.2
    norm_num at H ⊢
    exact H
  have hcp := inv_pos.mpr he.1.1
  refine ⟨e⁻¹, ⟨hc, (convert_sample _ hcp).mpr (by simpa only [inv_inv] using he.2)⟩, ?_⟩
  intro c h
  have hc' : 0 < c := (by norm_num : (0 : ℝ) < 5).trans h.1
  have H : c⁻¹ < 1/5 := by
    have H' := (inv_lt_inv₀ hc' (by norm_num : (0 : ℝ) < 5)).mpr h.1
    norm_num at H' ⊢
    exact H'
  have he' := hu (c⁻¹) ⟨⟨inv_pos.mpr hc',H⟩, (convert_sample c hc').mp h.2⟩
  exact inv_injective (by simpa only [inv_inv] using he')

private def invDen (t x : ℝ) : ℝ := 1 / (1 - t * x ^ 2)

private def ratio (t : ℝ) :=
  (∫ x in (0 : ℝ)..1, x ^ 2 * invDen t x) / (∫ x in (0 : ℝ)..1, invDen t x)

private theorem den_pos {t x : ℝ} (ht : t ∈ Ico (0 : ℝ) 1) (hx : x ∈ Icc (0 : ℝ) 1) :
    0 < 1 - t * x ^ 2 := by
  have hsq : x ^ 2 ≤ 1 := by nlinarith [mul_nonneg hx.1 (sub_nonneg.mpr hx.2)]
  linarith [mul_le_mul_of_nonneg_left hsq ht.1,ht.2]

private theorem den_cont {t : ℝ} (ht : t ∈ Ico (0 : ℝ) 1) :
    ContinuousOn (invDen t) (Icc (0 : ℝ) 1) :=
  continuousOn_const.div ((continuousOn_const.sub
    (continuousOn_const.mul (continuousOn_id.pow 2)))) (fun _ hx ↦ (den_pos ht hx).ne')

private theorem den_int {f : ℝ → ℝ} (hc : ContinuousOn f (Icc (0 : ℝ) 1)) :
    IntervalIntegrable f volume 0 1 := hc.intervalIntegrable_of_Icc zero_le_one

private theorem mean_pos_lt_one {t : ℝ} (ht : t ∈ Ico (0 : ℝ) 1) :
    0 < (∫ x in (0 : ℝ)..1, invDen t x) ∧ 0 < ratio t ∧ ratio t < 1 := by
  have H (x : ℝ) (hx : x ∈ Icc (0 : ℝ) 1) : 0 < invDen t x :=
    one_div_pos.mpr (den_pos ht hx)
  have h₀ : 0 < (∫ x in (0 : ℝ)..1, invDen t x) :=
    intervalIntegral.integral_pos zero_lt_one (den_cont ht)
      (fun x hx ↦ (H x ⟨hx.1.le,hx.2⟩).le) ⟨0,⟨le_rfl,zero_le_one⟩,H 0 ⟨le_rfl,zero_le_one⟩⟩
  have h₁ : 0 < (∫ x in (0 : ℝ)..1, x ^ 2 * invDen t x) :=
    intervalIntegral.integral_pos zero_lt_one ((continuousOn_id.pow 2).mul (den_cont ht))
      (fun x hx ↦ mul_nonneg (sq_nonneg x) (H x ⟨hx.1.le,hx.2⟩).le)
      ⟨1,⟨zero_le_one,le_rfl⟩,mul_pos (by norm_num) (H 1 ⟨zero_le_one,le_rfl⟩)⟩
  have h₂ : 0 < (∫ x in (0 : ℝ)..1, invDen t x - x ^ 2 * invDen t x) :=
    intervalIntegral.integral_pos zero_lt_one
      ((den_cont ht).sub ((continuousOn_id.pow 2).mul (den_cont ht)))
      (fun x hx ↦ sub_nonneg.mpr (by
        apply mul_le_of_le_one_left (H x ⟨hx.1.le,hx.2⟩).le
        nlinarith [mul_nonneg hx.1.le (sub_nonneg.mpr hx.2)]))
      ⟨0,⟨le_rfl,zero_le_one⟩,by simpa using H 0 ⟨le_rfl,zero_le_one⟩⟩
  have hi₁ : IntervalIntegrable (fun x : ℝ ↦ x ^ 2 * invDen t x) volume 0 1 :=
    den_int ((continuousOn_id.pow 2).mul (den_cont ht))
  rw [intervalIntegral.integral_sub (den_int (den_cont ht)) hi₁] at h₂
  exact ⟨h₀, div_pos h₁ h₀, (div_lt_one h₀).mpr (sub_pos.mp h₂)⟩

private theorem ratio_strictMono : StrictMonoOn ratio (Ico (0 : ℝ) 1) := by
  intro s hs t ht hst
  let m := ratio s
  have hm := mean_pos_lt_one hs
  have hm₀ : 0 < m := hm.2.1
  have hm₁ : m < 1 := hm.2.2
  have Hm : 0 < 1-t*m := by
    have h := mul_le_of_le_one_right ht.1 hm₁.le
    linarith [ht.2]
  let C := (1-s*m)/(1-t*m)
  let V (r x : ℝ) := x^2 * invDen r x - m * invDen r x
  have vc {r : ℝ} (hr : r ∈ Ico (0 : ℝ) 1) : ContinuousOn (V r) (Icc 0 1) :=
    ((continuousOn_id.pow 2).mul (den_cont hr)).sub
      (continuousOn_const.mul (den_cont hr))
  have E (x : ℝ) (hx : x ∈ Icc (0 : ℝ) 1) :
      V t x - C * V s x = (t-s)*(x^2-m)^2 /
        ((1-s*x^2)*(1-t*x^2)*(1-t*m)) := by
    have H (X M B U V K : ℝ) (hu : U ≠ 0) (hv : V ≠ 0) (hk : K ≠ 0) :
        X*(1/V) - M*(1/V) - (B/K)*(X*(1/U)-M*(1/U)) =
          (X-M)*(U*K-B*V)/(U*V*K) := by
      field_simp [hu,hv,hk]
    unfold V C invDen
    rw [H (x^2) m (1-s*m) (1-s*x^2) (1-t*x^2) (1-t*m)
      (den_pos hs hx).ne' (den_pos ht hx).ne' Hm.ne']
    congr 1
    ring
  have hp : 0 < (∫ x in (0 : ℝ)..1, V t x - C * V s x) := by
    apply intervalIntegral.integral_pos zero_lt_one ((vc ht).sub (continuousOn_const.mul (vc hs)))
    · intro x hx
      have hx' : x ∈ Icc (0 : ℝ) 1 := ⟨hx.1.le,hx.2⟩
      change 0 ≤ V t x - C * V s x
      rw [E x hx']
      exact div_nonneg (mul_nonneg (sub_nonneg.mpr hst.le) (sq_nonneg _))
        (mul_pos (mul_pos (den_pos hs hx') (den_pos ht hx')) Hm).le
    · have hx' : (0 : ℝ) ∈ Icc 0 1 := ⟨le_rfl,zero_le_one⟩
      refine ⟨0,hx',?_⟩
      change 0 < V t 0 - C * V s 0
      rw [E 0 hx']
      exact div_pos (mul_pos (sub_pos.mpr hst) (sq_pos_of_ne_zero (by simpa using hm₀.ne')))
        (mul_pos (mul_pos (den_pos hs hx') (den_pos ht hx')) Hm)
  have Vsum (r : ℝ) (hr : r ∈ Ico (0 : ℝ) 1) :
      (∫ x in (0 : ℝ)..1, V r x) =
        (∫ x in (0 : ℝ)..1, x ^ 2 * invDen r x) - m * (∫ x in (0 : ℝ)..1, invDen r x) := by
    have h₁ : IntervalIntegrable (fun x : ℝ ↦ x ^ 2 * invDen r x) volume 0 1 :=
      den_int ((continuousOn_id.pow 2).mul (den_cont hr))
    have h₂ : IntervalIntegrable (fun x : ℝ ↦ m * invDen r x) volume 0 1 :=
      den_int (continuousOn_const.mul (den_cont hr))
    unfold V
    rw [intervalIntegral.integral_sub h₁ h₂, intervalIntegral.integral_const_mul]
  have hsEq : (∫ x in (0 : ℝ)..1, V s x) = 0 := by
    rw [Vsum s hs, sub_eq_zero]
    exact (div_mul_cancel₀ _ hm.1.ne').symm
  have hi : IntervalIntegrable (fun x ↦ C * V s x) volume 0 1 :=
    den_int (continuousOn_const.mul (vc hs))
  rw [intervalIntegral.integral_sub (den_int (vc ht)) hi, intervalIntegral.integral_const_mul,
    hsEq, mul_zero, sub_zero, Vsum t ht] at hp
  exact (lt_div_iff₀ (mean_pos_lt_one ht).1).mpr (sub_pos.mp hp)

private theorem ratio_zero : ratio 0 = 1/3 := by
  unfold ratio invDen
  simp only [zero_mul, sub_zero, div_one, mul_one]
  rw [integral_pow, intervalIntegral.integral_const]
  norm_num [smul_eq_mul]

private theorem ratio_upper {t : ℝ} (ht : t ∈ Ico (0 : ℝ) 1) :
    ratio t ≤ 1 / (3*(1-t)) := by
  have hI : 1 ≤ (∫ x in (0 : ℝ)..1, invDen t x) := by
    have H := intervalIntegral.integral_mono_on zero_le_one
      (den_int continuousOn_const) (den_int (den_cont ht)) (f := fun _ ↦ (1 : ℝ))
      (fun x hx ↦ (le_div_iff₀ (den_pos ht hx)).mpr (by
        linarith [mul_nonneg ht.1 (sq_nonneg x)]))
    simpa [intervalIntegral.integral_const, smul_eq_mul] using H
  have hJ : (∫ x in (0 : ℝ)..1, x ^ 2 * invDen t x) ≤ 1 / (3*(1-t)) := by
    have H := intervalIntegral.integral_mono_on zero_le_one
      (den_int ((continuousOn_id.pow 2).mul (den_cont ht)))
      (den_int ((continuousOn_id.pow 2).div_const (1-t)))
      (g := fun x ↦ x^2/(1-t)) (fun x hx ↦ by
        rw [div_eq_mul_one_div]
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg x)
        unfold invDen
        apply one_div_le_one_div_of_le (sub_pos.mpr ht.2)
        have H : x^2 ≤ 1 := by nlinarith [mul_nonneg hx.1 (sub_nonneg.mpr hx.2)]
        linarith [mul_le_mul_of_nonneg_left H ht.1])
    rw [intervalIntegral.integral_div, integral_pow] at H
    have e : (1 ^ (2 + 1) - 0 ^ (2 + 1) : ℝ) / ((2 : ℕ) + 1 : ℝ) / (1-t) =
        1 / (3*(1-t)) := by norm_num; ring
    change (∫ x in (0 : ℝ)..1, x ^ 2 * invDen t x) ≤ _ at H
    simpa only [e] using H
  apply (div_le_iff₀ (mean_pos_lt_one ht).1).mpr
  have hp : 0 ≤ 1 / (3*(1-t)) := (one_div_pos.mpr (mul_pos (by norm_num) (sub_pos.mpr ht.2))).le
  exact hJ.trans (le_mul_of_one_le_right hp hI)

private theorem artanh_deriv {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    HasDerivAt artanh (1/(1-z^2)) z := by
  have hin : 0 < 1 + z := by linarith [hz.1]
  have hout : 0 < 1 - z := sub_pos.mpr hz.2
  have H := ((((hasDerivAt_id z).const_add 1).log hin.ne').sub
    (((hasDerivAt_id z).const_sub 1).log hout.ne')).const_mul (1/2 : ℝ)
  have hEq : (fun x : ℝ ↦ (1/2) * (log (1+x) - log (1-x))) =ᶠ[𝓝 z] artanh := by
    filter_upwards [Ioo_mem_nhds hz.1 hz.2] with x hx
    have h₁ : 0 < 1+x := by linarith [hx.1]
    have h₂ := sub_pos.mpr hx.2
    rw [artanh_eq_half_log ⟨hx.1.le,hx.2.le⟩, log_div h₁.ne' h₂.ne']
  have hd : HasDerivAt (fun x : ℝ ↦ (1/2) * (log (1+x) - log (1-x))) (1/(1-z^2)) z := by
    convert H using 1
    · rfl
    · simp only [id_eq]
      have hden : 1-z^2 ≠ 0 := (sub_pos.mpr ((sq_lt_one_iff_abs_lt_one z).mpr
        (abs_lt.mpr hz))).ne'
      field_simp [hin.ne',hout.ne',hden]
      ring
  exact hd.congr_of_eventuallyEq hEq.symm

private theorem ratio_relation {u : ℝ} (hu : 0 < u) (hu₁ : u < 1) :
    ratio (u^2) = (1-u/artanh u)/u^2 := by
  have ht : u^2 ∈ Ico (0 : ℝ) 1 := by
    exact ⟨sq_nonneg _, (sq_lt_one_iff_abs_lt_one u).mpr (abs_lt.mpr ⟨by linarith,hu₁⟩)⟩
  let I := ∫ x in (0 : ℝ)..1, invDen (u^2) x
  let J := ∫ x in (0 : ℝ)..1, x^2 * invDen (u^2) x
  have hi : I = artanh u / u := by
    have H := intervalIntegral.integral_eq_sub_of_hasDerivAt
      (f := fun x : ℝ ↦ artanh (u*x)/u) (f' := invDen (u^2))
      (fun x hx ↦ by
        rw [uIcc_of_le zero_le_one] at hx
        have hn : -1 < u*x := by linarith [mul_nonneg hu.le hx.1]
        have hp : u*x < 1 := (mul_le_of_le_one_right hu.le hx.2).trans_lt hu₁
        have H := ((artanh_deriv ⟨hn,hp⟩).comp x ((hasDerivAt_id x).const_mul u)).div_const u
        convert H using 1
        · rfl
        · unfold invDen
          simp only [mul_one]
          rw [mul_div_assoc, div_self hu.ne', mul_one, mul_pow])
      (den_int (den_cont ht))
    simpa only [I,mul_one,mul_zero,artanh_zero,zero_div,sub_zero] using H
  have hrel : I = 1 + u^2*J := by
    change (∫ x in (0 : ℝ)..1, invDen (u^2) x) = _
    unfold J
    rw [← intervalIntegral.integral_const_mul]
    have h₁ : IntervalIntegrable (fun _ : ℝ ↦ (1 : ℝ)) volume 0 1 :=
      den_int continuousOn_const
    have h₂ : IntervalIntegrable (fun x : ℝ ↦ u^2*(x^2 * invDen (u^2) x))
        volume 0 1 :=
      den_int (continuousOn_const.mul ((continuousOn_id.pow 2).mul (den_cont ht)))
    have H := intervalIntegral.integral_add h₁ h₂
    have E : (∫ x in (0 : ℝ)..1, invDen (u^2) x) =
        ∫ x in (0 : ℝ)..1, 1 + u^2*(x^2 * invDen (u^2) x) := by
      apply intervalIntegral.integral_congr
      intro x hx
      rw [uIcc_of_le zero_le_one] at hx
      unfold invDen
      field_simp [(den_pos ht hx).ne']
      ring
    calc
      _ = _ := E
      _ = _ := by simpa [intervalIntegral.integral_const, smul_eq_mul] using H
  change J/I = _
  have huA := artanh_pos (show u ∈ Ioo (0 : ℝ) 1 from ⟨hu,hu₁⟩)
  have E : u^2 * J = artanh u/u-1 := by linarith only [hi,hrel]
  rw [hi]
  field_simp [hu.ne',huA.ne']
  have F : u ^ 3 * J = artanh u - u := by
    field_simp [hu.ne'] at E
    linear_combination E
  linear_combination F

private def smallObj (w μ t : ℝ) :=
  -log t/2 - (w+μ^2)/(2*t) + log 2 + w*(log (2*cosh (μ/t)) - log 2)

private theorem small_mu_hasDeriv (w μ : ℝ) {t : ℝ} (ht : 0 < t) :
    HasDerivAt (fun x ↦ smallObj w x t) ((w*tanh (μ/t)-μ)/t) μ := by
  have h := hasDerivAt_id μ
  have hcosh := (((hasDerivAt_cosh (μ/t)).comp μ (h.div_const t)).const_mul 2)
  have hl := (hcosh.log (mul_ne_zero (by norm_num) (cosh_pos _).ne')).sub_const (log 2)
  have hbase := (((h.pow 2).const_add w).div_const (2*t)).const_sub (-log t/2)
  convert (hbase.add_const (log 2)).add (hl.const_mul w) using 1
  · rfl
  · simp only [tanh_eq_sinh_div_cosh,id_eq,Function.comp_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    field_simp [ht.ne',(cosh_pos (μ/t)).ne']; ring

private theorem small_t_hasDeriv (w μ : ℝ) {t : ℝ} (ht : 0 < t) :
    HasDerivAt (smallObj w μ)
      (-1/(2*t)+(w+μ^2)/(2*t^2)-w*μ*tanh (μ/t)/t^2) t := by
  have h := hasDerivAt_id t
  have ha := (hasDerivAt_const t μ).div h ht.ne'
  have hcosh := (((hasDerivAt_cosh (μ/t)).comp t ha).const_mul 2)
  have hl := (hcosh.log (mul_ne_zero (by norm_num) (cosh_pos _).ne')).sub_const (log 2)
  have h1 := ((h.log ht.ne').div_const 2).neg
  have h2 := (hasDerivAt_const t (w+μ^2)).div (h.const_mul 2) (show 2*t ≠ 0 from (mul_pos two_pos ht).ne')
  convert ((h1.sub h2).add_const (log 2)).add (hl.const_mul w) using 1
  · funext q
    simp only [smallObj,Pi.add_apply,Pi.sub_apply,Pi.div_apply,Pi.neg_apply,id_eq,Function.comp_apply]
    ring
  · simp only [tanh_eq_sinh_div_cosh,id_eq,Function.comp_apply,zero_mul,mul_one]
    field_simp [ht.ne',(cosh_pos (μ/t)).ne']; ring

private theorem positive_candidate {w μ t : ℝ} (hw : 0 < w) (hμ : 0 < μ) (ht : 0 < t)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ smallObj w p.1 p.2) (Ici 0 ×ˢ Ioi 0) (μ,t)) :
    let u := μ/w
    u ∈ Ioo (0 : ℝ) 1 ∧ t = w-μ^2 ∧ ratio (u^2) = w := by
  intro u
  have hmaxμ : IsMaxOn (fun b ↦ smallObj w b t) (Ici 0) μ :=
    fun b hb ↦ hmax (show (b,t) ∈ Ici (0 : ℝ) ×ˢ Ioi (0 : ℝ) from ⟨hb,ht⟩)
  have hmaxT : IsMaxOn (smallObj w μ) (Ioi 0) t :=
    fun v hv ↦ hmax (show (μ,v) ∈ Ici (0 : ℝ) ×ˢ Ioi (0 : ℝ) from ⟨hμ.le,hv⟩)
  have h1 := (hmaxμ.isLocalMax (mem_of_superset (Ioi_mem_nhds hμ) Ioi_subset_Ici_self)).deriv_eq_zero
  have h2 := (hmaxT.isLocalMax (Ioi_mem_nhds ht)).deriv_eq_zero
  rw [(small_mu_hasDeriv w μ ht).deriv, div_eq_zero_iff] at h1
  have eqμ : w*tanh (μ/t) = μ := sub_eq_zero.mp (h1.resolve_right ht.ne')
  have E : u = tanh (μ/t) := (div_eq_iff hw.ne').mpr (by linarith only [eqμ, mul_comm w (tanh (μ/t))])
  have hu : 0 < u := div_pos hμ hw
  have hu₁ : u < 1 := by rw [E]; exact tanh_lt_one _
  rw [(small_t_hasDeriv w μ ht).deriv] at h2
  have H : w*μ*tanh (μ/t) = μ^2 := by
    linear_combination μ * eqμ
  rw [H] at h2
  have var : t = w-μ^2 := by
    field_simp [ht.ne'] at h2
    linarith only [h2]
  refine ⟨⟨hu,hu₁⟩, var, ?_⟩
  rw [ratio_relation hu hu₁,E,artanh_tanh,← E]
  have hU : u*w = μ := div_mul_cancel₀ _ hw.ne'
  have e : u/(μ/t) = t/w := by
    dsimp [u]
    field_simp [hw.ne',ht.ne',hμ.ne']
  rw [e]
  apply (div_eq_iff (sq_pos_of_pos hu).ne').mpr
  have H2 : μ = w*u := by linarith only [hU, mul_comm w u]
  rw [var,H2]
  field_simp [hw.ne']
  ring

private def smallPath (w u : ℝ) := smallObj w (w*u) (w-w^2*u^2)

private theorem small_path_deriv {w u : ℝ} (ht : 0 < w-w^2*u^2) :
    HasDerivAt (smallPath w)
      ((tanh (w*u/(w-w^2*u^2))-u) * (w^2*(w+w^2*u^2)/(w-w^2*u^2)^2)) u := by
  let T (v : ℝ) := w-w^2*v^2
  have hT : HasDerivAt T (-2*w^2*u) u := by
    convert (((hasDerivAt_id u).pow 2).const_mul (w^2)).const_sub w using 1
    · rfl
    · simp only [id_eq,Nat.reduceSub,pow_one,Nat.cast_ofNat]
      ring
  have ht' : 0 < T u := ht
  have hA := ((hasDerivAt_id u).const_mul w).div hT ht'.ne'
  have hC := ((hasDerivAt_cosh (w*u/T u)).comp u hA).const_mul 2
  have hL := ((hC.log (mul_ne_zero (by norm_num) (cosh_pos _).ne')).sub_const (log 2)).const_mul w
  have h1 := ((hT.log ht'.ne').div_const 2).neg
  have h2 := (hasDerivAt_const u w).div hT ht'.ne'
  have hF := (((h1.sub h2).add_const (1/2)).add_const (log 2)).add hL
  have hd : HasDerivAt (fun v ↦
      -log (T v)/2-w/(T v)+1/2+log 2+w*(log (2*cosh (w*v/(T v)))-log 2))
      ((tanh (w*u/T u)-u) * (w^2*(w+w^2*u^2)/(T u)^2)) u := by
    convert hF using 1
    · funext q
      simp only [Pi.add_apply,Pi.sub_apply,Pi.div_apply,Pi.neg_apply,id_eq,Function.comp_apply]
      ring
    · simp only [tanh_eq_sinh_div_cosh,id_eq,Function.comp_apply,Pi.div_apply,zero_mul,mul_one]
      field_simp [ht'.ne',(cosh_pos (w*u/T u)).ne']
      dsimp [T]
      ring
  have C : Continuous T := by unfold T; fun_prop
  apply hd.congr_of_eventuallyEq
  filter_upwards [continuousAt_const.eventually_lt C.continuousAt ht'] with v hv
  have heq : w+(w*v)^2 = 2*w - T v := by dsimp [T]; ring
  change -log (T v)/2-(w+(w*v)^2)/(2*T v)+log 2+w*(log (2*cosh (w*v/T v))-log 2) = _
  rw [heq]
  field_simp [hv.ne']
  ring

private theorem high_fraction_improves {w : ℝ} (hw : 1/3 < w) (hw₁ : w < 1) :
    ∃ μ > 0, ∃ t > 0, smallObj w 0 w < smallObj w μ t := by
  have hw₀ : 0 < w := by linarith
  let a := 1 - (3*w)⁻¹
  have ha : 0 < a := by
    apply sub_pos.mpr
    exact inv_lt_one_of_one_lt₀ (by linarith)
  have ha1 : a < 1 := sub_lt_self _ (inv_pos.mpr (by positivity))
  let d := a/2
  have hd : 0 < d := by dsimp [d]; positivity
  have hd' : d < 1 := by dsimp [d]; linarith
  have hdsq : d^2 < a := by dsimp [d]; nlinarith [mul_pos ha (sub_pos.mpr ha1)]
  have ht (u : ℝ) (hu : u ∈ Icc (0 : ℝ) d) : 0 < w-w^2*u^2 := by
    have hu' : u^2 < 1 := (sq_lt_one_iff_abs_lt_one u).mpr
      (abs_lt.mpr ⟨by have := hu.1; linarith, hu.2.trans_lt hd'⟩)
    have h := mul_le_of_le_one_right hw₀.le hu'.le
    have H := mul_pos hw₀ (show 0 < 1-w*u^2 by linarith)
    nlinarith only [H]
  have hmono : StrictMonoOn (smallPath w) (Icc 0 d) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
    · exact fun u hu ↦ (small_path_deriv (ht u hu)).continuousAt.continuousWithinAt
    · intro u hu
      rw [interior_Icc] at hu
      have hI : u ∈ Icc 0 d := ⟨hu.1.le,hu.2.le⟩
      have ht₀ := ht u hI
      have hu1 : u < 1 := hu.2.trans hd'
      have hu2 : u^2 < a := by
        have H := mul_nonneg (sub_nonneg.mpr hI.2)
          (add_nonneg hI.1 hd.le)
        nlinarith only [hdsq,H]
      have hJ : ratio (u^2) < w := by
        have H := ratio_upper ⟨sq_nonneg _, hu2.trans ha1⟩
        apply H.trans_lt
        apply (div_lt_iff₀ (by linarith [hu2.trans ha1] : 0 < 3*(1-u^2))).mpr
        have H : (3*w)⁻¹ < 1-u^2 := by dsimp [a] at hu2; linarith
        have G := mul_lt_mul_of_pos_left H (show 0 < 3*w by positivity)
        rw [mul_inv_cancel₀ (by positivity : 3*w ≠ 0)] at G
        linarith only [G, show 3*w*(1-u^2) = w*(3*(1-u^2)) by ring]
      rw [ratio_relation hu.1 hu1] at hJ
      have hm := (div_lt_iff₀ (sq_pos_of_pos hu.1)).mp hJ
      have hA := artanh_pos (show u ∈ Ioo (0 : ℝ) 1 from ⟨hu.1,hu1⟩)
      have huA : 1-w*u^2 < u/artanh u := by linarith only [hm]
      have eq : w*u/(w-w^2*u^2) = u/(1-w*u^2) := by
        have hden : 0 < 1-w*u^2 := by
          have h := mul_le_of_le_one_right hw₀.le (show u^2 ≤ 1 by linarith [hu2.trans ha1])
          linarith
        field_simp [hw₀.ne',ht₀.ne',hden.ne']
      have hlt : artanh u < w*u/(w-w^2*u^2) := by
        rw [eq]
        apply (lt_div_iff₀ _).mpr
        · exact (lt_div_iff₀ hA).mp huA |> fun h ↦ by rwa [mul_comm] 
        · exact sub_pos.mpr (lt_of_le_of_lt
            (mul_le_of_le_one_right hw₀.le (by linarith [hu2.trans ha1])) hw₁)
      have hscore : u < tanh (w*u/(w-w^2*u^2)) := by
        apply (artanh_lt_artanh_iff ⟨by linarith [hu.1],hu1⟩
          ⟨neg_one_lt_tanh _,tanh_lt_one _⟩).mp
        rwa [artanh_tanh]
      rw [(small_path_deriv ht₀).deriv]
      exact mul_pos (sub_pos.mpr hscore) (by positivity)
  have H := hmono (show (0 : ℝ) ∈ Icc 0 d from ⟨le_rfl,hd.le⟩)
    (show d ∈ Icc 0 d from ⟨hd.le,le_rfl⟩) hd
  have H' : smallObj w 0 w < smallObj w (w*d) (w-w^2*d^2) := by
    simpa only [smallPath,mul_zero,zero_pow (by decide : (2 : ℕ) ≠ 0),sub_zero] using H
  exact ⟨w*d,mul_pos hw₀ hd, w-w^2*d^2, ht d ⟨hd.le,le_rfl⟩, H'⟩

private theorem unit_sample_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, x i = 0 ∨ x i = 1) (hy : ∃ i, x i = 0) (hz : ∃ i, x i = 1) :
    let w := FoldedNormal.avg x
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
    (∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (IsMaxOn L S (0,w) ↔ w ≤ 1/3) ∧
    (1/3 < w → ∃ u ∈ Ioo (0 : ℝ) 1, (1-u/artanh u)/u^2 = w ∧
      {p ∈ S | IsMaxOn L S p} = {(w*u, w-(w*u)^2)}) := by
  intro w S L
  have N : 0 < (n : ℝ) := by exact_mod_cast hn
  have xnonneg (i : Fin n) : 0 ≤ x i := by rcases hx i with h | h <;> simp [h]
  obtain ⟨i,hi⟩ := hy
  obtain ⟨j,hj⟩ := hz
  have hw : 0 < w := div_pos (Finset.sum_pos' (fun i _ ↦ xnonneg i)
    ⟨j,Finset.mem_univ _, by rw [hj]; exact zero_lt_one⟩) N
  have hw1 : w < 1 := by
    apply (div_lt_one N).mpr
    calc
      ∑ i, x i < ∑ i : Fin n, (1 : ℝ) :=
        Finset.sum_lt_sum (fun k _ ↦ by rcases hx k with h | h <;> simp [h])
          ⟨i,Finset.mem_univ _,by rw [hi]; exact zero_lt_one⟩
      _ = n := by simp
  have Hmoment : FoldedNormal.m₂ x = w := by
    unfold FoldedNormal.m₂ w
    apply congrArg FoldedNormal.avg
    funext k
    rcases hx k with h | h <;> simp [h]
  have EL (p : ℝ × ℝ) : L p = smallObj w p.1 p.2 := by
    apply (mul_left_cancel₀ N.ne')
    rw [← sum_kernel hn x p]
    have E (k : Fin n) : kernel p.1 p.2 (x k) =
        -log p.2 / 2 - p.1^2/(2*p.2) + log 2 +
          x k * (-(1/(2*p.2)) + log (2*cosh (p.1/p.2)) - log 2) := by
      rcases hx k with h | h
      · simp only [kernel,h,zero_pow (by decide : (2 : ℕ) ≠ 0),zero_add,mul_zero,
          cosh_zero,mul_one,zero_mul,add_zero]
      · simp only [kernel,h,one_pow,mul_one]
        rw [add_div]
        ring
    simp_rw [E, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
    unfold smallObj w FoldedNormal.avg
    field_simp [N.ne']
    ring
  have ex : ∃ p ∈ S, IsMaxOn L S p := by
    obtain ⟨m,t,hm,ht,hmax⟩ := (LocScaleFoldedNormal.joint_criterion hn x xnonneg).mpr
      ⟨i,j,by rw [hi,hj]; exact zero_ne_one⟩
    exact ⟨(m,t),⟨hm,ht⟩,fun q hq ↦ hmax q.1 q.2 hq.1 hq.2⟩
  have seam (t : ℝ) (ht : 0 < t) (hm : IsMaxOn L S (0,t)) : t = w := by
    by_contra hne
    have h := FoldedNormal.halfNormal hn (x := x) (Hmoment.symm ▸ hw) t ht (by rwa [Hmoment])
    rw [Hmoment] at h
    exact h.not_ge (hm (show (0,w) ∈ S from ⟨le_rfl,hw⟩))
  have pos (m t : ℝ) (hm : 0 < m) (ht : 0 < t) (h : IsMaxOn L S (m,t)) :
      m/w ∈ Ioo (0 : ℝ) 1 ∧ t = w-m^2 ∧ ratio ((m/w)^2) = w :=
    positive_candidate hw hm ht (by simpa only [show L = _ from funext EL] using h)
  by_cases h : w ≤ 1/3
  · have only_normal (p : ℝ × ℝ) (hp : p ∈ S) (hm : IsMaxOn L S p) : p = (0,w) := by
      obtain ⟨m,t⟩ := p
      rcases (show 0 ≤ m from hp.1).eq_or_lt with E | E
      · subst m
        exact Prod.ext rfl (seam t hp.2 hm)
      · obtain ⟨hu,_,HR⟩ := pos m t E hp.2 hm
        have hne := ratio_strictMono ⟨le_rfl,zero_lt_one⟩
          (show (m/w)^2 ∈ Ico (0 : ℝ) 1 from
            ⟨sq_nonneg _,(sq_lt_one_iff_abs_lt_one (m/w)).mpr (abs_lt.mpr ⟨by linarith [hu.1],hu.2⟩)⟩)
          (sq_pos_of_pos hu.1)
        rw [ratio_zero,HR] at hne
        exact (h.not_gt hne).elim
    obtain ⟨p,hp,hm⟩ := ex
    have E := only_normal p hp hm
    have hmax : IsMaxOn L S (0,w) := E ▸ hm
    exact ⟨⟨(0,w),⟨⟨le_rfl,hw⟩,hmax⟩,fun q hq ↦ only_normal q hq.1 hq.2⟩,
      ⟨fun _ ↦ h,fun _ ↦ hmax⟩,fun hh ↦ (h.not_gt hh).elim⟩
  · have hh := lt_of_not_ge h
    obtain ⟨a,ha,t,ht,himp⟩ := high_fraction_improves hh hw1
    have no_normal : ¬ IsMaxOn L S (0,w) := by
      intro H
      have G : L (a,t) ≤ L (0,w) := H (show (a,t) ∈ S from ⟨ha.le,ht⟩)
      rw [EL,EL] at G
      exact himp.not_ge G
    have positive (p : ℝ × ℝ) (hp : p ∈ S) (hm : IsMaxOn L S p) : 0 < p.1 := by
      obtain ⟨m,t⟩ := p
      rcases (show 0 ≤ m from hp.1).eq_or_lt with E | E
      · subst m
        have H := seam t hp.2 hm
        exact (no_normal (H ▸ hm)).elim
      · exact E
    have U (p q : ℝ × ℝ) (hp : p ∈ S) (hq : q ∈ S)
        (hm : IsMaxOn L S p) (hm' : IsMaxOn L S q) : p = q := by
      obtain ⟨hu,ht,hr⟩ := pos p.1 p.2 (positive p hp hm) hp.2 hm
      obtain ⟨hu',ht',hr'⟩ := pos q.1 q.2 (positive q hq hm') hq.2 hm'
      have inDom (r : ℝ) (hr : r ∈ Ioo (0 : ℝ) 1) : r^2 ∈ Ico (0 : ℝ) 1 :=
        ⟨sq_nonneg _,(sq_lt_one_iff_abs_lt_one r).mpr (abs_lt.mpr ⟨by linarith [hr.1],hr.2⟩)⟩
      have HE := ratio_strictMono.injOn (inDom _ hu) (inDom _ hu') (hr.trans hr'.symm)
      have he : p.1/w = q.1/w := by
        rcases sq_eq_sq_iff_eq_or_eq_neg.mp HE with he | he
        · exact he
        · linarith [hu.1,hu'.1]
      have hpq := (div_left_inj₀ hw.ne').mp he
      exact Prod.ext hpq (by rw [ht,ht',hpq])
    obtain ⟨p,hp,hm⟩ := ex
    refine ⟨⟨p,⟨hp,hm⟩,fun q hq ↦ U q p hq.1 hp hq.2 hm⟩,
      ⟨fun H ↦ (no_normal H).elim,fun H ↦ (h H).elim⟩,fun _ ↦ ?_⟩
    obtain ⟨hu,ht,hr⟩ := pos p.1 p.2 (positive p hp hm) hp.2 hm
    refine ⟨p.1/w,hu,by rwa [← ratio_relation hu.1 hu.2],?_⟩
    have eq : (w*(p.1/w),w-(w*(p.1/w))^2) = p := by
      rw [mul_div_cancel₀ p.1 hw.ne']
      exact Prod.ext rfl ht.symm
    rw [eq]
    ext q
    exact ⟨fun hq ↦ U q p hq.1 hp hq.2 hm,fun hq ↦ (mem_singleton_iff.mp hq).symm ▸ ⟨hp,hm⟩⟩

/-- With a fixed zero mass and one positive level, the folded-normal
fit is pointwise unique. The normal seam wins exactly through fraction
one third, and the remaining coefficient pair comes from the scalar root. -/
private theorem zeros_and_one_positive {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {v : ℝ} (hv : 0 < v) (hx : ∀ i, x i = 0 ∨ x i = v)
    (hzero : ∃ i, x i = 0) (hpos : ∃ i, x i = v) :
    let w := FoldedNormal.avg (fun i ↦ x i / v)
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
    (∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (IsMaxOn L S (0,v^2*w) ↔ w ≤ 1/3) ∧
    (1/3 < w → ∃ u ∈ Ioo (0 : ℝ) 1, (1-u/artanh u)/u^2 = w ∧
      {p ∈ S | IsMaxOn L S p} = {(v*(w*u), v^2*(w-(w*u)^2))}) := by
  intro w S L
  let y : Fin n → ℝ := fun i ↦ x i/v
  have hy (i : Fin n) : y i = 0 ∨ y i = 1 := by
    rcases hx i with h | h
    · exact Or.inl (by simp [y,h])
    · exact Or.inr (by simp [y,h,hv.ne'])
  have H := unit_sample_criterion hn y hy
    (hzero.imp fun i hi ↦ by simp [y,hi])
    (hpos.imp fun i hi ↦ by simp [y,hi,hv.ne'])
  have EQ : (fun i ↦ v * y i) = x := by
    funext i
    dsimp [y]
    field_simp [hv.ne']
  let f := fun p : ℝ × ℝ ↦ FoldedNormal.logLik y p.1 p.2
  let T (p : ℝ × ℝ) := (v*p.1,v^2*p.2)
  have b : BijOn T S S := by
    refine ⟨fun p hp ↦ ⟨mul_nonneg hv.le hp.1,mul_pos (sq_pos_of_pos hv) hp.2⟩, ?_, ?_⟩
    · intro p hp q hq h
      have e₁ : v*p.1 = v*q.1 := congrArg Prod.fst h
      have e₂ : v^2*p.2 = v^2*q.2 := congrArg Prod.snd h
      exact Prod.ext (mul_left_cancel₀ hv.ne' e₁) (mul_left_cancel₀ (sq_pos_of_pos hv).ne' e₂)
    · intro p hp
      refine ⟨(p.1/v,p.2/v^2),⟨div_nonneg hp.1 hv.le,div_pos hp.2 (sq_pos_of_pos hv)⟩, ?_⟩
      exact Prod.ext (by dsimp [T]; field_simp [hv.ne']) (by dsimp [T]; field_simp [hv.ne'])
  have value (p : ℝ × ℝ) (hp : p ∈ S) : f p = L (T p) + log v := by
    have h := logLik_scale hn y hv hp.2 p.1
    rw [EQ] at h
    change L (T p) = f p - log v at h
    linarith only [h]
  have hex := (Transfer.existsUnique_max_iff (g := L) b value).mp H.1
  refine ⟨hex, ?_, ?_⟩
  · have h := max_scale_iff hn y (μ := 0) hv
      (show 0 < w from by
        unfold w FoldedNormal.avg
        obtain ⟨i,hi⟩ := hpos
        apply div_pos _ (by exact_mod_cast hn)
        exact Finset.sum_pos' (fun j _ ↦ by
          change 0 ≤ y j
          rcases hy j with H | H <;> simp [H])
          ⟨i,Finset.mem_univ _,by simp [hi,hv.ne']⟩)
    rw [EQ,mul_zero] at h
    exact h.trans H.2.1
  · intro h
    obtain ⟨u,hu,hroot,E⟩ := H.2.2 h
    refine ⟨u,hu,hroot,?_⟩
    have b' := Transfer.bijOn_maximizers (g := L) b value
    rw [E] at b'
    ext p
    constructor
    · intro hp
      obtain ⟨q,hq,hp⟩ := b'.surjOn hp
      rw [mem_singleton_iff.mp hq] at hp
      exact mem_singleton_iff.mpr hp.symm
    · intro hp
      rw [mem_singleton_iff.mp hp]
      exact b'.mapsTo (mem_singleton _)

/-- The physical folded-normal likelihood has the pointwise attainment
test on nonnegative data, a.e. uniqueness on higher count strata with
fixed zero count, the complete one-positive-level rule, and the exact tie. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (k : ℕ) :
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun {N : ℕ} (x : Fin N → ℝ) (p : ℝ × ℝ) ↦ FoldedNormal.logLik x p.1 p.2
    (∀ {N : ℕ}, 0 < N → ∀ x : Fin N → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, x i ≠ x j) ∧
      ((∀ i j, x i = x j) → ¬ BddAbove ((L x) '' S))) ∧
    (let W := Fin.append (fun _ : Fin 1 ↦ k) w
     let z := fun x ↦ AE5Lomax.expanded W (Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x)
     ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i < x j) →
       ∃! p, p ∈ S ∧ IsMaxOn (L (z x)) S p) ∧
    (∀ {N : ℕ}, 0 < N → ∀ (x : Fin N → ℝ) (v : ℝ), 0 < v →
      (∀ i, x i = 0 ∨ x i = v) → (∃ i, x i = 0) → (∃ i, x i = v) →
      let f := FoldedNormal.avg (fun i ↦ x i / v)
      (∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
      (IsMaxOn (L x) S (0,v^2*f) ↔ f ≤ 1/3) ∧
      (1/3 < f → ∃ u ∈ Ioo (0 : ℝ) 1, (1-u/artanh u)/u^2 = f ∧
        {p ∈ S | IsMaxOn (L x) S p} = {(v*(f*u), v^2*(f-(f*u)^2))})) ∧
    (∃! c, c ∈ Ioi (5 : ℝ) ∧
      let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
      (0,FoldedNormal.m₂ x) ∈ S ∧ IsMaxOn (L x) S (0,FoldedNormal.m₂ x) ∧
        ∃ μ > 0, ∃ t > 0, IsMaxOn (L x) S (μ,t)) := by
  intro S L
  refine ⟨?_, (all_free_two_positive w hw hn k).2,
    fun hN x _ hv hx hzero hpos ↦ zeros_and_one_positive hN x hv hx hzero hpos,
    half_normal_crossing⟩
  intro N hN x hx
  refine ⟨?_,?_⟩
  · rw [← LocScaleFoldedNormal.joint_criterion hN x hx]
    constructor
    · rintro ⟨⟨a,t⟩,hp,hm⟩
      exact ⟨a,t,hp.1,hp.2,fun b s hb hs ↦ hm (show (b,s) ∈ S from ⟨hb,hs⟩)⟩
    · rintro ⟨a,t,ha,ht,hm⟩
      exact ⟨(a,t),⟨ha,ht⟩,fun q hq ↦ hm q.1 q.2 hq.1 hq.2⟩
  · intro hconst
    let i : Fin N := ⟨0,hN⟩
    have hD : FoldedNormal.D x (x i) = 0 := by
      simp [FoldedNormal.D, FoldedNormal.avg, fun j ↦ hconst j i]
    rintro ⟨B,hB⟩
    obtain ⟨t,ht,hgt⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
      ((FoldedNormal.heldLocation_unbounded hD).eventually_gt_atTop B)).exists
    have H : (x i,t) ∈ S := ⟨hx i,ht⟩
    exact hgt.not_ge (hB (mem_image_of_mem _ H))

end

end UnivariateML.AE9FoldedNormal

end
