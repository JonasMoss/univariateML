module

public import UnivariateML.Family.AE1Huber
public import UnivariateML.Family.AE4Huber
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Family.RBHuber
public import UnivariateML.Family.J3Huber

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Topology.Order.Lattice
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.ByContra
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false
set_option maxHeartbeats 1200000

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology Interval

namespace UnivariateML.AE13Huber

open LocScaleHuber
open Huber (rho clip)

private theorem expanded_likelihood {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (m s c : ℝ) :
    logLikelihood (AE5Lomax.expanded w x) c m s = AE1Huber.logLik w m s c x := by
  rw [logLikelihood, AE6Counts.sum_expanded w x (fun y ↦ -log (s*normalizer c)-rho c ((y-m)/s)),
    AE1Huber.logLik]

private theorem rho_derivative {c : ℝ} (hc : 0 ≤ c) (z : ℝ) :
    HasDerivAt (rho c) (clip c z) z := by
  have hl (v : ℝ) : clip c v ∈ Icc (-c) c :=
    ⟨le_max_left _ _, max_le (by linarith) (min_le_left _ _)⟩
  have support {a : ℝ} (ha : a ∈ Icc (-c) c) (t : ℝ) :
      a * t - a ^ 2 / 2 + (a - clip c t)^2 / 2 ≤ rho c t := by
    have ha₁ := ha.1
    have ha₂ := ha.2
    unfold rho clip
    rcases le_or_gt t (-c) with h | h
    · rw [min_eq_right (show t ≤ c by linarith), max_eq_left h]
      nlinarith [mul_nonneg (show 0 ≤ a + c by linarith) (show 0 ≤ -c - t by linarith)]
    · rcases le_or_gt c t with h' | h'
      · rw [min_eq_left h', max_eq_right (by linarith : -c ≤ c)]
        nlinarith [mul_nonneg (sub_nonneg.mpr ha₂) (sub_nonneg.mpr h')]
      · rw [min_eq_right h'.le, max_eq_right h.le]
        ring_nf
        exact le_rfl
  rw [hasDerivAt_iff_isLittleO]
  apply Asymptotics.IsBigO.trans_isLittleO _ (Asymptotics.isLittleO_pow_sub_sub z
    (show 1 < 2 by decide))
  refine Asymptotics.IsBigO.of_norm_le (fun t ↦ ?_)
  simp only [smul_eq_mul, Real.norm_eq_abs]
  have h₁ := support (hl z) t
  have h₂ := support (hl t) z
  have hnonneg : 0 ≤ rho c t - rho c z - (t - z) * clip c z := by
    unfold rho at *
    nlinarith [sq_nonneg (clip c z - clip c t)]
  rw [abs_of_nonneg hnonneg, sq_abs]
  unfold rho at *
  nlinarith [sq_nonneg (t - z - (clip c t - clip c z)), sq_nonneg (t - z)]

private theorem normalizer_positive {c : ℝ} (hc : 0 < c) : 0 < normalizer c := by
  unfold normalizer
  have hi : 0 ≤ ∫ t in (0 : ℝ)..c, exp (-(t^2/2)) :=
    intervalIntegral.integral_nonneg_of_forall hc.le (fun t ↦ (exp_pos _).le)
  positivity

private theorem normalizer_continuous : ContinuousOn normalizer (Ioi 0) := by
  let f (t : ℝ) := exp (-(t^2/2))
  have hf : Continuous f := by unfold f; fun_prop
  have hi : Continuous (fun c : ℝ ↦ ∫ t in (0 : ℝ)..c, f t) :=
    intervalIntegral.continuous_primitive (fun a b ↦ hf.intervalIntegrable a b) 0
  exact (hi.continuousOn.const_mul 2).add ((hf.continuousOn.const_mul 2).div
    continuousOn_id (fun _ hc ↦ (mem_Ioi.mp hc).ne'))

private theorem strict_tail {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ)
    {s c : ℝ} (hs : 0 < s) (hc : 0 < c)
    (hm : IsMaxOn (fun t ↦ logLikelihood x t m s) (Ioi 0) c) :
    ∃ i, c < |(x i - m)/s| := by
  by_contra! h
  have hz := (hm.isLocalMax (Ioi_mem_nhds hc)).hasDerivAt_eq_zero
    (held_location_scale_hasDerivAt x m hs hc)
  have he (i : Fin n) : max (|(x i-m)/s|-c) 0 = 0 := max_eq_right (sub_nonpos.mpr (h i))
  simp only [he, Finset.sum_const_zero, sub_zero] at hz
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hZ := normalizer_positive hc
  have hp : 0 < (n : ℝ)*(tailShare c/c) := by unfold tailShare; positivity
  exact hp.ne' hz

private theorem normal_formula {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ}
    (hs : 0 < s) :
    Normal.logLik x m s = ∑ j, (-log (s*sqrt (2*π))-((x j-m)/s)^2/2) := by
  have hπ : 0 < 2*π := by positivity
  rw [Normal.logLik_formula x m hs]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, log_mul hs.ne' (sqrt_pos.mpr hπ).ne', log_sqrt hπ.le, div_pow,
    Normal.residual]
  rw [← Finset.sum_div, ← Finset.sum_div]
  ring

private theorem held_mu_sigma_face {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ c > 0,
      IsMaxOn (fun t ↦ logLikelihood (AE5Lomax.expanded w x) t m s) (Ioi 0) c →
      Normal.logLik (AE5Lomax.expanded w x) m s < logLikelihood (AE5Lomax.expanded w x) c m s := by
  let U := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
  let V : Set (ℝ × ℝ) := univ
  let f (z : ℝ × ℝ) := -rho z.1 ((z.2-m)/s)
  let d (z : ℝ × ℝ) := -clip z.1 ((z.2-m)/s)/s
  let g (z : ℝ × ℝ) := -((z.2-m)/s)^2/2
  let e (z : ℝ × ℝ) := -((z.2-m)/s)/s
  let C (c : ℝ) := -log (s*normalizer c)
  let K (_ : ℝ) := -log (s*sqrt (2*π))
  have hf : Continuous f := by unfold f rho clip; fun_prop
  have hd : Continuous d := by unfold d clip; fun_prop
  have hg : Continuous g := by unfold g; fun_prop
  have he : Continuous e := by unfold e; fun_prop
  have hK : Continuous K := continuous_const
  have hmC : MapsTo (Prod.fst : ℝ × ℝ → ℝ) U (Ioi 0) := fun _ hz ↦ hz.1
  have hZ := normalizer_continuous.comp continuous_fst.continuousOn hmC
  have hC : ContinuousOn (fun z : ℝ × ℝ ↦ C z.1) U :=
    ((hZ.const_mul s).log (fun z hz ↦ (mul_pos hs (normalizer_positive (hmC hz))).ne')).neg
  have hfd (c t : ℝ) (h : (c,t) ∈ U) : HasDerivAt (fun u ↦ f (c,u)) (d (c,t)) t := by
    have h' := ((rho_derivative (show 0 < c from h.1).le ((t-m)/s)).comp t
      (((hasDerivAt_id t).sub_const m).div_const s)).neg
    convert h' using 1
    · rfl
    · dsimp [d]; ring
  have hge (a t : ℝ) (_ : (a,t) ∈ V) : HasDerivAt (fun u ↦ g (a,u)) (e (a,t)) t := by
    convert ((((hasDerivAt_id t).sub_const m).div_const s).pow 2).neg.div_const 2 using 1
    dsimp [e, id_eq]
    norm_num <;> ring
  have hL (x : Fin n → ℝ) (c : ℝ) :
      AE3WeightedChart.likelihood f C w c x = logLikelihood (AE5Lomax.expanded w x) c m s := by
    rw [expanded_likelihood, AE3WeightedChart.likelihood, AE1Huber.logLik]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [f,C]
    ring
  have hB (x : Fin n → ℝ) (a : ℝ) :
      AE3WeightedChart.likelihood g K w a x = Normal.logLik (AE5Lomax.expanded w x) m s := by
    rw [normal_formula _ m hs, AE6Counts.sum_expanded w x (fun y ↦
      -log (s*sqrt (2*π))-((y-m)/s)^2/2), AE3WeightedChart.likelihood]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [g,K]
    ring
  filter_upwards [AE7Envelope.ae_cross_scores (U := U) (V := V)
    (isOpen_Ioi.prod isOpen_univ) isOpen_univ hf.continuousOn hg.continuousOn
    hd.continuousOn he.continuousOn hC (hK.comp continuous_fst).continuousOn hfd hge w hw]
    with x hx c hc hm
  let Y := AE5Lomax.expanded w x
  have hle := le_of_tendsto (normal_face_path Y m hs)
    ((eventually_gt_atTop (0 : ℝ)).mono fun _ ht ↦ hm ht)
  refine lt_of_le_of_ne hle ?_
  intro hEq
  have hwin : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood f C w) x c := by
    refine ⟨fun _ ↦ ⟨hc,mem_univ _⟩, ?_⟩
    intro q hq
    rw [hL,hL]
    have hi : Fin n := ⟨0, hn⟩
    exact hm (hq hi).1
  have hnormal : UniqueAE.Winner (AE3WeightedChart.domain V)
      (AE3WeightedChart.likelihood g K w) x 0 :=
    ⟨fun _ ↦ mem_univ _, fun a _ ↦ by rw [hB,hB]⟩
  have scores := hx c 0 hwin hnormal (by rw [hL,hB]; exact hEq.symm)
  obtain ⟨i, hi⟩ := strict_tail (AE6Counts.expanded_card_pos hw hn) Y m hs hc hm
  let j := ((Fintype.equivFin (Σ i, Fin (w i))).symm i).1
  change c < |(x j-m)/s| at hi
  have hmax (z : ℝ) : |clip c z| ≤ c :=
    abs_le.mpr ⟨le_max_left _ _, max_le (by linarith) (min_le_left _ _)⟩
  have hscore := scores j
  dsimp [d,e] at hscore
  have hz := neg_inj.mp ((div_left_inj₀ hs.ne').mp hscore)
  exact hi.not_ge (hz ▸ hmax ((x j-m)/s))

/-- At held center and scale the finite search is over a finite stationary set.
The normal comparison decides attainment, and attaining cutoffs are generically unique. -/
theorem held_mu_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let L := fun x c ↦ logLikelihood (X x) c m s
    let B := fun x ↦ Normal.logLik (X x) m s
    let M := fun x c ↦ 0 < c ∧ IsMaxOn (L x) (Ioi 0) c
    let R := fun x ↦ {c ∈ Ioi 0 | deriv (L x) c = 0}
    (∀ x, (R x).Finite ∧
      ((∃ c, M x c) ↔ ∃ c ∈ R x, B x ≤ L x c) ∧
      ((¬ ∃ c, M x c) ↔ (∀ c > 0, L x c < B x) ∧ IsLUB (L x '' Ioi 0) (B x)) ∧
      (∀ a b, (∃ r, ∀ j, |(X x j - m) / s| = r) → M x a → M x b → a = b)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ a b, M x a → M x b → a = b) ∧ (∀ c, M x c → B x < L x c)) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    let L := fun c ↦ logLikelihood Y c m s
    let B := Normal.logLik Y m s
    let R := {c ∈ Ioi (0 : ℝ) | deriv L c = 0}
    have hfail := held_location_scale_nonattainment hN Y m hs
    refine ⟨held_location_scale_finite_critical hN Y m hs, ?_, hfail, ?_⟩
    · constructor
      · rintro ⟨c, hc, hm⟩
        have hz := (hm.isLocalMax (Ioi_mem_nhds hc)).hasDerivAt_eq_zero
          (held_location_scale_hasDerivAt Y m hs hc)
        refine ⟨c, ⟨hc, (held_location_scale_hasDerivAt Y m hs hc).deriv.trans hz⟩, ?_⟩
        exact le_of_tendsto (normal_face_path Y m hs)
          (eventually_atTop.mpr ⟨1, fun t ht ↦ hm (lt_of_lt_of_le zero_lt_one ht)⟩)
      · rintro ⟨c, hc, hB⟩
        by_contra h
        exact ((hfail.mp h).1 c hc.1).not_ge hB
    · rintro a b ⟨r, hr⟩ ⟨ha, hma⟩ ⟨hb, hmb⟩
      exact held_location_scale_equal_magnitude_unique hN Y m hs hr ha hb hma hmb
  · filter_upwards [AE1Huber.held_mu_sigma_ae_unique w hw hn m hs,
      held_mu_sigma_face w hw hn m hs] with x hx hf
    refine ⟨?_, fun c hc ↦ hf c hc.1 hc.2⟩
    intro a b ha hb
    exact hx a b ha.1 hb.1
      (fun c hc ↦ by simpa only [expanded_likelihood] using ha.2 hc)
      (fun c hc ↦ by simpa only [expanded_likelihood] using hb.2 hc)

private theorem center_max_iff {N : ℕ} (x : Fin N → ℝ) {c s : ℝ}
    (hc : 0 < c) (hs : 0 < s) (m : ℝ) :
    IsMaxOn (fun u ↦ logLikelihood x c u s) univ m ↔
      m ∈ Huber.locationMaximizers c x s := by
  have h (u : ℝ) :
      logLikelihood x c u s = Huber.logLik c x (u,s) - N * log (normalizer c) := by
    unfold logLikelihood Huber.logLik LocationScale.logLik
    have he (j : Fin N) : -log (s*normalizer c) - rho c ((x j-u)/s) =
        (-log s - rho c ((x j-u)/s)) - log (normalizer c) := by
      rw [log_mul hs.ne' (normalizer_positive hc).ne']
      ring
    rw [Finset.sum_congr rfl (fun j _ ↦ he j), Finset.sum_sub_distrib]
    simp [nsmul_eq_mul]
  change _ ↔ IsMaxOn (fun u ↦ Huber.logLik c x (u,s)) univ m
  constructor <;> intro hm u hu <;> specialize hm hu
  · simpa only [h, sub_le_sub_iff_right] using hm
  · simpa only [h, sub_le_sub_iff_right] using hm

private theorem clip_eq_or_boundary {c : ℝ} (hc : 0 < c) (u : ℝ) :
    clip c u = u ∨ clip c u = c ∨ clip c u = -c := by
  rcases le_or_gt u (-c) with hlo | hlo
  · exact Or.inr (Or.inr (by simp [clip,min_eq_right (hlo.trans (by linarith : -c ≤ c)),
      max_eq_left hlo]))
  · rcases le_or_gt c u with hhi | hhi
    · exact Or.inr (Or.inl (by simp [clip,min_eq_left hhi,max_eq_right
        (by linarith : -c ≤ c)]))
    · exact Or.inl (by simp [clip,min_eq_right hhi.le,max_eq_right hlo.le])

set_option maxHeartbeats 3000000 in
private theorem held_scale_face {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 3 ≤ n) {s : ℝ} (hs : 0 < s) :
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let X := AE5Lomax.expanded w
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ D, IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood (X x) q.1 q.2 s) D p →
        Normal.logLik (X x) (Normal.mean (X x)) s < logLikelihood (X x) p.1 p.2 s := by
  dsimp only
  let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
  let U := D ×ˢ (univ : Set ℝ)
  let V : Set (ℝ × ℝ) := univ
  let f (z : (ℝ × ℝ) × ℝ) := -rho z.1.1 ((z.2-z.1.2)/s)
  let d (z : (ℝ × ℝ) × ℝ) := -clip z.1.1 ((z.2-z.1.2)/s)/s
  let g (z : ℝ × ℝ) := -((z.2-z.1)/s)^2/2
  let e (z : ℝ × ℝ) := -((z.2-z.1)/s)/s
  let C (p : ℝ × ℝ) := -log (s*normalizer p.1)
  let K (_ : ℝ) := -log (s*sqrt (2*π))
  have hf : Continuous f := by unfold f rho clip; fun_prop
  have hd : Continuous d := by unfold d clip; fun_prop
  have hg : Continuous g := by unfold g; fun_prop
  have he : Continuous e := by unfold e; fun_prop
  have hK : Continuous K := continuous_const
  have hmC : MapsTo (fun z : (ℝ × ℝ) × ℝ ↦ z.1.1) U (Ioi 0) := fun _ hz ↦ hz.1.1
  have hZ := normalizer_continuous.comp (continuous_fst.comp continuous_fst).continuousOn hmC
  have hC : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ C z.1) U :=
    ((hZ.const_mul s).log (fun z hz ↦ (mul_pos hs (normalizer_positive (hmC hz))).ne')).neg
  have hfd (p : ℝ × ℝ) (t : ℝ) (h : (p,t) ∈ U) :
      HasDerivAt (fun u ↦ f (p,u)) (d (p,t)) t := by
    have h' := ((rho_derivative (show 0 < p.1 from h.1.1).le ((t-p.2)/s)).comp t
      (((hasDerivAt_id t).sub_const p.2).div_const s)).neg
    convert h' using 1
    · rfl
    · dsimp [d]; ring
  have hge (a t : ℝ) (_ : (a,t) ∈ V) : HasDerivAt (fun u ↦ g (a,u)) (e (a,t)) t := by
    convert ((((hasDerivAt_id t).sub_const a).div_const s).pow 2).neg.div_const 2 using 1
    dsimp [e,id_eq]
    norm_num <;> ring
  have hL (x : Fin n → ℝ) (p : ℝ × ℝ) :
      AE3WeightedChart.likelihood f C w p x =
        logLikelihood (AE5Lomax.expanded w x) p.1 p.2 s := by
    rw [expanded_likelihood, AE3WeightedChart.likelihood, AE1Huber.logLik]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [f,C]
    ring
  have hB (x : Fin n → ℝ) (a : ℝ) :
      AE3WeightedChart.likelihood g K w a x = Normal.logLik (AE5Lomax.expanded w x) a s := by
    rw [normal_formula _ a hs, AE6Counts.sum_expanded w x (fun y ↦
      -log (s*sqrt (2*π))-((y-a)/s)^2/2), AE3WeightedChart.likelihood]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [g,K]
    ring
  filter_upwards [AE7Envelope.ae_cross_scores (U := U) (V := V)
    (f := f) (d := d) (g := g) (b := e) (c := C) (a := K)
    ((isOpen_Ioi.prod isOpen_univ).prod isOpen_univ) isOpen_univ hf.continuousOn
    hg.continuousOn hd.continuousOn he.continuousOn hC
    (hK.comp continuous_fst).continuousOn hfd hge w hw] with x hx hi p hp hm
  let Y := AE5Lomax.expanded w x
  let a := Normal.mean Y
  have hpos : 0 < n := by omega
  have hN := AE6Counts.expanded_card_pos hw hpos
  have hmax := isMaxOn_iff.mp hm
  have hle : Normal.logLik Y a s ≤ logLikelihood Y p.1 p.2 s :=
    le_of_tendsto (normal_face_path Y a hs)
    ((eventually_gt_atTop (0 : ℝ)).mono fun c hc ↦
      hmax (c,a) (show (c,a) ∈ D from ⟨hc,mem_univ _⟩))
  refine lt_of_le_of_ne hle ?_
  intro hEq
  have hwin : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood f C w) x p := by
    refine ⟨fun _ ↦ ⟨hp,mem_univ _⟩,?_⟩
    intro q hq
    rw [hL,hL]
    exact hmax q (hq ⟨0,hpos⟩).1
  have hnormal : UniqueAE.Winner (AE3WeightedChart.domain V)
      (AE3WeightedChart.likelihood g K w) x a := by
    refine ⟨fun _ ↦ mem_univ _,fun b _ ↦ ?_⟩
    rw [hB,hB]
    exact ((Normal.heldSd hN Y hs a).mpr rfl) (mem_univ b)
  have scores := hx p a hwin hnormal (by rw [hL,hB]; exact hEq.symm)
  have hscores (i : Fin n) : clip p.1 ((x i-p.2)/s) = (x i-a)/s := by
    have he := scores i
    dsimp [d,e] at he
    exact neg_inj.mp ((div_left_inj₀ hs.ne').mp he)
  by_cases ha : a = p.2
  · obtain ⟨i,hi⟩ := strict_tail hN Y p.2 hs hp.1
      (fun t ht ↦ hmax (t,p.2) (show (t,p.2) ∈ D from ⟨ht,mem_univ _⟩))
    let j := ((Fintype.equivFin (Σ i, Fin (w i))).symm i).1
    change p.1 < |(x j-p.2)/s| at hi
    have he := hscores j
    rw [ha] at he
    have hb : |clip p.1 ((x j-p.2)/s)| ≤ p.1 := abs_le.mpr
      ⟨le_max_left _ _,max_le (neg_le_self (show 0 ≤ p.1 from hp.1.le)) (min_le_left _ _)⟩
    exact hi.not_ge (he ▸ hb)
  · let T := Finset.univ.image (fun i : Fin n ↦ (x i-a)/s)
    have hsub : T ⊆ ({p.1,-p.1} : Finset ℝ) := by
      intro z hz
      obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hz
      have he := hscores i
      rcases clip_eq_or_boundary hp.1 ((x i-p.2)/s) with h | h | h
      · rw [h] at he
        have hz := (div_left_inj₀ hs.ne').mp he
        exact False.elim (ha (by linarith))
      · simp [← he,h]
      · simp [← he,h]
    have hc := Finset.card_le_card hsub
    have hj : Function.Injective (fun i : Fin n ↦ (x i-a)/s) := by
      intro i j h
      exact hi (sub_left_inj.mp ((div_left_inj₀ hs.ne').mp h))
    change (Finset.univ.image _).card ≤ _ at hc
    rw [Finset.card_image_of_injective _ hj,Finset.card_univ,Fintype.card_fin] at hc
    have htwo : ({p.1,-p.1} : Finset ℝ).card ≤ 2 :=
      (Finset.card_insert_le p.1 {-p.1}).trans (by simp)
    omega

private theorem plateau_bounds {c z : ℝ} (hc : 0 ≤ c) :
    c*|z| - c^2/2 ≤ rho c z ∧ rho c z ≤ c*|z| := by
  rw [Huber.rho_eq_piecewise hc]
  split_ifs with h
  · constructor
    · nlinarith [sq_nonneg (|z|-c),sq_abs z]
    · nlinarith [mul_nonneg (abs_nonneg z) (sub_nonneg.mpr h),sq_abs z,sq_nonneg z]
  · constructor <;> nlinarith [sq_nonneg c]

private theorem plateau_log_norm_gt {c : ℝ} (hc : 0 < c) :
    1/2 < log (normalizer c) := by
  have h := held_scale_constant_strict (n := 1) (by decide) 0 one_pos c hc 0
  rw [normal_formula _ _ one_pos] at h
  have hrho : rho c 0 = 0 := by simp [Huber.rho_eq_piecewise hc.le,hc.le]
  simp only [logLikelihood,sub_self,zero_div,hrho,one_mul,sub_zero,Fin.sum_univ_one] at h
  have hπ : (2 : ℝ) < sqrt (2*π) :=
    (lt_sqrt (by norm_num : (0:ℝ) ≤ 2)).mpr (by linarith [pi_gt_three])
  have hlog := log_lt_log (by norm_num : (0:ℝ) < 2) hπ
  have hhalf := log_lt_sub_one_of_pos (show (0:ℝ) < 2⁻¹ by norm_num)
    (by norm_num : (2 : ℝ)⁻¹ ≠ 1)
  rw [log_inv] at hhalf
  norm_num at hhalf
  linarith

private theorem plateau_log_norm_lt : log (normalizer (1/10)) < 4 := by
  have hc : (0 : ℝ) < 1/10 := by norm_num
  have hf : Continuous (fun t : ℝ ↦ exp (-(t^2/2))) := by fun_prop
  have hI : (∫ t in (0 : ℝ)..1/10, exp (-(t^2/2))) ≤ 1/10 := by
    have h := intervalIntegral.integral_mono_on (μ := volume) hc.le (hf.intervalIntegrable _ _)
      ((continuous_const (y := (1 : ℝ))).intervalIntegrable 0 (1/10))
      (fun t _ ↦ exp_le_one_iff.mpr (by nlinarith [sq_nonneg t]))
    simpa using h
  have hZ : normalizer (1/10) ≤ 101/5 := by
    unfold normalizer
    have he : exp (-((1/10 : ℝ)^2/2)) ≤ 1 := exp_le_one_iff.mpr (by norm_num)
    linarith
  have he : (5/2 : ℝ) < exp 1 := by linarith [exp_one_gt_d9]
  have he' := pow_lt_pow_left₀ he (by norm_num : (0 : ℝ) ≤ 5/2) (by decide : 4 ≠ 0)
  rw [← exp_nat_mul] at he'
  norm_num at he'
  have hlt := log_lt_log (normalizer_positive hc)
    (show normalizer (1/10) < exp 4 by linarith)
  rwa [log_exp] at hlt

private theorem plateau_large_loss {c : ℝ} (hc : 1/2 ≤ c) (z : ℝ) :
    |z|/2-1/8 ≤ rho c z := by
  have hc' : 0 ≤ c := by linarith
  rw [Huber.rho_eq_piecewise hc']
  split_ifs with h
  · nlinarith only [sq_nonneg (|z|-1/2),sq_abs z]
  · have hr : 0 ≤ |z|-c := sub_nonneg.mpr (le_of_not_ge h)
    nlinarith only [mul_nonneg (sub_nonneg.mpr hc) hr,sq_nonneg (c-1/2)]

private theorem open_even_plateau (k : ℕ) (hk : 0 < k) {s : ℝ} (hs : 0 < s) :
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    ∃ V : Set (Fin (k+k) → ℝ), IsOpen V ∧ V.Nonempty ∧ ∀ x ∈ V,
      let L := fun p : ℝ × ℝ ↦ logLikelihood x p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        p.1 < 1/2 ∧ ∀ m ∈ Icc (-s) s, IsMaxOn L D (p.1,m) := by
  dsimp only
  let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
  let V : Set (Fin (k+k) → ℝ) := ⋂ i : Fin k,
    {x | x (Fin.castAdd k i)/s ∈ Ioo (-101/10 : ℝ) (-99/10)} ∩
    {x | x (Fin.natAdd k i)/s ∈ Ioo (99/10 : ℝ) (101/10)}
  have hV : IsOpen V := by
    unfold V
    apply isOpen_iInter_of_finite
    intro i
    exact (isOpen_Ioo.preimage ((continuous_apply (Fin.castAdd k i) :
      Continuous (fun x : Fin (k+k) → ℝ ↦ x (Fin.castAdd k i))).div_const s)).inter
      (isOpen_Ioo.preimage ((continuous_apply (Fin.natAdd k i) :
      Continuous (fun x : Fin (k+k) → ℝ ↦ x (Fin.natAdd k i))).div_const s))
  have hv : V.Nonempty := by
    refine ⟨Fin.addCases (fun _ : Fin k ↦ -10*s) (fun _ : Fin k ↦ 10*s),?_⟩
    apply mem_iInter.mpr
    intro i
    simp only [mem_inter_iff,mem_setOf_eq,Fin.addCases_left,Fin.addCases_right,
      mul_div_cancel_right₀ _ hs.ne']
    norm_num
  refine ⟨V,hV,hv,?_⟩
  intro x hx
  let L (p : ℝ × ℝ) := logLikelihood x p.1 p.2 s
  let T := -(2*(k : ℝ))*log s - (53/5)*(k : ℝ)
  let a (i : Fin k) := x (Fin.castAdd k i)
  let b (i : Fin k) := x (Fin.natAdd k i)
  have hreg (i : Fin k) : a i/s ∈ Ioo (-101/10 : ℝ) (-99/10) ∧
      b i/s ∈ Ioo (99/10 : ℝ) (101/10) := mem_iInter.mp hx i
  have heval {c : ℝ} (hc : 0 < c) (m : ℝ) :
      L (c,m) = ∑ i : Fin k, (-2*log s - 2*log (normalizer c) -
        (rho c ((a i-m)/s)+rho c ((b i-m)/s))) := by
    unfold L logLikelihood
    rw [Fin.sum_univ_add,← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rw [log_mul hs.ne' (normalizer_positive hc).ne']
    dsimp only [a,b]
    ring
  have hupper (c m : ℝ) (hc : 1/2 ≤ c) : L (c,m) ≤ T := by
    have hc' : 0 < c := lt_of_lt_of_le (by norm_num) hc
    rw [heval hc']
    have hsum := Finset.sum_le_sum (s := (Finset.univ : Finset (Fin k))) (fun i _ ↦
      show -2*log s - 2*log (normalizer c) -
          (rho c ((a i-m)/s)+rho c ((b i-m)/s)) ≤ -2*log s-53/5 by
        have ⟨ha,hb⟩ := hreg i
        have hg : 198/10 ≤ |(a i-m)/s| + |(b i-m)/s| := by
          linarith only [ha.2,hb.1, neg_le_abs ((a i-m)/s),le_abs_self ((b i-m)/s),
            sub_div (a i) m s, sub_div (b i) m s]
        linarith only [hg,plateau_log_norm_gt hc',plateau_large_loss hc ((a i-m)/s),
          plateau_large_loss hc ((b i-m)/s)])
    refine hsum.trans (le_of_eq ?_)
    simp [T,nsmul_eq_mul]
    ring
  have hwit : T < L (1/10,0) := by
    rw [heval (show (0:ℝ) < 1/10 by norm_num)]
    have hne : (Finset.univ : Finset (Fin k)).Nonempty := ⟨⟨0,hk⟩,Finset.mem_univ _⟩
    calc
      T = ∑ _ : Fin k, (-2*log s-53/5) := by simp [T,nsmul_eq_mul]; ring
      _ < _ := by
        apply Finset.sum_lt_sum_of_nonempty hne
        intro i _
        have ⟨ha,hb⟩ := hreg i
        have hla : |a i/s| ≤ 101/10 := abs_le.mpr ⟨by linarith only [ha.1],by linarith only [ha.2]⟩
        have hlb : |b i/s| ≤ 101/10 := abs_le.mpr ⟨by linarith [hb.1],hb.2.le⟩
        simp only [sub_zero]
        linarith only [plateau_log_norm_lt,hla,hlb,
          (plateau_bounds (c := (1:ℝ)/10) (z := a i/s) (by norm_num)).2,
          (plateau_bounds (c := (1:ℝ)/10) (z := b i/s) (by norm_num)).2]
  have hN : 0 < k+k := by omega
  have hf := (RBHuber.held_scale_failure hN x hs).1
  have hlub : Normal.logLik x (Normal.mean x) s ≤ T :=
    le_of_tendsto (normal_face_path x (Normal.mean x) hs)
      ((eventually_ge_atTop (1/2 : ℝ)).mono fun c hc ↦ hupper c (Normal.mean x) hc)
  refine ⟨?_,?_⟩
  · by_contra h
    have he := (hf.mp h).1 (1/10,0) ⟨by norm_num,mem_univ _⟩
    exact hwit.not_ge (he.le.trans hlub)
  · intro p hp hm
    have hpc : p.1 < 1/2 := by
      by_contra! h
      exact (hwit.trans_le (hm (show (1/10,0) ∈ D from ⟨by norm_num,mem_univ _⟩))).not_ge
        (hupper p.1 p.2 h)
    have hpos : 0 < p.1 := hp.1
    refine ⟨hpc,fun m hmem ↦ ?_⟩
    have hl (i : Fin k) : clip p.1 ((a i-m)/s) = -p.1 := by
      have h := (hreg i).1.2
      have hm' : -1 ≤ m/s := (le_div_iff₀ hs).mpr (by simpa using hmem.1)
      have he : (a i-m)/s ≤ -p.1 := by rw [sub_div]; linarith
      rw [clip,min_eq_right (he.trans (by linarith [hpos])),max_eq_left he]
    have hr (i : Fin k) : clip p.1 ((b i-m)/s) = p.1 := by
      have h := (hreg i).2.1
      have hm' : m/s ≤ 1 := (div_le_iff₀ hs).mpr (by simpa using hmem.2)
      have he : p.1 ≤ (b i-m)/s := by rw [sub_div]; linarith
      rw [clip,min_eq_left he,max_eq_right (by linarith [hpos])]
    have hz : Huber.locationScore p.1 x s m = 0 := by
      rw [Huber.locationScore,Fin.sum_univ_add]
      simp only [hl,hr,a,b,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      ring
    have hm' := (center_max_iff x hp.1 hs m).mpr
      ((Huber.mem_locationMaximizers_iff hp.1 hs x m).mpr hz)
    exact fun q hq ↦ (hm hq).trans (hm' (mem_univ p.2))

/-- At fixed scale the cutoff is almost everywhere unique on charts with
three occupied levels. Each winning cutoff retains its entire location interval. -/
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ logLikelihood (X x) p.1 p.2 s
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let N := fun x ↦ Normal.logLik (X x) (Normal.mean (X x)) s
    let hN := AE6Counts.expanded_card_pos hw hn
    (∀ x, ((∃ p, M x p) ↔ ∃ c > 0, ∃ m,
        IsMaxOn (fun u ↦ L x (c,u)) univ m ∧
        HasDerivAt (fun t ↦ sSup ((fun u ↦ L x (t,u)) '' univ)) 0 c ∧
        N x ≤ L x (c,m)) ∧
      ((¬ ∃ p, M x p) ↔ (∀ p ∈ D, L x p < N x) ∧ IsLUB (L x '' D) (N x)) ∧
      ∀ c > 0, (∃ m, M x (c,m)) →
        {m | M x (c,m)} = {m | Huber.locationScore c (X x) s m = 0} ∧
        ((Huber.erodedMedian c (X x) hN s).Nonempty →
          {m | M x (c,m)} = Huber.erodedMedian c (X x) hN s) ∧
        ∃ a b, a ≤ b ∧ {m | M x (c,m)} = Icc a b ∧
          (a = b ↔ Laplace.upperMedian (X x) hN - Laplace.lowerMedian (X x) hN ≤ 2 * (c*s))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      (∀ p q, M x p → M x q → p.1 = q.1) ∧ (∀ p, M x p → N x < L x p)) ∧
    (∃ c ∈ Ioo (0 : ℝ) (1/2), ∀ p ∈ D,
      IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood separatedPair q.1 q.2 1) D p ↔
        p.1 = c ∧ p.2 ∈ Icc (-10+c) (10-c)) ∧
    (∀ k : ℕ, 0 < k → ∃ V : Set (Fin (k+k) → ℝ), IsOpen V ∧ V.Nonempty ∧ ∀ x ∈ V,
      let L := fun p : ℝ × ℝ ↦ logLikelihood x p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        p.1 < 1/2 ∧ ∀ m ∈ Icc (-s) s, IsMaxOn L D (p.1,m)) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  refine ⟨?_, ?_, separated_pair_full_maximizers, fun k hk ↦ open_even_plateau k hk hs⟩
  · intro x
    let Y := AE5Lomax.expanded w x
    refine ⟨RBHuber.held_scale_criterion hN Y hs, (RBHuber.held_scale_failure hN Y hs).1, ?_⟩
    rintro c hc ⟨m, hm⟩
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L (p : ℝ × ℝ) := logLikelihood Y p.1 p.2 s
    have hm' : IsMaxOn L D (c,m) := hm.2
    have he (u : ℝ) : ((c,u) ∈ D ∧ IsMaxOn L D (c,u)) ↔
        u ∈ Huber.locationMaximizers c Y s := by
      rw [← center_max_iff Y hc hs u]
      constructor
      · rintro ⟨_,hu⟩ v hv
        change L (c,v) ≤ L (c,u)
        exact (isMaxOn_iff.mp hu) (c,v) ⟨hc,hv⟩
      · intro hu
        refine ⟨⟨hc,mem_univ _⟩,?_⟩
        rw [isMaxOn_iff]
        intro v hv
        exact ((isMaxOn_iff.mp hm') v hv).trans ((isMaxOn_iff.mp hu) m (mem_univ m))
    have eq : {u | (c,u) ∈ D ∧ IsMaxOn L D (c,u)} = Huber.locationMaximizers c Y s :=
      Set.ext fun u ↦ he u
    change {u | (c,u) ∈ D ∧ IsMaxOn L D (c,u)} = _ ∧ _
    rw [eq]
    have hg := J3Huber.held_scale hN hc hs Y
    exact ⟨hg.1, hg.2.1, hg.2.2.2⟩
  · intro h3
    filter_upwards [AE1Huber.held_sigma_ae_unique_cutoff w hw h3 hs,
      held_scale_face w hw h3 hs] with x hx hf hi
    refine ⟨?_, fun p hp ↦ hf hi p hp.1 hp.2⟩
    intro p q hp hq
    have toWeighted (r : ℝ × ℝ) (hr : r ∈ AE1Huber.scaleDomain ∧
        IsMaxOn (fun v : ℝ × ℝ ↦ logLikelihood (AE5Lomax.expanded w x) v.1 v.2 s)
          AE1Huber.scaleDomain r) : AE1Huber.scaleWinner w s x r :=
      ⟨hr.1, fun v hv ↦ by simpa only [expanded_likelihood] using hr.2 hv⟩
    exact hx hi p q (toWeighted p hp) (toWeighted q hq)

private theorem normalizer_hasDerivAt {c : ℝ} (hc : 0 < c) :
    HasDerivAt normalizer (-(2*exp (-(c^2/2)))/c^2) c := by
  let f (t : ℝ) := exp (-(t^2/2))
  have hf : Continuous f := by unfold f; fun_prop
  have hI := intervalIntegral.integral_hasDerivAt_right (hf.intervalIntegrable 0 c)
    hf.stronglyMeasurable.stronglyMeasurableAtFilter hf.continuousAt
  have hE : HasDerivAt f (-c*f c) c := by
    convert (((((hasDerivAt_id c).pow 2).div_const 2).neg).exp) using 1
    · rfl
    · dsimp [f]
      ring
  have hd := (hI.const_mul (2 : ℝ)).add
    ((hE.const_mul (2 : ℝ)).div (hasDerivAt_id c) hc.ne')
  convert hd using 1
  · rfl
  · dsimp [f]
    field_simp [hc.ne']
    ring

private theorem path_normalizer {B t : ℝ} (hB : 0 < B) (ht : 0 < t) :
    0 < AE4Huber.pathReciprocal t ∧
      HasDerivAt (fun u ↦ -log (B*u*normalizer u)) (-t/AE4Huber.pathReciprocal t) t := by
  let I := ∫ u in (0 : ℝ)..t, exp (-(u^2/2))
  let E := exp (-(t^2/2))
  have hcont : Continuous (fun u : ℝ ↦ exp (-(u^2/2))) := by fun_prop
  have hI : 0 < I := by
    have h := intervalIntegral.integral_mono_on (μ := volume) ht.le
      ((continuous_const (y := E)).intervalIntegrable 0 t)
      (hcont.intervalIntegrable 0 t) (fun u hu ↦ exp_le_exp.mpr (by
        nlinarith [mul_nonneg (sub_nonneg.mpr hu.2) (add_nonneg hu.1 ht.le)]))
    have h' : t*E ≤ I := by simpa [I, sub_zero, smul_eq_mul] using h
    exact (mul_pos ht (exp_pos _)).trans_le h'
  have hE : 0 < E := exp_pos _
  have hR : 0 < AE4Huber.pathReciprocal t := by unfold AE4Huber.pathReciprocal; positivity
  refine ⟨hR,?_⟩
  have hz := normalizer_positive ht
  have h := ((((hasDerivAt_id t).const_mul B).mul (normalizer_hasDerivAt ht)).log
    (mul_pos (mul_pos hB ht) hz).ne').neg
  convert h using 1
  · rfl
  change -t / (t^2+t*(E/I)) = -((B * 1 * normalizer t + B*t * (-(2*E)/t^2))/(B*t*normalizer t))
  have hZ : normalizer t = 2*I+2*E/t := rfl
  rw [hZ]
  have hsum : 0 < t*I+E := add_pos (mul_pos ht hI) hE
  field_simp [ht.ne',hB.ne',hI.ne',hsum.ne'] <;> ring

private theorem hinge_square_deriv (x : ℝ) :
    HasDerivAt (fun u : ℝ ↦ (max u 0)^2) (2*max x 0) x := by
  rcases lt_trichotomy x 0 with h | rfl | h
  · rw [max_eq_right h.le,mul_zero]
    apply (hasDerivAt_const x (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds h] with y hy
    simp [max_eq_right hy.le]
  · simp only [max_self,mul_zero]
    have h₁ : HasDerivWithinAt (fun u : ℝ ↦ (max u 0)^2) 0 (Ici 0) 0 := by
      have h : HasDerivAt (fun u : ℝ ↦ u^2) 0 0 := by
        convert (hasDerivAt_id (0:ℝ)).pow 2 using 1
        · rfl
        · norm_num
      apply h.hasDerivWithinAt.congr_of_mem _ (mem_Ici.mpr le_rfl)
      intro u hu
      rw [max_eq_left hu]
    have h₂ : HasDerivWithinAt (fun u : ℝ ↦ (max u 0)^2) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const 0 (0:ℝ)).hasDerivWithinAt.congr_of_mem _ (mem_Iic.mpr le_rfl)
      intro u hu
      simp [max_eq_right hu]
    exact (h₁.union h₂).hasDerivAt (by simp)
  · rw [max_eq_left h.le]
    have hd : HasDerivAt (fun u : ℝ ↦ u^2) (2*x) x := by
      convert (hasDerivAt_id x).pow 2 using 1
      · rfl
      · norm_num
    apply hd.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds h] with y hy
    rw [max_eq_left hy.le]

private theorem sparse_core_path {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {m c B d : ℝ} (hc : 0 < c) (hB : 0 < B) (hd : |d| < B)
    (htail : ∀ i, x i ≠ m-d*c^2 → B*c^2 ≤ |x i-m|) :
    ¬ IsMaxOn (fun t ↦ logLikelihood x t (m+d*(t^2-c^2)) (B*t)) (Ioi 0) c := by
  classical
  intro hmax
  let k := m-d*c^2
  let u (t : ℝ) := m+d*(t^2-c^2)
  let P (t : ℝ) := logLikelihood x t (u t) (B*t)
  let e (i : Fin n) : ℝ := if m ≤ x i then 1 else -1
  let R (i : Fin n) (t : ℝ) := e i*(x i-u t)/B
  let loss (i : Fin n) (t : ℝ) :=
    if x i = k then (d/B)^2*t^2/2 else R i t-t^2/2
  let correction (i : Fin n) (t : ℝ) :=
    if x i = k then 0 else (max (t-R i t/t) 0)^2/2
  let G (t : ℝ) := (n : ℝ)*(-log (B*t*normalizer t)) - ∑ i, loss i t
  let C (t : ℝ) := ∑ i, correction i t
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hs (i : Fin n) : e i*(x i-m) = |x i-m| := by
    by_cases h : m ≤ x i
    · simp [e,h,abs_of_nonneg (sub_nonneg.mpr h)]
    · simp [e,h,abs_of_neg (sub_neg.mpr (lt_of_not_ge h))]
  have hcoef (i : Fin n) : -B ≤ e i*d := by
    have h := abs_lt.mp hd
    by_cases hm : m ≤ x i <;> simp [e,hm] <;> linarith [h.1,h.2]
  have htail' (i : Fin n) (hi : x i ≠ k) {t : ℝ} (ht : 0 < t) (htc : t ≤ c) :
      t^2 ≤ R i t := by
    have he : e i*(x i-u t) = |x i-m|+e i*d*(c^2-t^2) := by
      rw [← hs]
      dsimp [u]
      ring
    have hn' : 0 ≤ c^2-t^2 := by
      nlinarith only [mul_nonneg (sub_nonneg.mpr htc) (add_nonneg ht.le hc.le)]
    apply (le_div_iff₀ hB).mpr
    change t^2*B ≤ e i*(x i-u t)
    rw [he]
    nlinarith only [htail i hi, mul_le_mul_of_nonneg_right (hcoef i) hn']
  have hrad (i : Fin n) {t : ℝ} (ht : 0 < t) (hr : 0 ≤ R i t) :
      |(x i-u t)/(B*t)| = R i t/t := by
    have he : 0 ≤ e i*(x i-u t) := by
      simpa only [zero_mul] using (le_div_iff₀ hB).mp hr
    rw [abs_div,abs_of_pos (mul_pos hB ht)]
    unfold R
    rw [div_div]
    by_cases h : m ≤ x i
    · simp [e,h] at he ⊢
      rw [abs_of_nonneg (sub_nonneg.mpr he)]
    · simp [e,h] at he ⊢
      rw [abs_of_nonpos (by linarith : x i-u t ≤ 0)]
      ring
  have hcore (i : Fin n) (hi : x i = k) {t : ℝ} (ht : 0 < t) :
      rho t ((x i-u t)/(B*t)) = (d/B)^2*t^2/2 := by
    have he : (x i-u t)/(B*t) = -(d/B)*t := by
      rw [hi]
      dsimp [k,u]
      field_simp [hB.ne',ht.ne']
      ring
    have hdt : |d/B| < 1 := by
      rw [abs_div,abs_of_pos hB]
      exact (div_lt_one hB).mpr hd
    rw [he,Huber.rho_eq_piecewise ht.le]
    have hr : |-(d/B)*t| ≤ t := by
      rw [abs_mul,abs_neg,abs_of_pos ht]
      nlinarith only [mul_le_mul_of_nonneg_right hdt.le ht.le]
    rw [if_pos hr]
    ring
  have hP (t : ℝ) (ht : 0 < t) (hSign : ∀ i, x i ≠ k → 0 ≤ R i t) :
      P t = G t-C t := by
    have hterm (i : Fin n) : rho t ((x i-u t)/(B*t)) = loss i t + correction i t := by
      by_cases hi : x i = k
      · simp only [loss,correction,if_pos hi,add_zero]
        exact hcore i hi ht
      · simp only [loss,correction,if_neg hi]
        have hr := hrad i ht (hSign i hi)
        rw [Huber.rho_eq_piecewise ht.le, hr]
        rcases le_or_gt (R i t/t) t with h | h
        · rw [if_pos h,max_eq_left (sub_nonneg.mpr h),← sq_abs,hr]
          field_simp [ht.ne']
          ring
        · rw [if_neg h.not_ge,max_eq_right (sub_nonpos.mpr h.le)]
          field_simp [ht.ne']
          ring
    simp only [P,logLikelihood,hterm,G,C,Finset.sum_sub_distrib,Finset.sum_add_distrib,
      Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    ring
  have hC {t : ℝ} (ht : 0 < t) (htc : t ≤ c) : C t = 0 := by
    unfold C
    apply Finset.sum_eq_zero
    intro i _
    unfold correction
    split_ifs with hi
    · rfl
    · have he := (le_div_iff₀ ht).mpr (by simpa only [pow_two] using htail' i hi ht htc)
      simp [max_eq_right (sub_nonpos.mpr he)]
  have hRd (i : Fin n) (t : ℝ) :
      HasDerivAt (R i) (-(2*e i*d*t/B)) t := by
    have hu := ((((hasDerivAt_id t).pow 2).sub_const (c^2)).const_mul d).const_add m
    have h := (((hu.const_sub (x i)).const_mul (e i)).div_const B)
    convert h using 1
    · rfl
    · simp only [id_eq,Nat.cast_ofNat,pow_one,mul_one]
      ring
  let J (i : Fin n) := if x i = k then -(d/B)^2 else 1+2*e i*d/B
  let K := ∑ i, J i
  have hdG (t : ℝ) (ht : 0 < t) :
      HasDerivAt G (t * (K-n/AE4Huber.pathReciprocal t)) t := by
    have hl (i : Fin n) : HasDerivAt (loss i) (-t*J i) t := by
      unfold loss J
      split_ifs
      · convert ((((hasDerivAt_id t).pow 2).const_mul ((d/B)^2)).div_const 2) using 1
        all_goals simp [Pi.pow_apply,id_eq] <;> ring
      · convert (hRd i t).sub (((hasDerivAt_id t).pow 2).div_const 2) using 1
        · rfl
        · norm_num <;> ring
    have h := ((path_normalizer hB ht).2.const_mul (n : ℝ)).sub
      (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hl i))
    convert h using 1
    rw [← Finset.mul_sum]
    unfold K
    ring
  have hdC : HasDerivAt C 0 c := by
    have h (i : Fin n) : HasDerivAt (correction i) 0 c := by
      unfold correction
      by_cases hi : x i = k
      · simpa only [if_pos hi] using hasDerivAt_const c (0:ℝ)
      · have hm : c ≤ R i c/c := (le_div_iff₀ hc).mpr
          (by simpa only [pow_two] using htail' i hi hc le_rfl)
        have hd := (hasDerivAt_id c).sub ((hRd i c).div (hasDerivAt_id c) hc.ne')
        have he := ((hinge_square_deriv (c-R i c/c)).comp c hd).div_const 2
        simpa [hi,Function.comp_def,max_eq_right (sub_nonpos.mpr hm)] using he
    simpa only [C,Finset.sum_const_zero] using HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ h i)
  have hdP : HasDerivAt P (c * (K-n/AE4Huber.pathReciprocal c)) c := by
    have h := (hdG c hc).sub hdC
    rw [sub_zero] at h
    apply h.congr_of_eventuallyEq
    have he : ∀ᶠ t in 𝓝 c, ∀ i, x i ≠ k → 0 ≤ R i t := by
      simp only [Filter.eventually_all]
      intro i hi
      have hr := (show (0 : ℝ) < c^2 by positivity).trans_le (htail' i hi hc le_rfl)
      have ht : Continuous (R i) := by unfold R u; fun_prop
      have hev : ∀ᶠ t in 𝓝 c, 0 < R i t := (isOpen_lt continuous_const ht).mem_nhds hr
      exact hev.mono (fun _ h ↦ h.le)
    filter_upwards [Ioi_mem_nhds hc,he] with t ht hSign
    exact hP t ht hSign
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hc)).hasDerivAt_eq_zero hdP
  have hK : K = n/AE4Huber.pathReciprocal c :=
    sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_left hc.ne')
  have ha : 0 < c/2 := half_pos hc
  have hab : c/2 < c := half_lt_self hc
  have hanti : StrictAntiOn G (Icc (c/2) c) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
    · exact fun t ht ↦ (hdG t (ha.trans_le ht.1)).continuousAt.continuousWithinAt
    · intro t ht
      rw [interior_Icc] at ht
      have ht' := ha.trans ht.1
      rw [(hdG t ht').deriv,hK]
      have hr := AE4Huber.pathReciprocal_strictMono
        (show t ∈ Ioi 0 from ht') (show c ∈ Ioi 0 from hc) ht.2
      have hlt := div_lt_div_of_pos_left hN (path_normalizer hB ht').1 hr
      exact mul_neg_of_pos_of_neg ht' (sub_neg.mpr hlt)
  have hgt := hanti (show c/2 ∈ Icc (c/2) c from ⟨le_rfl,hab.le⟩)
    (show c ∈ Icc (c/2) c from ⟨hab.le,le_rfl⟩) hab
  have hex {t : ℝ} (ht : 0 < t) (hc' : t ≤ c) : P t = G t := by
    rw [hP t ht (fun i hi ↦ (sq_nonneg t).trans (htail' i hi ht hc')),
      hC ht hc',sub_zero]
  have hlo := hmax ha
  change P (c/2) ≤ P c at hlo
  rw [hex ha hab.le,hex hc le_rfl] at hlo
  exact hgt.not_ge hlo

private theorem held_center_core {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ)
    {c s : ℝ} (hc : 0 < c) (hs : 0 < s)
    (hm : IsMaxOn (fun p : ℝ × ℝ ↦ logLikelihood x p.1 m p.2) (Ioi 0 ×ˢ Ioi 0) (c,s)) :
    ∃ i, x i ≠ m ∧ |(x i-m)/s| < c := by
  by_contra h
  let B := s/c
  have hB := div_pos hs hc
  have hs' : B*c = s := div_mul_cancel₀ _ hc.ne'
  have ht (i : Fin n) (hi : x i ≠ m-0*c^2) : B*c^2 ≤ |x i-m| := by
    have him : x i ≠ m := by simpa using hi
    have he := le_of_not_gt (fun hl ↦ h ⟨i,him,hl⟩)
    rw [abs_div,abs_of_pos hs] at he
    have hr := (le_div_iff₀ hs).mp he
    rw [pow_two,← mul_assoc,hs']
    exact (mul_comm c s) ▸ hr
  apply sparse_core_path hn x hc hB (show |(0 : ℝ)| < B by simpa using hB) ht
  intro t ht
  have he := hm (show (t,B*t) ∈ Ioi 0 ×ˢ Ioi 0 from ⟨ht,mul_pos hB ht⟩)
  change logLikelihood x t m (B*t) ≤ logLikelihood x c m s at he
  change logLikelihood x t (m+0*(t^2-c^2)) (B*t) ≤ logLikelihood x c (m+0*(c^2-c^2)) (B*c)
  simpa only [zero_mul,add_zero,hs'] using he

private theorem abs_clip {c : ℝ} (hc : 0 < c) (z : ℝ) :
    |clip c z| = min c |z| := by
  rcases le_or_gt 0 z with hz | hz
  · rw [clip,max_eq_right (le_trans (neg_nonpos.mpr hc.le) (le_min hc.le hz)),
      abs_of_nonneg (le_min hc.le hz),abs_of_nonneg hz]
  · rw [clip,min_eq_right (hz.le.trans hc.le),
      abs_of_nonpos (max_le (neg_nonpos.mpr hc.le) hz.le),← min_neg_neg,neg_neg,abs_of_neg hz]

private theorem magnitude {c s : ℝ} (hc : 0 < c) (hs : 0 < s) (x m : ℝ) :
    |-clip c ((x-m)/s)/s| = min (c/s) (|x-m|/s/s) := by
  rw [abs_div,abs_neg,abs_of_pos hs,abs_clip hc,← min_div_div_right hs.le,
    abs_div,abs_of_pos hs]

private theorem held_center_config {N : ℕ} (hN : 0 < N) (Y : Fin N → ℝ) (m : ℝ)
    {p : ℝ × ℝ} (hp : p ∈ Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ))
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood Y q.1 m q.2) (Ioi 0 ×ˢ Ioi 0) p) :
    (∃ i, 0 < |Y i-m| ∧ |Y i-m| < p.1*p.2) ∧ (∃ i, p.1*p.2 < |Y i-m|) := by
  obtain ⟨i,hi,hc⟩ := held_center_core hN Y m hp.1 hp.2 (by simpa only [Prod.eta] using hm)
  obtain ⟨j,hj⟩ := strict_tail hN Y m hp.2 hp.1
    (fun t ht ↦ hm (show (t,p.2) ∈ Ioi 0 ×ˢ Ioi 0 from ⟨ht,hp.2⟩))
  rw [abs_div,abs_of_pos hp.2] at hc hj
  exact ⟨⟨i,abs_pos.mpr (sub_ne_zero.mpr hi),(div_lt_iff₀ hp.2).mp hc⟩,
    ⟨j,(lt_div_iff₀ hp.2).mp hj⟩⟩

private theorem held_center_scores_identify {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    {p q : ℝ × ℝ} (hp : 0 < p.1 ∧ 0 < p.2) (hq : 0 < q.1 ∧ 0 < q.2)
    (hc : ∃ i, 0 < |x i-m| ∧ |x i-m| < p.1*p.2)
    (ht : ∃ i, p.1*p.2 < |x i-m|) (ht' : ∃ i, q.1*q.2 < |x i-m|)
    (he : ∀ i, min (p.1/p.2) (|x i-m|/p.2/p.2) = min (q.1/q.2) (|x i-m|/q.2/q.2)) :
    p = q := by
  have satt {a b t : ℝ} (hb : 0 < b) (ht : a*b < t) : min (a/b) (t/b/b) = a/b := by
    apply min_eq_left
    exact div_le_div_of_nonneg_right ((le_div_iff₀ hb).mpr ht.le) hb.le
  obtain ⟨i,hi⟩ := ht
  obtain ⟨j,hj⟩ := ht'
  have e₁ := he i
  have e₂ := he j
  rw [satt hp.2 hi] at e₁
  rw [satt hq.2 hj] at e₂
  have hK : p.1/p.2 = q.1/q.2 := by
    apply le_antisymm
    · rw [e₁]; exact min_le_left _ _
    · rw [← e₂]; exact min_le_left _ _
  obtain ⟨k,hR,hk⟩ := hc
  have hlt : |x k-m|/p.2/p.2 < p.1/p.2 :=
    div_lt_div_of_pos_right ((div_lt_iff₀ hp.2).mpr hk) hp.2
  have hEq := he k
  rw [min_eq_right hlt.le, ← hK] at hEq
  have hq' : |x k-m|/q.2/q.2 < p.1/p.2 := by
    by_contra! h
    rw [min_eq_left h] at hEq
    exact hlt.ne hEq
  rw [min_eq_right hq'.le] at hEq
  have hs : p.2 = q.2 := by
    have hf := (div_eq_div_iff (mul_pos hp.2 hp.2).ne' (mul_pos hq.2 hq.2).ne').mp
      (by simpa only [div_div] using hEq)
    have hs' : q.2*q.2 = p.2*p.2 := mul_left_cancel₀ hR.ne' hf
    rcases lt_trichotomy p.2 q.2 with hh | hh | hh
    · exact False.elim (ne_of_gt (mul_self_lt_mul_self hp.2.le hh) hs')
    · exact hh
    · exact False.elim (ne_of_lt (mul_self_lt_mul_self hq.2.le hh) hs')
  rw [← hs] at hK
  exact Prod.ext ((div_left_inj₀ hp.2.ne').mp hK) hs

private theorem held_center_ae {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ logLikelihood (AE5Lomax.expanded w x) p.1 m p.2
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (L x) D p → IsMaxOn (L x) D q → p = q := by
  dsimp only
  let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
  let U := D ×ˢ (univ : Set ℝ)
  let f (z : (ℝ × ℝ) × ℝ) := -rho z.1.1 ((z.2-m)/z.1.2)
  let d (z : (ℝ × ℝ) × ℝ) := -clip z.1.1 ((z.2-m)/z.1.2)/z.1.2
  let C (p : ℝ × ℝ) := -log (p.2*normalizer p.1)
  have hscale : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ (z.2-m)/z.1.2) U :=
    (continuous_snd.continuousOn.sub continuousOn_const).div
      (continuous_snd.comp continuous_fst).continuousOn (fun _ hz ↦ (mem_Ioi.mp hz.1.2).ne')
  have hc : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ z.1.1) U :=
    (continuous_fst.comp continuous_fst).continuousOn
  have hclip : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ clip z.1.1 ((z.2-m)/z.1.2)) U :=
    hc.neg.sup (hc.inf hscale)
  have hf : ContinuousOn f U := ((hclip.mul hscale).sub ((hclip.pow 2).div_const 2)).neg
  have hd : ContinuousOn d U := hclip.neg.div (continuous_snd.comp continuous_fst).continuousOn
    (fun _ hz ↦ (mem_Ioi.mp hz.1.2).ne')
  have hC : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ C z.1) U := by
    exact (((continuous_snd.comp continuous_fst).continuousOn.mul
      (normalizer_continuous.comp hc (fun _ hz ↦ hz.1.1))).log
        (fun _ hz ↦ (mul_pos hz.1.2 (normalizer_positive hz.1.1)).ne')).neg
  have hfd (p : ℝ × ℝ) (t : ℝ) (ht : (p,t) ∈ U) :
      HasDerivAt (fun v ↦ f (p,v)) (d (p,t)) t := by
    have he := ((rho_derivative (show 0 < p.1 from ht.1.1).le ((t-m)/p.2)).comp t
      (((hasDerivAt_id t).sub_const m).div_const p.2)).neg
    convert he using 1
    · rfl
    · dsimp [d]; ring
  have hN := AE6Counts.expanded_card_pos hw hn
  have hexpand (r : ℝ × ℝ) (x : Fin n → ℝ) :
      AE3WeightedChart.likelihood f C w r x = logLikelihood (AE5Lomax.expanded w x) r.1 m r.2 := by
    rw [expanded_likelihood, AE3WeightedChart.likelihood, AE1Huber.logLik]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [C,f]
    ring
  have hmax (x : Fin n → ℝ) (r : ℝ × ℝ)
      (hm : UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x r) :
      r ∈ D ∧ IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood (AE5Lomax.expanded w x) q.1 m q.2) D r := by
    refine ⟨(hm.1 ⟨0,hn⟩).1,?_⟩
    intro q hq
    have he := hm.2 q (fun _ ↦ ⟨hq,mem_univ _⟩)
    change logLikelihood _ q.1 m q.2 ≤ logLikelihood _ r.1 m r.2
    simpa only [hexpand] using he
  have hscores (x : Fin n → ℝ)
      (p q : ℝ × ℝ)
      (hp : UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x p)
      (hq : UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x q)
      (he : ∀ i, d (p,x i) = d (q,x i)) : p = q := by
    have hm₁ := hmax x p hp
    have hm₂ := hmax x q hq
    let Y := AE5Lomax.expanded w x
    have h₁ := held_center_config hN Y m hm₁.1 hm₁.2
    have h₂ := held_center_config hN Y m hm₂.1 hm₂.2
    refine held_center_scores_identify x m hm₁.1 hm₂.1
      ((AE6Counts.exists_expanded_iff hw x (fun t ↦ 0 < |t-m| ∧ |t-m| < p.1*p.2)).mp h₁.1)
      ((AE6Counts.exists_expanded_iff hw x (fun t ↦ p.1*p.2 < |t-m|)).mp h₁.2)
      ((AE6Counts.exists_expanded_iff hw x (fun t ↦ q.1*q.2 < |t-m|)).mp h₂.2) ?_
    intro i
    have eq := congrArg abs (he i)
    simpa only [d,magnitude hm₁.1.1 hm₁.1.2,magnitude hm₂.1.1 hm₂.1.2] using eq
  have hh := AE3WeightedChart.ae_winning_class (U := U)
    ((isOpen_Ioi.prod isOpen_Ioi).prod isOpen_univ)
    hf hd hC hfd w hw id (fun _ ↦ True) (Eventually.of_forall (fun x _ ↦ hscores x))
  filter_upwards [hh] with x hx p hp q hq hm₁ hm₂
  have toWinner (r : ℝ × ℝ) (hr : r ∈ D)
      (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood (AE5Lomax.expanded w x) q.1 m q.2) D r) :
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x r := by
    refine ⟨fun _ ↦ ⟨hr,mem_univ _⟩,?_⟩
    intro q hq
    rw [hexpand,hexpand]
    exact hm (hq ⟨0,hn⟩).1
  exact hx trivial p q (toWinner p hp hm₁) (toWinner q hq hm₂)

/-- With location held, a finite winner has an informative strict core
and a strict tail. This excludes samples with a single nonzero radius. -/
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let X := AE5Lomax.expanded w
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ logLikelihood (X x) p.1 m p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let B := fun x ↦ max (Normal.logLik (X x) m (Normal.sd (X x) m))
      (Laplace.logLik (X x) m (Laplace.meanAbsDev (X x) m))
    (∀ x, ((∃ p, M x p) ↔
      (∃ i, x i ≠ m) ∧ ∃ c > 0, ∃ s > 0,
        IsMaxOn (logLikelihood (X x) c m) (Ioi 0) s ∧
        HasDerivAt (fun t ↦ sSup (logLikelihood (X x) t m '' Ioi 0)) 0 c ∧
        B x ≤ L x (c,s)) ∧
      ((¬ ∃ p, M x p) ↔
        ((∀ i, x i = m) ∧ ¬ BddAbove (L x '' D)) ∨
        ((∃ i, x i ≠ m) ∧ (∀ p ∈ D, L x p < B x) ∧ IsLUB (L x '' D) (B x))) ∧
      ((∃ i, x i ≠ m) → ∀ c > 0, ∃! s, 0 < s ∧
        IsMaxOn (logLikelihood (X x) c m) (Ioi 0) s) ∧
      (∀ p, M x p →
        (∃ i, 0 < |x i-m| ∧ |x i-m| < p.1*p.2) ∧ (∃ i, p.1*p.2 < |x i-m|))) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    have hnz := AE6Counts.exists_expanded_iff hw x (· ≠ m)
    have hall : (∀ i, Y i = m) ↔ ∀ i, x i = m := by
      simpa only [not_exists,not_ne_iff] using not_congr hnz
    have h := RBHuber.held_location_comparison hN Y m
    dsimp only at h
    rw [hnz,hall] at h
    exact ⟨h.1,h.2,
      fun h c hc ↦ held_location_conditional_scale Y m hc (hnz.mpr h),
      fun p hp ↦
        let h := held_center_config hN Y m hp.1 hp.2
        ⟨(AE6Counts.exists_expanded_iff hw x (fun t ↦ 0 < |t-m| ∧ |t-m| < p.1*p.2)).mp h.1,
          (AE6Counts.exists_expanded_iff hw x (fun t ↦ p.1*p.2 < |t-m|)).mp h.2⟩⟩
  · filter_upwards [held_center_ae w hw hn m] with x hx p q hp hq
    exact hx p hp.1 q hq.1 hp.2 hq.2

private theorem free_core {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ Ioi (0 : ℝ) ×ˢ LocationScale.domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2)
      (Ioi 0 ×ˢ LocationScale.domain) p) :
    ∃ i j, x i ≠ x j ∧ |x i-p.2.1| < p.1*p.2.2 ∧ |x j-p.2.1| < p.1*p.2.2 := by
  by_contra h
  let c := p.1
  let m := p.2.1
  let s := p.2.2
  have hc : 0 < c := hp.1
  have hs : 0 < s := hp.2.2
  let B := s/c
  have hB : 0 < B := div_pos hs hc
  have hBc : B*c = s := div_mul_cancel₀ _ hc.ne'
  have hb : B*c^2 = c*s := by rw [pow_two,← mul_assoc,hBc,mul_comm]
  have excl {d : ℝ} (hd : |d| < B) (ht : ∀ i, x i ≠ m-d*c^2 → c*s ≤ |x i-m|) : False := by
    refine sparse_core_path hn x hc hB hd (fun i hi ↦ hb ▸ ht i hi) ?_
    intro t ht
    have hp' : (t,m+d*(t^2-c^2),B*t) ∈ Ioi (0 : ℝ) ×ˢ LocationScale.domain :=
      ⟨ht,mem_univ _,mul_pos hB ht⟩
    have hh := hm hp'
    change logLikelihood x t (m+d*(t^2-c^2)) (B*t) ≤ logLikelihood x c m s at hh
    change logLikelihood x t (m+d*(t^2-c^2)) (B*t) ≤
      logLikelihood x c (m+d*(c^2-c^2)) (B*c)
    simpa only [sub_self,mul_zero,add_zero,hBc] using hh
  by_cases hcore : ∃ i, |x i-m| < c*s
  · obtain ⟨i,hi⟩ := hcore
    let d := (m-x i)/c^2
    have hdc : d*c^2 = m-x i := div_mul_cancel₀ _ (pow_ne_zero _ hc.ne')
    have hval : m-d*c^2 = x i := by rw [hdc]; ring
    have hd : |d| < B := by
      unfold d
      rw [abs_div,abs_of_pos (by positivity : 0 < c^2),div_lt_iff₀ (by positivity : 0 < c^2),
        hb,abs_sub_comm]
      exact hi
    exact excl hd (fun j hj ↦ le_of_not_gt fun hh ↦ by
      rw [hval] at hj
      exact h ⟨j,i,hj,hh,hi⟩)
  · exact excl (d := 0) (by simpa using hB)
      (fun i _ ↦ le_of_not_gt (fun hi ↦ hcore ⟨i,hi⟩))

private theorem neg_clip {c : ℝ} (hc : 0 < c) (z : ℝ) :
    -clip c z = clip c (-z) := by
  rcases le_or_gt z (-c) with hl | hl
  · rw [clip, min_eq_right (by linarith : z ≤ c), max_eq_left hl,
      clip, min_eq_left (by linarith : c ≤ -z), max_eq_right (by linarith : -c ≤ c),
      neg_neg]
  · rcases le_or_gt c z with hh | hh
    · rw [clip, min_eq_left hh, max_eq_right (by linarith : -c ≤ c),
        clip, min_eq_right (by linarith : -z ≤ c), max_eq_left (by linarith : -z ≤ -c)]
    · rw [clip, min_eq_right hh.le, max_eq_right hl.le,
        clip, min_eq_right (by linarith : -z ≤ c), max_eq_right (by linarith : -c ≤ -z)]

private theorem spatial_eq {c s : ℝ} (hc : 0 < c) (hs : 0 < s) (x m : ℝ) :
    -clip c ((x-m)/s)/s = AE4Huber.score m (1/s^2) (c/s) x := by
  rw [neg_clip hc,AE4Huber.score]
  unfold clip
  rw [← max_div_div_right hs.le, ← min_div_div_right hs.le, neg_div]
  congr 3 <;> ring

private theorem free_ae {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ logLikelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (L x) D p → IsMaxOn (L x) D q → p = q := by
  dsimp only
  let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
  let U := D ×ˢ (univ : Set ℝ)
  let f (z : (ℝ × ℝ × ℝ) × ℝ) := -rho z.1.1 ((z.2-z.1.2.1)/z.1.2.2)
  let d (z : (ℝ × ℝ × ℝ) × ℝ) := -clip z.1.1 ((z.2-z.1.2.1)/z.1.2.2)/z.1.2.2
  let C (p : ℝ × ℝ × ℝ) := -log (p.2.2*normalizer p.1)
  have hf₀ : Continuous (fun z : (ℝ × ℝ × ℝ) × ℝ ↦ z.2-z.1.2.1) := by fun_prop
  have hs₀ : Continuous (fun z : (ℝ × ℝ × ℝ) × ℝ ↦ z.1.2.2) := by fun_prop
  have hs₁ (z : (ℝ × ℝ × ℝ) × ℝ) (hz : z ∈ U) : 0 < z.1.2.2 := hz.1.2.2
  have hz := hf₀.continuousOn.div hs₀.continuousOn (fun z hz ↦ (hs₁ z hz).ne')
  have hc : ContinuousOn (fun z : (ℝ × ℝ × ℝ) × ℝ ↦ z.1.1) U :=
    (continuous_fst.comp continuous_fst).continuousOn
  have hclip := hc.neg.sup (hc.inf hz)
  have hf : ContinuousOn f U := ((hclip.mul hz).sub ((hclip.pow 2).div_const 2)).neg
  have hd : ContinuousOn d U := hclip.neg.div hs₀.continuousOn (fun z hz ↦ (hs₁ z hz).ne')
  have hC : ContinuousOn (fun z : (ℝ × ℝ × ℝ) × ℝ ↦ C z.1) U :=
    ((hs₀.continuousOn.mul (normalizer_continuous.comp hc (fun _ hz ↦ hz.1.1))).log
      (fun z hz ↦ (mul_pos (hs₁ z hz) (normalizer_positive hz.1.1)).ne')).neg
  have hfd (p : ℝ × ℝ × ℝ) (t : ℝ) (ht : (p,t) ∈ U) :
      HasDerivAt (fun v ↦ f (p,v)) (d (p,t)) t := by
    have hh := ((rho_derivative (show 0 < p.1 from ht.1.1).le ((t-p.2.1)/p.2.2)).comp t
      (((hasDerivAt_id t).sub_const p.2.1).div_const p.2.2)).neg
    convert hh using 1
    · rfl
    · dsimp [d]; ring
  have hN := AE6Counts.expanded_card_pos hw hn
  let L (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :=
    logLikelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
  have htransfer (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :
      AE3WeightedChart.likelihood f C w p x = L x p := by
    dsimp only [L]
    rw [expanded_likelihood, AE3WeightedChart.likelihood, AE1Huber.logLik]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [C,f]
    ring
  have hmax (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x p ↔
        p ∈ D ∧ IsMaxOn (L x) D p := by
    constructor
    · intro hp
      exact ⟨(hp.1 ⟨0,hn⟩).1,fun q hq ↦ by
        change L x q ≤ L x p
        simpa only [htransfer] using hp.2 q (fun _ ↦ ⟨hq,mem_univ _⟩)⟩
    · rintro ⟨hp,hm⟩
      refine ⟨fun _ ↦ ⟨hp,mem_univ _⟩,fun q hq ↦ ?_⟩
      rw [htransfer,htransfer]
      exact hm (hq ⟨0,hn⟩).1
  have hscale {s : ℝ} (hs : 0 < s) (m v : ℝ) :
      |(1/s^2)*(m-v)| = |v-m|/s/s := by
    rw [abs_mul,abs_sub_comm m v,abs_div,abs_one,abs_of_pos (by positivity : 0 < s^2)]
    ring
  have hp' (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) (hp : p ∈ D) (hm : IsMaxOn (L x) D p) :
      (∃ i j, x i ≠ x j ∧ |x i-p.2.1| < p.1*p.2.2 ∧ |x j-p.2.1| < p.1*p.2.2) ∧
      (∃ i, p.1*p.2.2 < |x i-p.2.1|) := by
    let Y := AE5Lomax.expanded w x
    obtain ⟨i,j,hij,hi,hj⟩ := free_core hN Y hp hm
    obtain ⟨k,hk⟩ := strict_tail hN Y p.2.1 hp.2.2 hp.1
      (fun c hc ↦ hm (show (c,p.2.1,p.2.2) ∈ D from ⟨hc,mem_univ _,hp.2.2⟩))
    rw [abs_div,abs_of_pos hp.2.2] at hk
    exact ⟨⟨_,_,hij,hi,hj⟩,⟨_,(lt_div_iff₀ hp.2.2).mp hk⟩⟩
  have hsep (x : Fin n → ℝ) (p q : ℝ × ℝ × ℝ)
      (hp : UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x p)
      (hq : UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f C w) x q)
      (he : ∀ i, d (p,x i) = d (q,x i)) : p = q := by
    obtain ⟨hp,hmP⟩ := (hmax x p).mp hp
    obtain ⟨hq,hmQ⟩ := (hmax x q).mp hq
    obtain ⟨⟨i,j,hij,hi,hj⟩,⟨k,hk⟩⟩ := hp' x p hp hmP
    obtain ⟨_,l,hl⟩ := hp' x q hq hmQ
    have hcP : 0 < p.1 := hp.1
    have hcQ : 0 < q.1 := hq.1
    have hsP : 0 < p.2.2 := hp.2.2
    have hsQ : 0 < q.2.2 := hq.2.2
    have hStrict {s c r : ℝ} (hs : 0 < s) (hr : r < c*s) : r/s/s < c/s :=
      div_lt_div_of_pos_right ((div_lt_iff₀ hs).mpr hr) hs
    have hTail {s c r : ℝ} (hs : 0 < s) (hr : c*s < r) : c/s ≤ r/s/s :=
      div_le_div_of_nonneg_right ((le_div_iff₀ hs).mpr hr.le) hs.le
    have h0 (i : Fin n) := spatial_eq hcP hsP (x i) p.2.1
    have h1 (i : Fin n) := spatial_eq hcQ hsQ (x i) q.2.1
    have H := AE4Huber.parameters_eq_of_scores (x := x)
      (show 0 < 1/p.2.2^2 by positivity) (div_pos hcP hsP) (div_pos hcQ hsQ)
      ⟨k, by rw [hscale hsP]; exact hTail hsP hk⟩
      ⟨l, by rw [hscale hsQ]; exact hTail hsQ hl⟩
      hij (by rw [hscale hsP]; exact hStrict hsP hi) (by rw [hscale hsP]; exact hStrict hsP hj)
      (fun i ↦ (h0 i).symm.trans ((he i).trans (h1 i)))
    obtain ⟨hm,hB,hK⟩ := H
    have he₂ : p.2.2 = q.2.2 := by
      have hpow : p.2.2^2 = q.2.2^2 := inv_injective (by simpa only [one_div] using hB)
      rcases lt_trichotomy p.2.2 q.2.2 with h | h | h
      · exact False.elim ((pow_lt_pow_left₀ h hsP.le (by decide : (2 : ℕ) ≠ 0)).ne hpow)
      · exact h
      · exact False.elim ((pow_lt_pow_left₀ h hsQ.le (by decide : (2 : ℕ) ≠ 0)).ne hpow.symm)
    rw [← he₂] at hK
    exact Prod.ext ((div_left_inj₀ hsP.ne').mp hK) (Prod.ext hm he₂)
  have hgood := AE3WeightedChart.ae_winning_class (U := U)
    ((isOpen_Ioi.prod (isOpen_univ.prod isOpen_Ioi)).prod isOpen_univ)
    hf hd hC hfd w hw id (fun _ ↦ True) (Eventually.of_forall (fun x _ ↦ hsep x))
  filter_upwards [hgood] with x hh p hp q hq hmP hmQ
  exact hh trivial p q ((hmax x p).mpr ⟨hp,hmP⟩) ((hmax x q).mpr ⟨hq,hmQ⟩)

private theorem strict_core_location {n : ℕ} {c s m : ℝ} (hc : 0 < c) (hs : 0 < s)
    (x : Fin n → ℝ) {i : Fin n} (hi : |(x i-m)/s| < c)
    (hm : m ∈ Huber.locationMaximizers c x s) :
    Huber.locationMaximizers c x s = {m} := by
  have hclip {a b : ℝ} (hab : a < b) (hcore : |a| < c ∨ |b| < c) : clip c a < clip c b := by
    rcases hcore with ha | hb
    · obtain ⟨hlo,hhi⟩ := abs_lt.mp ha
      unfold clip
      rw [min_eq_right hhi.le,max_eq_right hlo.le]
      exact (lt_min hhi hab).trans_le (le_max_right _ _)
    · obtain ⟨hlo,hhi⟩ := abs_lt.mp hb
      unfold clip
      rw [min_eq_right hhi.le,max_eq_right hlo.le]
      exact max_lt hlo ((min_le_right _ _).trans_lt hab)
  have cmp {a b : ℝ} (hab : a < b) (hcore : a = m ∨ b = m) :
      Huber.locationScore c x s b < Huber.locationScore c x s a := by
    unfold Huber.locationScore
    apply Finset.sum_lt_sum
    · intro j _
      exact max_le_max le_rfl (min_le_min le_rfl (div_le_div_of_nonneg_right
        (sub_le_sub_left hab.le _) hs.le))
    · refine ⟨i,Finset.mem_univ _,hclip (div_lt_div_of_pos_right (sub_lt_sub_left hab _) hs) ?_⟩
      rcases hcore with rfl | rfl
      · exact Or.inr hi
      · exact Or.inl hi
  ext u
  change u ∈ Huber.locationMaximizers c x s ↔ u = m
  constructor
  · intro hu
    have hm' := (Huber.mem_locationMaximizers_iff hc hs x m).mp hm
    have hu' := (Huber.mem_locationMaximizers_iff hc hs x u).mp hu
    rcases lt_trichotomy u m with h | h | h
    · exact False.elim (by simpa only [hm',hu',lt_self_iff_false] using cmp h (Or.inr rfl))
    · exact h
    · exact False.elim (by simpa only [hm',hu',lt_self_iff_false] using cmp h (Or.inl rfl))
  · rintro rfl
    exact hm

private theorem cutoff_joint_geometry {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ Ioi (0 : ℝ) ×ˢ LocationScale.domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2)
      (Ioi 0 ×ˢ LocationScale.domain) p) :
    {q ∈ LocationScale.domain | IsMaxOn (fun r : ℝ × ℝ ↦ logLikelihood x p.1 r.1 r.2)
      LocationScale.domain q} = {p.2} := by
  have hc : 0 < p.1 := hp.1
  have h (q : ℝ × ℝ) (hq : q ∈ LocationScale.domain) :
      logLikelihood x p.1 q.1 q.2 =
        Huber.logLik p.1 x q - n*log (normalizer p.1) := by
    have hs : 0 < q.2 := hq.2
    obtain ⟨m,s⟩ := q
    unfold logLikelihood Huber.logLik LocationScale.logLik
    have he (j : Fin n) : -log (s*normalizer p.1) - rho p.1 ((x j-m)/s) =
        (-log s - rho p.1 ((x j-m)/s)) - log (normalizer p.1) := by
      rw [log_mul hs.ne' (normalizer_positive hc).ne']
      ring
    dsimp only [Prod.fst,Prod.snd]
    rw [Finset.sum_congr rfl (fun j _ ↦ he j),Finset.sum_sub_distrib]
    simp [nsmul_eq_mul]
  have heq : {q ∈ LocationScale.domain |
      IsMaxOn (fun r : ℝ × ℝ ↦ logLikelihood x p.1 r.1 r.2) LocationScale.domain q} =
      Huber.jointMaximizers p.1 x := by
    ext q
    refine and_congr_right fun hq ↦ ?_
    constructor
    · intro hm r hr
      have he := hm hr
      change logLikelihood x p.1 r.1 r.2 ≤ logLikelihood x p.1 q.1 q.2 at he
      change Huber.logLik p.1 x r ≤ Huber.logLik p.1 x q
      simpa only [h _ hr,h _ hq,sub_le_sub_iff_right] using he
    · intro hm r hr
      change logLikelihood x p.1 r.1 r.2 ≤ logLikelihood x p.1 q.1 q.2
      rw [h _ hr,h _ hq,sub_le_sub_iff_right]
      exact hm hr
  have hj : p.2 ∈ Huber.jointMaximizers p.1 x := by
    rw [← heq]
    refine ⟨hp.2,fun q hq ↦ ?_⟩
    exact hm (show (p.1,q) ∈ Ioi (0 : ℝ) ×ˢ LocationScale.domain from ⟨hc,hq⟩)
  obtain ⟨i,j,hij,hi,hj'⟩ := free_core hn x hp hm
  have hi' : |(x i-p.2.1)/p.2.2| < p.1 := by
    rw [abs_div,abs_of_pos hp.2.2,div_lt_iff₀ hp.2.2]
    exact hi
  have hm' : p.2.1 ∈ Huber.locationMaximizers p.1 x p.2.2 := by
    have h := hj
    rw [Huber.joint_eq_product hn hc hj] at h
    exact h.1
  rw [heq,Huber.joint_eq_product hn hc hj,strict_core_location hc hp.2.2 x hi' hm',
    singleton_prod_singleton] <;> rfl

/-- With location and scale free, finite winners have two distinct strict
core levels and a strict tail, and their fixed-cutoff slice is a singleton. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let hN := AE6Counts.expanded_card_pos hw hn
    let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ logLikelihood (X x) p.1 p.2.1 p.2.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let B := fun x ↦ max (Normal.logLik (X x) (Normal.mean (X x)) (Normal.sd (X x) (Normal.mean (X x))))
      (Laplace.logLik (X x) (Laplace.lowerMedian (X x) hN)
        (Laplace.meanAbsDev (X x) (Laplace.lowerMedian (X x) hN)))
    (∀ x, ((∃ p, M x p) ↔
      (∃ i j, x i ≠ x j) ∧ ∃ c > 0, ∃ m s : ℝ, 0 < s ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood (X x) c q.1 q.2) LocationScale.domain (m,s) ∧
        HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood (X x) t q.1 q.2) ''
          LocationScale.domain)) 0 c ∧ B x ≤ L x (c,m,s)) ∧
      ((¬ ∃ p, M x p) ↔
        ((¬ ∃ i j, x i ≠ x j) ∧ ¬ BddAbove (L x '' D)) ∨
        ((∃ i j, x i ≠ x j) ∧ (∀ p ∈ D, L x p < B x) ∧ IsLUB (L x '' D) (B x))) ∧
      (∀ p, M x p →
        (∃ i j, x i ≠ x j ∧ |x i-p.2.1| < p.1*p.2.2 ∧ |x j-p.2.1| < p.1*p.2.2) ∧
        (∃ i, p.1*p.2.2 < |x i-p.2.1|) ∧
        {q ∈ LocationScale.domain | IsMaxOn (fun r : ℝ × ℝ ↦ logLikelihood (X x) p.1 r.1 r.2)
          LocationScale.domain q} = {p.2})) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q) := by
  dsimp only
  have hN := AE6Counts.expanded_card_pos hw hn
  constructor
  · intro x
    let Y := AE5Lomax.expanded w x
    have h := RBHuber.all_free_comparison hN Y
    dsimp only at h
    rw [AE6Counts.nonconstant_expanded_iff hw x] at h
    refine ⟨h.1,h.2,?_⟩
    intro p hp
    obtain ⟨i,j,hij,hi,hj⟩ := free_core hN Y hp.1 hp.2
    obtain ⟨k,hk⟩ := strict_tail hN Y p.2.1 hp.1.2.2 hp.1.1
      (fun t ht ↦ hp.2 (show (t,p.2.1,p.2.2) ∈ Ioi (0 : ℝ) ×ˢ LocationScale.domain
        from ⟨ht,mem_univ _,hp.1.2.2⟩))
    rw [abs_div,abs_of_pos hp.1.2.2] at hk
    exact ⟨⟨_,_,hij,hi,hj⟩,⟨_,(lt_div_iff₀ hp.1.2.2).mp hk⟩,cutoff_joint_geometry hN Y hp.1 hp.2⟩
  · filter_upwards [free_ae w hw hn] with x hx p q hp hq
    exact hx p hp.1 q hq.1 hp.2 hq.2

end UnivariateML.AE13Huber

end
