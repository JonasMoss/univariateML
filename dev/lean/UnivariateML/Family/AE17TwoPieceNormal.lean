module

public import UnivariateML.Generic.AE3WeightedChart
public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.TP3NormalMean
public import UnivariateML.Family.TP3NormalMoments
public import UnivariateML.Family.TP3NormalSd
import Mathlib.Tactic

-- Unfold the public likelihood charts without naming implementation helpers.
import all UnivariateML.Family.SG3MeanShape
import all UnivariateML.Family.SG3FixedMoments

set_option linter.style.header false

/-!
# Almost-everywhere uniqueness for the two-piece normal

In join `c` and side scales `a, b > 0` the score of one observation is
`-(x - c) / a²` left of the join and `-(x - c) / b²` right of it, which is
jointly continuous. Two charts of equal height whose scores agree at three
distinct levels coincide. Hence, on every fixed positive-count stratum, almost
every sample with at least three distinct levels has at most one global
maximizer. This holds with all parameters free and with the mean, the mean
and sd, or the sd held, for the likelihoods and domains of
`TwoPiece2Normal.allFree_maximizers`, `TP3NormalMean.criterion_maximizers`,
`TP3NormalMoments.maximizers` and `TP3NormalSd.criterion_maximizers`.
Observations joining the two pieces need no separate treatment.
-/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE17TwoPieceNormal

noncomputable section

variable {n : ℕ}

/-- The distinct-level part of one log density in the chart `(c, a, b)`. -/
def kernel (p : ℝ × ℝ × ℝ) (t : ℝ) : ℝ :=
  -((max (p.1 - t) 0) ^ 2 / (2 * p.2.1 ^ 2) + (max (t - p.1) 0) ^ 2 / (2 * p.2.2 ^ 2))

/-- The score of one observation in the chart `(c, a, b)`. -/
def score (p : ℝ × ℝ × ℝ) (t : ℝ) : ℝ :=
  max (p.1 - t) 0 / p.2.1 ^ 2 - max (t - p.1) 0 / p.2.2 ^ 2

/-- Weighted log likelihood in join and side scales, without constants. -/
def chartLogLik (w : Fin n → ℕ) (p : ℝ × ℝ × ℝ) (x : Fin n → ℝ) : ℝ :=
  ∑ i, (w i : ℝ) * (-log (p.2.1 + p.2.2) + kernel p (x i))

private theorem hasDerivAt_posSq (r : ℝ) :
    HasDerivAt (fun s : ℝ ↦ (max s 0) ^ 2) (2 * max r 0) r := by
  rcases lt_trichotomy r 0 with h | rfl | h
  · rw [max_eq_right h.le, mul_zero]
    apply (hasDerivAt_const r (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds h] with s hs
    rw [max_eq_right (le_of_lt hs)]
    norm_num
  · rw [hasDerivAt_iff_isLittleO_nhds_zero]
    simp only [max_self, mul_zero, zero_add, smul_zero, sub_zero, ne_eq, OfNat.ofNat_ne_zero,
      not_false_eq_true, zero_pow]
    refine Asymptotics.IsBigO.trans_isLittleO (Asymptotics.IsBigO.of_bound 1 ?_)
      (Asymptotics.isLittleO_pow_id (𝕜 := ℝ) one_lt_two)
    filter_upwards with s
    rw [one_mul, norm_pow, norm_pow]
    apply pow_le_pow_left₀ (norm_nonneg _)
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (le_max_right s 0)]
    exact max_le (le_abs_self s) (abs_nonneg s)
  · rw [max_eq_left h.le]
    have hh : HasDerivAt (fun s : ℝ ↦ s ^ 2) (2 * r) r := by
      simpa using (hasDerivAt_id r).fun_pow 2
    apply hh.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds h] with s hs
    rw [max_eq_left (le_of_lt hs)]

private theorem kernel_deriv {p : ℝ × ℝ × ℝ} (ha : 0 < p.2.1) (hb : 0 < p.2.2) (t : ℝ) :
    HasDerivAt (kernel p) (score p t) t := by
  have h₁ := ((hasDerivAt_posSq (p.1 - t)).comp t
    ((hasDerivAt_id t).const_sub p.1)).div_const (2 * p.2.1 ^ 2)
  have h₂ := ((hasDerivAt_posSq (t - p.1)).comp t
    ((hasDerivAt_id t).sub_const p.1)).div_const (2 * p.2.2 ^ 2)
  have h : HasDerivAt (kernel p) _ t := (h₁.add h₂).neg
  refine h.congr_deriv ?_
  unfold score
  field_simp
  ring

private theorem score_left {c a b t : ℝ} (h : t ≤ c) : score (c, a, b) t = (c - t) / a ^ 2 := by
  simp only [score]
  rw [max_eq_left (sub_nonneg.mpr h), max_eq_right (sub_nonpos.mpr h), zero_div, sub_zero]

private theorem score_right {c a b t : ℝ} (h : c ≤ t) :
    score (c, a, b) t = -((t - c) / b ^ 2) := by
  simp only [score]
  rw [max_eq_right (sub_nonpos.mpr h), max_eq_left (sub_nonneg.mpr h), zero_div, zero_sub]

/-- Different joins agree at no level between them and at most one on each side. -/
private theorem join_eq {p q : ℝ × ℝ × ℝ} (hpa : 0 < p.2.1) (hpb : 0 < p.2.2)
    (hqa : 0 < q.2.1) (hqb : 0 < q.2.2) {r s t : ℝ} (hrs : r < s) (hst : s < t)
    (hr : score p r = score q r) (hs : score p s = score q s) (ht : score p t = score q t) :
    ¬ p.1 < q.1 := by
  intro hc
  obtain ⟨c, a, b⟩ := p
  obtain ⟨d, a', b'⟩ := q
  dsimp only at hpa hpb hqa hqb hc
  have hside (z : ℝ) (hz : score (c, a, b) z = score (d, a', b') z) : z < c ∨ d < z := by
    by_contra! h
    rw [score_right h.1, score_left h.2] at hz
    have h₁ : 0 ≤ (z - c) / b ^ 2 := div_nonneg (sub_nonneg.mpr h.1) (by positivity)
    have h₂ : 0 ≤ (d - z) / a' ^ 2 := div_nonneg (sub_nonneg.mpr h.2) (by positivity)
    have h₃ : (z - c) / b ^ 2 = 0 := by linarith
    have h₄ : (d - z) / a' ^ 2 = 0 := by linarith
    have h₅ := (div_eq_zero_iff.mp h₃).resolve_right (by positivity)
    have h₆ := (div_eq_zero_iff.mp h₄).resolve_right (by positivity)
    linarith
  have hleft (z : ℝ) (h : z < c) (hz : score (c, a, b) z = score (d, a', b') z) :
      (c - z) * a' ^ 2 = (d - z) * a ^ 2 := by
    rwa [score_left h.le, score_left (h.trans hc).le,
      div_eq_div_iff (by positivity) (by positivity)] at hz
  have hright (z : ℝ) (h : d < z) (hz : score (c, a, b) z = score (d, a', b') z) :
      (z - c) * b' ^ 2 = (z - d) * b ^ 2 := by
    rwa [score_right (hc.trans h).le, score_right h.le, neg_inj,
      div_eq_div_iff (by positivity) (by positivity)] at hz
  have two_left (y z : ℝ) (hyz : y < z) (hz : z < c)
      (h₁ : score (c, a, b) y = score (d, a', b') y)
      (h₂ : score (c, a, b) z = score (d, a', b') z) : False := by
    have e₁ := hleft y (hyz.trans hz) h₁
    have e₂ := hleft z hz h₂
    have e : (z - y) * (a' ^ 2 - a ^ 2) = 0 := by linear_combination e₁ - e₂
    have e' := (mul_eq_zero.mp e).resolve_left (sub_pos.mpr hyz).ne'
    have : (d - c) * a ^ 2 = 0 := by linear_combination (c - z) * e' - e₂
    exact (mul_pos (sub_pos.mpr hc) (by positivity : 0 < a ^ 2)).ne' this
  have two_right (y z : ℝ) (hyz : y < z) (hy : d < y)
      (h₁ : score (c, a, b) y = score (d, a', b') y)
      (h₂ : score (c, a, b) z = score (d, a', b') z) : False := by
    have e₁ := hright y hy h₁
    have e₂ := hright z (hy.trans hyz) h₂
    have e : (z - y) * (b' ^ 2 - b ^ 2) = 0 := by linear_combination e₂ - e₁
    have e' := (mul_eq_zero.mp e).resolve_left (sub_pos.mpr hyz).ne'
    have : (d - c) * b ^ 2 = 0 := by linear_combination e₁ - (y - c) * e'
    exact (mul_pos (sub_pos.mpr hc) (by positivity : 0 < b ^ 2)).ne' this
  rcases hside s hs with h | h
  · exact two_left r s hrs h hr hs
  · exact two_right s t hst h hs ht

/-- Three distinct levels contain an increasing triple. -/
private theorem exists_triple {x : Fin n → ℝ} (h : 3 ≤ (Finset.univ.image x).card) :
    ∃ i j k, x i < x j ∧ x j < x k := by
  classical
  obtain ⟨a, ha, b, hb, c, hc, hab, hac, hbc⟩ := Finset.two_lt_card.mp h
  simp only [Finset.mem_image, Finset.mem_univ, true_and] at ha hb hc
  obtain ⟨i, rfl⟩ := ha
  obtain ⟨j, rfl⟩ := hb
  obtain ⟨k, rfl⟩ := hc
  rcases lt_or_gt_of_ne hab with h₁ | h₁ <;> rcases lt_or_gt_of_ne hac with h₂ | h₂ <;>
    rcases lt_or_gt_of_ne hbc with h₃ | h₃
  · exact ⟨i, j, k, h₁, h₃⟩
  · exact ⟨i, k, j, h₂, h₃⟩
  · exact ⟨i, j, k, h₁, h₃⟩
  · exact ⟨k, i, j, h₂, h₁⟩
  · exact ⟨j, i, k, h₁, h₂⟩
  · exact ⟨j, k, i, by linarith, by linarith⟩
  · exact ⟨j, k, i, h₃, h₂⟩
  · exact ⟨k, j, i, h₃, h₁⟩

/-- Charts of equal height whose scores agree at all levels of a sample with
three distinct levels are equal. If the join and one side scale coincide and no
level lies strictly on the other side, the normalizer separates the heights. -/
theorem separates {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) {x : Fin n → ℝ}
    (hx : 3 ≤ (Finset.univ.image x).card) {p q : ℝ × ℝ × ℝ}
    (hp : 0 < p.2.1 ∧ 0 < p.2.2) (hq : 0 < q.2.1 ∧ 0 < q.2.2)
    (hv : chartLogLik w p x = chartLogLik w q x)
    (hs : ∀ i, score p (x i) = score q (x i)) : p = q := by
  obtain ⟨i, j, k, hij, hjk⟩ := exists_triple hx
  have hc : p.1 = q.1 := le_antisymm
    (not_lt.mp (join_eq hq.1 hq.2 hp.1 hp.2 hij hjk (hs i).symm (hs j).symm (hs k).symm))
    (not_lt.mp (join_eq hp.1 hp.2 hq.1 hq.2 hij hjk (hs i) (hs j) (hs k)))
  obtain ⟨c, a, b⟩ := p
  obtain ⟨d, a', b'⟩ := q
  dsimp only at hp hq hc
  subst hc
  obtain ⟨ha, hb⟩ := hp
  obtain ⟨ha', hb'⟩ := hq
  have hleft (z : ℝ) (h : z < c) (hz : score (c, a, b) z = score (c, a', b') z) : a = a' := by
    rw [score_left h.le, score_left h.le, div_eq_div_iff (by positivity) (by positivity)] at hz
    exact ((sq_eq_sq₀ ha'.le ha.le).mp (mul_left_cancel₀ (sub_pos.mpr h).ne' hz)).symm
  have hright (z : ℝ) (h : c < z) (hz : score (c, a, b) z = score (c, a', b') z) : b = b' := by
    rw [score_right h.le, score_right h.le, neg_inj,
      div_eq_div_iff (by positivity) (by positivity)] at hz
    exact ((sq_eq_sq₀ hb'.le hb.le).mp (mul_left_cancel₀ (sub_pos.mpr h).ne' hz)).symm
  have hW : (0 : ℝ) < ∑ i, (w i : ℝ) :=
    Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i) ⟨i, Finset.mem_univ i⟩
  have hnorm (hk : ∀ l, kernel (c, a, b) (x l) = kernel (c, a', b') (x l)) : a + b = a' + b' := by
    unfold chartLogLik at hv
    simp only [hk, mul_add, Finset.sum_add_distrib, ← Finset.sum_mul, add_left_inj] at hv
    exact log_injOn_pos (add_pos ha hb) (add_pos ha' hb')
      (neg_injective (mul_left_cancel₀ hW.ne' hv))
  by_cases hl : ∃ l, x l < c
  · obtain ⟨l, hl⟩ := hl
    obtain rfl := hleft _ hl (hs l)
    by_cases hr : ∃ r, c < x r
    · obtain ⟨r, hr⟩ := hr
      rw [hright _ hr (hs r)]
    · push Not at hr
      have h := hnorm (fun l ↦ by simp only [kernel, max_eq_right (sub_nonpos.mpr (hr l)),
        ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, zero_div])
      rw [add_left_cancel h]
  · push Not at hl
    obtain rfl := hright _ ((hl i).trans_lt hij) (hs j)
    have h := hnorm (fun l ↦ by simp only [kernel, max_eq_right (sub_nonpos.mpr (hl l)),
      ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, zero_div])
    rw [add_right_cancel h]

/-- Almost-everywhere uniqueness for any injective continuous chart into join
and side scales. Every objective ordered like the chart likelihood is allowed. -/
theorem ae_unique {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D) {φ : P → ℝ × ℝ × ℝ}
    (hφ : ContinuousOn φ D) (hpos : ∀ p ∈ D, 0 < (φ p).2.1 ∧ 0 < (φ p).2.2)
    (hinj : InjOn φ D) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (F : (Fin n → ℝ) → P → ℝ)
    (hF : ∀ x, ∀ p ∈ D, ∀ q ∈ D,
      (F x p ≤ F x q ↔ chartLogLik w (φ p) x ≤ chartLogLik w (φ q) x)) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      (∀ p ∈ D, ∀ q ∈ D, IsMaxOn (F x) D p → IsMaxOn (F x) D q → p = q) ∧
      ((∃ p ∈ D, IsMaxOn (F x) D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn (F x) D p) := by
  have hfst : ContinuousOn (fun z : P × ℝ ↦ φ z.1) (D ×ˢ univ) :=
    hφ.comp continuousOn_fst (fun _ hz ↦ hz.1)
  have hC := hfst.fst
  have hA := hfst.snd.fst
  have hB := hfst.snd.snd
  have hT : ContinuousOn (fun z : P × ℝ ↦ z.2) (D ×ˢ univ) := continuousOn_snd
  have hA₀ (z : P × ℝ) (hz : z ∈ D ×ˢ (univ : Set ℝ)) : (φ z.1).2.1 ≠ 0 :=
    (hpos _ hz.1).1.ne'
  have hB₀ (z : P × ℝ) (hz : z ∈ D ×ˢ (univ : Set ℝ)) : (φ z.1).2.2 ≠ 0 :=
    (hpos _ hz.1).2.ne'
  have hL := (hC.sub hT).sup (continuousOn_const (c := (0 : ℝ)))
  have hR := (hT.sub hC).sup (continuousOn_const (c := (0 : ℝ)))
  have h := AE3WeightedChart.ae_winning_class (n := n) (hD.prod isOpen_univ)
    (f := fun z ↦ kernel (φ z.1) z.2) (d := fun z ↦ score (φ z.1) z.2)
    (c := fun p ↦ -log ((φ p).2.1 + (φ p).2.2))
    (((hL.pow 2).div (continuousOn_const.mul (hA.pow 2))
        (fun z hz ↦ mul_ne_zero two_ne_zero (pow_ne_zero 2 (hA₀ z hz)))).add
      ((hR.pow 2).div (continuousOn_const.mul (hB.pow 2))
        (fun z hz ↦ mul_ne_zero two_ne_zero (pow_ne_zero 2 (hB₀ z hz))))).neg
    ((hL.div (hA.pow 2) (fun z hz ↦ pow_ne_zero 2 (hA₀ z hz))).sub
      (hR.div (hB.pow 2) (fun z hz ↦ pow_ne_zero 2 (hB₀ z hz))))
    ((hA.add hB).log (fun z hz ↦ (add_pos (hpos _ hz.1).1 (hpos _ hz.1).2).ne')).neg
    (fun p t hz ↦ kernel_deriv (hpos p hz.1).1 (hpos p hz.1).2 t) w hw φ
    (fun x ↦ 3 ≤ (Finset.univ.image x).card)
    (Filter.Eventually.of_forall fun x hx p q hp hq hs ↦ by
      obtain ⟨i, -⟩ := exists_triple hx
      exact separates hw hx (hpos p (hp.1 i).1) (hpos q (hq.1 i).1)
        (le_antisymm (hq.2 p hp.1) (hp.2 q hq.1)) hs)
  filter_upwards [h] with x hx hcard
  obtain ⟨i, -⟩ := exists_triple hcard
  have winner {p : P} (hp : p ∈ D) (hm : IsMaxOn (F x) D p) :
      UniqueAE.Winner (AE3WeightedChart.domain (D ×ˢ univ))
        (AE3WeightedChart.likelihood (fun z ↦ kernel (φ z.1) z.2)
          (fun p ↦ -log ((φ p).2.1 + (φ p).2.2)) w) x p :=
    ⟨fun _ ↦ ⟨hp, mem_univ _⟩, fun q hq ↦ (hF x q (hq i).1 p hp).mp (hm (hq i).1)⟩
  have huniq : ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (F x) D p → IsMaxOn (F x) D q → p = q :=
    fun p hp q hq hmp hmq ↦ hinj hp hq (hx hcard p q (winner hp hmp) (winner hq hmq))
  refine ⟨huniq, ?_, fun ⟨p, hp, _⟩ ↦ ⟨p, hp⟩⟩
  rintro ⟨p, hp, hm⟩
  exact ⟨p, ⟨hp, hm⟩, fun q hq ↦ huniq q hq.1 p hp hq.2 hm⟩

private theorem sum_expanded (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE5Lomax.expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _ (fun j ↦ by simp [AE5Lomax.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

/-- Number of observations on the stratum. -/
private def total (w : Fin n → ℕ) : ℕ := Fintype.card (Σ i, Fin (w i))

private theorem total_eq (w : Fin n → ℕ) : (total w : ℝ) = ∑ i, (w i : ℝ) := by
  simp [total]

private theorem chartLogLik_eq (w : Fin n → ℕ) (p : ℝ × ℝ × ℝ) (x : Fin n → ℝ) :
    chartLogLik w p x = -(total w * log (p.2.1 + p.2.2)) +
      ∑ j, kernel p (AE5Lomax.expanded w x j) := by
  rw [sum_expanded, total_eq, chartLogLik]
  simp only [mul_add, Finset.sum_add_distrib, Finset.sum_mul, mul_neg, Finset.sum_neg_distrib]

/-- The repository likelihood in side scales is the chart likelihood up to a constant. -/
private theorem logLik_eq (w : Fin n → ℕ) (x : Fin n → ℝ) {c a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    TwoPieceNormal.logLik (AE5Lomax.expanded w x) c a b =
      chartLogLik w (c, a, b) x + total w * log TwoPieceNormal.halfMean := by
  have hm : TwoPieceNormal.halfMean ≠ 0 := (sqrt_pos.2 (div_pos two_pos pi_pos)).ne'
  have hk (t : ℝ) : kernel (c, a, b) t = -((t - c) ^ 2 / (2 * (if t < c then a else b) ^ 2)) := by
    unfold kernel
    by_cases h : t < c
    · rw [ite_eq_left h, max_eq_left (sub_pos.mpr h).le, max_eq_right (sub_neg.mpr h).le]
      ring
    · rw [ite_eq_right h, max_eq_right (sub_nonpos.mpr (not_lt.mp h)),
        max_eq_left (sub_nonneg.mpr (not_lt.mp h))]
      ring
  rw [chartLogLik_eq]
  unfold TwoPieceNormal.logLik
  simp only [hk, Finset.sum_neg_distrib]
  rw [log_div hm (add_pos ha hb).ne']
  change (total w : ℝ) * _ - _ = _
  ring

/-- Join and side scales at inverse total width `u` and signed skew `z`. -/
private def sideChart (c u z : ℝ) : ℝ × ℝ × ℝ :=
  (c, (1 - z) / (2 * √2 * u), (1 + z) / (2 * √2 * u))

private theorem sideChart_pos {c u z : ℝ} (hu : 0 < u) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    0 < (sideChart c u z).2.1 ∧ 0 < (sideChart c u z).2.2 := by
  have h : 0 < 2 * √2 * u := by positivity
  exact ⟨div_pos (by linarith [hz.2]) h, div_pos (by linarith [hz.1]) h⟩

private theorem sideChart_inj {c u z c' u' z' : ℝ} (hu : 0 < u) (hu' : 0 < u')
    (h : sideChart c u z = sideChart c' u' z') : c = c' ∧ u = u' ∧ z = z' := by
  obtain ⟨hc, h₁, h₂⟩ : c = c' ∧ (1 - z) / (2 * √2 * u) = (1 - z') / (2 * √2 * u') ∧
      (1 + z) / (2 * √2 * u) = (1 + z') / (2 * √2 * u') := by
    simpa only [sideChart, Prod.mk.injEq] using h
  have hk : 0 < 2 * √2 := by positivity
  rw [div_eq_div_iff (by positivity) (by positivity)] at h₁ h₂
  have e : 2 * √2 * 2 * (u' - u) = 0 := by linear_combination h₁ + h₂
  have hu₀ : u = u' :=
    (sub_eq_zero.mp ((mul_eq_zero.mp e).resolve_left (by positivity))).symm
  subst hu₀
  refine ⟨hc, rfl, ?_⟩
  linarith [mul_right_cancel₀ (by positivity : 2 * √2 * u ≠ 0) h₂]

/-- The product height at power two is an increasing function of the chart likelihood. -/
private theorem product_eq (w : Fin n → ℕ) (x : Fin n → ℝ) {c u z G : ℝ} (hu : 0 < u)
    (hG : 0 < G) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    (u / G) ^ total w * ∏ i : Fin (total w) × Bool, SG3HalfTrace.side 2
        ((if i.2 then 1 else -1) * ((AE5Lomax.expanded w x i.1 - c) * u))
        ((1 + (if i.2 then 1 else -1) * z) / 2) =
      exp (chartLogLik w (sideChart c u z) x - total w * log (√2 * G)) := by
  have h2 : (√2 : ℝ) ^ 2 = 2 := sq_sqrt (by norm_num)
  have hs2 : (0 : ℝ) < √2 := by positivity
  have hl : 0 < 1 - z := by linarith [hz.2]
  have hr : 0 < 1 + z := by linarith [hz.1]
  have hobs (t : ℝ) : SG3HalfTrace.side 2 (1 * ((t - c) * u)) ((1 + 1 * z) / 2) *
      SG3HalfTrace.side 2 (-1 * ((t - c) * u)) ((1 + -1 * z) / 2) =
      exp (kernel (sideChart c u z) t) := by
    have hm₁ : max (1 * ((t - c) * u)) 0 = u * max (t - c) 0 := by
      rw [mul_max_of_nonneg _ _ hu.le, mul_zero, one_mul, mul_comm]
    have hm₂ : max (-1 * ((t - c) * u)) 0 = u * max (c - t) 0 := by
      rw [mul_max_of_nonneg _ _ hu.le, mul_zero]
      congr 1
      ring
    unfold SG3HalfTrace.side
    rw [ite_eq_left (by linarith), ite_eq_left (by linarith), hm₁, hm₂, ← exp_add]
    congr 1
    simp only [kernel, sideChart, rpow_two]
    rw [show 1 + -1 * z = 1 - z by ring, show 1 + 1 * z = 1 + z by ring]
    have hl' := hl.ne'
    field_simp
    rw [h2]
    ring
  have hprod : ∏ i : Fin (total w) × Bool, SG3HalfTrace.side 2
        ((if i.2 then 1 else -1) * ((AE5Lomax.expanded w x i.1 - c) * u))
        ((1 + (if i.2 then 1 else -1) * z) / 2) =
      exp (∑ j, kernel (sideChart c u z) (AE5Lomax.expanded w x j)) := by
    rw [exp_sum, ← Finset.univ_product_univ, Finset.prod_product]
    apply Finset.prod_congr rfl
    intro i _
    rw [Fintype.prod_bool]
    simpa using hobs (AE5Lomax.expanded w x i)
  have hsum : (sideChart c u z).2.1 + (sideChart c u z).2.2 = 1 / (√2 * u) := by
    simp only [sideChart]
    field_simp
    ring
  rw [hprod, chartLogLik_eq, hsum, one_div, log_inv, log_mul hs2.ne' hu.ne',
    log_mul hs2.ne' hG.ne', ← exp_log (pow_pos (div_pos hu hG) (total w)), ← exp_add, log_pow,
    log_div hu.ne' hG.ne']
  congr 1
  ring

private theorem ordered {a b c : ℝ} : exp (a - c) ≤ exp (b - c) ↔ a ≤ b := by
  rw [exp_le_exp, sub_le_sub_iff_right]

/-- All parameters free: on every positive-count stratum, almost every sample with
at least three distinct levels has at most one two-piece normal maximizer, and
attainment is equivalent to unique attainment. `M` is the maximizer predicate of
`TwoPiece2Normal.allFree_maximizers`. -/
theorem allFree_ae_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let y := AE5Lomax.expanded w x
      let M := fun (c v s : ℝ) ↦ v ∈ Ioo 0 1 ∧ 0 < s ∧
        ∀ (d v' t : ℝ), v' ∈ Ioo 0 1 → 0 < t →
          TwoPieceNormal.heldSkew y v' (d, t) ≤ TwoPieceNormal.heldSkew y v (c, s)
      (∀ c v s c' v' s', M c v s → M c' v' s' → c = c' ∧ v = v' ∧ s = s') ∧
      ((∃ c v s, M c v s) ↔ ∃! p : ℝ × ℝ × ℝ, M p.1 p.2.1 p.2.2) := by
  let D : Set (ℝ × ℝ × ℝ) := univ ×ˢ Ioo 0 1 ×ˢ Ioi 0
  let φ : ℝ × ℝ × ℝ → ℝ × ℝ × ℝ := fun p ↦ (p.1, p.2.1 * p.2.2, (1 - p.2.1) * p.2.2)
  let F : (Fin n → ℝ) → ℝ × ℝ × ℝ → ℝ := fun x p ↦
    TwoPieceNormal.heldSkew (AE5Lomax.expanded w x) p.2.1 (p.1, p.2.2)
  have hpos (p) (hp : p ∈ D) : 0 < (φ p).2.1 ∧ 0 < (φ p).2.2 :=
    ⟨mul_pos hp.2.1.1 hp.2.2, mul_pos (sub_pos.mpr hp.2.1.2) hp.2.2⟩
  have hinj : InjOn φ D := by
    rintro ⟨c, v, s⟩ hp ⟨c', v', s'⟩ hq h
    obtain ⟨rfl, h₁, h₂⟩ : c = c' ∧ v * s = v' * s' ∧ (1 - v) * s = (1 - v') * s' := by
      simpa only [φ, Prod.mk.injEq] using h
    obtain rfl : s = s' := by linear_combination h₁ + h₂
    have hs : 0 < s := hp.2.2
    rw [mul_right_cancel₀ hs.ne' h₁]
  have hF (x : Fin n → ℝ) (p) (hp : p ∈ D) :
      F x p = chartLogLik w (φ p) x + total w * log TwoPieceNormal.halfMean :=
    logLik_eq w x (hpos p hp).1 (hpos p hp).2
  filter_upwards [ae_unique (isOpen_univ.prod (isOpen_Ioo.prod isOpen_Ioi)) (φ := φ)
    (by unfold φ; fun_prop) hpos hinj w hw F
    (fun x p hp q hq ↦ by rw [hF x p hp, hF x q hq, add_le_add_iff_right])] with x hx hcard
  obtain ⟨hu, he⟩ := hx hcard
  intro y M
  have hM (p : ℝ × ℝ × ℝ) : M p.1 p.2.1 p.2.2 ↔ p ∈ D ∧ IsMaxOn (F x) D p :=
    ⟨fun h ↦ ⟨⟨mem_univ _, h.1, h.2.1⟩, fun q hq ↦ h.2.2 q.1 q.2.1 q.2.2 hq.2.1 hq.2.2⟩,
      fun h ↦ ⟨h.1.2.1, h.1.2.2, fun d v t hv ht ↦
        h.2 (show (d, v, t) ∈ D from ⟨mem_univ _, hv, ht⟩)⟩⟩
  constructor
  · intro c v s c' v' s' h h'
    have h₁ := (hM (c, v, s)).mp h
    have h₂ := (hM (c', v', s')).mp h'
    simpa only [Prod.mk.injEq] using hu _ h₁.1 _ h₂.1 h₁.2 h₂.2
  · simp only [hM]
    rw [← he]
    exact ⟨fun ⟨c, v, s, h⟩ ↦ ⟨(c, v, s), (hM (c, v, s)).mp h⟩,
      fun ⟨p, h⟩ ↦ ⟨p.1, p.2.1, p.2.2, (hM p).mpr h⟩⟩

/-- Held mean: on every positive-count stratum, almost every sample with at least
three distinct levels has at most one maximizer of the likelihood of
`TP3NormalMean.criterion_maximizers`, and attainment is equivalent to unique attainment. -/
theorem heldMean_ae_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (μ : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let F := SG3MeanShape.height (AE5Lomax.expanded w x) μ 2
      let D := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
      (∀ p ∈ D, ∀ q ∈ D, IsMaxOn F D p → IsMaxOn F D q → p = q) ∧
      ((∃ p ∈ D, IsMaxOn F D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn F D p) := by
  let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioo (-1) 1
  let k := TwoPieceSGED.halfMoment 2
  let φ : ℝ × ℝ → ℝ × ℝ × ℝ := fun p ↦ sideChart (μ - k * p.2 / p.1) p.1 p.2
  have hG : 0 < Gamma (1 + 1 / (2 : ℝ)) := Gamma_pos_of_pos (by norm_num)
  have hu₀ (p : ℝ × ℝ) (hp : p ∈ D) : p.1 ≠ 0 := (show 0 < p.1 from hp.1).ne'
  have hφ : ContinuousOn φ D := by
    have hd : ∀ p ∈ D, 2 * √2 * p.1 ≠ 0 := fun p hp ↦ mul_ne_zero (by positivity) (hu₀ p hp)
    exact (continuousOn_const.sub (ContinuousOn.div (by fun_prop) (by fun_prop) hu₀)).prodMk
      ((ContinuousOn.div (by fun_prop) (by fun_prop) hd).prodMk
        (ContinuousOn.div (by fun_prop) (by fun_prop) hd))
  have hF (x : Fin n → ℝ) (p) (hp : p ∈ D) :
      SG3MeanShape.height (AE5Lomax.expanded w x) μ 2 p =
        exp (chartLogLik w (φ p) x - total w * log (√2 * Gamma (1 + 1 / (2 : ℝ)))) := by
    rw [← product_eq w x hp.1 hG hp.2]
    have hres (t : ℝ) : (t - (μ - k * p.2 / p.1)) * p.1 = (t - μ) * p.1 + k * p.2 := by
      field_simp [hu₀ p hp]
      ring
    simp only [hres]
    unfold SG3MeanShape.height
    rfl
  exact ae_unique (isOpen_Ioi.prod isOpen_Ioo) hφ
    (fun p hp ↦ sideChart_pos hp.1 hp.2)
    (fun p hp q hq h ↦ (sideChart_inj hp.1 hq.1 h).elim fun _ h' ↦ Prod.ext h'.1 h'.2)
    w hw (fun x ↦ SG3MeanShape.height (AE5Lomax.expanded w x) μ 2)
    (fun x p hp q hq ↦ by rw [hF x p hp, hF x q hq, ordered])

/-- Held sd: on every positive-count stratum, almost every sample with at least three
distinct levels has at most one maximizer of the likelihood of
`TP3NormalSd.criterion_maximizers`, and attainment is equivalent to unique attainment. -/
theorem heldSd_ae_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) {σ : ℝ} (hσ : 0 < σ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let F := SG3FixedMoments.freeMeanHeight (AE5Lomax.expanded w x) 2 σ
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      (∀ p ∈ D, ∀ q ∈ D, IsMaxOn F D p → IsMaxOn F D q → p = q) ∧
      ((∃ p ∈ D, IsMaxOn F D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn F D p) := by
  let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1) 1
  let v : ℝ := Gamma (3 / 2) / Gamma (1 / 2)
  let d : ℝ := 3 * v - 4 * (TwoPieceSGED.halfMoment 2) ^ 2
  let W : ℝ → ℝ := fun z ↦ sqrt (v + d * z ^ 2)
  let u : ℝ → ℝ := fun z ↦ W z / (2 * σ)
  let φ : ℝ × ℝ → ℝ × ℝ × ℝ := fun p ↦ sideChart p.1 (u p.2) p.2
  have hv : v = 1 / 2 := by
    unfold v
    rw [show (3 : ℝ) / 2 = 1 / 2 + 1 by norm_num, Gamma_add_one (by norm_num)]
    field_simp [(Gamma_pos_of_pos (by norm_num : (0 : ℝ) < 1 / 2)).ne']
  have hk : TwoPieceSGED.halfMoment 2 ^ 2 = 1 / π := by
    norm_num [TwoPieceSGED.halfMoment, Gamma_one_half_eq, div_pow, sq_sqrt pi_pos.le]
  have hd : 0 ≤ d := by
    unfold d
    rw [hv, hk]
    have hq : (1 : ℝ) / π < 1 / 3 := one_div_lt_one_div_of_lt (by norm_num) pi_gt_three
    linarith
  have hu (z : ℝ) : 0 < u z := by
    refine div_pos (sqrt_pos.2 ?_) (by positivity)
    exact add_pos_of_pos_of_nonneg (by rw [hv]; norm_num) (mul_nonneg hd (sq_nonneg _))
  have hG : 0 < Gamma (1 + 1 / (2 : ℝ)) := Gamma_pos_of_pos (by norm_num)
  have huc : Continuous u := by unfold u W; fun_prop
  have hφ : Continuous φ := by
    have hd (p : ℝ × ℝ) : 2 * √2 * u p.2 ≠ 0 := mul_ne_zero (by positivity) (hu p.2).ne'
    have hden : Continuous (fun p : ℝ × ℝ ↦ 2 * √2 * u p.2) :=
      continuous_const.mul (huc.comp continuous_snd)
    exact continuous_fst.prodMk
      (((continuous_const.sub continuous_snd).div hden hd).prodMk
        ((continuous_const.add continuous_snd).div hden hd))
  have hF (x : Fin n → ℝ) (p) (hp : p ∈ D) :
      SG3FixedMoments.freeMeanHeight (AE5Lomax.expanded w x) 2 σ p =
        exp (chartLogLik w (φ p) x - total w * log (√2 * Gamma (1 + 1 / (2 : ℝ)))) := by
    rw [← product_eq w x (hu p.2) hG hp.2]
    unfold SG3FixedMoments.freeMeanHeight
    change (W p.2 / (2 * σ * Gamma (1 + 1 / (2 : ℝ)))) ^ total w *
      ∏ i : Fin (total w) × Bool, SG3HalfTrace.side 2
        ((if i.2 then 1 else -1) * ((AE5Lomax.expanded w x i.1 - p.1) / (2 * σ)) * W p.2)
        ((1 + (if i.2 then 1 else -1) * p.2) / 2) = _
    have hres (s t : ℝ) : s * ((t - p.1) / (2 * σ)) * W p.2 = s * ((t - p.1) * u p.2) := by
      unfold u
      ring
    simp only [hres]
    rw [← div_div]
  exact ae_unique (isOpen_univ.prod isOpen_Ioo) hφ.continuousOn
    (fun p hp ↦ sideChart_pos (hu p.2) hp.2)
    (fun p _ q _ h ↦ (sideChart_inj (hu p.2) (hu q.2) h).elim fun h₁ h' ↦ Prod.ext h₁ h'.2)
    w hw (fun x ↦ SG3FixedMoments.freeMeanHeight (AE5Lomax.expanded w x) 2 σ)
    (fun x p hp q hq ↦ by rw [hF x p hp, hF x q hq, ordered])

private theorem varianceFraction_pos {v : ℝ} (hv : v ∈ Ioo (0 : ℝ) 1) :
    0 < TwoPieceNormal.varianceFraction v := by
  have h : TwoPieceNormal.halfMean ^ 2 = 2 / π :=
    sq_sqrt (div_nonneg (by norm_num) pi_pos.le)
  have h₁ : 2 / π < 1 := (div_lt_iff₀ pi_pos).mpr (by linarith [pi_gt_three])
  unfold TwoPieceNormal.varianceFraction
  exact add_pos_of_nonneg_of_pos (mul_nonneg (by linarith) (sq_nonneg _))
    (mul_pos hv.1 (sub_pos.mpr hv.2))

/-- Held mean and sd: on every positive-count stratum, almost every sample with at least
three distinct levels has at most one maximizer of the likelihood of
`TP3NormalMoments.maximizers`, and attainment is equivalent to unique attainment. -/
theorem heldMeanSd_ae_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let f := TwoPiece2Normal.heldMeanSd (AE5Lomax.expanded w x) μ σ
      (∀ v ∈ Ioo (0 : ℝ) 1, ∀ v' ∈ Ioo (0 : ℝ) 1,
        IsMaxOn f (Ioo 0 1) v → IsMaxOn f (Ioo 0 1) v' → v = v') ∧
      ((∃ v ∈ Ioo (0 : ℝ) 1, IsMaxOn f (Ioo 0 1) v) ↔
        ∃! v, v ∈ Ioo (0 : ℝ) 1 ∧ IsMaxOn f (Ioo 0 1) v) := by
  let h := TwoPieceNormal.halfMean
  let u : ℝ → ℝ := fun v ↦ sqrt (TwoPieceNormal.varianceFraction v) / σ
  let φ : ℝ → ℝ × ℝ × ℝ := fun v ↦ (μ - h * ((1 - v) / u v - v / u v), v / u v, (1 - v) / u v)
  have hu (v) (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < u v :=
    div_pos (sqrt_pos.2 (varianceFraction_pos hv)) hσ
  have huc : ContinuousOn u (Ioo 0 1) := by
    unfold u TwoPieceNormal.varianceFraction
    fun_prop
  have h₁ : ContinuousOn (fun v ↦ v / u v) (Ioo 0 1) :=
    continuousOn_id.div huc (fun v hv ↦ (hu v hv).ne')
  have h₂ : ContinuousOn (fun v ↦ (1 - v) / u v) (Ioo 0 1) :=
    (continuousOn_const.sub continuousOn_id).div huc (fun v hv ↦ (hu v hv).ne')
  have hpos (v) (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < (φ v).2.1 ∧ 0 < (φ v).2.2 :=
    ⟨div_pos hv.1 (hu v hv), div_pos (sub_pos.mpr hv.2) (hu v hv)⟩
  have hF (x : Fin n → ℝ) (v) (hv : v ∈ Ioo (0 : ℝ) 1) :
      TwoPiece2Normal.heldMeanSd (AE5Lomax.expanded w x) μ σ v =
        chartLogLik w (φ v) x + total w * log h := by
    unfold TwoPiece2Normal.heldMeanSd
    rw [TwoPieceNormal.heldMeanSkew_eq _ _ (hu v hv)]
    exact logLik_eq w x (hpos v hv).1 (hpos v hv).2
  have hinj : InjOn φ (Ioo 0 1) := by
    intro v hv v' hv' he
    obtain ⟨-, e₁, e₂⟩ : _ ∧ v / u v = v' / u v' ∧ (1 - v) / u v = (1 - v') / u v' := by
      simpa only [φ, Prod.mk.injEq] using he
    rw [div_eq_div_iff (hu v hv).ne' (hu v' hv').ne'] at e₁ e₂
    have e : u v = u v' := by linear_combination -e₁ - e₂
    rw [e] at e₁
    exact mul_right_cancel₀ (hu v' hv').ne' e₁
  have hφ : ContinuousOn φ (Ioo 0 1) :=
    (continuousOn_const.sub (continuousOn_const.mul (h₂.sub h₁))).prodMk (h₁.prodMk h₂)
  exact ae_unique isOpen_Ioo hφ hpos hinj w hw
    (fun x ↦ TwoPiece2Normal.heldMeanSd (AE5Lomax.expanded w x) μ σ)
    (fun x p hp q hq ↦ by rw [hF x p hp, hF x q hq, add_le_add_iff_right])

end

end UnivariateML.AE17TwoPieceNormal

end
