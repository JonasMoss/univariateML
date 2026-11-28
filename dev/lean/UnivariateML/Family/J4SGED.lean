module

public import UnivariateML.Family.TwoPiece2SGED
public import UnivariateML.Family.SG4Chart
public import UnivariateML.Generic.SG4Envelope

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Fixed-skew generalized error maximizers and constant collapse. -/

@[expose] public section

namespace UnivariateML.J4SGED

open Set Filter Real
open scoped Topology

open TwoPieceSGED TwoPiece2SGED

private theorem logLik_eq {x : Fin n → ℝ} {p w s : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) (c : ℝ) :
    fixedSkewLogLik x p w (c,s) = -(n : ℝ) * log s - loss x p w c / s^p := by
  have hterm (i : Fin n) :
      powerPenalty p w ((x i-c)/s) = powerPenalty p w (x i-c) / s^p := by
    have hsign : (x i-c)/s < 0 ↔ x i-c < 0 := by rw [div_lt_iff₀ hs, zero_mul]
    unfold powerPenalty
    simp only [hsign, abs_div, abs_of_pos hs]
    have h (z a : ℝ) (ha : 0 < a) : (|z|/s/a)^p = (|z|/a)^p / s^p := by
      rw [div_div, mul_comm s a, ← div_div, div_rpow (div_nonneg (abs_nonneg _) ha.le) hs.le]
    split
    · exact h _ _ hw.1
    · exact h _ _ (sub_pos.mpr hw.2)
  unfold fixedSkewLogLik LocationScale.logLik loss
  simp only [hterm, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.sum_div]
  ring

private theorem fixedWidth_iff {x : Fin n → ℝ} {p w s : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) (c : ℝ) :
    IsMaxOn (fun d ↦ fixedSkewLogLik x p w (d,s)) univ c ↔
      IsMinOn (loss x p w) univ c := by
  simp only [isMaxOn_iff, isMinOn_iff, logLik_eq hw hs, sub_le_sub_iff_left,
    div_le_div_iff_of_pos_right (rpow_pos_of_pos hs _)]

/-- Atlas sged / nu+xi / uniqueness. The location sets
share the profiled width, while a constant sample collapses. -/
theorem held_shape_skew (hn : 0 < n) (x : Fin n → ℝ) {p w : ℝ}
    (hp : 0 < p) (hw : w ∈ Ioo (0 : ℝ) 1) :
    let M := {cs ∈ LocationScale.domain |
      IsMaxOn (fixedSkewLogLik x p w) LocationScale.domain cs}
    (¬ LocationScale.Nonconstant x → M = ∅) ∧
    (LocationScale.Nonconstant x → ∃ s > 0,
      (∀ c, IsMinOn (loss x p w) univ c → s = (p * loss x p w c / n)^p⁻¹) ∧
      (1 < p → ∃ c, IsMinOn (loss x p w) univ c ∧ M = {c} ×ˢ {s}) ∧
      (p = 1 → M = {c |
        ((Finset.univ.filter fun i ↦ x i < c).card : ℝ) ≤ (n : ℝ) * w ∧
        (n : ℝ) * w ≤ ((Finset.univ.filter fun i ↦ x i ≤ c).card : ℝ)} ×ˢ {s}) ∧
      (p < 1 → M = {c | ∃ i, c = x i ∧ ∀ j, loss x p w (x i) ≤ loss x p w (x j)} ×ˢ {s})) ∧
    (∀ c, (∀ i, x i = c) →
      Tendsto (fun u ↦ fixedSkewLogLik x p w (c, 1/u)) atTop atTop) := by
  intro M
  obtain ⟨hc, hnc⟩ := TwoPiece2SGED.heldSkew_maximizers hn x hp hw
  refine ⟨hc, ?_, fun _ he ↦ heldSkew_collapse hn hp he⟩
  intro hx
  obtain ⟨s, hs, hwidth, hsuper, hmedian, hknot⟩ := hnc hx
  refine ⟨s, hs, hwidth, ?_, hmedian, hknot⟩
  intro hp'
  obtain ⟨c, hM⟩ := hsuper hp'
  change M = {c} ×ˢ {s} at hM
  have hm : (c,s) ∈ M := by rw [hM]; exact ⟨rfl,rfl⟩
  refine ⟨c, (fixedWidth_iff hw hs c).mp ?_, hM⟩
  intro d _
  exact hm.2 (show (d,s) ∈ LocationScale.domain from ⟨mem_univ _,hs⟩)

open SG4Chart

private def skewDomain (w : ℝ) : Set Chart :=
  {p ∈ finite | p.2.2.2 = 1 - 2*w}

private theorem skewChart_value {n : ℕ} (x : Fin n → ℝ) {w c S t : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hS : 0 < S) (ht : 0 < t) :
    value x (c,S,t,1-2*w) = exp (TwoPiece2SGED.freeShapeLogLik x w (1/t) c S) := by
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by linarith : 0 < 1+t)
  have hterm (i : Fin n) :
      ratio (x i) c S (1-2*w) ^ (1/t) = powerPenalty (1/t) w ((x i-c)/S) := by
    unfold ratio powerPenalty
    rw [show (1 - (1-2*w))/2 = w by ring, show (1+(1-2*w))/2 = 1-w by ring]
    have hsign : (x i-c)/S < 0 ↔ x i < c := by
      rw [div_lt_iff₀ hS, zero_mul, sub_lt_zero]
    by_cases h : x i < c
    · rw [ite_eq_left (hsign.mpr h), max_eq_left]
      · congr 1
        rw [abs_of_neg (div_neg_of_neg_of_pos (sub_neg.mpr h) hS), ← neg_div, neg_sub, div_div]
      · exact (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h.le)
          (mul_nonneg hS.le (sub_nonneg.mpr hw.2.le))).trans
          (div_nonneg (sub_nonneg.mpr h.le) (mul_nonneg hS.le hw.1.le))
    · have hh := le_of_not_gt h
      rw [ite_eq_right (mt hsign.mp h), max_eq_right]
      · rw [abs_of_nonneg (div_nonneg (sub_nonneg.mpr hh) hS.le), div_div]
      · exact (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hh)
          (mul_nonneg hS.le hw.1.le)).trans
          (div_nonneg (sub_nonneg.mpr hh) (mul_nonneg hS.le (sub_nonneg.mpr hw.2.le)))
  have he : exp (-(n : ℝ) * log (S * normalizer t)) = (S * normalizer t)⁻¹ ^ n := by
    rw [neg_mul, exp_neg, ← log_pow, exp_log (pow_pos (mul_pos hS hΓ) _), inv_pow]
  unfold value likelihood TwoPiece2SGED.freeShapeLogLik fixedSkewLogLik LocationScale.logLik
  simp_rw [hterm]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, one_div, inv_inv, normalizer] at he ⊢
  rw [← he, ← exp_add, log_mul hS.ne' (Gamma_pos_of_pos (by linarith : 0 < 1+t)).ne']
  congr 1
  ring

private noncomputable def eps (j : ℕ) : ℝ := ((j : ℝ)+2)⁻¹

private theorem eps_bounds (j : ℕ) : eps j ∈ Ioo (0 : ℝ) 1 := by
  have h : (1 : ℝ) < (j : ℝ)+2 := by linarith [Nat.cast_nonneg (α := ℝ) j]
  exact ⟨inv_pos.mpr (zero_lt_one.trans h), inv_lt_one_of_one_lt₀ h⟩

private theorem eps_limit : Tendsto eps atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right atTop (2 : ℝ)
    tendsto_natCast_atTop_atTop)

private theorem tight_uniform {n : ℕ} (x : Fin n → ℝ) {w R l r : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hR : 0 < R) (hR' : R = r - l)
    (hb : ∀ i, l ≤ x i ∧ x i ≤ r) :
    SG4Envelope.Reaches (skewDomain w) (value x) (l+w*R,R,0,1-2*w) (R⁻¹ ^ n) := by
  let c := l+w*R
  let z := 1-2*w
  have hz : z ∈ Ioo (-1 : ℝ) 1 := ⟨by dsimp [z]; linarith [hw.2],
    by dsimp [z]; linarith [hw.1]⟩
  let S (j : ℕ) := R + eps j
  have hS (j : ℕ) : 0 < S j := add_pos hR (eps_bounds j).1
  have hlim : Tendsto S atTop (𝓝 R) := by simpa [S] using eps_limit.const_add R
  refine SG4Envelope.reaches_limit
    (tendsto_const_nhds.prodMk_nhds (hlim.prodMk_nhds
      (tendsto_const_nhds.prodMk_nhds tendsto_const_nhds)))
    ((hlim.inv₀ hR.ne').pow n) ?_
  intro j
  let p (k : ℕ) : Chart := (c,S j,eps k,z)
  have hp (k : ℕ) : p k ∈ skewDomain w :=
    ⟨⟨mem_univ _, hS j, ⟨(eps_bounds k).1, (eps_bounds k).2.le⟩, hz⟩, rfl⟩
  have ht : Tendsto p atTop (𝓝 (c,S j,0,z)) :=
    tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds
      (eps_limit.prodMk_nhds tendsto_const_nhds))
  refine ⟨p, hp, ht, uniform_strict_trace x (hS j) hz
    (Eventually.of_forall fun k ↦ (hp k).1) ht ?_⟩
  intro i
  have hl := mul_pos (eps_bounds j).1 hw.1
  have hr := mul_pos (eps_bounds j).1 (sub_pos.mpr hw.2)
  have h := hb i
  dsimp [c, S, z]
  constructor <;> nlinarith only [hl, hr, h.1, h.2, hR']

private theorem skew_limit {w : ℝ} {p : ℕ → Chart} {q : Chart}
    (hp : ∀ j, p j ∈ skewDomain w) (ht : Tendsto p atTop (𝓝 q)) :
    q.2.2.2 = 1 - 2*w := by
  refine tendsto_nhds_unique
    (((continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto q).comp ht) ?_
  exact tendsto_const_nhds.congr fun j ↦ (hp j).2.symm

private theorem uniform_winning_limit {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) {l r : Fin n}
    (_hminmax : ∀ i, x l ≤ x i ∧ x i ≤ x r) (hR : 0 < x r - x l)
    {p : ℕ → Chart} (hp : ∀ j, p j ∈ skewDomain w)
    {q : Chart} (hq : q ∈ closedShapeSkew) (hface : q ∉ skewDomain w)
    (ht : Tendsto p atTop (𝓝 q)) {B : ℝ}
    (hB : (x r - x l)⁻¹ ^ n ≤ B) (hL : Tendsto (value x ∘ p) atTop (𝓝 B)) :
    q = (x l+w*(x r-x l),x r-x l,0,1-2*w) ∧ B = (x r-x l)⁻¹ ^ n := by
  obtain ⟨c,S,t,z⟩ := q
  have hz := skew_limit hp ht
  change z = 1-2*w at hz
  subst z
  have hz' : 1-2*w ∈ Ioo (-1 : ℝ) 1 := ⟨by linarith [hw.2], by linarith [hw.1]⟩
  have ht0 : t = 0 := by
    rcases hq.2.2.1.1.eq_or_lt with he | he
    · exact he.symm
    · exact (hface ⟨⟨hq.1,hq.2.1,⟨he,hq.2.2.1.2⟩,hz'⟩,rfl⟩).elim
  subst t
  have hS : 0 < S := hq.2.1
  have hpos := (pow_pos (inv_pos.mpr hR) n).trans_le hB
  have hs := uniform_support x hS ⟨hz'.1.le,hz'.2.le⟩ (fun j ↦ (hp j).1) ht hpos hL
  have hleft := (hs l).1
  have hright := (hs r).2
  change c-S*((1-(1-2*w))/2) ≤ x l at hleft
  change x r ≤ c+S*((1+(1-2*w))/2) at hright
  have hW : x r - x l ≤ S := by nlinarith only [hleft, hright]
  have hpeak : B ≤ S⁻¹ ^ n := by
    by_contra! h
    obtain ⟨A, hA, hAB⟩ := exists_between h
    have h' := uniform_peak_upper x hS (fun j ↦ (hp j).1) ht A hA
    obtain ⟨_, hl, hu⟩ := ((hL.eventually (Ioi_mem_nhds hAB)).and h').exists
    exact hl.not_gt hu
  have hSR : S = x r-x l := by
    refine le_antisymm (le_of_not_gt fun hlt ↦ ?_) hW
    exact (pow_lt_pow_left₀ (inv_strictAnti₀ hR hlt) (inv_pos.mpr hS).le hn.ne').not_ge
      (hB.trans hpeak)
  subst S
  have hc : c = x l+w*(x r-x l) := by nlinarith only [hleft, hright]
  exact ⟨by rw [hc], hpeak.antisymm hB⟩

private theorem norm_pos {t : ℝ} (ht : 0 ≤ t) : 0 < normalizer t :=
  Gamma_pos_of_pos (by linarith)

private theorem norm_lower : ∃ g > 0, ∀ t ∈ Icc (0 : ℝ) 1, g ≤ normalizer t := by
  have hc : ContinuousOn normalizer (Icc (0 : ℝ) 1) := fun _ ht ↦
    (normalizer_continuous ht.1).continuousWithinAt
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr zero_le_one) hc
  exact ⟨normalizer t,norm_pos ht.1,fun _ hs ↦ hm hs⟩

private theorem ratio_ge {x c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    |x-c|/S ≤ ratio x c S z := by
  unfold ratio
  rcases le_total c x with h | h
  · rw [abs_of_nonneg (sub_nonneg.mpr h)]
    apply le_max_of_le_right
    apply div_le_div_of_nonneg_left (sub_nonneg.mpr h) (mul_pos hS (by linarith [hz.1]))
    nlinarith [mul_nonneg hS.le (sub_nonneg.mpr hz.2.le)]
  · rw [abs_of_nonpos (sub_nonpos.mpr h), neg_sub]
    apply le_max_of_le_left
    apply div_le_div_of_nonneg_left (sub_nonneg.mpr h) (mul_pos hS (by linarith [hz.2]))
    have hz' := hz.1
    nlinarith [mul_nonneg hS.le (show 0 ≤ 1+z by linarith)]

private theorem value_le_peak {n : ℕ} (x : Fin n → ℝ) {p : Chart} (hp : p ∈ finite) :
    value x p ≤ (p.2.1 * normalizer p.2.2.1)⁻¹ ^ n := by
  unfold value likelihood
  have h : 0 ≤ (p.2.1 * normalizer p.2.2.1)⁻¹ ^ n :=
    pow_nonneg (inv_nonneg.mpr (mul_pos hp.2.1 (norm_pos hp.2.2.1.1.le)).le) _
  apply mul_le_of_le_one_right h
  exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg fun i _ ↦
    rpow_nonneg ((div_nonneg (abs_nonneg _) hp.2.1.le).trans
      (ratio_ge hp.2.1 hp.2.2.2)) _))

private theorem value_le_exp {n : ℕ} (x : Fin n → ℝ) {p : Chart} (hp : p ∈ finite)
    (i : Fin n) {r : ℝ} (hr : 1 ≤ r) (hd : r ≤ |x i - p.1| / p.2.1) :
    value x p ≤ (p.2.1 * normalizer p.2.2.1)⁻¹ ^ n * exp (-r) := by
  unfold value likelihood
  refine mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg ?_)) ?_
  · calc
      r ≤ r^(1/p.2.2.1) := self_le_rpow_of_one_le hr
        ((le_div_iff₀ hp.2.2.1.1).mpr (by simpa using hp.2.2.1.2))
      _ ≤ (ratio (x i) p.1 p.2.1 p.2.2.2)^(1/p.2.2.1) :=
        rpow_le_rpow (zero_le_one.trans hr)
          (hd.trans (ratio_ge hp.2.1 hp.2.2.2)) (by positivity [hp.2.2.1.1])
      _ ≤ _ := Finset.single_le_sum (fun j _ ↦ rpow_nonneg
        ((div_nonneg (abs_nonneg _) hp.2.1.le).trans (ratio_ge hp.2.1 hp.2.2.2)) _)
        (Finset.mem_univ i)
  · exact pow_nonneg (inv_nonneg.mpr (mul_pos hp.2.1 (norm_pos hp.2.2.1.1.le)).le) _

/-- A fixed nonzero lower bound on one of the residuals keeps the width
away from zero on every positive likelihood superlevel. -/
private theorem width_lower {n : ℕ} (x : Fin n → ℝ) {a d : ℝ} (ha : 0 < a) (hd : 0 < d) :
    ∃ δ > 0, ∀ p ∈ finite, a ≤ value x p →
      (∃ i, d ≤ |x i-p.1|) → δ ≤ p.2.1 := by
  obtain ⟨g,hg,hgmin⟩ := norm_lower
  have hlim : Tendsto (fun u : ℝ ↦ (u/g)^n * exp (-d*u)) atTop (𝓝 0) := by
    have h := tendsto_pow_mul_exp_neg_atTop_nhds_zero n
    have hu : Tendsto (fun u : ℝ ↦ d*u) atTop atTop :=
      tendsto_id.const_mul_atTop hd
    have hl := (h.comp hu).const_mul ((d*g)⁻¹ ^ n)
    rw [mul_zero] at hl
    apply hl.congr
    intro u
    change ((d*g)⁻¹ ^ n) * ((d*u)^n * exp (-(d*u))) = _
    rw [← mul_assoc,← mul_pow]
    rw [neg_mul]
    congr 2
    field_simp
  obtain ⟨M,hM⟩ := eventually_atTop.mp (hlim.eventually (gt_mem_nhds ha))
  let U := max M (1/d)
  have hU : 0 < U := (one_div_pos.mpr hd).trans_le (le_max_right _ _)
  refine ⟨U⁻¹,inv_pos.mpr hU,?_⟩
  rintro p hp hval ⟨i,hi⟩
  by_contra! hs
  have hS : 0 < p.2.1 := hp.2.1
  have hsu : U ≤ p.2.1⁻¹ := (le_inv_comm₀ hU hS).mpr hs.le
  have hr : 1 ≤ d/p.2.1 := by
    rw [div_eq_mul_inv]
    exact (by field_simp : 1 = d*(1/d)) ▸
      mul_le_mul_of_nonneg_left ((le_max_right M _).trans hsu) hd.le
  have hΓ := hgmin _ ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩
  have hv := value_le_exp x hp i hr (div_le_div_of_nonneg_right hi hS.le)
  have hpeak : (p.2.1 * normalizer p.2.2.1)⁻¹ ^ n ≤ (p.2.1⁻¹/g)^n := by
    rw [mul_inv_rev,mul_comm,← div_eq_mul_inv]
    exact pow_le_pow_left₀ (div_nonneg (inv_nonneg.mpr hS.le) (hg.le.trans hΓ))
      (div_le_div_of_nonneg_left (inv_nonneg.mpr hS.le) hg hΓ) _
  apply (hM _ ((le_max_left M _).trans hsu)).not_ge
  rw [← div_eq_mul_inv]
  simpa only [neg_div] using
    hval.trans (hv.trans (mul_le_mul_of_nonneg_right hpeak (exp_pos (-(d/p.2.1))).le))

private theorem constant_maximizing_limits {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {c : ℝ} (hc : ∀ i, x i = c) {p : ℕ → Chart} (hp : ∀ j, p j ∈ finite)
    (hdiv : Tendsto (value x ∘ p) atTop atTop) :
    Tendsto (fun j ↦ (p j).1) atTop (𝓝 c) ∧
      Tendsto (fun j ↦ (p j).2.1) atTop (𝓝[>] 0) := by
  obtain ⟨g,hg,hgmin⟩ := norm_lower
  have hw : Tendsto (fun j ↦ (p j).2.1) atTop (𝓝 0) := by
    refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun j ↦ ha.trans (hp j).2.1,
      fun a ha ↦ ?_⟩
    filter_upwards [hdiv.eventually_gt_atTop ((a*g)⁻¹ ^ n)] with j hj
    by_contra! h
    have hΓ := hgmin _ ⟨(hp j).2.2.1.1.le,(hp j).2.2.1.2⟩
    have hge : a*g ≤ (p j).2.1 * normalizer (p j).2.2.1 :=
      mul_le_mul h hΓ hg.le (hp j).2.1.le
    have hupper := (value_le_peak x (hp j)).trans (pow_le_pow_left₀
      (inv_pos.mpr (mul_pos (hp j).2.1 (norm_pos (hp j).2.2.1.1.le))).le
      (inv_anti₀ (mul_pos ha hg) hge) n)
    exact hj.not_ge hupper
  refine ⟨Metric.tendsto_nhds.2 fun δ hδ ↦ ?_,
    tendsto_nhdsWithin_iff.mpr ⟨hw, Eventually.of_forall fun j ↦ (hp j).2.1⟩⟩
  obtain ⟨d,hd,hlower⟩ := width_lower x one_pos hδ
  filter_upwards [hdiv.eventually_ge_atTop 1, hw.eventually (Iio_mem_nhds hd)] with j hj hsmall
  rw [Real.dist_eq, abs_sub_comm]
  by_contra! h
  let i : Fin n := ⟨0,hn⟩
  exact (show (p j).2.1 < d from hsmall).not_ge
    (hlower _ (hp j) hj ⟨i, by simpa only [hc i] using h⟩)

/-- Atlas sged / xi / failure. At fixed skew, the only nonconstant
maximizing escape is the tight range uniform, including when a finite
winner ties it. Constants have a divergent zero-width path. -/
theorem held_skew_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {w : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) :
    let D := {p ∈ finite | p.2.2.2 = 1 - 2*w}
    (∀ c S t, 0 < S → 0 < t →
      value x (c,S,t,1-2*w) = exp (TwoPiece2SGED.freeShapeLogLik x w (1/t) c S)) ∧
    (∀ c, (∀ i, x i = c) →
      (∀ u > (0 : ℝ), (c,u⁻¹,1,1-2*w) ∈ D) ∧
      Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,1-2*w)) atTop atTop ∧
      ∀ p : ℕ → Chart, (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop atTop →
        Tendsto (fun j ↦ (p j).1) atTop (𝓝 c) ∧
        Tendsto (fun j ↦ (p j).2.1) atTop (𝓝[>] 0)) ∧
    (LocationScale.Nonconstant x →
      ∃ l r : Fin n, (∀ i, x l ≤ x i ∧ x i ≤ x r) ∧
        let R := x r - x l
        let U := (x l+w*R,R,0,1-2*w)
        0 < R ∧ SG4Envelope.Reaches D (value x) U (R⁻¹ ^ n) ∧
        (∃ B, IsLUB (value x '' D) B) ∧
        ∀ B, IsLUB (value x '' D) B → ∀ p : ℕ → Chart, (∀ j, p j ∈ D) →
          Tendsto (value x ∘ p) atTop (𝓝 B) →
          (∀ q ∈ D, ∀ φ : ℕ → ℕ, StrictMono φ → ¬ Tendsto (p ∘ φ) atTop (𝓝 q)) →
          B = R⁻¹ ^ n ∧ Tendsto p atTop (𝓝 U)) := by
  intro D
  have hz : 1-2*w ∈ Ioo (-1 : ℝ) 1 := ⟨by linarith [hw.2], by linarith [hw.1]⟩
  refine ⟨fun _ _ _ hS ht ↦ skewChart_value x hw hS ht, ?_, ?_⟩
  · intro c hc
    refine ⟨fun _ hu ↦ ⟨⟨mem_univ _, inv_pos.mpr hu, by norm_num, hz⟩, rfl⟩, ?_, ?_⟩
    · have he : (fun u : ℝ ↦ value x (c,u⁻¹,1,1-2*w)) = fun u : ℝ ↦ u ^ n := by
        funext u
        have hΓ : normalizer 1 = 1 := by norm_num [normalizer, Gamma_add_one, Gamma_one]
        simp [value, likelihood, ratio, hc, hΓ]
      rw [he]
      exact tendsto_pow_atTop hn.ne'
    · intro p hp hdiv
      exact constant_maximizing_limits x hn hc (fun j ↦ (hp j).1) hdiv
  · intro hnc
    let i : Fin n := ⟨0, hn⟩
    obtain ⟨l, _, hl⟩ := Finset.exists_min_image Finset.univ x ⟨i, Finset.mem_univ _⟩
    obtain ⟨r, _, hr⟩ := Finset.exists_max_image Finset.univ x ⟨i, Finset.mem_univ _⟩
    have he j := And.intro (hl j (Finset.mem_univ j)) (hr j (Finset.mem_univ j))
    have hR : 0 < x r-x l := by
      apply sub_pos.mpr
      by_contra! h
      obtain ⟨i, j, hij⟩ := hnc
      exact hij (le_antisymm ((he i).2.trans (h.trans (he j).1))
        ((he j).2.trans (h.trans (he i).1)))
    have hpath := tight_uniform x hw hR rfl he
    obtain ⟨s, hs, hsU, hsB⟩ := hpath
    let F := (x r-x l)⁻¹ ^ n
    have hF : 0 < F := pow_pos (inv_pos.mpr hR) n
    obtain ⟨K, hK, hKcl, hKsub⟩ := nonconstant_superlevel hnc (half_pos hF)
    obtain ⟨k, hk⟩ := (hsB.eventually (Ioi_mem_nhds (half_lt_self hF))).exists
    have hKne : K.Nonempty := ⟨_,hKsub ⟨(hs k).1,hk.le⟩⟩
    obtain ⟨q,hq,hqmin⟩ := hK.exists_isMinOn hKne
      (continuous_fst.comp continuous_snd).continuousOn
    have hwidth : 0 < q.2.1 := (hKcl hq).2.1
    obtain ⟨g,hg,hgmin⟩ := norm_lower
    have hBd : BddAbove (value x '' D) := by
      refine ⟨max (F/2) ((q.2.1*g)⁻¹ ^ n), ?_⟩
      rintro _ ⟨v,hv,rfl⟩
      by_cases h : F/2 ≤ value x v
      · have hvK := hKsub ⟨hv.1,h⟩
        have hΓ := hgmin _ ⟨hv.1.2.2.1.1.le, hv.1.2.2.1.2⟩
        have hge : q.2.1*g ≤ v.2.1 * normalizer v.2.2.1 :=
          mul_le_mul (hqmin hvK) hΓ hg.le hv.1.2.1.le
        exact ((value_le_peak x hv.1).trans (pow_le_pow_left₀
          (inv_pos.mpr (mul_pos hv.1.2.1 (norm_pos hv.1.2.2.1.1.le))).le
          (inv_anti₀ (mul_pos hwidth hg) hge) n)).trans (le_max_right _ _)
      · exact (le_of_not_ge h).trans (le_max_left _ _)
    refine ⟨l,r,he,hR,⟨s,hs,hsU,hsB⟩,⟨_,isLUB_csSup ⟨_,s 0,hs 0,rfl⟩ hBd⟩,?_⟩
    intro B hB p hp hpB hescape
    have hBF : F ≤ B := le_of_tendsto' hsB (fun j ↦ hB.1 ⟨s j,hs j,rfl⟩)
    have hKa : ∀ᶠ j in atTop, p j ∈ K := by
      filter_upwards [hpB.eventually (Ioi_mem_nhds ((half_lt_self hF).trans_le hBF))] with j hj
      exact hKsub ⟨(hp j).1,hj.le⟩
    let U : Chart := (x l+w*(x r-x l),x r-x l,0,1-2*w)
    have describe {q : Chart} (hq : q ∈ K) {φ : ℕ → ℕ} (hφ : StrictMono φ)
        (hlim : Tendsto (p ∘ φ) atTop (𝓝 q)) : q = U ∧ B = F :=
      uniform_winning_limit hn x hw he hR (fun j ↦ hp (φ j)) (hKcl hq)
        (fun h ↦ hescape q h φ hφ hlim) hlim hBF (hpB.comp hφ.tendsto_atTop)
    obtain ⟨q,hq,φ,hφ,hlim⟩ := hK.tendsto_subseq' hKa.frequently
    refine ⟨(describe hq hφ hlim).2, ?_⟩
    by_contra ht
    obtain ⟨A,hA,hfreq⟩ := not_tendsto_iff_exists_frequently_notMem.mp ht
    obtain ⟨ψ,hψ,hm⟩ := extraction_of_frequently_atTop (hfreq.and_eventually hKa)
    obtain ⟨b,hb,χ,hχ,hbL⟩ := hK.tendsto_subseq (fun j ↦ (hm j).2)
    have hψχ := hψ.comp hχ
    have heq := (describe hb hψχ hbL).1
    change A ∈ 𝓝 U at hA
    obtain ⟨j,hj⟩ := (hbL.eventually_mem (heq.symm ▸ hA)).exists
    exact (hm (χ j)).1 hj

end UnivariateML.J4SGED
end
