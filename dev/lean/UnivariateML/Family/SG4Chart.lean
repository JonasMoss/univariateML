module

public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
public import Mathlib.Topology.Sequences
public import UnivariateML.Generic.SG3Localization
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # SGED in join, width, reciprocal shape, and skew coordinates -/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.SG4Chart

noncomputable section

def normalizer (t : ℝ) : ℝ := Gamma (1+t)
def moment (j t : ℝ) : ℝ := Gamma (1+j*t) / (j * normalizer t)
def dispersion (t z : ℝ) : ℝ :=
  sqrt (moment 3 t + (3 * moment 3 t - 4 * (moment 2 t)^2) * z^2)

def ratio (x c S z : ℝ) : ℝ :=
  max ((c-x)/(S*((1-z)/2))) ((x-c)/(S*((1+z)/2)))

def likelihood {n : ℕ} (x : Fin n → ℝ) (c S t z : ℝ) : ℝ :=
  (S * normalizer t)⁻¹ ^ n * exp (-∑ i, (ratio (x i) c S z)^(1/t))

abbrev Chart := ℝ × ℝ × ℝ × ℝ

def finite : Set Chart := univ ×ˢ Ioi 0 ×ˢ Ioc 0 1 ×ˢ Ioo (-1) 1

/-- The finite-width chart with shape and skew endpoints adjoined. -/
def closedShapeSkew : Set Chart := univ ×ˢ Ioi 0 ×ˢ Icc 0 1 ×ˢ Icc (-1) 1

def value {n : ℕ} (x : Fin n → ℝ) (p : Chart) : ℝ :=
  likelihood x p.1 p.2.1 p.2.2.1 p.2.2.2

def heldMean (μ : ℝ) : Set Chart :=
  {p | p.1 + moment 2 p.2.2.1 * p.2.2.2 * p.2.1 = μ}

def heldSd (σ : ℝ) : Set Chart :=
  {p | p.2.1 * dispersion p.2.2.1 p.2.2.2 / 2 = σ}

private theorem norm_pos {t : ℝ} (ht : 0 ≤ t) : 0 < normalizer t :=
  Gamma_pos_of_pos (by linarith)

private theorem spread_nonneg {t : ℝ} (ht : 0 ≤ t) :
    0 ≤ 3*moment 3 t - 4*(moment 2 t)^2 := by
  have hp (j : ℝ) (hj : 0 ≤ j) : 0 < normalizer (j*t) := norm_pos (mul_nonneg hj ht)
  have h₁ := norm_pos ht
  have h₂ := hp 2 (by norm_num)
  have h₃ := hp 3 (by norm_num)
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show 1+t ∈ Ioi (0 : ℝ) from by simp; positivity)
    (show 1+3*t ∈ Ioi (0 : ℝ) from by simp; positivity)
    (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [smul_eq_mul] at h
  rw [show 1/2*(1+t)+1/2*(1+3*t)=1+2*t by ring] at h
  change log (normalizer (2*t)) ≤ 1/2*log (normalizer t)+1/2*log (normalizer (3*t)) at h
  have hprod : normalizer (2*t)^2 ≤ normalizer t * normalizer (3*t) := by
    apply (log_le_log_iff (sq_pos_of_pos h₂) (mul_pos h₁ h₃)).mp
    rw [log_pow,log_mul h₁.ne' h₃.ne']
    push_cast
    linarith
  change 0 ≤ 3*(normalizer (3*t)/(3*normalizer t))-4*(normalizer (2*t)/(2*normalizer t))^2
  apply (mul_nonneg_iff_of_pos_right (sq_pos_of_pos h₁)).mp
  field_simp
  rw [mul_comm t (2 : ℝ)]
  nlinarith only [hprod]

private theorem moment_three_pos {t : ℝ} (ht : 0 ≤ t) : 0 < moment 3 t :=
  div_pos (norm_pos (mul_nonneg (by norm_num) ht)) (mul_pos (by norm_num) (norm_pos ht))

/-- The held-sd width is positive on the whole closed skew and
reciprocal-shape rectangle. -/
theorem dispersion_pos {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    0 < dispersion t z :=
  sqrt_pos.mpr ((moment_three_pos ht).trans_le
    (le_add_of_nonneg_right (mul_nonneg (spread_nonneg ht) (sq_nonneg z))))

/-- At a fixed shape the dispersion is smallest at zero signed skew. -/
theorem dispersion_symm_le {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    dispersion t 0 ≤ dispersion t z := by
  unfold dispersion
  simp only [zero_pow (by decide : (2 : ℕ) ≠ 0),mul_zero,add_zero]
  exact sqrt_le_sqrt (le_add_of_nonneg_right (mul_nonneg (spread_nonneg ht) (sq_nonneg _)))

private theorem gamma_log_gap {t : ℝ} (ht : 0 ≤ t) :
    3*log (1+t) - log (1+3*t) ≤ log (normalizer (3*t)) - 3*log (normalizer t) := by
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show (2 : ℝ) ∈ Ioi 0 by norm_num)
    (show 2+3*t ∈ Ioi (0 : ℝ) by simp; positivity)
    (a := (2/3 : ℝ)) (b := (1/3 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul, Gamma_ofNat_eq_factorial, Nat.factorial_one,
    Nat.cast_one, log_one, mul_zero, zero_add] at h
  rw [show 2/3*2+1/3*(2+3*t)=1+t+1 by ring,
    show 2+3*t=1+3*t+1 by ring] at h
  have h₁ : 0 < 1+t := by positivity
  have h₃ : 0 < 1+3*t := by positivity
  rw [Gamma_add_one h₁.ne',Gamma_add_one h₃.ne',
    log_mul h₁.ne' (Gamma_pos_of_pos h₁).ne',
    log_mul h₃.ne' (Gamma_pos_of_pos h₃).ne'] at h
  unfold normalizer
  linarith

/-- The peak at fixed sd has a positive quadratic log gain over the
limiting uniform peak, uniformly in skew. -/
theorem log_peak_gain {t : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) (z : ℝ) :
    t^2/8 ≤ log (dispersion t z / normalizer t) - log (sqrt (1/3 : ℝ)) := by
  have hΓ := norm_pos ht.1.le
  have h3 := norm_pos (show 0 ≤ 3*t by positivity [ht.1])
  have hv := moment_three_pos ht.1.le
  have hw : sqrt (moment 3 t) ≤ dispersion t z :=
    sqrt_le_sqrt (le_add_of_nonneg_right (mul_nonneg (spread_nonneg ht.1.le) (sq_nonneg _)))
  have hlog := log_le_log (sqrt_pos.mpr hv) hw
  have hlogW : log (sqrt (moment 3 t)) - log (normalizer t) - log (sqrt (1/3 : ℝ)) =
      (log (normalizer (3*t)) - 3*log (normalizer t))/2 := by
    rw [log_sqrt hv.le,log_sqrt (by norm_num : (0:ℝ) ≤ 1/3)]
    change log (normalizer (3*t)/(3*normalizer t))/2 - _ - _ = _
    rw [log_div h3.ne' (mul_pos (by norm_num : (0:ℝ) < 3) hΓ).ne',
      log_mul (by norm_num : (3:ℝ) ≠ 0) hΓ.ne',
      log_div (by norm_num : (1:ℝ) ≠ 0) (by norm_num : (3:ℝ) ≠ 0),log_one]
    ring
  have hd : 0 < 1+3*t := by positivity [ht.1]
  have hbase : 0 < 1+t := by positivity [ht.1]
  have hpow : 0 < (1+t)^3 := pow_pos hbase _
  have hl := one_sub_inv_le_log_of_pos (div_pos hpow hd)
  rw [inv_div,log_div hpow.ne' hd.ne',log_pow] at hl
  have hcap : (1+t)^3 ≤ 8 := by
    have h := pow_le_pow_left₀ hbase.le (show 1+t ≤ 2 by linarith [ht.2]) 3
    norm_num at h ⊢
    exact h
  have hquad : t^2/4 ≤ 1 - (1+3*t)/(1+t)^3 := by
    rw [le_sub_iff_add_le',← mul_le_mul_iff_right₀ hpow]
    rw [mul_add,mul_comm ((1+t)^3) ((1+3*t)/(1+t)^3),div_mul_cancel₀ _ hpow.ne',mul_one]
    have h := mul_le_mul_of_nonneg_left hcap (by positivity : 0 ≤ t^2/4)
    nlinarith [mul_nonneg ht.1.le (sq_nonneg t)]
  rw [log_div (dispersion_pos ht.1.le z).ne' hΓ.ne']
  push_cast at hl
  linarith [gamma_log_gap ht.1.le]

/-- The Gamma normalizer is continuous at all nonnegative reciprocal shapes. -/
theorem normalizer_continuous {t : ℝ} (ht : 0 ≤ t) : ContinuousAt normalizer t := by
  have hg : ContinuousAt Gamma (1+t) :=
    (differentiableAt_Gamma fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m]).continuousAt
  exact hg.comp (show ContinuousAt (fun u : ℝ ↦ 1+u) t by fun_prop)

/-- The normalizing Gamma factor tends to one at reciprocal shape zero. -/
theorem normalizer_limit_zero : Tendsto normalizer (𝓝 0) (𝓝 1) := by
  simpa only [normalizer,add_zero,Gamma_one] using (normalizer_continuous (le_refl (0 : ℝ))).tendsto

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

private theorem value_nonneg {n : ℕ} (x : Fin n → ℝ) {p : Chart} (hp : p ∈ finite) :
    0 ≤ value x p := by
  unfold value likelihood
  have h := mul_pos hp.2.1 (norm_pos hp.2.2.1.1.le)
  positivity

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
    (i : Fin n) {r : ℝ} (hr : 1 ≤ r) (hd : r ≤ |x i - p.1|/p.2.1) :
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

/-- On a positive superlevel, localization away from zero width also
localizes the join and bounds width from above. -/
private theorem localized_superlevel {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a δ : ℝ} (ha : 0 < a) (hδ : 0 < δ) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      ∀ p ∈ finite, a ≤ value x p → δ ≤ p.2.1 → p ∈ K := by
  obtain ⟨g,hg,hgmin⟩ := norm_lower
  have hpeak {p : Chart} (hp : p ∈ finite) :
      (p.2.1 * normalizer p.2.2.1)⁻¹ ^ n ≤ (p.2.1 * g)⁻¹ ^ n :=
    pow_le_pow_left₀ (inv_nonneg.mpr (mul_pos hp.2.1 (norm_pos hp.2.2.1.1.le)).le)
      (inv_anti₀ (mul_pos hp.2.1 hg) (mul_le_mul_of_nonneg_left
        (hgmin _ ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩) hp.2.1.le)) _
  have hlim : Tendsto (fun S : ℝ ↦ (S*g)⁻¹ ^ n) atTop (𝓝 0) := by
    simpa only [zero_pow hn.ne',Function.comp_def,id_eq] using
      (tendsto_inv_atTop_zero.comp (tendsto_id.atTop_mul_const hg)).pow n
  obtain ⟨M,hM⟩ := eventually_atTop.mp (hlim.eventually (gt_mem_nhds ha))
  let B := max M 1
  have hB : 0 < B := zero_lt_one.trans_le (le_max_right _ _)
  let C := (δ*g)⁻¹ ^ n
  have hC : 0 < C := pow_pos (inv_pos.mpr (mul_pos hδ hg)) _
  obtain ⟨r,hr⟩ := eventually_atTop.mp
    (tendsto_exp_neg_atTop_nhds_zero.eventually (gt_mem_nhds (div_pos ha hC)))
  let R := max r 1
  let i : Fin n := ⟨0,hn⟩
  refine ⟨Icc (x i-R*B) (x i+R*B) ×ˢ Icc δ B ×ˢ Icc 0 1 ×ˢ Icc (-1) 1,
    isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)),?_,?_⟩
  · intro p hp
    exact ⟨mem_univ _,hδ.trans_le hp.2.1.1,hp.2.2⟩
  intro p hp hv hpδ
  have hpB : p.2.1 ≤ B := by
    by_contra! h
    exact (hM _ ((le_max_left M _).trans h.le)).not_ge
      (hv.trans ((value_le_peak x hp).trans (hpeak hp)))
  have hdist : |x i-p.1| ≤ R*B := by
    by_contra! h
    have hR : 1 ≤ R := le_max_right _ _
    have hratio : R ≤ |x i-p.1|/p.2.1 := (le_div_iff₀ hp.2.1).2
      ((mul_le_mul_of_nonneg_left hpB (zero_le_one.trans hR)).trans h.le)
    have hpeakC : (p.2.1 * g)⁻¹ ^ n ≤ C := pow_le_pow_left₀
      (inv_nonneg.mpr (mul_pos hp.2.1 hg).le)
      (inv_anti₀ (mul_pos hδ hg) (mul_le_mul_of_nonneg_right hpδ hg.le)) _
    have hexp : C * exp (-R) < a := by
      have h := hr R (le_max_left _ _)
      simpa only [mul_comm C] using (lt_div_iff₀ hC).mp h
    exact hexp.not_ge (hv.trans ((value_le_exp x hp i hR hratio).trans
      (mul_le_mul_of_nonneg_right ((hpeak hp).trans hpeakC) (exp_pos _).le)))
  obtain ⟨hl,hu⟩ := abs_le.mp hdist
  exact ⟨⟨by linarith,by linarith⟩,⟨hpδ,hpB⟩,
    ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩,⟨hp.2.2.2.1.le,hp.2.2.2.2.le⟩⟩

/-- A nonconstant sample forces a fixed residual away from zero,
independently of the join. -/
theorem nonconstant_superlevel {n : ℕ} {x : Fin n → ℝ}
    (hx : ∃ i j, x i ≠ x j) {a : ℝ} (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧ {p ∈ finite | a ≤ value x p} ⊆ K := by
  obtain ⟨i,j,hij⟩ := hx
  let d := |x i-x j|/2
  have hd : 0 < d := half_pos (abs_pos.mpr (sub_ne_zero.mpr hij))
  have hr (c : ℝ) : ∃ k, d ≤ |x k-c| := by
    by_cases h : d ≤ |x i-c|
    · exact ⟨i,h⟩
    · refine ⟨j,?_⟩
      have htri := abs_sub_le (x i) c (x j)
      rw [abs_sub_comm c (x j)] at htri
      dsimp [d] at *
      linarith
  obtain ⟨δ,hδ,hw⟩ := width_lower x ha hd
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  obtain ⟨K,hK,hKC,hsub⟩ := localized_superlevel hn x ha hδ
  exact ⟨K,hK,hKC,fun p hp ↦ hsub p hp.1 hp.2 (hw p hp.1 hp.2 (hr p.1))⟩

/-- If the data agree at the symmetric join, the likelihood diverges along
scale collapse at reciprocal shape one. This path also holds that mean. -/
theorem constant_collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (hx : ∀ i, x i = c) :
    (∀ u > (0 : ℝ), (c,u⁻¹,1,0) ∈ finite ∩ heldMean c) ∧
    Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop := by
  constructor
  · intro u hu
    refine ⟨⟨mem_univ _,inv_pos.mpr hu,by norm_num,by norm_num⟩,?_⟩
    simp [heldMean]
  · have he : (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) = fun u : ℝ ↦ u^n := by
      funext u
      have hΓ : normalizer 1 = 1 := by norm_num [normalizer, Gamma_add_one, Gamma_one]
      simp [value,likelihood,ratio,hx,hΓ]
    rw [he]
    exact tendsto_pow_atTop hn.ne'

private theorem no_max_of_collapse {n : ℕ} {x : Fin n → ℝ} {c : ℝ}
    {D : Set Chart} (hn : 0 < n) (hx : ∀ i, x i = c)
    (hD : finite ∩ heldMean c ⊆ D) :
    ¬ ∃ p ∈ D, IsMaxOn (value x) D p := by
  rintro ⟨p,_,hm⟩
  obtain ⟨hu,hlim⟩ := constant_collapse hn hx
  obtain ⟨u,hu₀,hv⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (hlim.eventually (eventually_gt_atTop (value x p)))).exists
  exact hv.not_ge (hm (hD (hu u hu₀)))

/-- On a constant sample equal to the held mean the scale can collapse
and there is no finite maximizing parameter. -/
theorem heldMean_no_max_on_collapse {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hn : 0 < n) (hx : ∀ i, x i = μ) :
    ¬ ∃ p ∈ finite ∩ heldMean μ, IsMaxOn (value x) (finite ∩ heldMean μ) p :=
  no_max_of_collapse hn hx Subset.rfl

/-- Every constant nonempty sample has unbounded likelihood in the
all-free fit, and hence no finite maximizing parameter. -/
theorem allFree_no_max_on_collapse {n : ℕ} {x : Fin n → ℝ} {c : ℝ}
    (hn : 0 < n) (hx : ∀ i, x i = c) :
    Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ finite, IsMaxOn (value x) finite p :=
  ⟨(constant_collapse hn hx).2,no_max_of_collapse hn hx inter_subset_left⟩

/-- Gamma moments are continuous on the closed nonnegative shape interval. -/
theorem moment_cont (j : ℝ) (hj : 0 < j) {t : ℝ} (ht : 0 ≤ t) :
    ContinuousAt (moment j) t := by
  have h : ContinuousAt (fun u : ℝ ↦ normalizer (j*u)) t :=
    (normalizer_continuous (mul_nonneg hj.le ht)).comp (show ContinuousAt (fun u : ℝ ↦ j*u) t by fun_prop)
  exact h.div (continuousAt_const.mul (normalizer_continuous ht)) (mul_pos hj (norm_pos ht)).ne'

/-- At fixed skew the dispersion extends continuously to the uniform end. -/
theorem continuous_dispersion {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    ContinuousAt (fun u : ℝ ↦ dispersion u z) t := by
  have h₂ := moment_cont 2 (by norm_num) ht
  have h₃ := moment_cont 3 (by norm_num) ht
  unfold dispersion
  fun_prop

/-- Finite scaled observation distances are nonnegative. -/
theorem ratio_nonneg {x c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    0 ≤ ratio x c S z :=
  (div_nonneg (abs_nonneg _) hS.le).trans (ratio_ge hS hz)

private theorem dispersion_cont {p : ℝ × ℝ} (ht : 0 ≤ p.1) :
    ContinuousAt (fun q : ℝ × ℝ ↦ dispersion q.1 q.2) p := by
  have h2 := (moment_cont 2 (by norm_num) ht).comp continuous_fst.continuousAt
  have h3 := (moment_cont 3 (by norm_num) ht).comp continuous_fst.continuousAt
  unfold dispersion
  exact (h3.add (((h3.const_mul 3).sub ((h2.pow 2).const_mul 4)).mul
    (continuous_snd.continuousAt.pow 2))).sqrt

/-- Holding a positive sd gives compact localization also for constant
samples and for all feasible skews simultaneously. -/
theorem heldSd_superlevel {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ a : ℝ} (hσ : 0 < σ) (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      {p ∈ finite ∩ heldSd σ | a ≤ value x p} ⊆ K := by
  let D := Icc (0 : ℝ) 1 ×ˢ Icc (-1 : ℝ) 1
  have hD : IsCompact D := isCompact_Icc.prod isCompact_Icc
  have hne : D.Nonempty := ⟨(0,0),by norm_num [D]⟩
  have hc : ContinuousOn (fun q : ℝ × ℝ ↦ dispersion q.1 q.2) D :=
    fun _ h ↦ (dispersion_cont h.1.1).continuousWithinAt
  obtain ⟨q,_,hm⟩ := hD.exists_isMaxOn hne hc
  let M := max 1 (dispersion q.1 q.2)
  have hM : 0 < M := zero_lt_one.trans_le (le_max_left _ _)
  let δ := 2*σ/M
  have hδ : 0 < δ := div_pos (mul_pos two_pos hσ) hM
  obtain ⟨K,hK,hKC,hsub⟩ := localized_superlevel hn x ha hδ
  refine ⟨K,hK,hKC,?_⟩
  intro p hp
  have hf : p ∈ finite := hp.1.1
  apply hsub p hf hp.2
  have hw : dispersion p.2.2.1 p.2.2.2 ≤ M :=
    (hm (show p.2.2 ∈ D from
      ⟨⟨hf.2.2.1.1.le,hf.2.2.1.2⟩,⟨hf.2.2.2.1.le,hf.2.2.2.2.le⟩⟩)).trans
      (le_max_right _ _)
  have he : p.2.1 * dispersion p.2.2.1 p.2.2.2 / 2 = σ := hp.1.2
  apply (div_le_iff₀ hM).mpr
  linarith [mul_le_mul_of_nonneg_left hw hf.2.1.le]

/-- A nonzero residual to the imposed mean prevents scale escape,
including when every observation agrees away from that mean. -/
theorem heldMean_superlevel {n : ℕ} (x : Fin n → ℝ)
    {μ a : ℝ} (hx : ∃ i, x i ≠ μ) (ha : 0 < a) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      {p ∈ finite ∩ heldMean μ | a ≤ value x p} ⊆ K := by
  obtain ⟨i,hi⟩ := hx
  let d := |x i-μ|/2
  have hd : 0 < d := half_pos (abs_pos.mpr (sub_ne_zero.mpr hi))
  have hc : ContinuousOn (fun t ↦ |moment 2 t|) (Icc (0 : ℝ) 1) :=
    fun _ ht ↦ (moment_cont 2 two_pos ht.1).abs.continuousWithinAt
  obtain ⟨t,_,hm⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr zero_le_one) hc
  let C := max 1 |moment 2 t|
  have hC : 0 < C := zero_lt_one.trans_le (le_max_left _ _)
  obtain ⟨δ,hδ,hw⟩ := width_lower x ha hd
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  obtain ⟨K,hK,hKC,hsub⟩ := localized_superlevel hn x ha (lt_min hδ (div_pos hd hC))
  refine ⟨K,hK,hKC,?_⟩
  intro p hp
  have hf : p ∈ finite := hp.1.1
  apply hsub p hf hp.2
  by_cases h : d/C ≤ p.2.1
  · exact (min_le_right _ _).trans h
  apply (min_le_left _ _).trans
  apply hw p hf hp.2
  refine ⟨i,?_⟩
  have he : p.1 + moment 2 p.2.2.1 * p.2.2.2 * p.2.1 = μ := hp.1.2
  have hcm : |p.1-μ| ≤ C*p.2.1 := by
    rw [show p.1-μ = -(moment 2 p.2.2.1 * p.2.2.2 * p.2.1) by linarith,
      abs_neg,abs_mul,abs_mul,abs_of_pos hf.2.1]
    apply mul_le_mul_of_nonneg_right _ hf.2.1.le
    calc
      _ ≤ |moment 2 p.2.2.1| * 1 :=
        mul_le_mul_of_nonneg_left (abs_le.mpr ⟨hf.2.2.2.1.le,hf.2.2.2.2.le⟩) (abs_nonneg _)
      _ ≤ C := by
        rw [mul_one]
        exact (hm ⟨hf.2.2.1.1.le,hf.2.2.1.2⟩).trans (le_max_right _ _)
  have hsmall := (lt_div_iff₀ hC).mp (lt_of_not_ge h)
  dsimp [d] at *
  linarith [abs_sub_le (x i) p.1 μ]

/-- The finite likelihood is continuous even at observation joins. -/
theorem continuous_value {n : ℕ} (x : Fin n → ℝ) : ContinuousOn (value x) finite := by
  intro p hp
  have hS : 0 < p.2.1 := hp.2.1
  have ht : 0 < p.2.2.1 := hp.2.2.1.1
  have hz := hp.2.2.2
  have hl : 0 < p.2.1*((1-p.2.2.2)/2) := mul_pos hS (by linarith [hz.2])
  have hr : 0 < p.2.1*((1+p.2.2.2)/2) := mul_pos hS (by linarith [hz.1])
  have hc : ContinuousAt (fun q : Chart ↦ normalizer q.2.2.1) p :=
    (normalizer_continuous ht.le).comp (g := normalizer) (f := fun q : Chart ↦ q.2.2.1) (show ContinuousAt (fun q : Chart ↦ q.2.2.1) p by fun_prop)
  have hpeak : ContinuousAt (fun q : Chart ↦ (q.2.1*normalizer q.2.2.1)⁻¹ ^ n) p := by
    fun_prop (disch := exact (mul_pos hS (norm_pos ht.le)).ne')
  have hratio (i : Fin n) : ContinuousAt (fun q : Chart ↦ ratio (x i) q.1 q.2.1 q.2.2.2) p := by
    unfold ratio
    fun_prop (disch := first | exact hl.ne' | exact hr.ne')
  have hsum : ContinuousAt (fun q : Chart ↦ ∑ i, ratio (x i) q.1 q.2.1 q.2.2.2 ^ (1/q.2.2.1)) p := by
    apply tendsto_finsetSum Finset.univ
    intro i _
    exact (continuousAt_rpow _ (Or.inr (one_div_pos.mpr ht))).comp₂
      (hratio i) (by fun_prop (disch := exact ht.ne')) |>.tendsto
  exact (hpeak.mul hsum.neg.rexp).continuousWithinAt

/-- The upper interval endpoint must contain the sample at every
positive-likelihood uniform limit. The estimate permits moving skew,
including both limiting ends. -/
theorem uniform_outside_right {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (i : Fin n) (hi : c+S*((1+z)/2) < x i) :
    Tendsto (value x ∘ p) atTop (𝓝 0) := by
  let F (q : Chart) := q.2.1*((1+q.2.2.2)/2)
  let U (q : Chart) := x i-q.1
  obtain ⟨r,hr,hr'⟩ : ∃ r : ℝ, 1 < r ∧ r*F (c,S,0,z) < U (c,S,0,z) := by
    have hf : 0 ≤ F (c,S,0,z) := mul_nonneg hS.le (by linarith [hz.1])
    by_cases h : F (c,S,0,z) = 0
    · exact ⟨2,by norm_num,by rw [h,mul_zero]; dsimp [F,U] at h ⊢; linarith [hi]⟩
    · have hh : 0 < F (c,S,0,z) := lt_of_le_of_ne hf (Ne.symm h)
      have hq : 1 < U (c,S,0,z)/F (c,S,0,z) :=
        (lt_div_iff₀ hh).mpr (by dsimp [U,F]; linarith)
      obtain ⟨r,hr,hq'⟩ := exists_between hq
      exact ⟨r,hr,(lt_div_iff₀ hh).mp hq'⟩
  have hU : Tendsto (U ∘ p) atTop (𝓝 (U (c,S,0,z))) :=
    ((show Continuous U by unfold U; fun_prop).tendsto _).comp hlim
  have hF : Tendsto (F ∘ p) atTop (𝓝 (F (c,S,0,z))) :=
    ((show Continuous F by unfold F; fun_prop).tendsto _).comp hlim
  have hratio : ∀ᶠ j in atTop, r ≤ ratio (x i) (p j).1 (p j).2.1 (p j).2.2.2 := by
    have h := (hU.sub (hF.const_mul r)).eventually (lt_mem_nhds (sub_pos.mpr hr'))
    filter_upwards [h] with j hj
    have hpos : 0 < F (p j) := mul_pos (hp j).2.1 (by linarith [(hp j).2.2.2.1])
    apply le_max_of_le_right
    exact (le_div_iff₀ hpos).mpr (sub_pos.mp hj).le
  have ht := (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto
    (c,S,(0:ℝ),z) |>.comp hlim
  have ht' : Tendsto (fun j ↦ (p j).2.2.1) atTop (𝓝[>] (0:ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ht,.of_forall fun j ↦ (hp j).2.2.1.1⟩
  have hpower : Tendsto (fun j ↦ r^(1/(p j).2.2.1)) atTop atTop := by
    simpa only [Function.comp_def,one_div] using
      (tendsto_rpow_atTop_of_base_gt_one r hr).comp (tendsto_inv_nhdsGT_zero.comp ht')
  have hsmall := tendsto_exp_neg_atTop_nhds_zero.comp hpower
  have hwidth : Tendsto (fun j ↦ (p j).2.1) atTop (𝓝 S) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
  have hΓ := (normalizer_continuous (le_refl (0 : ℝ))).tendsto.comp ht
  have hpeak := ((hwidth.mul hΓ).inv₀ (mul_pos hS (norm_pos (le_refl (0 : ℝ)))).ne').pow n
  have hh := hpeak.mul hsmall
  rw [mul_zero] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
  · exact .of_forall fun j ↦ value_nonneg x (hp j)
  · filter_upwards [hratio] with j hj
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg
      (inv_nonneg.mpr (mul_pos (hp j).2.1 (norm_pos (hp j).2.2.1.1.le)).le) _)
    apply exp_le_exp.mpr
    apply neg_le_neg
    calc
      _ ≤ (ratio (x i) (p j).1 (p j).2.1 (p j).2.2.2)^(1/(p j).2.2.1) :=
        rpow_le_rpow (zero_le_one.trans hr.le) hj (one_div_pos.mpr (hp j).2.2.1.1).le
      _ ≤ _ := Finset.single_le_sum (fun k _ ↦ rpow_nonneg
        ((div_nonneg (abs_nonneg _) (hp j).2.1.le).trans
          (ratio_ge (hp j).2.1 (hp j).2.2.2)) _) (Finset.mem_univ i)

/-- At a positive-width uniform limit the peak bounds all paths,
including paths with degenerate skew. -/
theorem uniform_peak_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z))) :
    ∀ A > S⁻¹ ^ n, ∀ᶠ j in atTop, value x (p j) < A := by
  have ht : Tendsto (fun j ↦ (p j).2.2.1) atTop (𝓝 (0 : ℝ)) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hlim
  have hwidth : Tendsto (fun j ↦ (p j).2.1) atTop (𝓝 S) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
  have hΓ : Tendsto (fun j ↦ normalizer (p j).2.2.1) atTop (𝓝 1) := by
    simpa only [normalizer,add_zero,Gamma_one,Function.comp_def] using
      (normalizer_continuous (le_refl (0 : ℝ))).tendsto.comp ht
  have hpeak := ((hwidth.mul hΓ).inv₀ (mul_pos hS one_pos).ne').pow n
  rw [mul_one] at hpeak
  intro A hA
  exact (hpeak.eventually (gt_mem_nhds hA)).mono fun j hj ↦
    (value_le_peak x (hp j)).trans_lt hj

/-- Reflection switches the half orientations with unchanged likelihood. -/
theorem reflect_value {n : ℕ} (x : Fin n → ℝ) (p : Chart) :
    value (fun i ↦ -x i) (-p.1,p.2.1,p.2.2.1,-p.2.2.2) = value x p := by
  have hratio (i : Fin n) :
      ratio (-x i) (-p.1) p.2.1 (-p.2.2.2) = ratio (x i) p.1 p.2.1 p.2.2.2 := by
    unfold ratio
    rw [show -p.1 - -x i = x i-p.1 by ring,
      show -x i - -p.1 = p.1-x i by ring,
      show 1 - -p.2.2.2 = 1+p.2.2.2 by ring,
      show 1 + -p.2.2.2 = 1-p.2.2.2 by ring, max_comm]
  simp only [value,likelihood,hratio]

/-- A positive sample residual beyond the left uniform endpoint forces
the likelihood to zero, including at limiting endpoint skews. -/
theorem uniform_outside_left {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (i : Fin n) (hi : x i < c-S*((1-z)/2)) :
    Tendsto (value x ∘ p) atTop (𝓝 0) := by
  let Q (q : Chart) : Chart := (-q.1,q.2.1,q.2.2.1,-q.2.2.2)
  have hQ : Continuous Q := by unfold Q; fun_prop
  have hQr : ∀ j, Q (p j) ∈ finite := by
    intro j
    refine ⟨mem_univ _,(hp j).2.1,(hp j).2.2.1,?_⟩
    exact ⟨by linarith [(hp j).2.2.2.2],by linarith [(hp j).2.2.2.1]⟩
  have hlimQ : Tendsto (Q ∘ p) atTop (𝓝 (-c,S,0,-z)) := (hQ.tendsto _).comp hlim
  have hneg : -z ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hz.2],by linarith [hz.1]⟩
  have h := uniform_outside_right (fun k ↦ -x k) hS hneg hQr hlimQ i (by linarith)
  exact h.congr fun j ↦ reflect_value x (p j)

/-- At a positive uniform limit the entire sample belongs to the
limiting interval, also when the join is an endpoint. -/
theorem uniform_support {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S z B : ℝ} (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,0,z)))
    (hB : 0 < B) (hv : Tendsto (value x ∘ p) atTop (𝓝 B)) :
    ∀ i, x i ∈ Icc (c-S*((1-z)/2)) (c+S*((1+z)/2)) := by
  intro i
  exact ⟨le_of_not_gt fun hi ↦ hB.ne' (tendsto_nhds_unique hv
    (uniform_outside_left x hS hz hp hlim i hi)),
    le_of_not_gt fun hi ↦ hB.ne' (tendsto_nhds_unique hv
      (uniform_outside_right x hS hz hp hlim i hi))⟩

@[simp]
theorem dispersion_zero (z : ℝ) : dispersion 0 z = sqrt (1/3) := by
  norm_num [dispersion,moment,normalizer,Gamma_one]

/-- A held mean persists under any finite-width chart limit. -/
theorem heldMean_preserved {p : ℕ → Chart} {b : Chart} {μ : ℝ}
    (hp : ∀ j, p j ∈ finite) (hμ : ∀ j, p j ∈ heldMean μ)
    (hb : Tendsto p atTop (𝓝 b)) : b ∈ heldMean μ := by
  have ht : Tendsto (fun j ↦ (p j).2.2.1) atTop (𝓝 b.2.2.1) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hb
  have ht₀ := ge_of_tendsto ht (.of_forall fun j ↦ (hp j).2.2.1.1.le)
  have hk : ContinuousAt (fun q : Chart ↦ moment 2 q.2.2.1) b :=
    (moment_cont 2 two_pos ht₀).comp (g := moment 2) (f := fun q : Chart ↦ q.2.2.1)
      (by fun_prop)
  have h : ContinuousAt (fun q : Chart ↦ q.1+moment 2 q.2.2.1*q.2.2.2*q.2.1) b := by
    fun_prop
  exact tendsto_nhds_unique (h.tendsto.comp hb)
    ((tendsto_const_nhds (x := μ)).congr fun j ↦ (hμ j).symm)

/-- Held sd persists in real-coordinate limits, even at reciprocal
shape zero or at degenerate skew. -/
theorem heldSd_preserved {p : ℕ → Chart} {b : Chart} {σ : ℝ}
    (hp : ∀ j, p j ∈ finite) (hσ : ∀ j, p j ∈ heldSd σ)
    (hb : Tendsto p atTop (𝓝 b)) : b ∈ heldSd σ := by
  have ht : Tendsto (fun j ↦ (p j).2.2.1) atTop (𝓝 b.2.2.1) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hb
  have ht₀ := ge_of_tendsto ht (.of_forall fun j ↦ (hp j).2.2.1.1.le)
  have hW : ContinuousAt (fun q : Chart ↦ dispersion q.2.2.1 q.2.2.2) b :=
    (dispersion_cont ht₀).comp (f := fun q : Chart ↦ q.2.2) (g := fun q : ℝ × ℝ ↦ dispersion q.1 q.2)
      (show ContinuousAt (fun q : Chart ↦ q.2.2) b by fun_prop)
  have h : ContinuousAt (fun q : Chart ↦ q.2.1*dispersion q.2.2.1 q.2.2.2/2) b := by
    fun_prop
  exact tendsto_nhds_unique (h.tendsto.comp hb)
    ((tendsto_const_nhds (x := σ)).congr fun j ↦ (hσ j).symm)

/-- The two extreme losses have a skew-uniform lower bound. The estimate
holds even if the join lies outside the sample range. -/
theorem extreme_pair_bound {L H c S t z : ℝ} (hLH : L ≤ H) (hS : 0 < S)
    (ht : t ∈ Ioc (0 : ℝ) 1) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ((H-L)/S)^(1/t) ≤
      ((1-z)/2)*(ratio L c S z)^(1/t) + ((1+z)/2)*(ratio H c S z)^(1/t) := by
  let w := (1-z)/2
  let v := (1+z)/2
  have hw : 0 < w := by dsimp [w]; linarith [hz.2]
  have hv : 0 < v := by dsimp [v]; linarith [hz.1]
  have hsum : w+v = 1 := by dsimp [w,v]; ring
  have he : 1 ≤ 1/t := (le_div_iff₀ ht.1).mpr (by simpa using ht.2)
  have hr (x : ℝ) : 0 ≤ ratio x c S z :=
    (div_nonneg (abs_nonneg _) hS.le).trans (ratio_ge hS hz)
  have hl : (c-L)/S ≤ w*ratio L c S z := by
    calc
      (c-L)/S = w*((c-L)/(S*w)) := by field_simp
      _ ≤ _ := mul_le_mul_of_nonneg_left (le_max_left _ _) hw.le
  have hh : (H-c)/S ≤ v*ratio H c S z := by
    calc
      (H-c)/S = v*((H-c)/(S*v)) := by field_simp
      _ ≤ _ := mul_le_mul_of_nonneg_left (le_max_right _ _) hv.le
  have hb : (H-L)/S ≤ w*ratio L c S z+v*ratio H c S z := by
    rw [show H-L=(c-L)+(H-c) by ring,add_div]
    exact add_le_add hl hh
  refine (rpow_le_rpow (div_nonneg (sub_nonneg.mpr hLH) hS.le) hb (one_div_pos.mpr ht.1).le).trans ?_
  simpa only [smul_eq_mul] using
    (convexOn_rpow he).2 (hr L) (hr H) hw.le hv.le hsum

/-- Upper bound at a finite-shape right half limit, assigning zero
penalty to every contact. This bound applies to the joint shape-skew
approach regardless of how it approaches the limiting join. -/
private theorem rightHalf_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,1))) :
    ∀ A > (S * normalizer t)⁻¹ ^ n * exp (-∑ i, (max (x i-c) 0 / S)^(1/t)),
      ∀ᶠ j in atTop, value x (p j) < A := by
  let b : Chart := (c,S,t,1)
  let broad (q : Chart) := q.2.1*((1+q.2.2.2)/2)
  let r (i : Fin n) (q : Chart) := max (x i-q.1) 0 / broad q
  have hbroad : broad b = S := by simp [b,broad]
  have hr (i : Fin n) : ContinuousAt (r i) b := by
    have hbd : broad b ≠ 0 := hbroad ▸ hS.ne'
    unfold r broad at *
    fun_prop (disch := exact hbd)
  have hsum : ContinuousAt (fun q : Chart ↦ ∑ i, (r i q)^(1/q.2.2.1)) b := by
    apply tendsto_finsetSum Finset.univ
    intro i _
    exact ((continuousAt_rpow _ (Or.inr (one_div_pos.mpr ht))).comp₂
      (hr i) (by fun_prop (disch := exact ht.ne'))).tendsto
  have hnorm : ContinuousAt (fun q : Chart ↦ normalizer q.2.2.1) b :=
    (normalizer_continuous ht.le).comp (g := normalizer) (f := fun q : Chart ↦ q.2.2.1) (show ContinuousAt (fun q : Chart ↦ q.2.2.1) b by fun_prop)
  have hpeak : ContinuousAt (fun q : Chart ↦ (q.2.1*normalizer q.2.2.1)⁻¹ ^ n) b := by
    fun_prop (disch := exact (mul_pos hS (norm_pos ht.le)).ne')
  have h := ((hpeak.mul hsum.neg.rexp).tendsto.comp hlim)
  have hbroad' : ∀ i, r i b = max (x i-c) 0 / S := fun i ↦ by
    simp only [r,b,hbroad]
  change Tendsto (fun j ↦ ((p j).2.1*normalizer (p j).2.2.1)⁻¹ ^ n *
    exp (-∑ i, (r i (p j))^(1/(p j).2.2.1))) atTop
      (𝓝 ((S*normalizer t)⁻¹ ^ n * exp (-∑ i, (r i b)^(1/t)))) at h
  simp only [hbroad'] at h
  intro A hA
  filter_upwards [h.eventually (gt_mem_nhds hA)] with j hj
  refine lt_of_le_of_lt ?_ hj
  unfold value likelihood
  refine mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg ?_))
    (pow_nonneg (inv_nonneg.mpr (mul_pos (hp j).2.1 (norm_pos (hp j).2.2.1.1.le)).le) _)
  apply Finset.sum_le_sum
  intro i _
  have hbd : 0 < broad (p j) := mul_pos (hp j).2.1 (by linarith [(hp j).2.2.2.1])
  apply rpow_le_rpow (div_nonneg (le_max_right _ _) hbd.le) _ (one_div_pos.mpr (hp j).2.2.1.1).le
  change max (x i-(p j).1) 0 / broad (p j) ≤ _
  rcases le_total (p j).1 (x i) with hc | hc
  · rw [max_eq_left (sub_nonneg.mpr hc)]
    exact le_max_right _ _
  · rw [max_eq_right (sub_nonpos.mpr hc),zero_div]
    exact (div_nonneg (abs_nonneg _) (hp j).2.1.le).trans (ratio_ge (hp j).2.1 (hp j).2.2.2)

private theorem peak_limit {ι : Type*} {l : Filter ι} {S t : ℝ} {s τ : ι → ℝ} (n : ℕ)
    (hS : 0 < S) (ht : 0 ≤ t) (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) :
    Tendsto (fun j ↦ (s j*normalizer (τ j))⁻¹ ^ n) l (𝓝 ((S*normalizer t)⁻¹ ^ n)) :=
  ((hs.mul ((normalizer_continuous ht).tendsto.comp hτ)).inv₀ (mul_pos hS (norm_pos ht)).ne').pow n

/-- Supported right half face in product likelihood units. -/
noncomputable def rightHalf {n : ℕ} (x : Fin n → ℝ) (c S t : ℝ) : ℝ := by
  classical
  exact if ∀ i, c ≤ x i then
    (S*normalizer t)⁻¹ ^ n * exp (-∑ i, ((x i-c)/S)^(1/t))
  else 0

/-- The supported left half face is the reflection of the right half. -/
noncomputable def leftHalf {n : ℕ} (x : Fin n → ℝ) (c S t : ℝ) : ℝ :=
  rightHalf (fun i ↦ -x i) (-c) S t

/-- At positive width and finite shape the supported right half has
its unique best join at the lowest observation. -/
theorem rightHalf_join_best {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {S t : ℝ}
    (hS : 0 < S) (ht : 0 < t) (hmin : ∀ k, x i ≤ x k) (c : ℝ) :
    rightHalf x c S t ≤ rightHalf x (x i) S t ∧
      (rightHalf x c S t = rightHalf x (x i) S t ↔ c = x i) := by
  classical
  have hPk : 0 < (S*normalizer t)⁻¹ ^ n :=
    pow_pos (inv_pos.mpr (mul_pos hS (norm_pos ht.le))) _
  have hpos : 0 < rightHalf x (x i) S t := by
    rw [rightHalf,ite_eq_left hmin]
    exact mul_pos hPk (exp_pos _)
  have hb {c : ℝ} (hne : c ≠ x i) : rightHalf x c S t < rightHalf x (x i) S t := by
    by_cases hc : ∀ k, c ≤ x k
    · have hl : c < x i := lt_of_le_of_ne (hc i) hne
      have hsum : (∑ k, ((x k-x i)/S)^(1/t)) < ∑ k, ((x k-c)/S)^(1/t) := by
        apply Finset.sum_lt_sum_of_nonempty ⟨i,Finset.mem_univ _⟩
        intro j _
        exact rpow_lt_rpow (div_nonneg (sub_nonneg.mpr (hmin j)) hS.le)
          (div_lt_div_of_pos_right (sub_lt_sub_left hl (x j)) hS) (one_div_pos.mpr ht)
      simp only [rightHalf,ite_eq_left hc,ite_eq_left hmin]
      exact mul_lt_mul_of_pos_left (exp_lt_exp.mpr (neg_lt_neg hsum)) hPk
    · simpa only [rightHalf,ite_eq_right hc] using hpos
  by_cases h : c = x i
  · subst c
    simp
  · exact ⟨(hb h).le,⟨fun h' ↦ ((hb h).ne h').elim,fun h' ↦ (h h').elim⟩⟩

/-- The left half is optimized at the largest observation. -/
theorem leftHalf_join_best {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {S t : ℝ}
    (hS : 0 < S) (ht : 0 < t) (hmax : ∀ k, x k ≤ x i) (c : ℝ) :
    leftHalf x c S t ≤ leftHalf x (x i) S t ∧
      (leftHalf x c S t = leftHalf x (x i) S t ↔ c = x i) := by
  simpa only [leftHalf,neg_inj] using
    rightHalf_join_best (fun k ↦ -x k) i hS ht (fun k ↦ neg_le_neg (hmax k)) (-c)

/-- If every observation stays on the broad side, moving joins, widths,
shapes and skews reach the unpenalized right half likelihood. -/
theorem rightHalf_moving_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {cs s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t)
    (hx : ∀ᶠ j in l, ∀ i, cs j ≤ x i) (hx₀ : ∀ i, c ≤ x i) (hc : Tendsto cs l (𝓝 c))
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 1))
    (hp : ∀ᶠ j in l, (cs j,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (cs j,s j,τ j,z j)) l (𝓝 (rightHalf x c S t)) := by
  classical
  have hw : Tendsto (fun j ↦ (1+z j)/2) l (𝓝 1) := by
    have h := (hz.const_add 1).div_const 2
    norm_num at h
    exact h
  have hb := hs.mul hw
  rw [mul_one] at hb
  have hτ' : Tendsto (fun j ↦ 1/τ j) l (𝓝 (1/t)) := tendsto_const_nhds.div hτ ht.ne'
  have hpow (i : Fin n) : Tendsto (fun j ↦ ((x i-cs j)/(s j*((1+z j)/2)))^(1/τ j)) l
      (𝓝 (((x i-c)/S)^(1/t))) :=
    ((tendsto_const_nhds.sub hc).div hb hS.ne').rpow hτ' (Or.inr (one_div_pos.mpr ht))
  have hh := (peak_limit n hS ht.le hs hτ).mul
    ((tendsto_finsetSum Finset.univ fun i _ ↦ hpow i).neg.rexp)
  rw [rightHalf,ite_eq_left hx₀]
  apply hh.congr'
  filter_upwards [hp,hx] with j hj hjx
  apply congrArg (((s j*normalizer (τ j))⁻¹ ^ n) * ·)
  apply congrArg (fun r : ℝ ↦ exp (-r))
  apply Finset.sum_congr rfl
  intro i _
  have hleft : 0 ≤ (1-z j)/2 := by linarith [hj.2.2.2.2]
  have hright : 0 ≤ (1+z j)/2 := by linarith [hj.2.2.2.1]
  rw [ratio,max_eq_right ((div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hjx i))
    (mul_nonneg hj.2.1.le hleft)).trans (div_nonneg (sub_nonneg.mpr (hjx i))
      (mul_nonneg hj.2.1.le hright)))]

/-- The constant-join specialization permits exact observation ties. -/
theorem rightHalf_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t) (hx : ∀ i, c ≤ x i)
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 1))
    (hp : ∀ᶠ j in l, (c,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (c,s j,τ j,z j)) l (𝓝 (rightHalf x c S t)) :=
  rightHalf_moving_trace x hS ht (.of_forall fun _ ↦ hx) hx tendsto_const_nhds hs hτ hz hp

private theorem rightHalf_outside {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,1)))
    (i : Fin n) (hi : x i < c) :
    Tendsto (value x ∘ p) atTop (𝓝 0) := by
  let R (q : Chart) := ratio (x i) q.1 q.2.1 q.2.2.2
  let thin (q : Chart) := q.2.1*((1-q.2.2.2)/2)
  let U (q : Chart) := q.1-x i
  have hU : Tendsto (U ∘ p) atTop (𝓝 (c-x i)) :=
    ((show Continuous U by unfold U; fun_prop).tendsto _).comp hlim
  have hthin : Tendsto (thin ∘ p) atTop (𝓝 0) := by
    simpa only [thin,sub_self,zero_div,mul_zero] using
      ((show Continuous thin by unfold thin; fun_prop).tendsto (c,S,t,(1:ℝ))).comp hlim
  have hR : Tendsto (R ∘ p) atTop atTop := by
    refine tendsto_atTop.mpr fun a ↦ ?_
    have h := hU.sub (hthin.const_mul a)
    rw [mul_zero,sub_zero] at h
    filter_upwards [h.eventually (lt_mem_nhds (sub_pos.mpr hi))] with j hj
    have hh : 0 < thin (p j) := mul_pos (hp j).2.1 (by linarith [(hp j).2.2.2.2])
    exact (lt_div_iff₀ hh).mpr (sub_pos.mp hj) |>.le.trans (le_max_left _ _)
  have hP : Tendsto (fun j ↦ R (p j) ^ (1/(p j).2.2.1)) atTop atTop := by
    refine tendsto_atTop_mono' atTop ?_ hR
    filter_upwards [hR.eventually_ge_atTop 1] with j hj
    exact self_le_rpow_of_one_le hj
      ((le_div_iff₀ (hp j).2.2.1.1).mpr (by simpa using (hp j).2.2.1.2))
  have hw : Tendsto (fun j ↦ (p j).2.1) atTop (𝓝 S) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
  have hτ : Tendsto (fun j ↦ (p j).2.2.1) atTop (𝓝 t) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hlim
  have hpeak := (peak_limit n hS ht.le hw hτ).mul (tendsto_exp_neg_atTop_nhds_zero.comp hP)
  rw [mul_zero] at hpeak
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hpeak
  · exact .of_forall fun j ↦ value_nonneg x (hp j)
  · apply Eventually.of_forall
    intro j
    unfold value likelihood
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (inv_nonneg.mpr
      (mul_pos (hp j).2.1 (norm_pos (hp j).2.2.1.1.le)).le) _)
    apply exp_le_exp.mpr
    apply neg_le_neg
    exact Finset.single_le_sum (fun k _ ↦ rpow_nonneg (ratio_nonneg (hp j).2.1 (hp j).2.2.2) _)
      (Finset.mem_univ i)

/-- All approaches to a finite-shape right half are bounded by its
zero-contact envelope, with zero height for impossible support. -/
theorem rightHalf_envelope_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,1))) :
    ∀ A > rightHalf x c S t, ∀ᶠ j in atTop, value x (p j) < A := by
  classical
  intro A hA
  by_cases hx : ∀ i, c ≤ x i
  · rw [rightHalf,ite_eq_left hx] at hA
    have h : ∀ i, max (x i-c) 0 = x i-c := fun i ↦ max_eq_left (sub_nonneg.mpr (hx i))
    exact rightHalf_upper x hS ht hp hlim A (by simpa only [h] using hA)
  · rw [rightHalf,ite_eq_right hx] at hA
    push Not at hx
    obtain ⟨i,hi⟩ := hx
    exact (rightHalf_outside x hS ht hp hlim i hi).eventually (gt_mem_nhds hA)

private theorem reflected_finite {q : Chart} (hq : q ∈ finite) :
    (-q.1,q.2.1,q.2.2.1,-q.2.2.2) ∈ finite :=
  ⟨mem_univ _,hq.2.1,hq.2.2.1,⟨by linarith [hq.2.2.2.2],by linarith [hq.2.2.2.1]⟩⟩

/-- The reflected zero-contact envelope gives the analogous joint upper
bound at the finite-shape left half end. -/
theorem leftHalf_envelope_upper {n : ℕ} (x : Fin n → ℝ)
    {p : ℕ → Chart} {c S t : ℝ} (hS : 0 < S) (ht : 0 < t)
    (hp : ∀ j, p j ∈ finite) (hlim : Tendsto p atTop (𝓝 (c,S,t,-1))) :
    ∀ A > leftHalf x c S t, ∀ᶠ j in atTop, value x (p j) < A := by
  let Q (q : Chart) : Chart := (-q.1,q.2.1,q.2.2.1,-q.2.2.2)
  have hQ : Continuous Q := by unfold Q; fun_prop
  have hlimQ : Tendsto (Q ∘ p) atTop (𝓝 (-c,S,t,1)) := by
    simpa only [Q,neg_neg] using (hQ.tendsto (c,S,t,(-1:ℝ))).comp hlim
  intro A hA
  have h := rightHalf_envelope_upper (fun i ↦ -x i) hS ht
    (fun j ↦ reflected_finite (hp j)) hlimQ A hA
  exact h.mono fun j hj ↦ (reflect_value x (p j)) ▸ hj

/-- If the sample is on or below the join, the finite-shape left half
likelihood is reachable with moving width, shape, and skew. -/
theorem leftHalf_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {c S t : ℝ} {s τ z : ι → ℝ} (hS : 0 < S) (ht : 0 < t) (hx : ∀ i, x i ≤ c)
    (hs : Tendsto s l (𝓝 S)) (hτ : Tendsto τ l (𝓝 t)) (hz : Tendsto z l (𝓝 (-1)))
    (hp : ∀ᶠ j in l, (c,s j,τ j,z j) ∈ finite) :
    Tendsto (fun j ↦ value x (c,s j,τ j,z j)) l (𝓝 (leftHalf x c S t)) := by
  have hz' : Tendsto (fun j ↦ -z j) l (𝓝 1) := by simpa only [neg_neg] using hz.neg
  have hh := rightHalf_trace (fun i ↦ -x i) hS ht (fun i ↦ neg_le_neg (hx i)) hs hτ hz'
    (hp.mono fun _ hj ↦ reflected_finite hj)
  exact hh.congr fun j ↦ reflect_value x (c,s j,τ j,z j)

/-- Strict containment at a positive-width uniform point with interior
skew gives the uniform height along every convergent feasible path. -/
theorem uniform_strict_trace {ι : Type*} {l : Filter ι} {n : ℕ} (x : Fin n → ℝ)
    {p : ι → Chart} {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hp : ∀ᶠ j in l, p j ∈ finite) (hlim : Tendsto p l (𝓝 (c,S,0,z)))
    (hx : ∀ i, x i ∈ Ioo (c-S*((1-z)/2)) (c+S*((1+z)/2))) :
    Tendsto (value x ∘ p) l (𝓝 (S⁻¹ ^ n)) := by
  let b : Chart := (c,S,0,z)
  have hτ : Tendsto (fun j ↦ (p j).2.2.1) l (𝓝 (0 : ℝ)) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hlim
  have hw : Tendsto (fun j ↦ (p j).2.1) l (𝓝 S) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
  have hτ' : Tendsto (fun j ↦ (p j).2.2.1) l (𝓝[>] (0 : ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨hτ,hp.mono fun _ h ↦ h.2.2.1.1⟩
  have hshape : Tendsto (fun j ↦ 1/(p j).2.2.1) l atTop := by
    simpa only [one_div,Function.comp_def] using tendsto_inv_nhdsGT_zero.comp hτ'
  have hleft : 0 < S*((1-z)/2) := mul_pos hS (by linarith [hz.2])
  have hright : 0 < S*((1+z)/2) := mul_pos hS (by linarith [hz.1])
  have hratio (i : Fin n) : ContinuousAt (fun q : Chart ↦ ratio (x i) q.1 q.2.1 q.2.2.2) b := by
    unfold ratio
    fun_prop (disch := first | exact hleft.ne' | exact hright.ne')
  have hf (i : Fin n) :
      Tendsto (fun j ↦ ratio (x i) (p j).1 (p j).2.1 (p j).2.2.2 ^ (1/(p j).2.2.1)) l (𝓝 0) := by
    have hi : ratio (x i) c S z < 1 := by
      unfold ratio
      rw [max_lt_iff]
      exact ⟨(div_lt_iff₀ hleft).mpr (by linarith [(hx i).1]),
        (div_lt_iff₀ hright).mpr (by linarith [(hx i).2])⟩
    exact SG3Localization.uniform_loss_inside hi ((hratio i).tendsto.comp hlim) hshape
      (hp.mono fun _ h ↦ ratio_nonneg h.2.1 h.2.2.2)
  have hsum := tendsto_finsetSum Finset.univ (fun i _ ↦ hf i)
  have h := (peak_limit n hS (le_refl (0 : ℝ)) hw hτ).mul hsum.neg.rexp
  simpa only [value,likelihood,Function.comp_def,Finset.sum_const_zero,neg_zero,exp_zero,mul_one,normalizer,add_zero,Gamma_one] using h

/-- The width determined by standard deviation, shape and skew. -/
def sdWidth (σ t z : ℝ) : ℝ := 2*σ/dispersion t z

/-- The join determined by both moments, shape and skew. -/
def centerJoin (μ σ t z : ℝ) : ℝ := μ-moment 2 t*z*sdWidth σ t z

/-- The held-sd width is continuous through the shape and skew endpoints. -/
theorem continuous_sdWidth {σ : ℝ} {u : ℝ × ℝ} (ht : 0 ≤ u.1) :
    ContinuousAt (fun q : ℝ × ℝ ↦ sdWidth σ q.1 q.2) u :=
  continuousAt_const.div (dispersion_cont ht) (dispersion_pos ht u.2).ne'

/-- The join preserving both moments is continuous on the closed chart. -/
theorem continuous_centerJoin {μ σ : ℝ} {u : ℝ × ℝ} (ht : 0 ≤ u.1) :
    ContinuousAt (fun q : ℝ × ℝ ↦ centerJoin μ σ q.1 q.2) u := by
  have h := (moment_cont 2 two_pos ht).comp continuous_fst.continuousAt
  have hs := continuous_sdWidth (σ := σ) ht
  unfold centerJoin
  fun_prop

/-- The normalized width is positive whenever sd is positive. -/
theorem sdWidth_pos {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) (z : ℝ) :
    0 < sdWidth σ t z :=
  div_pos (mul_pos two_pos hσ) (dispersion_pos ht z)

/-- At reciprocal shape zero the width is that of the uniform law with
the prescribed standard deviation. -/
theorem sdWidth_zero (σ z : ℝ) : sdWidth σ 0 z = 2*sqrt 3*σ := by
  unfold sdWidth
  rw [dispersion_zero]
  have h : sqrt (1/3 : ℝ)*sqrt 3 = 1 := by
    rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 1/3)]
    norm_num
  apply (div_eq_iff (sqrt_pos.mpr (by norm_num : (0 : ℝ) < 1/3)).ne').mpr
  calc
    2*σ = 2*σ*(sqrt (1/3)*sqrt 3) := by rw [h,mul_one]
    _ = _ := by ring

/-- The moment equation uniquely determines the positive width. -/
theorem heldSd_width {p : Chart} {σ : ℝ} (ht : 0 ≤ p.2.2.1) :
    p ∈ heldSd σ ↔ p.2.1 = sdWidth σ p.2.2.1 p.2.2.2 := by
  change p.2.1*dispersion p.2.2.1 p.2.2.2/2 = σ ↔ _
  unfold sdWidth
  rw [eq_div_iff (dispersion_pos ht p.2.2.2).ne']
  constructor <;> intro h <;> linarith

end
end UnivariateML.SG4Chart
end
