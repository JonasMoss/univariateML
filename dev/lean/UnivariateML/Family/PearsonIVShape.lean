module

public import UnivariateML.Family.PearsonIV
import Mathlib.Topology.Semicontinuity.Basic
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite-sample shape optimization for Pearson IV

On standardized data, minimize the integral of the exponential tilt
centered at its empirical average. Fatou's lemma both closes its level sets
and rules out unbounded minimizing paths unless every datum is a maximizer
of the same nonzero limiting tilt.

## Deviations

Location and scale are known. The domain of the shape power is the
full proper interval above one half.
-/

@[expose] public section

open Real Set MeasureTheory Filter Topology
open scoped ENNReal

namespace UnivariateML.PearsonIV.Shape

noncomputable section

variable {n : ℕ} {m ν : ℝ}

local notation "Q" => ℝ × ℝ

def average (x : Fin n → ℝ) (p : Q) := (∑ i, tilt p.1 p.2 (x i)) / n

def gap (x : Fin n → ℝ) (p : Q) (z : ℝ) := tilt p.1 p.2 z - average x p

def term (x : Fin n → ℝ) (p : Q) (z : ℝ) := ENNReal.ofReal (exp (gap x p z))

def objective (x : Fin n → ℝ) (p : Q) := ∫⁻ z : ℝ, term x p z

theorem gap_cont (x : Fin n → ℝ) (z : ℝ) : Continuous (fun p ↦ gap x p z) := by
  unfold gap average tilt
  fun_prop

theorem term_measurable (x : Fin n → ℝ) (p : Q) : Measurable (term x p) := by
  unfold term gap tilt
  fun_prop

theorem fatou (x : Fin n → ℝ) (p : ℕ → Q) {c : ℝ≥0∞} (h : ∀ k, objective x (p k) ≤ c) :
    (∫⁻ z : ℝ, liminf (fun k ↦ term x (p k) z) atTop) ≤ c := by
  refine (lintegral_liminf_le (fun k ↦ term_measurable x (p k))).trans ?_
  exact liminf_le_of_le (by isBoundedDefault) fun b hb ↦
    let ⟨k,hk⟩ := hb.exists
    hk.trans (h k)

theorem lower (x : Fin n → ℝ) : LowerSemicontinuous (objective x) := by
  rw [lowerSemicontinuous_iff_isClosed_preimage]
  intro c
  apply IsSeqClosed.isClosed
  intro p q hp hq
  have he (z : ℝ) : liminf (fun k ↦ term x (p k) z) atTop = term x q z :=
    (ENNReal.tendsto_ofReal ((Real.continuous_exp.tendsto _).comp
      (((gap_cont x z).tendsto q).comp hq))).liminf_eq
  change objective x q ≤ c
  simpa only [he, objective] using fatou x p (c := c) hp

theorem factor (x : Fin n → ℝ) (p : Q) :
    objective x p = ENNReal.ofReal (exp (-average x p)) *
      ∫⁻ z, ENNReal.ofReal (kernel p.1 p.2 z) := by
  rw [← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
  refine lintegral_congr (fun z ↦ ?_)
  rw [term, gap, sub_eq_add_neg, add_comm, exp_add, ENNReal.ofReal_mul (exp_pos _).le]
  rfl

theorem proper_of_integrable (h : Integrable (kernel m ν)) : 1 / 2 < m := by
  by_contra! hm
  let K := log 2 / 2 + π / 2 * |ν|
  have hl : IntegrableOn (fun z : ℝ ↦ z ^ (-1 : ℝ)) (Ioi 1) := by
    apply ((h.const_mul (exp K)).integrableOn).mono' (by fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz
    have hz' : 1 < z := hz
    have hp : 0 < z := by linarith
    rw [Real.norm_eq_abs, abs_of_pos (Real.rpow_pos_of_pos hp _), Real.rpow_neg_one,
      ← exp_log hp, ← exp_neg, exp_log hp, kernel, ← exp_add, exp_le_exp]
    have hlog := log_le_log (by positivity : 0 < 1+z^2)
      (show 1+z^2 ≤ 2*z^2 by nlinarith)
    rw [log_mul (by norm_num) (by positivity), log_pow, Nat.cast_ofNat] at hlog
    unfold K tilt
    linarith only [hlog, (le_abs_self _).trans (arctan_mul_bound z ν),
      mul_le_mul_of_nonneg_left hm (log_nonneg (le_add_of_nonneg_right (sq_nonneg z)))]
  exact (lt_irrefl (-1 : ℝ)) ((integrableOn_Ioi_rpow_iff zero_lt_one).mp hl)

theorem proper {x : Fin n → ℝ} {p : Q} (h : objective x p < ∞) : 1 / 2 < p.1 := by
  rw [factor] at h
  apply proper_of_integrable (ν := p.2)
  refine ⟨(kernel_continuous _ _).aestronglyMeasurable, ?_⟩
  rw [hasFiniteIntegral_iff_ofReal (f := kernel p.1 p.2) (ae_of_all _ fun _ ↦ (exp_pos _).le)]
  by_contra! hn
  rw [top_le_iff.mp hn, ENNReal.mul_top (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'] at h
  exact (lt_irrefl _) h

theorem objective_eq (x : Fin n → ℝ) {p : Q} (hp : 1 / 2 < p.1) :
    objective x p =
      ENNReal.ofReal (exp (-average x p + log (normalizer p.1 p.2))) := by
  rw [factor, ← ofReal_integral_eq_lintegral_ofReal (kernel_integrable hp p.2)
    (ae_of_all _ fun _ ↦ (exp_pos _).le), exp_add, exp_log (normalizer_pos hp p.2),
    ENNReal.ofReal_mul (exp_pos _).le]
  rfl

theorem scale_gap (x : Fin n → ℝ) (p : Q) (z a : ℝ) :
    gap x (a • p) z = a * gap x p z := by
  have he (t : ℝ) : tilt (a • p : Q).1 (a • p : Q).2 t = a * tilt p.1 p.2 t := by
    simp only [Prod.smul_fst, Prod.smul_snd, smul_eq_mul, tilt]
    ring
  simp only [gap, average, he, ← Finset.mul_sum]
  ring

theorem limit_max (x : Fin n → ℝ) (p : ℕ → Q) {c : ℝ≥0∞} (hc : c < ∞)
    (h : ∀ k, objective x (p k) ≤ c)
    (hdiv : Tendsto (fun k ↦ ‖p k‖) atTop atTop) {v : Q}
    (hv : Tendsto (fun k ↦ ‖p k‖⁻¹ • p k) atTop (𝓝 v)) :
    ∀ z, tilt v.1 v.2 z ≤ average x v := by
  have ht := ae_lt_top (Measurable.liminf (fun k ↦ term_measurable x (p k)))
    ((fatou x p h).trans_lt hc).ne
  have he : (fun z ↦ max (gap x v z) 0) =ᵐ[volume] fun _ ↦ (0 : ℝ) := by
    filter_upwards [ht] with z hz
    apply max_eq_right
    by_contra! hpos
    have hu : Tendsto (fun k ↦ gap x (‖p k‖⁻¹ • p k) z) atTop (𝓝 (gap x v z)) :=
      ((gap_cont x z).tendsto v).comp hv
    have hw : Tendsto (fun k ↦ gap x (p k) z) atTop atTop := by
      apply (hdiv.atTop_mul_pos hpos hu).congr'
      filter_upwards [hdiv.eventually (eventually_gt_atTop 0)] with k hk
      rw [scale_gap, mul_inv_cancel_left₀ hk.ne']
    have hu' : Tendsto (fun k ↦ term x (p k) z) atTop (𝓝 ∞) :=
      ENNReal.tendsto_ofReal_atTop.comp (tendsto_exp_atTop.comp hw)
    exact hz.ne hu'.liminf_eq
  have hcont : Continuous (fun z ↦ max (gap x v z) 0) := by
    unfold gap tilt
    fun_prop (disch := intro z; positivity)
  intro z
  apply sub_nonpos.mp
  exact (le_max_left (gap x v z) 0).trans_eq
    (congrFun (Measure.eq_of_ae_eq he hcont continuous_const) z)

theorem stationary (hn : 0 < n) (x : Fin n → ℝ) (p : Q)
    (h : ∀ z, tilt p.1 p.2 z ≤ average x p) (j : Fin n) :
    2 * p.1 * x j + p.2 = 0 := by
  have hj : average x p ≤ tilt p.1 p.2 (x j) := by
    by_contra! he
    have hh := Finset.sum_lt_sum (s := Finset.univ) (fun i _ ↦ h (x i))
      ⟨j, Finset.mem_univ _, he⟩
    rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
      average, mul_div_cancel₀ _ (by positivity)] at hh
    exact lt_irrefl _ hh
  have hm : IsLocalMax (tilt p.1 p.2) (x j) := Eventually.of_forall fun z ↦ (h z).trans hj
  have hd := (((((hasDerivAt_id' (x j)).pow 2).const_add 1).log
    (by dsimp; positivity)).neg.mul_const p.1).sub ((hasDerivAt_arctan (x j)).mul_const p.2)
  have hz := hm.hasDerivAt_eq_zero hd
  dsimp at hz
  field_simp at hz
  linarith

def Enough (x : Fin n → ℝ) (S : Set Q) : Prop :=
  (∃ i j, x i ≠ x j) ∨ (∃ m, ∀ p ∈ S, p.1 = m) ∨
    (∃ ν, ∀ p ∈ S, p.2 = ν) ∧ ∃ i, x i ≠ 0

private theorem bounded (hn : 0 < n) (x : Fin n → ℝ) {S : Set Q} (hx : Enough x S)
    {c : ℝ≥0∞} (hc : c < ∞) :
    ∃ R : ℝ, ∀ p ∈ S, objective x p ≤ c → ‖p‖ ≤ R := by
  by_contra! h
  choose p hs ho hn' using fun k : ℕ ↦ h k
  let u (k : ℕ) := ‖p k‖⁻¹ • p k
  have hu (k : ℕ) : u k ∈ Metric.sphere (0 : Q) 1 := by
    have hp : 0 < ‖p k‖ := (Nat.cast_nonneg _).trans_lt (hn' k)
    rw [Metric.mem_sphere, dist_zero_right, show u k = ‖p k‖⁻¹ • p k from rfl, norm_smul, norm_inv,
      Real.norm_of_nonneg hp.le, inv_mul_cancel₀ hp.ne']
  obtain ⟨v,hv,φ,hφ,ht⟩ := (isCompact_sphere _ _).tendsto_subseq hu
  have hd : Tendsto (fun k ↦ ‖p (φ k)‖) atTop atTop :=
    (tendsto_atTop_mono (fun k ↦ (hn' k).le) tendsto_natCast_atTop_atTop).comp
      hφ.tendsto_atTop
  have hz := stationary hn x v (limit_max x (p ∘ φ) hc (fun k ↦ ho (φ k)) hd ht)
  have hzero : v.1 = 0 := by
    rcases hx with ⟨i,j,hij⟩ | ⟨a,ha⟩ | ⟨⟨a,ha⟩,i,hi⟩
    · apply (mul_eq_zero.mp (show v.1 * (x i - x j) = 0 by
        linarith [hz i,hz j])).resolve_right (sub_ne_zero.mpr hij)
    · have hlim : Tendsto (fun k ↦ a / ‖p (φ k)‖) atTop (𝓝 v.1) := by
        apply ((continuous_fst.tendsto v).comp ht).congr'
        exact Eventually.of_forall fun k ↦ by simp [u, ha _ (hs (φ k)), div_eq_mul_inv, mul_comm]
      exact tendsto_nhds_unique hlim (hd.const_div_atTop a)
    · have hlim : Tendsto (fun k ↦ a / ‖p (φ k)‖) atTop (𝓝 v.2) := by
        apply ((continuous_snd.tendsto v).comp ht).congr'
        exact Eventually.of_forall fun k ↦ by simp [u, ha _ (hs (φ k)), div_eq_mul_inv, mul_comm]
      have hzero := tendsto_nhds_unique hlim (hd.const_div_atTop a)
      exact (mul_eq_zero.mp (show v.1 * x i = 0 by linarith [hz i])).resolve_right hi
  have hzero' : v.2 = 0 := by simpa [hzero] using hz ⟨0,hn⟩
  have he : v = 0 := Prod.ext hzero hzero'
  simp [he] at hv

theorem minimum (hn : 0 < n) (x : Fin n → ℝ) {S : Set Q} (hs : IsClosed S)
    (hx : Enough x S) {q : Q} (hq : q ∈ S) (hproper : 1 / 2 < q.1) :
    ∃ p ∈ S, 1 / 2 < p.1 ∧ IsMinOn (objective x) S p := by
  have hc : objective x q < ∞ := by rw [objective_eq x hproper]; exact ENNReal.ofReal_lt_top
  obtain ⟨R,hR⟩ := bounded hn x hx hc
  let K := Metric.closedBall (0 : Q) R ∩ S
  have hm (p : Q) (hp : p ∈ S) (h : objective x p ≤ objective x q) : p ∈ K :=
    ⟨by rw [Metric.mem_closedBall,dist_zero_right]; exact hR p hp h,hp⟩
  have hq' := hm q hq le_rfl
  obtain ⟨p,hp,hmin⟩ := LowerSemicontinuousOn.exists_isMinOn ⟨q,hq'⟩
    ((isCompact_closedBall _ _).inter_right hs) ((lower x).lowerSemicontinuousOn K)
  refine ⟨p,hp.2,proper ((hmin hq').trans_lt hc),fun z hz ↦ ?_⟩
  rcases le_total (objective x z) (objective x q) with h|h
  · exact hmin (hm z hz h)
  · exact (hmin hq').trans h

def standardized (x : Fin n → ℝ) (μ σ : ℝ) (i : Fin n) := (x i - μ) / σ

theorem objective_log (hn : 0 < n) (x : Fin n → ℝ) (μ σ : ℝ)
    {p : Q} (hp : 1 / 2 < p.1) :
    objective (standardized x μ σ) p =
      ENNReal.ofReal (exp (-(logLik x μ σ p.1 p.2 / n) - log σ)) := by
  rw [objective_eq _ hp]
  congr 2
  unfold average logLik standardized logDensity
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, sub_div, mul_div_cancel_left₀ _ (by positivity)]
  ring

def Fit (x : Fin n → ℝ) (μ σ : ℝ) (S : Set Q) (p : Q) : Prop :=
  p ∈ S ∧ 1 / 2 < p.1 ∧ ∀ q ∈ S, 1 / 2 < q.1 →
    logLik x μ σ q.1 q.2 ≤ logLik x μ σ p.1 p.2

theorem ordered (hn : 0 < n) (x : Fin n → ℝ) (μ σ : ℝ)
    {p q : Q} (hp : 1 / 2 < p.1) (hq : 1 / 2 < q.1) :
    objective (standardized x μ σ) p ≤ objective (standardized x μ σ) q ↔
      logLik x μ σ q.1 q.2 ≤ logLik x μ σ p.1 p.2 := by
  rw [objective_log hn x μ σ hp, objective_log hn x μ σ hq,
    ENNReal.ofReal_le_ofReal_iff (exp_pos _).le, exp_le_exp,
    sub_le_sub_iff_right, neg_le_neg_iff, div_le_div_iff_of_pos_right (by positivity)]

theorem exists_fit (hn : 0 < n) (x : Fin n → ℝ) (μ σ : ℝ) {S : Set Q}
    (hs : IsClosed S) (hx : Enough (standardized x μ σ) S)
    {q : Q} (hq : q ∈ S) (hproper : 1 / 2 < q.1) :
    ∃ p, Fit x μ σ S p := by
  obtain ⟨p,hp,h,hmin⟩ := minimum hn _ hs hx hq hproper
  exact ⟨p,hp,h,fun z hz hz' ↦ (ordered hn x μ σ h hz').mp (hmin hz)⟩

end
end UnivariateML.PearsonIV.Shape
end
