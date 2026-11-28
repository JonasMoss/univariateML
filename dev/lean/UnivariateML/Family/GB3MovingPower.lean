module

public import UnivariateML.Family.GBEndpointTrace
public import UnivariateML.Family.Endpoint3GeneralizedBeta
public import UnivariateML.Family.Gamma
public import UnivariateML.Family.GB3HeldScaleConstant
public import Mathlib.Analysis.Calculus.LocalExtr.Basic
public import UnivariateML.Generic.GB3GammaRatio
public import UnivariateML.Generic.GB3ConcaveLimit
public import Mathlib.Analysis.Calculus.Deriv.Slope
public import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

import Mathlib.Tactic

/-!
# The moving-power face at held endpoint

## Deviations

The criterion and failure statements use total log likelihood on
log distances, with the data-only Jacobian omitted. The escape
classification tracks sampled likelihoods and coefficients. It does
not assert weak convergence of the two nonconstant limiting laws.
-/

@[expose] public section

open Set Real Filter MeasureTheory
open scoped Topology

namespace UnivariateML.GB3MovingPower

open GBEndpointTrace (endpointObjective)
variable {n : ℕ}

/-- Total gamma log likelihood on the distance sample. -/
noncomputable def gammaTotal (y : Fin n → ℝ) (q r : ℝ) : ℝ :=
  ∑ i, UnivariateML.Gamma.logDensity q r (y i)

private theorem gamma_total_eq (hn : 0 < n) (y : Fin n → ℝ) (q r : ℝ) :
    gammaTotal y q r = (n : ℝ) * UnivariateML.Gamma.logLik y q r := by
  rw [UnivariateML.Gamma.logLik_eq_avg hn]
  exact (mul_div_cancel₀ _ (ne_of_gt (show 0 < (n : ℝ) from Nat.cast_pos.mpr hn))).symm

private theorem gammaTotal_jointMLE (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) (hne : ∃ i j, y i ≠ y j) :
    ∃! w : ℝ × ℝ, w ∈ UnivariateML.Gamma.domain ∧
      IsMaxOn (fun z ↦ gammaTotal y z.1 z.2) UnivariateML.Gamma.domain w := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he (w : ℝ × ℝ) : IsMaxOn (fun z ↦ gammaTotal y z.1 z.2) UnivariateML.Gamma.domain w ↔
      IsMaxOn (fun z ↦ UnivariateML.Gamma.logLik y z.1 z.2) UnivariateML.Gamma.domain w := by
    simp only [isMaxOn_iff, gamma_total_eq hn, mul_le_mul_iff_right₀ hN]
  simpa only [he] using UnivariateML.Gamma.jointMLE hn hy hne

private theorem log_normalizer {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    -Beta.logBeta (p, q) = log (Gamma (p + q)) - log (Gamma p) - log (Gamma q) := by
  unfold Beta.logBeta Beta.normalizer
  dsimp
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']
  ring

private theorem normalizer_trace {ι : Type*} {l : Filter ι} {p q a : ι → ℝ} {r c : ℝ}
    (hr : 0 < r) (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j)
    (hp : Tendsto p l (𝓝 0)) (hq : Tendsto q l atTop)
    (hrate : Tendsto (fun j ↦ p j * a j) l (𝓝 r))
    (hcut : Tendsto (fun j ↦ log (q j) / a j) l (𝓝 c)) :
    Tendsto (fun j ↦ log (a j) - Beta.logBeta (p j, q j)) l (𝓝 (log r + r*c)) := by
  let E := fun j ↦ log (Gamma (q j + p j)) - log (Gamma (q j)) - p j * log (q j)
  have hE : Tendsto E l (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [hq.eventually (GB3GammaRatio.uniform_log_gamma_ratio zero_le_one ε hε),
      hp.eventually (Iio_mem_nhds zero_lt_one), hdom] with j hj hj' hj''
    rw [Real.dist_eq, sub_zero]
    exact hj (p j) ⟨hj''.1.le,hj'.le⟩
  have hP : Tendsto (fun j ↦ log (Gamma (p j + 1))) l (𝓝 0) := by
    have hp₁ : Tendsto (fun j ↦ p j+1) l (𝓝 1) := by simpa only [zero_add] using hp.add_const 1
    have h := ((hasDerivAt_Gamma_of_pos one_pos).continuousAt.log
      (Gamma_pos_of_pos one_pos).ne').tendsto.comp hp₁
    simpa [Gamma_one,Function.comp_def] using h
  have h := (((hrate.log hr.ne').add (hrate.mul hcut)).add hE).sub hP
  simp only [add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [hdom] with j hj
  rw [log_mul hj.1.ne' hj.2.2.ne', sub_eq_add_neg (log (a j)), log_normalizer hj.1 hj.2.1,
    Gamma_add_one hj.1.ne', log_mul hj.1.ne' (Gamma_pos_of_pos hj.1).ne']
  dsimp [E]
  rw [add_comm (q j)]
  field_simp [hj.2.2.ne']
  ring

private theorem log_gap_ratio :
    Tendsto (fun u : ℝ ↦ log (1-u) / u) (𝓝[>] 0) (𝓝 (-1)) := by
  have h : HasDerivAt (fun u : ℝ ↦ log (1-u)) (-1) 0 := by
    simpa using (((hasDerivAt_id (0 : ℝ)).const_sub 1).log (by norm_num : (1 : ℝ) - 0 ≠ 0))
  simpa [smul_eq_mul, div_eq_inv_mul] using h.tendsto_slope_zero_right

private theorem gap_trace {ι : Type*} {l : Filter ι} {a q : ι → ℝ} {m y τ : ℝ}
    (hm : 0 < m) (hy : m ≤ y) (ha : Tendsto a l atTop)
    (hτ : Tendsto (fun j ↦ q j * exp (-(a j*m))) l (𝓝 τ)) :
    Tendsto (fun j ↦ (q j - 1) * log (1 - exp (-(a j*y)))) l
      (𝓝 (if y = m then -τ else 0)) := by
  let u := fun j ↦ exp (-(a j*y))
  have hu : Tendsto u l (𝓝 0) :=
    tendsto_exp_neg_atTop_nhds_zero.comp (ha.atTop_mul_const (hm.trans_le hy))
  have hu' : Tendsto u l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hu,.of_forall fun _ ↦ exp_pos _⟩
  have hlog := log_gap_ratio.comp hu'
  have hmul : Tendsto (fun j ↦ q j * u j) l (𝓝 (if y = m then τ else 0)) := by
    by_cases he : y = m
    · simpa [he, u] using hτ
    · have hd : 0 < y-m := sub_pos.mpr (lt_of_le_of_ne hy (Ne.symm he))
      have hex := tendsto_exp_neg_atTop_nhds_zero.comp (ha.atTop_mul_const hd)
      simpa only [if_neg he, mul_zero] using (hτ.mul hex).congr (fun j ↦ by
        dsimp [u]
        rw [mul_assoc, ← exp_add]
        congr 2
        ring)
  have h := (hmul.sub hu).mul hlog
  simp only [sub_zero] at h
  have he : (if y = m then τ else 0) * (-1) = (if y = m then -τ else 0) := by
    split_ifs <;> ring
  rw [he] at h
  exact h.congr (fun j ↦ by
    dsimp [u]
    field_simp [(exp_pos (-(a j*y))).ne'])

/-- The moving-power trace includes the likelihood penalty at every
observation tied at the moving endpoint. The cut and the penalty are
separate limits, taken jointly with the log-distance rate. -/
theorem moving_power_contact_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ}
    {p q a : ι → ℝ} {m r c τ : ℝ} (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hr : 0 < r)
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j)
    (ha : Tendsto a l atTop) (hq : Tendsto q l atTop)
    (hrate : Tendsto (fun j ↦ p j * a j) l (𝓝 r))
    (hcut : Tendsto (fun j ↦ log (q j) / a j) l (𝓝 c))
    (hτ : Tendsto (fun j ↦ q j * exp (-(a j*m))) l (𝓝 τ)) :
    Tendsto (fun j ↦ endpointObjective y (p j) (q j) (a j) 0) l
      (𝓝 (∑ i, (log r - r*(y i-c) - if y i = m then τ else 0))) := by
  have hp : Tendsto p l (𝓝 0) := by
    have h := hrate.mul (tendsto_inv_atTop_zero.comp ha)
    rw [mul_zero] at h
    apply h.congr'
    filter_upwards [hdom] with j hj
    exact mul_inv_cancel_right₀ hj.2.2.ne' _
  have hnorm := normalizer_trace hr hdom hp hq hrate hcut
  have ht (i : Fin n) : Tendsto (fun j ↦ log (a j) - Beta.logBeta (p j, q j) -
      p j * a j * y i + (q j-1)*log (1-exp (-(a j*y i)))) l
      (𝓝 (log r - r*(y i-c) - if y i = m then τ else 0)) := by
    have h := (hnorm.sub (hrate.mul_const (y i))).add (gap_trace hm (hy i) ha hτ)
    convert h using 1
    split_ifs <;> ring
  simpa [endpointObjective] using tendsto_finsetSum Finset.univ (fun i _ ↦ ht i)

private theorem gamma_increment_upper {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    log (Gamma (q+p)) - log (Gamma q) ≤ p * log (q+p) := by
  have hqp := add_pos hq hp
  have h := convexOn_log_Gamma.slope_mono_adjacent
    (x := q) (y := q + p) (z := q + p + 1) hq (add_pos hqp one_pos) (by linarith) (by linarith)
  have H : log (Gamma (q+p+1)) - log (Gamma (q+p)) = log (q+p) := by
    rw [Gamma_add_one hqp.ne', log_mul hqp.ne' (Gamma_pos_of_pos hqp).ne']
    ring
  simp only [Function.comp_apply, add_sub_cancel_left, div_one, H] at h
  simpa [mul_comm] using (div_le_iff₀ hp).mp h

private theorem gamma_log_lower {p : ℝ} (hp : 0 < p) :
    p * log p - p - 1 ≤ log (Gamma (p+1)) := by
  let f := fun t : ℝ ↦ t ^ p * exp (-t)
  let S := Icc p (p+1)
  have hI : IntegrableOn f (Ioi 0) := by
    simpa [f, mul_comm] using Real.GammaIntegral_convergent (show 0 < p+1 by positivity)
  have hβ : (∫ t in Ioi (0 : ℝ), f t) = Gamma (p+1) := by
    rw [Gamma_eq_integral (show 0 < p+1 by positivity)]
    simp [f, mul_comm]
  have hS : S ⊆ Ioi 0 := fun _ h ↦ hp.trans_le h.1
  have hbelow : ∀ t ∈ S, exp (p*log p-p-1) ≤ f t := by
    intro t ht
    have ht' : 0 < t := hS ht
    unfold f
    rw [rpow_def_of_pos ht', ← exp_add]
    apply exp_le_exp.mpr
    have h := mul_le_mul_of_nonneg_left (log_le_log hp ht.1) hp.le
    linarith only [h, ht.2]
  have hle := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp [S] : volume S ≠ ⊤)) (hI.mono_set hS) measurableSet_Icc hbelow
  have hle' := (hle.trans (setIntegral_mono_set hI
    ((ae_restrict_mem measurableSet_Ioi).mono fun t ht ↦
      mul_nonneg (rpow_nonneg (le_of_lt ht) _) (exp_pos _).le) (ae_of_all _ hS))).trans_eq hβ
  rw [setIntegral_const, measureReal_def, volume_Icc,
    show p+1-p = 1 by ring, ENNReal.ofReal_one, ENNReal.toReal_one, one_smul] at hle'
  simpa using log_le_log (exp_pos _) hle'

private noncomputable def mean (y : Fin n → ℝ) : ℝ := (∑ i, y i) / n

private noncomputable def penalty (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  mean (fun i ↦ -log (1 - exp (-(a*y i))))

private theorem eliminated_upper_exact (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {p q a : ℝ} (hp : 0 < p) (hq : 0 < q) (ha : 0 < a) :
    endpointObjective y p q a 0 / n ≤
      log (p*a) + (p*log p-p-log (Gamma (p+1))) + penalty y a - (p*a)*(mean y + (log (penalty y a)-penalty y a)/a) := by
  let R := penalty y a
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hpos (i : Fin n) : 0 < -log (1 - exp (-(a*y i))) :=
    neg_pos.mpr (log_neg
      (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha (hy i)))))
      (by linarith [exp_pos (-(a*y i))]))
  have hR : 0 < R := div_pos (Finset.sum_pos' (fun i _ ↦ (hpos i).le)
    ⟨⟨0,hn⟩,Finset.mem_univ _,hpos _⟩) hN
  have he : endpointObjective y p q a 0 / n =
      log a - Beta.logBeta (p,q) - p*a*mean y - (q-1)*R := by
    unfold endpointObjective
    dsimp [R,penalty,mean]
    simp only [zero_add, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, Finset.sum_neg_distrib]
    field_simp [hN.ne'] <;> ring
  have hlog := log_le_sub_one_of_pos (div_pos (mul_pos (add_pos hq hp) hR) hp)
  rw [log_div (mul_pos (add_pos hq hp) hR).ne' hp.ne',
    log_mul (add_pos hq hp).ne' hR.ne'] at hlog
  have hlog' := mul_le_mul_of_nonneg_left hlog hp.le
  have hC : p * ((q+p)*R/p-1) = (q+p)*R-p := by field_simp
  rw [hC] at hlog'
  have hu := gamma_increment_upper hp hq
  rw [he, sub_eq_add_neg (log a), log_normalizer hp hq, add_comm p q, log_mul hp.ne' ha.ne']
  have H : p*a*((log R-R)/a) = p*(log R-R) := by field_simp
  rw [mul_add, H]
  rw [Gamma_add_one hp.ne',log_mul hp.ne' (Gamma_pos_of_pos hp).ne']
  nlinarith only [hlog',hu]

private theorem eliminated_upper (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {p q a : ℝ} (hp : 0 < p) (hq : 0 < q) (ha : 0 < a) :
    endpointObjective y p q a 0 / n ≤
      log (p*a) + 1 + penalty y a - (p*a)*(mean y + (log (penalty y a)-penalty y a)/a) := by
  have h := eliminated_upper_exact hn hy hp hq ha
  have hg := gamma_log_lower hp
  linarith only [h,hg]

private theorem log_gap_bounds {u : ℝ} (hu : 0 < u) (hu' : u < 1) :
    u ≤ -log (1-u) ∧ -log (1-u) ≤ u/(1-u) := by
  have h := sub_pos.mpr hu'
  have h₁ := log_le_sub_one_of_pos h
  have h₂ := log_le_sub_one_of_pos (inv_pos.mpr h)
  rw [log_inv] at h₂
  have he : (1-u)⁻¹ - 1 = u/(1-u) := by field_simp <;> ring
  rw [he] at h₂
  exact ⟨by linarith,h₂⟩

private theorem penalty_bounds (hn : 0 < n) {y : Fin n → ℝ} {m a : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hzero : ∃ i, y i = m) (ha : 0 < a) :
    exp (-(a*m))/n ≤ penalty y a ∧ penalty y a ≤ exp (-(a*m))/(1-exp (-(a*m))) := by
  let u := exp (-(a*m))
  have hu : 0 < u := exp_pos _
  have hu' : u < 1 := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha hm))
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hh (i : Fin n) : 0 < exp (-(a*y i)) ∧ exp (-(a*y i)) ≤ u := by
    refine ⟨exp_pos _,exp_le_exp.mpr ?_⟩
    exact neg_le_neg (mul_le_mul_of_nonneg_left (hy i) ha.le)
  obtain ⟨i,hi⟩ := hzero
  unfold penalty mean
  constructor
  · apply (div_le_div_iff_of_pos_right hN).mpr
    apply (log_gap_bounds hu hu').1.trans
    have hEq : -log (1-u) = -log (1-exp (-(a*y i))) := by rw [hi]
    rw [hEq]
    exact Finset.single_le_sum (s := Finset.univ)
      (fun j _ ↦ (hh j).1.le.trans (log_gap_bounds (hh j).1 ((hh j).2.trans_lt hu')).1)
      (Finset.mem_univ i)
  · apply (div_le_iff₀ hN).mpr
    have hbound (j : Fin n) : -log (1 - exp (-(a*y j))) ≤ u/(1-u) := by
      have h := (log_gap_bounds (hh j).1 ((hh j).2.trans_lt hu')).2
      exact h.trans (div_le_div₀ hu.le (hh j).2 (sub_pos.mpr hu')
        (sub_le_sub_left (hh j).2 1))
    simpa only [u,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_comm] using Finset.sum_le_sum (s := Finset.univ) (fun j _ ↦ hbound j)

private theorem penalty_tails (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hzero : ∃ i, y i = m) :
    Tendsto (penalty y) atTop (𝓝 0) ∧
      Tendsto (fun a ↦ log (penalty y a) / a) atTop (𝓝 (-m)) := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hu := tendsto_exp_neg_atTop_nhds_zero.comp (tendsto_id.atTop_mul_const hm)
  constructor
  · have hL : Tendsto (fun a : ℝ ↦ exp (-(a*m))/n) atTop (𝓝 0) := by
      simpa only [Function.comp_apply,id_eq,zero_div] using hu.div_const (n : ℝ)
    have hU : Tendsto (fun a : ℝ ↦ exp (-(a*m))/(1-exp (-(a*m)))) atTop (𝓝 0) := by
      have ht := hu.div (hu.const_sub 1) (by norm_num : (1 : ℝ)-0 ≠ 0)
      rw [zero_div] at ht
      exact ht.congr fun a ↦ rfl
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU
    · filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
      exact (penalty_bounds hn hm hy hzero ha).1
    · filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
      exact (penalty_bounds hn hm hy hzero ha).2
  · have hL : Tendsto (fun a : ℝ ↦ -m - log (n : ℝ)/a) atTop (𝓝 (-m)) := by
      simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul (log (n : ℝ))).const_sub (-m)
    have hU : Tendsto (fun a : ℝ ↦ -m + log 2/a) atTop (𝓝 (-m)) := by
      simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul (log 2)).const_add (-m)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU
    · filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
      have h := (penalty_bounds hn hm hy hzero ha).1
      have hh := log_le_log (div_pos (exp_pos _) hN) h
      rw [log_div (exp_pos _).ne' hN.ne',log_exp] at hh
      apply (le_div_iff₀ ha).mpr
      calc
        _ = -(a*m) - log (n : ℝ) := by field_simp <;> ring
        _ ≤ _ := hh
    · filter_upwards [eventually_gt_atTop (0 : ℝ),
        hu.eventually (Iio_mem_nhds (by norm_num : (0 : ℝ) < 1/2))] with a ha h
      have hb := penalty_bounds hn hm hy hzero ha
      have hp := (div_pos (exp_pos _) hN).trans_le hb.1
      have ht : exp (-(a*m))/(1-exp (-(a*m))) ≤ 2 * exp (-(a*m)) := by
        change exp (-(a*m)) < 1/2 at h
        apply (div_le_iff₀ (by linarith)).mpr
        nlinarith only [mul_nonneg (by linarith : 0 ≤ 1-2*exp (-(a*m))) (exp_pos (-(a*m))).le]
      have hh := log_le_log hp (hb.2.trans ht)
      rw [log_mul (by norm_num) (exp_pos _).ne',log_exp] at hh
      apply (div_le_iff₀ ha).mpr
      calc
        _ ≤ log 2 - a*m := by simpa only [neg_mul, sub_eq_add_neg] using hh
        _ = _ := by field_simp <;> ring

private theorem rate_compare {A T r : ℝ} (hA : 0 < A) (hT : 0 < T) (hr : 0 < r) :
    let R := A/T
    A*log r-r*T ≤ A*log R-R*T ∧
      (A*log r-r*T = A*log R-R*T ↔ r = R) := by
  intro R
  have hR : 0 < R := div_pos hA hT
  have hRT : R*T = A := div_mul_cancel₀ _ hT.ne'
  have hEq : A*(r/R-1) = (r-R)*T := by rw [← hRT]; field_simp [hR.ne'] <;> ring
  have h := log_le_sub_one_of_pos (div_pos hr hR)
  rw [log_div hr.ne' hR.ne'] at h
  refine ⟨by linarith only [mul_le_mul_of_nonneg_left h hA.le,hEq],?_⟩
  constructor
  · intro he
    by_contra h
    have hne : r/R ≠ 1 := fun h' ↦ h (by simpa using (div_eq_iff hR.ne').mp h')
    have hlt := log_lt_sub_one_of_pos (div_pos hr hR) hne
    rw [log_div hr.ne' hR.ne'] at hlt
    linarith only [mul_lt_mul_of_pos_left hlt hA,hEq,he]
  · rintro rfl
    rfl

/-- The moving-power trace is uniquely optimized by the sample cutoff,
its fitted rate and zero contact penalty. The optimizing trace is
realized by an explicit generalized-beta path. -/
theorem moving_power_face_max (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i) :
    let R := (n : ℝ)/∑ i, (y i-m)
    let T := fun r c τ : ℝ ↦ ∑ i, (log r - r*(y i-c) - if y i = m then τ else 0)
    0 < R ∧
    (∀ r > 0, ∀ c ≤ m, ∀ τ ≥ 0,
      T r c τ ≤ T R m 0 ∧ (T r c τ = T R m 0 ↔ r = R ∧ c = m ∧ τ = 0)) ∧
    Tendsto (fun a : ℝ ↦ endpointObjective y (R/a) (exp (a*m)/a) a 0) atTop (𝓝 (T R m 0)) := by
  intro R T
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let S := ∑ i, (y i-m)
  have hS : 0 < S := Finset.sum_pos' (fun i _ ↦ sub_nonneg.mpr (hy i))
    (hne.imp fun i hi ↦ ⟨Finset.mem_univ _,sub_pos.mpr hi⟩)
  have hR : 0 < R := div_pos hN hS
  have hL (r : ℝ) : T r m 0 = (n : ℝ)*log r-r*S := by
    unfold T
    simp only [ite_self,sub_zero,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,S]
  refine ⟨hR,?_,?_⟩
  · intro r hr c hc τ hτ
    let k : ℝ := ∑ i, (if y i = m then (1 : ℝ) else 0)
    obtain ⟨i,hi⟩ := hmin
    have hk : 0 < k := Finset.sum_pos' (fun j _ ↦ by split_ifs <;> norm_num)
      ⟨i,Finset.mem_univ _,by simp [hi]⟩
    have hE : T r c τ = T r m 0 - (n : ℝ)*r*(m-c) - k*τ := by
      unfold T
      have h (j : Fin n) : (log r - r*(y j-c) - if y j = m then τ else 0) =
          (log r - r*(y j-m)) - r*(m-c) - (if y j = m then (1 : ℝ) else 0)*τ := by
        split_ifs <;> ring
      calc
        _ = ∑ j, ((log r - r*(y j-m)) - r*(m-c) -
            (if y j = m then (1 : ℝ) else 0)*τ) := Finset.sum_congr rfl fun j _ ↦ h j
        _ = _ := by
          simp only [Finset.sum_sub_distrib,ite_self,sub_zero,Finset.sum_const,Finset.card_univ,
            Fintype.card_fin,nsmul_eq_mul,← Finset.sum_mul,k,mul_assoc]
    have H := rate_compare hN hS hr
    have hf : T r m 0 ≤ T R m 0 ∧ (T r m 0 = T R m 0 ↔ r = R) := by
      simpa only [hL] using H
    have hC : 0 ≤ (n : ℝ)*r*(m-c) := mul_nonneg (mul_pos hN hr).le (sub_nonneg.mpr hc)
    have hK := mul_nonneg hk.le hτ
    refine ⟨by linarith only [hE,hf.1,hC,hK],?_⟩
    constructor
    · intro he
      have hr' := hf.2.mp (by linarith only [he,hE,hf.1,hC,hK])
      have hc' : m-c = 0 := by
        have hz : (n : ℝ)*r*(m-c) = 0 := by linarith only [he,hE,hf.1,hC,hK]
        exact (mul_eq_zero.mp hz).resolve_left (mul_pos hN hr).ne'
      have hτ' : k*τ = 0 := by linarith only [he,hE,hf.1,hC,hK]
      exact ⟨hr',by linarith,(mul_eq_zero.mp hτ').resolve_left hk.ne'⟩
    · rintro ⟨rfl,rfl,rfl⟩
      rfl
  · let a : ℝ → ℝ := id
    let p : ℝ → ℝ := fun a ↦ R/a
    let q : ℝ → ℝ := fun a ↦ exp (a*m)/a
    have ha : Tendsto a atTop atTop := tendsto_id
    have hdom : ∀ᶠ j in atTop, 0 < p j ∧ 0 < q j ∧ 0 < a j := by
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with j hj
      exact ⟨div_pos hR hj,div_pos (exp_pos _) hj,hj⟩
    have hq : Tendsto q atTop atTop := by
      apply (((Real.tendsto_exp_div_pow_atTop 1).comp (ha.atTop_mul_const hm)).const_mul_atTop hm).congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with j hj
      dsimp [q,a]
      rw [pow_one]
      field_simp
    have hrate : Tendsto (fun j ↦ p j*a j) atTop (𝓝 R) := by
      apply tendsto_const_nhds.congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with j hj
      exact (div_mul_cancel₀ _ hj.ne').symm
    have hcut : Tendsto (fun j ↦ log (q j)/a j) atTop (𝓝 m) := by
      have hlog : Tendsto (fun a : ℝ ↦ log a/a) atTop (𝓝 0) := by
        simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
      apply (by simpa using (hlog.const_sub m) :
        Tendsto (fun j ↦ m-log j/j) atTop (𝓝 m)).congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with j hj
      dsimp [q,a]
      rw [log_div (exp_pos _).ne' hj.ne',log_exp]
      field_simp
    have hpen : Tendsto (fun j ↦ q j * exp (-(a j*m))) atTop (𝓝 0) := by
      apply tendsto_inv_atTop_zero.congr'
      filter_upwards with j
      dsimp [q,a]
      rw [div_eq_mul_inv, mul_right_comm, ← exp_add, add_neg_cancel, exp_zero, one_mul]
    exact moving_power_contact_trace hm hy hR hdom ha hq hrate hcut hpen

private theorem held_scale_chart {x : Fin n → ℝ} {b : ℝ}
    (hb : 0 < b) (hx : ∀ i, 0 < x i) (p q a : ℝ) :
    Endpoint2GeneralizedBeta.logLik x b p q a =
      endpointObjective (fun i ↦ log (b/x i)) p q a 0 - ∑ i, log (x i) := by
  simpa [hb.ne'] using GBEndpointTrace.endpoint_objective_eq (M := b) hx hb hb
    (p := p) (q := q) (a := a)

private noncomputable def rateObjective (y : Fin n → ℝ) (a : ℝ) (v : ℝ × ℝ) : ℝ :=
  endpointObjective y (v.2/a) v.1 a 0

private theorem rateObjective_concave (y : Fin n → ℝ) {a : ℝ} (ha : 0 < a) :
    ConcaveOn ℝ UnivariateML.Gamma.domain (rateObjective y a) := by
  refine ⟨(convex_Ioi _).prod (convex_Ioi _),?_⟩
  intro x hx z hz b c hb hc hbc
  let u := fun v : ℝ × ℝ ↦ (v.2/a,v.1)
  have hU (v : ℝ × ℝ) (hv : v ∈ UnivariateML.Gamma.domain) : u v ∈ Beta.domain :=
    ⟨div_pos hv.2 ha,hv.1⟩
  have hlin : b • u x + c • u z = u (b • x+c • z) := by
    ext <;> simp only [u,Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
    field_simp [ha.ne'] <;> ring
  have H := Beta.logBeta_strictConvex.convexOn.2 (hU x hx) (hU z hz) hb hc hbc
  rw [hlin] at H
  simp only [rateObjective,endpointObjective,smul_eq_mul,Finset.mul_sum,← Finset.sum_add_distrib]
  apply Finset.sum_le_sum
  intro i _
  change b * Beta.logBeta (x.2/a,x.1) + c * Beta.logBeta (z.2/a,z.1) ≥
    Beta.logBeta ((b*x.2+c*z.2)/a,b*x.1+c*z.1) at H
  have h' : (b * x.2 + c * z.2) / a = b*(x.2/a) + c*(z.2/a) := by
    field_simp <;> ring
  simp only [Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,zero_add]
  simp only [add_zero,div_mul_cancel₀ _ ha.ne']
  linear_combination H + (log a - log (1-exp (-(a*y i)))) * hbc

private theorem small_power_joint_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) {a q r : ι → ℝ} {Q R : ℝ} (hQ : 0 < Q) (hR : 0 < R)
    (ha : Tendsto a l (𝓝 0)) (hq : Tendsto q l (𝓝 Q)) (hr : Tendsto r l (𝓝 R))
    (hdom : ∀ᶠ j in l, 0 < a j ∧ 0 < q j ∧ 0 < r j) :
    Tendsto (fun j ↦ rateObjective y (a j) (q j,r j)) l
      (𝓝 (gammaTotal y Q R)) := by
  let p := fun j ↦ r j/a j
  have hp : Tendsto p l atTop := by
    rw [tendsto_atTop]
    intro M
    let C := max M 1
    have hC : 0 < C := one_pos.trans_le (le_max_right _ _)
    filter_upwards [hr.eventually (Ioi_mem_nhds (half_lt_self hR)),
      ha.eventually (Iio_mem_nhds (div_pos (half_pos hR) hC)),hdom] with j hj hj' hj''
    apply (le_max_left M 1).trans
    apply (le_div_iff₀ hj''.1).mpr
    rw [mul_comm]
    exact ((lt_div_iff₀ hC).mp hj').le.trans (show R/2 < r j from hj).le
  let e := fun j ↦ log (Gamma (p j+q j))-log (Gamma (p j))-q j*log (p j)
  have hE : Tendsto e l (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [hp.eventually (GB3GammaRatio.uniform_log_gamma_ratio
      (show 0 ≤ Q+1 by positivity) ε hε), hq.eventually (Iio_mem_nhds (lt_add_one Q)),hdom]
      with j hj hj' hj''
    rw [Real.dist_eq,sub_zero]
    exact hj (q j) ⟨hj''.2.1.le,hj'.le⟩
  have hΓ := (((hasDerivAt_Gamma_of_pos hQ).log
    (Gamma_pos_of_pos hQ).ne').continuousAt.tendsto.comp hq)
  unfold gammaTotal
  have H (i : Fin n) : Tendsto (fun j ↦ q j*log (r j) + (q j-1) *
      log ((1-exp (-(a j*y i)))/a j) - r j*y i - log (Gamma (q j)) + e j) l
      (𝓝 (UnivariateML.Gamma.logDensity Q R (y i))) := by
    have hgap := GB3GammaRatio.normalized_exp_gap ha (tendsto_const_nhds (x := y i))
      (hdom.mono fun j hj ↦ ⟨hj.1,hy i⟩)
    have h := ((((hq.mul (hr.log hR.ne')).add ((hq.sub_const 1).mul (hgap.log (hy i).ne'))).sub
        (hr.mul_const (y i))).sub hΓ).add hE
    convert h using 1 <;> simp [UnivariateML.Gamma.logDensity] <;> ring
  apply (tendsto_finsetSum Finset.univ fun i _ ↦ H i).congr'
  filter_upwards [hdom] with j hj
  unfold rateObjective endpointObjective
  apply Finset.sum_congr rfl
  intro i _
  have hgap : 0 < 1-exp (-(a j*y i)) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hj.1 (hy i))))
  simp only [add_zero,log_div hgap.ne' hj.1.ne']
  rw [sub_eq_add_neg (log (a j)),log_normalizer (div_pos hj.2.2 hj.1) hj.2.1]
  dsimp [e,p]
  rw [log_div hj.2.2.ne' hj.1.ne', div_mul_cancel₀ _ hj.1.ne']
  ring

/-- A held-endpoint small-power path reaching at least the fitted
gamma height must reach that height exactly, with both fitted shape
and rate. The reverse direction permits simultaneous drift in all
three shape parameters. -/
theorem held_scale_small_power_winner (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ g ∈ UnivariateML.Gamma.domain,
      let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
      IsMaxOn G UnivariateML.Gamma.domain g ∧
      ∀ (a : ℕ → ℝ) (v : ℕ → ℝ × ℝ) (B : ℝ),
        (∀ j, 0 < a j) → (∀ j, v j ∈ UnivariateML.Gamma.domain) →
        Tendsto a atTop (𝓝 0) → G g ≤ B →
          (Tendsto (fun j ↦ endpointObjective y ((v j).2/a j) (v j).1 (a j) 0) atTop (𝓝 B) ↔
            B = G g ∧ Tendsto v atTop (𝓝 g)) := by
  obtain ⟨g,⟨hg,hgm⟩,huniq⟩ := gammaTotal_jointMLE hn hy hne
  refine ⟨g,hg,hgm,?_⟩
  intro a v B ha hv ha' hB
  let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
  let F := fun j ↦ rateObjective y (a j)
  have htrace (φ : ℕ → ℕ) (hφ : StrictMono φ) (w : ℕ → ℝ × ℝ) (z : ℝ × ℝ)
      (hw : ∀ j, w j ∈ UnivariateML.Gamma.domain) (hz : z ∈ UnivariateML.Gamma.domain)
      (hW : Tendsto w atTop (𝓝 z)) : Tendsto (fun j ↦ F (φ j) (w j)) atTop (𝓝 (G z)) := by
    exact small_power_joint_trace hy hz.1 hz.2 (ha'.comp hφ.tendsto_atTop)
      ((continuous_fst.tendsto z).comp hW) ((continuous_snd.tendsto z).comp hW)
      (.of_forall fun j ↦ ⟨ha (φ j),(hw j).1,(hw j).2⟩)
  change Tendsto (fun j ↦ F j (v j)) atTop (𝓝 B) ↔ _
  constructor
  · intro ht
    have hstrict (w : ℝ × ℝ) (hw : w ∈ UnivariateML.Gamma.domain) (hwn : w ≠ g) :
        G w < G g := by
      apply lt_of_le_of_ne (hgm hw)
      intro he
      exact hwn (huniq _ ⟨hw,fun t ht ↦ he ▸ hgm ht⟩)
    have hT := GB3ConcaveLimit.tends_to_strict_max (isOpen_Ioi.prod isOpen_Ioi) hg
      (fun j ↦ rateObjective_concave y (ha j)) hstrict htrace hv
      (fun L hL ↦ (ht.eventually (Ioi_mem_nhds (hL.trans_le hB))).mono fun _ h ↦ h.le)
    exact ⟨tendsto_nhds_unique ht (htrace id strictMono_id v g hv hg hT),hT⟩
  · rintro ⟨rfl,h⟩
    exact htrace id strictMono_id v g hv hg h

private theorem large_power_rate_box (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m)
    (hne : ∃ i, m < y i) (L : ℝ) :
    ∃ δ M A, 0 < δ ∧ ∀ p q a : ℝ, 0 < p → 0 < q → 0 < a → A ≤ a →
      L ≤ endpointObjective y p q a 0 / n → p*a ∈ Icc δ M := by
  let D := mean y - m
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hD : 0 < D := by
    have hsum : (n : ℝ)*m < ∑ i, y i := by
      obtain ⟨i,hi⟩ := hne
      simpa [nsmul_eq_mul] using Finset.sum_lt_sum (s := Finset.univ)
        (fun i _ ↦ hy i) ⟨i,Finset.mem_univ _,hi⟩
    exact sub_pos.mpr ((lt_div_iff₀ hN).mpr (by simpa [mul_comm] using hsum))
  have ht := penalty_tails hn hm hy hmin
  have hpen : Tendsto (fun a ↦ penalty y a / a) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using ht.1.mul tendsto_inv_atTop_zero
  have hC : Tendsto (fun a ↦ mean y + (log (penalty y a)-penalty y a)/a) atTop (𝓝 D) := by
    have H := (ht.2.sub hpen).const_add (mean y)
    rw [sub_zero,← sub_eq_add_neg] at H
    exact H.congr (fun j ↦ by simp only [Function.comp_apply,sub_div])
  obtain ⟨A,hA⟩ := eventually_atTop.mp ((ht.1.eventually
    (Iio_mem_nhds zero_lt_one)).and (hC.eventually (Ioi_mem_nhds (half_lt_self hD))))
  let B := D/4
  have hB : 0 < B := by dsimp [B]; positivity
  refine ⟨exp (L-2),(1-log B-L)/B,A,exp_pos _,fun p q a hp hq ha ha' hF ↦ ?_⟩
  have h := eliminated_upper hn (fun i ↦ hm.trans_le (hy i)) hp hq ha
  obtain ⟨hpen,hslope⟩ := hA a ha'
  change penalty y a < 1 at hpen
  change D/2 < mean y + (log (penalty y a)-penalty y a)/a at hslope
  let r := p*a
  have hr : 0 < r := mul_pos hp ha
  have hU : L ≤ log r + 2 - r*(D/2) := by
    have HH := mul_le_mul_of_nonneg_left hslope.le hr.le
    linarith only [hF,h,hpen,HH]
  constructor
  · apply (le_log_iff_exp_le hr).mp
    have H := mul_pos hr (half_pos hD)
    linarith only [hU,H]
  · have ht := log_le_sub_one_of_pos (mul_pos hB hr)
    rw [log_mul hB.ne' hr.ne'] at ht
    apply (le_div_iff₀ hB).mpr
    have H : r*(D/2) = r*B+r*B := by dsimp [B]; ring
    linarith only [ht,hU,H]

private theorem allfree_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {p q a : ι → ℝ} {P Q A : ℝ} (hP : 0 < P) (hQ : 0 < Q) (hA : 0 < A)
    (hp : Tendsto p l (𝓝 P)) (hq : Tendsto q l (𝓝 Q)) (ha : Tendsto a l (𝓝 A))
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j) :
    Tendsto (fun j ↦ endpointObjective y (p j) (q j) (a j) 0) l
      (𝓝 (endpointObjective y P Q A 0)) := by
  have hG {x : ℝ} (hx : 0 < x) :
      ContinuousAt (fun t ↦ log (Gamma t)) x :=
    (hasDerivAt_Gamma_of_pos hx).continuousAt.log (Gamma_pos_of_pos hx).ne'
  have hβ : Tendsto (fun j ↦ -Beta.logBeta (p j,q j)) l (𝓝 (-Beta.logBeta (P,Q))) := by
    rw [log_normalizer hP hQ]
    apply ((((hG (add_pos hP hQ)).tendsto.comp (hp.add hq)).sub
      ((hG hP).tendsto.comp hp)).sub ((hG hQ).tendsto.comp hq)).congr'
    filter_upwards [hdom] with j hj
    exact (log_normalizer hj.1 hj.2.1).symm
  simp only [endpointObjective,add_zero,sub_eq_add_neg]
  apply tendsto_finsetSum
  intro i _
  have hgap := (((ha.mul_const (y i)).neg.rexp).const_sub (1 : ℝ)).log
    (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hA (hy i))))).ne'
  simpa only [sub_eq_add_neg] using
    (((ha.log hA.ne').add hβ).add (((hp.mul ha).mul_const (y i)).neg)).add
      ((hq.sub_const 1).mul hgap)

private theorem beta_slice (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    (hne : ∃ i j, y i ≠ y j) {A : ℝ} (hA : 0 < A) :
    ∃ g ∈ Beta.domain, ∀ w ∈ Beta.domain, w ≠ g →
      endpointObjective y w.1 w.2 A 0 < endpointObjective y g.1 g.2 A 0 := by
  let x := fun i ↦ exp (-(A*y i))
  have hx (i : Fin n) : x i ∈ Ioo (0 : ℝ) 1 :=
    ⟨exp_pos _,exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hA (hy i)))⟩
  have hxne : ∃ i j, x i ≠ x j := by
    obtain ⟨i,j,hij⟩ := hne
    exact ⟨i,j,fun h ↦ hij (mul_left_cancel₀ hA.ne' (neg_injective (Real.exp_injective h)))⟩
  obtain ⟨g,⟨hg,hgm⟩,huniq⟩ := Beta.jointMLE hn hx hxne
  refine ⟨g,hg,fun w hw hne ↦ ?_⟩
  have H (v : ℝ × ℝ) :
      endpointObjective y v.1 v.2 A 0 = Beta.logLik x v +
        ∑ i, (log A - A*y i) := by
    unfold endpointObjective Beta.logLik
    have hN : (∑ _ : Fin n, Beta.logBeta v) = (n : ℝ)*Beta.logBeta v := by
      simp [nsmul_eq_mul]
    rw [Finset.mul_sum,Finset.mul_sum,← hN,← Finset.sum_add_distrib,
      ← Finset.sum_sub_distrib,← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    simp only [x,log_exp,add_zero,Prod.eta]
    ring
  rw [H,H,add_lt_add_iff_right]
  apply lt_of_le_of_ne (hgm hw)
  intro he
  exact hne (huniq w ⟨hw,fun t ht ↦ he ▸ hgm ht⟩)

private theorem shape_concave (y : Fin n → ℝ) (a : ℝ) :
    ConcaveOn ℝ Beta.domain (fun v : ℝ × ℝ ↦ endpointObjective y v.1 v.2 a 0) := by
  refine ⟨(convex_Ioi _).prod (convex_Ioi _),?_⟩
  intro x hx z hz b c hb hc hbc
  have H := Beta.logBeta_strictConvex.convexOn.2 hx hz hb hc hbc
  simp only [endpointObjective,smul_eq_mul,Finset.mul_sum,← Finset.sum_add_distrib]
  apply Finset.sum_le_sum
  intro i _
  simp only [Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,zero_add] at H ⊢
  simp only [add_zero]
  linear_combination H + (log a-log (1-exp (-(a*y i))))*hbc

private def domain : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0)

private noncomputable def objective (y : Fin n → ℝ) (v : ℝ × ℝ × ℝ) : ℝ :=
  endpointObjective y v.1 v.2.1 v.2.2 0

private noncomputable def fittedPower (y : Fin n → ℝ) (m : ℝ) : ℝ :=
  let r := (n : ℝ)/∑ i, (y i-m)
  ∑ i, (log r - r*(y i-m))

private theorem gamma_reachable {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {g : ℝ × ℝ} (hg : g ∈ UnivariateML.Gamma.domain) :
    Tendsto (fun a : ℝ ↦ objective y (g.2/a,g.1,a)) (𝓝[>] 0)
      (𝓝 (gammaTotal y g.1 g.2)) :=
  small_power_joint_trace hy hg.1 hg.2 nhdsWithin_le_nhds tendsto_const_nhds tendsto_const_nhds
    ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun _ ha ↦ ⟨ha,hg.1,hg.2⟩)

private theorem power_reachable (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i) :
    let r := (n : ℝ)/∑ i, (y i-m)
    0 < r ∧ Tendsto (fun a : ℝ ↦ objective y (r/a,exp (a*m)/a,a)) atTop
      (𝓝 (fittedPower y m)) := by
  have H := moving_power_face_max hn hm hy hmin hne
  exact ⟨H.1,by simpa [objective,fittedPower,ite_self] using H.2.2⟩

private theorem large_power_cluster (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i)
    (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ domain)
    (ha : Tendsto (fun j ↦ (v j).2.2) atTop atTop) (L : ℝ)
    (hL : ∀ᶠ j in atTop, L ≤ objective y (v j)/(n : ℝ)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ R > 0,
      Tendsto (fun j ↦ (v (φ j)).1*(v (φ j)).2.2) atTop (𝓝 R) ∧
      ∀ J > (n : ℝ)*(log R-R*(mean y-m)), ∀ᶠ j in atTop, objective y (v (φ j)) < J := by
  let r := fun j ↦ (v j).1*(v j).2.2
  obtain ⟨δ,M,A,hδ,hbox⟩ := large_power_rate_box hn hm hy hmin hne L
  have hmemb : ∀ᶠ j in atTop, r j ∈ Icc δ M := by
    filter_upwards [hL,ha.eventually_ge_atTop A] with j hj hA
    exact hbox _ _ _ (hv j).1 (hv j).2.1 (hv j).2.2 hA hj
  obtain ⟨R,hR,φ,hφ,hr⟩ := isCompact_Icc.tendsto_subseq' hmemb.frequently
  have hRp : 0 < R := hδ.trans_le hR.1
  let p := fun j ↦ (v (φ j)).1
  let a := fun j ↦ (v (φ j)).2.2
  have hat : Tendsto a atTop atTop := ha.comp hφ.tendsto_atTop
  have hP : Tendsto p atTop (𝓝 0) := by
    have H := hr.mul (tendsto_inv_atTop_zero.comp hat)
    rw [mul_zero] at H
    exact H.congr (fun j ↦ mul_inv_cancel_right₀ (ne_of_gt (hv (φ j)).2.2) _)
  have hPc : Tendsto (fun j ↦ p j * log (p j) - p j - log (Gamma (p j+1))) atTop (𝓝 0) := by
    have h₁ := continuous_mul_log.continuousAt.tendsto.comp hP
    have hp₁ : Tendsto (fun j ↦ p j+1) atTop (𝓝 1) := by simpa only [zero_add] using hP.add_const 1
    have h₂ := ((hasDerivAt_Gamma_of_pos one_pos).continuousAt.log
      (Gamma_pos_of_pos one_pos).ne').tendsto.comp hp₁
    simpa [Gamma_one] using (h₁.sub hP).sub h₂
  have ht := penalty_tails hn hm hy hmin
  have hpen : Tendsto (fun j ↦ penalty y (a j)/a j) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (ht.1.comp hat).mul (tendsto_inv_atTop_zero.comp hat)
  have hC : Tendsto (fun j ↦ mean y + (log (penalty y (a j))-penalty y (a j))/a j)
      atTop (𝓝 (mean y-m)) := by
    have H := ((ht.2.comp hat).sub hpen).const_add (mean y)
    rw [sub_zero,← sub_eq_add_neg] at H
    exact H.congr (fun j ↦ by simp only [Function.comp_apply,sub_div])
  let N := (n : ℝ)
  have hN : 0 < N := Nat.cast_pos.mpr hn
  have H := ((((hr.log hRp.ne').add hPc).add (ht.1.comp hat)).sub (hr.mul hC)).const_mul N
  simp only [add_zero] at H
  refine ⟨φ,hφ,R,hRp,hr,fun J hJ ↦ ?_⟩
  filter_upwards [H.eventually (Iio_mem_nhds hJ)] with j hj
  have h := eliminated_upper_exact hn (fun i ↦ hm.trans_le (hy i))
    (hv (φ j)).1 (hv (φ j)).2.1 (hv (φ j)).2.2
  exact ((div_le_iff₀ hN).mp h).trans_lt (by simpa [mul_comm] using hj)

private theorem large_power_subsequence (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i)
    (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ domain)
    (ha : Tendsto (fun j ↦ (v j).2.2) atTop atTop) (L : ℝ)
    (hL : ∀ᶠ j in atTop, L ≤ objective y (v j)/(n : ℝ)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ∀ J > fittedPower y m, ∀ᶠ j in atTop, objective y (v (φ j)) < J := by
  obtain ⟨φ,hφ,R,hR,_,hL'⟩ := large_power_cluster hn hm hy hmin hne v hv ha L hL
  let N := (n : ℝ)
  have hN : 0 < N := Nat.cast_pos.mpr hn
  let D := ∑ i, (y i-m)
  have hD : 0 < D := Finset.sum_pos' (fun i _ ↦ sub_nonneg.mpr (hy i))
    (hne.imp fun i hi ↦ ⟨Finset.mem_univ _,sub_pos.mpr hi⟩)
  have he : N*(mean y-m)=D := by
    dsimp [mean,D,N]
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    field_simp [hN.ne'] <;> ring
  have hf (r : ℝ) : (∑ i, (log r-r*(y i-m))) = N*log r-r*D := by
    simp [N,D,Finset.sum_sub_distrib,← Finset.mul_sum,nsmul_eq_mul]
  have hU : N*(log R-R*(mean y-m)) ≤ fittedPower y m := by
    unfold fittedPower
    rw [hf,show N*(log R-R*(mean y-m))=N*log R-R*D by rw [← he]; ring]
    simpa [D,Finset.sum_sub_distrib,nsmul_eq_mul] using (rate_compare hN hD hR).1
  exact ⟨φ,hφ,fun J hJ ↦ hL' J (hU.trans_lt hJ)⟩

private theorem near_global (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i)
    {g : ℝ × ℝ} (hg : g ∈ UnivariateML.Gamma.domain)
    (hgstrict : ∀ w ∈ UnivariateML.Gamma.domain, w ≠ g →
      gammaTotal y w.1 w.2 < gammaTotal y g.1 g.2)
    (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ domain)
    (hbest : ∀ w ∈ domain, ∀ L < objective y w, ∀ᶠ j in atTop, L ≤ objective y (v j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ z ∈ domain, Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
        ∀ L > max (gammaTotal y g.1 g.2) (fittedPower y m),
          ∀ᶠ j in atTop, objective y (v (φ j)) < L) := by
  have hY (i : Fin n) : 0 < y i := hm.trans_le (hy i)
  have hyne : ∃ i j, y i ≠ y j := by
    obtain ⟨i,hi⟩ := hmin
    obtain ⟨j,hj⟩ := hne
    exact ⟨i,j,by rw [hi]; exact hj.ne⟩
  obtain ⟨A,φ,hφ,ht⟩ := CompactSpace.tendsto_subseq
    (fun j ↦ ((v j).2.2 : EReal))
  let a := fun j ↦ (v (φ j)).2.2
  have hap (j : ℕ) : 0 < a j := (hv (φ j)).2.2
  change Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 A) at ht
  cases A using EReal.rec with
  | bot =>
    obtain ⟨j,hj⟩ := ((EReal.tendsto_coe_nhds_bot_iff.mp ht).eventually_le_atBot 0).exists
    exact ((hap j).not_ge hj).elim
  | top =>
    let w : ℝ × ℝ × ℝ := (1,1,1)
    let L := objective y w - 1
    have hL : ∀ᶠ j in atTop, L / n ≤ objective y (v (φ j)) / n :=
      (hφ.tendsto_atTop.eventually (hbest w ⟨one_pos,one_pos,one_pos⟩ L (sub_lt_self _ zero_lt_one))).mono
        fun _ h ↦ div_le_div_of_nonneg_right h (Nat.cast_nonneg _)
    obtain ⟨ψ,hψ,hLim⟩ := large_power_subsequence hn hm hy hmin hne (v ∘ φ)
      (fun j ↦ hv (φ j)) (EReal.tendsto_coe_nhds_top_iff.mp ht) _ hL
    exact ⟨φ ∘ ψ,hφ.comp hψ,.inr fun L hL ↦ hLim _ ((le_max_right _ _).trans_lt hL)⟩
  | coe A =>
    have ha := EReal.tendsto_coe.mp ht
    rcases (ge_of_tendsto ha (.of_forall fun j ↦ (hap j).le)).lt_or_eq with hA | hA
    · obtain ⟨z,hz,hzg⟩ := beta_slice hn hY hyne hA
      let x := fun j ↦ ((v (φ j)).1,(v (φ j)).2.1)
      have H := GB3ConcaveLimit.tends_to_strict_max (D := Beta.domain)
        (f := fun j w ↦ endpointObjective y w.1 w.2 (a j) 0)
        (g := fun w ↦ endpointObjective y w.1 w.2 A 0)
        (isOpen_Ioi.prod isOpen_Ioi) hz (fun j ↦ shape_concave y (a j)) hzg
        (fun ψ hψ w b hw hb hw' ↦ allfree_trace hY hb.1 hb.2 hA
          ((continuous_fst.tendsto b).comp hw') ((continuous_snd.tendsto b).comp hw')
          (ha.comp hψ.tendsto_atTop) (.of_forall fun j ↦ ⟨(hw j).1,(hw j).2,hap (ψ j)⟩))
        (v := x) (fun j ↦ ⟨(hv (φ j)).1,(hv (φ j)).2.1⟩)
        (fun L hL ↦ hφ.tendsto_atTop.eventually
          (hbest (z.1,z.2,A) ⟨hz.1,hz.2,hA⟩ L hL))
      have h₁ := (continuous_fst.tendsto z).comp H
      have h₂ := (continuous_snd.tendsto z).comp H
      exact ⟨φ,hφ,.inl ⟨(z.1,z.2,A),⟨hz.1,hz.2,hA⟩,h₁.prodMk_nhds (h₂.prodMk_nhds ha)⟩⟩
    · subst A
      let x := fun j ↦ ((v (φ j)).2.1,(v (φ j)).1*a j)
      have hx (j : ℕ) : x j ∈ UnivariateML.Gamma.domain :=
        ⟨(hv (φ j)).2.1,mul_pos (hv (φ j)).1 (hap j)⟩
      have he (j : ℕ) : rateObjective y (a j) (x j) = objective y (v (φ j)) := by
        unfold rateObjective x objective
        rw [mul_div_cancel_right₀ _ (hap j).ne']
      have ht' (ψ : ℕ → ℕ) (hψ : StrictMono ψ) (w : ℕ → ℝ × ℝ) (b : ℝ × ℝ)
          (hw : ∀ j, w j ∈ UnivariateML.Gamma.domain) (hb : b ∈ UnivariateML.Gamma.domain)
          (hw' : Tendsto w atTop (𝓝 b)) :
          Tendsto (fun j ↦ rateObjective y (a (ψ j)) (w j)) atTop
            (𝓝 (gammaTotal y b.1 b.2)) :=
        small_power_joint_trace hY hb.1 hb.2 (ha.comp hψ.tendsto_atTop)
          ((continuous_fst.tendsto b).comp hw') ((continuous_snd.tendsto b).comp hw')
          (.of_forall fun j ↦ ⟨hap (ψ j),(hw j).1,(hw j).2⟩)
      have hv' (L : ℝ) (hL : L < gammaTotal y g.1 g.2) :
          ∀ᶠ j in atTop, L ≤ rateObjective y (a j) (x j) := by
        obtain ⟨a₀,ha₀,hLa⟩ := ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).and
          ((gamma_reachable hY hg).eventually (Ioi_mem_nhds hL))).exists
        filter_upwards [hφ.tendsto_atTop.eventually
          (hbest (g.2/a₀,g.1,a₀) ⟨div_pos hg.2 ha₀,hg.1,ha₀⟩ L hLa)] with j hj
        rwa [he]
      have hX := GB3ConcaveLimit.tends_to_strict_max (isOpen_Ioi.prod isOpen_Ioi)
        hg (fun j ↦ rateObjective_concave y (hap j)) hgstrict ht' hx hv'
      have hΓ := (ht' id strictMono_id x g hx hg hX).congr he
      exact ⟨φ,hφ,.inr fun L hL ↦ hΓ.eventually
        (Iio_mem_nhds ((le_max_left _ _).trans_lt hL))⟩

private theorem allfree_bounded (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i)
    {g : ℝ × ℝ} (hg : g ∈ UnivariateML.Gamma.domain)
    (hgstrict : ∀ w ∈ UnivariateML.Gamma.domain, w ≠ g →
      gammaTotal y w.1 w.2 < gammaTotal y g.1 g.2) :
    BddAbove (objective y '' domain) := by
  let D := domain
  let F := objective y
  let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
  let W := fittedPower y m
  have hY (i : Fin n) : 0 < y i := hm.trans_le (hy i)
  have hmaxseq (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ D)
      (hbest : ∀ z ∈ D, ∀ L < F z, ∀ᶠ j in atTop, L ≤ F (v j)) :
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ z ∈ D, Tendsto (fun j ↦ F (v (φ j))) atTop (𝓝 (F z))) ∨
          ∀ L > max (G g) W, ∀ᶠ j in atTop, F (v (φ j)) < L) := by
    obtain ⟨φ,hφ,hcases⟩ := near_global hn hm hy hmin hne hg hgstrict v hv hbest
    refine ⟨φ,hφ,?_⟩
    rcases hcases with hz | hb
    · obtain ⟨z,hz,ht⟩ := hz
      have h₁ := (continuous_fst.tendsto z).comp ht
      have h₂ := ((continuous_fst.comp continuous_snd).tendsto z).comp ht
      have h₃ := ((continuous_snd.comp continuous_snd).tendsto z).comp ht
      exact .inl ⟨z,hz,allfree_trace hY hz.1 hz.2.1 hz.2.2 h₁ h₂ h₃
        (.of_forall fun j ↦ ⟨(hv (φ j)).1,(hv (φ j)).2.1,(hv (φ j)).2.2⟩)⟩
    · exact .inr hb
  have hbdd : BddAbove (F '' D) := by
    by_contra h
    have hU (j : ℕ) : ∃ v ∈ D, (j : ℝ) < F v := by
      obtain ⟨-,⟨v,hv,rfl⟩,hl⟩ := not_bddAbove_iff.mp h (j : ℝ)
      exact ⟨v,hv,hl⟩
    choose v hv hV using hU
    have hi := tendsto_natCast_atTop_atTop (R := ℝ)
    have ht : Tendsto (fun j ↦ F (v j)) atTop atTop :=
      tendsto_atTop_mono (fun j ↦ (hV j).le) hi
    obtain ⟨φ,hφ,hz | he⟩ := hmaxseq v hv
      (fun z hz L hL ↦ ht.eventually_ge_atTop L)
    · obtain ⟨z,hz,hlim⟩ := hz
      obtain ⟨j,hj,hj'⟩ := ((ht.comp hφ.tendsto_atTop).eventually_ge_atTop (F z+1)).and
        (hlim.eventually (Iio_mem_nhds (lt_add_one (F z)))) |>.exists
      exact hj'.not_ge hj
    · let P := max (G g) W + 1
      obtain ⟨j,hj,hj'⟩ := ((ht.comp hφ.tendsto_atTop).eventually_ge_atTop P).and
        (he P (lt_add_one _)) |>.exists
      exact hj'.not_ge hj
  exact hbdd

private theorem constants_unbounded (hn : 0 < n) {c : ℝ} (hc : 0 < c) :
    ¬ BddAbove (objective (fun _ : Fin n ↦ c) '' domain) := by
  let z := exp (-c)
  have hz : 0 < z := exp_pos _
  have hz' : z < 1 := exp_lt_one_iff.mpr (neg_neg_of_pos hc)
  have hlog : log (1/z) = c := by simp [z,one_div,log_inv]
  have H := Endpoint3GeneralizedBeta.held_scale_first_shape_constant_path hn hz hz' one_pos
  have ht : Tendsto (fun a : ℝ ↦ objective (fun _ : Fin n ↦ c) (1,exp (a*c),a)) atTop atTop := by
    rw [hlog] at H
    apply (tendsto_atTop_add_const_right _ (∑ _ : Fin n, log z) H).congr
    intro a
    rw [one_mul,held_scale_chart one_pos (fun _ ↦ hz),sub_add_cancel]
    simp only [hlog,objective]
  rintro ⟨B,hB⟩
  obtain ⟨a,ha,hLa⟩ := ((eventually_gt_atTop (0 : ℝ)).and (ht.eventually_gt_atTop B)).exists
  exact hLa.not_ge (hB (mem_image_of_mem _ (show (1,exp (a*c),a) ∈ domain from
    ⟨one_pos,exp_pos _,ha⟩)))

set_option maxHeartbeats 650000 in
-- The three power regimes use different compactification coordinates.
/-- The held-endpoint criterion compares actual stationary witnesses
with both fitted limits, including equality. Constant data have
unbounded likelihood. -/
theorem held_scale_criterion (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective y v.1 v.2.1 v.2.2 0
    let r := (n : ℝ)/∑ i, (y i-m)
    let W := ∑ i, (log r-r*(y i-m))
    ((∀ i, y i = m) → ¬ BddAbove (F '' D) ∧ ¬ ∃ v ∈ D, IsMaxOn F D v) ∧
    ((∃ i, m < y i) →
      ∃ g ∈ UnivariateML.Gamma.domain,
        let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
        IsMaxOn G UnivariateML.Gamma.domain g ∧
        ((∃ v ∈ D, IsMaxOn F D v) ↔
          ∃ v ∈ D, fderiv ℝ F v = 0 ∧ max (G g) W ≤ F v)) := by
  intro D F r W
  have hY (i : Fin n) : 0 < y i := hm.trans_le (hy i)
  constructor
  · intro hc
    have he : y = fun _ ↦ m := funext hc
    have h : ¬ BddAbove (F '' D) := by
      change ¬ BddAbove (objective y '' domain)
      rw [he]
      exact constants_unbounded hn hm
    exact ⟨h,fun ⟨v,_,hv⟩ ↦ h ⟨F v,by rintro _ ⟨w,hw,rfl⟩; exact hv hw⟩⟩
  · intro hne
    have hyne : ∃ i j, y i ≠ y j := by
      obtain ⟨i,hi⟩ := hmin
      obtain ⟨j,hj⟩ := hne
      exact ⟨i,j,by rw [hi]; exact hj.ne⟩
    let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
    obtain ⟨g,⟨hg,hgm⟩,hguniq⟩ := gammaTotal_jointMLE hn hY hyne
    have hgstrict (w : ℝ × ℝ) (hw : w ∈ UnivariateML.Gamma.domain) (hne : w ≠ g) :
        G w < G g := by
      apply lt_of_le_of_ne (hgm hw)
      intro he
      exact hne (hguniq w ⟨hw,fun z hz ↦ he ▸ hgm hz⟩)
    have hγ := gamma_reachable hY hg
    obtain ⟨hr,hω⟩ := power_reachable hn hm hy hmin hne
    have hub (B : ℝ) (hB : ∀ v ∈ D, F v ≤ B) : max (G g) W ≤ B := by
      apply max_le
      · exact le_of_tendsto hγ ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun a ha ↦
          hB (g.2/a,g.1,a) ⟨div_pos hg.2 ha,hg.1,ha⟩)
      · exact le_of_tendsto hω ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦
          hB (r/a,exp (a*m)/a,a) ⟨div_pos hr ha,div_pos (exp_pos _) ha,ha⟩)
    refine ⟨g,hg,hgm,⟨?_,?_⟩⟩
    · rintro ⟨v,hv,hm⟩
      exact ⟨v,hv,(hm.isLocalMax ((isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioi)).mem_nhds hv)).fderiv_eq_zero,
        hub _ fun w hw ↦ hm hw⟩
    · rintro ⟨w,hw,_,hwval⟩
      have hmaxseq (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ D)
          (hbest : ∀ z ∈ D, ∀ L < F z, ∀ᶠ j in atTop, L ≤ F (v j)) :
          ∃ φ : ℕ → ℕ, StrictMono φ ∧
            ((∃ z ∈ D, Tendsto (fun j ↦ F (v (φ j))) atTop (𝓝 (F z))) ∨
              ∀ L > max (G g) W, ∀ᶠ j in atTop, F (v (φ j)) < L) := by
        obtain ⟨φ,hφ,hcases⟩ := near_global hn hm hy hmin hne hg hgstrict v hv hbest
        refine ⟨φ,hφ,?_⟩
        rcases hcases with hz | hb
        · obtain ⟨z,hz,ht⟩ := hz
          have h₁ := (continuous_fst.tendsto z).comp ht
          have h₂ := ((continuous_fst.comp continuous_snd).tendsto z).comp ht
          have h₃ := ((continuous_snd.comp continuous_snd).tendsto z).comp ht
          exact .inl ⟨z,hz,allfree_trace hY hz.1 hz.2.1 hz.2.2 h₁ h₂ h₃
            (.of_forall fun j ↦ ⟨(hv (φ j)).1,(hv (φ j)).2.1,(hv (φ j)).2.2⟩)⟩
        · exact .inr hb
      have hbdd : BddAbove (F '' D) :=
        allfree_bounded hn hm hy hmin hne hg hgstrict
      let B := sSup (F '' D)
      have hB : IsLUB (F '' D) B := isLUB_csSup ⟨F w,mem_image_of_mem F hw⟩ hbdd
      have H (v : ℝ × ℝ × ℝ) (hv : v ∈ D) : F v ≤ B := hB.1 (mem_image_of_mem F hv)
      by_cases he : B ≤ F w
      · exact ⟨w,hw,fun v hv ↦ (H v hv).trans he⟩
      have hstrict : max (G g) W < B := hwval.trans_lt (lt_of_not_ge he)
      have hA (j : ℕ) : ∃ v ∈ D, B-1/((j : ℝ)+1) < F v := by
        by_contra! h
        have hl : B ≤ B-1/((j : ℝ)+1) := hB.2 (by rintro _ ⟨v,hv,rfl⟩; exact h v hv)
        exact (sub_lt_self _ (by positivity)).not_ge hl
      choose v hv hV using hA
      have ha : Tendsto (fun j ↦ F (v j)) atTop (𝓝 B) := by
        apply tendsto_of_tendsto_of_tendsto_of_le_of_le
          (by simpa using (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_sub B)
          tendsto_const_nhds
        · exact fun j ↦ by simpa only [one_div] using (hV j).le
        · exact fun j ↦ H (v j) (hv j)
      obtain ⟨φ,hφ,hz | he⟩ := hmaxseq v hv (fun z hz L hzL ↦
        (ha.eventually (Ioi_mem_nhds (hzL.trans_le (H z hz)))).mono fun _ h ↦ h.le)
      · obtain ⟨z,hz,hlim⟩ := hz
        have hEq := tendsto_nhds_unique hlim (ha.comp hφ.tendsto_atTop)
        exact ⟨z,hz,fun v hv ↦ hEq ▸ H v hv⟩
      · obtain ⟨L,hL,hL'⟩ := exists_between hstrict
        obtain ⟨j,hj,hj'⟩ := ((ha.comp hφ.tendsto_atTop).eventually (Ioi_mem_nhds hL')).and
          (he L hL) |>.exists
        exact (lt_trans hj hj').false.elim

private theorem bounded_second_shape_loses (hn : 0 < n) {y : Fin n → ℝ}
    {m R : ℝ} (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m)
    (hpos : ∃ i, m < y i) (hR : 0 < R) {v : ℕ → ℝ × ℝ × ℝ}
    (hv : ∀ j, v j ∈ domain)
    (ha : Tendsto (fun j ↦ (v j).2.2) atTop atTop)
    (hr : Tendsto (fun j ↦ (v j).1*(v j).2.2) atTop (𝓝 R))
    {B : ℝ} (hW : fittedPower y m ≤ B)
    (hB : Tendsto (fun j ↦ objective y (v j)) atTop (𝓝 B)) :
    Tendsto (fun j ↦ (v j).2.1) atTop atTop := by
  let p := fun j ↦ (v j).1
  let q := fun j ↦ (v j).2.1
  let a := fun j ↦ (v j).2.2
  have hp : Tendsto p atTop (𝓝 0) := by
    have H := hr.mul (tendsto_inv_atTop_zero.comp ha)
    rw [mul_zero] at H
    exact H.congr (fun j ↦ mul_inv_cancel_right₀ (ne_of_gt (hv j).2.2) _)
  by_contra h
  change ¬Tendsto q atTop atTop at h
  rw [tendsto_atTop] at h
  push Not at h
  obtain ⟨M,hM⟩ := h
  obtain ⟨Q,hQ,φ,hφ,hq⟩ := (isCompact_Icc (a := (0 : ℝ)) (b := M)).tendsto_subseq'
    (hM.mono fun j hj ↦ ⟨(hv j).2.1.le,hj.le⟩)
  have hπ := hp.comp hφ.tendsto_atTop
  have hα := ha.comp hφ.tendsto_atTop
  have hρ := hr.comp hφ.tendsto_atTop
  have hRₐ := ((penalty_tails hn hm hy hmin).1).comp hα
  have hG {x : ℝ} (hx : 0 < x) : ContinuousAt (fun t ↦ log (Gamma t)) x :=
    (hasDerivAt_Gamma_of_pos hx).continuousAt.log (Gamma_pos_of_pos hx).ne'
  have hQ' : 0 < Q+1 := add_pos_of_nonneg_of_pos hQ.1 one_pos
  have hpq : Tendsto (fun j ↦ p (φ j)+q (φ j)+1) atTop (𝓝 (Q+1)) := by
    simpa only [Function.comp_apply,zero_add] using (hπ.add hq).add_const 1
  have hp₁ : Tendsto (fun j ↦ p (φ j)+1) atTop (𝓝 1) := by
    simpa only [Function.comp_apply,zero_add] using hπ.add_const 1
  have h' := (hG hQ').tendsto.comp hpq
  have h'' := (hG one_pos).tendsto.comp hp₁
  have h''' := ((hG hQ').tendsto.comp (hq.add_const 1))
  let c := fun j ↦ log (Gamma (p (φ j)+q (φ j)+1)) -
    log (Gamma (p (φ j)+1))-log (Gamma (q (φ j)+1))
  have hc : Tendsto c atTop (𝓝 0) := by
    simpa [c,Gamma_one] using (h'.sub h'').sub h'''
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hupper (j : ℕ) : objective y (v (φ j)) ≤ (n : ℝ)*
      (log (p (φ j)*a (φ j))+c j-p (φ j)*a (φ j)*mean y -
        (q (φ j)-1)*penalty y (a (φ j))) := by
    let k := φ j
    have hp' : 0 < p k := (hv k).1
    have hq' : 0 < q k := (hv k).2.1
    have ha' : 0 < a k := (hv k).2.2
    have hPQ := add_pos hp' hq'
    have hγ : -Beta.logBeta (p k,q k) =
        log (p k)+c j+log ((q k)/(p k+q k)) := by
      dsimp [c]
      change -Beta.logBeta (p k,q k) = _
      rw [log_normalizer hp' hq',
        Gamma_add_one hPQ.ne', Gamma_add_one hp'.ne', Gamma_add_one hq'.ne',
        log_mul hPQ.ne' (Gamma_pos_of_pos hPQ).ne',
        log_mul hp'.ne' (Gamma_pos_of_pos hp').ne',
        log_mul hq'.ne' (Gamma_pos_of_pos hq').ne',log_div hq'.ne' hPQ.ne']
      ring
    have hg : log (q k/(p k+q k)) ≤ 0 :=
      log_nonpos (div_nonneg hq'.le hPQ.le) ((div_le_one hPQ).mpr (by linarith))
    have hEq : objective y (v k) = (n : ℝ)*
        (log (a k) - Beta.logBeta (p k,q k) - p k*a k*mean y -
          (q k-1)*penalty y (a k)) := by
      unfold objective endpointObjective penalty mean
      simp only [p,q,a,add_zero,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
        Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,Finset.sum_neg_distrib]
      field_simp [hN.ne'] <;> ring
    rw [hEq,sub_eq_add_neg (log (a k)),hγ,log_mul hp'.ne' ha'.ne']
    apply mul_le_mul_of_nonneg_left _ hN.le
    linarith only [hg]
  have hU := ((((hρ.log hR.ne').add hc).sub (hρ.mul_const (mean y))).sub
    ((hq.sub_const 1).mul hRₐ)).const_mul (n : ℝ)
  simp only [add_zero,mul_zero,sub_zero] at hU
  have hcomp := le_of_tendsto_of_tendsto' (hB.comp hφ.tendsto_atTop) hU hupper
  let D := ∑ i, (y i-m)
  have hD : 0 < D := Finset.sum_pos' (fun i _ ↦ sub_nonneg.mpr (hy i))
    (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,sub_pos.mpr hi⟩)
  have hM' : (n : ℝ)*(mean y-m) = D := by
    dsimp [D,mean]
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    field_simp [hN.ne'] <;> ring
  have hW' : (n : ℝ)*(log R-R*(mean y-m)) ≤ fittedPower y m := by
    unfold fittedPower
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,← Finset.mul_sum]
    rw [show (n : ℝ)*(log R-R*(mean y-m))=(n : ℝ)*log R-R*D by rw [← hM']; ring]
    simpa [D,Finset.sum_sub_distrib,nsmul_eq_mul] using (rate_compare hN hD hR).1
  have hstrict : (n : ℝ)*(log R-R*mean y) < fittedPower y m :=
    (show (n : ℝ)*(log R-R*mean y) < (n : ℝ)*(log R-R*(mean y-m)) by
      nlinarith only [mul_pos hN (mul_pos hR hm)]).trans_le hW'
  exact hstrict.not_ge (hW.trans hcomp)

private theorem power_equality_penalties (hn : 0 < n) {y : Fin n → ℝ} {m R : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m)
    (hR : 0 < R) {v : ℕ → ℝ × ℝ × ℝ} (hv : ∀ j, v j ∈ domain)
    (ha : Tendsto (fun j ↦ (v j).2.2) atTop atTop)
    (hr : Tendsto (fun j ↦ (v j).1*(v j).2.2) atTop (𝓝 R))
    (hq : Tendsto (fun j ↦ (v j).2.1) atTop atTop)
    (hB : Tendsto (fun j ↦ objective y (v j)) atTop
      (𝓝 ((n : ℝ)*(log R-R*(mean y-m))))) :
    Tendsto (fun j ↦ log ((v j).2.1)/(v j).2.2) atTop (𝓝 m) ∧
      Tendsto (fun j ↦ (v j).2.1 * exp (-((v j).2.2*m))) atTop (𝓝 0) := by
  let p := fun j ↦ (v j).1
  let q := fun j ↦ (v j).2.1
  let a := fun j ↦ (v j).2.2
  let r := fun j ↦ p j*a j
  let t := fun j ↦ penalty y (a j)
  let E := fun j ↦ log (Gamma (q j+p j))-log (Gamma (q j))-p j*log (q j)
  let D := fun j ↦ q j*t j
  let K := fun j ↦ p j*log (D j)-D j
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hp : Tendsto p atTop (𝓝 0) := by
    have H := hr.mul (tendsto_inv_atTop_zero.comp ha)
    rw [mul_zero] at H
    exact H.congr (fun j ↦ mul_inv_cancel_right₀ (ne_of_gt (hv j).2.2) _)
  have ht := penalty_tails hn hm hy hmin
  have ht₁ : Tendsto t atTop (𝓝 0) := ht.1.comp ha
  have ht₂ : Tendsto (fun j ↦ log (t j)/a j) atTop (𝓝 (-m)) := ht.2.comp ha
  have hE : Tendsto E atTop (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [hq.eventually (GB3GammaRatio.uniform_log_gamma_ratio zero_le_one ε hε),
      hp.eventually (Iio_mem_nhds (show (0 : ℝ) < 1 from zero_lt_one))] with j hj hj'
    rw [Real.dist_eq,sub_zero]
    exact hj (p j) ⟨(hv j).1.le,hj'.le⟩
  have hpΓ : Tendsto (fun j ↦ log (Gamma (p j+1))) atTop (𝓝 0) := by
    have hp₁ : Tendsto (fun j ↦ p j+1) atTop (𝓝 1) := by simpa only [zero_add] using hp.add_const 1
    simpa [Gamma_one,Function.comp_def] using ((hasDerivAt_Gamma_of_pos one_pos).continuousAt.log
      (Gamma_pos_of_pos one_pos).ne').tendsto.comp hp₁
  let A := fun j ↦ log (r j)-r j*(mean y+log (t j)/a j)+t j+E j-log (Gamma (p j+1))
  have hA : Tendsto A atTop (𝓝 (log R-R*(mean y-m))) := by
    simpa [A,sub_eq_add_neg] using ((((hr.log hR.ne').sub
      (hr.mul (ht₂.const_add (mean y)))).add ht₁).add hE).sub hpΓ
  have htp (j : ℕ) : 0 < t j := (div_pos (exp_pos _) hN).trans_le
    (penalty_bounds hn hm hy hmin (hv j).2.2).1
  have hEq (j : ℕ) : objective y (v j)/(n : ℝ) = A j+K j := by
    have hp' : 0 < p j := (hv j).1
    have hq' : 0 < q j := (hv j).2.1
    have ha' : 0 < a j := (hv j).2.2
    have H : objective y (v j)/(n : ℝ) = log (a j) - Beta.logBeta (p j,q j) -
        r j*mean y - (q j-1)*t j := by
      unfold objective endpointObjective
      dsimp [r,t,penalty,mean]
      simp only [p,q,a,add_zero,Finset.sum_add_distrib,Finset.sum_sub_distrib,
        Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,
        Finset.sum_neg_distrib]
      field_simp [hN.ne'] <;> ring
    rw [H,sub_eq_add_neg (log (a j)),log_normalizer hp' hq']
    dsimp [A,E,K,D,r]
    rw [log_mul hp'.ne' ha'.ne',log_mul hq'.ne' (htp j).ne',Gamma_add_one hp'.ne',
      log_mul hp'.ne' (Gamma_pos_of_pos hp').ne']
    field_simp [ha'.ne'] <;> ring
  have hK : Tendsto K atTop (𝓝 0) := by
    have H := (hB.div_const (n : ℝ)).sub hA
    rw [mul_div_cancel_left₀ _ hN.ne',sub_self] at H
    exact H.congr (fun j ↦ by rw [hEq,add_sub_cancel_left])
  have hDp (j : ℕ) : 0 < D j := mul_pos (hv j).2.1 (htp j)
  have hd : ∀ᶠ j in atTop, D j < 1 := by
    filter_upwards [hp.eventually (Iio_mem_nhds (by norm_num : (0 : ℝ) < 1/2)),
      hK.eventually (Ioi_mem_nhds (by norm_num : (-1 : ℝ)/2 < 0))] with j hp' hK'
    by_contra! hh
    have h := log_le_sub_one_of_pos (hDp j)
    have hm := mul_le_mul_of_nonneg_left h (hv j).1.le
    have hn := mul_le_mul_of_nonneg_right hp'.le (sub_nonneg.mpr hh)
    dsimp only [K] at hK'
    linarith only [hm,hn,hh,hK']
  have hD : Tendsto D atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hK.neg)
    · exact .of_forall fun j ↦ (hDp j).le
    · filter_upwards [hd] with j hj
      have h := mul_nonpos_of_nonneg_of_nonpos (hv j).1.le
        (log_neg (hDp j) hj).le
      dsimp [K]
      linarith only [h]
  have hlog : Tendsto (fun j ↦ log (D j)/a j) atTop (𝓝 0) := by
    have ht := (hK.add hD).div hr hR.ne'
    simp only [add_zero,zero_div] at ht
    apply ht.congr
    intro j
    dsimp [K,r,p,a]
    field_simp [(ne_of_gt (hv j).1),(ne_of_gt (hv j).2.2)] <;> ring
  refine ⟨?_,?_⟩
  · have H := hlog.sub ht₂
    rw [zero_sub,neg_neg] at H
    exact H.congr fun j ↦ by
      dsimp [D]
      rw [log_mul (ne_of_gt (hv j).2.1) (htp j).ne',add_div]
      ring
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hD.const_mul (n : ℝ))
    · exact .of_forall fun j ↦ mul_nonneg (hv j).2.1.le (exp_pos _).le
    · exact .of_forall fun j ↦ by
        have H := (penalty_bounds hn hm hy hmin (hv j).2.2).1
        rw [mul_comm (n : ℝ) (D j)]
        apply (div_le_iff₀ hN).mp
        rw [mul_div_assoc]
        exact mul_le_mul_of_nonneg_left H (hv j).2.1.le

set_option maxHeartbeats 700000 in
-- The proof handles the finite-power, gamma and moving-power subsequences separately.
/-- The held-endpoint failure classification has unbounded collapse
on constants and only the fitted gamma and moving-power escapes
on nonconstant samples. The moving cutoff and its contact penalty
have separate necessary limits. -/
theorem held_scale_failure (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective y v.1 v.2.1 v.2.2 0
    let R := (n : ℝ)/∑ i, (y i-m)
    let W := ∑ i, (log R-R*(y i-m))
    ((∀ i, y i = m) → ¬ BddAbove (F '' D) ∧
      ∀ (v : ℕ → ℝ × ℝ × ℝ), (∀ j, v j ∈ D) →
        Tendsto (F ∘ v) atTop atTop →
        Tendsto (fun j ↦ (v j).2.1) atTop atTop ∧
        ∀ ε > 0, Tendsto (fun j ↦ ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-m|},
          exp (log ((v j).2.2) - Beta.logBeta ((v j).1,(v j).2.1) -
            (v j).1 * (v j).2.2 * u + ((v j).2.1-1)*log (1-exp (-((v j).2.2*u)))))
          atTop (𝓝 0)) ∧
    ((∃ i, m < y i) →
      let J := UnivariateML.Gamma.domain
      let G := fun g : ℝ × ℝ ↦ gammaTotal y g.1 g.2
      ∃ B, IsLUB (F '' D) B ∧
        (∃ g ∈ J, IsMaxOn G J g ∧ Tendsto (fun a : ℝ ↦ F (g.2/a,g.1,a))
          (𝓝[>] 0) (𝓝 (G g))) ∧
        Tendsto (fun a : ℝ ↦ F (R/a,exp (a*m)/a,a)) atTop (𝓝 W) ∧
        ∀ v : ℕ → ℝ × ℝ × ℝ, (∀ j, v j ∈ D) → Tendsto (F ∘ v) atTop (𝓝 B) →
          ∃ φ : ℕ → ℕ, StrictMono φ ∧
            ((∃ z ∈ D, IsMaxOn F D z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
            (∃ g ∈ J, IsMaxOn G J g ∧ B = G g ∧
              Tendsto (fun j ↦ ((v (φ j)).2.1,(v (φ j)).1*(v (φ j)).2.2)) atTop (𝓝 g) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 0)) ∨
            (B = W ∧
              Tendsto (fun j ↦ (v (φ j)).1*(v (φ j)).2.2) atTop (𝓝 R) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop atTop ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
              Tendsto (fun j ↦ log ((v (φ j)).2.1)/(v (φ j)).2.2) atTop (𝓝 m) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1 * exp (-((v (φ j)).2.2*m))) atTop (𝓝 0)))) := by
  intro D F R W
  have hY (i : Fin n) : 0 < y i := hm.trans_le (hy i)
  constructor
  · intro hc
    have he : y = fun _ ↦ m := funext hc
    change ¬ BddAbove (objective y '' domain) ∧ _
    refine ⟨by rw [he]; exact constants_unbounded hn hm,?_⟩
    intro v hv ht
    have h : Tendsto (fun j ↦ endpointObjective (fun _ : Fin n ↦ m) (v j).1
        (v j).2.1 (v j).2.2 0) atTop atTop := by simpa [F,Function.comp_def,he] using ht
    exact GB3HeldScaleConstant.held_scale_constant_concentration hn hm (.of_forall hv) h
  · intro hpos J G
    have hne : ∃ i j, y i ≠ y j := by
      obtain ⟨i,hi⟩ := hmin
      obtain ⟨j,hj⟩ := hpos
      exact ⟨i,j,by rw [hi]; exact hj.ne⟩
    obtain ⟨g,⟨hg,hgm⟩,hgu⟩ := gammaTotal_jointMLE hn hY hne
    have hgs (w : ℝ × ℝ) (hw : w ∈ J) (hne : w ≠ g) : G w < G g :=
      lt_of_le_of_ne (hgm hw) fun h ↦ hne (hgu w ⟨hw,fun t ht ↦ by
        change G t ≤ G w
        rw [h]
        exact hgm ht⟩)
    have hγ := gamma_reachable hY hg
    obtain ⟨hr,hω⟩ := power_reachable hn hm hy hmin hpos
    let B := sSup (F '' D)
    have hlub : IsLUB (F '' D) B :=
      isLUB_csSup ⟨F (1,1,1),mem_image_of_mem F ⟨one_pos,one_pos,one_pos⟩⟩
        (allfree_bounded hn hm hy hmin hpos hg hgs)
    have hB (v : ℝ × ℝ × ℝ) (hv : v ∈ D) : F v ≤ B := hlub.1 (mem_image_of_mem F hv)
    have hG : G g ≤ B := le_of_tendsto hγ ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono
      fun a ha ↦ hB (g.2/a,g.1,a) ⟨div_pos hg.2 ha,hg.1,ha⟩)
    have hW : W ≤ B := le_of_tendsto hω ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦
      hB (R/a,exp (a*m)/a,a) ⟨div_pos hr ha,div_pos (exp_pos _) ha,ha⟩)
    refine ⟨B,hlub,⟨g,hg,hgm,hγ⟩,hω,?_⟩
    intro v hv ht
    obtain ⟨A,φ,hφ,ha⟩ := CompactSpace.tendsto_subseq (fun j ↦ ((v j).2.2 : EReal))
    let w := v ∘ φ
    let a := fun j ↦ (w j).2.2
    have hw (j : ℕ) : w j ∈ D := hv (φ j)
    have hlim : Tendsto (F ∘ w) atTop (𝓝 B) := ht.comp hφ.tendsto_atTop
    change Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 A) at ha
    cases A using EReal.rec with
    | bot =>
      obtain ⟨j,hj⟩ := ((EReal.tendsto_coe_nhds_bot_iff.mp ha).eventually_le_atBot 0).exists
      exact ((hw j).2.2.not_ge hj).elim
    | top =>
      have ha' := EReal.tendsto_coe_nhds_top_iff.mp ha
      have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
      have hL : ∀ᶠ j in atTop, (B-1)/(n : ℝ) ≤ F (w j)/(n : ℝ) :=
        (hlim.eventually (Ioi_mem_nhds (sub_lt_self B zero_lt_one))).mono
          fun _ h ↦ div_le_div_of_nonneg_right h.le hN.le
      obtain ⟨ψ,hψ,r,hr',hR',hu⟩ := large_power_cluster hn hm hy hmin hpos
        w hw ha' ((B-1)/n) hL
      let ρ := φ ∘ ψ
      have hρ : StrictMono ρ := hφ.comp hψ
      let u := v ∘ ρ
      have hu' (j : ℕ) : u j ∈ D := hv (ρ j)
      have hβ : Tendsto (F ∘ u) atTop (𝓝 B) := ht.comp hρ.tendsto_atTop
      have hP : B ≤ (n : ℝ)*(log r-r*(mean y-m)) := by
        by_contra! h
        obtain ⟨L,hL,hL'⟩ := exists_between h
        obtain ⟨j,hj,hj'⟩ := ((hβ.eventually (Ioi_mem_nhds hL')).and (hu L hL)).exists
        exact (lt_trans hj hj').false.elim
      let T := ∑ i, (y i-m)
      have hT : 0 < T := Finset.sum_pos' (fun i _ ↦ sub_nonneg.mpr (hy i))
        (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,sub_pos.mpr hi⟩)
      have hE : (n : ℝ)*(mean y-m) = T := by
        dsimp [mean,T]
        rw [Finset.sum_sub_distrib]
        simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
        field_simp [hN.ne'] <;> ring
      have hF (t : ℝ) : (n : ℝ)*(log t-t*(mean y-m)) = (n : ℝ)*log t-t*T := by
        rw [← hE]
        ring
      have heq : W = (n : ℝ)*log R-R*T := by
        simp [W,T,Finset.sum_sub_distrib,← Finset.mul_sum,nsmul_eq_mul]
      have H := rate_compare hN hT hr'
      have H' : (n : ℝ)*log r-r*T = W := le_antisymm
        (by rw [heq]; exact H.1) (by rw [← hF]; exact hW.trans hP)
      have hR : r = R := H.2.mp (H'.trans heq)
      have he : B = W := le_antisymm (hP.trans_eq ((hF r).trans H')) hW
      have huA : Tendsto (fun j ↦ (u j).2.2) atTop atTop := ha'.comp hψ.tendsto_atTop
      have huQ := bounded_second_shape_loses hn hm hy hmin hpos hr' hu' huA hR' hW hβ
      have huB : Tendsto (fun j ↦ F (u j)) atTop
          (𝓝 ((n : ℝ)*(log r-r*(mean y-m)))) := by rw [hF,H',← he]; exact hβ
      have hK := power_equality_penalties hn hm hy hmin hr' hu' huA hR' huQ huB
      exact ⟨ρ,hρ,.inr (.inr ⟨he,hR ▸ hR',huA,huQ,hK⟩)⟩
    | coe A =>
      have ha' := EReal.tendsto_coe.mp ha
      rcases (ge_of_tendsto ha' (.of_forall fun j ↦ (hw j).2.2.le)).lt_or_eq with hA | hA
      · obtain ⟨z,hz,hzm⟩ := beta_slice hn hY hne hA
        let x := fun j ↦ ((w j).1,(w j).2.1)
        have H := GB3ConcaveLimit.tends_to_strict_max (D := Beta.domain)
          (f := fun j u ↦ endpointObjective y u.1 u.2 (a j) 0)
          (g := fun u ↦ endpointObjective y u.1 u.2 A 0)
          (isOpen_Ioi.prod isOpen_Ioi) hz (fun j ↦ shape_concave y (a j)) hzm
          (fun ψ hψ u b hu hb hu' ↦ allfree_trace hY hb.1 hb.2 hA
            ((continuous_fst.tendsto b).comp hu') ((continuous_snd.tendsto b).comp hu')
            (ha'.comp hψ.tendsto_atTop) (.of_forall fun j ↦ ⟨(hu j).1,(hu j).2,(hw (ψ j)).2.2⟩))
          (v := x) (fun j ↦ ⟨(hw j).1,(hw j).2.1⟩)
          (fun L hL ↦ (hlim.eventually (Ioi_mem_nhds
            (hL.trans_le (hB (z.1,z.2,A) ⟨hz.1,hz.2,hA⟩)))).mono fun _ h ↦ h.le)
        have h₁ := (continuous_fst.tendsto z).comp H
        have h₂ := (continuous_snd.tendsto z).comp H
        have hF := allfree_trace hY hz.1 hz.2 hA h₁ h₂ ha' (.of_forall hw)
        have he := tendsto_nhds_unique hF hlim
        exact ⟨φ,hφ,.inl ⟨(z.1,z.2,A),⟨hz.1,hz.2,hA⟩,fun u hu ↦ by
          change F u ≤ endpointObjective y z.1 z.2 A 0
          rw [he]
          exact hB u hu,
          h₁.prodMk_nhds (h₂.prodMk_nhds ha')⟩⟩
      · subst A
        obtain ⟨g',hg',hgm',H⟩ := held_scale_small_power_winner hn hY hne
        have hge : g' = g := hgu _ ⟨hg',hgm'⟩
        subst g'
        let u := fun j ↦ ((w j).2.1,(w j).1*a j)
        have hu (j : ℕ) : u j ∈ J := ⟨(hw j).2.1,mul_pos (hw j).1 (hw j).2.2⟩
        have ht' : Tendsto (fun j ↦ endpointObjective y ((u j).2/a j) (u j).1 (a j) 0)
            atTop (𝓝 B) := hlim.congr fun j ↦ by
          dsimp [F,w,u,a,Function.comp_def]
          rw [mul_div_cancel_right₀ _ (ne_of_gt (hv (φ j)).2.2)]
        obtain ⟨he,hl⟩ := (H a u B (fun j ↦ (hw j).2.2) hu ha' hG).mp ht'
        exact ⟨φ,hφ,.inr (.inl ⟨g,hg,hgm,he,hl,ha'⟩)⟩

end UnivariateML.GB3MovingPower

end
