module

public import UnivariateML.Family.FellerParetoComponents

set_option linter.style.header false

/-!
# Feller–Pareto scores with a held threshold

The stationary equations in log-excess coordinates, their reduction to a
power and a shape fraction, and the entropy and log-odds identities.

## Deviations

These are identities in the open parameter domain. They do not establish
the large-power bound, uniform normal-end expansions, or finiteness of
the stationary component count.
-/

@[expose] public section

namespace UnivariateML.FellerParetoScores

open Real Set Filter Topology GB4Failure GB4FellerPareto FellerParetoComponents

noncomputable section

variable {n : ℕ}

def avg (y : Fin n → ℝ) : ℝ := (∑ i, y i) / n

def t (y c a : ℝ) : ℝ := sigmoid (a * (y - c))

def cov (y : Fin n → ℝ) (c a : ℝ) : ℝ :=
  avg (fun i ↦ t (y i) c a * (y i - avg y))

/-- The four equations after centering the power score at the sample mean. -/
structure Scores (y : Fin n → ℝ) (c a p q : ℝ) : Prop where
  mean : avg (fun i ↦ t (y i) c a) = p / (p + q)
  power : a * (p + q) * cov y c a = 1
  left : avg (fun i ↦ log (t (y i) c a)) = Gamma.digamma p - Gamma.digamma (p + q)
  right : avg (fun i ↦ log (1 - t (y i) c a)) = Gamma.digamma q - Gamma.digamma (p + q)

def T (y c a m : ℝ) : ℝ := (t y c a - m) / (m * (1 - m))

def g (y : Fin n → ℝ) (c a m : ℝ) : ℝ :=
  a * avg (fun i ↦ T (y i) c a m * (y i - avg y))

def U (s : ℝ) : ℝ := -log s - Gamma.digamma (1 / s)

theorem avg_add (u v : Fin n → ℝ) :
    avg (fun i ↦ u i + v i) = avg u + avg v := by
  simp only [avg, Finset.sum_add_distrib, add_div]

theorem avg_sub (u v : Fin n → ℝ) :
    avg (fun i ↦ u i - v i) = avg u - avg v := by
  simp only [avg, Finset.sum_sub_distrib, sub_div]

theorem avg_mul (r : ℝ) (u : Fin n → ℝ) :
    avg (fun i ↦ r * u i) = r * avg u := by
  simp only [avg, ← Finset.mul_sum, mul_div_assoc]

theorem avg_const (hn : 0 < n) (r : ℝ) :
    avg (fun _ : Fin n ↦ r) = r := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp [avg, mul_div_cancel_left₀, hn']

private theorem logGamma_derivative {z : ℝ} (hz : 0 < z) :
    HasDerivAt (log ∘ Real.Gamma) (Gamma.digamma z) z :=
  ((hasDerivAt_Gamma_of_pos hz).log (Gamma_pos_of_pos hz).ne').differentiableAt.hasDerivAt

theorem digamma_step {z : ℝ} (hz : 0 < z) :
    Gamma.digamma (z + 1) = z⁻¹ + Gamma.digamma z := by
  have h := (logGamma_derivative (show 0 < z + 1 by positivity)).comp z
    ((hasDerivAt_id z).add_const 1)
  have h' := (hasDerivAt_log hz.ne').add (logGamma_derivative hz)
  have he : (fun t ↦ log t + (log ∘ Real.Gamma) t) =ᶠ[𝓝 z]
      (log ∘ Real.Gamma) ∘ (fun t ↦ t + 1) := by
    filter_upwards [Ioi_mem_nhds hz] with t ht
    change log t + log (Real.Gamma t) = log (Real.Gamma (t + 1))
    rw [Real.Gamma_add_one ht.ne', log_mul ht.ne' (Gamma_pos_of_pos ht).ne']
  simpa only [mul_one] using h.unique (h'.congr_of_eventuallyEq he.symm)

private theorem beta_deriv {P Q : ℝ → ℝ} {dp dq : ℝ}
    (hp : 0 < P 0) (hq : 0 < Q 0)
    (hP : HasDerivAt P dp 0) (hQ : HasDerivAt Q dq 0) :
    HasDerivAt (fun r ↦ Beta.logBeta (P r, Q r))
      (Gamma.digamma (P 0) * dp + Gamma.digamma (Q 0) * dq -
        Gamma.digamma (P 0 + Q 0) * (dp + dq)) 0 := by
  have h := (((logGamma_derivative hp).comp 0 hP).add
    ((logGamma_derivative hq).comp 0 hQ)).sub
    ((logGamma_derivative (add_pos hp hq)).comp 0 (hP.add hQ))
  apply h.congr_of_eventuallyEq
  filter_upwards [hP.continuousAt.eventually (Ioi_mem_nhds hp),
    hQ.continuousAt.eventually (Ioi_mem_nhds hq)] with r hr hs
  change 0 < P r at hr
  change 0 < Q r at hs
  simp only [Beta.logBeta, Beta.normalizer]
  rw [log_div (mul_pos (Gamma_pos_of_pos hr) (Gamma_pos_of_pos hs)).ne'
    (Gamma_pos_of_pos (add_pos hr hs)).ne',
    log_mul (Gamma_pos_of_pos hr).ne' (Gamma_pos_of_pos hs).ne']
  rfl

private def line (z d r : ℝ) : ℝ := z + r * d

@[simp] private theorem line_zero (z d : ℝ) : line z d 0 = z := by simp [line]

private theorem line_deriv (z d : ℝ) : HasDerivAt (line z d) d 0 := by
  simpa only [one_mul, id_eq] using!
    (((hasDerivAt_id (0 : ℝ)).mul_const d).const_add z)

private def path (c a p q dc da dp dq r : ℝ) : Param :=
  (line c dc r, line a da r, line p dp r, line q dq r)

private def direction (y μ c a p q dc da dp dq : ℝ) : ℝ :=
  da / a + (da * (μ - c) - dc * a) * (p - (p + q) * t y c a) +
    (da * p) * (y - μ) - (da * (p + q)) * (t y c a * (y - μ)) +
    dp * (log (t y c a) - (Gamma.digamma p - Gamma.digamma (p + q))) +
    dq * (log (1 - t y c a) - (Gamma.digamma q - Gamma.digamma (p + q)))

private theorem density_deriv (y μ c : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) (dc da dp dq : ℝ) :
    HasDerivAt (fun r ↦ logDensity (path c a p q dc da dp dq r) y)
      (direction y μ c a p q dc da dp dq) 0 := by
  have hb := beta_deriv (by simpa using hp : 0 < line p dp 0)
    (by simpa using hq : 0 < line q dq 0) (line_deriv p dp) (line_deriv q dq)
  have ht : HasDerivAt (fun r ↦ t y (line c dc r) (line a da r))
      (t y c a * (1 - t y c a) * (da * (y - c) + a * -dc)) 0 := by
    have he := (line_deriv a da).mul ((line_deriv c dc).const_sub y)
    simpa only [t, line_zero, Function.comp_def, Pi.mul_apply] using
      (hasDerivAt_sigmoid _).comp 0 he
  have ht₀ : 0 < t y c a := sigmoid_pos _
  have ht₁ : 0 < 1 - t y c a := sub_pos.mpr (sigmoid_lt_one _)
  have hL := ht.log (by simpa only [line_zero] using ht₀.ne')
  have hR := (ht.const_sub 1).log (by simpa only [line_zero] using ht₁.ne')
  have h := ((((line_deriv a da).log (by simpa only [line_zero] using ha.ne')).sub hb).add
    ((line_deriv p dp).mul hL)).add ((line_deriv q dq).mul hR)
  simp only [line_zero] at h
  convert h using 1
  · rfl
  unfold direction
  rw [show t y c a * (1 - t y c a) * (da * (y - c) + a * -dc) / t y c a =
        (1 - t y c a) * (da * (y - c) + a * -dc) by
        rw [mul_assoc, mul_div_cancel_left₀ _ ht₀.ne'],
    show -(t y c a * (1 - t y c a) * (da * (y - c) + a * -dc)) / (1 - t y c a) =
        -(t y c a * (da * (y - c) + a * -dc)) by
        rw [neg_div, mul_right_comm, mul_div_cancel_right₀ _ ht₁.ne']]
  ring

theorem objective_deriv (hn : 0 < n) (y : Fin n → ℝ) (c : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) (dc da dp dq : ℝ) :
    fderiv ℝ (objective y) (c, a, p, q) (dc, da, dp, dq) =
      da / a + (da * (avg y - c) - dc * a) * (p - (p + q) * avg (fun i ↦ t (y i) c a)) -
        da * (p + q) * cov y c a +
        dp * (avg (fun i ↦ log (t (y i) c a)) - (Gamma.digamma p - Gamma.digamma (p + q))) +
        dq * (avg (fun i ↦ log (1 - t (y i) c a)) -
          (Gamma.digamma q - Gamma.digamma (p + q))) := by
  have hz : path c a p q dc da dp dq 0 ∈ Domain := by
    simp only [path, line_zero]
    exact ⟨mem_univ _, ha, hp, hq⟩
  have hd : HasDerivAt (path c a p q dc da dp dq) (dc, da, dp, dq) 0 :=
    (line_deriv c dc).prodMk ((line_deriv a da).prodMk
      ((line_deriv p dp).prodMk (line_deriv q dq)))
  have h := (MC3FellerPareto.objective_analytic hn y hz).differentiableAt.hasFDerivAt
    |>.comp_hasDerivAt 0 hd
  have hs : HasDerivAt (objective y ∘ path c a p q dc da dp dq)
      (avg (fun i ↦ direction (y i) (avg y) c a p q dc da dp dq)) 0 :=
    (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦
      density_deriv (y i) (avg y) c ha hp hq dc da dp dq)).div_const (n : ℝ)
  have he := h.unique hs
  simp only [path, line_zero] at he
  rw [he]
  simp only [direction, avg_add, avg_sub, avg_mul, avg_const hn, cov, sub_self,
    mul_zero, add_zero]

theorem stationary_iff (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) {c a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    (c, a, p, q) ∈ stationary x threshold ↔
      Scores (logExcess x threshold) c a p q := by
  let y := logExcess x threshold
  have hchart : physicalObjective x threshold = fun z ↦ objective y z - jacobian x threshold :=
    funext (physical_chart hx)
  have hN := add_pos hp hq
  have hd := objective_deriv hn y c ha hp hq
  constructor
  · intro hz
    have hf := hz.2
    rw [hchart, fderiv_sub_const] at hf
    simp only [hf, zero_apply] at hd
    have hm : p - (p + q) * avg (fun i ↦ t (y i) c a) = 0 := by
      have he := hd 1 0 0 0
      simp only [one_mul, zero_mul, zero_div, zero_add, sub_zero, zero_sub, add_zero,
        neg_mul] at he
      exact (mul_eq_zero.mp (show a * (p - (p + q) * avg (fun i ↦ t (y i) c a)) = 0
        by linarith only [he])).resolve_left ha.ne'
    refine ⟨(eq_div_iff hN.ne').mpr (by rw [mul_comm]; exact (sub_eq_zero.mp hm).symm),
      ?_, ?_, ?_⟩
    · have he := hd 0 1 0 0
      simp only [hm, mul_zero, add_zero, one_mul, zero_mul] at he
      have hv := (div_eq_iff ha.ne').mp (sub_eq_zero.mp he.symm)
      unfold y at hv
      linear_combination -hv
    · have he := hd 0 0 1 0
      simp only [zero_mul, zero_div, one_mul, zero_add, add_zero, sub_zero] at he
      exact sub_eq_zero.mp he.symm
    · have he := hd 0 0 0 1
      simp only [zero_mul, zero_div, one_mul, zero_add, add_zero, sub_zero] at he
      exact sub_eq_zero.mp he.symm
  · intro h
    refine ⟨⟨mem_univ _, ha, hp, hq⟩, ?_⟩
    rw [hchart, fderiv_sub_const]
    apply ContinuousLinearMap.ext
    rintro ⟨dc, da, dp, dq⟩
    rw [hd, zero_apply]
    unfold y
    rw [h.mean, h.left, h.right, mul_div_cancel₀ _ hN.ne']
    simp only [sub_self, mul_zero, add_zero]
    apply sub_eq_zero.mpr
    apply (div_eq_iff ha.ne').mpr
    linear_combination -da * h.power


theorem log_odds (y c a : ℝ) :
    log (t y c a) - log (1 - t y c a) = a * (y - c) := by
  let z := a * (y - c)
  have h : 1 + exp (-z) = (1 + exp z) * exp (-z) := by
    rw [add_mul, one_mul, ← exp_add, add_neg_cancel, exp_zero, add_comm]
  change log (sigmoid z) - log (1 - sigmoid z) = z
  rw [← sigmoid_neg, sigmoid_def, sigmoid_def, neg_neg, h,
    log_inv, log_inv, log_mul (by positivity) (exp_pos _).ne', log_exp]
  ring

variable {y : Fin n → ℝ} {c a p q : ℝ}

theorem Scores.location (h : Scores y c a p q) (hn : 0 < n) :
    a * (avg y - c) = Gamma.digamma p - Gamma.digamma q := by
  have he := congrArg avg (funext (fun i ↦ log_odds (y i) c a))
  rw [avg_sub, avg_mul, avg_sub, avg_const hn, h.left, h.right] at he
  linear_combination -he

def entropy (u : ℝ) : ℝ := -u * log u - (1 - u) * log (1 - u)

private theorem entropy_value (z μ c a : ℝ) :
    entropy (t z c a) =
      0 - log (1 - t z c a) - a * (t z c a * (z - μ)) -
        (a * (μ - c)) * t z c a := by
  unfold entropy
  linear_combination -(t z c a) * log_odds z c a

/-- Entropy identity after absorbing the covariance term by digamma recurrence. -/
theorem Scores.entropy_mean (h : Scores y c a p q) (hn : 0 < n)
    (hp : 0 < p) (hq : 0 < q) :
    avg (fun i ↦ entropy (t (y i) c a)) =
      Gamma.digamma (p + q + 1) - p / (p + q) * Gamma.digamma (p + 1) -
        (1 - p / (p + q)) * Gamma.digamma (q + 1) := by
  have hN := add_pos hp hq
  have he : a * cov y c a = (p + q)⁻¹ := by
    rw [inv_eq_one_div, eq_div_iff hN.ne']
    rw [mul_right_comm]
    exact h.power
  unfold cov at he
  rw [show (fun i ↦ entropy (t (y i) c a)) = _ from
    funext (fun i ↦ entropy_value (y i) (avg y) c a)]
  rw [avg_sub, avg_sub, avg_sub, avg_const hn, avg_mul, avg_mul, h.right, h.location hn,
    h.mean, he,
    digamma_step hp, digamma_step hq, digamma_step hN]
  field_simp
  ring


private theorem mean_strictAnti (hn : 0 < n) (y : Fin n → ℝ) (ha : 0 < a) :
    StrictAnti (fun c ↦ avg (fun i ↦ t (y i) c a)) := by
  intro c d hcd
  apply div_lt_div_of_pos_right _ (show 0 < (n : ℝ) by exact_mod_cast hn)
  apply Finset.sum_lt_sum_of_nonempty ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  intro i _
  exact sigmoid_lt (mul_lt_mul_of_pos_left (sub_lt_sub_left hcd _) ha)

/-- No two stationary points share the same power and lower shape fraction. -/
theorem coordinates_injOn (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) :
    InjOn coordinates (stationary x threshold) := by
  rintro ⟨c,a,p,q⟩ hz ⟨d,b,u,v⟩ hw h
  obtain ⟨rfl, hm⟩ : a = b ∧ p / (p + q) = u / (u + v) := Prod.mk.inj h
  have ha : 0 < a := hz.1.2.1
  have hp : 0 < p := hz.1.2.2.1
  have hq : 0 < q := hz.1.2.2.2
  have hs := (stationary_iff hn hx ha hp hq).mp hz
  have ht := (stationary_iff hn hx ha hw.1.2.2.1 hw.1.2.2.2).mp hw
  have he := (mean_strictAnti hn (logExcess x threshold) ha).injective
    (hs.mean.trans (hm.trans ht.mean.symm))
  subst d
  have hcov : cov (logExcess x threshold) c a ≠ 0 := by
    intro hc
    have hpow := hs.power
    rw [hc, mul_zero] at hpow
    exact zero_ne_one hpow
  have hN := mul_left_cancel₀ ha.ne' (mul_right_cancel₀ hcov (hs.power.trans ht.power.symm))
  rw [← hN] at hm
  have hpu := (div_left_inj₀ (add_pos hp hq).ne').mp hm
  subst u
  have hqv : q = v := add_left_cancel hN
  subst v
  rfl


theorem T_centered (hn : 0 < n) (h : Scores y c a p q) :
    avg (fun i ↦ T (y i) c a (p / (p + q))) = 0 := by
  have he (i : Fin n) (m : ℝ) :
      T (y i) c a m = (m * (1 - m))⁻¹ * (t (y i) c a - m) := by
    rw [T, div_eq_mul_inv, mul_comm]
  simp only [he, avg_mul, avg_sub, avg_const hn, h.mean, sub_self, mul_zero]

theorem scaled_g (hn : 0 < n) {m : ℝ} (hm : 0 < m) (hm' : m < 1) (y : Fin n → ℝ)
    (c a : ℝ) : m * (1 - m) * g y c a m = a * cov y c a := by
  have h₀ := (mul_pos hm (sub_pos.mpr hm')).ne'
  unfold g cov
  rw [mul_left_comm, ← avg_mul]
  have he (i : Fin n) :
      m * (1 - m) * (T (y i) c a m * (y i - avg y)) =
        t (y i) c a * (y i - avg y) - m * (y i - avg y) := by
    rw [T, ← mul_assoc, mul_div_cancel₀ _ h₀, sub_mul]
  simp only [he, avg_sub, avg_mul, avg_const hn, sub_self, mul_zero, sub_zero]

theorem shape_inverses (hn : 0 < n) (hp : 0 < p) (hq : 0 < q)
    (hpower : a * (p + q) * cov y c a = 1) :
    let m := p / (p + q)
    let G := g y c a m
    1 / p = (1 - m) * G ∧ 1 / q = m * G ∧ 1 / (p + q) = m * (1 - m) * G := by
  intro m G
  have hN := add_pos hp hq
  have hm : 0 < m := div_pos hp hN
  have hm' : m < 1 := (div_lt_one hN).mpr (lt_add_of_pos_right _ hq)
  have he : 1 / (p + q) = m * (1 - m) * G := by
    rw [show G = g y c a m from rfl, scaled_g hn hm hm', div_eq_iff hN.ne', mul_right_comm]
    exact hpower.symm
  have hpm : m * (p + q) = p := div_mul_cancel₀ _ hN.ne'
  have hqm : (1 - m) * (p + q) = q := by rw [sub_mul, one_mul, hpm, add_sub_cancel_left]
  refine ⟨?_, ?_, he⟩
  · rw [div_eq_iff hp.ne', ← hpm]
    linear_combination (div_eq_iff hN.ne').mp he
  · rw [div_eq_iff hq.ne', ← hqm]
    linear_combination (div_eq_iff hN.ne').mp he

theorem U_inv (z : ℝ) : U (1 / z) = log z - Gamma.digamma z := by
  simp only [U, one_div, log_inv, neg_neg, inv_inv]

private theorem gap_iff (hn : 0 < n) (u v : Fin n → ℝ) {r N : ℝ}
    (hr : 0 < r) (hN : 0 < N) (hu : ∀ i, 0 < u i)
    (hv : ∀ i, v i = u i / (r / N)) :
    -avg (fun i ↦ log (v i)) = U (1 / r) - U (1 / N) ↔
      avg (fun i ↦ log (u i)) = Gamma.digamma r - Gamma.digamma N := by
  have he (i : Fin n) : log (v i) = log (u i) - (log r - log N) := by
    rw [hv, log_div (hu i).ne' (div_pos hr hN).ne', log_div hr.ne' hN.ne']
  simp only [he, avg_sub, avg_const hn, U_inv]
  constructor <;> intro h <;> linarith only [h]

/-- Both residuals in the reduced chart, with the denominator conditions
supplied by the two positive beta shapes. -/
def Residuals (y : Fin n → ℝ) (c a m : ℝ) : Prop :=
  let G := g y c a m
  (-avg (fun i ↦ log (1 + (1 - m) * T (y i) c a m)) =
    U ((1 - m) * G) - U (m * (1 - m) * G)) ∧
  (-avg (fun i ↦ log (1 - m * T (y i) c a m)) =
    U (m * G) - U (m * (1 - m) * G))

theorem residuals_iff (hn : 0 < n) (hp : 0 < p) (hq : 0 < q)
    (hmean : avg (fun i ↦ t (y i) c a) = p / (p + q))
    (hpower : a * (p + q) * cov y c a = 1) :
    Residuals y c a (p / (p + q)) ↔ Scores y c a p q := by
  let m := p / (p + q)
  have hN := add_pos hp hq
  have hm : 0 < m := div_pos hp hN
  have hq' : q / (p + q) = 1 - m := by
    unfold m
    field_simp
    ring
  have hw : 0 < 1 - m := hq' ▸ div_pos hq hN
  have hl := gap_iff hn (fun i ↦ t (y i) c a)
    (fun i ↦ 1 + (1 - m) * T (y i) c a m) hp hN (fun _ ↦ sigmoid_pos _)
    (by
      intro i
      change 1 + (1 - m) * T (y i) c a m = t (y i) c a / m
      unfold T
      field_simp
      ring)
  have hr := gap_iff hn (fun i ↦ 1 - t (y i) c a)
    (fun i ↦ 1 - m * T (y i) c a m) hq hN (fun _ ↦ sub_pos.mpr (sigmoid_lt_one _))
    (by
      intro i
      rw [hq', T]
      field_simp
      ring)
  obtain ⟨h₁,h₂,h₃⟩ := shape_inverses hn hp hq (y := y) (c := c) (a := a) hpower
  unfold Residuals
  dsimp only
  rw [← h₁, ← h₂, ← h₃]
  exact ⟨fun h ↦ ⟨hmean, hpower, hl.mp h.1, hr.mp h.2⟩,
    fun h ↦ ⟨hl.mpr h.left, hr.mpr h.right⟩⟩

/-- Uniform control including arbitrarily small or large shape fractions.
A nonzero third central moment keeps the stationary set away from zero power. -/
theorem Scores.small_power (h : Scores y c a p q) (hn : 0 < n)
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    {L B D : ℝ} (hy : ∀ i, y i ∈ Icc L B) (hspan : B - L ≤ D)
    (hD : 0 < D) (hsmall : a * D ≤ 1 / 100) :
    let m := p / (p + q)
    (∀ i, |T (y i) c a m - a * (y i - avg y)| ≤ 3 * (a * D) ^ 2) ∧
    (∀ i, |T (y i) c a m| ≤ 2 * (a * D)) ∧
    |avg (fun i ↦ (y i - avg y) ^ 3)| ≤ 69 * a * D ^ 4 := by
  intro m
  have hN := add_pos hp hq
  have had := mul_pos ha hD
  have hy' (i : Fin n) : a * y i ∈ Icc (a * L) (a * B) :=
    ⟨mul_le_mul_of_nonneg_left (hy i).1 ha.le, mul_le_mul_of_nonneg_left (hy i).2 ha.le⟩
  have hspan' : a * B - a * L ≤ a * D := by
    rw [← mul_sub]
    exact mul_le_mul_of_nonneg_left hspan ha.le
  have he (i : Fin n) : ShapeFacesFellerPareto.logistic (a * c) (a * y i) = t (y i) c a := by
    rw [ShapeFacesFellerPareto.logistic, t, sigmoid_def, mul_sub, neg_sub]
  have hs := ShapeFacesFellerPareto.logistic_standardization hn had hsmall hspan' (a * c)
    (fun i ↦ a * y i) hy'
  simp only [show @ShapeFacesFellerPareto.avg n = @avg n from rfl] at hs
  simp only [he, avg_mul, h.mean, ← mul_sub] at hs
  obtain ⟨hm₀,hm₁,hcenter,hv,hdiff,hT⟩ := hs
  refine ⟨hdiff,hT,?_⟩
  have hr := (residuals_iff hn hp hq h.mean h.power).mpr h
  obtain ⟨h₁,h₂,h₃⟩ := shape_inverses hn hp hq h.power
  unfold Residuals at hr
  dsimp only at hr
  rw [← h₁, ← h₂, ← h₃, U_inv, U_inv, U_inv] at hr
  have hpm : m * (p + q) = p := div_mul_cancel₀ _ hN.ne'
  have hqm : (1 - m) * (p + q) = q := by rw [sub_mul, one_mul, hpm, add_sub_cancel_left]
  have hb := ShapeFacesFellerPareto.normalized_score_moment_bound hn had hsmall hm₀ hm₁ hN
    (fun i ↦ T (y i) c a m) (fun i ↦ a * (y i - avg y)) hT hcenter hv hdiff
    (by
      rw [hpm]
      simpa only [ShapeFacesFellerPareto.leftGap, ShapeFacesFellerPareto.avg, m,
        Finset.sum_neg_distrib, neg_div, avg, Gamma.scoreGap] using hr.1)
    (by
      rw [hqm]
      simpa only [ShapeFacesFellerPareto.rightGap, ShapeFacesFellerPareto.avg, m,
        Finset.sum_neg_distrib, neg_div, avg, Gamma.scoreGap] using hr.2)
  simp only [mul_pow, ← Finset.mul_sum, mul_div_assoc, abs_mul, abs_of_pos (pow_pos ha 3)] at hb
  apply le_of_mul_le_mul_left _ (pow_pos ha 3)
  unfold avg
  exact hb.trans_eq (by ring)


/-- Multiplying the log odds by the centered transform removes the
unknown intercept, so this identity is uniform in the log scale. -/
theorem Scores.centered_product (h : Scores y c a p q) (hn : 0 < n) :
    let m := p / (p + q)
    avg (fun i ↦ T (y i) c a m * (log (t (y i) c a) - log (1 - t (y i) c a))) =
      g y c a m := by
  intro m
  have he (i : Fin n) :
      T (y i) c a m * (log (t (y i) c a) - log (1 - t (y i) c a)) =
        a * (T (y i) c a m * (y i - avg y)) + (a * (avg y - c)) * T (y i) c a m := by
    rw [log_odds]
    ring
  have ht : avg (fun i ↦ T (y i) c a m) = 0 := T_centered hn h
  simp only [he, avg_add, avg_mul, ht, mul_zero, add_zero, g]


/-- For nonzero log-excess skewness both arguments of the minimum are positive. -/
theorem Scores.power_lower (h : Scores y c a p q) (hn : 0 < n)
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    {L B D : ℝ} (hy : ∀ i, y i ∈ Icc L B) (hspan : B - L ≤ D) (hD : 0 < D) :
    min ((1 / 100) / D) (|avg (fun i ↦ (y i - avg y) ^ 3)| / (69 * D ^ 4)) ≤ a := by
  by_cases hsmall : a * D ≤ 1 / 100
  · refine le_trans (min_le_right _ _) ?_
    rw [div_le_iff₀ (by positivity : 0 < 69 * D ^ 4)]
    exact (h.small_power hn ha hp hq hy hspan hD hsmall).2.2.trans_eq (by ring)
  · exact le_trans (min_le_left _ _) ((div_le_iff₀ hD).mpr (not_le.mp hsmall).le)

end
end UnivariateML.FellerParetoScores
