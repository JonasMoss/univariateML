module

public import Asymptotics.Families.GenBetaSoftWindow

set_option linter.style.header false

/-! # Recovering the maximizing upper shape

The ratio of any maximizing upper shape to the explicit left gamma
trial tends to one as the power diverges. A deterministic estimate
controls even data-dependent choices and sample sizes.

## Deviations

The observations have a fixed positive lower bound, the lower shape
is at most one and the fitted rate is bounded away from zero.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GenBetaSoft
open LeftGammaRace (contact rawMarks)
open Twopiece4GedProfilePath (normalizedSum normalizedSum_bounds)
noncomputable section

variable {n : ℕ} {a p q c r d : ℝ} {x : Fin n → ℝ}


theorem proxy_drop (hn : 0 < n) (x : Fin n → ℝ)
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    let v := q / trial x a p
    (∑ i, proxy a p (trial x a p) (x i)) - (∑ i, proxy a p q (x i)) =
      n*p*(v-1-log v) := by
  intro v
  have hu := trial_pos hn x a hp
  have hs := mass_pos hn x a
  have h₁ : trial x a p * (∑ i, exp (-(a*x i))) = n*p := div_mul_cancel₀ _ hs.ne'
  have h₂ : (n:ℝ)*p*v = q * (∑ i, exp (-(a*x i))) := by
    change (n:ℝ)*p*(q / (n*p / mass x a)) = q * mass x a
    field_simp
  have hlog : log v = log q - log (trial x a p) := log_div hq.ne' hu.ne'
  simp only [proxy_eq ha hu, proxy_eq ha hq, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, hlog]
  linarith only [h₁, h₂]

theorem shape_bound (hn : 0 < n)
    (ha : 0 < a) (hp : 0 < p) (hp' : p ≤ 1) (hq : 0 < q)
    (hx : ∀ i, 0 < x i) (he : ∀ i, exp (-(a * x i)) ≤ d) (hd : d ≤ 1 / 2)
    (hfit : sample x a p (trial x a p) ≤ sample x a p q) :
    p*(√(q/trial x a p)-1)^2 ≤ 5*d := by
  obtain ⟨hl,hu⟩ := sample_bounds hn ha hp hp' hx he hd
  have ht := hl.trans (hfit.trans (hu q hq))
  have hh := proxy_drop hn x ha hp hq
  let v := q / trial x a p
  have hv : 0 < v := div_pos hq (trial_pos hn x a hp)
  have hlog := log_le_sub_one_of_pos (sqrt_pos.mpr hv)
  rw [log_sqrt hv.le] at hlog
  have hk : (√v-1)^2 ≤ v - 1 - log v := by nlinarith [sq_sqrt hv.le]
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  apply le_of_mul_le_mul_left _ hn'
  change (n:ℝ)*(p*(√v-1)^2) ≤ n*(5*d)
  change _ = n*p*(v-1-log v) at hh
  linarith only [ht,hh,mul_le_mul_of_nonneg_left hk (mul_pos hn' hp).le]

theorem shape_recovery (hc : 0 < c) (hr : 0 < r) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ a : ℝ in atTop, ∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ), (∀ i, c ≤ x i) →
      ∀ p ∈ Ioc (0:ℝ) 1, r ≤ p*a → ∀ q > 0, sample x a p (trial x a p) ≤ sample x a p q →
        |q/trial x a p-1| < ε := by
  let δ := min 1 (ε/4)
  have hδ : 0 < δ := lt_min one_pos (by positivity)
  filter_upwards [eventually_gt_atTop (0:ℝ),
    error_small hr hc (show 0 < δ^2/2 by positivity)] with a ha hd
  intro n hn x hx p hp hl q hq hfit
  have hy (i : Fin n) : 0 < x i := hc.trans_le (hx i)
  have he (i : Fin n) : exp (-(a*x i)) ≤ exp (-(a*c)) :=
    exp_le_exp.mpr (neg_le_neg (mul_le_mul_of_nonneg_left (hx i) ha.le))
  have hb := shape_bound hn ha hp.1 hp.2 hq hy he hd.1 hfit
  have h₁ := hd.2 1
  simp only [Nat.cast_one, mul_one, one_mul] at h₁
  have h₂ := mul_le_mul_of_nonneg_left ((div_le_iff₀ ha).mpr hl) (show 0 ≤ δ^2/2 by positivity)
  let v := q/trial x a p
  have hv : 0 < v := div_pos hq (trial_pos hn x a hp.1)
  have h₃ : (√v-1)^2 ≤ δ^2 := by
    apply le_of_mul_le_mul_left _ hp.1
    change p*(√v-1)^2 ≤ _ at hb
    linarith [mul_pos hp.1 (sq_pos_of_pos hδ)]
  have h₄ : |√v-1| ≤ δ := by
    rw [← sq_le_sq₀ (abs_nonneg _) hδ.le, sq_abs]
    exact h₃
  have h₅ : √v + 1 ≤ 3 := by linarith [(abs_le.mp h₄).2, show δ ≤ 1 from min_le_left _ _]
  change |v-1| < ε
  rw [show v-1 = (√v-1)*(√v+1) by nlinarith [sq_sqrt hv.le], abs_mul,
    abs_of_pos (show 0 < √v+1 by positivity)]
  exact (mul_le_mul h₄ h₅ (by positivity) hδ.le).trans_lt
    (by linarith [show δ ≤ ε/4 from min_le_right _ _])

/-- Express the observed finite upper shape as its multiplicative error
times the optimal soft contact level in the gamma comparison. -/
theorem scaled_shape (hn : 0 < n) (hr : 0 < r) (ha : 0 < a)
    (hp : 0 < p) (x : Fin n → ℝ) (c q : ℝ) :
    let τ := n*r/a
    let m := c - contact hn r x
    let y := fun i ↦ c + x i
    q * exp (-(a*m)) =
      (q / trial y a p) * (n*p / normalizedSum hn (rawMarks r x) τ) := by
  intro τ m y
  have ht : 0 < τ := by unfold τ; positivity
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hz : 0 < normalizedSum hn (rawMarks r x) τ :=
    zero_lt_one.trans_le (normalizedSum_bounds hn _ ht.le).1
  have hm : mass y a = exp (-(a*m)) * normalizedSum hn (rawMarks r x) τ := by
    unfold mass normalizedSum
    rw [Finset.mul_sum]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [← exp_add]
    congr 1
    unfold m y contact τ rawMarks
    field_simp
    ring
  unfold trial
  rw [hm]
  field_simp

/-- The contact-level and endpoint reports use the same fitted upper
shape and the same mark of the sample minimum. -/
theorem endpoint_coordinate (ha : 0 < a) (hq : 0 < q) (n : ℕ) (r m : ℝ) :
    n*r*(log q/a-m) = n*r/a*log (q*exp (-(a*m))) := by
  rw [log_mul hq.ne' (exp_pos _).ne', log_exp]
  field_simp
  ring

/-- Sequential version, valid for varying samples and trial rates.
Only comparison to the explicit trial in the upper shape is required. -/
theorem scaled_shape_limit {A P Q : ℕ → ℝ} {X : (n : ℕ) → Fin n → ℝ}
    {z t : ℝ} (hz : 0 < z) (hc : 0 < c) (hr : 0 < r)
    (ha : Tendsto A atTop atTop)
    (hp : Tendsto (fun n ↦ n * P n) atTop (𝓝 t))
    (hs : Tendsto (fun n ↦ if hn : 0 < n then
      normalizedSum hn (rawMarks r (X n)) (n * r / A n) else 0) atTop (𝓝 z))
    (hfit : ∀ᶠ n in atTop,
      let y := fun i ↦ c + X n i
      (∀ i, 0 ≤ X n i) ∧ P n ∈ Ioc (0 : ℝ) 1 ∧ r / 2 ≤ P n * A n ∧ 0 < Q n ∧
      sample y (A n) (P n) (trial y (A n) (P n)) ≤ sample y (A n) (P n) (Q n)) :
    Tendsto (fun n ↦ if hn : 0 < n then
      Q n * exp (-(A n*(c-contact hn r (X n)))) else 0) atTop (𝓝 (t/z)) := by
  let y (n : ℕ) := fun i ↦ c + X n i
  have hrat : Tendsto (fun n ↦ Q n / trial (y n) (A n) (P n)) atTop (𝓝 1) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [eventually_gt_atTop (0:ℕ), hfit,
      ha.eventually (shape_recovery hc (half_pos hr) hε)] with n hn hf he
    rw [Real.dist_eq]
    exact he hn (y n) (fun i ↦ le_add_of_nonneg_right (hf.1 i)) _ hf.2.1 hf.2.2.1 _
      hf.2.2.2.1 hf.2.2.2.2
  have hh := hrat.mul (hp.div hs hz.ne')
  rw [one_mul] at hh
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ), hfit, ha.eventually (eventually_gt_atTop (0:ℝ))]
    with n hn hf ha'
  simp only [Pi.div_apply, dite_eq_left hn]
  exact (scaled_shape hn hr ha' hf.2.1.1 (X n) c (Q n)).symm

end
end Asymptotics.GenBetaSoft
end
