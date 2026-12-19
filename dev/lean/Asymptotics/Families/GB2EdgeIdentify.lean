module

public import Asymptotics.Families.GB2EdgeTrialSlope

set_option linter.style.header false

/-! # Recovering the rate and widths from the one-sided limit

On the positive half-line supergradients converge to the exponential
slope. To the left of the support they diverge. Three equally spaced
supergradients determine the limiting rate by a finite difference
inequality for the reciprocal shifted slope. The two widths then vanish
by separate bounds on the height and growth of this shifted slope.

## Deviations

This is a deterministic implication from pointwise log density limits.
It does not assert those limits for a maximizer or identify the contact.
-/

@[expose] public section

open Filter Real
open scoped Topology
namespace Asymptotics.GB2Edge
noncomputable section

/-- Supergradients for a sequence approaching the one-sided exponential.
The only exterior information needed is divergence at one fixed point. -/
theorem supergradient_edge {g s : ℕ → ℝ → ℝ}
    (hs : ∀ᶠ n in atTop, ∀ x y, g n y ≤ g n x + s n x * (y - x))
    (hp : ∀ x : ℝ, 0 < x → Tendsto (fun n ↦ g n x) atTop (𝓝 (-x)))
    (hm : Tendsto (fun n ↦ g n (-1)) atTop atBot) :
    Tendsto (fun n ↦ s n (-2)) atTop atTop ∧
    Tendsto (fun n ↦ s n 1) atTop (𝓝 (-1)) ∧
    Tendsto (fun n ↦ s n 4) atTop (𝓝 (-1)) := by
  have ht (x : ℝ) (hx : 1 ≤ x) : Tendsto (fun n ↦ s n x) atTop (𝓝 (-1)) := by
    have t := hp x (by linarith)
    have t₁ := ((hp (x + 1/2) (by linarith)).sub t).const_mul 2
    have t₂ := (t.sub (hp (x - 1/2) (by linarith))).const_mul 2
    rw [show 2 * (-(x + 1/2) - -x) = -1 by ring] at t₁
    rw [show 2 * (-x - -(x - 1/2)) = -1 by ring] at t₂
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' t₁ t₂ ?_ ?_
    · filter_upwards [hs] with n hn
      linarith only [hn x (x + 1/2)]
    · filter_upwards [hs] with n hn
      linarith only [hn x (x - 1/2)]
  refine ⟨tendsto_atTop.2 (fun a ↦ ?_), ht 1 le_rfl, ht 4 (by norm_num)⟩
  filter_upwards [hs, hm.eventually (eventually_le_atBot (-2 - 2*a)),
    (hp 1 one_pos).eventually (lt_mem_nhds (show (-2:ℝ) < -1 by norm_num))] with n hn hlo hhi
  linarith only [hn (-2) (-1), hn (-1) (-2), hn (-1) 1, hlo, hhi]

private theorem offset_bound {p q b : ℝ} (hp : 2 ≤ p) (hq : 0 ≤ q) (hq' : q ≤ 1)
    (hb : 0 ≤ b) (h : p * b ≤ q * (p + q + b)) : b ≤ 4 * q := by
  have hpb := mul_le_mul_of_nonneg_right (show 2 * q ≤ p by linarith) hb
  have hpq := mul_le_mul_of_nonneg_left (show q ≤ p by linarith) hq
  apply le_of_mul_le_mul_left _ (show 0 < p by linarith)
  linarith only [hpb,hpq,h]

private theorem recover_rate {ρ : ℕ → ℝ} {s : ℕ → ℝ → ℝ}
    (hl : Tendsto (fun n ↦ s n (-2)) atTop atTop)
    (hm : Tendsto (fun n ↦ s n 1) atTop (𝓝 (-1)))
    (hr : Tendsto (fun n ↦ s n 4) atTop (𝓝 (-1)))
    (hq : ∀ᶠ n in atTop, 0 ≤ s n 1 - s n 4)
    (hb : ∀ᶠ n in atTop, 0 ≤ s n 4 + ρ n)
    (h : ∀ᶠ n in atTop,
      let p := s n (-2) - s n 1
      let q := s n 1 - s n 4
      let b := s n 4 + ρ n
      p * b ≤ q * (p + q + b)) :
    Tendsto ρ atTop (𝓝 1) := by
  have tq := hm.sub hr
  rw [sub_self] at tq
  have tb : Tendsto (fun n ↦ s n 4 + ρ n) atTop (𝓝 0) := by
    have t := tq.const_mul 4
    rw [mul_zero] at t
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds t hb ?_
    filter_upwards [hq,hb,h,hl.eventually (eventually_ge_atTop 2),
      hm.eventually (gt_mem_nhds (show (-1:ℝ) < 0 by norm_num)),
      tq.eventually (gt_mem_nhds (show (0:ℝ) < 1 by norm_num))] with n hqn hbn hn hln hmn htn
    exact offset_bound (show 2 ≤ s n (-2) - s n 1 by linarith) hqn htn.le hbn hn
  simpa using tb.sub hr

private theorem recover_widths {ρ U K : ℕ → ℝ} {s : ℕ → ℝ → ℝ}
    (hr : ∀ᶠ n in atTop, 0 < ρ n)
    (hu : ∀ᶠ n in atTop, 0 ≤ U n)
    (hk : ∀ᶠ n in atTop, 0 ≤ K n)
    (hl : Tendsto (fun n ↦ s n (-2)) atTop atTop)
    (hm : Tendsto (fun n ↦ s n 1) atTop (𝓝 (-1)))
    (tρ : Tendsto ρ atTop (𝓝 1))
    (hK : ∀ᶠ n in atTop, K n * s n (-2) ≤ 1)
    (hU : ∀ᶠ n in atTop, 0 < U n → s n (-2) + ρ n ≤ exp (3 / U n) * (s n 1 + ρ n)) :
    Tendsto (fun n ↦ U n + K n) atTop (𝓝 0) := by
  have tK : Tendsto K atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      hl.inv_tendsto_atTop hk ?_
    filter_upwards [hK, hl.eventually (eventually_gt_atTop 0)] with n hn hp
    rw [← one_div]
    exact (le_div_iff₀ hp).2 hn
  have tU : Tendsto U atTop (𝓝 0) := by
    refine tendsto_order.2 ⟨fun a ha ↦ hu.mono (fun _ h ↦ ha.trans_le h), fun ε hε ↦ ?_⟩
    filter_upwards [hU, hr, hl.eventually (eventually_gt_atTop (exp (3 / ε))),
      (hm.add tρ).eventually (gt_mem_nhds (show (-1:ℝ) + 1 < 1 by norm_num))]
      with n hn hρ hln hmn
    by_contra! h
    have he := exp_le_exp.mpr (div_le_div_of_nonneg_left (by norm_num : (0:ℝ) ≤ 3) hε h)
    have hmul := mul_le_of_le_one_right (exp_pos (3 / U n)).le hmn.le
    linarith only [he, hmul, hn (hε.trans_le h), hln, hρ]
  simpa using tU.add tK

/-- A quadratic or a reflected log-gamma log density has a nonpositive
third forward difference, incompatible with the hard lower endpoint. -/
theorem no_reverse_edge {g : ℕ → ℝ → ℝ}
    (hp : ∀ x : ℝ, 0 < x → Tendsto (fun n ↦ g n x) atTop (𝓝 (-x)))
    (hm : Tendsto (fun n ↦ g n (-1)) atTop atBot)
    (hr : ∀ᶠ n in atTop, ∃ C B D A a : ℝ, 0 ≤ A ∧ 0 ≤ a ∧
      ∀ x : ℝ, g n x = C + B * x - D * x ^ 2 - A * exp (a * x)) : False := by
  have ht := (((hp 1 one_pos).const_mul 3).sub
    ((hp 3 (by norm_num)).const_mul 3)).add (hp 5 (by norm_num))
  have hevent := ht.eventually (lt_mem_nhds (show (-2:ℝ) < 3*(-1) - 3*(-3) + -5 by norm_num))
  obtain ⟨n,⟨C,B,D,A,a,hA,ha,e⟩,hl,hright⟩ :=
    (hr.and ((hm.eventually (eventually_lt_atBot (-2))).and hevent)).exists
  have he : g n (-1) - 3*g n 1 + 3*g n 3 - g n 5 =
      A * exp (-a) * (exp (2*a) - 1)^3 := by
    simp only [e, mul_neg, mul_one]
    have E (m k : ℝ) (h : m = -a + k) : exp m = exp (-a) * exp k := by rw [h, exp_add]
    rw [E a (2*a) (by ring), E (a*3) (2*a + 2*a) (by ring),
      E (a*5) (2*a + 2*a + 2*a) (by ring), exp_add, exp_add, exp_add]
    ring
  have hnonneg : 0 ≤ exp (2*a) - 1 := sub_nonneg.mpr (one_le_exp_iff.mpr (by positivity))
  have h : 0 ≤ A * exp (-a) * (exp (2*a) - 1)^3 := by positivity
  linarith only [hl,hright,he,h]

/-- Pointwise convergence to the one-sided exponential identifies the
bulk rate and forces the total physical width to vanish. The contact is
arbitrary, and the two axes can alternate with interior parameters. -/
theorem identify_trial {ρ U K c : ℕ → ℝ}
    (hr : ∀ᶠ n in atTop, 0 < ρ n) (hu : ∀ᶠ n in atTop, 0 ≤ U n)
    (hk : ∀ᶠ n in atTop, 0 ≤ K n) (hw : ∀ᶠ n in atTop, 0 < U n + K n)
    (hp : ∀ x : ℝ, 0 < x →
      Tendsto (fun n ↦ trialLog (ρ n) (U n) (K n) (x - c n)) atTop (𝓝 (-x)))
    (hm : Tendsto (fun n ↦ trialLog (ρ n) (U n) (K n) (-1 - c n)) atTop atBot) :
    Tendsto ρ atTop (𝓝 1) ∧ Tendsto (fun n ↦ U n + K n) atTop (𝓝 0) := by
  let s := fun n x ↦ trialSlope (ρ n) (U n) (K n) (x - c n)
  let g := fun n x ↦ trialLog (ρ n) (U n) (K n) (x - c n)
  have hs : ∀ᶠ n in atTop, ∀ x y, g n y ≤ g n x + s n x * (y - x) := by
    filter_upwards [hr,hu,hk,hw] with n r u k w
    exact trialLog_super r u k w (c n)
  obtain ⟨tl,tm,tr⟩ := supergradient_edge hs hp hm
  have tρ : Tendsto ρ atTop (𝓝 1) := by
    refine recover_rate tl tm tr ?_ ?_ ?_
    · filter_upwards [hs] with n hn
      linarith only [hn 1 4, hn 4 1]
    · filter_upwards [hr,hu,hk,hw] with n r u k w
      exact trialSlope_nonneg r u k w (4 - c n)
    · filter_upwards [hr,hu,hk,hw] with n r u k w
      exact trialSlope_quad r u k w (c n)
  refine ⟨tρ, recover_widths hr hu hk tl tm tρ ?_ ?_⟩
  · filter_upwards [hr,hu,hk,hw] with n r u k w
    exact trialSlope_le r u k w (-2 - c n)
  · filter_upwards [hr,hu,hk,hw] with n r u k w
    exact trialSlope_growth r u k w (c n)

end
end Asymptotics.GB2Edge
end
