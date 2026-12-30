module

public import UnivariateML.Family.GK

/-!
# g-and-k existence with both shapes held

Optimize on the quantile graph, using log precision t = −log σ. One can
bound t above by an affine function of the largest absolute latent coordinate
when the sample is nonconstant, the median is held off a datum, or the
scale is held. The Gaussian quadratic then gives compact
upper level sets. No convexity of the log density is required.

## Deviations

This establishes existence, without uniqueness, for fixed g and k ≥ 0.
It does not guarantee convergence of the numerical fit to a global maximum.
-/

@[expose] public section

namespace UnivariateML.GKFit

open Real GQuantile GK Set

noncomputable section

/-- A convenient rational lower bound for the derivative of the skew factor
times the normal coordinate. The supporting line is taken at log(800/99). -/
private theorem slope (g z : ℝ) : 1/500 ≤ (shape g).D z := by
  have hl : log (800/99) < 11/5 := by
    rw [log_lt_iff_lt_exp (by norm_num),
      show (11/5 : ℝ) = (32 : ℕ) * (11 / 160 : ℝ) by norm_num, exp_nat_mul]
    refine lt_of_lt_of_le ?_ (pow_le_pow_left₀
      (by norm_num : (0 : ℝ) ≤ 11/160 + 1) (add_one_le_exp (11/160)) 32)
    norm_num
  let u := g*z
  have h := add_one_le_exp (-u - log (800/99))
  rw [exp_sub, exp_log (by norm_num : (0 : ℝ) < 800/99)] at h
  have low : 0 < 99/100 * exp (-u) + 998/100 + 8*u := by linarith
  have hp := mul_pos low (exp_pos u)
  rw [add_mul, add_mul, mul_assoc _ (exp (-u)), ← exp_add, neg_add_cancel, exp_zero] at hp
  dsimp [shape]
  rw [le_div_iff₀ (by positivity)]
  unfold u at hp
  linarith [sq_nonneg (exp (g*z))]

private theorem score_upper (g t z : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    score (shape g) (exp (-t)) k z ≤ t - log (1 / 500) - z ^ 2 / 2 := by
  have hl : 1 ≤ exp (k * (shape g).L z) := one_le_exp_iff.mpr
    (mul_nonneg hk (log_nonneg (by linarith [sq_nonneg z])))
  have hj : exp (-t) * (1/500) ≤ jac (shape g) (exp (-t)) k z := by
    apply mul_le_mul (le_mul_of_one_le_right (exp_pos _).le hl)
    · exact (slope g z).trans
        (le_add_of_nonneg_right (mul_nonneg hk ((regular g).monoP z)))
    · norm_num
    · positivity
  have he := log_le_log (by positivity) hj
  rw [log_mul (exp_pos _).ne' (by norm_num), log_exp] at he
  unfold score
  linarith

private theorem growth (g t z : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    |forward (shape g) 0 (exp (-t)) k z| ≤ 2 * exp (-t + (2 * k + 1) * |z|) := by
  have he : |z| + 1 ≤ exp |z| := add_one_le_exp _
  have hu : 1 + z ^ 2 ≤ exp (2 * |z|) := by
    rw [two_mul, exp_add]
    nlinarith [sq_abs z, abs_nonneg z, sq_le_sq' (by linarith [abs_nonneg z] :
      -(exp |z|) ≤ |z| + 1) he]
  have hl : log (1 + z ^ 2) ≤ 2 * |z| := by
    simpa only [log_exp] using log_le_log (by positivity) hu
  have hb : |(shape g).B z| ≤ exp |z| * 2 := by
    dsimp [shape]
    rw [abs_mul, abs_of_pos (show 0 < (9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1))
      by positivity)]
    refine mul_le_mul (by linarith) ?_ (by positivity) (exp_pos _).le
    rw [div_le_iff₀ (by positivity)]
    linarith [exp_pos (g*z)]
  rw [forward, zero_add, abs_mul, abs_of_pos (by positivity : 0 < exp (-t) *
    exp (k * (shape g).L z))]
  calc
    _ ≤ exp (-t) * exp (k * (2 * |z|)) * (exp |z| * 2) := by
      exact mul_le_mul
        (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_left hl hk))
          (exp_pos _).le)
        hb (abs_nonneg _) (by positivity)
    _ = _ := by
      rw [← exp_add, ← mul_assoc, ← exp_add]
      rw [show -t + k * (2 * |z|) + |z| = -t + (2 * k + 1) * |z| by ring]
      ring

variable {n : ℕ}

private abbrev Point (n : ℕ) := ℝ × (Fin n → ℝ)

private def offset (g k : ℝ) (p : Point n) (i : Fin n) :=
  forward (shape g) 0 (exp (-p.1)) k (p.2 i)

private def median (x : Fin n → ℝ) (j : Fin n) (g k : ℝ) (p : Point n) :=
  x j - offset g k p j

private def graph (x : Fin n → ℝ) (j : Fin n) (g k : ℝ) : Set (Point n) :=
  {p | ∀ i, median x j g k p + offset g k p i = x i}

private def total (g k : ℝ) (p : Point n) :=
  ∑ i, score (shape g) (exp (-p.1)) k (p.2 i)

private theorem total_cont (g : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    Continuous (total (n := n) g k) := by
  apply continuous_finsetSum
  intro i _
  unfold score
  apply Continuous.sub (by fun_prop)
  apply Continuous.log
  · have hd := (regular g).contD
    have hl := (regular g).contL
    have hp := (regular g).contP
    have hb := (regular g).contB
    unfold jac
    fun_prop
  · exact fun p ↦ ((regular g).positive (exp_pos _) hk _).ne'

private theorem graph_closed (x : Fin n → ℝ) (j : Fin n) (g k : ℝ) :
    IsClosed (graph x j g k) := by
  have hc (i : Fin n) : Continuous (fun p : Point n ↦ offset g k p i) := by
    have hl := (regular g).contL
    have hb := (regular g).contB
    unfold offset forward
    fun_prop
  rw [graph, ofPred_forall]
  exact isClosed_iInter fun i ↦
    isClosed_eq ((continuous_const.sub (hc j)).add (hc i)) continuous_const


/-- The graph covers every real observation for any positive scale. -/
theorem inverse_exists (x μ g : ℝ) {σ k : ℝ} (hs : 0 < σ) (hk : 0 ≤ k) :
    ∃ z, forward (shape g) μ σ k z = x := by
  let R := 5 * |x - μ| / σ
  have hR : 0 ≤ R := by unfold R; positivity
  have cf : Continuous (forward (shape g) μ σ k) :=
    continuous_const.add ((continuous_const.mul
      (continuous_const.mul (regular g).contL).rexp).mul (regular g).contB)
  let w (z : ℝ) := σ * exp (k * (shape g).L z) *
    ((9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1)))
  have hw (z : ℝ) : σ * (1 / 5) ≤ w z := by
    have he : 1 ≤ exp (k * (shape g).L z) := one_le_exp_iff.mpr
      (mul_nonneg hk (log_nonneg (by linarith [sq_nonneg z])))
    refine mul_le_mul (le_mul_of_one_le_right hs.le he) ?_ (by norm_num) (by positivity)
    rw [le_div_iff₀ (by positivity)]
    linarith [exp_pos (g*z)]
  have hf (z : ℝ) : forward (shape g) μ σ k z = μ + z * w z := by
    dsimp [w, forward, shape]
    ring
  have hE : R * (σ * (1 / 5)) = |x - μ| := by unfold R; field_simp
  have hb : x ∈ Icc (forward (shape g) μ σ k (-R)) (forward (shape g) μ σ k R) := by
    rw [hf, hf]
    constructor
    · linarith [mul_le_mul_of_nonneg_left (hw (-R)) hR, neg_le_abs (x - μ)]
    · linarith [mul_le_mul_of_nonneg_left (hw R) hR, le_abs_self (x - μ)]
  obtain ⟨z, _, hz⟩ := intermediate_value_Icc (neg_le_self hR) cf.continuousOn hb
  exact ⟨z, hz⟩

private theorem feasible (x : Fin n → ℝ) (μ g : ℝ) {σ k : ℝ} (hs : 0 < σ) (hk : 0 ≤ k)
    {H : Holds} (hh : H μ σ g k) : (values shape x H).Nonempty := by
  choose z hz using fun i ↦ inverse_exists (x i) μ g hs hk
  exact ⟨_, μ, σ, g, k, z, hh, hs, hk, hz, fun i ↦ (regular g).positive hs hk _, rfl⟩

private theorem t_upper {x : Fin n → ℝ} {i j : Fin n} (hne : x i ≠ x j)
    {g k : ℝ} (hk : 0 ≤ k) {p : Point n} (hp : p ∈ graph x j g k)
    (q : ℝ) (hq : ∀ l, |p.2 l| ≤ q) :
    p.1 ≤ -log (|x i - x j| / 4) + (2 * k + 1) * q := by
  have hb (l : Fin n) : |offset g k p l| ≤ 2 * exp (-p.1 + (2 * k + 1) * q) := by
    apply (growth g p.1 (p.2 l) hk).trans
    gcongr
    exact hq l
  have he : x i - x j = offset g k p i - offset g k p j := by linarith [hp i, hp j]
  have h : |x i - x j| / 4 ≤ exp (-p.1 + (2 * k + 1) * q) := by
    rw [he]
    linarith [abs_sub (offset g k p i) (offset g k p j), hb i, hb j]
  have hd : 0 < |x i - x j| := abs_pos.mpr (sub_ne_zero.mpr hne)
  have hl := log_le_log (by positivity) h
  rw [log_exp] at hl
  linarith

private theorem total_upper (g : ℝ) {k : ℝ} (hk : 0 ≤ k)
    (p : Point n) (m : Fin n) :
    total g k p ≤ n * (p.1 - log (1 / 500)) - |p.2 m| ^ 2 / 2 := by
  have h : total g k p ≤ ∑ i : Fin n,
      ((p.1 - log (1 / 500)) - (p.2 i) ^ 2 / 2) :=
    Finset.sum_le_sum fun i _ ↦ score_upper g p.1 (p.2 i) hk
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at h
  rw [sq_abs]
  have hb : (p.2 m) ^ 2 / 2 ≤ ∑ i, (p.2 i) ^ 2 / 2 :=
    Finset.single_le_sum (f := fun i ↦ (p.2 i) ^ 2 / 2)
      (fun i _ ↦ by positivity) (Finset.mem_univ m)
  linarith

private theorem compact_level (j : Fin n) {T : Set (Point n)} (hT : IsClosed T)
    (g : ℝ) {k : ℝ} (hk : 0 ≤ k) (D : ℝ)
    (hbnd : ∀ p ∈ T, ∀ q, (∀ l, |p.2 l| ≤ q) → p.1 ≤ D + (2 * k + 1) * q)
    (b : ℝ) : IsCompact (T ∩ {p | b ≤ total g k p}) := by
  let A := 2 * k + 1
  let R := n * (D - log (1 / 500)) - b + (n * A)^2 + 1
  let lo : Point n := (b/n + log (1 / 500), fun _ ↦ -R)
  let hi : Point n := (D + A*R, fun _ ↦ R)
  apply (isCompact_Icc (a := lo) (b := hi)).of_isClosed_subset
    (hT.inter (isClosed_le continuous_const (total_cont g hk)))
  rintro p ⟨hp, hb⟩
  change b ≤ total g k p at hb
  obtain ⟨m, _, hm⟩ := Finset.exists_max_image Finset.univ (fun l ↦ |p.2 l|)
    ⟨j, Finset.mem_univ _⟩
  let q := |p.2 m|
  have hn : 0 < (n : ℝ) := by exact_mod_cast (Nat.zero_le j.val).trans_lt j.isLt
  have hq (l : Fin n) : |p.2 l| ≤ q := hm l (Finset.mem_univ _)
  have ht : p.1 ≤ D + A*q := hbnd p hp q hq
  have hb' : b ≤ n * (p.1 - log (1 / 500)) - q ^ 2 / 2 :=
    hb.trans (total_upper g hk p m)
  have hr : q ≤ R := by
    unfold R
    linarith [mul_le_mul_of_nonneg_left ht hn.le, sq_nonneg (q/2 - n*A),
      sq_nonneg (q/2 - 1)]
  have hz (l : Fin n) : -R ≤ p.2 l ∧ p.2 l ≤ R := abs_le.mp ((hq l).trans hr)
  refine ⟨⟨?_, fun l ↦ (hz l).1⟩, ⟨?_, fun l ↦ (hz l).2⟩⟩
  · change b / n + log (1 / 500) ≤ p.1
    rw [← le_sub_iff_add_le, div_le_iff₀ hn]
    linarith [sq_nonneg q]
  · exact ht.trans (add_le_add_right (mul_le_mul_of_nonneg_left hr
      (by unfold A; positivity)) _)


private theorem section_mle (x : Fin n → ℝ) (j : Fin n) (g : ℝ) {k : ℝ} (hk : 0 ≤ k)
    (P : ℝ → ℝ → Prop) (hp : ∃ μ σ, 0 < σ ∧ P μ σ)
    (hc : IsClosed {p : Point n | P (median x j g k p) (exp (-p.1))})
    (D : ℝ)
    (hbnd : ∀ p ∈ graph x j g k, P (median x j g k p) (exp (-p.1)) →
      ∀ q, (∀ l, |p.2 l| ≤ q) → p.1 ≤ D + (2 * k + 1) * q) :
    ∃ v, IsGreatest (values shape x fun μ σ a b ↦ a = g ∧ b = k ∧ P μ σ) v := by
  let T := graph x j g k ∩ {p : Point n | P (median x j g k p) (exp (-p.1))}
  have hc' : IsClosed T := (graph_closed x j g k).inter hc
  have he : values shape x (fun μ σ a b ↦ a = g ∧ b = k ∧ P μ σ) = total g k '' T := by
    ext v
    constructor
    · rintro ⟨μ, σ, a, b, z, ⟨ha, hb, hh⟩, hs, _, hx, _, rfl⟩
      subst a
      subst b
      have hm : median x j g k (-log σ, z) = μ := by
        simp only [median, offset, forward, zero_add, neg_neg, exp_log hs]
        unfold forward at hx
        linarith [hx j]
      refine ⟨(-log σ, z), ⟨?_, ?_⟩, ?_⟩
      · intro i
        rw [hm]
        simpa only [offset, forward, zero_add, neg_neg, exp_log hs] using hx i
      · change P (median x j g k (-log σ, z)) (exp (- -log σ))
        rwa [hm, neg_neg, exp_log hs]
      · simp [total, exp_log hs]
    · rintro ⟨p, ⟨hg, hh⟩, rfl⟩
      refine ⟨median x j g k p, exp (-p.1), g, k, p.2, ⟨rfl, rfl, hh⟩, exp_pos _,
        hk, ?_, fun i ↦ (regular g).positive (exp_pos _) hk _, rfl⟩
      intro i
      simpa only [offset, forward, zero_add] using hg i
  obtain ⟨μ, σ, hs, hm⟩ := hp
  have hn := feasible x μ g hs hk (H := fun m s a b ↦ a = g ∧ b = k ∧ P m s)
    ⟨rfl, rfl, hm⟩
  rw [he] at hn ⊢
  obtain ⟨_, p, hp, rfl⟩ := hn
  have hco := compact_level j hc' g hk D (fun p h ↦ hbnd p h.1 h.2) (total g k p)
  obtain ⟨q, hq, hmax⟩ := hco.exists_isMaxOn
    ⟨p, hp, le_refl (total g k p)⟩ (total_cont g hk).continuousOn
  refine ⟨total g k q, ⟨q, hq.1, rfl⟩, ?_⟩
  rintro _ ⟨r, hr, rfl⟩
  rcases le_total (total g k p) (total g k r) with h|h
  · exact hmax ⟨hr, h⟩
  · exact h.trans hq.2

/-- With skew and tail held, a nonconstant sample has a global MLE. -/
theorem exists_held_shapes {x : Fin n → ℝ} (hx : ∃ i j, x i ≠ x j)
    (g : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    ∃ v, IsGreatest (values shape x fun _ _ a b ↦ a = g ∧ b = k) v := by
  obtain ⟨i, j, hne⟩ := hx
  have he := section_mle x j g hk (fun _ _ ↦ True) ⟨0, 1, zero_lt_one, trivial⟩
    (by simp) (-log (|x i - x j| / 4)) (fun _ hp _ ↦ t_upper hne hk hp)
  simpa only [and_true] using he

/-- Exact criterion for the held-shape problem. -/
theorem held_shapes_iff (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    (∃ v, IsGreatest (values shape x fun _ _ a b ↦ a = g ∧ b = k) v) ↔
      ∃ i j, x i ≠ x j := by
  refine ⟨?_, fun hx ↦ exists_held_shapes hx g hk⟩
  rintro ⟨v, hv⟩
  by_contra h
  let j : Fin n := ⟨0, hn⟩
  have hx (i : Fin n) : x i = x j := by
    by_contra hne
    exact h ⟨i, j, hne⟩
  exact constant (regular g) x j hx hk
    (H := fun _ _ a b ↦ a = g ∧ b = k) (fun _ ↦ ⟨rfl, rfl⟩) ⟨v, hv.2⟩

/-- With scale and shapes fixed, the location attains a maximum even on
constant data. -/
theorem median_only (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) {σ k : ℝ}
    (hs : 0 < σ) (hk : 0 ≤ k) :
    ∃ v, IsGreatest (values shape x fun _ s a b ↦ a = g ∧ b = k ∧ s = σ) v := by
  let j : Fin n := ⟨0, hn⟩
  refine section_mle x j g hk (fun _ s ↦ s = σ) ⟨0, σ, hs, rfl⟩
    (isClosed_eq (by fun_prop) continuous_const) (-log σ) ?_
  intro p _ h q hq
  have ht : p.1 = -log σ := by rw [← h, log_exp, neg_neg]
  have hq0 := (abs_nonneg _).trans (hq j)
  exact ht.trans_le (le_add_of_nonneg_right (by positivity))

/-- Holding the median and both shapes, there is a maximizing scale exactly
when some observation differs from the held median. -/
theorem scale_only_iff (hn : 0 < n) (x : Fin n → ℝ) (μ g : ℝ) {k : ℝ}
    (hk : 0 ≤ k) :
    (∃ v, IsGreatest (values shape x fun m _ a b ↦ a = g ∧ b = k ∧ m = μ) v) ↔
      ∃ i, x i ≠ μ := by
  constructor
  · rintro ⟨v, hv⟩
    by_contra! h
    let j : Fin n := ⟨0, hn⟩
    exact constant (regular g) x j (fun i ↦ (h i).trans (h j).symm) hk
      (H := fun m _ a b ↦ a = g ∧ b = k ∧ m = μ)
      (fun _ ↦ ⟨rfl, rfl, h j⟩) ⟨v, hv.2⟩
  · rintro ⟨j, hj⟩
    have hc : Continuous (median x j g k) := by
      have hl := (regular g).contL
      have hb := (regular g).contB
      unfold median offset forward
      fun_prop
    refine section_mle x j g hk (fun m _ ↦ m = μ) ⟨μ, 1, zero_lt_one, rfl⟩
      (isClosed_eq hc continuous_const) (-log (|x j - μ| / 2)) ?_
    intro p hp hm q hq
    have he : x j - μ = offset g k p j := by linarith [hp j]
    have h : |x j - μ| / 2 ≤ exp (-p.1 + (2 * k + 1) * q) := by
      rw [he, div_le_iff₀ (by norm_num), mul_comm _ (2 : ℝ)]
      apply (growth g p.1 (p.2 j) hk).trans
      gcongr
      exact hq j
    have hd : 0 < |x j - μ| := abs_pos.mpr (sub_ne_zero.mpr hj)
    have hl := log_le_log (by positivity) h
    rw [log_exp] at hl
    linarith

end
end UnivariateML.GKFit
end
