module

public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact Poisson–inverse Gaussian shape comparisons

For a shape cut c and fixed rational mean μ let t = c/μ, d = t² + 2c.
Compute the score with the Bessel polynomial weights at 1/√d. Clearing
positive denominators leaves a + b√d, whose sign is decidable by squaring.

## Deviations

The checker uses direct finite sums of the half-integer Bessel weights.
It does not verify the optimized native recurrence. The shape rounding
theorem assumes the single crossing of the reduced real score at the
target. The joint theorem derives this crossing assuming a strictly
decreasing compact score and its zero at the fitted shape. PigJoint proves
both from acceptance and proves strict joint optimality.
-/

@[expose] public section

namespace UnivariateML.PigCut

open Generic.Binary64
open Weibull.Check (lowerCut upperCut)
open Finset

variable {n : ℕ}

/-- Represents a + b√d without assuming d is nonsquare. -/
structure Quad where
  a : ℚ
  b : ℚ

namespace Quad

def add (x y : Quad) : Quad := ⟨x.a + y.a, x.b + y.b⟩
def sub (x y : Quad) : Quad := ⟨x.a - y.a, x.b - y.b⟩
def mul (d : ℚ) (x y : Quad) : Quad :=
  ⟨x.a*y.a + x.b*y.b*d, x.a*y.b + x.b*y.a⟩
def const (a : ℚ) : Quad := ⟨a, 0⟩

noncomputable def eval (d : ℚ) (x : Quad) : ℝ := x.a + x.b * Real.sqrt d

@[simp] theorem eval_const (d a : ℚ) : eval d (const a) = a := by simp [eval, const]

@[simp] theorem eval_add (d : ℚ) (x y : Quad) :
    eval d (add x y) = eval d x + eval d y := by
  simp [eval, add]; ring

@[simp] theorem eval_sub (d : ℚ) (x y : Quad) :
    eval d (sub x y) = eval d x - eval d y := by
  simp [eval, sub]; ring

variable {d : ℚ}

theorem eval_mul (hd : 0 < d) (x y : Quad) :
    eval d (mul d x y) = eval d x * eval d y := by
  simp only [eval, mul, Rat.cast_add, Rat.cast_mul]
  have e := Real.sq_sqrt (Rat.cast_nonneg.mpr hd.le : (0 : ℝ) ≤ d)
  linear_combination - (x.b : ℝ) * (y.b : ℝ) * e

def Nonneg (d : ℚ) (x : Quad) : Prop :=
  if 0 ≤ x.b then 0 ≤ x.a ∨ x.a^2 ≤ x.b^2*d
  else 0 ≤ x.a ∧ x.b^2*d ≤ x.a^2

instance (d : ℚ) (x : Quad) : Decidable (Nonneg d x) := by
  unfold Nonneg; infer_instance

theorem nonneg_iff (hd : 0 < d) (x : Quad) : Nonneg d x ↔ 0 ≤ eval d x := by
  have p : (0 : ℝ) < d := Rat.cast_pos.mpr hd
  have sq : ((x.b : ℝ) * Real.sqrt d)^2 = (x.b : ℝ)^2 * d := by
    rw [mul_pow, Real.sq_sqrt p.le]
  have aux (a y : ℝ) (hy : 0 ≤ y) : 0 ≤ a ∨ a^2 ≤ y^2 ↔ 0 ≤ a+y := by
    constructor
    · rintro (h|h)
      · linarith
      · by_contra! hh
        nlinarith [mul_neg_of_neg_of_pos hh (show 0 < y-a by linarith)]
    · intro h
      by_cases ha : 0 ≤ a
      · exact Or.inl ha
      · exact Or.inr (by nlinarith [mul_nonneg h (show 0 ≤ y-a by linarith)])
  unfold Nonneg eval
  split
  case isTrue hb =>
    rw [← aux _ _ (mul_nonneg (Rat.cast_nonneg.mpr hb) (Real.sqrt_nonneg _)), sq]
    norm_cast
  case isFalse hb =>
    have neg := mul_neg_of_neg_of_pos
      (by exact_mod_cast lt_of_not_ge hb : (x.b : ℝ) < 0) (Real.sqrt_pos.mpr p)
    rw [← Rat.cast_nonneg (K := ℝ), ← Rat.cast_le (K := ℝ)]
    push_cast
    rw [← sq]
    constructor
    · rintro ⟨ha, le⟩
      by_contra! h
      nlinarith [mul_neg_of_neg_of_pos h (show 0 < (x.a : ℝ) - x.b*Real.sqrt d by linarith)]
    · intro h
      have hn := mul_nonneg h (show 0 ≤ (x.a : ℝ) - x.b*Real.sqrt d by linarith)
      exact ⟨by linarith, by nlinarith⟩

end Quad

/-- Coefficient of y^j in the polynomial with m = max(k-1,0). -/
def coeff (k j : ℕ) : ℚ :=
  let m := k - 1
  (Nat.factorial (m+j) : ℚ) /
    (Nat.factorial (m-j) * Nat.factorial j * (2 : ℚ)^j)

def power (d : ℚ) : ℕ → Quad
  | 0 => Quad.const 1
  | j+1 => Quad.mul d ⟨0, d⁻¹⟩ (power d j)

variable {d : ℚ}

theorem power_correct (hd : 0 < d) (j : ℕ) :
    Quad.eval d (power d j) = (Real.sqrt d)⁻¹ ^ j := by
  induction j with
  | zero => simp [power]
  | succ j ih =>
    rw [power, Quad.eval_mul hd, ih, pow_succ']
    congr 1
    have p : (0 : ℝ) < d := Rat.cast_pos.mpr hd
    simp only [Quad.eval, Rat.cast_zero, Rat.cast_inv, zero_add]
    field_simp
    nlinarith [Real.sq_sqrt p.le]

def poly (d : ℚ) (k : ℕ) (weight : ℕ → ℚ) : Quad :=
  let term := fun j ↦ Quad.mul d (Quad.const (weight j * coeff k j)) (power d j)
  ⟨∑ j ∈ range (max k 1), (term j).a, ∑ j ∈ range (max k 1), (term j).b⟩

noncomputable def polynomial (z : ℝ) (k : ℕ) (weight : ℕ → ℚ) :=
  ∑ j ∈ range (max k 1), (weight j : ℝ) * coeff k j * z⁻¹ ^ j

theorem poly_correct (hd : 0 < d) (k : ℕ) (w : ℕ → ℚ) :
    Quad.eval d (poly d k w) = polynomial (Real.sqrt d) k w := by
  unfold poly polynomial
  dsimp only
  rw [Quad.eval]
  simp only [Rat.cast_sum, sum_mul, ← sum_add_distrib]
  apply sum_congr rfl
  intro i _
  rw [← Quad.eval, Quad.eval_mul hd, power_correct hd, Quad.eval_const, Rat.cast_mul]

theorem polynomial_pos {z : ℝ} (hz : 0 < z) (k : ℕ) :
    0 < polynomial z k (fun _ ↦ 1) := by
  unfold polynomial
  apply sum_pos
  · intro j _
    have c : 0 < coeff k j := by
      unfold coeff
      dsimp only
      exact div_pos (by positivity) (by positivity)
    exact mul_pos (mul_pos (by norm_num) (Rat.cast_pos.mpr c)) (by positivity)
  · exact ⟨0, mem_range.mpr (by omega)⟩

noncomputable def degree (z : ℝ) (k : ℕ) :=
  polynomial z k (fun i ↦ i) / polynomial z k (fun _ ↦ 1)

/-- Numerator and positive denominator of the sum of degree means. -/
def total (d : ℚ) : (n : ℕ) → (Fin n → ℕ) → Quad × Quad
  | 0, _ => (Quad.const 0, Quad.const 1)
  | n+1, x =>
    let (a, b) := total d n (fun i ↦ x i.succ)
    let p := poly d (x 0) fun i ↦ i
    let q := poly d (x 0) fun _ ↦ 1
    (Quad.add (Quad.mul d p b) (Quad.mul d a q), Quad.mul d q b)

theorem total_correct (hd : 0 < d) (x : Fin n → ℕ) :
    0 < Quad.eval d (total d n x).2 ∧
    Quad.eval d (total d n x).1 =
      (∑ i, degree (Real.sqrt d) (x i)) * Quad.eval d (total d n x).2 := by
  induction n with
  | zero => simp [total]
  | succ n ih =>
    obtain ⟨pos, eq⟩ := ih (fun i ↦ x i.succ)
    have hq := polynomial_pos (Real.sqrt_pos.mpr (Rat.cast_pos.mpr hd)) (x 0)
    rw [Fin.sum_univ_succ]
    simp only [total, Quad.eval_mul hd, Quad.eval_add, poly_correct hd, eq]
    refine ⟨mul_pos hq pos, ?_⟩
    rw [add_mul, degree, ← mul_assoc, div_mul_cancel₀ _ hq.ne']
    ring

def rad (μ c : ℚ) := (c / μ)^2 + 2*c

def cleared (x : Fin n → ℕ) (μ c : ℚ) : Quad :=
  let d := rad μ c
  let (a, b) := total d n x
  Quad.sub (Quad.mul d ⟨n*(μ+c/μ), -(n : ℚ)⟩ b) a

/-- Real reduced score at a trial shape. Positive means increase shape. -/
noncomputable def score (x : Fin n → ℕ) (μ c : ℝ) :=
  let z := Real.sqrt ((c/μ)^2 + 2*c)
  n*(μ+c/μ-z) - ∑ i, degree z (x i)

theorem cleared_correct (x : Fin n → ℕ) (μ : ℚ) {c : ℚ} (hc : 0 < c) :
    ∃ t : ℝ, 0 < t ∧ Quad.eval (rad μ c) (cleared x μ c) = score x μ c * t := by
  have hd : 0 < rad μ c := by unfold rad; positivity
  obtain ⟨pos, eq⟩ := total_correct hd x
  refine ⟨_, pos, ?_⟩
  simp only [cleared, Quad.eval_sub, Quad.eval_mul hd, eq]
  rw [Quad.eval]
  simp only [score, rad, Rat.cast_add, Rat.cast_mul, Rat.cast_neg, Rat.cast_natCast,
    Rat.cast_div, Rat.cast_pow, Rat.cast_ofNat]
  ring

/-- Test the indicated side of a cut, with equality only when owned. -/
def Side (x : Fin n → ℕ) (μ c : ℚ) (lower : Bool) (owns : Prop) :=
  let d := rad μ c
  let z := cleared x μ c
  let y := Quad.sub (Quad.const 0) z
  0 < c ∧
  if lower then Quad.Nonneg d z ∧ (owns ∨ ¬Quad.Nonneg d y)
  else Quad.Nonneg d y ∧ (owns ∨ ¬Quad.Nonneg d z)

instance (x : Fin n → ℕ) (μ c : ℚ) (lower : Bool) (owns : Prop) [Decidable owns] :
    Decidable (Side x μ c lower owns) := by
  unfold Side
  infer_instance

theorem side_iff (x : Fin n → ℕ) (μ : ℚ) {c : ℚ} (lower : Bool)
    (owns : Prop) (hc : 0 < c) :
    Side x μ c lower owns ↔
      if lower then 0 < score x μ c ∨ score x μ c = 0 ∧ owns
      else score x μ c < 0 ∨ score x μ c = 0 ∧ owns := by
  have hd : 0 < rad μ c := by unfold rad; positivity
  obtain ⟨t, ht, eq⟩ := cleared_correct x μ hc
  have neg (z : ℝ) : z * t ≤ 0 ↔ z ≤ 0 := by
    constructor
    · intro h; by_contra! hp; exact (mul_pos hp ht).not_ge h
    · intro h; exact mul_nonpos_of_nonpos_of_nonneg h ht.le
  simp only [Side, hc, true_and, Quad.nonneg_iff hd, Quad.eval_sub, Quad.eval_const,
    Rat.cast_zero, zero_sub, neg_nonneg, eq, mul_nonneg_iff_of_pos_right ht,
    neg]
  split <;> grind

/-- Shape cell checker including exact ties. The cut endpoints must be positive. -/
def Accept (x : Fin n → ℕ) (μ : ℚ) (word : ℕ) :=
  finite word ∧
  Side x μ (lowerCut word) true (mag word % 2 = 0) ∧
  Side x μ (upperCut word) false (ownsRight word)

instance (x : Fin n → ℕ) (μ : ℚ) (word : ℕ) : Decidable (Accept x μ word) := by
  unfold Accept finite ownsRight
  infer_instance

/-- The real single-crossing property used by the cut verifier. -/
def Crossing (x : Fin n → ℕ) (μ s : ℝ) :=
  ∀ c : ℝ, 0 < c →
    (0 < score x μ c ↔ c < s) ∧ (score x μ c = 0 ↔ c = s) ∧ (score x μ c < 0 ↔ s < c)

theorem shape_rounds {x : Fin n → ℕ} {μ : ℚ} {word : ℕ} {s : ℝ}
    (crossing : Crossing x μ s) (h : Accept x μ word) : rounds s word := by
  obtain ⟨fw, l, u⟩ := h
  have lp := l.1
  have up := u.1
  obtain ⟨lt, eq, _⟩ := crossing _ (Rat.cast_pos.mpr lp)
  obtain ⟨_, eq', gt⟩ := crossing _ (Rat.cast_pos.mpr up)
  rw [side_iff _ _ _ _ lp, ite_eq_left rfl, lt, eq] at l
  rw [side_iff _ _ _ _ up, ite_eq_right (by decide), gt, eq',
    (eq_comm : (upperCut word : ℝ) = s ↔ _)] at u
  apply signed_cell fw
  unfold lowerCut at l
  unfold upperCut at u
  push_cast at l u
  exact ⟨l, u⟩

/-- Compact argument of the profile at a positive shape cut. -/
noncomputable def compact (μ c : ℝ) :=
  μ / (μ + c/μ + Real.sqrt ((c/μ)^2 + 2*c))

/-- The derivative of the compact profile in the dossier at the sample mean. -/
noncomputable def profile (x : Fin n → ℕ) (μ w : ℝ) :=
  let z := μ*(1-w^2)/(2*w)
  (1+w^2)/(w*(1-w^2)) * ((∑ i, degree z (x i)) - n*μ*w)

theorem compact_mem {μ c : ℝ} (hm : 0 < μ) (hc : 0 < c) :
    compact μ c ∈ Set.Ioo (0 : ℝ) 1 := by
  unfold compact
  exact ⟨by positivity, (div_lt_one (by positivity)).mpr
    (by linarith [div_pos hc hm, Real.sqrt_nonneg ((c/μ)^2 + 2*c)])⟩

theorem compact_anti {μ : ℝ} (hm : 0 < μ) :
    StrictAntiOn (compact μ) (Set.Ioi 0) := by
  intro a ha b hb h
  change 0 < a at ha
  change 0 < b at hb
  have h' := div_lt_div_of_pos_right h hm
  have sq := pow_lt_pow_left₀ h' (div_pos ha hm).le (by decide : 2 ≠ 0)
  have hz := Real.sqrt_le_sqrt (show (a/μ)^2 + 2*a ≤ (b/μ)^2 + 2*b by linarith)
  unfold compact
  exact div_lt_div_of_pos_left hm (by positivity) (by linarith)

theorem profile_eq {μ c : ℝ} (x : Fin n → ℕ) (hm : 0 < μ) (hc : 0 < c) :
    ∃ k : ℝ, 0 < k ∧ profile x μ (compact μ c) = -(score x μ c * k) := by
  let z := Real.sqrt ((c/μ)^2 + 2*c)
  have pos : 0 < z := by unfold z; positivity
  let w := compact μ c
  obtain ⟨hw, hw'⟩ : 0 < w ∧ w < 1 := compact_mem hm hc
  have eq : μ*w = μ + c/μ - z := by
    change μ * (μ / (μ + c/μ + z)) = _
    rw [← mul_div_assoc, div_eq_iff (by positivity)]
    have sq : z^2 = (c/μ)^2 + 2*c := Real.sq_sqrt (by positivity)
    have h : c/μ * μ = c := div_mul_cancel₀ _ hm.ne'
    linear_combination sq - 2*h
  have inv : μ = (μ+c/μ+z)*w := by
    change μ = (μ+c/μ+z)*(μ/(μ+c/μ+z))
    rw [mul_div_cancel₀ _ (by positivity : μ+c/μ+z ≠ 0)]
  have arg : μ*(1-w^2)/(2*w) = z := by
    rw [div_eq_iff (by positivity)]
    linear_combination inv - w * eq
  have den : 0 < 1-w^2 := by nlinarith
  refine ⟨(1+w^2)/(w*(1-w^2)), by positivity, ?_⟩
  change profile x μ w = _
  unfold profile
  dsimp only
  rw [arg, mul_assoc (n : ℝ), eq]
  unfold score
  dsimp only [z]
  ring

/-- Transport a decreasing compact score and its zero to public shape comparisons. -/
theorem crossing_of_profile {x : Fin n → ℕ} {μ s : ℝ} (hm : 0 < μ) (hs : 0 < s)
    (anti : StrictAntiOn (profile x μ) (Set.Ioo 0 1))
    (zero : profile x μ (compact μ s) = 0) : Crossing x μ s := by
  intro c hc
  obtain ⟨k, hk, eq⟩ := profile_eq x hm hc
  have mono {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (lt : a < b) :
      profile x μ (compact μ a) < profile x μ (compact μ b) :=
    anti (compact_mem hm hb) (compact_mem hm ha) (compact_anti hm ha hb lt)
  rcases lt_trichotomy c s with h | h | h
  · have lt : profile x μ (compact μ c) < profile x μ (compact μ s) := mono hc hs h
    have p : 0 < score x μ c := pos_of_mul_pos_left (by linarith : 0 < score x μ c * k) hk.le
    grind
  · subst c
    have e : score x μ s = 0 :=
      (mul_eq_zero.mp (by linarith : score x μ s * k = 0)).resolve_right hk.ne'
    grind
  · have lt : profile x μ (compact μ s) < profile x μ (compact μ c) := mono hs hc h
    have p : score x μ c < 0 := by
      by_contra! hn
      linarith [mul_nonneg hn hk.le]
    grind

def mean (x : Fin n → ℕ) : ℚ := (∑ i, (x i : ℚ)) / n

def Joint (x : Fin n → ℕ) (a b : ℕ) :=
  let μ := mean x
  0 < μ ∧
  (∑ i, (x i : ℚ))^2 < n * ∑ i, ((x i : ℚ) * (x i - 1 : ℚ)) ∧
  finite a ∧ Logistic.Check.Fits (Logistic.Check.pointBox μ) a ∧ Accept x μ b

instance (x : Fin n → ℕ) (a b : ℕ) : Decidable (Joint x a b) := by
  unfold Joint finite
  infer_instance

theorem joint_rounds {x : Fin n → ℕ} {s : ℝ} {a b : ℕ} (hs : 0 < s)
    (anti : StrictAntiOn (profile x (mean x)) (Set.Ioo 0 1))
    (zero : profile x (mean x) (compact (mean x) s) = 0) (h : Joint x a b) :
    rounds (mean x) a ∧ rounds s b := by
  obtain ⟨hm, _, fa, ma, shape⟩ := h
  exact ⟨Logistic.Check.fits_correct fa ma ⟨le_rfl, le_rfl⟩,
    shape_rounds (crossing_of_profile (Rat.cast_pos.mpr hm) hs anti zero) shape⟩

end UnivariateML.PigCut
