module

public import UnivariateML.Family.J5Gompertz
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Gompertz brackets from rational exponential bounds

## Deviations
The checker uses direct exponentials. It does not verify the alternative
scaled fixed-point recurrence used by the Python producer.
-/

@[expose] public section

namespace UnivariateML.Gompertz.Check

open Set Real Generic.RationalExp Logistic.Bounds Logistic.Check

variable {n : ℕ}

noncomputable def denom (x : Fin n → ℝ) (b : ℝ) := ∑ i, (exp (b * x i) - 1)
noncomputable def numer (x : Fin n → ℝ) (b : ℝ) :=
  (b * sampleSum x + n) * denom x b - n * b * ∑ i, exp (b * x i) * x i

theorem denom_eq (x : Fin n → ℝ) (b : ℝ) : denom x b = b * integrated x b := by
  by_cases hb : b = 0
  · simp [denom, hb]
  rw [integrated_eq x hb, Finset.mul_sum]
  exact Finset.sum_congr rfl fun i _ ↦ (mul_div_cancel₀ _ hb).symm

theorem numer_eq (x : Fin n → ℝ) (b : ℝ) (hi : 0 < integrated x b) :
    numer x b = b * denom x b * profileScore x b := by
  have hd : HasDerivAt (denom x) (∑ i, exp (b * x i) * x i) b := by
    unfold denom
    apply HasDerivAt.fun_sum
    intro i _
    simpa using (((hasDerivAt_id' b).mul_const (x i)).exp.sub_const 1)
  have hd' : HasDerivAt (denom x) (1 * integrated x b + b * moment x 1 b) b := by
    rw [show denom x = fun u ↦ u * integrated x u from funext (denom_eq x)]
    exact (hasDerivAt_id' b).mul (moment_deriv x 0 b)
  unfold numer profileScore
  rw [hd.unique hd', denom_eq]
  field_simp
  ring

theorem bracket (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hs : 0 < sampleSum x) {l u : ℝ} (hl : 0 < l) (hu : 0 < u)
    (hlo : 0 ≤ numer x l) (hhi : numer x u ≤ 0)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (joint x) domain p) :
    p.1 ∈ Icc l u ∧ p.2 ∈ Icc (hazard x u) (hazard x l) := by
  have hm : p ∈ {q ∈ domain | IsMaxOn (joint x) domain q} := hp
  rw [joint_argmax hn x hx hs] at hm
  obtain ⟨b, ⟨hb, hmax⟩, rfl⟩ := hm
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hb)).hasDerivAt_eq_zero (profile_deriv x hx hs b)
  have hanti := profileScore_strictAnti hn x hx hs
  have hi := integrated_pos x hx hs
  rw [numer_eq x l (hi l), denom_eq,
    mul_nonneg_iff_of_pos_left (mul_pos hl (mul_pos hl (hi l)))] at hlo
  rw [numer_eq x u (hi u), denom_eq] at hhi
  have hhi : profileScore x u ≤ 0 := le_of_not_gt fun h ↦
    hhi.not_gt (mul_pos (mul_pos hu (mul_pos hu (hi u))) h)
  have h1 := hanti.le_iff_ge.mp (hz.le.trans hlo)
  have h2 := hanti.le_iff_ge.mp (hhi.trans hz.ge)
  have hmono : Monotone (integrated x) :=
    monotone_of_deriv_nonneg (fun t ↦ (moment_deriv x 0 t).differentiableAt)
      (fun t ↦ by
        change 0 ≤ deriv (moment x 0) t
        rw [(moment_deriv x 0 t).deriv]
        exact (moment_pos x hx hs 1 t).le)
  exact ⟨⟨h1, h2⟩, div_le_div_of_nonneg_left (Nat.cast_nonneg n) (hi b) (hmono h2),
    div_le_div_of_nonneg_left (Nat.cast_nonneg n) (hi l) (hmono h1)⟩

variable {m d : ℕ}

def terms (m d : ℕ) (x : Fin n → ℚ) (b : ℚ) :=
  fun i ↦ Generic.RationalExp.bounds m d (b * x i)

def den (e : Fin n → Box) := total fun i ↦ diff (e i) (pointBox 1)

def num (x : Fin n → ℚ) (b : ℚ) (e : Fin n → Box) :=
  diff (product (pointBox (b * (∑ i, x i) + n)) (den e))
    (product (pointBox (n * b)) (total fun i ↦ product (e i) (pointBox (x i))))

def rate (b : ℚ) (e : Fin n → Box) :=
  product (pointBox (n * b)) (inverse (den e))

def Endpoint (m d : ℕ) (x : Fin n → ℚ) (b : ℚ) :=
  0 < b ∧ (∀ i, Covers m d (b * x i)) ∧ 0 < (den (terms m d x b)).lo

instance (m d : ℕ) (x : Fin n → ℚ) (b : ℚ) : Decidable (Endpoint m d x b) := by
  unfold Endpoint
  infer_instance

private theorem pt (a : ℚ) : (pointBox a).Has a := ⟨le_rfl, le_rfl⟩

def data (x : Fin n → ℚ) := fun i ↦ (x i : ℝ)

theorem endpoint {x : Fin n → ℚ} {b : ℚ} (h : Endpoint m d x b) :
    (num x b (terms m d x b)).Has (numer (data x) b) ∧
    (rate b (terms m d x b)).Has (hazard (data x) b) := by
  let e := terms m d x b
  have he (i : Fin n) : (e i).Has (exp (b * data x i)) := by
    simpa only [data, e, terms, Rat.cast_mul] using bounds_correct (h.2.1 i)
  have hd : (den e).Has (denom (data x) b) :=
    total_has fun i ↦ diff_has (he i) (by simpa using pt 1)
  have hn : (pointBox (n * b)).Has (n * (b : ℝ)) := by
    simpa only [Rat.cast_mul, Rat.cast_natCast] using pt (n * b)
  constructor
  · have hp : (pointBox (b * (∑ i, x i) + n)).Has (b * sampleSum (data x) + n) := by
      simpa only [sampleSum, data, Rat.cast_add, Rat.cast_mul, Rat.cast_sum, Rat.cast_natCast]
        using pt (b * (∑ i, x i) + n)
    exact diff_has (product_has hp hd)
      (product_has hn (total_has fun i ↦ product_has (he i) (pt _)))
  · have ha := product_has hn (inverse_has h.2.2 hd)
    rw [denom_eq, mul_inv, ← mul_assoc, mul_inv_cancel_right₀ (Rat.cast_pos.mpr h.1).ne'] at ha
    simpa only [rate, hazard, div_eq_mul_inv] using ha

open Generic.Binary64

def hazardBox (m d : ℕ) (x : Fin n → ℚ) (l u : ℚ) : Box :=
  ⟨(rate u (terms m d x u)).lo, (rate l (terms m d x l)).hi⟩

/-- Public order is initial hazard followed by growth. -/
def Accept (m d : ℕ) (x : Fin n → ℚ) (l u : ℚ) (a b : ℕ) :=
  Endpoint m d x l ∧ Endpoint m d x u ∧
  0 ≤ (num x l (terms m d x l)).lo ∧ (num x u (terms m d x u)).hi ≤ 0 ∧
  finite a ∧ finite b ∧ Fits (hazardBox m d x l u) a ∧ Fits ⟨l, u⟩ b

instance (m d : ℕ) (x : Fin n → ℚ) (l u : ℚ) (a b : ℕ) :
    Decidable (Accept m d x l u a b) := by
  unfold Accept finite
  infer_instance

theorem correct {x : Fin n → ℚ} {l u : ℚ} {a b : ℕ}
    (hn : 0 < n) (hx : ∀ i, 0 ≤ data x i) (hs : 0 < sampleSum (data x))
    (h : Accept m d x l u a b)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (joint (data x)) domain p) :
    rounds p.2 a ∧ rounds p.1 b := by
  obtain ⟨hl, hu, sl, su, ha, hb, fa, fb⟩ := h
  obtain ⟨nl, al⟩ := endpoint hl
  obtain ⟨nu, au⟩ := endpoint hu
  obtain ⟨hg, hi⟩ := bracket hn hx hs (Rat.cast_pos.mpr hl.1) (Rat.cast_pos.mpr hu.1)
    ((Rat.cast_nonneg.mpr sl).trans nl.1) (nu.2.trans (Rat.cast_nonpos.mpr su)) hp
  exact ⟨fits_correct ha fa ⟨au.1.trans hi.1, hi.2.trans al.2⟩, fits_correct hb fb hg⟩

/-- Include the statistical preconditions in a decidable test on rational data. -/
def Interior (x : Fin n → ℚ) :=
  0 < n ∧ (∀ i, 0 ≤ x i) ∧ (∃ i j, x i ≠ x j) ∧
    0 < ∑ i, x i ∧ n * (∑ i, x i ^ 2) < 2 * (∑ i, x i) ^ 2

instance (x : Fin n → ℚ) : Decidable (Interior x) := by
  unfold Interior
  infer_instance

theorem certified {x : Fin n → ℚ} {l u : ℚ} {a b : ℕ} (hi : Interior x)
    (h : Accept m d x l u a b) :
    ∃ p ∈ domain, IsMaxOn (joint (data x)) domain p ∧
      (∀ q ∈ domain, IsMaxOn (joint (data x)) domain q → q = p) ∧
      rounds p.2 a ∧ rounds p.1 b := by
  obtain ⟨hn, hx, ⟨i, j, hne⟩, hs, hw⟩ := hi
  have h0 : ∀ i, 0 ≤ data x i := fun i ↦ Rat.cast_nonneg.mpr (hx i)
  have h1 : 0 < sampleSum (data x) := by
    unfold sampleSum data
    exact_mod_cast hs
  have h2 : (n : ℝ) * squareSum (data x) < 2 * sampleSum (data x) ^ 2 := by
    unfold sampleSum squareSum data
    exact_mod_cast hw
  obtain ⟨p, hp, hu⟩ := (j5_joint_classification hn _ h0).2.1
    ⟨⟨i, j, by unfold data; exact_mod_cast hne⟩, h2⟩
  exact ⟨p, hp.1, hp.2, fun q hq hm ↦ hu q ⟨hq, hm⟩, correct hn h0 h1 h hp⟩

end UnivariateML.Gompertz.Check
