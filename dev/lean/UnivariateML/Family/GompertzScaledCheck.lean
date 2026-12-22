module

public import UnivariateML.Family.GompertzCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Gompertz outcomes and scaled score certificates

Use a common positive factor exp(-bM) in the score and hazard.
Check all exponentials by a Taylor bound and outward-rounded squarings.
The precise threshold and grid control acceptance only.

## Deviations
Data and growth cuts are rational. The caller checks the finite input
words and passes their exact values. This proves soundness on acceptance,
not termination of bracket search or correctness of a particular producer.
-/

@[expose] public section

namespace UnivariateML.Gompertz.ScaledCheck

open Set Real Generic.RationalExp Logistic.Bounds Logistic.Check Generic.Binary64
open Check (data denom numer)

variable {n : ℕ}

def Invalid (x : Fin n → ℚ) := ∃ i, x i < 0

def Unbounded (x : Fin n → ℚ) :=
  0 < n ∧ (∀ i, 0 ≤ x i) ∧ ∀ i j, x i = x j

def Unattained (x : Fin n → ℚ) :=
  0 < n ∧ (∀ i, 0 ≤ x i) ∧ (∃ i j, x i ≠ x j) ∧
    2 * (∑ i, x i) ^ 2 ≤ n * (∑ i, x i ^ 2)

instance (x : Fin n → ℚ) : Decidable (Invalid x) := by unfold Invalid; infer_instance
instance (x : Fin n → ℚ) : Decidable (Unbounded x) := by unfold Unbounded; infer_instance
instance (x : Fin n → ℚ) : Decidable (Unattained x) := by unfold Unattained; infer_instance

theorem invalid {x : Fin n → ℚ} (h : Invalid x) : ¬ ∀ i, 0 ≤ data x i := by
  obtain ⟨i, hi⟩ := h
  exact fun hx ↦ hi.not_ge (Rat.cast_nonneg.mp (hx i))

theorem unbounded {x : Fin n → ℚ} (h : Unbounded x) :
    ¬ BddAbove (joint (data x) '' domain) := by
  obtain ⟨hn, hx, he⟩ := h
  apply (j5_joint_classification hn (data x) (fun i ↦ Rat.cast_nonneg.mpr (hx i))).2.2.1
  rintro ⟨i, j, hij⟩
  exact hij (by simp only [data, he i j])

theorem unattained {x : Fin n → ℚ} (h : Unattained x) :
    sSup (joint (data x) '' domain) = logLik (data x) (n / sampleSum (data x)) 0 ∧
    ¬ ∃ p ∈ domain, IsMaxOn (joint (data x)) domain p := by
  obtain ⟨hn, hx, ⟨i, j, hij⟩, hw⟩ := h
  have hc := j5_joint_classification hn (data x) (fun i ↦ Rat.cast_nonneg.mpr (hx i))
  have hv : ∃ i j, data x i ≠ data x j := ⟨i, j, by unfold data; exact_mod_cast hij⟩
  have hl : 2 * sampleSum (data x) ^ 2 ≤ (n : ℝ) * squareSum (data x) := by
    unfold sampleSum squareSum data
    exact_mod_cast hw
  exact ⟨(hc.2.2.2 hv hl.not_gt).2.2, fun h ↦ hl.not_gt (hc.1.mp h).2⟩

def grid : ℚ := 2^2560

def enclose (z : Box) : Box :=
  ⟨⌊z.lo * grid⌋ / grid, ⌈z.hi * grid⌉ / grid⟩

private theorem enclose_has {z : Box} {x : ℝ} (h : z.Has x) : (enclose z).Has x := by
  have hp : 0 < grid := by unfold grid; positivity
  have hl : (enclose z).lo ≤ z.lo := (div_le_iff₀ hp).mpr (Int.floor_le _)
  have hu : z.hi ≤ (enclose z).hi := (le_div_iff₀ hp).mpr (Int.le_ceil _)
  exact ⟨(Rat.cast_le.mpr hl).trans h.1, h.2.trans (Rat.cast_le.mpr hu)⟩

def squared : ℕ → Box → Box
  | 0, z => z
  | k+1, z =>
    let y := squared k z
    enclose (product y y)

private theorem squared_has {z : Box} {x : ℝ} (h : z.Has (exp x)) (k : ℕ) :
    (squared k z).Has (exp (2^k * x)) := by
  induction k with
  | zero => simpa [squared] using h
  | succ k ih =>
    rw [show (2:ℝ)^(k+1) * x = 2^k * x + 2^k * x by ring, Real.exp_add]
    exact enclose_has (product_has ih ih)

def negExp (t : ℚ) : Box :=
  let z := squared 12 (enclose (Generic.RationalExp.bounds 1 56 (-min t 2048 / 4096)))
  if 2048 < t then ⟨0, z.hi⟩ else z

private theorem negExp_has {t : ℚ} (ht : 0 ≤ t) : (negExp t).Has (exp (-(t : ℝ))) := by
  have h : Covers 1 56 (-min t 2048 / 4096) := by
    refine ⟨by decide, by decide, ?_⟩
    rw [Nat.cast_one, div_one, abs_le]
    constructor <;> linarith [min_le_right t 2048, le_min ht (by norm_num : (0:ℚ) ≤ 2048)]
  have hz := squared_has (enclose_has (bounds_correct h)) 12
  rw [show (2:ℝ)^12 * (↑(-min t 2048 / 4096 : ℚ)) = -↑(min t 2048 : ℚ) by
    push_cast; ring] at hz
  unfold negExp
  dsimp only
  split
  · exact ⟨by simp [le_of_lt (Real.exp_pos _)],
      (Real.exp_le_exp.mpr (neg_le_neg (Rat.cast_le.mpr (min_le_left t _)))).trans hz.2⟩
  · rename_i hle
    rw [min_eq_left (le_of_not_gt hle)] at hz ⊢
    exact hz

structure Estimate where
  den : Box
  score : Box
  rate : Box

def combine (x : Fin n → ℚ) (b : ℚ) (e : Box) (z : Fin n → Box) : Estimate :=
  let d := total fun i ↦ diff (z i) e
  let nb := pointBox (n * b)
  let a := product (pointBox (b * (∑ i, x i) + n)) d
  let c := product nb (total fun i ↦ product (z i) (pointBox (x i)))
  ⟨d, diff a c, product (product nb e) (inverse d)⟩

def estimate (x : Fin n → ℚ) (M b : ℚ) : Estimate :=
  let z := Vector.ofFn fun i ↦ negExp (b * (M - x i))
  combine x b (negExp (b * M)) (fun i ↦ z[i.val])

private theorem pt (a : ℚ) : (pointBox a).Has a := ⟨le_rfl, le_rfl⟩

theorem endpoint {x : Fin n → ℚ} {M b : ℚ} (hm : 0 ≤ M)
    (hx : ∀ i, x i ≤ M) (hb : 0 < b) (hd : 0 < (estimate x M b).den.lo) :
    (estimate x M b).score.Has (exp (-(b * (M : ℝ))) * numer (data x) b) ∧
    (estimate x M b).rate.Has (hazard (data x) b) := by
  let e := negExp (b * M)
  let z := fun j : Fin n ↦ (Vector.ofFn fun i ↦ negExp (b * (M - x i)))[j.val]
  let F := exp (-(b * (M : ℝ)))
  have hF : 0 < F := exp_pos _
  have he : e.Has F := by
    simpa only [e, F, Rat.cast_mul] using negExp_has (mul_nonneg hb.le hm)
  have hz (i : Fin n) : (z i).Has (F * exp (b * data x i)) := by
    rw [show F * exp (b * data x i) = exp (-(b * ((M : ℝ) - data x i))) by
      unfold F; rw [← Real.exp_add]; congr 1; ring]
    simpa only [z, Vector.getElem_ofFn, Fin.eta, data, Rat.cast_mul, Rat.cast_sub] using
      negExp_has (mul_nonneg hb.le (sub_nonneg.mpr (hx i)))
  have hd' : (estimate x M b).den.Has (F * denom (data x) b) := by
    rw [Check.denom, Finset.mul_sum]
    apply total_has
    intro i
    rw [mul_sub, mul_one]
    exact diff_has (hz i) he
  have hn : (pointBox (n * b)).Has (n * (b : ℝ)) := by
    simpa only [Rat.cast_mul, Rat.cast_natCast] using pt (n * b)
  constructor
  · have hp : (pointBox (b * (∑ i, x i) + n)).Has (b * sampleSum (data x) + n) := by
      simpa only [sampleSum, data, Rat.cast_add, Rat.cast_mul, Rat.cast_sum, Rat.cast_natCast]
        using pt (b * (∑ i, x i) + n)
    have heq : F * numer (data x) b =
        (b * sampleSum (data x) + n) * (F * denom (data x) b) -
        n * b * ∑ i, F * exp (b * data x i) * data x i := by
      unfold Check.numer
      simp_rw [mul_assoc F, ← Finset.mul_sum]
      ring
    rw [heq]
    exact diff_has (product_has hp hd')
      (product_has hn (total_has fun i ↦ product_has (hz i) (pt (x i))))
  · have ha := product_has (product_has hn he) (inverse_has hd hd')
    have heq : n * (b : ℝ) * F * (F * denom (data x) b)⁻¹ = hazard (data x) b := by
      have hb' := Rat.cast_pos (K := ℝ) |>.mpr hb
      rw [Check.denom_eq, hazard, div_eq_mul_inv, mul_inv, mul_inv]
      field_simp
    rw [heq] at ha
    exact ha

/-- Public output order is initial hazard, growth. -/
def Accept (x : Fin n → ℚ) (M l u : ℚ) (a b : ℕ) :=
  let L := estimate x M l
  let U := estimate x M u
  Check.Interior x ∧ 0 ≤ M ∧ (∀ i, x i ≤ M) ∧ 0 < l ∧ 0 < u ∧
    finite a ∧ finite b ∧ Fits ⟨l,u⟩ b ∧
    0 < L.den.lo ∧ 0 < U.den.lo ∧ 0 ≤ L.score.lo ∧ U.score.hi ≤ 0 ∧
    Fits ⟨U.rate.lo, L.rate.hi⟩ a

instance (x : Fin n → ℚ) (M l u : ℚ) (a b : ℕ) : Decidable (Accept x M l u a b) := by
  unfold Accept finite
  infer_instance

theorem certified {x : Fin n → ℚ} {M l u : ℚ} {a b : ℕ} (h : Accept x M l u a b) :
    ∃ p ∈ domain, IsMaxOn (joint (data x)) domain p ∧
      (∀ q ∈ domain, IsMaxOn (joint (data x)) domain q → q = p) ∧
      rounds p.2 a ∧ rounds p.1 b := by
  obtain ⟨hi, hm, hx, hl, hu, ha, hb, fb, dl, du, sl, su, fa⟩ := h
  obtain ⟨hn, hx0, ⟨i, j, hne⟩, hs, hw⟩ := hi
  have h0 : ∀ i, 0 ≤ data x i := fun i ↦ Rat.cast_nonneg.mpr (hx0 i)
  have h1 : 0 < sampleSum (data x) := by
    unfold sampleSum data
    exact_mod_cast hs
  have h2 : (n : ℝ) * squareSum (data x) < 2 * sampleSum (data x) ^ 2 := by
    unfold sampleSum squareSum data
    exact_mod_cast hw
  obtain ⟨p, hp, huniq⟩ := (j5_joint_classification hn _ h0).2.1
    ⟨⟨i, j, by unfold data; exact_mod_cast hne⟩, h2⟩
  obtain ⟨nl, al⟩ := endpoint hm hx hl dl
  obtain ⟨nu, au⟩ := endpoint hm hx hu du
  have slo : 0 ≤ numer (data x) l :=
    nonneg_of_mul_nonneg_right ((Rat.cast_nonneg.mpr sl).trans nl.1) (Real.exp_pos _)
  have shi : numer (data x) u ≤ 0 :=
    nonpos_of_mul_nonpos_right (nu.2.trans (Rat.cast_nonpos.mpr su)) (Real.exp_pos _)
  obtain ⟨hg, hh⟩ := Check.bracket hn h0 h1 (Rat.cast_pos.mpr hl) (Rat.cast_pos.mpr hu)
    slo shi hp
  exact ⟨p, hp.1, hp.2, fun q hq hmax ↦ huniq q ⟨hq, hmax⟩,
    fits_correct ha fa ⟨au.1.trans hh.1, hh.2.trans al.2⟩, fits_correct hb fb hg⟩

end UnivariateML.Gompertz.ScaledCheck
