module

public import UnivariateML.Family.PigProfile
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict PIG profile and joint certificate

## Deviations

We use the polynomial log mass on the positive parameter domain.
The proof concerns accepted cells and makes no search termination claim.
-/

@[expose] public noncomputable section
namespace UnivariateML.PigCut
open Finset Set Filter Generic.Binary64
open Weibull.Check (lowerCut upperCut)
open scoped Topology
variable {n : ℕ} {μ w : ℝ}

def Y (μ w : ℝ) := 2*w/(μ*(1-w^2))
def L (w : ℝ) := (1+w^2)/(w*(1-w^2))
def R (w : ℝ) := (w^4+4*w^2-1)/(w^2*(1-w^2)^2)

lemma gap (h : w ∈ Ioo (0 : ℝ) 1) : 0 < 1-w^2 := by nlinarith [h.1,h.2]
lemma yp (u : 0 < μ) (h : w ∈ Ioo (0 : ℝ) 1) : 0 < Y μ w :=
  div_pos (mul_pos (by norm_num) h.1) (mul_pos u (gap h))

lemma derivY (u : 0 < μ) (h : w ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (Y μ) (Y μ w * L w) w := by
  have a := h.1
  have b := gap h
  have d := hasDerivAt_id' w
  convert (d.const_mul 2).div (((d.pow 2).const_sub 1).const_mul μ)
    (by simp only [Pi.pow_apply]; positivity) using 1
  · rfl
  unfold Y L
  norm_num
  field_simp
  ring

lemma derivL (h : w ∈ Ioo (0 : ℝ) 1) : HasDerivAt L (R w) w := by
  have a := h.1
  have b := gap h
  have d := hasDerivAt_id' w
  convert ((d.pow 2).const_add 1).div (d.mul ((d.pow 2).const_sub 1))
    (by simp only [Pi.mul_apply, Pi.pow_apply]; positivity) using 1
  · rfl
  unfold R
  norm_num
  field_simp
  ring

lemma curvature {k e v : ℝ} (h : w ∈ Ioo (0 : ℝ) 1) (hk : 0 < k)
    (he : 0 < e) (hv : v < B k e - e) :
    R w * (e-k*w) + L w * (v*L w-k) < 0 := by
  have a := h.1
  have b := gap h
  have l : 0 < L w := by unfold L; positivity
  refine lt_of_lt_of_le (b := R w * (e-k*w) + L w * ((B k e-e)*L w-k)) (by gcongr) ?_
  have eq : R w * (e-k*w) + L w * ((B k e-e)*L w-k) =
      -(2*(e-k*w)^2*(e*(1-w^2)+2*k*w)/(w^2*(k^2+e^2)*(1-w^2)^2)) := by
    unfold R L B
    field_simp
    ring
  rw [eq]
  exact neg_nonpos.mpr (by positivity)

def term (μ : ℝ) (k : ℕ) (w : ℝ) := L w * (E (k-1) (Y μ w) - k*w)

lemma derivTerm (u : 0 < μ) (h : w ∈ Ioo (0 : ℝ) 1) (m : ℕ) :
    ∃ d < 0, HasDerivAt (term μ (m+1)) d w := by
  have y := yp u h
  have de : HasDerivAt (fun t => E m (Y μ t)) (V m (Y μ w)*L w) w := by
    convert (derivE m y).comp w (derivY u h) using 1
    · rfl
    field_simp
  refine ⟨_, ?_, (derivL h).mul (de.sub ((hasDerivAt_id' w).const_mul ((m+1:ℕ):ℝ)))⟩
  push_cast
  simp only [mul_one]
  rcases m.eq_zero_or_pos with e|p
  · subst m
    have a := h.1
    have b := gap h
    have t : V 0 (Y μ w) = 0 := by simp [V, C, E, J, D]
    have s : E 0 (Y μ w) = 0 := by simp [E, J]
    rw [t, s]
    norm_num
    unfold R L
    field_simp
    nlinarith [show 0 < w^3 by positivity, show 0 < w^5 by positivity]
  exact curvature h (by positivity) (posE p y) (variance_bound p y)

lemma sumX {x : Fin n → ℕ} (e : μ = mean x) :
    ∑ i, (x i : ℝ) = n*μ := by
  subst μ
  unfold mean
  push_cast
  by_cases hn : n = 0
  · subst n; simp
  field_simp

lemma profile_sum {x : Fin n → ℕ} (e : μ = mean x) :
    profile x μ = fun w => ∑ i, term μ (x i) w := by
  funext t
  unfold term
  rw [← mul_sum, sum_sub_distrib, ← sum_mul, sumX e]
  unfold profile
  dsimp only
  rw [mul_assoc (n:ℝ)]
  congr 2
  apply sum_congr rfl
  intro i _
  unfold degree polynomial E Q J A Y
  rw [show x i - 1 + 1 = max (x i) 1 by omega]
  cases h : x i <;> simp [div_pow, inv_div, mul_comm, mul_left_comm]

lemma term_zero (μ : ℝ) : term μ 0 = fun _ => 0 := by
  funext t
  simp [term, E, J]

lemma term_cont (u : 0 < μ) (k : ℕ) : ContinuousOn (term μ k) (Ioo 0 1) := by
  cases k with
  | zero => rw [term_zero]; exact continuousOn_const
  | succ m =>
    intro t ht
    obtain ⟨_, _, d⟩ := derivTerm u ht m
    exact d.continuousAt.continuousWithinAt

lemma term_anti (u : 0 < μ) {k : ℕ} (p : 0 < k) :
    StrictAntiOn (term μ k) (Ioo 0 1) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioo _ _) (term_cont u k)
  intro t ht
  cases k with
  | zero => omega
  | succ m =>
    obtain ⟨_, dn, d⟩ := derivTerm u (interior_subset ht) m
    rwa [d.deriv]

lemma profile_cont {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ) :
    ContinuousOn (profile x μ) (Ioo 0 1) := by
  rw [profile_sum e]
  exact continuousOn_finsetSum _ fun i _ => term_cont u _

theorem profile_anti {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ) :
    StrictAntiOn (profile x μ) (Ioo 0 1) := by
  have ex : ∃ i, 0 < x i := by
    by_contra! h
    have eq : x = fun _ => 0 := funext fun i => Nat.eq_zero_of_le_zero (h i)
    simp [e, eq, mean] at u
  rw [profile_sum e]
  intro a ha b hb ab
  apply sum_lt_sum
  · intro i _
    rcases (x i).eq_zero_or_pos with z|p
    · rw [z, term_zero]
    exact (term_anti u p ha hb ab).le
  obtain ⟨i, hi⟩ := ex
  exact ⟨i, mem_univ _, term_anti u hi ha hb ab⟩

theorem accepted_root {x : Fin n → ℕ} {a b : ℕ} (h : Joint x a b) :
    ∃ s : ℝ, 0 < s ∧ profile x (mean x) (compact (mean x) s) = 0 := by
  let μ : ℝ := mean x
  have u : 0 < μ := Rat.cast_pos.mpr h.1
  obtain ⟨_, l, r⟩ := h.2.2.2.2
  have lp := l.1
  have rp := r.1
  rw [side_iff _ _ _ _ lp, ite_eq_left rfl] at l
  rw [side_iff _ _ _ _ rp, ite_eq_right (by decide)] at r
  let p : ℝ := lowerCut b
  let q : ℝ := upperCut b
  have hp : 0 < p := Rat.cast_pos.mpr lp
  have hq : 0 < q := Rat.cast_pos.mpr rp
  let F := fun s => profile x μ (compact μ s)
  have left : F p ≤ 0 := by
    obtain ⟨k,hk,eq⟩ := profile_eq x u hp
    exact eq.le.trans (neg_nonpos.mpr (mul_nonneg (l.elim le_of_lt (fun h => h.1.ge)) hk.le))
  have right : 0 ≤ F q := by
    obtain ⟨k,hk,eq⟩ := profile_eq x u hq
    exact le_trans (neg_nonneg.mpr (mul_nonpos_of_nonpos_of_nonneg
      (r.elim le_of_lt (fun h => h.1.le)) hk.le)) eq.ge
  have pq : p ≤ q := by
    by_contra! bad
    exact (left.trans right).not_gt
      (profile_anti (x := x) rfl u (compact_mem u hp) (compact_mem u hq)
        (compact_anti u hq hp bad))
  have cont : ContinuousOn F (Icc p q) := by
    intro s hs
    have sp := hp.trans_le hs.1
    have cc : ContinuousAt (compact μ) s := by unfold compact; fun_prop (disch := positivity)
    exact (((profile_cont (x := x) rfl u).continuousAt
      (isOpen_Ioo.mem_nhds (compact_mem u sp))).comp cc).continuousWithinAt
  obtain ⟨s, hs, eq⟩ := intermediate_value_Icc pq cont (show (0 : ℝ) ∈ Icc (F p) (F q) from
    ⟨left, right⟩)
  exact ⟨s, hp.trans_le hs.1, eq⟩

/-- Bessel argument for mean μ and shape s. -/
def Z (μ s : ℝ) := Real.sqrt ((s/μ)^2 + 2*s)

/-- Joint log likelihood up to the data-only log factorials. -/
def logLik (x : Fin n → ℕ) (μ s : ℝ) :=
  n*(s/μ - Z μ s) + (∑ i, (x i : ℝ)) * Real.log (s / Z μ s) +
    ∑ i, Real.log (Q (x i-1) (Z μ s)⁻¹)

def profLik (x : Fin n → ℕ) (μ w : ℝ) :=
  n*(μ*(w-1)) + n*μ * (Real.log μ + Real.log (1-w) - Real.log (1+w)) +
    ∑ i, Real.log (Q (x i-1) (Y μ w))

lemma prof_eq {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ) {s : ℝ} (p : 0 < s) :
    logLik x μ s = profLik x μ (compact μ s) := by
  let w := compact μ s
  let z := Z μ s
  have zp : 0 < z := by unfold z Z; positivity
  obtain ⟨a,b⟩ : 0 < w ∧ w < 1 := compact_mem u p
  have eq : μ*w = μ + s/μ - z := by
    change μ * (μ / (μ + s/μ + z)) = _
    rw [← mul_div_assoc, div_eq_iff (by positivity)]
    have sq : z^2 = (s/μ)^2 + 2*s := Real.sq_sqrt (by positivity)
    linear_combination sq - 2*(div_mul_cancel₀ s u.ne')
  have inv : μ = (μ+s/μ+z)*w := by
    change μ = (μ+s/μ+z)*(μ/(μ+s/μ+z))
    rw [mul_div_cancel₀ _ (by positivity : μ+s/μ+z ≠ 0)]
  have arg : Y μ w = z⁻¹ := by
    unfold Y
    rw [← inv_div, inv_inj, div_eq_iff (by positivity)]
    linear_combination inv - w * eq
  have ratio : s/z = μ*(1-w)/(1+w) := by
    rw [div_eq_div_iff zp.ne' (by positivity)]
    linear_combination -μ * eq - μ * inv - (1+w) * (div_mul_cancel₀ s u.ne')
  have t : s/μ-z = μ*(w-1) := by linarith
  have c := sub_pos.mpr b
  unfold logLik profLik
  dsimp only [w, z] at *
  rw [sumX e, t, arg, ratio, Real.log_div (by positivity) (by positivity),
      Real.log_mul u.ne' c.ne']

lemma derivProf {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ) (h : w ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (profLik x μ) (profile x μ w) w := by
  have y := yp u h
  have d (i : Fin n) : HasDerivAt (fun t => Real.log (Q (x i-1) (Y μ t)))
      (L w * E (x i-1) (Y μ w)) w := by
    let m := x i-1
    have dq : HasDerivAt (Q m) (D m (Y μ w)) (Y μ w) := derivPoly (A m) m _
    convert (dq.comp w (derivY u h)).log (posQ m y.le).ne' using 1
    · rfl
    · unfold E
      rw [← mulD]
      simp only [Function.comp_apply, m]
      ring
  have a := h.1
  have b := sub_pos.mpr h.2
  have t := hasDerivAt_id' w
  convert ((((t.sub_const 1).const_mul μ).const_mul (n:ℝ)).add
    (((((t.const_sub 1).log b.ne').const_add (Real.log μ)).sub
      ((t.const_add 1).log (by positivity))).const_mul (n*μ))).add
    (HasDerivAt.fun_sum (u := univ) fun i _ => d i) using 1
  · rfl
  · rw [profile_sum e]
    unfold term
    simp only [mul_sub, sum_sub_distrib, ← mul_sum, ← sum_mul, sumX e]
    have r : 1-w^2 = (1-w)*(1+w) := by ring
    unfold L
    rw [r]
    field_simp
    ring

lemma prof_best {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ)
    {v : ℝ} (hv : v ∈ Ioo (0 : ℝ) 1) (zero : profile x μ v = 0)
    (hw : w ∈ Ioo (0 : ℝ) 1) (ne : w ≠ v) :
    profLik x μ w < profLik x μ v := by
  have mid {a b : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) (hb : b ∈ Ioo (0 : ℝ) 1) (ab : a < b) :
      ∃ t ∈ Ioo a b, profile x μ t = (profLik x μ b - profLik x μ a) / (b-a) := by
    apply exists_hasDerivAt_eq_slope _ _ ab
    · exact fun t ht =>
        (derivProf e u ⟨ha.1.trans_le ht.1, ht.2.trans_lt hb.2⟩).continuousAt.continuousWithinAt
    exact fun t ht => derivProf e u ⟨ha.1.trans ht.1, ht.2.trans hb.2⟩
  rcases ne.lt_or_gt with lt|gt
  · obtain ⟨t, ht, eq⟩ := mid hw hv lt
    have r := profile_anti e u (show t ∈ Ioo (0 : ℝ) 1 from
      ⟨hw.1.trans ht.1, ht.2.trans hv.2⟩) hv ht.2
    rw [zero, eq, lt_div_iff₀ (sub_pos.mpr lt)] at r
    linarith
  obtain ⟨t, ht, eq⟩ := mid hv hw gt
  have r := profile_anti e u hv (show t ∈ Ioo (0 : ℝ) 1 from
    ⟨hv.1.trans ht.1, ht.2.trans hw.2⟩) ht.1
  rw [zero, eq, div_lt_iff₀ (sub_pos.mpr gt)] at r
  linarith

/-- At fixed Bessel argument z the mean reduction has a strict quadratic gap. -/
lemma fixed_arg {t r s : ℝ} (u : 0 < μ) (p : 0 < s) (a : 0 < r)
    (eq : t ^ 2 + 2 * s = r ^ 2 + 2 * (μ * r)) (ne : t ≠ r) :
    t + μ*Real.log s < r + μ*Real.log (μ*r) := by
  have l := Real.log_le_sub_one_of_pos (show 0 < s/(μ*r) by positivity)
  rw [Real.log_div p.ne' (by positivity)] at l
  have z := mul_le_mul_of_nonneg_left l u.le
  have id : μ*(s/(μ*r)-1) = (s-μ*r)/r := by field_simp
  rw [id] at z
  have g : (s-μ*r)/r < r-t := by
    rw [div_lt_iff₀ a]
    nlinarith [sq_pos_of_ne_zero (sub_ne_zero.mpr ne)]
  linarith

lemma reduce {x : Fin n → ℕ} (e : μ = mean x) (u : 0 < μ)
    {m s : ℝ} (hm : 0 < m) (hs : 0 < s) (ne : m ≠ μ) :
    ∃ q > 0, logLik x m s < logLik x μ q := by
  have hn : 0 < (n:ℝ) := by
    by_contra! h
    have : n = 0 := Nat.eq_zero_of_le_zero (by exact_mod_cast h : n ≤ 0)
    simp [e, mean, this] at u
  let t := s/m
  let r := Real.sqrt (μ^2 + (t^2+2*s)) - μ
  have rt : (r+μ)^2 = μ^2 + (t^2+2*s) := by
    unfold r
    rw [sub_add_cancel, Real.sq_sqrt (by positivity)]
  have rp : 0 < r := by
    have nn : 0 ≤ r+μ := by unfold r; rw [sub_add_cancel]; positivity
    nlinarith [sq_nonneg t]
  have eq : t ^ 2 + 2 * s = r ^ 2 + 2 * (μ * r) := by nlinarith
  have tm : t*m = s := div_mul_cancel₀ s hm.ne'
  have tr : t ≠ r := by
    intro h
    rw [h] at eq tm
    apply ne
    apply mul_left_cancel₀ rp.ne'
    linarith
  have arg : Z m s = Z μ (μ*r) := by
    unfold Z
    rw [mul_div_cancel_left₀ _ u.ne']
    exact congrArg Real.sqrt eq
  have zp : 0 < Z μ (μ*r) := by unfold Z; positivity
  refine ⟨μ*r, by positivity, ?_⟩
  unfold logLik
  rw [arg, sumX e, Real.log_div hs.ne' zp.ne', Real.log_div (by positivity) zp.ne',
    mul_div_cancel_left₀ _ u.ne']
  have h := mul_lt_mul_of_pos_left (fixed_arg u hs rp eq tr) hn
  dsimp only [t] at h
  linarith only [h]

/-- Accepted words round the unique joint maximum over positive mean and shape. -/
theorem certified {x : Fin n → ℕ} {a b : ℕ} (h : Joint x a b) :
    ∃ s : ℝ, 0 < s ∧ 0 < mean x ∧
      (∀ m t : ℝ, 0 < m → 0 < t → (m, t) ≠ ((mean x : ℝ), s) →
        logLik x m t < logLik x (mean x) s) ∧
      rounds (mean x) a ∧ rounds s b := by
  obtain ⟨s, hs, zero⟩ := accepted_root h
  have u : 0 < (mean x : ℝ) := Rat.cast_pos.mpr h.1
  have strict (q : ℝ) (hq : 0 < q) (ne : q ≠ s) :
      logLik x (mean x) q < logLik x (mean x) s := by
    rw [prof_eq rfl u hq, prof_eq rfl u hs]
    apply prof_best rfl u (compact_mem u hs) zero (compact_mem u hq)
    exact fun eq => ne ((compact_anti u).injOn hq hs eq)
  refine ⟨s, hs, h.1, ?_, joint_rounds hs (profile_anti rfl u) zero h⟩
  intro m t hm ht ne
  by_cases eq : m = (mean x : ℝ)
  · subst m
    exact strict t ht (fun r => ne (by rw [r]))
  obtain ⟨q,hq,lt⟩ := reduce rfl u hm ht eq
  by_cases qs : q = s
  · rwa [qs] at lt
  exact lt.trans (strict q hq qs)

end UnivariateML.PigCut
