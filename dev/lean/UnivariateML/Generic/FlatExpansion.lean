module

public import UnivariateML.Generic.HalfPlaneDecay
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Vanishing of a flat expansion after pulling back to a half-plane

For Gevrey order 1/r, raising the norm bound to the r-th power
gives a single factorial. The optimizing truncation order grows like
the b-th power of the shifted radius, with b strictly greater than one.

## Deviations

The sector theorem assumes a holomorphic function with all-orders
remainder bounds on the stated sector. It constructs the half-plane
change of variables. Bounds for specific likelihoods remain separate.
-/

@[expose] public section

namespace UnivariateML.FlatExpansion

open Filter Topology Set Bornology Real

/-- Choosing the truncation order proportional to t converts the whole
family of factorial estimates into a single exponential bound. -/
theorem optimize {C A t u : ℝ} (hC : 0 ≤ C) (hA : 0 < A) (ht : 0 < t)
    (h : ∀ k : ℕ, u * t ^ k ≤ C * A ^ k * k.factorial) :
    u ≤ C * exp 1 * exp (-(exp (-1) / A * t)) := by
  let k := ⌊exp (-1) / A * t⌋₊
  have hlo : (k : ℝ) ≤ exp (-1) / A * t := Nat.floor_le (by positivity)
  have hhi : exp (-1) / A * t < k + 1 := Nat.lt_floor_add_one _
  have hfac : (k.factorial : ℝ) ≤ (k : ℝ) ^ k := by exact_mod_cast Nat.factorial_le_pow k
  have hk : A * k ≤ exp (-1) * t := by
    rw [div_mul_eq_mul_div] at hlo
    rw [mul_comm]
    exact (le_div_iff₀ hA).mp hlo
  apply le_of_mul_le_mul_right _ (pow_pos ht k)
  calc
    _ ≤ C * A ^ k * k.factorial := h k
    _ ≤ C * A ^ k * (k : ℝ) ^ k := mul_le_mul_of_nonneg_left hfac (by positivity)
    _ = C * (A * k) ^ k := by rw [mul_pow, mul_assoc]
    _ ≤ C * (exp (-1) * t) ^ k :=
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hk k) hC
    _ = C * exp ((k : ℝ) * (-1)) * t ^ k := by rw [exp_nat_mul, mul_pow, mul_assoc]
    _ ≤ _ := by
      rw [mul_assoc C (exp 1), ← exp_add]
      gcongr
      linarith

/-- A factorial bound on the closed half-plane with superlinear power
forces a holomorphic function to vanish. -/
theorem zero_of_bounds {g : ℂ → ℂ} {C A b R : ℝ} (hC : 0 ≤ C) (hA : 0 < A)
    (hb : 1 < b) (hR : 0 < R) (hd : DiffContOnCl ℂ g {z : ℂ | 0 < z.re})
    (h : ∀ z : ℂ, 0 ≤ z.re → ∀ k : ℕ,
      ‖g z‖ * (‖(R : ℂ) + z‖ ^ b) ^ k ≤ C * A ^ k * k.factorial) :
    EqOn g 0 {z : ℂ | 0 ≤ z.re} := by
  apply HalfPlaneDecay.eq_zero hd
  apply HalfPlaneDecay.rapid_of_shifted_power (mul_nonneg hC (exp_pos 1).le)
    (div_pos (exp_pos (-1)) hA) hb hR.le
  rw [eventually_inf_principal]
  filter_upwards with z
  intro hz
  have hpos : 0 < ‖(R : ℂ) + z‖ :=
    lt_of_lt_of_le (by simpa using add_pos_of_pos_of_nonneg hR (show 0 ≤ z.re from hz))
      (Complex.re_le_norm _)
  exact optimize hC hA (Real.rpow_pos_of_pos hpos b) (h z hz)

/-- Flatness in the original variable. The norm relation describes a power
substitution. Passing to the r-th power treats both relevant orders. -/
theorem pullback {f w : ℂ → ℂ} {C A b R : ℝ} {r : ℕ}
    (hr : 0 < r) (hC : 0 ≤ C) (hA : 0 < A) (hb : 1 < b) (hR : 0 < R)
    (hd : DiffContOnCl ℂ (f ∘ w) {z : ℂ | 0 < z.re})
    (hw : ∀ z : ℂ, 0 ≤ z.re → ‖w z‖ ^ r * ‖(R : ℂ) + z‖ ^ b = 1)
    (h : ∀ z : ℂ, 0 ≤ z.re → ∀ k : ℕ,
      ‖f (w z)‖ ^ r ≤ C * A ^ k * k.factorial * (‖w z‖ ^ r) ^ k) :
    ∀ z : ℂ, 0 ≤ z.re → f (w z) = 0 := by
  have hp : DiffContOnCl ℂ (fun z ↦ f (w z) ^ r) {z : ℂ | 0 < z.re} :=
    ⟨hd.differentiableOn.pow r, hd.continuousOn.pow r⟩
  have he := zero_of_bounds hC hA hb hR hp (by
    intro z hz k
    rw [norm_pow]
    refine (mul_le_mul_of_nonneg_right (h z hz k) (by positivity)).trans ?_
    rw [mul_assoc, ← mul_pow, hw z hz, one_pow, mul_one])
  intro z hz
  exact (pow_eq_zero_iff hr.ne').mp (he hz)

/-- Strong asymptotic expansion on a domain parametrized by the right
half-plane. The estimate is raised to the r-th power to keep the factorial
and all orders integral. -/
def Expansion (f : ℂ → ℂ) : Prop :=
  ∃ (w : ℂ → ℂ) (a : ℕ → ℂ) (r : ℕ) (C A b R : ℝ),
    0 < r ∧ 0 ≤ C ∧ 0 < A ∧ 1 < b ∧ 0 < R ∧
    DiffContOnCl ℂ (f ∘ w) {z : ℂ | 0 < z.re} ∧
    (∀ z : ℂ, 0 ≤ z.re → ‖w z‖ ^ r * ‖(R : ℂ) + z‖ ^ b = 1) ∧
    (∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), ∃ z : ℂ, 0 ≤ z.re ∧ w z = t) ∧
    ∀ z : ℂ, 0 ≤ z.re → ∀ k : ℕ,
      ‖f (w z) - ∑ j ∈ Finset.range k, a j * w z ^ j‖ ^ r ≤
        C * A ^ k * k.factorial * (‖w z‖ ^ r) ^ k

/-- Any first nonzero coefficient excludes zeros on a punctured right
neighborhood. If all vanish, half-plane uniqueness applies. -/
theorem Expansion.dichotomy {f : ℂ → ℂ} (h : Expansion f) :
    (∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), f t = 0) ∨ (∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), f t ≠ 0) := by
  obtain ⟨w,a,r,C,A,b,R,hr,hC,hA,hb,hR,hd,hw,hcov,he⟩ := h
  by_cases ha : ∀ k, a k = 0
  · have hflat := pullback (f := f) hr hC hA hb hR hd hw (by
      intro z hz k
      simpa [ha] using he z hz k)
    exact Or.inl (hcov.mono fun t ⟨z,hz,hzt⟩ ↦ hzt ▸ hflat z hz)
  push Not at ha
  obtain ⟨k,hk,hmin⟩ := Nat.findX ha
  have hp : 0 < ‖a k‖ ^ r := pow_pos (norm_pos_iff.mpr hk) _
  let D := C * A ^ (k+1) * (k+1).factorial
  have ht : Tendsto (fun t : ℝ ↦ D * t ^ r) (𝓝[>] 0) (𝓝 0) := by
    simpa [zero_pow hr.ne'] using
      ((show Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) from nhdsWithin_le_nhds).pow r).const_mul D
  right
  filter_upwards [hcov, ht.eventually (gt_mem_nhds hp), self_mem_nhdsWithin] with t ht' hlt ht₀
  intro hf
  obtain ⟨z,hz,hzt⟩ := ht'
  have hineq := he z hz (k+1)
  have hzero : ∑ j ∈ Finset.range k, a j * (t : ℂ) ^ j = 0 := by
    apply Finset.sum_eq_zero
    intro j hj
    rw [not_ne_iff.mp (hmin j (Finset.mem_range.mp hj)),zero_mul]
  have htpos : 0 < t := ht₀
  rw [hzt,hf,Finset.sum_range_succ,hzero,zero_add,zero_sub,norm_neg,norm_mul,
    norm_pow,Complex.norm_real,Real.norm_eq_abs,abs_of_pos htpos,mul_pow,pow_right_comm,
    pow_succ (t ^ r) k] at hineq
  exact (not_lt_of_ge hineq) (by
    rw [← mul_assoc, mul_right_comm _ ((t ^ r) ^ k)]
    exact mul_lt_mul_of_pos_right hlt (by positivity))

/-- The open sector of radius ε and half-angle aπ/2. -/
def sector (a ε : ℝ) : Set ℂ :=
  {z | z ≠ 0 ∧ ‖z‖ < ε ∧ |z.arg| < a * (π / 2)}

/-- The power substitution maps the entire closed half-plane inside
the sector and covers a positive interval approaching zero. -/
theorem sector_chart {a ε : ℝ} (r : ℕ) (ha : 0 < a) (ha' : a ≤ 2) (hε : 0 < ε) :
    ∃ (R : ℝ) (w : ℂ → ℂ), 0 < R ∧
      (∀ z : ℂ, 0 ≤ z.re → w z ∈ sector a ε) ∧
      (∀ z : ℂ, 0 ≤ z.re → DifferentiableAt ℂ w z) ∧
      (∀ z : ℂ, 0 ≤ z.re → ‖w z‖ ^ r * ‖(R : ℂ) + z‖ ^ (a * r) = 1) ∧
      ∀ᶠ t : ℝ in 𝓝[>] (0 : ℝ), ∃ z : ℂ, 0 ≤ z.re ∧ w z = t := by
  obtain ⟨R,hR,hsmall⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    ((tendsto_rpow_neg_atTop ha).eventually (gt_mem_nhds hε))).exists
  let w (z : ℂ) := ((R : ℂ) + z) ^ ((-a : ℝ) : ℂ)
  have hshift (z : ℂ) (hz : 0 ≤ z.re) : 0 < ((R : ℂ) + z).re := by
    simpa using add_pos_of_pos_of_nonneg hR hz
  have hnorm (z : ℂ) (hz : 0 ≤ z.re) : R ≤ ‖(R : ℂ) + z‖ :=
    le_trans (by simpa using le_add_of_nonneg_right (a := R) hz) (Complex.re_le_norm _)
  have hsector (z : ℂ) (hz : 0 ≤ z.re) : w z ∈ sector a ε := by
    have hp := hR.trans_le (hnorm z hz)
    have hang := Complex.abs_arg_lt_pi_div_two_iff.mpr (Or.inl (hshift z hz))
    have him : |(Complex.log ((R : ℂ) + z) * ((-a : ℝ) : ℂ)).im| < a * (π / 2) := by
      simp only [Complex.mul_im,Complex.ofReal_im,mul_zero,zero_add,
        Complex.log_im,Complex.ofReal_re,abs_mul,abs_neg,abs_of_pos ha]
      rw [mul_comm]
      exact mul_lt_mul_of_pos_left hang ha
    have hπ := him.trans_le (show a * (π / 2) ≤ π by nlinarith [pi_pos])
    refine ⟨norm_pos_iff.mp ?_,?_,?_⟩
    · unfold w
      rw [Complex.norm_cpow_real]
      exact rpow_pos_of_pos hp _
    · unfold w
      rw [Complex.norm_cpow_real]
      exact (rpow_le_rpow_of_nonpos hR (hnorm z hz) (neg_nonpos.mpr ha.le)).trans_lt hsmall
    · unfold w
      rw [Complex.cpow_def_of_ne_zero (norm_pos_iff.mp hp),← Complex.log_im,
        Complex.log_exp (neg_lt_of_abs_lt hπ) (lt_of_abs_lt hπ).le]
      exact him
  refine ⟨R,w,hR,hsector,?_,?_,?_⟩
  · intro z hz
    exact (differentiableAt_const _ |>.add differentiableAt_id).cpow_const
      (Or.inl (hshift z hz))
  · intro z hz
    have hp := hR.trans_le (hnorm z hz)
    unfold w
    rw [Complex.norm_cpow_real,← rpow_mul_natCast hp.le,← rpow_add hp]
    simp
  · filter_upwards [self_mem_nhdsWithin,
      (gt_mem_nhds (rpow_pos_of_pos hR (-a)) : Iio (R ^ (-a)) ∈ 𝓝 (0 : ℝ)) |>.filter_mono
        nhdsWithin_le_nhds] with t ht hs
    have ht' : 0 < t := ht
    have hle : R ≤ t ^ (-a)⁻¹ := by
      rw [← rpow_le_rpow_iff_of_neg (rpow_pos_of_pos ht' _) hR (neg_lt_zero.mpr ha),
        rpow_inv_rpow ht'.le (neg_lt_zero.mpr ha).ne]
      exact le_of_lt hs
    refine ⟨((t ^ (-a)⁻¹ : ℝ) : ℂ) - R,by simpa using sub_nonneg.mpr hle,?_⟩
    unfold w
    rw [add_sub_cancel,← Complex.ofReal_cpow (rpow_pos_of_pos ht' _).le,
      rpow_inv_rpow ht'.le (neg_lt_zero.mpr ha).ne]

/-- The chart and its positive interval are independent of any transverse parameter. -/
theorem chart_diffContOnCl {f w : ℂ → ℂ}
    (hw : ∀ z : ℂ, 0 ≤ z.re → DifferentiableAt ℂ w z)
    (hf : ∀ z : ℂ, 0 ≤ z.re → DifferentiableAt ℂ f (w z)) :
    DiffContOnCl ℂ (f ∘ w) {z : ℂ | 0 < z.re} := by
  have hd (z : ℂ) (hz : 0 ≤ z.re) := (hf z hz).comp z (hw z hz)
  refine ⟨fun z hz ↦ (hd z (le_of_lt hz)).differentiableWithinAt, ?_⟩
  rw [Complex.closure_setOfPred_lt_re]
  exact fun z hz ↦ (hd z hz).continuousAt.continuousWithinAt

/-- Convert a sector estimate into the scalar half-plane expansion. -/
theorem of_sector {f : ℂ → ℂ} {a ε C A : ℝ} {r : ℕ} {coeff : ℕ → ℂ}
    (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (hb : 1 < a * r)
    (hε : 0 < ε) (hC : 0 ≤ C) (hA : 0 < A)
    (hf : ∀ t ∈ sector a ε, DifferentiableAt ℂ f t)
    (he : ∀ t ∈ sector a ε, ∀ k : ℕ,
      ‖f t - ∑ j ∈ Finset.range k, coeff j * t ^ j‖ ^ r ≤
        C * A ^ k * k.factorial * (‖t‖ ^ r) ^ k) : Expansion f := by
  obtain ⟨R,w,hR,hs,hd,hw,hcov⟩ := sector_chart r ha ha' hε
  exact ⟨w,coeff,r,C,A,a*r,R,hr,hC,hA,hb,hR,
    chart_diffContOnCl hd (fun z hz ↦ hf _ (hs z hz)), hw, hcov, fun z hz ↦ he _ (hs z hz)⟩

end UnivariateML.FlatExpansion
