module

public import Asymptotics.Families.SkewTSymQuotient
public import Asymptotics.Families.SkewTSymMeanBound
public import Asymptotics.Families.SkewTSymTaylor

set_option linter.style.header false

/-! # Empirical-process envelope of the skew-t difference quotient

On a sufficiently small closed half-ball, the slopes vary at most as
the square root of parameter distance times a polynomial in the data.
This exponent leaves a positive margin in dimension four at moment ten.

## Deviations

The observations have standard normal law and the fitted model uses
finite slants near zero. Taylor control is needed only at depth zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (N V domain ell truth)
open Supp3STDirectLip (axis coordinate_bound)
open SkewStudentNormalCDF (shapeScore)
local notation "p₀" => Singular.SkewNormal.truth
noncomputable section

open scoped NNReal ENNReal
open Supp3STDirectLip (localRadius)
open Singular.SkewNormal (direct_truth_mem)
local notation "μ₀" => gaussianReal 0 1
local notation "P₀" => truth p₀

theorem polynomial_ten (C : ℝ) (k : ℕ) :
    MemLp (fun x : ℝ ↦ C * (1 + x ^ 2) ^ k) 10 μ₀ := by
  have h : MemLp (fun x : ℝ ↦ (1 + x ^ 2) ^ k) 10 μ₀ := by
    apply (integrable_norm_rpow_iff (p := (10 : ℝ≥0∞)) (by fun_prop)
      (by norm_num) (by simp)).mp
    norm_num only [ENNReal.toReal_ofNat, Real.rpow_natCast, Real.rpow_ofNat]
    have hz : MemLp (fun x : ℝ ↦ x) (((2 * (k * 10) : ℕ)) : ℝ≥0∞) μ₀ := by
      simpa using! (memLp_id_gaussianReal ((2 * (k * 10) : ℕ) : ℝ≥0) (μ := 0) (v := 1))
    have hi := ((memLp_const (1 : ℝ)).add hz.abs).integrable_norm_pow'
    refine hi.mono' (by fun_prop) (ae_of_all _ fun x ↦ ?_)
    change ‖‖(1 + x ^ 2) ^ k‖ ^ 10‖ ≤ ‖1 + |x|‖ ^ (2 * (k * 10))
    rw [Real.norm_of_nonneg (by positivity), Real.norm_of_nonneg (by positivity),
      Real.norm_of_nonneg (by positivity), ← pow_mul, pow_mul (1 + |x|) 2]
    apply pow_le_pow_left₀ (by positivity)
    nlinarith [abs_nonneg x, sq_abs x]
  exact h.const_mul _

private theorem line_slope_diff (q : V) (x : ℝ) {R M : ℝ}
    (h : ∀ t ∈ Icc (0 : ℝ) R,
      |ell x (line q t) - ell x (base q) -
        t * shapeScore (q 2) (SkewNormalInterior.z x (nuisance q))| ≤ M * t ^ 2)
    {t : ℝ} (ht : t ∈ Icc (0 : ℝ) R) :
    |slope (line q t) x - slope (line q 0) x| ≤ M * t := by
  rcases ht.1.eq_or_lt with h₀|h₀
  · simp [← h₀]
  have h₁ := slope_identity (line q t) x
  rw [line_three, base_line] at h₁
  have h₂ : slope (line q 0) x = shapeScore (q 2) (SkewNormalInterior.z x (nuisance q)) := by
    rw [slope, ite_eq_left (line_three q 0), nuis_line]
    simp [line, base, truth, nuisance]
  have h₃ := h _ ht
  rw [← h₁, ← h₂, ← mul_sub, abs_mul, abs_of_pos h₀,
    show M * t ^ 2 = t * (M * t) by ring] at h₃
  exact le_of_mul_le_mul_left h₃ h₀

private theorem line_slope_bound (q : V) (x : ℝ) {R L M : ℝ}
    (hr : 0 < R) (hr' : R ≤ 1) (hm : 0 ≤ M)
    (hl : ∀ t ∈ Icc (0 : ℝ) R, |ell x (line q t) - ell x (base q)| ≤ L * t)
    (hd : ∀ t ∈ Icc (0 : ℝ) R, |slope (line q t) x - slope (line q 0) x| ≤ M * t)
    (hq : q 3 ∈ Icc (0 : ℝ) R) : |slope q x| ≤ L + 2 * M := by
  have he := slope_identity (line q R) x
  rw [line_three, base_line] at he
  have h := hl R ⟨hr.le, le_rfl⟩
  rw [← he, abs_mul, abs_of_pos hr, mul_comm L] at h
  have hn := le_of_mul_le_mul_left h hr
  have h₁ := hd (q 3) hq
  rw [line_self] at h₁
  have h₂ := hd R ⟨hr.le, le_rfl⟩
  have h₃ := abs_sub_le (slope q x) (slope (line q 0) x) (slope (line q R) x)
  rw [abs_sub_comm (slope (line q 0) x)] at h₃
  have h₄ := abs_sub_le (slope q x) (slope (line q R) x) 0
  rw [sub_zero, sub_zero] at h₄
  linarith only [hn, h₁, h₂, h₃, h₄, mul_le_of_le_one_right hm hr',
    mul_le_of_le_one_right hm (hq.2.trans hr')]

private theorem weighted_diff (q r : V) (x : ℝ) {B D : ℝ}
    (h : |ell x q - ell x r| ≤ B * D)
    (hb : |ell x (base q) - ell x (base r)| ≤ B * D) :
    |q 3 * slope q x - r 3 * slope r x| ≤ 2 * B * D := by
  rw [slope_identity, slope_identity, sub_sub_sub_comm]
  exact ((abs_sub _ _).trans (add_le_add h hb)).trans_eq (by ring)

theorem slope_holder :
    ∃ ρ > 0, ∃ B : ℝ → ℝ, Measurable B ∧ (∀ x, 0 ≤ B x) ∧ MemLp B 10 μ₀ ∧
    (∀ q ∈ Metric.closedBall P₀ ρ ∩ domain, MemLp (slope q) 10 μ₀) ∧
    (∀ q ∈ Metric.closedBall P₀ ρ ∩ domain, ∀ r ∈ Metric.closedBall P₀ ρ ∩ domain,
      ∀ x, |slope q x - slope r x| ≤ B x * √(dist q r)) := by
  obtain ⟨C, hc, k, δ, hδ, ht⟩ := reciprocal_taylor
  obtain ⟨D, hd, hL⟩ := direct_lip
  let R := min δ (localRadius p₀ / 2)
  have hR : 0 < R := lt_min hδ (half_pos (Supp3STDirectLip.radius_pos direct_truth_mem))
  have hsmall : R ≤ localRadius p₀ / 2 := min_le_right _ _
  have hR1 : R ≤ 1 := hsmall.trans (by norm_num [localRadius, Singular.SkewNormal.truth])
  have hδ' : R ≤ δ := min_le_left _ _
  let ρ := R ^ 2 / 2
  have hρ : 0 < ρ := by unfold ρ; positivity
  have hρ' : ρ ≤ R := by unfold ρ; nlinarith
  let K := Metric.closedBall P₀ ρ ∩ domain
  let L (x : ℝ) := D * (1 + x ^ 2) ^ 13
  let M (x : ℝ) := C * (1 + x ^ 2) ^ k
  let B (x : ℝ) := L x + 2 * M x
  have hl (x : ℝ) : 0 ≤ L x := by unfold L; positivity
  have hm (x : ℝ) : 0 ≤ M x := by unfold M; positivity
  have hb (x : ℝ) : 0 ≤ B x := by unfold B; positivity [hl x, hm x]
  have hB : MemLp B 10 μ₀ := (polynomial_ten D 13).add ((polynomial_ten C k).const_mul 2)
  have hbL (x) : L x ≤ B x := by unfold B; linarith [hm x]
  have hbM (x) : M x ≤ B x := by unfold B; linarith [hm x, hl x]
  have h3 (q) (hq : q ∈ K) : q 3 ∈ Icc (0 : ℝ) R := by
    refine ⟨hq.2.2.1, ?_⟩
    have hh := (coordinate_bound q P₀ 3).trans
      ((dist_eq_norm q P₀).ge.trans (Metric.mem_closedBall.mp hq.1))
    change |q 3 - 0| ≤ ρ at hh
    rw [sub_zero] at hh
    exact (le_abs_self _).trans (hh.trans hρ')
  have hi (q) (hq : q ∈ K) (t) (h : t ∈ Icc (0 : ℝ) R) :
      line q t ∈ Metric.closedBall P₀ (localRadius p₀) ∩ domain := by
    have hs : dist (base q) P₀ ≤ R := by
      have hh : base P₀ = P₀ := by
        simp [truth, base, nuisance]
      exact (show dist (base q) P₀ ≤ dist q P₀ by
        simpa only [hh] using base_dist q P₀).trans ((Metric.mem_closedBall.mp hq.1).trans hρ')
    have hn : line q t ∈ Metric.closedBall P₀ (localRadius p₀) := by
      rw [Metric.mem_closedBall]
      refine (dist_triangle _ (base q) _).trans ?_
      rw [line_base_dist q h.1]
      linarith [h.2]
    exact ⟨hn, Supp3STDirectLip.local_feasible direct_truth_mem hn
      (by rw [line_three]; exact h.1)⟩
  have lip (x : ℝ) (q r) (hq : q ∈ K) (hr : r ∈ K)
      (t s) (ht : t ∈ Icc (0 : ℝ) R) (hs : s ∈ Icc (0 : ℝ) R) :
      |ell x (line q t) - ell x (line r s)| ≤ L x * dist (line q t) (line r s) := by
    rw [dist_eq_norm]
    exact hL _ _ _ (hi q hq t ht).1 (hi r hr s hs).1 (hi q hq t ht).2 (hi r hr s hs).2
  have h₀ : (0 : ℝ) ∈ Icc (0 : ℝ) R := ⟨le_rfl, hR.le⟩
  have hv (q) (hq : q ∈ K) (x) (t) (h : t ∈ Icc (0 : ℝ) R) :
      |slope (line q t) x - slope (line q 0) x| ≤ M x * t := by
    have hn : nuisance q ∈ Metric.closedBall p₀ δ := Metric.mem_closedBall.mpr
      ((nuis_dist q P₀).trans ((Metric.mem_closedBall.mp hq.1).trans (hρ'.trans hδ')))
    exact line_slope_diff q x (fun a ha ↦ ht _ hn a ⟨ha.1, ha.2.trans hδ'⟩ x) h
  have hu (q) (hq : q ∈ K) (x) : |slope q x| ≤ B x := by
    refine line_slope_bound q x hR hR1 (hm x) ?_ (hv q hq x) (h3 q hq)
    intro t h
    have hh := lip x q q hq hq t 0 h h₀
    rw [show line q 0 = base q by simp [line], line_base_dist q h.1] at hh
    exact hh
  refine ⟨ρ, hρ, fun x ↦ 6 * B x, by unfold B L M; fun_prop,
    fun x ↦ mul_nonneg (by norm_num) (hb x), hB.const_mul 6, ?_, ?_⟩
  · intro q hq
    exact hB.mono' (slope_measurable q).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact hu q hq x)
  intro q hq r hr x
  by_cases he : q = r
  · simp [he]
  let d := dist q r
  have hp : 0 < d := dist_pos.mpr he
  have hroot : √d ∈ Icc (0 : ℝ) R := by
    refine ⟨sqrt_nonneg _, sqrt_le_iff.mpr ⟨hR.le, (dist_triangle q P₀ r).trans ?_⟩⟩
    rw [dist_comm P₀ r]
    exact (add_le_add (Metric.mem_closedBall.mp hq.1) (Metric.mem_closedBall.mp hr.1)).trans_eq
      (by unfold ρ; ring)
  have hqr (t s) (ht : t ∈ Icc (0 : ℝ) R) (hs : s ∈ Icc (0 : ℝ) R)
      (hle : dist (line q t) (line r s) ≤ d) :
      |t * slope (line q t) x - s * slope (line r s) x| ≤ 2 * B x * d := by
    have h₁ := (lip x q r hq hr t s ht hs).trans
      (mul_le_mul (hbL x) hle dist_nonneg (hb x))
    have h₂ := (lip x q r hq hr 0 0 h₀ h₀).trans
      (mul_le_mul (hbL x) (line_dist q r 0) dist_nonneg (hb x))
    simp only [line, zero_smul, add_zero] at h₂
    have h := weighted_diff _ _ x h₁ (by rw [base_line, base_line]; exact h₂)
    rwa [line_three, line_three] at h
  have hh := quotient_holder (f := fun t ↦ slope (line q t) x)
    (g := fun t ↦ slope (line r t) x) (t := q 3) (s := r 3) (hb x) hp
    ((coordinate_bound q r 3).trans (dist_eq_norm _ _).ge)
    (by rw [line_self]; exact hu q hq x) (by rw [line_self]; exact hu r hr x)
    (hqr _ _ (h3 q hq) (h3 r hr) (by rw [line_self, line_self]))
    (hqr _ _ hroot hroot (line_dist _ _ _))
    ((hv q hq x _ (h3 q hq)).trans (mul_le_mul_of_nonneg_right (hbM x) (h3 q hq).1))
    ((hv r hr x _ (h3 r hr)).trans (mul_le_mul_of_nonneg_right (hbM x) (h3 r hr).1))
    ((hv q hq x _ hroot).trans (mul_le_mul_of_nonneg_right (hbM x) hroot.1))
    ((hv r hr x _ hroot).trans (mul_le_mul_of_nonneg_right (hbM x) hroot.1))
  rwa [line_self, line_self] at hh

end
end Asymptotics.SkewTSym
end
