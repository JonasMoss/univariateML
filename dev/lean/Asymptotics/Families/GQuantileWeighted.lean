module

public import Asymptotics.Families.GQuantileDerivatives
import all Asymptotics.Families.GQuantileDerivatives
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket

/-!
# Integrable score and Hessian bounds for location-scale families

A polynomial bound on the weighted first and second derivatives of the
standardized log density suffices. After multiplying the local envelope
by the true density, all terms have an integrable power bound with
exponent `2m - r`, where `r` is the power in the density tail bound.

## Deviations

The density can be given up to a constant. Its use here is solely to
transfer integrability from Lebesgue measure to the true law.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real
open Asymptotics.GQuantileWald Asymptotics.GQuantileDerivatives
open scoped Matrix Topology

namespace Asymptotics.GQuantileWeighted

noncomputable section

def Weighted (f : ℝ → ℝ) (A : ℝ) (m : ℕ) : Prop :=
  ∀ z : ℝ, |deriv f z| ≤ A * (1 + |z|) ^ m ∧ |z * deriv f z| ≤ A * (1 + |z|) ^ m ∧
    |deriv (deriv f) z| ≤ A * (1 + |z|) ^ m ∧
    |z * deriv (deriv f) z| ≤ A * (1 + |z|) ^ m ∧
    |z ^ 2 * deriv (deriv f) z| ≤ A * (1 + |z|) ^ m

variable {ν : Measure ℝ} {f : ℝ → ℝ} {p q : V} {M C r A : ℝ} {m : ℕ}

private theorem norm_le_sum (v : V) : ‖v‖ ≤ |v 0| + |v 1| := by
  apply le_of_sq_le_sq _ (by positivity)
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_two, Real.norm_eq_abs, Real.norm_eq_abs]
  nlinarith [mul_nonneg (abs_nonneg (v 0)) (abs_nonneg (v 1))]

private theorem mnorm (x : ℝ) {B : ℝ} (hb : 0 ≤ B)
    (h : ∀ i j, |curvature f x q i j| ≤ B) : ‖H f x q‖ ≤ 4 * B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hi (i : Fin 2) : |H f x q v i| ≤ 2 * B * ‖v‖ := by
    have aux (j : Fin 2) : |curvature f x q i j * v j| ≤ B * ‖v‖ := by
      rw [abs_mul]
      exact mul_le_mul (h i j) (by simpa using PiLp.norm_apply_le v j)
        (abs_nonneg _) hb
    rw [H_apply]
    linarith [aux 0, aux 1, abs_add_le (curvature f x q i 0 * v 0)
      (curvature f x q i 1 * v 1)]
  linarith [norm_le_sum (H f x q v), hi 0, hi 1]

private def Chart (M : ℝ) (q : V) :=
  0 < q 1 ∧ |q 0| ≤ M ∧ q 1 ≤ M ∧ (q 1)⁻¹ ≤ M

private theorem chart (hp : p ∈ D) :
    ∃ M : ℝ, 1 ≤ M ∧ ∃ ρ > 0, ∀ q ∈ Metric.closedBall p ρ, Chart M q := by
  have hs : 0 < p 1 := hp
  let M := 1 + |p 0| + p 1 + (p 1)⁻¹
  have hm : 1 ≤ M := by unfold M; linarith [abs_nonneg (p 0), inv_pos.mpr hs]
  have h : ∀ᶠ q in 𝓝 p, Chart M q := by
    have ht (i : Fin 2) : ContinuousAt (fun q : V ↦ q i) p := by fun_prop
    filter_upwards [(ht 1).eventually (lt_mem_nhds hs),
      (ht 0).abs.eventually (gt_mem_nhds (show |p 0| < M by
        unfold M; linarith [inv_pos.mpr hs])),
      (ht 1).eventually (gt_mem_nhds (show p 1 < M by
        unfold M; linarith [abs_nonneg (p 0), inv_pos.mpr hs])),
      ((ht 1).inv₀ hs.ne').eventually (gt_mem_nhds (show (p 1)⁻¹ < M by
        unfold M; linarith [abs_nonneg (p 0)]))] with q h1 h2 h3 h4
    exact ⟨h1,le_of_lt h2,le_of_lt h3,le_of_lt h4⟩
  obtain ⟨ρ,hρ,hsu⟩ := Metric.nhds_basis_closedBall.mem_iff.mp h
  exact ⟨M,hm,ρ,hρ,fun _ hq ↦ hsu hq⟩

private theorem chart_y (hm : 1 ≤ M) (hq : Chart M q) (x : ℝ) :
    1 + |y x q| ≤ (1 + M + M ^ 2) * (1 + |x|) ∧
    1 + |x| ≤ (1 + M) * (1 + |y x q|) := by
  have hs := hq.1
  have hm0 : 0 ≤ M := by linarith
  constructor
  · have hu : |x - q 0| ≤ |x| + M :=
      (abs_sub _ _).trans (add_le_add le_rfl hq.2.1)
    rw [y, div_eq_mul_inv, abs_mul, abs_of_pos (inv_pos.mpr hs)]
    nlinarith [mul_le_mul hu hq.2.2.2 (inv_pos.mpr hs).le (by positivity),
      abs_nonneg x, mul_nonneg (sq_nonneg M) (abs_nonneg x)]
  · have hu : |x| ≤ |y x q| * q 1 + |q 0| := by
      have e : x = y x q * q 1 + q 0 := by rw [y,div_mul_cancel₀ _ hs.ne']; ring
      conv_lhs => rw [e]
      refine (abs_add_le _ _).trans ?_
      rw [abs_mul,abs_of_pos hs]
    nlinarith [hq.2.1, mul_le_mul_of_nonneg_left hq.2.2.1 (abs_nonneg (y x q)),
      abs_nonneg (y x q)]

private theorem norm_bounds (hm : 1 ≤ M) (hq : Chart M q) {x B : ℝ}
    (hb : 1 ≤ B) (hw : Weighted f A m) (h : A * (1 + |y x q|) ^ m ≤ B) :
    ‖gradient f x q‖ ≤ 3 * B * M ∧ ‖H f x q‖ ≤ 4 * (4 * B * M ^ 2) := by
  have hs := hq.1
  have hm0 : 0 ≤ M := by linarith
  have hb0 : 0 ≤ B := by linarith
  let z := y x q
  let a := deriv f z
  let b := deriv (deriv f) z
  obtain ⟨h1,h2,h3,h4,h5⟩ := hw z
  have ha : |a| ≤ B := h1.trans h
  have hza : |z*a| ≤ B := h2.trans h
  have hbb : |b| ≤ B := h3.trans h
  have hzb : |z*b| ≤ B := h4.trans h
  have hzzb : |z ^ 2*b| ≤ B := h5.trans h
  constructor
  · have ha0 : |-a / q 1| ≤ B * M := by
      rw [div_eq_mul_inv, abs_mul, abs_neg, abs_of_pos (inv_pos.mpr hs)]
      exact mul_le_mul ha hq.2.2.2 (inv_pos.mpr hs).le hb0
    have ha1 : |-(1 + z*a) / q 1| ≤ 2 * B * M := by
      rw [div_eq_mul_inv, abs_mul, abs_neg, abs_of_pos (inv_pos.mpr hs)]
      apply mul_le_mul _ hq.2.2.2 (inv_pos.mpr hs).le (by positivity)
      linarith [abs_add_le 1 (z*a), abs_one (α := ℝ)]
    refine (norm_le_sum _).trans ?_
    change |-a / q 1| + |-(1 + z*a) / q 1| ≤ _
    linarith
  · apply mnorm x (by positivity)
    have aux (c : ℝ) (hc : |c| ≤ 4 * B) : |c / (q 1) ^ 2| ≤ 4 * B * M ^ 2 := by
      rw [div_eq_mul_inv, abs_mul, abs_of_pos (inv_pos.mpr (sq_pos_of_pos hs)), ← inv_pow]
      exact mul_le_mul hc (pow_le_pow_left₀ (inv_pos.mpr hs).le hq.2.2.2 _)
        (sq_nonneg _) (by positivity)
    have e0 := aux b (by linarith)
    have e1 := aux (a + z*b) (by linarith [abs_add_le a (z*b)])
    have e2 := aux (1 + 2*z*a + z ^ 2*b) (by
      rw [mul_assoc]
      have ht : |2 * (z*a)| ≤ 2 * B := by
        rw [abs_mul,abs_of_pos (by norm_num : (0 : ℝ) < 2)]
        linarith
      linarith [abs_add_le (1 + 2*(z*a)) (z ^ 2*b), abs_add_le 1 (2*(z*a)),
        abs_one (α := ℝ)])
    intro i j
    fin_cases i <;> fin_cases j
    · exact e0
    · exact e1
    · exact e1
    · exact e2

private theorem exp_bound (hm : 1 ≤ M) (hq : Chart M q) (ht : Tail f C r) (x : ℝ) :
    exp (L f x q) ≤ exp C * (2*(1+M)) ^ r * M / (1 + |x|) ^ r := by
  have hm0 : 0 ≤ M := by linarith
  have hr := zero_lt_one.trans ht.order
  let z := y x q
  let w := max 1 |z|
  have hw : 0 < w := zero_lt_one.trans_le (le_max_left _ _)
  have ha : exp (f z) * w ^ r ≤ exp C := by
    rw [Real.rpow_def_of_pos hw, ← exp_add, exp_le_exp]
    rcases le_total |z| 1 with h|h
    · simp [w, max_eq_left h, ht.bound z]
    · rw [show w = |z| from max_eq_right h]
      linarith [ht.decay z (abs_pos.mp (zero_lt_one.trans_le h))]
  have hy : 1 + |x| ≤ 2*(1+M) * w := by
    refine (chart_y hm hq x).2.trans ?_
    change (1 + M) * (1 + |z|) ≤ _
    rw [mul_comm 2,mul_assoc]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    linarith [show 1 ≤ w from le_max_left _ _, show |z| ≤ w from le_max_right _ _]
  apply (le_div_iff₀ (by positivity)).mpr
  rw [L, exp_sub, exp_log hq.1, div_eq_mul_inv]
  calc
    _ ≤ exp (f z) * M * ((2*(1+M) * w) ^ r) := by
      apply mul_le_mul _ (rpow_le_rpow (by positivity) hy hr.le)
        (by positivity) (by positivity)
      exact mul_le_mul_of_nonneg_left hq.2.2.2 (exp_pos _).le
    _ = (exp (f z) * w ^ r) * (2*(1+M)) ^ r * M := by
      rw [Real.mul_rpow (by positivity) hw.le]; ring
    _ ≤ _ := by gcongr

private theorem weight_le {T K M : ℝ} (ht : 1 ≤ T) (hk : 1 ≤ K) (hm : 1 ≤ M)
    {h g : ℝ} (hg0 : 0 ≤ g) (hg : g ≤ 3 * (K * T) * M)
    (hh : h ≤ 4 * (4 * (K * T) * M ^ 2)) :
    1 + g ^ 2 + h ≤ (1 + 9*K ^ 2*M ^ 2 + 16*K*M ^ 2)*T ^ 2 := by
  have ht' : T ≤ T ^ 2 := by nlinarith
  have hk0 : 0 ≤ K := by linarith
  nlinarith only [pow_le_pow_left₀ hg0 hg 2,
    hh, mul_le_mul_of_nonneg_left ht' (show 0 ≤ K*M ^ 2 by positivity), ht', ht]

private theorem envelope_le {a b h g t u Z : ℝ} (hz : 0 < Z) (_hg : 0 ≤ g)
    (hh : 0 ≤ h) (hu : 1 + g ^ 2 + h ≤ u * t ^ 2) (ha : exp a ≤ Z) (hb : exp b ≤ Z) :
    exp a * (h + exp (b - a) * (1 + g ^ 2 + h)) ≤ 2 * Z * (u * t ^ 2) := by
  have h1 : h ≤ u * t ^ 2 := by nlinarith
  have he : exp a * (h + exp (b - a) * (1 + g ^ 2 + h)) =
      exp a * h + exp b * (1 + g ^ 2 + h) := by
    rw [exp_sub]; field_simp
  rw [he, two_mul, add_mul]
  exact add_le_add (mul_le_mul ha h1 hh hz.le) (mul_le_mul hb hu (by positivity) hz.le)

theorem dominated (hp : p ∈ D) (ht : Tail f C r) (hw : Weighted f A m)
    (hr : 2 * (m : ℝ) + 1 < r)
    (hd : ∀ w : ℝ → ℝ, Continuous w → Integrable (fun x ↦ exp (L f x p) * w x) →
      Integrable w ν) : Dominated ν f p := by
  obtain ⟨M,hm,ρ,hρ,hq⟩ := chart hp
  have hm0 : 0 ≤ M := by linarith
  let K := (1+|A|)*(1+M+M ^ 2) ^ m
  have hk : 1 ≤ K := one_le_mul_of_one_le_of_one_le (by simp)
    (one_le_pow₀ (by nlinarith))
  let Z := exp C * (2*(1+M)) ^ r * M
  have hz : 0 < Z := by
    unfold Z
    have : 0 < M := by linarith
    positivity
  let u := 1 + 9*K ^ 2*M ^ 2 + 16*K*M ^ 2
  let W := fun x : ℝ ↦ 2 * Z * u * (1 + |x|) ^ (-(r - 2*m)) / exp (L f x p)
  refine ⟨ρ,hρ,fun _ h ↦ (hq _ h).1,W,hd W ?_ ?_,?_⟩
  · have hc : Continuous (fun x ↦ L f x p) :=
      (ht.cont.comp ((continuous_id.sub continuous_const).div_const _)).sub continuous_const
    exact (show Continuous (fun x : ℝ ↦ 2 * Z * u * (1 + |x|) ^ (-(r - 2*m))) by
      exact continuous_const.mul ((continuous_const.add continuous_id.abs).rpow_const
        (fun _ ↦ Or.inl (by dsimp; positivity)))).div hc.rexp (fun _ ↦ (exp_pos _).ne')
  · have hi : Integrable (fun x : ℝ ↦ (1 + ‖x‖) ^ (-(r - 2*m))) :=
      integrable_one_add_norm (by simp; linarith)
    refine (hi.const_mul (2*Z*u)).congr (ae_of_all _ fun x ↦ ?_)
    simp [W,mul_div_cancel₀, (exp_pos _).ne']
  intro x q hq'
  have hB := hq q hq'
  have ht1 : 1 ≤ (1 + |x|) ^ m := one_le_pow₀ (by simp)
  have h' : A * (1 + |y x q|) ^ m ≤ K * (1 + |x|) ^ m := by
    unfold K
    rw [mul_assoc, ← mul_pow]
    exact mul_le_mul (by linarith [le_abs_self A])
      (pow_le_pow_left₀ (by positivity) (chart_y hm hB x).1 m) (by positivity) (by positivity)
  obtain ⟨hg,hh⟩ := norm_bounds hm hB (one_le_mul_of_one_le_of_one_le hk ht1) hw h'
  apply (le_div_iff₀' (exp_pos _)).mpr
  apply (envelope_le (by positivity) (norm_nonneg _) (norm_nonneg _)
    (weight_le ht1 hk hm (norm_nonneg _) hg hh)
    (exp_bound hm (hq p (Metric.mem_closedBall_self hρ.le)) ht x)
    (exp_bound hm hB ht x)).trans
  change 2 * (Z / (1 + |x|) ^ r) * (u * ((1 + |x|) ^ m) ^ 2) ≤ _
  have hx : 0 < 1 + |x| := by positivity
  rw [show -(r - 2*(m : ℝ)) = ((m*2 : ℕ) : ℝ) - r by push_cast; ring,
    Real.rpow_sub hx,Real.rpow_natCast, pow_mul]
  exact le_of_eq (by ring)

variable [IsProbabilityMeasure ν] [Measure.IsOpenPosMeasure ν]

theorem local_data (hp : p ∈ D) (hl : Law f p ν) (hf : ContDiff ℝ 2 f)
    (ht : Tail f C r) (hw : Weighted f A m) (hr : 2 * (m : ℝ) + 1 < r)
    (hd : ∀ w : ℝ → ℝ, Continuous w → Integrable (fun x ↦ exp (L f x p) * w x) →
      Integrable w ν) :
    Nonempty (LocalLikelihood (ν := ν) (interior p hp) (L f) (gradient f) (H f)) ∧
    ScoreMoments ν (fun x ↦ gradient f x p) (information f ν p) ∧
    (∫ x, H f x p ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (information f ν p) :=
  GQuantileDerivatives.local_data (fun _ hg h ↦ Measure.eq_of_ae_eq h hg continuous_const)
    hp hl hf ht (dominated hp ht hw hr hd)

/-- Joint location and scale limit for a fixed standardized shape. -/
theorem efficient {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ D) (hl : Law f p ν) (hf : ContDiff ℝ 2 f)
    (ht : Tail f C r) (hw : Weighted f A m) (hr : 2 * (m : ℝ) + 1 < r)
    (hd : ∀ w : ℝ → ℝ, Continuous w → Integrable (fun x ↦ exp (L f x p) * w x) →
      Integrable w ν) (sample : IIDSample P ν) (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L f) D est) :
    Consistent P est.estimate p ∧ Efficient P est.estimate p (information f ν p) := by
  have hc := GQuantileWald.consistent ht hl hp sample est hm
  obtain ⟨⟨loc⟩,mom,mean⟩ := local_data hp hl hf ht hw hr hd
  exact ⟨hc,(loc.efficient (sample := sample) est mom.posDef mean mom.measurable_score
    mom.square_integrable mom.centered mom.variance hc hm.tendsto_failure_isMaxOn).2⟩

end
end Asymptotics.GQuantileWeighted
end
