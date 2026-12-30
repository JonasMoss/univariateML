module

public import Asymptotics.Families.GandhZeroLaw

/-!
# Comparison with the unconstrained quadratic oracle

The negative empirical contrast of the maximizing estimate is clipped
above at its quadratic value and that of the oracle is clipped below.
This preserves comparison and converts the one-sided bounds into
absolute errors for the local law.

## Deviations

The comparison applies on a deterministic event. The trial point is
shown feasible using its root-n bound alone.
-/

@[expose] public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GandhZeroModel Asymptotics.GandhZeroScore
open Asymptotics.GandhZeroMoments Asymptotics.GandhZeroDisplacement
open Asymptotics.GandhZeroTaylor Asymptotics.GandhZeroLaw Asymptotics.GandhZeroConsistency

namespace Asymptotics.GandhZeroOracle

noncomputable section

variable {d n : ℕ} {g : ℝ} {p : V}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {e : EuclideanSpace ℝ (Fin d) →L[ℝ] V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def J (g : ℝ) (p : V) (e : E →L[ℝ] V) :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (information g p e)

def curve (e : E →L[ℝ] V) (s : IIDSample P (μ g p)) (n : ℕ) (ω : Ω) (u : E) :=
  ⟪J g p e u, u⟫/2 - ⟪normalizedScore s (score g p e) n ω, u⟫

theorem curve_eq (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) (hn : 0 < n) (ω : Ω) (a : E) :
    curve e s n ω (sqrt (n:ℝ) • a) = -approx g p e (obs s n ω) a := by
  have hs : 0 < sqrt (n:ℝ) := by positivity
  simp only [curve,normalizedScore,map_smul,real_inner_smul_left,real_inner_smul_right]
  rw [← mul_assoc (sqrt (n:ℝ)) (sqrt (n:ℝ))⁻¹,mul_inv_cancel₀ hs.ne',one_mul,
    ← mul_assoc,← pow_two,sq_sqrt (Nat.cast_nonneg n),J,
    quad hg hp he]
  rw [← Fin.sum_univ_eq_sum_range]
  simp only [approx,obs]
  ring

theorem scale_sq (n : ℕ) (a : E) : ‖sqrt (n:ℝ) • a‖^2 = n * ‖a‖^2 := by
  rw [norm_smul,Real.norm_eq_abs,abs_of_nonneg (sqrt_nonneg _),mul_pow,
    sq_sqrt (Nat.cast_nonneg _)]

theorem radii {M ε K : ℝ} (hm : 0 < M) (hε : 0 < ε) (hk : 0 < K) :
    ∃ δ > (0:ℝ), ∃ r > (0:ℝ), ∀ a : E, ‖a‖ < r →
      K * ‖a‖ ≤ 1/2 ∧ M*‖a‖ + 2*δ*K^2 ≤ ε := by
  refine ⟨ε / (4*K^2),by positivity,min ((1/2)/K) ((ε/2)/M),by positivity,?_⟩
  intro a ha
  obtain ⟨h1,h2⟩ := lt_min_iff.mp ha
  have h3 : 2 * (ε / (4*K^2)) * K^2 = ε/2 := by field_simp; norm_num
  constructor
  · linarith [(lt_div_iff₀ hk).mp h1]
  · linarith [(lt_div_iff₀ hm).mp h2]

theorem trial {M ε R : ℝ} (hm : 0 < M) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, 0 < n ∧ ∀ a : E, ‖sqrt (n:ℝ) • a‖ ≤ R →
      ‖a‖ < ε ∧ n * ‖a‖^2 ≤ R^2 ∧ M * R^2 * ‖a‖ ≤ 1 / 8 := by
  have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  let r := min ε ((1/8)/(1+M*R^2))
  have hr : 0 < r := by unfold r; positivity
  filter_upwards [eventually_gt_atTop 0,hsqrt.eventually (eventually_gt_atTop (R / r))]
    with n hn hs
  refine ⟨hn,fun a ha ↦ ?_⟩
  have hb : n * ‖a‖^2 ≤ R^2 := by
    rw [← scale_sq]
    exact pow_le_pow_left₀ (norm_nonneg _) ha _
  have h0 : 0 < sqrt (n:ℝ) := by positivity
  rw [norm_smul,norm_eq_abs,abs_of_pos h0] at ha
  have hh : ‖a‖ < r := lt_of_mul_lt_mul_left (ha.trans_lt ((div_lt_iff₀ hr).mp hs)) h0.le
  obtain ⟨h1,h2⟩ := lt_min_iff.mp hh
  exact ⟨h1,hb,by linarith [(lt_div_iff₀ (by positivity : 0 < 1+M*R^2)).mp h2,norm_nonneg a]⟩

theorem clipped {u v x y ε A B : ℝ} (hε : 0 < ε)
    (hA : 0 ≤ A) (hB : 0 ≤ B) (h1 : x + u ≤ ε * A) (h2 : -(y + v) ≤ ε * B) (h3 : y ≤ x) :
    |min u (-x) - u| ≤ ε*(1+A) ∧ |max v (-y) - v| ≤ ε*(1+B) ∧
      min u (-x) ≤ max v (-y) + ε := by
  rw [abs_of_nonpos (sub_nonpos.mpr (min_le_left _ _)),
    abs_of_nonneg (sub_nonneg.mpr (le_max_left _ _))]
  refine ⟨?_,?_,?_⟩
  · rw [neg_sub,sub_le_comm]
    exact le_min (by linarith [mul_nonneg hε.le hA]) (by linarith)
  · rw [sub_le_iff_le_add]
    exact max_le (by linarith [mul_nonneg hε.le hB]) (by linarith)
  · linarith [min_le_right u (-x),le_max_right v (-y)]

theorem compare_trial (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (s : IIDSample P (μ g p)) (ω : Ω) (hn : 0 < n) (a b : E)
    {δ M ε : ℝ} (hδ : 0 < δ) (hε : 0 < ε)
    (hx : Good g p e (obs s n ω) δ M)
    (h1 : K g p e * ‖a‖ ≤ 1 / 2) (h2 : M*‖a‖ + 2*δ*(K g p e)^2 ≤ ε)
    (h3 : M*‖b‖ + 2*δ*(K g p e)^2 ≤ ε) (hs : safe g p e (obs s n ω) b)
    (ha : p + e a ∈ D)
    (hm : ∀ c : E, p + e c ∈ D → lik g (obs s n ω) (p + e c) ≤ lik g (obs s n ω) (p + e a)) :
    let qa := curve e s n ω (sqrt (n:ℝ) • a)
    let qb := curve e s n ω (sqrt (n:ℝ) • b)
    let ca := min qa (-total g p e (obs s n ω) a)
    let cb := max qb (-total g p e (obs s n ω) b)
    |ca-qa| ≤ ε*(1+‖sqrt (n:ℝ) • a‖^2) ∧ |cb-qb| ≤ ε*(1+‖sqrt (n:ℝ) • b‖^2) ∧
      ca ≤ cb + ε := by
  obtain ⟨ha',hb,hb',ht⟩ := product hx hg hp hn hs ha hm
  dsimp only
  rw [curve_eq hg hp he s hn,curve_eq hg hp he s hn,scale_sq,scale_sq]
  apply clipped hε (by positivity) (by positivity) _ _ ht
  · rw [← sub_eq_add_neg]
    have hw := GandhZeroTaylor.compare hx hg hp hδ.le ha ha' 1 (.inl ⟨h1,rfl⟩)
    rw [one_mul] at hw
    exact hw.trans (mul_le_mul_of_nonneg_right h2 (by positivity))
  · rw [← sub_eq_add_neg]
    have hw := GandhZeroTaylor.compare hx hg hp hδ.le hb hb' (-1) (.inr ⟨hs,rfl⟩)
    rw [neg_one_mul] at hw
    exact hw.trans (mul_le_mul_of_nonneg_right h3 (by positivity))

end
end Asymptotics.GandhZeroOracle
end
