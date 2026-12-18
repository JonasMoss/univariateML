module

public import Asymptotics.Families.GB2NormalMomentBound

set_option linter.style.header false

/-! # Uniform score quadratic for the GB2 lognormal likelihood

The moment identity is exact along each ray. Normalize by the length of
the trial, using that same length to express its projection onto the
gamma face. This controls the difference of the approximation errors
even for heights arbitrarily small relative to the other coordinates.

## Deviations

The growing window uses the standardized log data. This is a likelihood
comparison and does not assume or prove that a maximizing trial is inside.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic EMGNormalMoments
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

private theorem linear_sum (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (w : Ω) (p : Chart) :
    ∑ j ∈ Finset.range n, linear (score (s.obs j w)) p =
      √(n:ℝ) * linear (normalizedScore s score n w) p := by
  have hr : 0 < √(n:ℝ) := by positivity
  obtain ⟨u,v,x,h⟩ := p
  simp only [normalizedScore,linear,PiLp.smul_apply,WithLp.ofLp_sum,Finset.sum_apply,
    smul_eq_mul,Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum]
  field_simp

private theorem remainder_sum (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (w : Ω)
    (t : ℝ) (p : Chart) :
    ∑ j ∈ Finset.range n, remainder t (powers (s.obs j w)) p =
      (n:ℝ) * remainder t (moments s n w) p := by
  change ∑ j ∈ Finset.range n, remainderMap t p (powers (s.obs j w)) =
    (n:ℝ) * remainderMap t p (moments s n w)
  rw [← map_sum,moments,empiricalMean,map_smul,smul_eq_mul,mul_inv_cancel_left₀ (by positivity)]

theorem criterion_ray (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (w : Ω)
    (R : ℝ) (p : Chart) :
    criterion approxLog s n w (R • p) - objective (normalizedScore s score n w) (R • p) =
      R^2 * remainder (R / √(n:ℝ)) (moments s n w) p := by
  obtain ⟨u,v,x,h⟩ := p
  let r := √(n:ℝ)
  have hr : 0 < r := by unfold r; positivity
  let t := R / r
  have he (a : ℝ) : R*a/r = t*a := by unfold t; ring
  have ho : objective (normalizedScore s score n w) (R • (u,v,x,h)) =
      2*R*linear (normalizedScore s score n w) (u,v,x,h) - R^2*penalty u v x h := by
    simp only [objective,linear,Prod.smul_mk,smul_eq_mul,penalty]
    ring
  rw [ho]
  simp only [criterion,Prod.smul_mk,smul_eq_mul]
  change 2 * (∑ j ∈ Finset.range n, (approxLog (R*u/r) (exp (R*v/r)) (R*x/r)
    (R*h/r) (s.obs j w) - logDensity 0 1 0 0 (s.obs j w))) - _ = _
  rw [he,he,he,he,Finset.mul_sum]
  simp only [observation,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,linear_sum s hn,remainder_sum s hn]
  have h1 : t*r = R := div_mul_cancel₀ _ hr.ne'
  have h2 : t^2*(n:ℝ) = R^2 := by
    calc
      _ = t^2*r^2 := by rw [show r^2 = (n:ℝ) from sq_sqrt (by positivity)]
      _ = _ := by rw [← mul_pow,h1]
  change 2*t*(r*linear _ _) + t^2*((n:ℝ)*remainder t _ _ - (n:ℝ)*penalty _ _ _ _) -
    _ = R^2*remainder t _ _
  rw [mul_sub (t^2),← mul_assoc (t^2),← mul_assoc (t^2),h2,
    ← mul_assoc (2*t),mul_assoc 2 t,h1]
  ring

def face (p : Chart) : Chart := (p.1,p.2.1+p.2.2.2/2,p.2.2.1,0)

theorem face_smul (R : ℝ) (p : Chart) : face (R • p) = R • face p := by
  simp [face,Prod.smul_mk]
  ring

theorem face_dist (p : Chart) : ‖p-face p‖ = |p.2.2.2| := by
  simp [face,Prod.norm_def,Real.norm_eq_abs]

theorem height_le (p : Chart) : |p.2.2.2| ≤ ‖p‖ := by
  simp only [Prod.norm_def,Real.norm_eq_abs]
  exact (le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _))

theorem face_bound (p : Chart) : ‖face p‖ ≤ 2*‖p‖ := by
  have h := norm_sub_le p (p-face p)
  rw [sub_sub_cancel,face_dist] at h
  linarith only [h,height_le p]

private theorem radial (p : Chart) :
    ∃ q : Chart, ‖q‖ ≤ 1 ∧ p = ‖p‖ • q := by
  by_cases hp : p = 0
  · exact ⟨0,by simp,by simp [hp]⟩
  have hn := norm_pos_iff.mpr hp
  refine ⟨‖p‖⁻¹ • p,?_,(smul_inv_smul₀ hn.ne' p).symm⟩
  rw [norm_smul,Real.norm_of_nonneg (by positivity),inv_mul_cancel₀ hn.ne']

/-- Relative value and face-difference bounds for the same criterion. -/
def Accurate (z : V) (L : Chart → ℝ) (p : Chart) (ε : ℝ) : Prop :=
  let E := fun q ↦ L q - objective z q
  |E p| ≤ ε*‖p‖^2 ∧ |E p-E (face p)| ≤ ε*‖p‖ * |p.2.2.2|

variable [IsProbabilityMeasure P]

theorem polynomial_quadratic (s : IIDSample P N) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : Chart,
      ‖p‖ < δ * √(i.1:ℝ) → Accurate (normalizedScore s score i.1 i.2)
        (criterion approxLog s i.1 i.2) p ε := by
  obtain ⟨δ,hd,H⟩ := uniform_moments s he
  refine ⟨δ,hd,?_⟩
  filter_upwards [H,highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn
  intro p hp
  obtain ⟨q,hq,hp'⟩ := radial p
  have ht : |‖p‖ / √(i.1:ℝ)| < δ := by
    rw [abs_of_nonneg (by positivity)]
    exact (div_lt_iff₀ (by positivity)).mpr hp
  obtain ⟨A,D⟩ := hi _ ht q (by linarith)
  have B := D (face q) (by linarith [face_bound q])
  rw [face_dist] at B
  have hh : |p.2.2.2| = ‖p‖ * |q.2.2.2| := by
    have hh' : p.2.2.2 = ‖p‖ * q.2.2.2 := congrArg (fun a : Chart ↦ a.2.2.2) hp'
    rw [hh',abs_mul,abs_of_nonneg (norm_nonneg _)]
  simp only [Accurate]
  have hc := criterion_ray s hn i.2 ‖p‖ q
  have hf := criterion_ray s hn i.2 ‖p‖ (face q)
  rw [← hp'] at hc
  rw [← face_smul,← hp'] at hf
  rw [hc,hf,← mul_sub,abs_mul,abs_mul,abs_of_nonneg (sq_nonneg _),hh]
  constructor
  · exact (mul_le_mul_of_nonneg_left A (sq_nonneg _)).trans_eq (mul_comm _ _)
  · exact (mul_le_mul_of_nonneg_left B (sq_nonneg _)).trans_eq (by ring)

theorem components (p : Chart) :
    |p.1| ≤ ‖p‖ ∧ |p.2.1| ≤ ‖p‖ ∧ |p.2.2.1| ≤ ‖p‖ ∧ |p.2.2.2| ≤ ‖p‖ := by
  simp only [Prod.norm_def,Real.norm_eq_abs]
  exact ⟨le_max_left _ _,(le_max_left _ _).trans (le_max_right _ _),
    (le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _)),height_le p⟩

/-- Uniform local quadratic expansion for the actual GB2 log likelihood.
Both errors vanish relative to the indicated scales on shrinking
neighborhoods, including the two gamma faces and normal submodel. -/
theorem likelihood_quadratic (s : IIDSample P N) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : Chart,
      0 ≤ p.2.2.2 → ‖p‖ < δ * √(i.1:ℝ) →
      Accurate (normalizedScore s score i.1 i.2) (criterion logDensity s i.1 i.2) p ε := by
  obtain ⟨δ,hd,H⟩ := polynomial_quadratic s (show 0 < ε/2 by positivity)
  obtain ⟨η,hη,G⟩ := scaled_expansion s (show 0 < ε/8 by positivity)
  refine ⟨min δ (min (1/2) (η/2)),by positivity,?_⟩
  filter_upwards [H,G] with i hi gi
  intro p hh hp
  let r := √(i.1:ℝ)
  have hr : 0 ≤ r := sqrt_nonneg _
  rw [min_mul_of_nonneg _ _ hr,min_mul_of_nonneg _ _ hr,lt_min_iff,lt_min_iff] at hp
  obtain ⟨hδ,hR,hη'⟩ := hp
  obtain ⟨A,D⟩ := hi p hδ
  obtain ⟨hu,hv,hx,ht⟩ := components p
  rw [abs_of_nonneg hh] at ht D
  have hs : |p.2.2.1|+p.2.2.2 ≤ 2*‖p‖ := by linarith
  obtain ⟨B,F⟩ := gi p.1 p.2.1 p.2.2.1 p.2.2.2 (by linarith only [hu,hR,hr])
    (by linarith only [hv,hR]) hh (by linarith only [hs,hη'])
  have B' : |discrepancy s i.1 i.2 p| ≤ ε/2*‖p‖^2 := by
    refine B.trans ?_
    calc
      _ ≤ ε/8*(2*‖p‖)^2 := by gcongr
      _ = _ := by ring
  have F' : |discrepancy s i.1 i.2 p - discrepancy s i.1 i.2 (face p)| ≤ ε/2*‖p‖*p.2.2.2 := by
    refine F.trans ?_
    calc
      _ ≤ ε/8*p.2.2.2*(2*‖p‖) := by gcongr
      _ ≤ _ := by nlinarith only [show 0 ≤ ε*p.2.2.2*‖p‖ by positivity]
  unfold discrepancy at B' F'
  simp only [Accurate,abs_of_nonneg hh,abs_le] at A B' D F' ⊢
  constructor
  · constructor <;> linarith only [A.1,A.2,B'.1,B'.2]
  · constructor <;> linarith only [D.1,D.2,F'.1,F'.2]

end
end Asymptotics.GB2Normal
end
