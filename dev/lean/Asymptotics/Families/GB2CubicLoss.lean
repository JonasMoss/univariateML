module

public import Asymptotics.Families.GB2CubicJoint

set_option linter.style.header false

/-! # Mixed population loss near double Pareto truth

Translation and rate perturbations change the mean smoothing gain
by at most a constant times the regular error times squared width.
The regular loss absorbs this cross term while preserving a strictly
negative cubic drift.

## Deviations

This is a local deterministic bound in the relative rate coordinates.
-/

@[expose] public section
open Real Filter Topology MeasureTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment GB2DoubleParetoEnvelope
noncomputable section

variable {A B : ℝ}

def meanGain (A B m L R t : ℝ) := offset L R t - (L+R)*meanLayer A B m t

theorem cubic_loss (hA : 0 < A) (hB : 0 < B) :
    ∃ b : ℝ, 0 < b ∧ ∀ t ∈ Icc 0 b,
      meanGain A B 0 A B t ≤ -(information A B/4)*t^3 := by
  have hj := information_pos hA hB
  have hd : Tendsto (fun t ↦ meanGain A B 0 A B t / t^3) (𝓝[>] 0)
      (𝓝 (-information A B/2)) := by
    apply (actual_drift hA hB).congr
    intro t
    simp [meanGain,offset,meanLayer,bump_eq,integral_const_mul]
  obtain ⟨b,hb,h⟩ := Metric.mem_nhdsWithin_iff.mp
    (hd.eventually (gt_mem_nhds (show -information A B/2 < -(information A B/4) by linarith)))
  refine ⟨b/2,by positivity,?_⟩
  rintro t ⟨ht,ht'⟩
  rcases ht.eq_or_lt with rfl|ht
  · simp [meanGain,offset,correction_zero,meanLayer]
  exact ((div_lt_iff₀ (pow_pos ht 3)).mp (h ⟨by
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos ht]
    linarith,ht⟩)).le

private theorem meanGain_diff (hA : 0 < A) (hB : 0 < B) :
    ∃ K b : ℝ, 0 < K ∧ 0 < b ∧ ∀ {d m L R t : ℝ}, d ≤ 1 →
      Nearby A B d m L R → t ∈ Icc 0 b →
      meanGain A B m L R t ≤ meanGain A B 0 A B t + K*d*t^2 := by
  obtain ⟨K,hK,b,hb,ho⟩ := offset_lip hA hB
  have hp : 0 < peak A B := by unfold peak; positivity
  have hh := mass_pos
  refine ⟨K+(2+(A+B)^2)*peak A B*mass,b,by positivity,hb,?_⟩
  rintro d m L R t hd ⟨hm,hL,hR⟩ ⟨ht,htb⟩
  have hd' := (abs_nonneg _).trans hm
  have he := (abs_le.mp (ho t d L R t htb hd hL hR ⟨ht,le_rfl⟩)).2
  have h₁ : (A+B-(L+R))*meanLayer A B m t ≤ 2*d*(peak A B*(t^2*mass)) := by
    have hn : 0 ≤ meanLayer A B m t :=
      integral_nonneg fun x ↦ (layer_bounds ht _).1
    exact mul_le_mul (by linarith only [(abs_le.mp hL).1,(abs_le.mp hR).1])
      (mean_bound hA hB ht m) hn (by positivity)
  have h₂ : (A+B)*(meanLayer A B 0 t - meanLayer A B m t) ≤
      (A+B)*(peak A B*((A+B)*d)*(t^2*mass)) := by
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    refine (neg_le_neg (abs_le.mp (mean_diff hA hB ht m)).1).trans' ?_ |>.trans ?_
    · linarith
    · rw [neg_neg]
      gcongr
  unfold meanGain
  linarith only [he,h₁,h₂]

theorem mixed_loss (hA : 0 < A) (hB : 0 < B) {ε : ℝ} (hε : 0 < ε) :
    ∃ b : ℝ, 0 < b ∧ ∀ q : Triple, ‖q-center‖^2 ≤ b → ∀ t : ℝ, 0 ≤ t → t^3 ≤ b →
      |A*q 1+B*q 2| ≤ A+B+2 ∧
      meanGain A B (q 0) (A*q 1) (B*q 2) t ≤ ε*‖q-center‖^2 - information A B/8*t^3 := by
  obtain ⟨K,r,hK,hr,h⟩ := meanGain_diff hA hB
  obtain ⟨s,hs,hd⟩ := cubic_loss hA hB
  let a := A+B+1
  let J := information A B
  have hj : 0 < J := information_pos hA hB
  have ha : 0 < a := by unfold a; positivity
  let u := min (min r s) (ε*J/2/(K*a)^2)
  have hu : 0 < u := by unfold u; positivity
  refine ⟨min ((1/a)^2) (u^3),by positivity,?_⟩
  intro q hq t ht ht'
  let x := ‖q-center‖
  have hx : x ≤ 1/a := le_of_sq_le_sq (hq.trans (min_le_left _ _)) (by positivity)
  have hx' : a*x ≤ 1 := by rw [mul_comm]; exact (le_div_iff₀ ha).mp hx
  have hn : Nearby A B (a*x) (q 0) (A*q 1) (B*q 2) := by
    simpa [a] using nearby_regular hA hB (M := x) (q := q) (n := 1) (by simp [x])
  have ht'' : t ≤ u := le_of_not_gt fun htu ↦
    (not_lt_of_ge (ht'.trans (min_le_right _ _))) (pow_lt_pow_left₀ htu hu.le (by decide))
  obtain ⟨hrs,hb⟩ := le_min_iff.mp ht''
  constructor
  · have h1 := abs_le.mp hn.2.1
    have h2 := abs_le.mp hn.2.2
    exact abs_le.mpr ⟨by linarith,by linarith⟩
  refine (h hx' hn ⟨ht,hrs.trans (min_le_left _ _)⟩).trans ?_
  have h₀ : meanGain A B 0 A B t ≤ -(J/4)*t^3 := hd t ⟨ht,hrs.trans (min_le_right _ _)⟩
  have hc := mul_le_mul_of_nonneg_right ((le_div_iff₀ (by positivity)).mp hb) (pow_nonneg ht 3)
  change _ ≤ ε*x^2 - J/8*t^3
  apply le_of_mul_le_mul_left _ hε
  linarith only [sq_nonneg (2*ε*x-K*a*t^2),hc,mul_le_mul_of_nonneg_left h₀ hε.le]

end
end Asymptotics.GB2Cubic
end
