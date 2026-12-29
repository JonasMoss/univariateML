module

public import Asymptotics.Families.FKMLDoubleEnvelope
import all Asymptotics.Families.FKMLJointMixed
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform removal of moving endpoints from the double-critical shape score

## Deviations
Issue #142. The endpoints may vary throughout a bounded critical window.
The fitted shapes need only stay in a fixed neighborhood of the truth.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

omit [IsProbabilityMeasure P] in
theorem sample_inside : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
  apply highProbability_of_ae
  filter_upwards with n
  apply ae_all_iff.mpr
  intro j
  exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
    (ae_restrict_mem measurableSet_Ioo)

private theorem small {K R C ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, (√(n:ℝ))⁻¹ * (C * (R / criticalRate n + R / criticalRate n) * 27 *
      (K * n)) < ε := by
  have h := ((tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp
    tendsto_natCast_atTop_atTop)).inv_tendsto_atTop.const_mul (54*C*R*K))
  rw [mul_zero] at h
  filter_upwards [h.eventually (gt_mem_nhds hε),eventually_gt_atTop 1] with n he hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := log_pos hn'
  change 54*C*R*K * (√(log (n:ℝ)))⁻¹ < ε at he
  refine lt_of_eq_of_lt ?_ he
  rw [criticalRate,sqrt_mul hn0.le]
  field_simp
  ring_nf
  rw [sq_sqrt hn0.le]

def row (n : ℕ) (w : Ω) (q : Chart) :=
  (√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, fittedScore c c q (s.obs j w))

theorem movement {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∃ S ∈ 𝓝 (truth c c), ∀ᶠ i in highProbability P, ∀ q ∈ S,
      ‖q.1‖ ≤ R / criticalRate i.1 →
      ‖row s i.1 i.2 q - row s i.1 i.2 ((0,0),q.2)‖ ≤ ε := by
  obtain ⟨C,hC,S,hS,hb⟩ := mixed_bound_wide half_range half_range
  let K := |∫ p, envelope p ∂unitLaw| + 1
  have hK : 0 < K := by unfold K; positivity
  have h2 : 0 < 2*R := by positivity
  refine ⟨S,hS,?_⟩
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 1),sample_inside s,
    window (leftGaps s c c) half_domain h2 one_pos,
    window (rightGaps s c c) half_domain h2 one_pos,
    s.empiricalMean_highProbability measurable_envelope integrable_envelope one_pos,
    highProbability_atTop P (small (K:=K) (C:=C) (R:=R) hε)]
    with i hn hp hl hr hm he q hq hs
  let n := i.1
  let p := fun j ↦ s.obs j i.2
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr (by unfold n; omega)
  have hpos := rate_pos hn
  have ha : ∑ j ∈ Finset.range n, envelope (p j) ≤ K*n := by
    have h := (abs_lt.mp hm).2
    change (n:ℝ)⁻¹ * (∑ j ∈ Finset.range n, envelope (p j)) - _ < 1 at h
    rw [mul_comm K,← inv_mul_le_iff₀ hn0]
    unfold K
    linarith only [h,le_abs_self (∫ x, envelope x ∂unitLaw)]
  rw [Prod.norm_def,max_le_iff,norm_eq_abs,norm_eq_abs] at hs
  have aux {d x : ℝ} (hd : 0 < criticalRate n*d + -(2*R))
      (hx : |x| ≤ R / criticalRate n) : |x| ≤ d/2 := by
    apply hx.trans
    rw [div_le_iff₀ hpos]
    linarith
  let F := fun j ↦ fittedScore c c q (p j)
  let G := fun j ↦ fittedScore c c ((0,0),q.2) (p j)
  have hu (j) (hj : j ∈ Finset.range n) :
      ‖vec (F j) - vec (G j)‖ ≤ C*(|q.1.1|+|q.1.2|)*27*envelope (p j) := by
    have hx := Finset.mem_range.mp hj
    have h₁ := (hl (-(2*R)) (by rw [abs_neg,abs_of_pos h2])).1 j hx
    have h₂ := (hr (-(2*R)) (by rw [abs_neg,abs_of_pos h2])).1 j hx
    obtain ⟨hy,hz,hw⟩ := envelope_bound (inside_mem (p j)) (aux h₁ hs.1) (aux h₂ hs.2)
    rw [show p j = inside (p j) from (ite_eq_left (hp j) : inside (p j) = p j).symm]
    apply (hb q hq (p j) hy hz).trans
    rw [mul_assoc (C*_),mul_assoc (C*_)]
    exact mul_le_mul_of_nonneg_left hw (by positivity)
  have hh := (norm_sum_le _ _).trans (Finset.sum_le_sum hu)
  rw [← Finset.mul_sum] at hh
  unfold row
  rw [← smul_sub,norm_smul,norm_eq_abs,abs_of_pos (by positivity),Mixed.vec_sum]
  refine le_trans ?_ he.le
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply hh.trans
  exact (mul_le_mul_of_nonneg_left ha (by positivity)).trans
    (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left (add_le_add hs.1 hs.2) hC.le) (by norm_num)) (by positivity))

end Asymptotics.FKMLDouble
