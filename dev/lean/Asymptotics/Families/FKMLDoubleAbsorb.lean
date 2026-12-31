module

public import Asymptotics.Families.FKMLDoubleCompetitive
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Absorbing shape gain in the double-critical endpoint loss

## Deviations
Issue #142. The bound on shape gain is an explicit hypothesis. The
endpoint comparison allows arbitrary fixed quadratic costs and half
the exact log-distance loss, including at almost vanishing clearance.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) (Q : ℕ → Ω → Chart)

def pairPenalty (n : ℕ) (w : Ω) (z : Chart) :=
  penalty (leftGaps s c c) n w z.1.1 + penalty (rightGaps s c c) n w z.1.2

def ShapeBound : Prop :=
  ∀ R > (0:ℝ), ∃ K ≥ (0:ℝ), ∀ᶠ i in highProbability P, ‖scores s i.1 i.2‖ ≤ R →
    let z := toChart c c (Q i.1 i.2)
    shapeGain s c c i.1 i.2 z ≤ K + K*i.1*(|z.1.1|+|z.1.2|)^2 + pairPenalty s i.1 i.2 z/2

private theorem absorb {a b u v h k A n R K g x : ℝ}
    (hK : 0 ≤ K) (hn : 0 ≤ n)
    (hl : a + 3/4*u + 2*(A*|h|) ≤ 16*(R+2)^2)
    (hr : b + 3/4*v + 2*(A*|k|) ≤ 16*(R+2)^2)
    (hu : 8*(32+K)*n*h^2 ≤ u) (hv : 8*(32+K)*n*k^2 ≤ v)
    (hx : x - (a+b) ≤ 1*A*(|h|+|k|) + n*(32*(|h|+|k|)^2))
    (hg : g ≤ K + K*n*(|h|+|k|)^2 + (u+v)/2) (hc : 0 ≤ x+g) :
    A*(|h|+|k|) ≤ 32*(R+2)^2+K := by
  have hs : (|h|+|k|)^2 ≤ 2*(h^2+k^2) := by
    nlinarith only [sq_abs h,sq_abs k,sq_nonneg (|h|-|k|)]
  have ht := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (32+K)*n)
  linarith only [hl,hr,hu,hv,hx,hg,hc,ht]

private theorem scaled_le (n : ℕ) (q : Chart) :
    ‖scaled n q‖ ≤ criticalRate n * (|(toChart c c q).1.1|+|(toChart c c q).1.2|) := by
  unfold scaled
  rw [norm_smul,norm_eq_abs,criticalRate,abs_of_nonneg (sqrt_nonneg _)]
  apply mul_le_mul_of_nonneg_left _ (sqrt_nonneg _)
  generalize (toChart c c q).1 = p
  apply le_of_sq_le_sq _ (by positivity)
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  simp [vec,norm_eq_abs]
  nlinarith [sq_abs p.1,sq_abs p.2,mul_nonneg (abs_nonneg p.1) (abs_nonneg p.2)]

theorem endpoint_window (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (hb : ShapeBound s Q) {R : ℝ} (hR : 0 < R) :
    ∃ B ≥ (0:ℝ), ∀ᶠ i in highProbability P, ‖scores s i.1 i.2‖ ≤ R →
      ‖scaled i.1 (Q i.1 i.2)‖ ≤ B := by
  obtain ⟨K,hK,hg⟩ := hb R hR
  have hm' : 0 < 8*(32+K) := by positivity
  obtain ⟨a,ha,hl⟩ := penalty_quadratic (orientedLeft s) (leftGaps s c c) (fun _ _ ↦ rfl) hm'
  obtain ⟨b,hb',hr⟩ := penalty_quadratic (orientedRight s) (rightGaps s c c) (fun _ _ ↦ rfl) hm'
  let B := 32*(R+2)^2+K
  refine ⟨B,by unfold B; positivity,?_⟩
  have h := competitive_fit s f Q hm hf (lt_min one_pos (lt_min ha hb'))
  refine highProbability_of_ae_imp (h.and (hg.and ((sample_bound s one_pos).and
    ((linear_loss (leftGaps s c c) hR).and (linear_loss (rightGaps s c c) hR))))) ?_ ?_
  · intro n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le ((joint_score s).forall_aemeasurable n).norm
      aemeasurable_const).compl.union (nullMeasurableSet_le
        ((measurable_scaled n).comp_aemeasurable (hm n)).norm aemeasurable_const)
  filter_upwards [hl,hr] with w h₁ h₂
  filter_upwards [h₁,h₂] with n hL hU H hz
  obtain ⟨⟨hd,hs,ht,hc⟩,hg',hx,hleft,hright⟩ := H
  let z := toChart c c (Q n w)
  have h₀ := le_min_iff.mp hd
  have hd' := le_min_iff.mp h₀.2
  have hu := hL z.1.1 ((le_add_of_nonneg_right (abs_nonneg _)).trans hd'.1)
    (fun j _ ↦ (gap_inside half_mem.1 half_mem.1 (inside_mem _)).1) hs
  have hv := hU z.1.2 ((le_add_of_nonneg_left (abs_nonneg _)).trans hd'.2)
    (fun j _ ↦ (gap_inside half_mem.1 half_mem.1
      ⟨sub_pos.mpr (inside_mem (s.obs j w)).2,by linarith [(inside_mem (s.obs j w)).1]⟩).1) ht
  have h₃ := hleft ((norm_fst_le _).trans hz) _ hs
  have h₄ := hright ((norm_fst_le _).trans ((norm_snd_le _).trans hz)) _ ht
  have he := (abs_le.mp (hx _ _ h₀.1 hs ht)).2
  apply (scaled_le n (Q n w)).trans
  exact absorb hK (Nat.cast_nonneg n) h₃ h₄ hu hv he (hg' hz) hc

theorem endpoint_tight_of_shape_bound (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s f Q) (hb : ShapeBound s Q) :
    BoundedInProbability P (fun n w ↦ scaled n (Q n w)) := by
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := boundedInProbability_of_limit (joint_score s) _ hh
  obtain ⟨B,hB,hw⟩ := endpoint_window s f Q hm hf hb (show 0 < R+1 by positivity)
  refine ⟨B,hB,?_⟩
  filter_upwards [hr,(highProbability_iff.mp hw).eventually (Iio_mem_nhds hh)] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves _).le)
  intro w hw'
  by_cases h : R < ‖scores s n w‖
  · exact Or.inl h
  exact Or.inr fun hi ↦ not_lt_of_ge (hi ((not_lt.mp h).trans (by linarith))) hw'

theorem limit_of_shape_bound (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s f Q) (hb : ShapeBound s Q) :
    TendstoInDistribution (statistic s Q) atTop (report f) (fun _ ↦ P) law :=
  limit_of_endpoint_tight s f Q hm hf (endpoint_tight_of_shape_bound s f Q hm hf hb)

end Asymptotics.FKMLDouble
