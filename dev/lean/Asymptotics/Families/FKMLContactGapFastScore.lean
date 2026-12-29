module

public import Asymptotics.Families.FKMLContactFastScoreMoments
public import Asymptotics.Families.FKMLContactGapFractional
public import Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-! # Score and endpoint limits at a fast FKML shape opposite contact, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.FKMLCritical Asymptotics.Endpoint Asymptotics.Edge
open Asymptotics.Edge.Window Asymptotics.RandomDomain
namespace Asymptotics.FKMLContact.Fast

def info (t : ℝ) := ∫ p, J t (log p)^2 ∂unitLaw

def S (t p : ℝ) := J t (log (1-p))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

theorem S_measurable (t : ℝ) : Measurable (S t) :=
  (J_measurable t).comp reflection.measurable

theorem S_memLp (ht : t ∈ Ico (1/2:ℝ) 1) : MemLp (S t) 2 unitLaw :=
  (J_memLp ht).comp_measurePreserving reflection

omit [IsProbabilityMeasure P] in
theorem score_eq (t : ℝ) :
    ∀ᵐ w ∂P, ∀ n, normalizedScore s (S t) n w =
      normalizedScore (fromSide s true) (fun p ↦ J t (log p)) n w := by
  filter_upwards [sample_interior s] with w hw n
  simp only [normalizedScore,fromSide_obs s true hw,mark,↓reduceIte,S]

theorem clt (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (normalizedScore s (S t)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (info t).toNNReal) := by
  have h := centered_clt (fromSide s true) (J_measurable t) (J_memLp ht) (J_mean ht)
  exact h.congr (fun n ↦ (score_eq s t).mono fun w hw ↦ (hw n).symm)
    (ae_of_all _ fun _ ↦ rfl)

local notation "c" => (1/2:ℝ)

private theorem scaled_J :
    Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) * J c (log p)) (𝓝[>] 0) (𝓝 0) := by
  have h := power_zero (by norm_num : (0:ℝ) < 1/4)
  have hlog := (tendsto_log_mul_rpow_nhdsGT_zero (by norm_num : (0:ℝ) < 1/4)).abs
  rw [abs_zero] at hlog
  obtain ⟨C,hC,hb⟩ := J_bounds
  have hu := (h.mul_const |J c 0|).add (hlog.mul_const C)
  rw [zero_mul,zero_mul,zero_add] at hu
  apply squeeze_zero_norm' _ hu
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have hp' := log_neg hp.1 hp.2
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope (J c) (Jx c) hp'
    (fun x _ ↦ (has_Jx half_mem.1 x).continuousAt.continuousWithinAt)
    (fun x _ ↦ has_Jx half_mem.1 x)
  rw [eq_div_iff (sub_pos.mpr hp').ne'] at he
  have hd := (hb c (by constructor <;> norm_num) x hx.2.le).1
  have hl : |J c (log p)| ≤ |J c 0| + C * |log p| := by
    rw [add_comm,← sub_le_iff_le_add]
    apply (abs_sub_abs_le_abs_sub _ _).trans
    rw [abs_sub_comm,← he,abs_mul,zero_sub,abs_neg]
    exact mul_le_mul_of_nonneg_right hd (abs_nonneg _)
  rw [norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hp.1 _),abs_mul,
    abs_of_pos (rpow_pos_of_pos hp.1 _)]
  apply (mul_le_mul_of_nonneg_left hl (rpow_pos_of_pos hp.1 ((1:ℝ)/4)).le).trans_eq
  ring

theorem critical_score_joint :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      reference (rightGaps s 1 c) n w,normalizedScore s (S c) n w)) atTop id
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod
        (gaussianReal 0 (info c).toNNReal))) := by
  refine critical_joint s (S_measurable c) (S_memLp FKMLDouble.half_closed)
    (clt s FKMLDouble.half_closed) ?_
  exact FKMLDouble.reflected (pole_product (by constructor <;> norm_num : (1:ℝ) ∈ Icc (-1) 1)
    ((J_memLp FKMLDouble.half_closed).integrable one_le_two) scaled_J)

attribute [local instance] poissonLaw_probability

theorem fractional_score_joint (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (fractionalPeak s ht n w,spacing s t n w,
      normalizedScore s (S t) n w))
      atTop (fun z : PoissonSpace × ℝ × ℝ ↦ (FKMLJoint.peak (1 / t) z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (contactLaw.prod
        (gaussianReal 0 (info t).toNNReal))) :=
  fractional_joint s ht (S_measurable t) (S_memLp ⟨ht.1.le,ht.2⟩) (clt s ⟨ht.1.le,ht.2⟩)

end Asymptotics.FKMLContact.Fast
