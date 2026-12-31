module

public import Asymptotics.Families.FKMLContactClearance
public import Asymptotics.Families.FKMLContactGapTrialFree
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixing the clearance at a small positive level, issue #142

Holding location, scale and the opposite shape fixed preserves the
opposite endpoint. The comparison changes only the free contact shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def margin (n : ℕ) := (n:ℝ)^(-(9:ℝ)/8)

def marginCost (n : ℕ) := (n:ℝ)*(500*margin n*(2+|log (margin n)|))

theorem margin_mem {n : ℕ} (hn : 0 < n) : margin n ∈ Ioc (0:ℝ) 1 :=
  ⟨by unfold margin; positivity,Real.rpow_le_one_of_one_le_of_nonpos
    (by exact_mod_cast hn) (by norm_num)⟩

theorem margin_small : Tendsto margin atTop (𝓝 0) := by
  unfold margin
  rw [neg_div]
  exact (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<9/8)).comp tendsto_natCast_atTop_atTop

theorem margin_cost_small : Tendsto marginCost atTop (𝓝 0) := by
  have ht := (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/8)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hl := (isLittleO_log_rpow_rpow_atTop 1 (by norm_num : (0:ℝ)<1/8)
    ).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop
  have hh := (ht.const_mul 1000).add (hl.const_mul (500*9/8))
  rw [mul_zero,mul_zero,add_zero] at hh
  refine hh.congr' ?_
  filter_upwards [eventually_gt_atTop 1] with n hn
  have hn' : 0 < (n:ℝ) := by positivity
  have hl' : 0 ≤ log (n:ℝ) := log_nonneg (by exact_mod_cast hn.le)
  simp only [Function.comp_apply,Real.rpow_one,marginCost,margin,Real.log_rpow hn',
    abs_mul,abs_of_nonneg hl']
  rw [show -(9:ℝ)/8 = -(1/8)-1 by norm_num,Real.rpow_sub hn',Real.rpow_one,
    Real.rpow_neg hn'.le,abs_of_neg (by norm_num : -(1/8:ℝ)-1 < 0)]
  field_simp
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {t : ℝ} {n : ℕ} {w : Ω} {q : Chart} {f : Free}

def realTotal (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  ∑ j ∈ Finset.range n, log (density ((leftGaps s 1 t).obs j w) q)

def viable (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  ∀ j < n, 0 < density ((leftGaps s 1 t).obs j w) q

def slice (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  trial q (sampleMin (leftGaps s 1 t) n w) (margin n)

theorem real_max (ht : t ∈ Ico (-1:ℝ) 1) (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    {z : Chart} (hz : z ∈ holds t f) (hv : viable s t n w z) :
    realTotal s t n w z ≤ realTotal s t n w q := by
  have H : logTotal s t n w z ≤ logTotal s t n w q := hmax hz
  unfold logTotal at H
  rw [FKMLRegular.total_real _ n w z hv,
    FKMLRegular.total_real _ n w q (fit_positive s ⟨ht.1,ht.2.le⟩ hq hmax),
    EReal.coe_le_coe_iff] at H
  exact H

end Asymptotics.FKMLContact
