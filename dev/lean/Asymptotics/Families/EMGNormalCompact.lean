module
public import Asymptotics.Families.EMGNormalDecision
public import Asymptotics.Families.NormalFaceMaximum
import Mathlib.Tactic.FinCases
set_option linter.style.header false

/-! # Compact EMG comparison trials away from zero width

## Deviations

The compact sets depend on the sample, which is standardized by the
true normal mean and standard deviation. All points in the sets are
ordinary finite EMG likelihood values.
-/

@[expose] public section
open Real Set
namespace Asymptotics.EMGNormalDecision
open EMGRegular EMGNormalSample EMGNormalChart NormalFaceFit

variable {n : ℕ}

theorem compact (hn : 0 < n) (x : Fin n → ℝ) :
    CompactTrials x (first x) (values x) (gain x) (1 / 16) := by
  intro l hl
  let B := Icc (-1/16 : ℝ) (1/16) ×ˢ (Icc (15/16 : ℝ) (17/16) ×ˢ Icc l (1/16))
  let p (z : ℝ × ℝ × ℝ) := par z.1 z.2.1 z.2.2
  have hb : IsCompact B := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hp : MapsTo p B domain := by
    rintro ⟨m,s,t⟩ ⟨_,⟨hs,_⟩,ht,ht1⟩
    exact par_mem m (lt_of_lt_of_le (by norm_num : (0:ℝ) < 15/16) hs)
      (hl.trans_le ht) (ht1.trans_lt (by norm_num))
  have hc : ContinuousOn p B := by
    intro z hz
    have hs : 0 < z.2.1 := lt_of_lt_of_le (by norm_num : (0:ℝ) < 15/16) hz.2.1.1
    have ht : 0 < z.2.2 := hl.trans_le hz.2.2.1
    apply ContinuousAt.continuousWithinAt
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    fin_cases i
    · change ContinuousAt (fun y : ℝ × ℝ × ℝ ↦ y.1 - y.2.1 * y.2.2) z
      fun_prop
    · change ContinuousAt (fun y : ℝ × ℝ × ℝ ↦ y.2.1 * √(1 - y.2.2^2)) z
      fun_prop
    · change ContinuousAt (fun y : ℝ × ℝ × ℝ ↦ (y.2.1 * y.2.2)⁻¹) z
      exact ContinuousAt.inv₀ (by fun_prop) (mul_pos hs ht).ne'
  have hf : ContinuousOn (finite x) domain := by
    unfold finite avg
    exact ((continuousOn_finsetSum _ (fun i _ ↦ logDensity_continuousOn (x i))).div_const
      (n : ℝ)).add continuousOn_const
  refine ⟨(finite x ∘ p) '' B, hb.image_of_continuousOn (hf.comp hc hp), ?_, ?_⟩
  · rintro _ ⟨z,hz,rfl⟩
    exact ⟨_, hp hz, rfl⟩
  intro m s t _ hm hs ht ht1
  obtain ⟨hu,hv⟩ := abs_le.mp hs
  refine ⟨(m,s,t), ⟨?_,⟨?_,?_⟩,ht,ht1⟩, identity hn x m (by linarith)
    (hl.trans_le ht) (by linarith)⟩
  · exact ⟨by dsimp; linarith [(abs_le.mp hm).1], (abs_le.mp hm).2⟩
  · dsimp; linarith
  · dsimp; linarith

end Asymptotics.EMGNormalDecision
