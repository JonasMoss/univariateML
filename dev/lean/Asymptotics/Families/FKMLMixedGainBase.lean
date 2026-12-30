module

public import Asymptotics.Families.FKMLMixedGainSum
public import Asymptotics.Families.FKMLMultiChartRemainder
import Asymptotics.Families.FKMLSlowWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Interior representatives of the pure FKML endpoint shift

Translate the physical chart at fixed shapes and scale. A compact window
at the fast rate respects the slow end eventually. Positivity at the fast
end then suffices for the exact log-density identity.

## Deviations
One fast endpoint, with shape in [1/2, 1). The comparison point can
violate parameter holds. Its purpose is to evaluate likelihood differences.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.Face Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}
  {m p u : ℝ}

def logTotal (q : Chart) (p : ℕ → ℝ) (n : ℕ) (z : Chart) :=
  ∑ i ∈ Finset.range n, log (density (physical q (p i)) z)

theorem base_chart (q : Chart) (m : ℝ) :
    multiChart false q m 0 = ((q.1.1 - unit q * m, q.1.2),q.2) := by
  simp [multiChart,move,multiStep,unit,div_eq_mul_inv]
  ring

private theorem log_weight (hq : q ∈ domain) (hp : p ∈ Ioo (0:ℝ) 1) :
    log (density (physical q p) q) =
      FKMLFractionalDensity.logDensity q.2.1 q.2.2 p - log q.1.2 := by
  have h := add_pos (rpow_pos_of_pos hp.1 (q.2.1-1))
    (rpow_pos_of_pos (sub_pos.mpr hp.2) (q.2.2-1))
  rw [density_on hq hp, FKMLGlobal.weight, log_inv, log_mul hq.1.ne' h.ne',
    FKMLFractionalDensity.logDensity]
  ring

theorem base_shift (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1) (hr : q.2.2 < 1/2) {R : ℝ} (hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, |(n:ℝ)^q.2.1 * m| ≤ R →
      (∀ i < n, 0 < gap q.2.1 q.2.2 (s.obs i w) + m) →
      let p := fun i ↦ s.obs i w
      let z := multiChart false q m 0
      z ∈ domain ∧ (∀ i < n, 0 < density (physical q (p i)) z) ∧
      ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0:ℝ) 1 ∧
        gap q.2.1 q.2.2 (u i) = gap q.2.1 q.2.2 (p i) + m) ∧
        logTotal q p n z - logTotal q p n q = logChange q.2.1 q.2.2 n p u := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have hl : Tendsto (fun n : ℕ ↦ R / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [slow_end_windows s hq.1 hr,sample_interior s] with w hw hp
  filter_upwards [hw (80*R),hl.eventually (ge_mem_nhds (show (0:ℝ) < 1/4 by norm_num)),
    eventually_ge_atTop 1] with n hW hsmall hn m hm hg
  have hn' : (1:ℝ) ≤ n := by exact_mod_cast hn
  have hn₀ : (0:ℝ) < n := by linarith
  have hs : √(n:ℝ) ≤ (n:ℝ)^q.2.1 := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1
  rw [abs_mul,abs_of_nonneg (by positivity : 0 ≤ (n:ℝ)^q.2.1)] at hm
  have hb := (le_div_iff₀' (by positivity : 0 < √(n:ℝ))).mpr
    ((mul_le_mul_of_nonneg_right hs (abs_nonneg m)).trans hm)
  have hpos : 0 < 1 + m := by linarith only [(abs_le.mp hb).1,hsmall]
  let z := multiChart false q m 0
  have hz : z ∈ domain := by unfold z; rw [base_chart]; exact ⟨hq.1,hq.2⟩
  have hnorm := multiStep_norm_closed false ht hsmall hb (v:=0)
    (by rw [norm_zero]; positivity) (by simp)
  rw [← mul_div_assoc] at hnorm
  have hex (i : ℕ) (hi : i < n) : ∃ u ∈ Ioo (0:ℝ) 1,
      physical z u = physical q (s.obs i w) := by
    apply hW _ hnorm hz i hi
    right
    rw [sub_lt_comm]
    exact (multiChart_support false hq.1 ht₀ hpos (v:=0) (by simpa using ht₀) _).mpr (hg i hi)
  choose! u hu he using hex
  refine ⟨hz,fun i hi ↦ ?_,u,fun i hi ↦ ⟨hu i hi,?_⟩,?_⟩
  · change 0 < density (physical q (s.obs i w)) z
    rw [← he i hi,density_on hz (hu i hi)]
    exact weight_pos hz (hu i hi)
  · have he' := he i hi
    rw [show z = _ from base_chart q m, gap_physical (q:=q) ht₀,
      gap_physical (q:=((q.1.1 - unit q * m,q.1.2),q.2)) ht₀] at he'
    apply mul_left_cancel₀ (div_pos hq.1 ht₀).ne'
    simp only [lower,unit] at he'
    dsimp only
    linarith
  · rw [logTotal,logTotal,logChange,← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i hi ↦ ?_
    have hj := Finset.mem_range.mp hi
    change log (density (physical q (s.obs i w)) z) - _ = _
    rw [log_weight hq (hp i),← he i hj,log_weight hz (hu i hj)]
    simp only [z,base_chart]
    ring

end Asymptotics.FKMLMixed
