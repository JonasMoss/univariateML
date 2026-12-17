module

public import Asymptotics.Families.NIGIGExpansion
import all Asymptotics.Families.NIGIGExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Cubic control in noise at a moving inverse Gaussian base

Extend the compact Taylor argument in the observation coordinate by
including the current shape and rate in the compact set. Only noise
varies in the scalar path. The error therefore retains three factors
of noise even for base points away from the truth.

## Deviations

The shape and rate stay near a positive-rate inverse Gaussian law.
Distances from the current threshold must be positive. The step size
restriction is uniform in the base parameters.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGQuadratic NIGContinuationIGInformation NIGBoundaryIGSeam

private noncomputable def noiseChart (p : ℝ × ℝ × ℝ) :=
  chart p.1 p.2.1 (p.2.2, 0, 0, 0, 1)

private theorem noiseChart_diff {p : ℝ × ℝ × ℝ} (hh : 0 < p.1) (ht : 0 < p.2.1) :
    ContDiffAt ℝ 3 (Function.uncurry noiseChart) (p, 0) := by
  unfold Function.uncurry noiseChart chart rad
  dsimp only
  fun_prop (disch := simp [hh.ne',ht.ne',pi_ne_zero] <;> norm_num)

private theorem noise_smooth_cubic {h t : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ∃ ε > 0, ∃ C > 0, ∀ H T r x : ℝ, H ∈ Icc (h/2) (2*h) → T ∈ Icc (t/2) (2*t) →
      0 ≤ r → 0 < x → weight x ^ 2*r ≤ ε →
      |smoothJoint H T 0 0 0 1 r x - approxLog H T 0 0 0 1 r x| ≤ C*weight x^7*r^3 := by
  let K := Icc (h/2) (2*h) ×ˢ Icc (t/2) (2*t) ×ˢ Icc (0 : ℝ) 1
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  obtain ⟨ε,hε,C,hC,hu⟩ := compact_cubic hK (F := noiseChart) (fun _ hp ↦
    noiseChart_diff ((half_pos hh).trans_le hp.1.1) ((half_pos ht).trans_le hp.2.1.1))
  refine ⟨ε,hε,C,hC,?_⟩
  intro H T r x hH hT hr hx heps
  let v := (weight x)⁻¹
  let k := weight x^2*r
  have hw : 0 < weight x := by unfold weight; positivity
  have hv : 0 < v := by positivity
  have he : x*(1-v) = v := by unfold v weight; field_simp; ring
  have hv1 : v ≤ 1 := inv_le_one_of_one_le₀ (le_add_of_nonneg_right (inv_nonneg.mpr hx.le))
  have hek : v^2*k = r := by unfold v k; field_simp
  have hk : k ∈ Icc 0 ε := ⟨by positivity,heps⟩
  have hH' := (half_pos hh).trans_le hH.1
  have hT' := (half_pos ht).trans_le hT.1
  have hrad : 0 < rad H v 0 0 1 k := by
    simp only [rad,zero_mul,add_zero,sub_zero,mul_one]
    positivity
  have hj := rescale (smooth_joint_jet hH' hT' hx 0 0 0 1) v (3*log x/2+T*x) (0*v^2*x)
  have hj' := jet_congr hj (g := chart H T (v,0,0,0,1)) (by
    have hc : Continuous (rad H v 0 0 1) := by unfold rad; fun_prop
    filter_upwards [hc.continuousAt.eventually (lt_mem_nhds
      (show 0 < rad H v 0 0 1 0 by simp [rad]))] with y hyr
    exact chart_eq hx he hyr)
  have hu' := hu (H,T,v) ⟨hH,hT,hv.le,hv1⟩ k hk _ _ _ hj'
  change |chart H T (v,0,0,0,1) k - _ - _ - _| ≤ _ at hu'
  rw [chart_eq hx he hrad] at hu'
  have hf : v * |smoothJoint H T 0 0 0 1 r x - approxLog H T 0 0 0 1 r x| ≤ C*k^3 := by
    rw [←abs_of_pos hv,←abs_mul]
    apply le_trans _ hu'
    apply le_of_eq
    congr 1
    unfold approxLog linear
    rw [←hek]
    ring
  apply (mul_le_mul_iff_right₀ hv).mp
  refine hf.trans_eq ?_
  unfold v k
  field_simp

theorem noise_cubic {h t : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ∃ δ > 0, ∃ ε > 0, ∃ C > 0, ∀ H T r x : ℝ, |H-h| ≤ δ → |T-t| ≤ δ → 0 ≤ r → 0 < x →
      2*r ≤ x → weight x ^ 2*r ≤ ε →
      |logModel H T 0 r x - approxLog H T 0 0 0 1 r x| ≤ C*weight x^7*r^3 := by
  obtain ⟨ε,hε,C,hC,hu⟩ := noise_smooth_cubic hh ht
  refine ⟨min (h/2) (t/2),by positivity,min ε (1/(2*t)),by positivity,C+1,by positivity,?_⟩
  intro H T r x hH hT hr hx hsafe heps
  have hH' : H ∈ Icc (h/2) (2*h) := by
    obtain ⟨ha,hb⟩ := abs_le.mp (le_min_iff.mp hH).1
    constructor <;> linarith
  have hT' : T ∈ Icc (t/2) (2*t) := by
    obtain ⟨ha,hb⟩ := abs_le.mp (le_min_iff.mp hT).2
    constructor <;> linarith
  have hp := (half_pos hh).trans_le hH'.1
  have hq := (half_pos ht).trans_le hT'.1
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  have htr : T*r < 2 := by
    have h₁ : r ≤ 1/(2*t) :=
      (le_mul_of_one_le_left hr (one_le_pow₀ hw)).trans (le_min_iff.mp heps).2
    have h₂ := (le_div_iff₀ (by positivity : 0 < 2*t)).mp h₁
    linarith [mul_le_mul_of_nonneg_right hT'.2 hr]
  have he : |logModel H T 0 r x - smoothJoint H T 0 0 0 1 r x| ≤ weight x^7*r^3 := by
    simp only [logModel,smoothJoint,zero_mul,add_zero,sub_zero,one_mul]
    rcases hr.eq_or_lt with hr | hr
    · rw [←hr,ite_eq_left rfl,smooth_eq hp hx le_rfl,smooth_zero hp hq hx]
      simp
    rw [ite_eq_right hr.ne']
    refine (second_order_error hp hq hr hx htr (by linarith)).trans ?_
    have hweight : (x⁻¹)^3 ≤ weight x^7 :=
      (pow_le_pow_left₀ (inv_nonneg.mpr hx.le) (le_add_of_nonneg_left zero_le_one) 3).trans
        (pow_le_pow_right₀ hw (by decide : 3 ≤ 7))
    calc
      _ = (x⁻¹)^3*r^3 := by field_simp
      _ ≤ _ := by gcongr
  exact (abs_sub_le _ _ _).trans
    ((add_le_add he (hu H T r x hH' hT' hr hx (le_min_iff.mp heps).1)).trans_eq (by ring))

end Asymptotics.NIGIGExpansion
