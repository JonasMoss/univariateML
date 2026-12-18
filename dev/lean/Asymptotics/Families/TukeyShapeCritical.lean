module

public import Asymptotics.Families.TukeyShapeTransfer
public import Asymptotics.Families.TukeyCriticalExpansion
import Asymptotics.Endpoint.GPDCritical
import all Asymptotics.Families.TukeyCriticalPair
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical Tukey likelihood with both endpoints and shape free

A doubled endpoint window supplies clearance for all shifts in the
original window. Combining the shape transfer with the pair expansion
gives the uniform three-coordinate likelihood expansion. The joint
Gaussian limit of the three linear terms is criticalPair_shape_joint.

## Deviations

The true support is (0,2), the true shape is 1/2, and the endpoints
move outwards for positive shifts. This is a local likelihood theorem.
Transferring it to unrestricted maximizers requires localization.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge.Gaussian
namespace Asymptotics.TukeyLambdaRegular.MovingShape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem param_half (L R : ℝ) : param L R (1/2) = pairParam (L,R) := by
  unfold param pairParam pairCenter pairRadius
  simp only [one_div, inv_mul_eq_div]

noncomputable def criticalContrast (sample : IIDSample P (law (subuniformParam (1 / 2))))
    (n : ℕ) (ω : Ω) (z w u : ℝ) :=
  ∑ i : Fin n, (log (density (sample.obs i ω)
    (param (z/criticalRate n) (w/criticalRate n) (1/2+u/√(n : ℝ)))) -
    log (density (sample.obs i ω) (subuniformParam (1/2))))

omit [IsProbabilityMeasure P] in
private theorem contrast_eq (sample : IIDSample P (law (subuniformParam (1 / 2))))
    (n : ℕ) (ω : Ω) (z w u : ℝ) :
    criticalContrast sample n ω z w u = criticalPairContrast sample n ω z w +
      gain (1/2) (1/2+u/√(n : ℝ)) (z/criticalRate n) (w/criticalRate n)
        (fun i : Fin n ↦ sample.obs i ω) := by
  unfold criticalContrast criticalPairContrast gain
  rw [← Fin.sum_univ_eq_sum_range,← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [param_half]
  ring

private theorem clearance {r K d z : ℝ} (hr : 0 < r) (hd : 0 < r * d + -(2 * K)) (hz : |z| ≤ K) :
    1/2*d < d + z/r := by
  rw [← sub_lt_iff_lt_add',lt_div_iff₀ hr]
  nlinarith [(abs_le.mp hz).1]

theorem critical_joint_lan (sample : IIDSample P (law (subuniformParam (1 / 2))))
    {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬∀ z w u : ℝ, |z| ≤ K → |w| ≤ K → |u| ≤ K →
      (∀ i < n, 0 < density (sample.obs i ω)
        (param (z/criticalRate n) (w/criticalRate n) (1/2+u/√(n : ℝ)))) ∧
      |criticalContrast sample n ω z w u -
        (z * (pairTruthScore sample n ω).1 + w * (pairTruthScore sample n ω).2 -
          (z^2+w^2)/2 + shapeQuadratic (by norm_num) sample n ω u)| < ε}) atTop (𝓝 0) := by
  let ν := law (subuniformParam (1/2))
  have hs : (0 : ℝ) < 1/2 := by norm_num
  have h1 : (1/2 : ℝ) < 1 := by norm_num
  let _ : IsProbabilityMeasure ν := boundedCap_probability h1 (subuniformParam_cap hs h1)
  have he : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2
      (fun d ↦ density d (subuniformParam (1/2))) := by
    have h := subuniform_edge_law hs h1
    norm_num at h
    exact h
  have htail := critical_pair_log_expansion he.1 he.2 sample he.1 he.2
    (radiusReflectedSample sample) (show 0 < 2*K by positivity) hε
  have heps := half_pos hε
  have hd : Tendsto (fun n : ℕ ↦ √(n : ℝ) * (K/criticalRate n)) atTop (𝓝 0) := by
    simpa only [← mul_div_assoc, mul_comm K (√(_ : ℝ)),zero_mul,mul_zero, mul_left_comm] using
      GPDJoint.critical_sqrt_ratio.const_mul K
  have hg := transfer_probability hs h1 sample hs h1.le hK heps hd
  have hp := criticalPair_uniform_likelihood sample hK heps
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (pair_bad_union (pair_bad_union hp htail) hg) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [criticalRate_atTop.eventually (eventually_gt_atTop (2*K)),
    shape_window (s := 1/2) (K := K) (by norm_num : (0 : ℝ) < 1/4)] with n hn ht
  have hr : 0 < criticalRate n := lt_trans (by positivity) hn
  apply measure_mono_ae
  filter_upwards [observations hs h1 sample] with ω hx
  intro hbad
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_not,mem_preimage] at h
  obtain ⟨⟨hp',hf⟩,hg'⟩ := h
  apply hbad
  intro z w u hz hw hu
  have h2 : |-(2*K)| ≤ 2*K := by rw [abs_neg,abs_of_pos (by positivity)]
  obtain ⟨hL,hR,_⟩ := hf _ _ h2 h2
  let L := z/criticalRate n
  let R := w/criticalRate n
  have hLR : max |L| |R| ≤ K/criticalRate n := by
    simp only [L,R,max_le_iff,abs_div,abs_of_pos hr]
    exact ⟨div_le_div_of_nonneg_right hz hr.le,div_le_div_of_nonneg_right hw hr.le⟩
  have hb : 0 < 1+(L+R)/2 := by
    obtain ⟨hl,hr'⟩ := max_le_iff.mp (hLR.trans
      (show K/criticalRate n ≤ 1/2 from (div_le_iff₀ hr).mpr (by linarith)))
    linarith [(abs_le.mp hl).1,(abs_le.mp hr').1]
  have ht' : 1/2+u/√(n : ℝ) ∈ Ioo (0 : ℝ) 1 :=
    ⟨by linarith [(ht u hu).1],by linarith [(ht u hu).2]⟩
  have hl (i : Fin n) : 1/2*sample.obs i ω < sample.obs i ω + L :=
    clearance hr (hL i i.2) hz
  have hr' (i : Fin n) : 1/2*(2-sample.obs i ω) < 2-sample.obs i ω + R :=
    clearance hr (hR i i.2) hw
  refine ⟨fun i hi ↦ (density_shift ht'.1 ht'.2 hb ?_).2,?_⟩
  · exact ⟨by linarith [hl ⟨i,hi⟩,(hx i).1],by linarith [hr' ⟨i,hi⟩,(hx i).2]⟩
  have hgain : |gain (1/2) (1/2+u/√(n : ℝ)) L R (fun i : Fin n ↦ sample.obs i ω) -
      shapeQuadratic hs sample n ω u| ≤ ε/2 :=
    le_of_not_gt fun hgt ↦ hg' ⟨u,L,R,hu,hLR,ht',hb,fun i ↦ ⟨hx i,hl i,hr' i⟩,hgt⟩
  rw [contrast_eq,add_sub_add_comm]
  exact (abs_add_le _ _).trans_lt
    ((add_lt_add_of_lt_of_le (hp' z w hz hw).2 hgain).trans_eq (add_halves ε))

end Asymptotics.TukeyLambdaRegular.MovingShape
