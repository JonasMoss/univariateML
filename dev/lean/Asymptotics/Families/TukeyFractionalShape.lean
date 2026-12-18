module

public import Asymptotics.Edge.RelativeClearance
public import Asymptotics.Families.TukeyFractionalLikelihood
public import Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape increments at fractional Tukey test shifts

At any fixed pair of endpoint test shifts there is a small neighborhood
where the support decisions agree and all feasible shape gains have the
same quadratic approximation. The neighborhood can absorb the change
from inverse affine to physical coordinates.

## Deviations

The neighborhood depends on the error probability. The likelihood
change from moving the endpoints at the true shape is separate.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology Real
open Asymptotics.Endpoint Asymptotics.Edge.Window
namespace Asymptotics.TukeyLambdaRegular.Fractional

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {l : ℝ} {ι : Type*} [Fintype ι]

open MovingShape

def Test (h0 : 0 < l) (s : IIDSample P (law (subuniformParam l)))
    (u v K δ ε : ℝ) (n : ℕ) (w : Ω) : Prop :=
  let r := Edge.scale 1 (1/l) n
  let ok := Edge.feasible r n (fun j ↦ s.obs j w) u ∧
    Edge.feasible r n (fun j ↦ 2-s.obs j w) v
  ∀ z L R : ℝ, |z| ≤ K → |r*L-u| ≤ δ → |r*R-v| ≤ δ →
    (l+z/√(n : ℝ) ∈ Ioo (0 : ℝ) 1 ∧ 0 < 1+(L+R)/2) ∧
    ((∀ i : Fin n, s.obs i w ∈ Ioo (-L) (2+R)) ↔ ok) ∧
    (ok → |gain l (l+z/√(n : ℝ)) L R (fun i : Fin n ↦ s.obs i w) -
      shapeQuadratic h0 s n w z| ≤ ε)

private theorem shifted {r u L : ℝ} (hr : 0 < r) (h : |r * L - u| ≤ 1) :
    |L| ≤ (|u|+1) / r := by
  have hh := abs_add_le (r*L-u) u
  rw [sub_add_cancel,abs_mul,abs_of_pos hr] at hh
  exact (le_div_iff₀' hr).mpr (by linarith)

theorem test_probability (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : ℝ)
    {K ε ρ : ℝ} (hK : 0 < K) (he : 0 < ε) (hp : 0 < ρ) :
    ∃ δ ∈ Ioo (0 : ℝ) 1, ∀ᶠ n in atTop,
      P.real {w | ¬ Test (by linarith) s u v K δ ε n w} ≤ ρ := by
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have h := (subuniform_edge_law h0 h1).1
  let t := subuniformReflectedSample h0 h1 s
  have hρ : 0 < ρ/3 := by positivity
  obtain ⟨a,ha,hA⟩ := Edge.relative_clearance h s u hρ
  obtain ⟨b,hb,hB⟩ := Edge.relative_clearance h t v hρ
  let δ := min a b
  have hd : 0 < δ := lt_min ha.1 hb.1
  have hd1 : δ < 1 := (min_le_left a b).trans_lt ha.2
  let r := Edge.scale 1 (1/l)
  let D := max |u| |v| + 1
  let d n := D / r n
  have hD : 0 < D := by unfold D; positivity
  have hspeed : Tendsto (fun n : ℕ ↦ √(n : ℝ)*d n) atTop (𝓝 0) := by
    apply (speed hl D).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    rw [abs_of_pos (div_pos hD (Edge.scale_pos h hn))]
  have hsmall : Tendsto d atTop (𝓝 0) := by
    simpa [d,r,div_eq_mul_inv] using (Edge.scale_tendsto h).inv_tendsto_atTop.const_mul D
  have hbad := transfer_probability h0 h1 s hd hd1.le hK he hspeed
  have hbad' := (ENNReal.tendsto_toReal (by simp : (0 : ENNReal) ≠ ⊤)).comp hbad
  rw [ENNReal.toReal_zero] at hbad'
  obtain ⟨m,hm,hm'⟩ := exists_between (lt_min h0 (sub_pos.mpr h1))
  refine ⟨δ,⟨hd,hd1⟩,?_⟩
  filter_upwards [hA,hB,hbad'.eventually (gt_mem_nhds hρ),
    hsmall.eventually (gt_mem_nhds (show (0 : ℝ) < 1/2 by norm_num)),
    shape_window (s := l) (K := K) hm,eventually_gt_atTop 0] with n hL hR hG hd' hZ hn
  have hr : 0 < r n := Edge.scale_pos h hn
  have hG' : P.real (MovingShape.data h0 s n ⁻¹' Bad l h0 n δ K (d n) ε) ≤ ρ/3 := hG.le
  refine le_trans ?_ (((add_le_add (add_le_add hL hR) hG').trans (by linarith)))
  refine le_trans (measureReal_mono ?_) ((measureReal_union_le _ _).trans
    (add_le_add (measureReal_union_le _ _) le_rfl))
  intro w hw
  by_contra hf
  obtain ⟨hpair,hgood⟩ := not_or.mp hf
  obtain ⟨ha',hb'⟩ := not_or.mp hpair
  have hx : Edge.Clear (r n) u a n (fun j ↦ s.obs j w) := not_not.mp ha'
  have hy : Edge.Clear (r n) v b n (fun j ↦ 2-s.obs j w) := not_not.mp hb'
  apply hw
  intro z L R hz hleft hright
  have hleft' : |r n*L-u| ≤ a := hleft.trans (min_le_left _ _)
  have hright' : |r n*R-v| ≤ b := hright.trans (min_le_right _ _)
  have hLR : max |L| |R| ≤ d n :=
    max_le ((shifted hr (hleft.trans hd1.le)).trans
      (div_le_div_of_nonneg_right (by unfold D; gcongr; exact le_max_left _ _) hr.le))
      ((shifted hr (hright.trans hd1.le)).trans
        (div_le_div_of_nonneg_right (by unfold D; gcongr; exact le_max_right _ _) hr.le))
  have ht : l+z/√(n : ℝ) ∈ Ioo (0 : ℝ) 1 := by
    obtain ⟨hl',hr'⟩ := hZ z hz
    obtain ⟨hm1,hm2⟩ := lt_min_iff.mp hm'
    constructor <;> linarith
  have hrad : 0 < 1+(L+R)/2 := by
    obtain ⟨hL',hR'⟩ := max_le_iff.mp (hLR.trans hd'.le)
    linarith [(abs_le.mp hL').1,(abs_le.mp hR').1]
  refine ⟨⟨ht,hrad⟩,⟨fun hall ↦ ?_,fun hok i ↦ ?_⟩,fun hok ↦ ?_⟩
  · constructor
    · apply (hx.stable hleft').mp
      intro i hi
      have := (hall ⟨i,hi⟩).1
      rw [← mul_add]
      exact mul_pos hr (by simpa using neg_lt_iff_pos_add.mp this)
    · apply (hy.stable hright').mp
      intro i hi
      have hh : s.obs i w < 2+R := (hall ⟨i,hi⟩).2
      rw [← mul_add]
      exact mul_pos hr (by linarith)
  · have hL' := (hx.stable hleft').mpr hok.1 i i.isLt
    have hR' := (hy.stable hright').mpr hok.2 i i.isLt
    rw [← mul_add] at hL' hR'
    have := pos_of_mul_pos_right hL' hr.le
    have := pos_of_mul_pos_right hR' hr.le
    constructor <;> linarith
  · apply le_of_not_gt
    intro hfail
    apply hgood
    refine ⟨z,L,R,hz,hLR,ht,hrad,fun i ↦ ?_,hfail⟩
    have hp := (hx i i.isLt).1
    have hq := (hy i i.isLt).1
    refine ⟨⟨hp,sub_pos.mp hq⟩,?_,?_⟩
    · exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right (min_le_left a b) hp.le)
        (hx.gap hr hleft' hok.1 i i.isLt)
    · exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right (min_le_right a b) hq.le)
        (hy.gap hr hright' hok.2 i i.isLt)

end Asymptotics.TukeyLambdaRegular.Fractional
