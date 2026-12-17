module

public import Asymptotics.Families.NIGIGHeldGeometry
public import Asymptotics.Families.NIGIGHeldCompetitor
public import Asymptotics.Families.NIGIGDecision
public import Asymptotics.Families.NIGLevyEvents
import all Asymptotics.Families.NIGIGReject
import all Asymptotics.Families.NIGLevyReject
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Excluding finite NIG fits with location held at IG truth

The held chart uses the three-dimensional quadratic margin. Lifting its
two noise trials preserves the threshold and permits the four-dimensional
chord comparison even for arbitrarily small positive noise.

## Deviations

This pathwise result assumes a bounded scaled window, a neighborhood
of the projected fit and an inverse score bounded away from zero on
its negative side. The oriented threshold is zero.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion NIGNoiseDecision
open NIGIGApprox NIGSecondIGTrace
open NIGDistinctEscape (nigLog)

local notation "op" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

private theorem normal_component {J : Matrix (Fin 3) (Fin 3) ℝ} (hJ : J.PosDef) (z : E) :
    (op J (fit J 2 z) - z) 2 = max 0 (-inward J 2 z) / J⁻¹ 2 2 := by
  let e : E := EuclideanSpace.single 2 1
  have hinv (u : E) : op J (op J⁻¹ u) = u := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit),map_one]
    rfl
  have hd : op J⁻¹ e 2 = J⁻¹ 2 2 := by
    rw [Matrix.ofLp_toEuclideanCLM]
    change (J⁻¹ *ᵥ Pi.single 2 1) 2 = _
    rw [Matrix.mulVec_single_one]
    rfl
  have he (x : E) : ⟪e, x⟫ = x 2 := by simp [e,EuclideanSpace.inner_single_left]
  change (op J (Face.project e (op J⁻¹ e) (op J⁻¹ z)) - z) 2 = _
  rw [Face.project,he,he,hd,map_add,map_smul,hinv,hinv,add_sub_cancel_left,
    PiLp.smul_apply,smul_eq_mul,show e 2 = 1 by simp [e],mul_one]
  rfl

private theorem overwrite {v : V} (hv : v 2 = 0) (d : ℝ) :
    lift (NIGLevyExpansion.setNoise (lower v) d) = setNoise v d := by
  rw [lift_apply]
  ext i
  fin_cases i <;> first | rfl | exact hv.symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R a : ℝ}

theorem reject (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (ha : 0 < a)
    (s : IIDSample P (law h t)) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, signal s n ω ≤ -a →
      ∀ p : Param, 0 ≤ p.2.1 →
      let v := √(n:ℝ) • shift h t (chart p)
      ‖v‖ ≤ R → ‖lower v - project s n ω‖ < δ →
        ¬ NIGLevySelect.RawFinite true 0 (NIGIGSelect.data s n ω) p := by
  obtain ⟨C,hC,hc⟩ := chord hh ht hR s
  have hJ := (held_scoreMoments hh ht).posDef
  have hj : 0 < (heldInformation h t)⁻¹ 2 2 := (Matrix.posDef_inv_iff.mpr hJ).diag_pos
  obtain ⟨δ,hδ,d,hd,b,hb,hm⟩ := NIGLevyExpansion.step_margin
    (Face.matrixInformation hJ) (div_pos ha hj) hC
  obtain ⟨B,hB,hu⟩ := NIGIGSelect.noise_bound R
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hc,lan hh ht s hB,NIGIGCompetitor.support_window hh ht s] with ω hc hl hs
  filter_upwards [hc,hl b hb,hs B hB,trial_window hh ht hB,eventually_gt_atTop 0]
    with n hc hl hs hw hn hz p hp v hv he hwins
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hv3 : 0 < v 3 :=
    mul_pos (sqrt_pos.mpr hn') (inv_pos.mpr ((abs_nonneg _).trans_lt hwins.1.1.2))
  have hv2 : v 2 = 0 := by
    change √(n:ℝ) * p.2.2.2 = 0
    rw [hwins.1.2 rfl,mul_zero]
  have hproj : project s n ω 2 = 0 := by
    rw [project,(solution hJ 2 _).2.2.2.2.1,max_eq_left]
    exact hz.trans (by linarith)
  have hgrad : a / (heldInformation h t)⁻¹ 2 2 ≤
      (op (heldInformation h t) (project s n ω) - Z s n ω) 2 := by
    rw [project,normal_component hJ]
    exact div_le_div_of_nonneg_right
      (le_max_of_le_right (le_neg.mpr hz)) hj.le
  obtain ⟨hv',hg⟩ := hm _ _ _ hproj hgrad he
  rw [← loss_lift,← loss_lift,overwrite hv2,overwrite hv2] at hg
  let L := fun u ↦ ll s n ω ((√(n:ℝ))⁻¹ • u)
  have he0 := hu v hv 0 ⟨le_rfl,zero_le_one⟩
  have h0 := hl _ he0 le_rfl
  have h1 := hl _ (hu v hv d ⟨hd.1.le,hd.2⟩) hd.1.le
  have hg' : L (setNoise v d) - L (setNoise v 0) + C*d^2 < 0 := by
    unfold L
    linarith only [hg,(abs_le.mp h0).1,(abs_le.mp h1).2]
  have hch := (hc v d hv hv3 hv' hd.2).trans_lt (mul_neg_of_pos_of_neg hv3 hg')
  have hlt : L v < L (setNoise v 0) :=
    sub_neg.mp (neg_of_mul_neg_right hch hd.1.le)
  have hvL : L v = sampleLogLikelihood s nigLog n ω p := by
    unfold L v
    rw [inv_smul_smul₀ (by positivity : √(n:ℝ) ≠ 0),reexpress s hwins.1.1 hp]
  obtain ⟨hH,hT,hr,hrt,_⟩ := hw _ he0 le_rfl
  rw [hvL] at hlt
  have hx (i : ℕ) (hi : i < n) : 0 < s.obs i ω :=
    lt_of_le_of_lt (by positivity) (hs i hi)
  have hw' (q : Param) (hq : q ∈ NIGLevyFit.trials true 0) :
      sampleLogLikelihood s nigLog n ω q ≤ sampleLogLikelihood s nigLog n ω p := by
    simpa only [NIGIGSelect.data_ll] using hwins.2 q hq
  have hz2 : ((√(n:ℝ))⁻¹ • setNoise v 0) 2 = 0 := by
    change (√(n:ℝ))⁻¹ * v 2 = 0
    rw [hv2,mul_zero]
  unfold L ll at hlt
  rw [hz2] at hlt
  exact hlt.not_ge (likelihood_le hH hT hr hrt (fun i ↦ s.obs i ω) hx hw')

end Asymptotics.NIGIGHeld
