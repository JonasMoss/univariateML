module

public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamLikelihood
import all UnivariateML.Family.AE10TukeyLambda

set_option linter.style.header false

/-!
# Joint continuity of the Tukey log likelihood curvature

The quantile formula is continuous jointly in the parameters and the probability,
including shape zero. For observed data the interior inverse quantile transfers
this continuity to a neighborhood of each interior observation.

## Deviations

The result applies pointwise on the open probability interval. It gives no
uniform bound as a support endpoint is approached.
-/

@[expose] public section

open Real Set
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V} {u : ℝ}

noncomputable def observedHessian (v w : V) (x : ℝ) (q : V) :=
  curvature q v w (probCoord x q)

theorem curvature_continuous (hs : 0 < p 1) (v w : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : V × ℝ ↦ curvature z.1 v w z.2) (p, u) := by
  have hq (i : Fin 3) : ContinuousAt (fun z : V × ℝ ↦ z.1 i) (p, u) :=
    ((PiLp.continuous_apply 2 _ i).comp continuous_fst).continuousAt
  have hp : ContinuousAt (fun z : V × ℝ ↦ (z.1 2, z.2)) (p, u) :=
    (hq 2).prodMk_nhds continuousAt_snd
  have hQA : AnalyticAt ℝ (fun z : ℝ × ℝ ↦ Q z.1 z.2) (p 2, u) :=
    UnivariateML.AE4TukeyLambda.quantileExtended_analytic _ _ hu
  have hQ : ContinuousAt (fun z : V × ℝ ↦ Q (z.1 2) z.2) (p, u) :=
    hQA.continuousAt.comp_of_eq hp rfl
  have hjet (j : ℕ) : ContinuousAt (fun z : V × ℝ ↦ jet j (z.1 2) z.2) (p, u) :=
    (jet_analytic hu j (p 2)).continuousAt.comp_of_eq hp rfl
  have ha : ContinuousAt (fun z : V × ℝ ↦ z.2) (p, u) := continuousAt_snd
  have hb : ContinuousAt (fun z : V × ℝ ↦ 1 - z.2) (p, u) := continuousAt_const.sub ha
  have hL := ha.log hu.1.ne'
  have hR := hb.log (sub_pos.mpr hu.2).ne'
  have he (a : ℝ) : ContinuousAt (fun z : V × ℝ ↦ z.1 2 - a) (p, u) :=
    (hq 2).sub continuousAt_const
  have ha' (a : ℝ) := ha.rpow (he a) (Or.inl hu.1.ne')
  have hb' (a : ℝ) := hb.rpow (he a) (Or.inl (sub_pos.mpr hu.2).ne')
  have hj : ContinuousAt (fun z : V × ℝ ↦ jac (z.1 2) z.2) (p, u) :=
    (ha' 1).add (hb' 1)
  have hjL : ContinuousAt (fun z : V × ℝ ↦ jacL (z.1 2) z.2) (p, u) :=
    ((ha' 1).mul hL).add ((hb' 1).mul hR)
  have hjLL : ContinuousAt (fun z : V × ℝ ↦ jacLL (z.1 2) z.2) (p, u) :=
    ((ha' 1).mul (hL.pow 2)).add ((hb' 1).mul (hR.pow 2))
  have hjLU : ContinuousAt (fun z : V × ℝ ↦ jacLU (z.1 2) z.2) (p, u) :=
    ((ha' 2).sub (hb' 2)).add ((he 1).mul (((ha' 2).mul hL).sub ((hb' 2).mul hR)))
  have hjU : ContinuousAt (fun z : V × ℝ ↦ jacU (z.1 2) z.2) (p, u) :=
    (he 1).mul ((ha' 2).sub (hb' 2))
  have hjUU : ContinuousAt (fun z : V × ℝ ↦ jacUU (z.1 2) z.2) (p, u) :=
    ((he 1).mul (he 2)).mul ((ha' 3).add (hb' 3))
  have hjp := jac_pos (l := p 2) hu
  have hA (a : V) : ContinuousAt (fun z : V × ℝ ↦ ratioA z.1 a z.2) (p, u) :=
    (continuousAt_const.div (hq 1) hs.ne').add (continuousAt_const.mul (hjL.div hj hjp.ne'))
  have hB : ContinuousAt (fun z : V × ℝ ↦ ratioB z.1 z.2) (p, u) := hjU.div hj hjp.ne'
  have hC (a : V) : ContinuousAt (fun z : V × ℝ ↦ ratioC z.1 a z.2) (p, u) :=
    ((continuousAt_const.div (hq 1) hs.ne').mul hB).add
      (continuousAt_const.mul (hjLU.div hj hjp.ne'))
  have hD : ContinuousAt (fun z : V × ℝ ↦ ratioD z.1 z.2) (p, u) := hjUU.div hj hjp.ne'
  have hAA : ContinuousAt (fun z : V × ℝ ↦ ratioAA z.1 v w z.2) (p, u) :=
    ((continuousAt_const.div (hq 1) hs.ne').mul (hjL.div hj hjp.ne')).add
      (continuousAt_const.mul (hjLL.div hj hjp.ne'))
  have hF (a : V) : ContinuousAt (fun z : V × ℝ ↦ flux z.1 a z.2) (p, u) :=
    ((continuousAt_const.add (continuousAt_const.mul hQ)).add
      (((hq 1).mul continuousAt_const).mul (hjet 1))).div ((hq 1).mul hj) (mul_pos hs hjp).ne'
  have hF₂ : ContinuousAt (fun z : V × ℝ ↦ flux₂ z.1 v w z.2) (p, u) :=
    ((continuousAt_const.mul (hjet 1)).add
      ((((hq 1).mul continuousAt_const).mul continuousAt_const).mul (hjet 2))).div
        ((hq 1).mul hj) (mul_pos hs hjp).ne'
  unfold curvature
  fun_prop

theorem observedHessian_continuous (hs : 0 < p 1) (v w : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : ℝ × V ↦ observedHessian v w (physical p z.1) z.2) (u, p) := by
  have hf : ContinuousAt (fun z : ℝ × V ↦ z.1) (u, p) := continuousAt_fst
  have hg : ContinuousAt (fun z : ℝ × V ↦ z.2) (u, p) := continuousAt_snd
  have hx := hg.prodMk_nhds ((physical_deriv (p := p) hu).continuousAt.comp_of_eq hf rfl)
  have hy := (probCoord_joint_analytic hs hu).continuousAt.comp_of_eq hx rfl
  have he : (p, probCoord (physical p u) p) = (p, u) :=
    Prod.ext rfl (probCoord_physical hs hu)
  have h := (curvature_continuous hs v w hu).comp_of_eq (hg.prodMk_nhds hy) he
  exact h

end Asymptotics.TukeyLambdaRegular.Seam

end
