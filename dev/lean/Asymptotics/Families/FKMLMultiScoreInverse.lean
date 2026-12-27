module

public import Asymptotics.Families.FKMLRegularLikelihood
public import Asymptotics.Families.FKMLFractionalTail
import all Asymptotics.Families.FKMLWindows
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Analytic inverse of the normalized FKML endpoint gap

## Deviations
Issue #114. The independent input variables are shape, opposite shape,
gap, relative power and a positive gap multiplier. The original
probability is recovered on the power relation between the inputs.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed.MultiEdge

abbrev E := ℝ × ℝ × ℝ × ℝ × ℝ

def base (t r : ℝ) : E := (t, r, 0, 0, 1)

def T (r u : ℝ) :=
  dslope log 1 (1 - u) * dslope exp 0 (log (1 - u) * r)

def equation (e : E) (z : ℝ) :=
  z ^ e.1 + e.1 * e.2.2.2.1 * z * T e.2.1 (e.2.2.1 * e.2.2.2.1 * z)

variable {a t r h H z c : ℝ}

theorem opposite_eq (r : ℝ) {u : ℝ} (hu : u < 1) : tail r (1 - u) = u * T r u := by
  have he := sub_smul_dslope Real.log 1 (1 - u)
  simp only [smul_eq_mul, log_one] at he
  rw [tail_eq r (sub_pos.mpr hu), T, ← mul_assoc]
  congr 1
  linarith

theorem T_analytic {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X] {x : X}
    {f g : X → ℝ} (hf : AnalyticAt ℝ f x) (hg : AnalyticAt ℝ g x)
    (hu : g x < 1) : AnalyticAt ℝ (fun y ↦ T (f y) (g y)) x := by
  have hc : AnalyticAt ℝ (fun y ↦ 1 - g y) x := analyticAt_const.sub hg
  have hl := analyticAt_log (sub_pos.mpr hu)
  exact ((hl.dslope 1).comp (x := x) (f := fun y ↦ 1 - g y) hc).mul ((analyticAt_rexp.dslope 0).comp ((hl.comp (x := x) (f := fun y ↦ 1 - g y) hc).mul hf))

theorem gap_eq (ha : 0 < a) (hh : 0 < h) (hH : H = h ^ (1 / a - 1))
    (hz : 0 < z) (hu : h * H * z < 1) (he : equation (a, r, h, H, c) z = c) :
    gap a r (h * H * z) = c * h := by
  have hp : h * H = h ^ (1 / a) := by
    rw [hH, rpow_sub hh, rpow_one]
    field_simp
  have hx : (h * H) ^ a = h := by
    rw [hp, ← rpow_mul hh.le, one_div, inv_mul_cancel₀ ha.ne', rpow_one]
  have hH' : 0 < H := hH.symm ▸ rpow_pos_of_pos hh _
  change (h * H * z) ^ a + a * tail r (1 - h * H * z) = _
  rw [mul_rpow (by positivity) hz.le, hx, opposite_eq r hu]
  change z ^ a + a * H * z * T r (h * H * z) = c at he
  linear_combination h * he

private theorem analytic_Q (t r : ℝ) :
    AnalyticAt ℝ (fun w : E × ℝ ↦ equation w.1 w.2) (base t r, 1) := by
  let p := (base t r, (1 : ℝ))
  have ha : AnalyticAt ℝ (fun w : E × ℝ ↦ w.1.1) p := analyticAt_fst.comp analyticAt_fst
  have hr : AnalyticAt ℝ (fun w : E × ℝ ↦ w.1.2.1) p :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_fst)
  have hh : AnalyticAt ℝ (fun w : E × ℝ ↦ w.1.2.2.1) p :=
    analyticAt_fst.comp (analyticAt_snd.comp (analyticAt_snd.comp analyticAt_fst))
  have hH : AnalyticAt ℝ (fun w : E × ℝ ↦ w.1.2.2.2.1) p :=
    analyticAt_fst.comp (analyticAt_snd.comp (analyticAt_snd.comp (analyticAt_snd.comp analyticAt_fst)))
  have hz : AnalyticAt ℝ (fun w : E × ℝ ↦ w.2) p := analyticAt_snd
  have hpow : AnalyticAt ℝ (fun w : E × ℝ ↦ w.2 ^ w.1.1) p := by
    have hl := (analyticAt_log (show 0 < p.2 by exact one_pos)).comp hz
    apply (analyticAt_rexp.comp (hl.mul ha)).congr
    filter_upwards [hz.continuousAt.eventually (lt_mem_nhds (show 0 < p.2 by exact one_pos))]
      with w hw
    exact (rpow_def_of_pos hw _).symm
  exact hpow.add (((ha.mul hH).mul hz).mul (T_analytic hr ((hh.mul hH).mul hz)
    (by simp [p, base])))

open ContinuousLinearMap in
theorem inverse (ht : 0 < t) (r : ℝ) :
    ∃ Z : E → ℝ, AnalyticAt ℝ Z (base t r) ∧ Z (base t r) = 1 ∧
      ∀ᶠ e in 𝓝 (base t r), 0 < Z e ∧ e.2.2.1 * e.2.2.2.1 * Z e < 1 ∧
        equation e (Z e) = e.2.2.2.2 := by
  let a : E × ℝ := (base t r, 1)
  let Q := fun w : E × ℝ ↦ equation w.1 w.2
  let F := fun w : E × ℝ ↦ (w.1, Q w)
  have hQ : AnalyticAt ℝ Q a := analytic_Q t r
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ E ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ E ℝ).hasStrictFDerivAt.prodMk hQ.hasStrictFDerivAt
  have hc : 0 < fderiv ℝ Q a (0, 1) := by
    have h := hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq (1 : ℝ)
      ((hasDerivAt_const (1 : ℝ) (base t r)).prodMk (hasDerivAt_id' (1 : ℝ))) rfl
    have h' : HasDerivAt (fun z : ℝ ↦ z ^ t) (fderiv ℝ Q a (0, 1)) 1 := by
      simpa [Function.comp_def, Q, equation, base] using h
    rw [h'.unique (Real.hasDerivAt_rpow_const (Or.inl one_ne_zero)), one_rpow, mul_one]
    exact ht
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot'.mpr
    intro z hz
    change (z.1, fderiv ℝ Q a z) = (0, 0) at hz
    have h₁ : z.1 = 0 := congrArg Prod.fst hz
    have h₂ : fderiv ℝ Q a z = 0 := congrArg Prod.snd hz
    have hz' : z = z.2 • ((0, 1) : E × ℝ) := by ext <;> simp [h₁]
    rw [hz', map_smul, smul_eq_mul] at h₂
    exact Prod.ext h₁ ((mul_eq_zero.mp h₂).resolve_right hc.ne')
  have hsurj : A.range = ⊤ :=
    LinearMap.range_eq_top.mpr (LinearMap.injective_iff_surjective.mp
      (LinearMap.ker_eq_bot.mp hinj))
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) := R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  let j : E → E × ℝ := fun e ↦ (e, e.2.2.2.2)
  have hj : AnalyticAt ℝ j (base t r) :=
    analyticAt_id.prod (analyticAt_snd.comp (analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd)))
  have h₀ : j (base t r) = F a := by simp [j, F, Q, a, base, equation]
  let Z := fun e ↦ (R.symm (j e)).2
  rw [← h₀] at hR
  have hg : AnalyticAt ℝ Z (base t r) := analyticAt_snd.comp (hR.comp hj)
  have hz : Z (base t r) = 1 := congrArg Prod.snd (show R.symm (j (base t r)) = a by
    rw [h₀]; exact R.left_inv ha)
  refine ⟨Z, hg, hz, ?_⟩
  have hmem : j (base t r) ∈ R.target := h₀.symm ▸ R.mapsTo ha
  have hs : ContinuousAt (fun e : E ↦ e.2.2.1 * e.2.2.2.1 * Z e) (base t r) := by
    have := hg.continuousAt
    fun_prop
  filter_upwards [hj.continuousAt.eventually (R.open_target.mem_nhds hmem),
    hg.continuousAt.eventually (lt_mem_nhds (show 0 < Z (base t r) by rw [hz]; exact one_pos)),
    hs.eventually (gt_mem_nhds (show (base t r).2.2.1 * (base t r).2.2.2.1 * Z (base t r) < 1
      by simp [base]))] with e he hpos hu
  have hEq : F (R.symm (j e)) = j e := R.right_inv he
  have h₁ : (R.symm (j e)).1 = e := congrArg Prod.fst hEq
  have h₂ : equation (R.symm (j e)).1 (Z e) = e.2.2.2.2 := congrArg Prod.snd hEq
  rw [h₁] at h₂
  exact ⟨hpos, hu, h₂⟩

end Asymptotics.FKMLMixed.MultiEdge
