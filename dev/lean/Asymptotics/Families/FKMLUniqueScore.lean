module

public import Asymptotics.Families.FKMLGlobalBase
public import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Spatial log scores for the FKML and diagonal Tukey families

The inverse function theorem applies in the original location, scale,
shape and observation coordinates whenever scale is positive and the
observation lies strictly inside the support. Both shape parameters
are unrestricted, including at zero.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular

namespace Asymptotics.FKMLUnique

def inside : Set (Chart × ℝ) :=
  {z | 0 < z.1.1.2 ∧ ∃ u ∈ Ioo (0 : ℝ) 1, physical z.1 u = z.2}

def ell (z : Chart × ℝ) := log (density z.2 z.1)

def score (z : Chart × ℝ) := deriv (fun y ↦ ell (z.1, y)) z.2

variable {q : Chart} {p x : ℝ} {z : Chart × ℝ}

theorem density_physical (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    density (physical q p) q = weight q p :=
  density_formula hs hp

theorem density_pos (hz : z ∈ inside) : 0 < density z.2 z.1 := by
  obtain ⟨hs, p, hp, he⟩ := hz
  rw [← he, density_physical hs hp]
  exact inv_pos.mpr (mul_pos hs (slopeQ_pos _ _ hp))

theorem physical_analytic (hp : z.2 ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (fun w : Chart × ℝ ↦ physical w.1 w.2) z := by
  have h : AnalyticAt ℝ (fun w : Chart × ℝ ↦ w.1.1) z := analyticAt_fst.comp analyticAt_fst
  have k : AnalyticAt ℝ (fun w : Chart × ℝ ↦ w.1.2) z := analyticAt_snd.comp analyticAt_fst
  exact (analyticAt_fst.comp h).add ((analyticAt_snd.comp h).mul
    ((tail_analytic (analyticAt_snd.comp k) (analyticAt_const.sub analyticAt_snd)
        (sub_pos.mpr hp.2)).sub
      (tail_analytic (analyticAt_fst.comp k) analyticAt_snd hp.1)))

open ContinuousLinearMap in
theorem inverse (hz : z ∈ inside) :
    ∃ G : Chart × ℝ → ℝ, AnalyticAt ℝ G z ∧
      ∀ᶠ w in 𝓝 z, 0 < w.1.1.2 ∧ G w ∈ Ioo (0 : ℝ) 1 ∧ physical w.1 (G w) = w.2 := by
  obtain ⟨q, x⟩ := z
  obtain ⟨hs, p, hp, heq⟩ := hz
  change physical q p = x at heq
  subst x
  let a : Chart × ℝ := (q, p)
  let Q := fun w : Chart × ℝ ↦ physical w.1 w.2
  let F : Chart × ℝ → Chart × ℝ := fun w ↦ (w.1, Q w)
  have hQ : AnalyticAt ℝ Q a := physical_analytic hp
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ Chart ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ Chart ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  have hc : 0 < fderiv ℝ Q a (0, 1) := by
    have path : HasDerivAt (fun u : ℝ ↦ (q, u)) (0, 1) p :=
      (hasDerivAt_const p _).prodMk (hasDerivAt_id p)
    have hd : HasDerivAt (physical q) (fderiv ℝ Q a (0, 1)) p :=
      hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt p path
    rw [hd.unique (physical_deriv q hp)]
    exact mul_pos hs (slopeQ_pos _ _ hp)
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot'.mpr
    intro z hz
    change (z.1, fderiv ℝ Q a z) = (0, 0) at hz
    have h₁ : z.1 = 0 := congrArg Prod.fst hz
    have h₂ : fderiv ℝ Q a z = 0 := congrArg Prod.snd hz
    have hz' : z = z.2 • ((0, 1) : Chart × ℝ) := by ext <;> simp [h₁]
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
  let G := fun w ↦ (R.symm w).2
  have hg : AnalyticAt ℝ G (F a) := analyticAt_snd.comp hR
  have hg₀ : G (F a) = p := congrArg Prod.snd (show R.symm (F a) = a from R.left_inv ha)
  refine ⟨G, hg, ?_⟩
  change ∀ᶠ w in 𝓝 (F a), _
  have hc' : ContinuousAt (fun w : Chart × ℝ ↦ w.1.1.2) (F a) := by fun_prop
  filter_upwards [R.open_target.mem_nhds (R.mapsTo ha),
    hg.continuousAt.eventually (isOpen_Ioo.mem_nhds (hg₀.symm ▸ hp : G (F a) ∈ Ioo (0 : ℝ) 1)),
    hc'.eventually (lt_mem_nhds hs)] with w hh hu hw
  have hEq : F (R.symm w) = w := R.right_inv hh
  have h₁ : (R.symm w).1 = w.1 := (congrArg Prod.fst hEq : (F (R.symm w)).1 = w.1)
  have h₂ : physical (R.symm w).1 (G w) = w.2 := congrArg Prod.snd hEq
  exact ⟨hw, hu, h₁ ▸ h₂⟩

theorem isOpen_inside : IsOpen inside := by
  apply isOpen_iff_mem_nhds.mpr
  intro z hz
  obtain ⟨G, _, he⟩ := inverse hz
  filter_upwards [he] with w hw
  exact ⟨hw.1, G w, hw.2⟩

theorem ell_analytic (hz : z ∈ inside) : AnalyticAt ℝ ell z := by
  obtain ⟨G, hg, he⟩ := inverse hz
  have hp := he.self_of_nhds.2.1
  have h : AnalyticAt ℝ (fun w : Chart × ℝ ↦ w.1.1) z := analyticAt_fst.comp analyticAt_fst
  have k : AnalyticAt ℝ (fun w : Chart × ℝ ↦ w.1.2) z := analyticAt_snd.comp analyticAt_fst
  have hd : AnalyticAt ℝ (fun w : Chart × ℝ ↦ w.1.1.2 * slopeQ w.1.2.1 w.1.2.2 (G w)) z :=
    (analyticAt_snd.comp h).mul
      ((pow_analytic hg ((analyticAt_fst.comp k).sub analyticAt_const) hp.1).add
        (pow_analytic (analyticAt_const.sub hg) ((analyticAt_snd.comp k).sub analyticAt_const)
          (sub_pos.mpr hp.2)))
  apply ((analyticAt_log (mul_pos hz.1 (slopeQ_pos _ _ hp))).comp (x := z) (f := fun w : Chart × ℝ ↦ w.1.1.2 * slopeQ w.1.2.1 w.1.2.2 (G w)) hd).neg.congr
  filter_upwards [he] with w hw
  have hw' := density_physical hw.1 hw.2.1
  rw [hw.2.2] at hw'
  rw [ell, hw', weight, log_inv]
  rfl

private theorem ell_column (hz : z ∈ inside) :
    HasDerivAt (fun y ↦ ell (z.1, y)) (fderiv ℝ ell z (0, 1)) z.2 := by
  have path : HasDerivAt (fun u : ℝ ↦ (z.1, u)) (0, 1) z.2 :=
    (hasDerivAt_const z.2 _).prodMk (hasDerivAt_id z.2)
  exact (ell_analytic hz).differentiableAt.hasFDerivAt.comp_hasDerivAt z.2 path

theorem ell_deriv (hx : (q, x) ∈ inside) :
    HasDerivAt (fun y ↦ ell (q, y)) (score (q, x)) x :=
  (ell_column hx).differentiableAt.hasDerivAt

theorem score_analytic (hz : z ∈ inside) : AnalyticAt ℝ score z := by
  apply (((ContinuousLinearMap.apply ℝ ℝ ((0, 1) : Chart × ℝ)).analyticAt _).comp
    (x := z) (ell_analytic hz).fderiv).congr
  filter_upwards [isOpen_inside.mem_nhds hz] with w hw
  exact (ell_column hw).deriv.symm

end Asymptotics.FKMLUnique
