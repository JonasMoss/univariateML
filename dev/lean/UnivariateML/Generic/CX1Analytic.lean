module

public import Mathlib.Analysis.Analytic.Inverse
public import Mathlib.Analysis.Analytic.Linear
public import Mathlib.Analysis.Analytic.Constructions
public import Mathlib.Analysis.Calculus.Deriv.Comp
public import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Analytic
public import Mathlib.Analysis.Normed.Operator.Banach
public import Mathlib.Analysis.Analytic.IsolatedZeros
public import Mathlib.Analysis.Calculus.FDeriv.Analytic
public import Mathlib.Analysis.Normed.Module.FiniteDimension
import Mathlib.Tactic

/-! Analytic scalar implicit roots and finite zero sets on compact intervals. -/

@[expose] public section

namespace UnivariateML.CX1Analytic

open Set Filter ContinuousLinearMap
open scoped Topology

/-- An analytic score with a nonzero second-coordinate derivative has a
locally analytic second coordinate solving the score equation. -/
theorem implicit_second {Q : ℝ × ℝ → ℝ} {x y c : ℝ}
    (hQ : AnalyticAt ℝ Q (x,y))
    (hc : HasDerivAt (fun t ↦ Q (x,t)) c y) (hc0 : c ≠ 0) :
    ∃ G : ℝ → ℝ, AnalyticAt ℝ G x ∧ G x = y ∧
      ∀ᶠ t in 𝓝 x, Q (t,G t) = Q (x,y) := by
  let a := (x,y)
  let F : ℝ × ℝ → ℝ × ℝ := fun z ↦ (z.1,Q z)
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ ℝ ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a :=
    (fst ℝ ℝ ℝ).hasStrictFDerivAt.prodMk hQ.hasStrictFDerivAt
  have hcol : fderiv ℝ Q a (0,1) = c := by
    have hp : HasDerivAt (fun t : ℝ ↦ (x,t)) (0,1) y :=
      (hasDerivAt_const y x).prodMk (hasDerivAt_id y)
    exact (hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt y hp).unique hc
  let d := fderiv ℝ Q a (1,0)
  have hA (z : ℝ × ℝ) : A z = (z.1,z.1*d+z.2*c) := by
    have hz : z = z.1 • ((1,0) : ℝ × ℝ) + z.2 • ((0,1) : ℝ × ℝ) := by
      ext <;> simp
    change (z.1, fderiv ℝ Q a z) = _
    congr 1
    calc
      _ = fderiv ℝ Q a (z.1 • ((1,0) : ℝ × ℝ) + z.2 • ((0,1) : ℝ × ℝ)) :=
        congrArg (fderiv ℝ Q a) hz
      _ = _ := by rw [map_add,map_smul,map_smul,hcol]; rfl
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot.mpr
    intro z w he
    change A z = A w at he
    rw [hA,hA] at he
    simp only [Prod.mk.injEq] at he
    obtain ⟨h₁,h₂⟩ := he
    rw [h₁] at h₂
    exact Prod.ext h₁ (mul_right_cancel₀ hc0 (add_left_cancel h₂))
  have hsurj : A.range = ⊤ := by
    apply LinearMap.range_eq_top.mpr
    intro z
    refine ⟨(z.1,(z.2-z.1*d)/c),?_⟩
    change A _ = _
    rw [hA]
    simp [hc0]
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) :=
    R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  have hs : R.symm (F a) = a := R.left_inv ha
  let g : ℝ → ℝ × ℝ := fun t ↦ (t,Q a)
  have hg : AnalyticAt ℝ g x := analyticAt_id.prod analyticAt_const
  have hR' : AnalyticAt ℝ R.symm (g x) := hR
  have hGa : AnalyticAt ℝ (fun t ↦ (R.symm (g t)).2) x :=
    analyticAt_snd.comp (hR'.comp (f := g) hg)
  refine ⟨fun t ↦ (R.symm (g t)).2,hGa,congrArg Prod.snd hs,?_⟩
  have ht : F a ∈ R.target := R.mapsTo ha
  have hmem : ∀ᶠ t in 𝓝 x, g t ∈ R.target :=
    hg.continuousAt.eventually (R.open_target.mem_nhds ht)
  filter_upwards [hmem] with t ht'
  have hf : F (R.symm (g t)) = g t := R.right_inv ht'
  have h₁ : (R.symm (g t)).1 = t := congrArg Prod.fst hf
  have h₂ : Q ((R.symm (g t)).1,(R.symm (g t)).2) = Q (x,y) :=
    congrArg Prod.snd hf
  rwa [h₁] at h₂

/-- A nonzero analytic function on a connected domain has finitely many
zeros on each compact subset of the domain. -/
theorem finite_zeros {U K : Set ℝ} {f : ℝ → ℝ}
    (hU : IsPreconnected U) (hK : IsCompact K) (hKU : K ⊆ U)
    (hf : AnalyticOnNhd ℝ f U) (hne : ∃ x ∈ U, f x ≠ 0) :
    {x ∈ K | f x = 0}.Finite := by
  rcases hf.eqOn_zero_or_eventually_ne_zero_of_preconnected hU with h | h
  · obtain ⟨x,hx,hfx⟩ := hne
    exact (hfx (h hx)).elim
  · have h' : {x | f x ≠ 0} ∈ codiscreteWithin K := (codiscreteWithin_mono hKU) h
    have hfin := hK.finite_sdiff_of_mem_codiscreteWithin h'
    exact hfin.subset (fun _ hx ↦ ⟨hx.1, fun h ↦ h hx.2⟩)

end UnivariateML.CX1Analytic

end
