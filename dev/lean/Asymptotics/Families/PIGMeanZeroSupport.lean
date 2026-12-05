module

public import Asymptotics.Families.PIGRegular
public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.HeldSweepPIG
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal Matrix

namespace Asymptotics.PIGMeanZeroSupport

open PIGRegular

noncomputable def parameter (μ lam : ℝ) : Parameter := WithLp.toLp 2 ![μ,lam]
noncomputable def laws (lam : ℝ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ μ > 0, q = ⟨law (parameter μ lam), inferInstance⟩}

noncomputable def zeroLaw : ProbabilityMeasure ℕ := ⟨Measure.dirac 0, inferInstance⟩

noncomputable def radius (lam : ℝ) := 1-exp (-sqrt (2*lam))

theorem radius_pos {lam : ℝ} (hl : 0<lam) : 0<radius lam := by
  unfold radius
  have h := exp_lt_one_iff.mpr (neg_neg_of_pos (sqrt_pos.mpr (by positivity : 0<2*lam)))
  linarith

/-- A genuine family chart in the probability of a nonzero count. -/
theorem leakage_chart {lam : ℝ} (hl : 0<lam) :
    ∀ q∈Ioo 0 (radius lam), ∃ μ∈laws lam, (μ : Measure ℕ).real {0}=1-q := by
  intro q hq
  have hsmall : exp (-sqrt (2*lam)) < 1-q := by
    have h := hq.2
    change q < 1-exp (-sqrt (2*lam)) at h
    linarith
  have hpos : 0<1-q := (exp_pos _).trans hsmall
  let d := -log (1-q)
  have hd : d∈Ioo 0 (sqrt (2*lam)) := by
    refine ⟨neg_pos.mpr (log_neg hpos (by linarith [hq.1])), ?_⟩
    have h := log_lt_log (exp_pos _) hsmall
    rw [log_exp] at h
    dsimp [d]
    linarith
  obtain ⟨μ,hμ,he⟩ := (UnivariateML.HeldSweepPIG.held_shape_gap_bijOn hl).surjOn hd
  have hp : parameter μ lam ∈ domain := ⟨hμ,hl⟩
  refine ⟨⟨law (parameter μ lam),inferInstance⟩,⟨μ,hμ,rfl⟩,?_⟩
  change (law (parameter μ lam)).real {0} = 1-q
  rw [singleton hp, mass_zero]
  change exp (lam/μ - sqrt ((lam/μ)^2-2*lam*(-1))) = _
  rw [show (lam/μ)^2-2*lam*(-1)=2*lam+(lam/μ)^2 by ring]
  rw [show lam/μ-sqrt (2*lam+(lam/μ)^2) = -d by linarith only [he]]
  dsimp [d]
  rw [neg_neg,exp_log hpos]

/-- Every true sample is zero and the unique maximizing closure law
is the atom. The finite positive-mean family does not attain it. -/
theorem mean_zero_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {lam : ℝ} (hl : 0<lam) (s : IIDSample P (Measure.dirac (0:ℕ)))
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : ℕ, s.obs i ω=0) ∧
      (∀ μ∈closure (laws lam),
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure (laws lam)) μ ↔ μ=zeroLaw) ∧
      2 * log (sSup (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closure (laws lam)) /
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) zeroLaw) = 0 :=
  Lattice.atom_chart_exact 0 s hn (laws lam) zeroLaw rfl (radius lam) (radius_pos hl) (leakage_chart hl)

theorem mean_zero_not_attained {lam : ℝ} (hl : 0<lam) {n : ℕ} (hn : 0<n) :
    IsLUB ((fun μ ↦ UnivariateML.HeldSweepPIG.zeroLikelihood n μ lam) '' Ioi (0:ℝ)) 1 ∧
    ∀ μ>0, UnivariateML.HeldSweepPIG.zeroLikelihood n μ lam < 1 :=
  (UnivariateML.HeldSweepPIG.held_shape_all_zero hn hl).2

/-- An alternative with intensity h/n exists in the actual held-shape
model; the count has the uniform Poisson approximation bound. -/
theorem mean_zero_local_tv {lam : ℝ} (hl : 0<lam) (n : ℕ) (hn : 0<n)
    (h : ℝ≥0) (hh : 0<h) (hsmall : (h:ℝ)/n<radius lam) :
    ∃ μ∈laws lam, ∀ {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
      (s : IIDSample P (μ:Measure ℕ)),
      Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n, Lattice.escapeMark {0} (s.obs i ω)))
        (poissonMeasure h) ((h:ℝ)^2/n) := by
  obtain ⟨μ,hμ,hm⟩ := leakage_chart hl ((h:ℝ)/n)
    ⟨div_pos (by exact_mod_cast hh) (by exact_mod_cast hn),hsmall⟩
  refine ⟨μ,hμ,?_⟩
  intro Ω _ P _ s
  exact Lattice.singleton_leakage_tv s 0 n hn h h le_rfl hm

end Asymptotics.PIGMeanZeroSupport
end
