module

public import Asymptotics.Families.TukeyFractionalLocation
public import Asymptotics.Basic.Argmax
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment for translations of a bounded unimodal Tukey law

A fixed compact interval contains every translation with positive sample
likelihood on data from the standardized support. Strict decrease of the
score gives uniqueness even for a single observation.

## Deviations

Both scale and shape are held. The true support is (0,2), the parameter
is translation from its true location, and the shape is in (0,1).
-/

public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.TukeyLambdaRegular

variable {l : ℝ}

/-- A single data rule is measurable and gives the unique global
maximizer on every nonempty sample from the true open support. -/
theorem location_rule (hl : 0 < l) (h1 : l < 1) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → ℝ, Measurable f ∧ ∀ x, 0 < n → (∀ i, x i ∈ Ioo (0:ℝ) 2) →
      ∀ t, (∏ i, density (x i) (fractionalLocationParam l (f x))) ≤
        ∏ i, density (x i) (fractionalLocationParam l t) → t = f x := by
  let L (x : Fin n → ℝ) (t : ℝ) := ∏ i, density (x i) (fractionalLocationParam l t)
  have hp : Continuous (fractionalLocationParam l) := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_const.add continuous_id
    · exact continuous_const
    · exact continuous_const
  have hL : Continuous (fun p : (Fin n → ℝ) × ℝ ↦ L p.1 p.2) := by
    unfold L
    apply continuous_finsetProd
    intro i _
    exact (boundedCap_density_joint h1).comp_continuous
      (((continuous_apply i).comp continuous_fst).prodMk (hp.comp continuous_snd))
      (fun p : (Fin n → ℝ) × ℝ ↦ ⟨trivial, fractionalLocation_cap hl h1 p.2⟩)
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_on_compact (F := L)
    (I := Icc (-2) 2) isCompact_Icc ⟨0, by norm_num⟩ hL
  refine ⟨f,hf,?_⟩
  intro x hn hx t ht
  let D := ⋂ i, Ioo (x i - 2) (x i)
  have hd {u : ℝ} (hu : u ∈ D) (i : Fin n) : x i ∈ Ioo u (2+u) := by
    obtain ⟨h,k⟩ := mem_iInter.mp hu i
    exact ⟨k, by linarith⟩
  have hzero : 0 < L x 0 := Finset.prod_pos fun i _ ↦
    fractionalLocation_pos hl h1 (by simpa using hx i)
  have hpos : 0 < L x (f x) := hzero.trans_le ((hm x).2 (by norm_num))
  have hmem (u : ℝ) (hu : 0 < L x u) : u ∈ D := by
    refine mem_iInter.mpr fun i ↦ ?_
    by_contra h
    have hz : density (x i) (fractionalLocationParam l u) = 0 :=
      boundedCap_density_off_image h1 (fractionalLocation_cap hl h1 u) (by
        rw [fractionalLocation_image hl]
        exact fun he ↦ h ⟨by linarith [he.2],he.1⟩)
    exact hu.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  have hsub : D ⊆ Icc (-2:ℝ) 2 := by
    intro u hu
    let i : Fin n := ⟨0,hn⟩
    exact ⟨by linarith [(hx i).1,(hd hu i).2], by linarith [(hx i).2,(hd hu i).1]⟩
  let A (u : ℝ) := ∑ i, log (density (x i) (fractionalLocationParam l u))
  have hlp (u : ℝ) (hu : u ∈ D) : log (L x u) = A u :=
    log_prod fun i _ ↦ (fractionalLocation_pos hl h1 (hd hu i)).ne'
  have hder (u : ℝ) (hu : u ∈ D) :
      HasDerivAt A (∑ i, fractionalLocScore l hl (x i-u)) u :=
    HasDerivAt.fun_sum fun i _ ↦ fractionalLocScore_deriv hl h1 (hd hu i)
  have hconc : StrictConcaveOn ℝ D A := by
    apply StrictAntiOn.strictConcaveOn_of_deriv (convex_iInter fun _ ↦ convex_Ioo _ _)
      (fun u hu ↦ (hder u hu).continuousAt.continuousWithinAt)
    intro u hu v hv huv
    rw [(hder u (interior_subset hu)).deriv, (hder v (interior_subset hv)).deriv]
    exact Finset.sum_lt_sum_of_nonempty ⟨⟨0,hn⟩,Finset.mem_univ _⟩ fun i _ ↦
      fractionalLocScore_antitone hl h1 (x i) (mem_iInter.mp (interior_subset hu) i)
        (mem_iInter.mp (interior_subset hv) i) huv
  have hm' (u : ℝ) (hu : L x (f x) ≤ L x u) : IsMaxOn A D u := by
    intro v hv
    change A v ≤ A u
    rw [← hlp v hv, ← hlp u (hmem u (hpos.trans_le hu))]
    exact log_le_log (Finset.prod_pos fun i _ ↦ fractionalLocation_pos hl h1 (hd hv i))
      (((hm x).2 (hsub hv)).trans hu)
  exact hconc.eq_of_isMaxOn (hm' t ht) (hm' (f x) le_rfl) (hmem t (hpos.trans_le ht))
    (hmem _ hpos)

/-- The exact-fit premise in the location limit is inhabited for all
positive sample sizes, including n = 1. -/
theorem fractionalLocation_exists {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (hl : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l))) :
    ∃ m, FractionalLocationFits s m := by
  choose f hf hm using location_rule hl h1
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hobs (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n fun i ↦ obs i ω, fun n ↦
    (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hobs i)⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hs : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo (0:ℝ) 2 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioo.mem).mpr (subuniform_support hl h1)
  filter_upwards [he,hs] with ω hω hx t
  simp only [hω]
  by_contra! h
  have heq := hm n (fun i ↦ obs i ω) hn (fun i ↦ hω i ▸ hx i) t h.le
  exact h.ne (by rw [heq])

end Asymptotics.TukeyLambdaRegular
