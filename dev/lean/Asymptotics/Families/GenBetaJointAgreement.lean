module

public import Asymptotics.Families.GenBetaJointCurvature
public import Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Local agreement on beta coordinate slices

An affine inclusion of any subset of power and lower shape coordinates
preserves strict concavity. On the resulting high-probability event,
one local maximum excludes all other feasible points in a common
neighborhood with likelihood at least as large.

## Deviations

The upper shape is held above one. Both fits must already lie near
truth and be feasible. The endpoint is centered in negative log scale.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJointAgreement

open GenBetaPowerLocal GenBetaMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable abbrev nuisance (p : V) (e : Fin k ↪ Fin 3) (v : F) :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) v

theorem continuous_nuisance (p : V) (e : Fin k ↪ Fin 3) : Continuous (nuisance p e) := by
  unfold nuisance Held.chart
  fun_prop

theorem held_shape (p : V) (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (v : F) :
    nuisance p e v 2 = p 2 :=
  Held.chart_held e p v (fun ⟨i,hi⟩ ↦ he i hi)

theorem free_nuisance (p : V) (e : Fin k ↪ Fin 3) (v : F) :
    Held.freeTruth e (nuisance p e v) = v := by
  ext i
  exact Held.chart_free e p v i

theorem nuisance_truth (p : V) (e : Fin k ↪ Fin 3) :
    nuisance p e (Held.freeTruth e p) = p := by
  simp [nuisance, Held.chart]

private noncomputable def pack (p : V) (e : Fin k ↪ Fin 3) (z : ℝ × F) : V :=
  !₂[z.1, nuisance p e z.2 0, nuisance p e z.2 1]

private theorem continuous_pack (p : V) (e : Fin k ↪ Fin 3) : Continuous (pack p e) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact (PiLp.continuous_apply 2 _ 0).comp ((continuous_nuisance p e).comp continuous_snd)
  · exact (PiLp.continuous_apply 2 _ 1).comp ((continuous_nuisance p e).comp continuous_snd)

private theorem recover (p : V) (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (z : ℝ × F) :
    (!₂[pack p e z 1, pack p e z 2, p 2] : V) = nuisance p e z.2 := by
  ext i
  fin_cases i
  · rfl
  · rfl
  · exact (held_shape p e he z.2).symm

private theorem pack_injective (p : V) (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) :
    Function.Injective (pack p e) := by
  intro x y h
  refine Prod.ext (congrArg (fun v : V ↦ v 0) h) ?_
  have hn : nuisance p e x.2 = nuisance p e y.2 := by
    rw [← recover p e he x, ← recover p e he y, h]
  rw [← free_nuisance p e x.2, hn, free_nuisance]

private theorem pack_affine (p : V) (e : Fin k ↪ Fin 3) (x y : ℝ × F)
    {a b : ℝ} (hab : a + b = 1) :
    pack p e (a • x + b • y) = a • pack p e x + b • pack p e y := by
  have hn : nuisance p e (a • x.2 + b • y.2) = a • nuisance p e x.2 + b • nuisance p e y.2 := by
    unfold nuisance Held.chart
    simp only [map_sub, map_add, map_smul]
    rw [show b = 1 - a by linarith]
    module
  ext i
  fin_cases i
  · rfl
  · exact congrArg (fun v : V ↦ v 0) hn
  · exact congrArg (fun v : V ↦ v 1) hn

private theorem restrict (p : V) (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2)
    {K : Set V} {f : V → ℝ} (hc : StrictConcaveOn ℝ K f) :
    StrictConcaveOn ℝ (pack p e ⁻¹' K) (f ∘ pack p e) := by
  constructor
  · intro x hx y hy a b ha hb hab
    rw [mem_preimage, pack_affine p e x y hab]
    exact hc.1 hx hy ha hb hab
  · intro x hx y hy hne a b ha hb hab
    simp only [Function.comp_apply, pack_affine p e x y hab]
    exact hc.2 hx hy (fun h ↦ hne (pack_injective p e he h)) ha hb hab

/-- A feasible local maximum near truth is the only nearby candidate
with likelihood at least as large, even with additional nuisance holds. -/
theorem agreement (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ x m : ℝ × F,
      dist x (0, Held.freeTruth e p) < r → dist m (0, Held.freeTruth e p) < r →
      (∀ i : Fin n, x.1 < s.obs i ω) → (∀ i : Fin n, m.1 < s.obs i ω) →
      IsLocalMax (fun z : ℝ × F ↦ ∑ i ∈ Finset.range n,
        logKernel (nuisance p e z.2) (s.obs i ω - z.1)) x →
      (∑ i : Fin n, logKernel (nuisance p e x.2) (s.obs i ω - x.1)) ≤
        (∑ i : Fin n, logKernel (nuisance p e m.2) (s.obs i ω - m.1)) → x = m := by
  obtain ⟨R,hR,G,hG,_,hc⟩ := GenBetaJointCurvature.strictConcave_event_all hp hq s
  have ht : pack p e (0, Held.freeTruth e p) = !₂[0, p 0, p 1] := by
    simp only [pack, nuisance_truth]
  obtain ⟨r,hr,hb⟩ := Metric.continuousAt_iff.mp
    (continuous_pack p e |>.continuousAt (x := (0, Held.freeTruth e p))) R hR
  rw [ht] at hb
  refine ⟨r,hr,G,hG,fun n ω hw x m hx hm hxf hmf hl hle ↦ ?_⟩
  have h := restrict p e he (hc n ω hw)
  have hfun : (fun z : V ↦ ∑ i : Fin n,
      logKernel !₂[z 1, z 2, p 2] (s.obs i ω - z 0)) ∘ pack p e =
      fun z ↦ ∑ i : Fin n, logKernel (nuisance p e z.2) (s.obs i ω - z.1) := by
    funext z
    simp only [Function.comp_apply, recover p e he]
    rfl
  rw [hfun] at h
  have hlocal : IsLocalMax (fun z : ℝ × F ↦ ∑ i : Fin n,
      logKernel (nuisance p e z.2) (s.obs i ω - z.1)) x := by
    convert hl using 1
    funext z
    exact Fin.sum_univ_eq_sum_range (fun i ↦ logKernel (nuisance p e z.2) (s.obs i ω - z.1)) n
  by_contra hne
  exact (OneSidedCurvature.beats_of_local h ⟨hb hx,hxf⟩ (hlocal.isLocalMaxOn _)
    ⟨hb hm,hmf⟩ hne).not_ge hle

end Asymptotics.GenBetaJointAgreement
end
