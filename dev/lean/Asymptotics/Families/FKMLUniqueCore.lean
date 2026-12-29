module

public import UnivariateML.Generic.AEContact
public import UnivariateML.Generic.AEContactIncidence
public import Asymptotics.Families.FKMLUniqueScore
import Mathlib.Tactic

/-!
# Pair incidence with support contacts

Each level either solves an analytic score equation or equals one of four
possible endpoints. The endpoint functions are affine on each fitting domain.
-/

set_option linter.style.header false

@[expose] public section
noncomputable section
open Set Filter MeasureTheory Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal UnivariateML.AEContact

namespace Asymptotics.FKMLUnique

variable {d n : ℕ} {D : Set Chart} {f : ℝ → Chart → ℝ} {w : Fin n → ℕ}

private def edge (b : ℝ) (q : Chart) := q.1.1 + b * q.1.2

private def equation (φ : Sample d → Chart) (k : ℝ) :
    Option (Bool × Bool) → (Sample d × Sample d) × ℝ → ℝ
  | none => fun z ↦ score (φ z.1.1,z.2) - score (φ z.1.2,z.2)
  | some (j,l) => fun z ↦ z.2 - edge (if l then k else -k) (φ (if j then z.1.1 else z.1.2))

private theorem edge_root {φ : Sample d → Chart} (hφ : AnalyticOnNhd ℝ φ univ)
    (u v : Sample d) (k x : ℝ) (j l : Bool)
    (hx : x = edge (if l then k else -k) (φ (if j then u else v))) :
    ∃ b, AnalyticAt ℝ (equation φ k b) ((u,v),x) ∧ equation φ k b ((u,v),x) = 0 ∧
      ¬ ∀ᶠ t in 𝓝 x, equation φ k b ((u,v),t) = 0 := by
  refine ⟨some (j,l), ?_, sub_eq_zero.mpr hx, ?_⟩
  · simp only [equation, edge]
    have ha : AnalyticAt ℝ (fun z : (Sample d × Sample d) × ℝ ↦
        φ (if j then z.1.1 else z.1.2)) ((u,v),x) := by
      cases j
      · exact (hφ v trivial).comp (analyticAt_snd.comp analyticAt_fst)
      · exact (hφ u trivial).comp (analyticAt_fst.comp analyticAt_fst)
    have hb := analyticAt_fst.comp ha
    exact analyticAt_snd.sub ((analyticAt_fst.comp hb).add
      (analyticAt_const.mul (analyticAt_snd.comp hb)))
  · intro h
    obtain ⟨y, hy, hy'⟩ := ((h.filter_mono nhdsWithin_le_nhds).and
      (self_mem_nhdsWithin : ∀ᶠ y in 𝓝[>] x, x < y)).exists
    exact hy'.ne (hx.trans (sub_eq_zero.mp hy).symm)

private theorem local_score {q : Chart} {x : ℝ}
    (he : ∀ y, (q,y) ∈ inside → f y q = density y q) (hi : (q,x) ∈ inside) :
    (∀ᶠ y in 𝓝 x, 0 < f y q) ∧
      HasDerivAt (fun y ↦ Real.log (f y q)) (score (q,x)) x := by
  have hi' : ∀ᶠ y in 𝓝 x, (q,y) ∈ inside :=
    (continuous_const.prodMk continuous_id').continuousAt (isOpen_inside.mem_nhds hi)
  constructor
  · filter_upwards [hi'] with y hy
    rw [he y hy]
    exact density_pos hy
  · apply (ell_deriv hi).congr_of_eventuallyEq
    filter_upwards [hi'] with y hy
    exact congrArg Real.log (he y hy)

theorem ae_pair (hd : d + d < n) (hw : ∀ i, 0 < w i)
    (hchart : ∃ φ : Sample d → Chart, AnalyticOnNhd ℝ φ univ ∧ D ⊆ range φ)
    (hm : ∀ g : Sample n → ℝ, Continuous g →
      MeasurableSet {x | ∃ p, Valid f D x p ∧ g x < total f w x p})
    (he : ∀ q ∈ D, ∀ y, (q,y) ∈ inside → f y q = density y q)
    (k : ℝ) (hend : ∀ q ∈ D, ∀ y, 0 < f y q →
      (q,y) ∈ inside ∨ y = q.1.1 + -k * q.1.2 ∨ y = q.1.1 + k * q.1.2) :
    ∀ᵐ x ∂volume, ∀ q r, Wins f D w x q → Wins f D w x r →
      ∃ y, (q,y) ∈ inside ∧ (r,y) ∈ inside ∧
        ∀ᶠ t in 𝓝 y, score (q,t) = score (r,t) := by
  obtain ⟨φ,hφ,hD⟩ := hchart
  have hdim : Module.finrank ℝ (Sample d × Sample d) < n := by
    simpa [Module.finrank_prod, Sample] using hd
  filter_upwards [ae_incidence_finrank hdim (equation φ k), ae_scores hw hm]
    with x hx hs q r hq hr
  obtain ⟨u,rfl⟩ := hD hq.1.1
  obtain ⟨v,rfl⟩ := hD hr.1.1
  by_contra h
  apply hx (u,v)
  intro i
  rcases hend _ hq.1.1 _ (hq.1.2 i) with hi | hl | hl
  case inr.inl => exact edge_root hφ u v k _ true false hl
  case inr.inr => exact edge_root hφ u v k _ true true hl
  rcases hend _ hr.1.1 _ (hr.1.2 i) with hj | hl | hl
  case inr.inl => exact edge_root hφ u v k _ false false hl
  case inr.inr => exact edge_root hφ u v k _ false true hl
  obtain ⟨hp,hdp⟩ := local_score (he _ hq.1.1) hi
  obtain ⟨ht,hdt⟩ := local_score (he _ hr.1.1) hj
  refine ⟨none, ?_, sub_eq_zero.mpr (hs i _ _ _ _ hq hr hp ht hdp hdt), ?_⟩
  · have hu : AnalyticAt ℝ (fun z : (Sample d × Sample d) × ℝ ↦ (φ z.1.1,z.2))
        ((u,v),x i) :=
      ((hφ u trivial).comp (analyticAt_fst.comp analyticAt_fst)).prod analyticAt_snd
    have hv : AnalyticAt ℝ (fun z : (Sample d × Sample d) × ℝ ↦ (φ z.1.2,z.2))
        ((u,v),x i) :=
      ((hφ v trivial).comp (analyticAt_snd.comp analyticAt_fst)).prod analyticAt_snd
    exact ((score_analytic hi).comp (f := fun z : (Sample d × Sample d) × ℝ ↦ (φ z.1.1,z.2)) hu).sub
      ((score_analytic hj).comp (f := fun z : (Sample d × Sample d) × ℝ ↦ (φ z.1.2,z.2)) hv)
  · exact fun hh ↦ h ⟨x i,hi,hj,hh.mono fun _ h' ↦ sub_eq_zero.mp h'⟩

end Asymptotics.FKMLUnique
