module

public import Asymptotics.Families.GKSkewTransfer
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-!
# All seven viable g-and-k fits with free skew

Each theorem supplies a strongly consistent measurable fit attaining
eventually almost surely and a pointwise limit for any measurable
maximizer with probability tending to one. The report keeps the
fitted coordinates in the order median, scale, skew, tail. Subscripts
M, S, G, K on the charts denote the free parameters.

A held zero tail gives an ordinary Gaussian law. When tail is fitted
and its true value is zero, the limit projects the corresponding
Gaussian law in the information metric and includes the exact-contact
indicator with limiting probability one half.

## Deviations

The unrestricted four-coordinate case has an unbounded likelihood.
None of these results gives a convergence guarantee for a numerical
optimizer.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param} {g : ℝ} (sample : IIDSample P (μ g p))

def holdG (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.1 = p.1.1 ∧ u.1.1.2 = p.1.2 ∧ u.1.2 = p.2}

def chartG (p : Param) : Chart 1 :=
  ⟨p.1.1, p.1.2, p.2, 0, 0, 0, !₂[1]⟩

def reportG (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 1) := !₂[u.2]

theorem g_coordinates (p : Param) :
    Coordinates (chartG p) (holdG p) reportG := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 1 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.2])
    apply continuous_pi
    intro i
    fin_cases i
    exact continuous_snd
  · intro v
    ext i
    fin_cases i
    simp [reportG, chartG, decode, par, skew, PiLp.inner_apply]
  · intro v
    simp [holdG, chartG, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change m = p.1.1 ∧ s = p.1.2 ∧ k = p.2 at hu
    obtain ⟨hm, hs, hk⟩ := hu
    simp [reportG, chartG, decode, par, skew, PiLp.inner_apply,
      hm, hs, hk]

theorem skew_only (hp : p ∈ D) :
    Pointwise sample (holdG p) (chartG p) reportG := by
  refine pointwise (g_coordinates p) hp sample ?_ ⟨rfl, rfl, rfl⟩ ?_
  · exact (isClosed_eq continuous_fst.fst.fst continuous_const).inter
      ((isClosed_eq continuous_fst.fst.snd continuous_const).inter
      (isClosed_eq continuous_fst.snd continuous_const))
  · exact Or.inl (fun _ h ↦ h.2.1)

def holdMG (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.2 = p.1.2 ∧ u.1.2 = p.2}

def chartMG (p : Param) : Chart 2 :=
  ⟨0, p.1.2, p.2, !₂[1, 0], 0, 0, !₂[0, 1]⟩

def reportMG (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 2) := !₂[u.1.1.1, u.2]

theorem mg_coordinates (p : Param) :
    Coordinates (chartMG p) (holdMG p) reportMG := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.1.1.1, u.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst.fst
    · exact continuous_snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportMG, chartMG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two]
  · intro v
    simp [holdMG, chartMG, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change s = p.1.2 ∧ k = p.2 at hu
    obtain ⟨hs, hk⟩ := hu
    simp [reportMG, chartMG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two,
      hs, hk]

theorem median_skew (hp : p ∈ D) :
    Pointwise sample (holdMG p) (chartMG p) reportMG := by
  refine pointwise (mg_coordinates p) hp sample ?_ ⟨rfl, rfl⟩ ?_
  · exact (isClosed_eq continuous_fst.fst.snd continuous_const).inter
      (isClosed_eq continuous_fst.snd continuous_const)
  · exact Or.inr (Or.inl (fun _ h ↦ h.2.1))

def holdSG (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.1 = p.1.1 ∧ u.1.2 = p.2}

def chartSG (p : Param) : Chart 2 :=
  ⟨p.1.1, 0, p.2, 0, !₂[1, 0], 0, !₂[0, 1]⟩

def reportSG (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 2) := !₂[u.1.1.2, u.2]

theorem sg_coordinates (p : Param) :
    Coordinates (chartSG p) (holdSG p) reportSG := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.1.1.2, u.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst.snd
    · exact continuous_snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportSG, chartSG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two]
  · intro v
    simp [holdSG, chartSG, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change m = p.1.1 ∧ k = p.2 at hu
    obtain ⟨hm, hk⟩ := hu
    simp [reportSG, chartSG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two,
      hm, hk]

theorem scale_skew (hp : p ∈ D) :
    Pointwise sample (holdSG p) (chartSG p) reportSG := by
  refine pointwise (sg_coordinates p) hp sample ?_ ⟨rfl, rfl⟩ ?_
  · exact (isClosed_eq continuous_fst.fst.fst continuous_const).inter
      (isClosed_eq continuous_fst.snd continuous_const)
  · exact Or.inl (fun _ h ↦ h.2.1)

def holdGK (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.1 = p.1.1 ∧ u.1.1.2 = p.1.2}

def chartGK (p : Param) : Chart 2 :=
  ⟨p.1.1, p.1.2, 0, 0, 0, !₂[0, 1], !₂[1, 0]⟩

def reportGK (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 2) := !₂[u.2, u.1.2]

theorem gk_coordinates (p : Param) :
    Coordinates (chartGK p) (holdGK p) reportGK := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.2, u.1.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_snd
    · exact continuous_fst.snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportGK, chartGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two]
  · intro v
    simp [holdGK, chartGK, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change m = p.1.1 ∧ s = p.1.2 at hu
    obtain ⟨hm, hs⟩ := hu
    simp [reportGK, chartGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_two,
      hm, hs]

theorem skew_tail (hp : p ∈ D) :
    Pointwise sample (holdGK p) (chartGK p) reportGK := by
  refine pointwise (gk_coordinates p) hp sample ?_ ⟨rfl, rfl⟩ ?_
  · exact (isClosed_eq continuous_fst.fst.fst continuous_const).inter
      (isClosed_eq continuous_fst.fst.snd continuous_const)
  · exact Or.inl (fun _ h ↦ h.2.1)

def holdMSG (p : Param) : Set GKSkew.Fit :=
  {u | u.1.2 = p.2}

def chartMSG (p : Param) : Chart 3 :=
  ⟨0, 0, p.2, !₂[1, 0, 0], !₂[0, 1, 0], 0, !₂[0, 0, 1]⟩

def reportMSG (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 3) := !₂[u.1.1.1, u.1.1.2, u.2]

theorem msg_coordinates (p : Param) :
    Coordinates (chartMSG p) (holdMSG p) reportMSG := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.1.1.1, u.1.1.2, u.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst.fst
    · exact continuous_fst.fst.snd
    · exact continuous_snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportMSG, chartMSG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three]
  · intro v
    simp [holdMSG, chartMSG, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change k = p.2 at hu
    simp [reportMSG, chartMSG, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three,
      hu]

theorem median_scale_skew (hp : p ∈ D) :
    Pointwise sample (holdMSG p) (chartMSG p) reportMSG := by
  refine pointwise (msg_coordinates p) hp sample ?_ rfl ?_
  · exact (isClosed_eq continuous_fst.snd continuous_const)
  · exact Or.inr (Or.inr (fun _ h ↦ h.2))

def holdMGK (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.2 = p.1.2}

def chartMGK (p : Param) : Chart 3 :=
  ⟨0, p.1.2, 0, !₂[1, 0, 0], 0, !₂[0, 0, 1], !₂[0, 1, 0]⟩

def reportMGK (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 3) := !₂[u.1.1.1, u.2, u.1.2]

theorem mgk_coordinates (p : Param) :
    Coordinates (chartMGK p) (holdMGK p) reportMGK := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.1.1.1, u.2, u.1.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst.fst
    · exact continuous_snd
    · exact continuous_fst.snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportMGK, chartMGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three]
  · intro v
    simp [holdMGK, chartMGK, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change s = p.1.2 at hu
    simp [reportMGK, chartMGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three,
      hu]

theorem median_skew_tail (hp : p ∈ D) :
    Pointwise sample (holdMGK p) (chartMGK p) reportMGK := by
  refine pointwise (mgk_coordinates p) hp sample ?_ rfl ?_
  · exact (isClosed_eq continuous_fst.fst.snd continuous_const)
  · exact Or.inr (Or.inl (fun _ h ↦ h.2))

def holdSGK (p : Param) : Set GKSkew.Fit :=
  {u | u.1.1.1 = p.1.1}

def chartSGK (p : Param) : Chart 3 :=
  ⟨p.1.1, 0, 0, 0, !₂[1, 0, 0], !₂[0, 0, 1], !₂[0, 1, 0]⟩

def reportSGK (u : GKSkew.Fit) : EuclideanSpace ℝ (Fin 3) := !₂[u.1.1.2, u.2, u.1.2]

theorem sgk_coordinates (p : Param) :
    Coordinates (chartSGK p) (holdSGK p) reportSGK := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (f := fun u : GKSkew.Fit ↦ ![u.1.1.2, u.2, u.1.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst.snd
    · exact continuous_snd
    · exact continuous_fst.snd
  · intro v
    ext i
    fin_cases i <;>
      simp [reportSGK, chartSGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three]
  · intro v
    simp [holdSGK, chartSGK, decode, par]
  · rintro ⟨⟨⟨m, s⟩, k⟩, g⟩ hu
    change m = p.1.1 at hu
    simp [reportSGK, chartSGK, decode, par, skew, PiLp.inner_apply, Fin.sum_univ_three,
      hu]

theorem scale_skew_tail (hp : p ∈ D) :
    Pointwise sample (holdSGK p) (chartSGK p) reportSGK := by
  refine pointwise (sgk_coordinates p) hp sample ?_ rfl ?_
  · exact (isClosed_eq continuous_fst.fst.fst continuous_const)
  · exact Or.inl (fun _ h ↦ h.2)

end
end Asymptotics.GKSkew.Regular
end
