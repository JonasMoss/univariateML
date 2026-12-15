module

public import Asymptotics.Families.GEVPositiveHeld
public import Asymptotics.Face.BoundReport

set_option linter.style.header false

/-!
# Positive GEV shape at the upper bound

The entire positive-shape part of each reported coordinate slice pulls
back to an affine Fréchet slice. The full GEV gap excludes all competitors
of nonpositive shape. The exact decision at shape one is preserved by
reciprocation and the reported displacement uses the derivative.

## Deviations

The transfer assumes the Fréchet boundary law on isometric slices and
a measurable exact global GEV fit with vanishing failure probability.
The joint law is expressed as a linear image of the projected Gaussian
in the corresponding Fréchet coordinates. The result is pointwise.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

open Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

/-- The Fréchet input to the GEV change of coordinates. -/
def BoundarySliceLaws (p : V) (s : IIDSample P (law (physicalV p))) : Prop :=
  ∀ {k : ℕ} (A : EuclideanSpace ℝ (Fin k) →L[ℝ] V), Isometry A →
    ∀ (t : EuclideanSpace ℝ (Fin k)), A.adjoint (EuclideanSpace.single 0 1) ≠ 0 →
    ∀ m, ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m →
      OneBoundLimit P m.estimate t (A.adjoint (EuclideanSpace.single 0 1))
        (Held.information A (information (p 0) (p 2)))

omit [IsProbabilityMeasure P] in
private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Uniformly over all candidates matching truth, the reported shape
is strictly positive with probability tending to one. -/
theorem gev_positive_competitors {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ q ∈ gevVectorDomain,
        (∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) (gevReport p)) ≤
        (∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) q) → 0 < q 2 := by
  have hξ : 0 < (gevReport p) 2 := inv_pos.mpr (zero_lt_one.trans_le hp.1)
  obtain ⟨δ, hδ, H, hH, hgap⟩ := gev_vector_full_excludes hp s hξ
  let T : Set Ω := {ω | ∀ i : ℕ, p 1 < s.obs i ω}
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ = 0 from mem_ae_iff.mp (all_above_truth_ae p s)]
    exact tendsto_const_nhds
  refine ⟨fun n ↦ (H n ∩ T) ∩ {_ω : Ω | 0 < n}, ?_, ?_⟩
  · apply good_inter (good_inter hH hT)
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    simp [hn]
  intro n ω hω q hq hcomp
  by_contra! hneg
  have hfar : (gevReport p) 2 ≤ dist q (gevReport p) := by
    rw [dist_eq_norm]
    refine le_trans ?_ (PiLp.norm_apply_le (q - gevReport p) (2 : Fin 3))
    change (gevReport p) 2 ≤ |q 2 - (gevReport p) 2|
    rw [abs_of_nonpos (by linarith)]
    linarith
  have hsum : (∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) (gevReport p)) =
      ((∑ i ∈ Finset.range n, truthLog (physicalV p) (s.obs i ω)) : ℝ) := by
    rw [coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    rw [gevVectorLog_report hp]
    exact truthLog_eq (physicalV_mem.mpr hp) (hω.1.2 i)
  rw [hsum] at hcomp
  apply (hδ.trans (hgap n ω hω.1.1 q ⟨hq, hfar⟩)).not_ge
  apply extendedMeanGap_le_of_competitive s hω.2 le_rfl
  simpa using hcomp

/-- A general change of coordinates on a GEV slice. The plane on the
Fréchet side only has to describe the positive-shape part of the fit. -/
theorem gev_bound_transfer {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (hF : BoundarySliceLaws p s)
    (A : F →L[ℝ] V) (ha : Isometry A) (hv : A.adjoint (EuclideanSpace.single 0 1) ≠ 0)
    (g : F → V) (hg : Measurable g) (proj : V →L[ℝ] F) (hinv : ∀ z, proj (g z) = z)
    (hplane : ∀ q ∈ vectorDomain, gevReport q ∈ range g ↔ q ∈ range (Held.chart A p 0))
    (b : F → ℝ) (hb : Measurable b) (hb' : ∀ z, b z = 0 ↔ g z 2 = 1)
    (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s (fun x z ↦ gevVectorLog x (g z))
      (g ⁻¹' gevVectorDomain) m) :
    ReportedBoundLimit P m.estimate (proj (gevReport p)) b
      (proj.comp ((op (gevJacobian p)).comp A)) (A.adjoint (EuclideanSpace.single 0 1))
      (Held.information A (information (p 0) (p 2))) := by
  let f := Held.chart A p 0
  have hft : f 0 = p := by simp [f, Held.chart]
  have hf (v : F) : A.adjoint (f v - p) = v := by
    have hA := A.isometry_iff_adjoint_comp_self.mp ha
    simp only [f, Held.chart, sub_zero, add_sub_cancel_left]
    exact DFunLike.congr_fun hA v
  obtain ⟨z₀, hz₀⟩ := (hplane p hp).mpr ⟨0, hft⟩
  let T (n : ℕ) := {ω | g (m.estimate n ω) ∈ gevVectorDomain ∧
    IsMaxOn (fun z ↦ ∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) (g z))
      (g ⁻¹' gevVectorDomain) (m.estimate n ω)}
  have hT : Tendsto (fun n ↦ P (T n)ᶜ) atTop (𝓝 0) := hm
  obtain ⟨G, hG, hpos⟩ := gev_positive_competitors hp s
  have hgood := good_inter hT hG
  let mF : EstimatorSequence Ω F := ⟨fun n ω ↦ A.adjoint (gevBack (g (m.estimate n ω)) - p),
    fun n ↦ (A.adjoint.continuous.measurable.comp (measurable_gevBack.sub_const p)).comp
      (hg.comp (m.measurable_estimate n))⟩
  have hrep (n : ℕ) (ω : Ω) (hw : ω ∈ T n ∩ G n) :
      f (mF.estimate n ω) ∈ vectorDomain ∧
      gevReport (f (mF.estimate n ω)) = g (m.estimate n ω) := by
    have hzD : z₀ ∈ g ⁻¹' gevVectorDomain := by
      rw [mem_preimage, hz₀]
      exact gevReport_mem hp
    have hξ := hpos n ω hw.2 _ hw.1.1 (by rw [← hz₀]; exact hw.1.2 hzD)
    have hmem := gevBack_mem hw.1.1 hξ
    have heq := gevReport_back hw.1.1 hξ
    obtain ⟨v, hv'⟩ := (hplane _ hmem).mp (by rw [heq]; exact ⟨_, rfl⟩)
    change f v = _ at hv'
    have hmf : mF.estimate n ω = v := by
      change A.adjoint (gevBack (g (m.estimate n ω)) - p) = v
      rw [← hv', hf]
    rw [hmf, hv']
    exact ⟨hmem, heq⟩
  have hmf : ExtendedMaximizes s (fun x z ↦ VLogE x (f z)) (f ⁻¹' vectorDomain) mF := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hgood
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hbad hw ↦ hbad ?_
    obtain ⟨hmem, heq⟩ := hrep n ω hw
    refine ⟨hmem, ?_⟩
    intro v hv'
    have hvD : f v ∈ vectorDomain := hv'
    obtain ⟨z, hz⟩ := (hplane _ hvD).mpr ⟨v, rfl⟩
    have hzD : z ∈ g ⁻¹' gevVectorDomain := by
      rw [mem_preimage, hz]
      exact gevReport_mem hvD
    have hcomp := hw.1.2 hzD
    change (∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) (g z)) ≤
      (∑ i ∈ Finset.range n, gevVectorLog (s.obs i ω) (g (m.estimate n ω))) at hcomp
    rw [hz, ← heq] at hcomp
    simp_rw [gevVectorLog_report hvD, gevVectorLog_report hmem] at hcomp
    exact hcomp
  have hlim := hF A ha 0 hv mF hmf
  have hd : HasFDerivAt f A 0 := by
    unfold f Held.chart
    simpa using (A.hasFDerivAt (x := (0 : F))).const_add p
  have hd' : HasFDerivAt gevReport (op (gevJacobian p)) (f 0) := by
    rw [hft]
    exact gevReport_derivative hp
  have hφ := (proj.hasFDerivAt (x := gevReport (f 0))).comp 0 (hd'.comp 0 hd)
  have htruth : proj (gevReport p) = (proj ∘ gevReport ∘ f) 0 := by simp [hft]
  rw [htruth]
  refine hlim.report m hφ b hb hgood ?_
  intro n ω hw
  have he := (hrep n ω hw).2
  constructor
  · simp only [Function.comp_apply, he, hinv]
  rw [hb', ← he, ContinuousLinearMap.adjoint_inner_left]
  have hdepth : (f (mF.estimate n ω)) 0 = 1 + A (mF.estimate n ω - 0) 0 := by
    simp [f, Held.chart, h1]
  change ((f (mF.estimate n ω)) 0)⁻¹ = 1 ↔ _
  simp [hdepth, EuclideanSpace.inner_single_left]

/-- All three reported coordinates, with the exact upper shape decision. -/
theorem gev_all_bound_transfer {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (hF : BoundarySliceLaws p s)
    (m : EstimatorSequence Ω V) (hm : ExtendedMaximizes s gevVectorLog gevVectorDomain m) :
    ReportedBoundLimit P m.estimate (gevReport p) (fun z ↦ 1 - z 2)
      (op (gevJacobian p)) (EuclideanSpace.single 0 1) (information (p 0) (p 2)) := by
  let I := ContinuousLinearMap.id ℝ V
  have hi : I.adjoint = I := by
    have he := I.isometry_iff_adjoint_comp_self.mp isometry_id
    exact ContinuousLinearMap.ext fun z ↦ DFunLike.congr_fun he z
  have hv : I.adjoint (EuclideanSpace.single 0 1) ≠ 0 := by
    intro h
    rw [hi] at h
    simpa [I] using congrArg (fun z : V ↦ z 0) h
  have hplane (q : V) (_hq : q ∈ vectorDomain) :
      gevReport q ∈ range id ↔ q ∈ range (Held.chart I p 0) := by
    refine ⟨fun _ ↦ ⟨q - p, ?_⟩, fun _ ↦ ⟨_, rfl⟩⟩
    simp [Held.chart, I]
  have h := gev_bound_transfer hp h1 s hF I isometry_id hv id measurable_id I
    (fun _ ↦ rfl) hplane (fun z ↦ 1 - z 2) (by fun_prop)
    (fun z ↦ by rw [sub_eq_zero, eq_comm]; rfl) m hm
  simp only [Held.information, hi] at h
  simpa [I] using h

local notation "U" => EuclideanSpace ℝ (Fin 2)

/-- The shape normal remains nonzero on every reported slice retaining shape. -/
theorem gev_bound_normal_ne {p : V} (hp : p ∈ vectorDomain)
    {e : Fin 2 ↪ Fin 3} {j : Fin 2} (hj : e j = 2) {A : U →L[ℝ] V}
    (hr : range A = range ((op (gevJacobian p)⁻¹).comp (Held.includeCoordinates e))) :
    A.adjoint (EuclideanSpace.single 0 1) ≠ 0 := by
  let J := gevJacobian p
  have hJ := gevJacobian_isUnit hp
  let y := Held.includeCoordinates e (EuclideanSpace.single j 1)
  have hy : y 2 = 1 := by
    unfold y
    rw [← hj, Held.includeCoordinates_free]
    simp
  obtain ⟨z, hz⟩ : op J⁻¹ y ∈ range A := by rw [hr]; exact ⟨_, rfl⟩
  have hz' : op J (A z) = y := by
    rw [hz, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ), map_one]
    rfl
  intro h
  have h0 : (A z) 0 = 0 := by
    have hh := ContinuousLinearMap.adjoint_inner_left A z (EuclideanSpace.single 0 1)
    rw [h, inner_zero_left] at hh
    simpa [EuclideanSpace.inner_single_left] using hh.symm
  rw [← hz'] at hy
  rw [show (op J (A z)) 2 = (J *ᵥ (A z).ofLp) 2 from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _] at hy
  simp [J, gevJacobian, Matrix.mulVec, dotProduct, Fin.sum_univ_three, h0] at hy

/-- Either location or scale held. Any orthonormal basis of the indicated
plane gives the same reported law. Such a basis exists by `exists_slice_basis`. -/
theorem gev_held_bound_transfer {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (hF : BoundarySliceLaws p s)
    (e : Fin 2 ↪ Fin 3) (j : Fin 2) (hj : e j = 2)
    (A : U →L[ℝ] V) (ha : Isometry A)
    (hr : range A = range ((op (gevJacobian p)⁻¹).comp (Held.includeCoordinates e)))
    (m : EstimatorSequence Ω U)
    (hm : ExtendedMaximizes s
      (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m) :
    ReportedBoundLimit P m.estimate (Held.freeTruth e (gevReport p)) (fun z ↦ 1 - z j)
      (op (sliceJacobian e (gevJacobian p) A)) (A.adjoint (EuclideanSpace.single 0 1))
      (Held.information A (information (p 0) (p 2))) := by
  let g := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
  let proj := (Held.includeCoordinates e).adjoint
  have hproj (q : V) : proj q = Held.freeTruth e q := by
    ext i
    exact Held.includeCoordinates_adjoint_apply e q i
  have hinv (z : U) : proj (g z) = z := by
    rw [hproj]
    ext i
    exact Held.chart_free e _ z i
  have hplane (q : V) (hq : q ∈ vectorDomain) :
      gevReport q ∈ range g ↔ q ∈ range (Held.chart A p 0) := by
    rw [show range g = _ from Held.chart_range e (gevReport p),
      slice_basis_chart (gevJacobian_isUnit hp) hr]
    exact forall_congr' (fun i ↦ forall_congr' (fun _ ↦ gevReport_level_iff hp hq i))
  have hd (z : U) : 1 - z j = 0 ↔ g z 2 = 1 := by
    have h : g z 2 = z j := hj ▸ Held.chart_free e (gevReport p) z j
    rw [h, sub_eq_zero, eq_comm]
  have hB : op (sliceJacobian e (gevJacobian p) A) =
      proj.comp ((op (gevJacobian p)).comp A) := (op).apply_symm_apply _
  rw [hB, ← hproj]
  exact gev_bound_transfer hp h1 s hF A ha (gev_bound_normal_ne hp hj hr) g
    (by unfold g Held.chart; fun_prop) proj hinv hplane _ (by fun_prop) hd m hm

/-- Both two-dimensional masks with shape free. The basis is chosen
before the estimator and applies to every exact fitted sequence. -/
theorem gev_held_bound_basis {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (hF : BoundarySliceLaws p s)
    (e : Fin 2 ↪ Fin 3) (j : Fin 2) (hj : e j = 2) :
    ∃ A : U →L[ℝ] V, Isometry A ∧
      range A = range ((op (gevJacobian p)⁻¹).comp (Held.includeCoordinates e)) ∧
      ∀ m, ExtendedMaximizes s
        (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e)
          (gevReport p) (Held.freeTruth e (gevReport p)) z))
        (Held.chart (Held.includeCoordinates e) (gevReport p)
          (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m →
      ReportedBoundLimit P m.estimate (Held.freeTruth e (gevReport p)) (fun z ↦ 1 - z j)
        (op (sliceJacobian e (gevJacobian p) A)) (A.adjoint (EuclideanSpace.single 0 1))
        (Held.information A (information (p 0) (p 2))) := by
  obtain ⟨A, ha, hr⟩ := exists_slice_basis e _ (gevJacobian_isUnit hp)
  exact ⟨A, ha, hr, gev_held_bound_transfer hp h1 s hF e j hj A ha hr⟩

end Asymptotics.Frechet

end
