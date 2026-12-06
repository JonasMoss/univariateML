module

public import Asymptotics.Inference.PoissonPivot
import Mathlib.MeasureTheory.Measure.FiniteMeasurePi
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.MeasureTheory.Measure.DiracProba
import Mathlib.Topology.Piecewise

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

abbrev FractionalShape := Ioo (1:ℝ) 2

private noncomputable def countProba (r : ℝ≥0) : ProbabilityMeasure ℕ :=
  ⟨poissonMeasure r,inferInstance⟩

private theorem continuous_countProba : Continuous countProba := by
  apply continuous_iff_continuousAt.mpr
  intro r
  let S : Set (Set ℕ) := Set.range (fun a : ℕ ↦ ({a}:Set ℕ))
  have hS : IsPiSystem S := by
    rintro s ⟨a,rfl⟩ t ⟨b,rfl⟩ hst
    obtain ⟨x,hx⟩ := hst
    have hab : a=b := (mem_singleton_iff.mp hx.1).symm.trans (mem_singleton_iff.mp hx.2)
    subst b
    exact ⟨a,(inter_self _).symm⟩
  apply hS.tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨a,rfl⟩
    exact measurableSet_singleton _
  · intro u _ x hx
    exact ⟨{x},⟨x,rfl⟩,(isOpen_discrete _).mem_nhds (by simp),singleton_subset_iff.mpr hx⟩
  · rintro _ ⟨a,rfl⟩
    have h (r : ℝ≥0) : countProba r {a} =
        (Real.exp (-(r:ℝ))*(r:ℝ)^a/(a.factorial:ℝ)).toNNReal := by
      rw [← ProbabilityMeasure.toNNReal_measureReal_eq_coeFn]
      exact congrArg Real.toNNReal (poissonMeasure_real_singleton r a)
    simp_rw [h]
    exact (show Continuous (fun t : ℝ≥0 ↦
      (Real.exp (-(t:ℝ))*(t:ℝ)^a/(a.factorial:ℝ)).toNNReal) by fun_prop).continuousAt

private theorem continuous_nat_rpow (j : ℕ) :
    Continuous (fun a : FractionalShape ↦ (j:ℝ)^(a:ℝ)) := by
  by_cases hj : j=0
  · have he : (fun a : FractionalShape ↦ (j:ℝ)^(a:ℝ)) = fun _ ↦ 0 := by
      funext a
      have ha : 0 < (a:ℝ) := by linarith [a.property.1]
      simp [hj,Real.zero_rpow ha.ne']
    rw [he]
    exact continuous_const
  · exact (Real.continuous_const_rpow (Nat.cast_ne_zero.mpr hj)).comp continuous_subtype_val

private theorem continuous_boxMass (j : ℕ) :
    Continuous (fun a : FractionalShape ↦ boxMass (a:ℝ) j) := by
  unfold boxMass
  have h : Continuous (fun a : FractionalShape ↦ ((j:ℝ)+1)^(a:ℝ)) :=
    (Real.continuous_const_rpow (by positivity)).comp continuous_subtype_val
  exact continuous_real_toNNReal.comp (h.sub (continuous_nat_rpow j))

private noncomputable def markProba : ProbabilityMeasure (ℕ → ℝ) :=
  ⟨Measure.infinitePi (fun _ : ℕ ↦ expMeasure 1), by
    have := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    infer_instance⟩

private noncomputable def boxProba (a : FractionalShape) (j : ℕ) :
    ProbabilityMeasure (ℕ × (ℕ → ℝ)) :=
  (countProba (boxMass (a:ℝ) j)).prod markProba

private theorem continuous_boxProba (j : ℕ) :
    Continuous (fun a : FractionalShape ↦ boxProba a j) :=
  ProbabilityMeasure.continuous_prod.comp
    ((continuous_countProba.comp (continuous_boxMass j)).prodMk continuous_const)

private noncomputable def prefixProba (M : ℕ) (a : FractionalShape) :
    ProbabilityMeasure (Fin M → ℕ × (ℕ → ℝ)) :=
  ProbabilityMeasure.pi (fun j ↦ boxProba a j.val)

private theorem continuous_prefixProba (M : ℕ) :
    Continuous (prefixProba M) :=
  ProbabilityMeasure.continuous_pi.comp (continuous_pi fun j ↦ continuous_boxProba j.val)

private theorem prefixProba_map (M : ℕ) (a : FractionalShape) :
    (poissonLaw (a:ℝ)).map (fun ω (j : Fin M) ↦ ω j.val) = prefixProba M a := by
  have h := (independent_boxes (a:ℝ)).1.precomp (g := fun j : Fin M ↦ j.val) Fin.val_injective
  rw [h.map_fun_eq_pi_map (fun j ↦ (measurable_pi_apply j.val).aemeasurable)]
  change _ = Measure.pi _
  congr 1
  funext j
  exact ((independent_boxes (a:ℝ)).2 j.val).map_eq

private theorem continuous_cappedInverse {C : ℝ} (hC : 0 < C) (v : ℝ) :
    Continuous (cappedInverse C v) := by
  have he : cappedInverse C v = fun y ↦ (max (1/C) (y+v))⁻¹ := by
    funext y
    unfold cappedInverse
    by_cases h : y+v ≤ 1/C
    · rw [ite_eq_left h,max_eq_left h,one_div,inv_inv]
    · rw [ite_eq_right h,max_eq_right (le_of_not_ge h)]
  rw [he]
  exact (continuous_const.max (continuous_id.add continuous_const)).inv₀
    (fun y ↦ (lt_of_lt_of_le (one_div_pos.mpr hC) (le_max_left _ _)).ne')

private theorem continuous_location_mark (j : ℕ) :
    Continuous (fun p : FractionalShape × ℝ ↦ boxLocation (p.1:ℝ) j p.2) := by
  unfold boxLocation
  have hc : Continuous (fun p : FractionalShape × ℝ ↦
      (j:ℝ)^(p.1:ℝ)+(boxMass (p.1:ℝ) j:ℝ)*Real.exp (-p.2)) :=
    ((continuous_nat_rpow j).comp continuous_fst).add
      ((continuous_subtype_val.comp ((continuous_boxMass j).comp continuous_fst)).mul
        (Real.continuous_exp.comp continuous_snd.neg))
  apply hc.rpow ((continuous_subtype_val.comp continuous_fst).inv₀ (fun p ↦ by
    change (p.1:ℝ) ≠ 0
    have := p.1.property.1
    linarith))
  intro p
  left
  have hb := NNReal.coe_pos.mpr (boxMass_pos (show 0 < (p.1:ℝ) by linarith [p.1.property.1]) j)
  exact (add_pos_of_nonneg_of_pos (Real.rpow_nonneg (Nat.cast_nonneg j) _)
    (mul_pos hb (Real.exp_pos _))).ne'

private noncomputable def cappedPrefix (M : ℕ) (C v : ℝ)
    (p : FractionalShape × (Fin M → ℕ × (ℕ → ℝ))) : ℝ :=
  ∑ j : Fin M, ∑ i ∈ Finset.range (p.2 j).1,
    cappedInverse C v (boxLocation (p.1:ℝ) j.val ((p.2 j).2 i))

private theorem continuous_cappedPrefix (M : ℕ) {C : ℝ} (hC : 0 < C) (v : ℝ) :
    Continuous (cappedPrefix M C v) := by
  unfold cappedPrefix
  apply continuous_finsetSum
  intro j hj
  apply continuous_iff_continuousAt.mpr
  intro p
  have hc : Continuous (fun q : FractionalShape × (Fin M → ℕ × (ℕ → ℝ)) ↦ (q.2 j).1) :=
    continuous_fst.comp ((continuous_apply j).comp continuous_snd)
  have he : ∀ᶠ q in 𝓝 p, (q.2 j).1 = (p.2 j).1 :=
    hc.continuousAt.eventually (isOpen_discrete ({(p.2 j).1}:Set ℕ) |>.mem_nhds (by simp))
  let f (q : FractionalShape × (Fin M → ℕ × (ℕ → ℝ))) :=
    ∑ i ∈ Finset.range (p.2 j).1,
      cappedInverse C v (boxLocation (q.1:ℝ) j.val ((q.2 j).2 i))
  have hf : Continuous f := by
    unfold f
    apply continuous_finsetSum
    intro i _
    exact (continuous_cappedInverse hC v).comp ((continuous_location_mark j.val).comp
      (continuous_fst.prodMk ((continuous_apply i).comp
        (continuous_snd.comp ((continuous_apply j).comp continuous_snd)))))
  apply hf.continuousAt.congr_of_eventuallyEq
  filter_upwards [he] with q hq
  simp [f,hq]

private theorem cappedPrefix_eq (M : ℕ) (C v : ℝ) (a : FractionalShape)
    (ω : PoissonSpace) :
    cappedPrefix M C v (a,fun j ↦ ω j.val) =
      poissonWindowSum (a:ℝ) M (cappedInverse C v) ω := by
  let F (j : ℕ) := ∑ i ∈ Finset.range (ω j).1, cappedInverse C v (location (a:ℝ) ω j i)
  change (∑ j : Fin M, F j.val) = ∑ j ∈ Finset.range M,F j
  exact Fin.sum_univ_eq_sum_range F M

/-- Continuity of every finite cutoff crossing in shape, at thresholds
with positive cap level. -/
theorem poissonCutCrossing_shape_continuous (M : ℕ) (v t : ℝ) (a : FractionalShape)
    (ht : 0 < (a:ℝ)*(M:ℝ)^((a:ℝ)-1)+t) :
    ContinuousAt (fun u : FractionalShape ↦
      (poissonLaw (u:ℝ)).real (poissonCutCrossing (u:ℝ) M v t)) a := by
  let H (u : FractionalShape) := ((u:ℝ)*(M:ℝ)^((u:ℝ)-1)+t)/((u:ℝ)-1)
  have hH : 0 < H a := div_pos ht (sub_pos.mpr a.property.1)
  obtain ⟨C,hC⟩ := exists_nat_gt (H a)
  have hC' : 0 < (C:ℝ) := hH.trans hC
  have hcontH : Continuous H := by
    unfold H
    have hpow : Continuous (fun u : FractionalShape ↦ (M:ℝ)^((u:ℝ)-1)) := by
      by_cases hm : M=0
      · have he : (fun u : FractionalShape ↦ (M:ℝ)^((u:ℝ)-1)) = fun _ ↦ 0 := by
          funext u
          have hu : (u:ℝ)-1 ≠ 0 := sub_ne_zero.mpr u.property.1.ne'
          simp [hm,Real.zero_rpow hu]
        rw [he]
        exact continuous_const
      · exact (Real.continuous_const_rpow (Nat.cast_ne_zero.mpr hm)).comp
          (continuous_subtype_val.sub continuous_const)
    exact ((continuous_subtype_val.mul hpow).add continuous_const).div
      (continuous_subtype_val.sub continuous_const) (fun u ↦ sub_ne_zero.mpr u.property.1.ne')
  have hnear : ∀ᶠ u in 𝓝 a, 0 < H u ∧ H u < (C:ℝ) :=
    hcontH.continuousAt.eventually (Ioo_mem_nhds hH hC)
  let Q (u : FractionalShape) := (diracProba u).prod (prefixProba M u)
  have hQ : Continuous Q := ProbabilityMeasure.continuous_prod.comp
    (continuous_diracProba.prodMk (continuous_prefixProba M))
  let f (p : FractionalShape × (Fin M → ℕ × (ℕ → ℝ))) :=
    cappedPrefix M C v p-H p.1
  have hf : Continuous f := (continuous_cappedPrefix M hC' v).sub
    (hcontH.comp continuous_fst)
  let E := f ⁻¹' Ioi (0:ℝ)
  have hE : MeasurableSet E := hf.measurable measurableSet_Ioi
  have hboundary : frontier E ⊆ f ⁻¹' {0} := by
    apply (hf.frontier_preimage_subset _).trans _
    rw [frontier_Ioi]
  have hmeasure (u : FractionalShape) (B : Set (FractionalShape × (Fin M → ℕ × (ℕ → ℝ))))
      (hB : MeasurableSet B) :
      (Q u : Measure _ ) B = (poissonLaw (u:ℝ)) {ω | (u,fun j : Fin M ↦ ω j.val) ∈ B} := by
    change ((Measure.dirac u).prod (prefixProba M u : Measure _)) B = _
    rw [Measure.prod_apply hB,lintegral_dirac']
    · rw [← prefixProba_map M u,Measure.map_apply (by fun_prop) (hB.preimage (by fun_prop))]
      rfl
    · exact measurable_measure_prodMk_left hB
  have hzero : (Q a : Measure _) (frontier E) = 0 := by
    refine measure_mono_null hboundary ?_
    rw [hmeasure a _ (hf.measurable (measurableSet_singleton _))]
    have he : {ω : PoissonSpace | (a,fun j : Fin M ↦ ω j.val) ∈ f ⁻¹' {0}} =
        {ω | poissonWindowSum (a:ℝ) M (cappedInverse C v) ω = H a} := by
      ext ω
      simp [f,cappedPrefix_eq,sub_eq_zero]
    rw [he]
    exact poissonWindow_capped_no_atom a.property.1 hH hC M v
  have hlim := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    hQ.continuousAt.tendsto hzero
  have hreal := (ENNReal.continuousAt_toReal (measure_ne_top (Q a : Measure _) E)).tendsto.comp hlim
  have hcut (u : FractionalShape) (hu : 0 < H u ∧ H u < (C:ℝ)) :
      (Q u : Measure _).real E = (poissonLaw (u:ℝ)).real (poissonCutCrossing (u:ℝ) M v t) := by
    rw [Measure.real,hmeasure u E hE]
    change ((poissonLaw (u:ℝ)) {ω | (u,fun j : Fin M ↦ ω j.val) ∈ E}).toReal =
      ((poissonLaw (u:ℝ)) (poissonCutCrossing (u:ℝ) M v t)).toReal
    congr 2
    ext ω
    let A := (Finset.range M).sigma (fun j ↦ Finset.range (ω j).1)
    let y (ji : Σ _ : ℕ, ℕ) := location (u:ℝ) ω ji.1 ji.2
    have hh : (∃ i ∈ A, y i+v ≤ 0) ↔
        (∃ j < M, ∃ i < (ω j).1, location (u:ℝ) ω j i+v ≤ 0) := by
      simp [A,y,Finset.mem_sigma,and_assoc]
    change 0 < cappedPrefix M C v (u,fun j : Fin M ↦ ω j.val)-H u ↔
      ((∃ j < M, ∃ i < (ω j).1, location (u:ℝ) ω j i+v ≤ 0) ∨
        t < poissonScore (u:ℝ) ω M v)
    rw [cappedPrefix_eq,sub_pos,← hh,poissonScore]
    have hsum (g : ℝ → ℝ) : ∑ i ∈ A, g (y i) =
        poissonWindowSum (u:ℝ) M g ω := by unfold A; rw [Finset.sum_sigma]; rfl
    have hscore : t < ((u:ℝ)-1)*(∑ j ∈ Finset.range M,
        ∑ i ∈ Finset.range (ω j).1,(location (u:ℝ) ω j i+v)⁻¹) -
        (u:ℝ)*(M:ℝ)^((u:ℝ)-1) ↔ H u < ∑ i ∈ A,(y i+v)⁻¹ := by
      have he := hsum (fun z ↦ (z+v)⁻¹)
      rw [he]
      unfold H
      rw [div_lt_iff₀ (sub_pos.mpr u.property.1)]
      unfold poissonWindowSum
      constructor <;> intro h <;> linarith
    rw [hscore,← hsum (cappedInverse C v)]
    exact (cappedInverse_crossing A y hu.1 hu.2).symm
  rw [ContinuousAt]
  change Tendsto _ _ (𝓝 _)
  have hreal' : Tendsto (fun u ↦ (Q u : Measure _).real E) (𝓝 a)
      (𝓝 ((Q a : Measure _).real E)) := hreal
  rw [hcut a ⟨hH,hC⟩] at hreal'
  exact hreal'.congr' (hnear.mono fun u hu ↦ hcut u hu)

end Asymptotics.Endpoint
end
