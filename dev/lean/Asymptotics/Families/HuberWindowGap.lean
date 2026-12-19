module

public import Asymptotics.Families.HuberWindowLaw

set_option linter.style.header false

/-! # Uniform separation of near-maximizers from the true face

A trial with sufficiently small width cannot approach the window
maximum, even after an unrestricted refit. The proof uses a closed
set of continuous paths and compactness of the cutoff window.
It applies to every competitor, including ties and approximate fits.

## Deviations

The available comparison trials are restricted to a fixed window.
Competitors outside its upper width boundary are not considered.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberWindow
noncomputable section

open HuberProfile HuberFaceScore Face
open GB2Cubic (Window Paths lo width)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

open scoped ENNReal
open GB2Cubic (width_continuous width_strict width_bounds width_lo best radius
  radius_limit radius_pos)
open CubicGaussian
variable {T j : ℝ}

private def nearSet (T : ℝ) : Set (ℝ × Paths) :=
  {z | z.2 lo = 0 ∧ ∃ t, width T t ≤ z.1 ∧ ∀ u, z.2 u ≤ z.2 t + z.1}

private theorem closed_near (T : ℝ) : IsClosed (nearSet T) := by
  let B := {z : (ℝ × Paths) × Window |
    width T z.2 ≤ z.1.1 ∧ ∀ u, z.1.2 u ≤ z.1.2 z.2 + z.1.1}
  have hc : IsClosed B := by
    change IsClosed ({z : (ℝ × Paths) × Window | width T z.2 ≤ z.1.1} ∩
      {z | ∀ u, z.1.2 u ≤ z.1.2 z.2 + z.1.1})
    simp only [ofPred_forall]
    refine (isClosed_le ((width_continuous T).comp continuous_snd) continuous_fst.fst).inter
      (isClosed_iInter fun u ↦ isClosed_le ((continuous_eval_const u).comp continuous_fst.snd) ?_)
    exact (continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd)).add continuous_fst.fst
  have he : nearSet T = {z : ℝ × Paths | z.2 lo = 0} ∩ Prod.fst '' B := by
    ext z
    constructor
    · rintro ⟨h,t,ht⟩
      exact ⟨h,(z,t),ht,rfl⟩
    · rintro ⟨h,⟨z,t⟩,ht,rfl⟩
      exact ⟨h,t,ht⟩
  rw [he]
  exact (isClosed_eq ((continuous_eval_const lo).comp continuous_snd) continuous_const).inter
    (isClosedMap_fst_of_compactSpace B hc)

private theorem away (hT : 0 < T) {f : Paths} (hf : ∃ t, 0 < f t) :
    ∀ᶠ k in atTop, (radius k,f) ∉ nearSet T := by
  have h : (0,f) ∉ nearSet T := by
    rintro ⟨h₀,t,ht,h⟩
    have he := (width_strict hT).injective
      ((ht.antisymm (width_bounds hT t).1).trans (width_lo T).symm)
    obtain ⟨u,hu⟩ := hf
    have := h u
    rw [he,h₀,add_zero] at this
    exact hu.not_ge this
  exact (radius_limit.prodMk_nhds tendsto_const_nhds).eventually
    ((closed_near T).isOpen_compl.mem_nhds h)

def Near (T δ : ℝ) (f : Window → ℝ × ℝ → ℝ) :=
  ∃ t, width T t ≤ δ ∧ ∃ p : ℝ × ℝ, 0 < p.2 ∧
    ∀ u (q : ℝ × ℝ), 0 < q.2 → f u q ≤ f t p + δ

private theorem near_of_exact {δ : ℝ} {f : Window → ℝ × ℝ → ℝ} {F : Paths}
    (h : Exact f F) (hn : Near T δ f) : (δ,F) ∈ nearSet T := by
  obtain ⟨t,ht,p,hp,hp'⟩ := hn
  obtain ⟨q,hq⟩ := h.1 lo
  obtain ⟨v,hv⟩ := h.1 t
  refine ⟨(h.2 lo q q hq hq).trans (sub_self _), t,ht,?_⟩
  intro u
  obtain ⟨w,hw⟩ := h.1 u
  rw [h.2 u w q hw hq,h.2 t v q hv hq]
  linarith only [hp' u w hw.1,hv.2 p hp]

def Separated (s : IIDSample P ν) (T : ℝ) (L : ℕ → Log) :=
  ∀ η : ℝ≥0∞, 0 < η → ∃ δ : ℝ, 0 < δ ∧
    ∀ᶠ n in atTop, P {ω | Near T δ (L n (fun i ↦ s.obs i ω))} < η

theorem separate [IsProbabilityMeasure P] {s : IIDSample P ν} {C : Window → Window → ℝ}
    {r : ℝ → ℝ} {J : Mat} {L : ℕ → Log} {N : Measure V} [IsProbabilityMeasure N]
    (hT : 0 < T) (h : Law s T j C r J L N) : Separated s T L := by
  obtain ⟨_,F,_,he,Q,_,hl,hp,_⟩ := h
  let M := (Q : Measure Paths).prod N
  let Z (z : Paths × V) := z.1 + penalty T j
  let A (k : ℕ) := {f : Paths | (radius k,f) ∈ nearSet T}
  have hc (k) : IsClosed (A k) :=
    (closed_near T).preimage (continuous_const.prodMk continuous_id)
  have ht : Tendsto (fun k ↦ M.map Z (A k)) atTop (𝓝 0) := by
    have ha : ∀ᵐ f ∂M.map Z, ∀ᶠ k in atTop, f ∈ (A k)ᶜ := by
      apply (ae_map_iff hl.aemeasurable_limit (by
        simp only [eventually_atTop, ofPred_exists, ofPred_forall]
        exact MeasurableSet.iUnion fun _ ↦ MeasurableSet.iInter fun k ↦
          MeasurableSet.iInter fun _ ↦ (hc k).measurableSet.compl)).mpr
      filter_upwards [Measure.quasiMeasurePreserving_fst.ae hp] with z hz
      exact away hT (f := Z z) ⟨best (Z z),hz.2⟩
    simpa only [compl_compl] using tendsto_measure_compl_of_ae_eventually
      (fun k ↦ (hc k).measurableSet.compl) ha
  intro η hη
  obtain ⟨k,hk⟩ := (ht.eventually (gt_mem_nhds hη)).exists
  refine ⟨radius k,radius_pos k,?_⟩
  let E (n : ℕ) := {ω | ¬ Exact (L n (fun i ↦ s.obs i ω)) (F n ω)}
  have he' : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := highProbability_iff.mp he
  have hb : limsup ((fun n ↦ P.map (F n) (A k)) + (fun n ↦ P (E n))) atTop < η := by
    rw [ENNReal.limsup_add_of_right_tendsto_zero he']
    exact (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hl.tendsto (hc k)).trans_lt hk
  filter_upwards [eventually_lt_of_limsup_lt hb (by isBoundedDefault)] with n hn
  change P.map (F n) (A k) + P (E n) < η at hn
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) (hc k).measurableSet] at hn
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hn
  intro ω hω
  by_cases hbad : ω ∈ E n
  · exact Or.inr hbad
  exact Or.inl (near_of_exact (not_not.mp hbad) hω)

end
end Asymptotics.HuberWindow
end
