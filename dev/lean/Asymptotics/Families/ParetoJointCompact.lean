module

public import Asymptotics.Families.ParetoJointTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Compact exclusion for Pareto charts above exponent one

The positive-part formula gives continuity jointly in the observation
and all five parameters, including at the moving threshold. Equality of
densities identifies the threshold by support and the remaining four
coordinates by the law of log excesses. Thus an integrable envelope on
a compact chart suffices for likelihood separation there. The last
section specializes to the threshold with free scale or upper shape.

## Deviations

The chart must be injective on the compact fitting set. Its lower edge
exponent must exceed one throughout that set. The envelope and any
exclusion of exterior trials are separate obligations.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoJointCompact

open ParetoClanMoving

@[expose] def superunit : Set Param :=
  {z | z.2 ∈ GB2.domain ∧ 1 < z.2 0 * z.2 1}

theorem joint_continuous :
    ContinuousOn (fun z : ℝ × Param ↦ D z.1 z.2) (univ ×ˢ superunit) := by
  have h (i : Fin 4) : Continuous (fun z : ℝ × Param ↦ z.2.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp (continuous_snd.comp continuous_snd)
  have H : Continuous (fun z : ℝ × Param ↦ max (z.1 - z.2.1) 0) :=
    (continuous_fst.sub (continuous_fst.comp continuous_snd)).max continuous_const
  have hβ : ContinuousOn (fun z : ℝ × Param ↦ UnivariateML.Beta.logBeta (z.2.2 1, z.2.2 2))
      (univ ×ˢ superunit) :=
    GB2.continuousOn_logBeta.comp (continuous_snd.comp continuous_snd).continuousOn
      (fun _ hz ↦ hz.2.1)
  have hγ := (h 0).continuousOn.log (s := univ ×ˢ superunit) (fun _ hz ↦ hz.2.1.1.ne')
  have hs := (h 3).continuousOn.log (s := univ ×ˢ superunit) (fun _ hz ↦ hz.2.1.2.2.2.ne')
  have ha (z : ℝ × Param) (hz : z ∈ univ ×ˢ superunit) : 1 < z.2.2 1 * z.2.2 0 :=
    mul_comm (z.2.2 0) (z.2.2 1) ▸ hz.2.2
  have hc := Real.continuous_exp.comp_continuousOn
    ((hγ.sub hβ).sub (((h 1).mul (h 0)).continuousOn.mul hs))
  have hm := H.continuousOn.rpow (((h 1).mul (h 0)).sub (continuous_const (y := 1))).continuousOn
    (s := univ ×ˢ superunit) (fun z hz ↦ Or.inr (sub_pos.mpr (ha z hz)))
  have hd : ContinuousOn (fun z : ℝ × Param ↦
      1 + (z.2.2 3) ^ (-z.2.2 0) * (max (z.1 - z.2.1) 0) ^ (z.2.2 0)) (univ ×ˢ superunit) :=
    continuousOn_const.add (((h 3).continuousOn.rpow (s := univ ×ˢ superunit) (h 0).neg.continuousOn
      (fun _ hz ↦ Or.inl hz.2.1.2.2.2.ne')).mul
        (H.continuousOn.rpow (s := univ ×ˢ superunit) (h 0).continuousOn
          (fun _ hz ↦ Or.inr hz.2.1.1)))
  have hd' (z : ℝ × Param) (hz : z ∈ univ ×ˢ superunit) :
      0 < 1 + (z.2.2 3) ^ (-z.2.2 0) * (max (z.1 - z.2.1) 0) ^ (z.2.2 0) := by
    positivity [hz.2.1.2.2.2]
  apply ((hc.mul hm).div
    (hd.rpow ((h 1).add (h 2)).continuousOn (fun z hz ↦ Or.inl (hd' z hz).ne'))
    (fun z hz ↦ (Real.rpow_pos_of_pos (hd' z hz) _).ne')).congr
  exact fun z hz ↦ density_eq hz.2.1.2.2.2 hz.2.1.1 (ha z hz)

theorem identifiable {w v : Param} (hw : w ∈ superunit) (hv : v ∈ superunit)
    (he : (fun x ↦ D x w) =ᵐ[volume] fun x ↦ D x v) : w = v := by
  have h := Measure.eq_of_ae_eq he
    ((ParetoThresholdGlobal.joint_continuous hw.1 hw.2).comp
      (continuous_id.prodMk continuous_const))
    ((ParetoThresholdGlobal.joint_continuous hv.1 hv.2).comp
      (continuous_id.prodMk continuous_const))
  have ht : w.1 = v.1 := by
    rcases lt_trichotomy w.1 v.1 with hlt | hlt | hlt
    · have h' := congrFun h v.1
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h').elim
    · exact hlt
    · have h' := congrFun h w.1
      simp only [D, density, ite_eq_left hlt, lt_self_iff_false, ite_false] at h'
      exact ((exp_pos _).ne' h'.symm).elim
  refine Prod.ext ht (GB2.identifiable hw.1 hv.1 ?_)
  funext y
  have hh := congrFun h (w.1 + exp y)
  rw [D, D, ← ht, density, density, ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),
    ite_eq_left (lt_add_of_pos_right _ (exp_pos _)), add_sub_cancel_left, log_exp] at hh
  exact sub_left_inj.mp (exp_injective hh)

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NormedAddCommGroup E]

theorem compact_exclusion [SecondCountableTopology E]
    (chart : E → Param) {K : Set E}
    (hc : Continuous chart) (hinj : InjOn chart K)
    (hK : IsCompact K) (hD : MapsTo chart K superunit) {p : E} (ht : p ∈ K)
    (hEnv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (chart z) ≤ G x)
    (s : IIDSample P (sliceLaw chart p)) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (chart p)))
      (sliceLog chart)) (K ∩ {z | ε ≤ dist z p}) δ := by
  have hA : IsCompact (K ∩ {z | ε ≤ dist z p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : p ∉ K ∩ {z | ε ≤ dist z p} := by simp [hε]
  have hp := (hD ht).1
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (D x (chart p)))) :=
    law_probability _ hp.1 hp.2.1 hp.2.2.1
  obtain ⟨G, hGm, hGn, hGi, hG⟩ := hEnv
  refine LocalRootExtended.compact_excludes_of_density (μ := volume) (p := p) (K := K)
    (f := fun x z ↦ D x (chart z)) s hA inter_subset_left ht hnot
    ?_ ?_ ?_ ?_ ?_ hGm hGn hGi hG ?_
  · exact fun _ _ ↦ density_measurable _ _ _ _ _
  · exact fun _ _ _ ↦ density_nonneg _ _ _ _ _ _
  · exact fun _ hz ↦ density_integrable _ (hD hz).1.1 (hD hz).1.2.1 (hD hz).1.2.2.1
  · exact fun x ↦ joint_continuous.comp (continuous_const.prodMk hc).continuousOn
      (fun _ hz ↦ ⟨mem_univ _, hD hz⟩)
  · exact ParetoThresholdGlobal.truth_log_integrable hp _
  · exact fun _ hz hne hEq ↦ hne (hinj hz ht (identifiable (hD ht) (hD hz) hEq).symm)

theorem consistent_of_exclusion [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    (chart : E → Param) {K : Set E} {p : E} (ht : p ∈ K)
    (s : IIDSample P (sliceLaw chart p))
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ log (D x (chart p))) (sliceLog chart))
      (K ∩ {z | ε ≤ dist z p}) δ)
    (m : EstimatorSequence Ω E) (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (sliceLog chart)) K m slack) :
    Consistent P m.estimate p := by
  have hmeas : Measurable (fun x ↦ D x (chart p)) := density_measurable _ _ _ _ _
  have hpos : ∀ᵐ x ∂sliceLaw chart p, 0 < D x (chart p) := by
    apply (ae_withDensity_iff hmeas.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have he : ∀ᵐ x ∂sliceLaw chart p, sliceLog chart x p = (log (D x (chart p)) : EReal) := by
    filter_upwards [hpos] with x hx
    exact ite_eq_left hx
  exact LocalRootExtended.consistent_of_exclusion s ht he hsep m slack hs0 hs hm

end ParetoJointCompact

namespace ParetoJointTransfer

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (j : Free) {p : GB2.Parameter}

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, j.params p z.2.2))
      (univ ×ˢ region) :=
  ParetoJointCompact.joint_continuous.comp
    (f := fun z : ℝ × (ℝ × ℝ) ↦ (z.1, z.2.1, j.params p z.2.2))
    (continuous_fst.prodMk ((continuous_fst.comp continuous_snd).prodMk
      ((j.params_continuous p).comp (continuous_snd.comp continuous_snd)))).continuousOn
    (fun _ hz ↦ ⟨mem_univ _, j.params_mem hp hz.2, ha⟩)

/-- Joint identification on the superunit slice. -/
theorem identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t : ℝ} {z : ℝ × ℝ} (hz : z ∈ region)
    (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (z.1, j.params p z.2)) :
    (t, p j.index) = z := by
  obtain ⟨h1, h2⟩ := Prod.mk.inj (ParetoJointCompact.identifiable (w := (t, p))
    (v := (z.1, j.params p z.2)) ⟨hp, ha⟩ ⟨j.params_mem hp hz, ha⟩ he)
  exact Prod.ext h1 ((congrArg (fun q : GB2.Parameter ↦ q j.index) h2).trans
    (j.params_index p z.2))

theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p j.index) ∈ K)
    (henv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, j.params p z.2) ≤ G x)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (criterion (Free.params j) p)) (K ∩ {z | ε ≤ dist z (t, p j.index)}) δ := by
  have hc : Continuous fun z : ℝ × ℝ ↦ (z.1, j.params p z.2) :=
    continuous_fst.prodMk ((j.params_continuous p).comp continuous_snd)
  have hinj : InjOn (fun z : ℝ × ℝ ↦ (z.1, j.params p z.2)) K := fun a _ b _ h ↦
    Prod.ext (Prod.ext_iff.mp h).1 (by
      simpa [Free.params_index] using congrArg (fun q : Param ↦ q.2 j.index) h)
  have hD : MapsTo (fun z : ℝ × ℝ ↦ (z.1, j.params p z.2)) K ParetoJointCompact.superunit :=
    fun _ hz ↦ ⟨j.params_mem hp (hKD hz), ha⟩
  cases j
  · exact ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, Free.params .scale p z.2))
      hc hinj hK hD ht henv s ε hε
  · exact ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, Free.params .shape p z.2))
      hc hinj hK hD ht henv s ε hε

/-- Joint consistency for all superunit exponents on a compact fitting set. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p j.index) ∈ K)
    (henv : ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, j.params p z.2) ≤ G x)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion (Free.params j) p)) K m slack) :
    Consistent P m.estimate (t, p j.index) := by
  have hex := compact_exclusion j hp ha t hK hKD ht henv s
  cases j
  · exact ParetoJointCompact.consistent_of_exclusion
      (fun z : ℝ × ℝ ↦ (z.1, Free.params .scale p z.2)) ht s hex m slack hs0 hs hm
  · exact ParetoJointCompact.consistent_of_exclusion
      (fun z : ℝ × ℝ ↦ (z.1, Free.params .shape p z.2)) ht s hex m slack hs0 hs hm

end ParetoJointTransfer
end Asymptotics
end
