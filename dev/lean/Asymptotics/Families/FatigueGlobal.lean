module

public import Asymptotics.Families.FatigueMovingLimit
public import Asymptotics.Families.FatigueComparison
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-!
# Global Birnbaum–Saunders fits on proper coordinate slices

The parameter order is threshold, shape, scale. An embedding lists the
free coordinates in any order. The omitted coordinates are held at their
true values. The likelihood uses the physical density on the full slice,
assigning bottom to support violations.

## Deviations

The separation and attainment events have probabilities tending to one.
The written argument additionally gives eventual almost sure attainment.
The limit result is pointwise at the given truth. No uniqueness,
uniformity over truths, or unrestricted three-free fit is asserted.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.FatigueMoving

open FatigueFixedThresholdLocal FatigueExterior
local notation "V" => FatigueFixedThresholdLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem report_point (t : ℝ) (p : V) : report t p = point t (p 0) (p 1) :=
  (point_eta (report t p)).symm

theorem full_support (hp : p ∈ domain) : volume ≪ law p := by
  intro S hS
  have h : ∀ᵐ y ∂law p, y ∉ S := by simpa [ae_iff] using hS
  have he := (ae_withDensity_iff (μ:=volume)
    (continuous_log hp).measurable.exp.ennreal_ofReal).mp h
  have hh : ∀ᵐ y ∂volume, y ∉ S :=
    he.mono fun y hy ↦ hy (ENNReal.ofReal_ne_zero_iff.mpr (exp_pos _))
  simpa [ae_iff] using hh

/-- The true per-observation log density of physical data has finite
expectation, including the Jacobian of the log-excess transform. -/
theorem physical_integrable (hp : p ∈ domain) :
    Integrable (fun y ↦ UnivariateML.Fatigue.logDensity (p 0) (p 1) (exp y)) (law p) := by
  have hi := integrable_logDensity hp hp
  have hy := (integrable_profile_parts hp).2.2
  rw [law_eq_safe hp] at hi hy
  apply (hi.sub hy).congr
  exact ae_of_all _ fun y ↦ by simp only [Pi.sub_apply,L,safe_eq hp,logDensity,add_sub_cancel_right]

theorem compact_benchmark (hp : p ∈ domain) (t : ℝ) (s : IIDSample P (law p))
    {r : ℝ} (hr : 0 < r) (K : Set W) (hK : IsCompact K) (ht : report t p ∈ K)
    (hKD : ∀ z ∈ K, z ∈ jointDomain) :
    ∃ δ : ℝ, 0 < δ ∧ ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ z ∈ K, r ≤ dist z (report t p) →
        extendedTotal s (fitLog t) n ω z + (((n:ℝ)*δ:ℝ):EReal) <
          extendedTotal s (fitLog t) n ω (report t p) := by
  have he : sliceLaw (id : W → W) (report t p) = physicalLaw t p := by
    simp only [sliceLaw,id_eq,report_tail,report_zero]
  let u := physicalSample t p s
  let v : IIDSample P (sliceLaw id (report t p)) :=
    ⟨u.obs,u.independent,fun i ↦ he.symm ▸ u.law i⟩
  obtain ⟨δ,hd,hex⟩ := compact_exclusion id continuous_id Function.injective_id
    hK hKD ht v r hr
  have hb : ∀ᵐ x ∂sliceLaw id (report t p), sliceLog id x (report t p) =
      (Real.log (density (report t p 0) (tail (report t p)) x) : EReal) := by
    rw [he]
    apply (ae_withDensity_iff (density_measurable hp t).ennreal_ofReal).mpr
    refine ae_of_all _ fun x hx ↦ ?_
    simp only [sliceLog,id_eq,report_zero,report_tail,LocalRootExtended.densityLog,
      ite_eq_left (ENNReal.ofReal_ne_zero_iff.mp hx)]
  obtain ⟨G,hG,hg⟩ := hex.benchmark hd.le hb
  refine ⟨δ,hd,G,hG,fun n ω hw z hz hdist ↦ ?_⟩
  have htotal (q : W) : extendedTotal v (sliceLog id) n ω q = extendedTotal s (fitLog t) n ω q := by
    apply Finset.sum_congr rfl
    intro i _
    exact (fitLog_eq t (s.obs i ω) q).symm
  simpa only [htotal] using hg n ω hw z ⟨hz,hdist⟩

/-- A simultaneous exterior gap on the union of the three held planes.
The radius may be chosen arbitrarily small in the physical domain. -/
theorem planes_gap (hp : p ∈ domain) (t : ℝ) (s : IIDSample P (law p))
    {r : ℝ} (hr : 0 < r) (hb : Metric.closedBall (report t p) r ⊆ jointDomain) :
    ∃ δ : ℝ, 0 < δ ∧ ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ z ∈ planes t (p 0) (p 1), r ≤ dist z (report t p) →
        extendedTotal s (fitLog t) n ω z + (((n:ℝ)*δ:ℝ):EReal) <
          extendedTotal s (fitLog t) n ω (report t p) := by
  let := law_isProbabilityMeasure hp
  have hm : Measurable (fun y ↦ UnivariateML.Fatigue.logDensity (p 0) (p 1) (exp y)) := by
    have he : (fun y ↦ UnivariateML.Fatigue.logDensity (p 0) (p 1) (exp y)) =
        fun y ↦ logDensity y p - y := by funext y; simp [logDensity]
    rw [he]
    exact (continuous_log hp).measurable.sub measurable_id'
  have hc := compact_benchmark hp t s hr
  rw [report_point] at hb hc ⊢
  exact comparison s (full_support hp) t hp.1 hp.2 hr (fun _ hz ↦ hb hz) hm
    (physical_integrable hp) hc

/-- All shape and scale restrictions, with no localization or data cutoff. -/
noncomputable def globalDomain (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) : Set F :=
  freeChart t p e ⁻¹' jointDomain

noncomputable def localBall (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3) : Set F :=
  Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp t)

theorem ball_subset (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3) :
    localBall hp t e ⊆ globalDomain t p e := by
  intro q hq
  apply (regularRadius_spec hp t).2.1
  rw [Metric.mem_closedBall,← freeChart_truth t p e,(freeChart_isometry t p e).dist_eq]
  exact hq

theorem slice_gap (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (held : ∃ i, i ∉ range e) (s : IIDSample P (law p)) :
    ∃ δ > 0, ExteriorGap P (extendedTotal s (fun y q ↦ fitLog t y (freeChart t p e q)))
      (globalDomain t p e) (localBall hp t e) δ := by
  obtain ⟨hr,hb,_⟩ := regularRadius_spec hp t
  obtain ⟨δ,hδ,G,hG,hg⟩ := planes_gap hp t s hr hb
  refine ⟨δ,hδ,G,hG,?_⟩
  rintro n ω hw q ⟨hq,ho⟩
  let u := Held.freeTruth e (report t p)
  refine ⟨u,Metric.mem_closedBall_self hr.le,?_⟩
  have hh : freeChart t p e q ∈ planes t (p 0) (p 1) := by
    have hd : freeChart t p e q ∈ jointDomain := hq
    refine ⟨hd.1,hd.2,?_⟩
    obtain ⟨i,hi⟩ := held
    have h := Held.chart_held e (report t p) q hi
    fin_cases i
    · exact Or.inl h
    · exact Or.inr (Or.inl h)
    · exact Or.inr (Or.inr h)
  have hd : regularRadius hp t ≤ dist (freeChart t p e q) (report t p) := by
    rw [← freeChart_truth t p e,(freeChart_isometry t p e).dist_eq]
    exact (lt_of_not_ge ho).le
  change extendedTotal s (fitLog t) n ω (freeChart t p e q) + _ <
    extendedTotal s (fitLog t) n ω (freeChart t p e u)
  rw [show freeChart t p e u = report t p from freeChart_truth t p e]
  exact hg n ω hw _ hh hd


/-- Joint continuity for physical data, including a moving support edge.
Translate the datum to zero before applying the fixed-datum theorem. -/
theorem joint_density {E : Type*} [TopologicalSpace E] (f : E → W) (hf : Continuous f)
    {K : Set E} (hc : IsCompact K) (hne : K.Nonempty) (hd : ∀ q ∈ K, f q ∈ jointDomain) :
    ContinuousOn (fun z : ℝ × E ↦ density (f z.2 0) (tail (f z.2)) z.1) (univ ×ˢ K) := by
  let S := tail '' (f '' K)
  have hs : IsCompact S := (hc.image hf).image tail_continuous
  have hsd : S ⊆ domain := by rintro _ ⟨_,⟨q,hq,rfl⟩,rfl⟩; exact hd q hq
  have hh := continuousOn_density_param hs ((hne.image f).image tail) hsd 0
  let g (z : ℝ × E) := point (f z.2 0-z.1) (f z.2 1) (f z.2 2)
  have ht (z : ℝ × E) : tail (g z) = tail (f z.2) := by
    ext i; fin_cases i <;> rfl
  have ha (i : Fin 3) : Continuous (fun z : ℝ × E ↦ f z.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp (hf.comp continuous_snd)
  have hg : ContinuousOn g (univ ×ˢ K) :=
    point_continuous ((ha 0).sub continuous_fst).continuousOn (ha 1).continuousOn
      (ha 2).continuousOn
  have hm : MapsTo g (univ ×ˢ K) (tail ⁻¹' S) := by
    intro z hz
    change tail (g z) ∈ S
    rw [ht]
    exact ⟨_,⟨_,hz.2,rfl⟩,rfl⟩
  apply (hh.comp hg hm).congr
  intro z _
  change _ = density (g z 0) (tail (g z)) 0
  rw [ht,show g z 0 = f z.2 0-z.1 from rfl]
  simp [density,sub_neg,neg_sub]

/-- The physical criterion depends only on the specified holds. -/
theorem freeChart_eq {t t' : ℝ} {p p' : V} (e : Fin k ↪ Fin 3)
    (hh : ∀ i ∉ range e, report t p i = report t' p' i) :
    freeChart t p e = freeChart t' p' e := by
  funext q
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨j,rfl⟩ := hi
    exact (Held.chart_free e _ q j).trans (Held.chart_free e _ q j).symm
  · exact (Held.chart_held e _ q hi).trans ((hh i hi).trans (Held.chart_held e _ q hi).symm)

/-- One measurable finite-sample rule works at every truth agreeing
with the holds. The reference vector may be chosen before observing
data or specifying a law. It only supplies the held coordinates. -/
theorem exists_global_rule (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3) :
    ∃ a : (n : ℕ) → (Fin n → ℝ) → F, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ globalDomain t p e ∧
        ((∃ q ∈ globalDomain t p e, IsMaxOn
          (fun z ↦ ∑ i, sliceLog (freeChart t p e) (x i) z) (globalDomain t p e) q) →
          IsMaxOn (fun z ↦ ∑ i, sliceLog (freeChart t p e) (x i) z)
            (globalDomain t p e) (a n x)) := by
  have hf := (freeChart_isometry t p e).continuous
  have ho : IsOpen (globalDomain t p e) := isOpen_jointDomain.preimage hf
  have hs : IsSigmaCompact (globalDomain t p e) := by
    let := ho.locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hn : (globalDomain t p e).Nonempty := by
    refine ⟨Held.freeTruth e (report t p),?_⟩
    rw [globalDomain,mem_preimage,freeChart_truth]
    exact report_mem hp t
  apply exists_density_rule (L:=sliceLog (freeChart t p e))
    (g:=fun z : ℝ × F ↦ density (freeChart t p e z.2 0) (tail (freeChart t p e z.2)) z.1)
    hs hn
  · exact fun _ hk hc hne ↦ joint_density (freeChart t p e) hf hc hne (fun _ hq ↦ hk hq)
  intro x q
  rw [sliceLog,LocalRootExtended.densityLog,ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

theorem exists_log_fit (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (held : ∃ i, i ∉ range e) (s : IIDSample P (law p)) :
    ∃ m, ExactMaximum P (extendedTotal s (fun y q ↦ fitLog t y (freeChart t p e q)))
      (globalDomain t p e) m := by
  obtain ⟨δ,hδ,hg⟩ := slice_gap hp t e held s
  have hc : IsCompact (localBall hp t e) := isCompact_closedBall _ _
  have hn : (localBall hp t e).Nonempty := ⟨_,Metric.mem_closedBall_self
    (regularRadius_spec hp t).1.le⟩
  have h := joint_density (freeChart t p e) (freeChart_isometry t p e).continuous hc hn
    (fun q hq ↦ show freeChart t p e q ∈ jointDomain from ball_subset hp t e hq)
  let φ (z : ℝ × F) := (t+exp z.1,z.2)
  have hφ : Continuous φ := by unfold φ; fun_prop
  apply hg.exists_exact_density s hδ.le (ball_subset hp t e) hc hn
    (h.comp hφ.continuousOn (fun _ hz ↦ ⟨trivial,hz.2⟩))
  intro y q
  rw [fitLog_eq,LocalRootExtended.densityLog,ENNReal.log_ofReal]
  simp only [Function.comp_apply,φ]
  split_ifs <;> first | rfl | linarith

/-- Pull back an arbitrary iid physical sample. The equality holds
simultaneously in the parameter, including all infeasible trials. -/
theorem lift_physical (t : ℝ) (p : V) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw t p)) :
    ∃ v : IIDSample P (law p), ∀ᵐ ω ∂P, ∀ n,
      extendedTotal s (sliceLog (freeChart t p e)) n ω =
        extendedTotal v (fun y q ↦ fitLog t y (freeChart t p e q)) n ω := by
  have hf : Measurable (fun y : ℝ ↦ t+exp y) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (x-t)) := by fun_prop
  obtain ⟨v,hv⟩ := IIDSample.lift_map hf hg
    (by intro y; simp) (physicalLaw_map t p) s
  refine ⟨v,?_⟩
  filter_upwards [hv] with ω hw
  intro n
  funext q
  apply Finset.sum_congr rfl
  intro i _
  rw [← hw i]
  exact (fitLog_eq t (v.obs i ω) (freeChart t p e q)).symm

/-- A measurable sequence attaining the unrestricted-in-the-free-coordinates
physical likelihood maximum with probability tending to one. -/
theorem exists_global_fit (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (held : ∃ i, i ∉ range e) (s : IIDSample P (physicalLaw t p)) :
    ∃ m, Frechet.ExtendedMaximizes s (sliceLog (freeChart t p e)) (globalDomain t p e) m := by
  obtain ⟨v,hv⟩ := lift_physical t p e s
  obtain ⟨m,hm⟩ := exists_log_fit hp t e held v
  exact ⟨m,hm.congr_ae (g:=extendedTotal s (sliceLog (freeChart t p e)))
    (hv.mono fun _ h n ↦ (h n).symm)⟩

/-- Every global near fit on a proper slice has the inverse-information
Gaussian limit. No preliminary consistency or confinement assumption. -/
theorem global_near_limit (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (held : ∃ i, i ∉ range e) (s : IIDSample P (physicalLaw t p))
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog (freeChart t p e))
      (globalDomain t p e) m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p))
        ((jointInformation p).submatrix e e) := by
  obtain ⟨v,hv⟩ := lift_physical t p e s
  obtain ⟨δ,hδ,hgap⟩ := slice_gap hp t e held v
  have hm' : NearMaximum P (extendedTotal s (sliceLog (freeChart t p e)))
      (globalDomain t p e) m slack := hm
  have hlocal := hgap.restrict hδ (ball_subset hp t e) hs (hm'.congr_ae hv)
  have hK : IsCompact (localBall hp t e) := isCompact_closedBall _ _
  have ht : Held.freeTruth e (report t p) ∈ interior (localBall hp t e) := by
    apply interior_mono (Metric.ball_subset_closedBall (x:=Held.freeTruth e (report t p))
      (ε:=regularRadius hp t))
    rw [Metric.isOpen_ball.interior_eq]
    exact Metric.mem_ball_self (regularRadius_spec hp t).1
  obtain ⟨h1,h2,_⟩ := compact_slice_limit hp t e v hK (Subset.refl _) ht m slack hs0 hs hlocal
  exact ⟨h1,h2⟩

/-- In particular every measurable global maximizer sequence is efficient.
The all-free case is excluded by the omitted-coordinate hypothesis. -/
theorem global_limit (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (held : ∃ i, i ∉ range e) (s : IIDSample P (physicalLaw t p))
    (m : EstimatorSequence Ω F)
    (hm : Frechet.ExtendedMaximizes s (sliceLog (freeChart t p e)) (globalDomain t p e) m) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p))
        ((jointInformation p).submatrix e e) := by
  refine global_near_limit hp t e held s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) ?_ hm.near_zero
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simp [not_le.mpr hε]

end Asymptotics.FatigueMoving
end
