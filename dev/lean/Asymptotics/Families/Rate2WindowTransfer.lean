module
public import Asymptotics.Families.Rate2JointGrid
import Mathlib.Topology.MetricSpace.Thickening

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.Rate2WindowTransfer

variable {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  [MetricSpace E] [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]

/-- Converging together in arbitrary measurable metric payloads.
Both approximation errors may use the same finite truncation, with
no independence assumption between the path and other coordinates. -/
theorem window_transfer (X : ℕ→Ω→E) (Y : Ω'→E)
    (hX : ∀ n,AEMeasurable (X n) P) (hY : AEMeasurable Y Q)
    (Xw : ℕ→ℕ→Ω→E) (Yw : ℕ→Ω'→E)
    (hlim : ∀ k,TendstoInDistribution (Xw k) atTop (Yw k) (fun _ ↦ P) Q)
    (happrox : ∀ δ>0,∀ η : ℝ≥0∞,0<η → ∃ k : ℕ,
      (∀ᶠ n in atTop,P {ω | δ<dist (X n ω) (Xw k n ω)}≤η) ∧
      Q {ω | δ<dist (Y ω) (Yw k ω)}≤η) :
    TendstoInDistribution X atTop Y (fun _ ↦ P) Q := by
  refine ⟨hX,hY,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro C hC
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  let ν := Q.map Y
  have hν : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff hY).2 inferInstance
  let e : ℝ≥0∞ := (η:ℝ≥0∞)/3
  have he : 0<e := ENNReal.div_pos (by exact_mod_cast hη.ne') (by norm_num)
  have hC' : ν C<ν C+e := ENNReal.lt_add_right (measure_ne_top _ _) he.ne'
  have hclose := tendsto_measure_cthickening_of_isClosed (μ:=ν) (s:=C)
    ⟨1,one_pos,measure_ne_top _ _⟩ hC
  obtain ⟨r,hr,hrp⟩ := (((hclose.mono_left (nhdsWithin_le_nhds :
      𝓝[>] (0:ℝ)≤𝓝 0)).eventually (Iio_mem_nhds hC')).and self_mem_nhdsWithin).exists
  let δ := r/2
  have hδ : 0<δ := half_pos hrp
  obtain ⟨k,hP,hQ⟩ := happrox δ hδ e he
  let D := cthickening δ C
  have hPm (n : ℕ) : (P.map (X n)) C≤(P.map (Xw k n)) D+
      P {ω | δ<dist (X n ω) (Xw k n ω)} := by
    rw [Measure.map_apply_of_aemeasurable (hX n) hC.measurableSet,
      Measure.map_apply_of_aemeasurable ((hlim k).forall_aemeasurable n) isClosed_cthickening.measurableSet]
    apply (measure_mono (t:=(Xw k n ⁻¹' D)∪{ω | δ<dist (X n ω) (Xw k n ω)}) ?_).trans
      (measure_union_le _ _)
    intro ω hω
    by_cases h : δ<dist (X n ω) (Xw k n ω)
    · exact Or.inr h
    · exact Or.inl (mem_cthickening_of_dist_le _ _ _ _ hω (by rw [dist_comm]; exact le_of_not_gt h))
  have hQm : (Q.map (Yw k)) D≤ν (cthickening r C)+e := by
    rw [Measure.map_apply_of_aemeasurable (hlim k).aemeasurable_limit isClosed_cthickening.measurableSet,
      show ν (cthickening r C)=Q (Y ⁻¹' cthickening r C) from
        Measure.map_apply_of_aemeasurable hY isClosed_cthickening.measurableSet]
    apply (measure_mono (t:=(Y ⁻¹' cthickening r C)∪{ω | δ<dist (Y ω) (Yw k ω)}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_right hQ _))
    intro ω hω
    by_cases h : δ<dist (Y ω) (Yw k ω)
    · exact Or.inr h
    · left
      have hh : Y ω∈cthickening δ D :=
        mem_cthickening_of_dist_le _ _ _ _ hω (le_of_not_gt h)
      have hh' := cthickening_cthickening_subset hδ.le hδ.le C hh
      simpa [δ,show r/2+r/2=r by ring] using hh'
  have hineq : ∀ᶠ n in atTop,(P.map (X n)) C≤(P.map (Xw k n)) D+e := by
    filter_upwards [hP] with n hn
    exact (hPm n).trans (add_le_add_right hn _)
  have H := limsup_le_limsup hineq
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at H
  have hport := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto
    (hlim k).tendsto (F:=D) isClosed_cthickening
  simp only [ProbabilityMeasure.coe_mk] at hport
  have htot : limsup (fun n ↦ (P.map (X n)) C) atTop≤ν C+e+e+e :=
    H.trans ((add_le_add_left hport e).trans
      (by
        have H' := hQm.trans (add_le_add hr.le le_rfl)
        simpa [add_comm,add_assoc,add_left_comm] using add_le_add H' (le_refl e)))
  have heq : e+e+e=(η:ℝ≥0∞) := by
    rw [←two_mul,←add_one_mul,show (2:ℝ≥0∞)+1=3 by norm_num,
      ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  simpa [add_assoc,←heq,ν] using htot

#print axioms window_transfer
end Asymptotics.Rate2WindowTransfer
