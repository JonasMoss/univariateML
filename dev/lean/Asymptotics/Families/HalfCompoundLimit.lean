module
public import Asymptotics.Families.HalfPoissonFiniteLaw
public import Asymptotics.Families.RateupMarkedArgmax

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfCompoundLimit
open HalfPoissonFiniteLaw

abbrev Marks := Σ k : ℕ, Fin k→ℝ

theorem sigma_mk_measurable (k : ℕ) : Measurable (fun u : Fin k→ℝ ↦ (⟨k,u⟩ : Marks)) := by
  rw [measurable_iff_le_map]
  exact iInf_le _ k

theorem measurable_on_sigma {E : Type*} [MeasurableSpace E] {f : Marks→E}
    (h : ∀ k,Measurable (fun u : Fin k→ℝ ↦ f ⟨k,u⟩)) : Measurable f := by
  rw [measurable_iff_comap_le]
  apply le_iInf
  intro k
  rw [← MeasurableSpace.comap_le_iff_le_map,MeasurableSpace.comap_comp]
  exact (h k).comap_le

noncomputable def law (c D : ℝ) : Measure Marks :=
  Measure.sum (fun k : ℕ ↦ poissonMeasure (c*D).toNNReal {k} •
    (marksLaw D k).map (fun u : Fin k→ℝ ↦ (⟨k,u⟩ : Marks)))

theorem law_probability {c D : ℝ} (hD : 0<D) : IsProbabilityMeasure (law c D) := by
  constructor
  unfold law
  rw [Measure.sum_apply _ MeasurableSet.univ]
  have he (k : ℕ) : (poissonMeasure (c*D).toNNReal {k} • ((marksLaw D k).map (fun u : Fin k→ℝ ↦ (⟨k,u⟩ : Marks)))) univ=
      poissonMeasure (c*D).toNNReal {k} := by
    let _ := marks_probability hD k
    rw [Measure.smul_apply,Measure.map_apply (sigma_mk_measurable k) MeasurableSet.univ,preimage_univ,measure_univ,smul_eq_mul,mul_one]
  simp_rw [he]
  have h := measure_univ (μ:=poissonMeasure (c*D).toNNReal)
  rw [poissonMeasure,Measure.sum_apply _ MeasurableSet.univ] at h
  simpa [poissonMeasure_singleton,Measure.smul_apply,smul_eq_mul] using h

variable {T : Type*} [MetricSpace T] [CompactSpace T]
noncomputable def value (f : ℝ→C(T,ℝ)) (u : Marks) := sumMarks f u.2

theorem value_measurable {f : ℝ→C(T,ℝ)} (hf : Measurable f) : Measurable (value f) :=
  measurable_on_sigma (fun k ↦ sumMarks_measurable hf)

theorem map_law (c D : ℝ) {f : ℝ→C(T,ℝ)} (hf : Measurable f) :
    (law c D).map (value f)=compound c D f := by
  ext A hA
  rw [Measure.map_apply (value_measurable hf) hA,law,compound,
    Measure.sum_apply _ ((value_measurable hf) hA),Measure.sum_apply _ hA]
  congr 1
  funext k
  rw [Measure.smul_apply,Measure.smul_apply,Measure.map_apply (sigma_mk_measurable k) ((value_measurable hf) hA),
    Measure.map_apply (sumMarks_measurable hf) hA]
  rfl

noncomputable def probCompound (c D : ℝ) (hD : 0<D) (f : ℝ→C(T,ℝ)) (hf : Measurable f) : ProbabilityMeasure C(T,ℝ) :=
  ⟨compound c D f,compound_probability hD hf⟩

/-- Pointwise eventual equality of marks suffices for weak convergence
of compound-Poisson path laws; no global continuity at the origin
of the mark parameter is needed. -/
theorem compound_tendsto {c D : ℝ} (hD : 0<D)
    (f : ℝ→C(T,ℝ)) (hf : Measurable f) (g : ℝ→ℝ→C(T,ℝ))
    (hg : ∀ A,Measurable (g A))
    (he : ∀ x,∀ᶠ A in atTop,g A x=f x) :
    Tendsto (fun A : ℝ ↦ probCompound c D hD (g A) (hg A))
      atTop (𝓝 (probCompound c D hD f hf)) := by
  apply Filter.tendsto_iff_seq_tendsto.mpr
  intro ns hns
  let _ := law_probability (c:=c) hD
  have hval (u : Marks) : Tendsto (fun A ↦ value (g A) u) atTop (𝓝 (value f u)) := by
    apply tendsto_const_nhds.congr'
    have hh := Filter.eventually_all.2 (fun i : Fin u.1 ↦ he (u.2 i))
    filter_upwards [hh] with A hA
    unfold value sumMarks
    simp [hA]
  have hdist : TendstoInMeasure (law c D) (fun n : ℕ ↦ value (g (ns n))) atTop (value f) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (value_measurable (hg (ns n))).aestronglyMeasurable)
      (ae_of_all _ fun u ↦ (hval u).comp hns)
  have h := hdist.tendstoInDistribution (fun n ↦ (value_measurable (hg (ns n))).aemeasurable)
  have heq (A : ℝ) : (⟨(law c D).map (value (g A)),inferInstance⟩ : ProbabilityMeasure C(T,ℝ))=
      ⟨compound c D (g A),compound_probability hD (hg A)⟩ := Subtype.ext (map_law _ _ (hg A))
  have heq' : (⟨(law c D).map (value f),inferInstance⟩ : ProbabilityMeasure C(T,ℝ))=
      ⟨compound c D f,compound_probability hD hf⟩ := Subtype.ext (map_law _ _ hf)
  have ht := h.tendsto
  rw [heq'] at ht
  exact ht.congr (fun n ↦ heq (ns n))

#print axioms compound_tendsto
end Asymptotics.HalfCompoundLimit
end
