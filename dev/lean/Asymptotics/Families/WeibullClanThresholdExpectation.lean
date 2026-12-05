module

public import Asymptotics.Families.WeibullClanBlockExpectation

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan

@[expose] noncomputable def minObs {n : ℕ} (y : Fin n → ℝ) : ℝ := ⨅ i, y i
@[expose] noncomputable def maxObs {n : ℕ} (y : Fin n → ℝ) : ℝ := ⨆ i, y i

theorem minObs_le {n : ℕ} (y : Fin n → ℝ) (i : Fin n) : minObs y≤y i :=
  ciInf_le (Finite.bddBelow_range _) i

theorem le_maxObs {n : ℕ} (y : Fin n → ℝ) (i : Fin n) : y i≤maxObs y :=
  le_ciSup (Finite.bddAbove_range _) i

theorem minObs_attained {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) :
    ∃ i, y i=minObs y := by
  letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image Finset.univ y Finset.univ_nonempty
  exact ⟨i,le_antisymm (le_ciInf fun j ↦ hi j (Finset.mem_univ _)) (minObs_le y i)⟩

theorem maxObs_attained {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) :
    ∃ i, y i=maxObs y := by
  letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_max_image Finset.univ y Finset.univ_nonempty
  exact ⟨i,le_antisymm (le_maxObs y i) (ciSup_le fun j ↦ hi j (Finset.mem_univ _))⟩

theorem minObs_measurable (n : ℕ) : Measurable (minObs (n:=n)) :=
  Measurable.iInf fun i ↦ measurable_pi_apply i

theorem maxObs_measurable (n : ℕ) : Measurable (maxObs (n:=n)) :=
  Measurable.iSup fun i ↦ measurable_pi_apply i

@[expose] noncomputable def lowerTrace (n : ℕ) (y : Fin n → ℝ) : ℝ :=
  -log ((∑ i, (y i-minObs y))/n)

@[expose] noncomputable def upperTrace (n : ℕ) (y : Fin n → ℝ) : ℝ :=
  -log ((∑ i, (maxObs y-y i))/n)-1

theorem lowerTrace_measurable (n : ℕ) : Measurable (lowerTrace n) :=
  ((Finset.measurable_fun_sum _ fun i _ ↦ (measurable_pi_apply i).sub (minObs_measurable n)).div_const _).log.neg

theorem upperTrace_measurable (n : ℕ) : Measurable (upperTrace n) :=
  (((Finset.measurable_fun_sum _ fun i _ ↦ (maxObs_measurable n).sub (measurable_pi_apply i)).div_const _).log.neg).sub_const _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "μ" n => (Measure.pi fun _ : Fin n ↦ ν)

theorem lowerTrace_bad_tendsto (s : IIDSample P ν)
    (hl : ∀ a : ℝ, 0<ν (Iio a)) (hc : 0<ν (Ici 0)) (B : ℝ) :
    Tendsto (fun n ↦ (μ n).real {y | B<lowerTrace n y}) atTop (𝓝 0) := by
  obtain ⟨G,hG,hgood⟩ := lower_mean_distance (s:=s) hl hc (exp (-B))
  have hbound (n : ℕ) : (μ n) {y | B<lowerTrace n y}≤P (G n)ᶜ := by
    have h := s.tupleLaw (index:=fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
    rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable
      (measurableSet_lt measurable_const (lowerTrace_measurable n))]
    apply measure_mono
    intro w hw hG'
    obtain ⟨hn,hD⟩ := hgood n w hG'
    have hmean := hD (minObs (fun i : Fin n ↦ s.obs i w)) (minObs_le _)
    have hh := log_lt_log (exp_pos _) hmean
    rw [log_exp] at hh
    change B<lowerTrace n (fun i ↦ s.obs i w) at hw
    unfold lowerTrace at hw
    linarith
  apply (ENNReal.tendsto_toReal_zero_iff (fun n ↦ measure_ne_top _ _)).mpr
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall hbound)

theorem upperTrace_bad_tendsto (s : IIDSample P ν)
    (hr : ∀ a : ℝ, 0<ν (Ioi a)) (hc : 0<ν (Iic 0)) (B : ℝ) :
    Tendsto (fun n ↦ (μ n).real {y | B<upperTrace n y}) atTop (𝓝 0) := by
  let ν' := ν.map (fun x : ℝ ↦ -x)
  let : IsProbabilityMeasure ν' := (Measure.isProbabilityMeasure_map_iff measurable_neg.aemeasurable).mpr inferInstance
  let s' := s.mapObservations (e:=fun x : ℝ ↦ -x) measurable_neg
  have hl (a : ℝ) : 0<ν' (Iio a) := by
    unfold ν'
    rw [Measure.map_apply measurable_neg measurableSet_Iio]
    rw [show (fun x : ℝ ↦ -x) ⁻¹' Iio a=Ioi (-a) by ext x; simp]
    exact hr _
  have hcent : 0<ν' (Ici 0) := by
    unfold ν'
    rw [Measure.map_apply measurable_neg measurableSet_Ici]
    rw [show (fun x : ℝ ↦ -x) ⁻¹' Ici 0=Iic 0 by ext x; simp]
    exact hc
  obtain ⟨G,hG,hgood⟩ := lower_mean_distance (s:=s') hl hcent (exp (-(B+1)))
  have hbound (n : ℕ) : (μ n) {y | B<upperTrace n y}≤P (G n)ᶜ := by
    have h := s.tupleLaw (index:=fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
    rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable
      (measurableSet_lt measurable_const (upperTrace_measurable n))]
    apply measure_mono
    intro w hw hG'
    obtain ⟨hn,hD⟩ := hgood n w hG'
    have hmean := hD (-maxObs (fun i : Fin n ↦ s.obs i w))
      (fun i ↦ neg_le_neg (le_maxObs (fun j : Fin n ↦ s.obs j w) i))
    have he : (∑ i : Fin n,(s'.obs i w - -maxObs (fun j : Fin n ↦ s.obs j w)))=
        ∑ i : Fin n,(maxObs (fun j : Fin n ↦ s.obs j w)-s.obs i w) := by
      apply Finset.sum_congr rfl
      intro i _
      change -s.obs i w - -maxObs _ = _
      ring
    rw [he] at hmean
    have hh := log_lt_log (exp_pos _) hmean
    rw [log_exp] at hh
    change B<upperTrace n (fun i ↦ s.obs i w) at hw
    unfold upperTrace at hw
    linarith
  apply (ENNReal.tendsto_toReal_zero_iff (fun n ↦ measure_ne_top _ _)).mpr
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall hbound)

end Asymptotics.WeibullClan
end
