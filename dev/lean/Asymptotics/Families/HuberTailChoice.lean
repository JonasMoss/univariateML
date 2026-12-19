module

public import Asymptotics.Families.HuberTailChart
public import Asymptotics.Families.HuberCoreChoice
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # Confinement and measurable selection at normal truth

The standard Gaussian is the chart law at the normal endpoint. Every
competitor within fixed total log likelihood loss therefore lies in
any prescribed neighborhood with probability tending to one. Select
on the closed unit ball about that endpoint for both the unrestricted
chart and its normal face.

## Deviations

Selections use the compact restriction on exceptional samples. No
uniqueness of the maximizing parameters is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open Face HuberEndpointConsistency
open HuberRegular (chartDomain)
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def Wins (s : IIDSample P N) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ chartDomain ∧ ∀ p ∈ chartDomain, score s n ω p ≤ score s n ω q

def Choice (s : IIDSample P N) (q : ℕ → Ω → V) :=
  (∀ n, AEMeasurable (q n) P) ∧ ∀ᶠ i in highProbability P, Wins s i.1 i.2 (q i.1 i.2)

theorem score_meas (s : IIDSample P N) {q : ℕ → Ω → V}
    (hq : ∀ n, AEMeasurable (q n) P) (n : ℕ) :
    AEMeasurable (fun ω ↦ score s n ω (q n ω)) P :=
  Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
    HuberCore.chartLog_meas.comp_aemeasurable ((s.law i).aemeasurable.prodMk (hq n))

variable [IsProbabilityMeasure P]

def Competes (s : IIDSample P N) (W : ℝ) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ chartDomain ∧ score s n ω truth ≤ score s n ω q + W

theorem confine (s : IIDSample P N) (W : ℝ) {r : ℝ} (hr : 0 < r) :
    ∀ᶠ i in highProbability P, ∀ q, Competes s W i.1 i.2 q → dist q truth < r := by
  let sample : IIDSample P (chartLaw truth) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← truth_law]; exact s.law i⟩
  obtain ⟨δ,hd,G,hg,h⟩ := endpoint_excludes truth_mem (Or.inr rfl) sample hr
  have he : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := highProbability_iff.mpr hg
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹ * W) atTop (𝓝 0) := by
    simpa using (tendsto_natCast_atTop_atTop (R := ℝ)).inv_tendsto_atTop.mul_const W
  filter_upwards [he,highProbability_atTop P (ht.eventually (gt_mem_nhds hd))]
    with i hi hn q hq
  by_contra hh
  have hu := h _ _ hi q ⟨hq.1,hh⟩
  have hv := mul_le_mul_of_nonneg_left hq.2 (by positivity : 0 ≤ (i.1:ℝ)⁻¹)
  change δ < (i.1:ℝ)⁻¹ * score s i.1 i.2 truth - (i.1:ℝ)⁻¹ * score s i.1 i.2 q at hu
  linarith only [hu,hv,hn]

theorem exists_restricted (s : IIDSample P N) {S : Set V}
    (hc : IsClosed S) (h0 : truth ∈ S) (hd : S ⊆ chartDomain) :
    ∃ q : ℕ → Ω → V, (∀ n, AEMeasurable (q n) P) ∧
      (∀ n, AEMeasurable (fun ω ↦ score s n ω (q n ω)) P) ∧
      ∀ᶠ i in highProbability P, q i.1 i.2 ∈ S ∧
        ∀ p ∈ S, score s i.1 i.2 p ≤ score s i.1 i.2 (q i.1 i.2) := by
  let K := S ∩ Metric.closedBall truth 1
  have hk : IsCompact K := (isCompact_closedBall _ _).inter_left hc
  have hz : truth ∈ K := ⟨h0,Metric.mem_closedBall_self zero_le_one⟩
  obtain ⟨q,hq,hv,hw⟩ := HuberCore.compact_select s hk ⟨_,hz⟩ (fun _ h ↦ hd h.1)
  refine ⟨q,hq,hv,?_⟩
  filter_upwards [confine s 0 one_pos] with i hi
  obtain ⟨hq',hm⟩ := hw i.1 i.2
  refine ⟨hq'.1,?_⟩
  intro p hp
  rcases le_total (score s i.1 i.2 p) (score s i.1 i.2 truth) with h|h
  · exact h.trans (hm truth hz)
  exact hm p ⟨hp,Metric.mem_closedBall.mpr (hi p ⟨hd hp,by simpa using h⟩).le⟩

theorem exists_choice_value (s : IIDSample P N) :
    ∃ q, Choice s q ∧ ∀ n, AEMeasurable (fun ω ↦ score s n ω (q n ω)) P := by
  obtain ⟨q,hq,hv,hw⟩ := exists_restricted s (StudentSmallDf.closedDomain_closed 1)
    truth_mem (Subset.refl chartDomain)
  exact ⟨q,⟨hq,hw⟩,hv⟩

theorem exists_choice (s : IIDSample P N) : ∃ q, Choice s q := by
  obtain ⟨q,hq,_⟩ := exists_choice_value s
  exact ⟨q,hq⟩

theorem exists_face_value (s : IIDSample P N) :
    ∃ v : ℕ → Ω → ℝ, (∀ n, AEMeasurable (v n) P) ∧
      ∀ᶠ i in highProbability P, ∃ q ∈ chartDomain, q 2 = 1 ∧
        v i.1 i.2 = score s i.1 i.2 q ∧
        ∀ p ∈ chartDomain, p 2 = 1 → score s i.1 i.2 p ≤ v i.1 i.2 := by
  let S := chartDomain ∩ {q : V | q 2 = 1}
  have hc : IsClosed S := (StudentSmallDf.closedDomain_closed 1).inter
    (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2) continuous_const)
  obtain ⟨q,_,hv,hw⟩ := exists_restricted s hc ⟨truth_mem,rfl⟩ inter_subset_left
  refine ⟨_,hv,?_⟩
  filter_upwards [hw] with i hi
  exact ⟨q i.1 i.2,hi.1.1,hi.1.2,rfl,fun p hp hz ↦ hi.2 p ⟨hp,hz⟩⟩

end
end Asymptotics.HuberTail
end
