module

public import Asymptotics.Families.WeibullClanExpectedTail
public import Asymptotics.Confine.Blocks

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan

/-- Strict KL separation using a real, integrable upper function even when
the competing log density itself has nonintegrable negative part. -/
theorem strict_kl_floor {L G : ℝ → ℝ} (hL : Continuous L) (hG : Continuous G)
    (hneq : ∃ x,L x≠G x)
    (hLi : Integrable (fun x ↦ exp (L x))) (hLn : (∫ x,exp (L x))=1)
    (hGi : Integrable (fun x ↦ exp (G x))) (hGn : (∫ x,exp (G x))=1)
    (hLog : Integrable L (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x))))) :
    ∃ floor : ℝ → ℝ, Measurable floor ∧
      Integrable floor (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))) ∧
      (∀ x,G x≤floor x) ∧
      (∫ x,floor x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))))<
        ∫ x,L x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))) := by
  let ν := volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))
  have hν : IsProbabilityMeasure ν := by
    constructor
    change volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x))) univ=1
    rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
      ← ofReal_integral_eq_lintegral_ofReal hLi (ae_of_all _ fun _ ↦ (exp_pos _).le),
      hLn,ENNReal.ofReal_one]
  letI : IsProbabilityMeasure ν := hν
  let r (x : ℝ) := exp (G x-L x)
  have hr : Continuous r := continuous_exp.comp (hG.sub hL)
  have hri : Integrable r ν := by
    change Integrable r (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x))))
    rw [integrable_withDensity_iff_integrable_smul' hL.measurable.exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
    convert hGi using 1
    funext x
    unfold r
    rw [← exp_add,show L x+(G x-L x)=G x by ring]
  have hrn : (∫ x,r x ∂ν)=1 := by
    change (∫ x,r x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))))=1
    rw [integral_withDensity_eq_integral_toReal_smul hL.measurable.exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
    simp_rw [show ∀ x,exp (L x)*r x=exp (G x) by
      intro x; unfold r; rw [← exp_add,show L x+(G x-L x)=G x by ring]]
    exact hGn
  let gap (x : ℝ) := r x-1-(G x-L x)
  let d (x : ℝ) := min 1 (gap x)
  have hg (x : ℝ) : 0≤gap x := by
    unfold gap r
    linarith [add_one_le_exp (G x-L x)]
  have hd0 (x : ℝ) : 0≤d x := le_min zero_le_one (hg x)
  have hdc : Continuous d := continuous_const.min ((hr.sub continuous_const).sub (hG.sub hL))
  have hdi : Integrable d ν := (integrable_const (1:ℝ)).mono' hdc.measurable.aestronglyMeasurable
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hd0 x)]; exact min_le_left _ _)
  obtain ⟨x,hx⟩ := hneq
  have hdx : 0<d x := by
    have hne : r x≠1 := by
      unfold r
      intro h
      have he := exp_injective (h.trans exp_zero.symm)
      exact hx (by linarith)
    have H := log_lt_sub_one_of_pos (exp_pos (G x-L x)) hne
    rw [log_exp] at H
    exact lt_min one_pos (by unfold gap r; linarith)
  have hdpos : 0<∫ x,d x ∂ν := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ hd0 x) hdi).mpr
    have ho : IsOpen {x | 0<d x} := isOpen_lt continuous_const hdc
    obtain ⟨ε,hε,H⟩ := Metric.isOpen_iff.mp ho x hdx
    have hsub : Ioo (x-ε/2) (x+ε/2)⊆Function.support d := by
      intro y hy
      have hh : y∈Metric.ball x ε := by
        rw [Metric.mem_ball,Real.dist_eq,abs_lt]
        constructor <;> linarith [hy.1,hy.2]
      exact (H hh).ne'
    exact (density_interval_pos hL.measurable (show x-ε/2<x+ε/2 by linarith)).trans_le
      (measure_mono hsub)
  change Integrable L ν at hLog
  let floor (x : ℝ) := L x+r x-1-d x
  have hfi : Integrable floor ν := (((hLog.add hri).sub (integrable_const _)).sub hdi)
  refine ⟨floor,(((hL.add hr).sub continuous_const).sub hdc).measurable,hfi,?_,?_⟩
  · intro x
    have h := min_le_right 1 (gap x)
    dsimp [floor,d,gap] at *
    linarith
  · change (∫ x,floor x ∂ν)<∫ x,L x ∂ν
    have hI : Integrable (fun x ↦ L x+r x-1) ν := (hLog.add hri).sub (integrable_const _)
    have hI' : Integrable (fun x ↦ L x+r x) ν := hLog.add hri
    have h₁ := integral_sub hI hdi
    have h₂ := integral_sub hI' (integrable_const (1:ℝ))
    have h₃ := integral_add hLog hri
    change (∫ x,L x+r x-1-d x ∂ν)<∫ x,L x ∂ν
    change (∫ x,L x+r x-1-d x ∂ν)=(∫ x,L x+r x-1 ∂ν)-(∫ x,d x ∂ν) at h₁
    change (∫ x,L x+r x-1 ∂ν)=(∫ x,L x+r x ∂ν)-(∫ _ : ℝ,(1:ℝ) ∂ν) at h₂
    change (∫ x,L x+r x ∂ν)=(∫ x,L x ∂ν)+(∫ x,r x ∂ν) at h₃
    rw [h₁,h₂,h₃,hrn]
    simp [Measure.real]
    linarith

/-- Compact Wald separation for continuous real log-density sections,
using strict normalized-density identifiability and a common
integrable upper bound on the compact chart. -/
theorem compact_log_excludes {Θ : Type*} [MetricSpace Θ] [SecondCountableTopology Θ]
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → Θ → ℝ} {truth : Θ} {D K A : Set Θ} (ht : truth∈D)
    (s : IIDSample P (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x truth)))))
    (hK : K⊆D) (hA : IsCompact A) (hAK : A⊆K) (hne : truth∉A)
    (hcont : ∀ q∈D,Continuous (fun x ↦ L x q))
    (hparam : ∀ x,ContinuousOn (L x) D)
    (hint : ∀ q∈D,Integrable (fun x ↦ exp (L x q)))
    (hnorm : ∀ q∈D,(∫ x,exp (L x q))=1)
    (hid : ∀ q∈D, q≠truth → ∃ x,L x truth≠L x q)
    (hlog : Integrable (fun x ↦ L x truth) (volume.withDensity
      (fun x ↦ ENNReal.ofReal (exp (L x truth)))))
    {upper : ℝ → ℝ} (hui : Integrable upper (volume.withDensity
      (fun x ↦ ENNReal.ofReal (exp (L x truth)))))
    (hub : ∀ x q, q∈K → L x q≤upper x) :
    ∃ δ>0, Excludes P (meanGap s L truth) A δ := by
  apply compact_excludes s hA hAK (hcont truth ht).measurable hlog
  intro q hq
  have hqD := hK (hAK hq)
  have hqt : q≠truth := fun h ↦ hne (h ▸ hq)
  obtain ⟨f,hfm,hfi,hfb,hgap⟩ := strict_kl_floor (hcont truth ht) (hcont q hqD)
    (hid q hqD hqt) (hint truth ht) (hnorm truth ht) (hint q hqD) (hnorm q hqD) hlog
  apply exists_integrable_neighborhood_envelope (domain:=K) (embed:=id)
    (fun q hq ↦ (hcont q (hK hq)).measurable) (fun x ↦ (hparam x).mono hK)
    hfm hfi hui (ae_of_all _ fun x q hq ↦ hub x q hq) ?_ hgap
  apply ae_of_all
  intro x ε hε
  have H := ((hparam x).mono hK) q (hAK hq)
  have h : ∀ᶠ z in 𝓝[K] q, L x z<f x+ε :=
    H.eventually (Iio_mem_nhds (by linarith [hfb x]))
  have H' := eventually_nhdsWithin_iff.mp h
  refine ⟨{z | z∈K → L x z<f x+ε},H',?_⟩
  exact fun z hz ↦ (hz.2 hz.1).le

end Asymptotics.WeibullClan
end
