module

public import Asymptotics.Families.WeibullClanLargeShape

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.PGW
open WeibullClan
open UnivariateML.PGWEnvelope (logProduct bounded_shape_envelope)

@[expose] noncomputable def closedChart (p : Param) : Param :=
  (p.1,p.2.2*exp (-p.1*p.2.1),(p.2.2)⁻¹)

/-- A competitive log-density at a single point controls the entire
closed nuisance chart for bounded shape, including the Gompertz face. -/
theorem point_chart_bound {p : Param} (hp : p∈WeibullClan.chartDomain) {B M : ℝ}
    (hB : p.1≤B) (y : ℝ) (hM : M≤logChartDensity y p) :
    let C := log B-M
    closedChart p∈ Icc (exp M) B ×ˢ
      (Icc (exp (-C-B*|y|)) (exp (C+B*|y|)*exp (exp (2*C))) ×ˢ Icc 0 (B/exp M)) := by
  dsimp only
  let C := log B-M
  let ys : Fin 1 → ℝ := fun _ ↦ y
  have hM' : M≤logProduct ys p.1 p.2.2 p.2.1 := by
    rw [← pgw_log_sum hp]
    simpa [ys] using hM
  obtain ⟨hbb,_,hh,hlo,hhi⟩ := bounded_shape_envelope (n:=1) (by decide) (y:=ys) 0
    hp.1 hp.2 hB hM'
  simp only [Nat.cast_one,div_one,one_mul,ys] at hbb hh hlo hhi
  refine ⟨hbb,?_,hh⟩
  change p.2.2*exp (-p.1*p.2.1) ∈ Icc _ _
  have he : p.2.2*exp (-p.1*p.2.1)=p.2.2*exp (p.1*(y-p.2.1))*exp (-(p.1*y)) := by
    rw [mul_assoc,← exp_add]
    congr 2
    ring
  have habs : |p.1*y|≤B*|y| := by
    rw [abs_mul,abs_of_pos hp.1]
    exact mul_le_mul_of_nonneg_right hB (abs_nonneg _)
  rw [he]
  constructor
  · rw [show -C-B*|y| = -C+ -(B*|y|) by ring,exp_add]
    have H : exp (-(B*|y|))≤exp (-(p.1*y)) :=
      exp_le_exp.mpr (by linarith [le_abs_self (p.1*y)])
    exact mul_le_mul hlo H (exp_pos _).le (mul_pos hp.2 (exp_pos _)).le
  · rw [exp_add]
    have H : exp (-(p.1*y))≤exp (B*|y|) :=
      exp_le_exp.mpr (by linarith [neg_abs_le (p.1*y)])
    calc
      _ ≤ (exp C*exp (exp (2*C)))*exp (B*|y|) :=
        mul_le_mul hhi H (exp_pos _).le (by positivity)
      _ = _ := by ring

theorem bounded_shape_log_upper {p : Param} (hp : p∈WeibullClan.chartDomain)
    {B : ℝ} (hB : p.1≤B) (y : ℝ) :
    logChartDensity y p≤log B := by
  let ys : Fin 1 → ℝ := fun _ ↦ y
  have h := (UnivariateML.PGWEnvelope.logProduct_le (y:=ys) (μ:=p.2.1) hp.1 hp.2).1
  rw [← pgw_log_sum hp] at h
  exact (show logChartDensity y p≤log p.1 by simpa [ys] using h).trans (log_le_log hp.1 hB)

/-- The nuisance escape is uniformly excluded outside a deterministic
compact set in the closed inverse-exponent chart. This compact set
still includes the Gompertz face h=0. -/
theorem bounded_shape_closed_chart_excludes
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Param} (hp : p∈WeibullClan.chartDomain) (s : IIDSample P (logChartLaw p))
    {B : ℝ} (hB : 0<B) :
    ∃ K : Set Param, IsCompact K ∧ K⊆UnivariateML.PGWEnvelope.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s logChartDensity p)
        ({q∈WeibullClan.chartDomain | q.1≤B} \ closedChart ⁻¹' K) δ := by
  let ν := logChartLaw p
  letI : IsProbabilityMeasure ν := logChartLaw_probability hp.1 hp.2
  let T := ∫ y,logChartDensity y p ∂ν
  let M := min (T-1) (log B-1)
  let C := log B-M
  let D := {q∈WeibullClan.chartDomain | q.1≤B}
  let score (q : Param) := 1+|log (closedChart q).2.1|+(closedChart q).2.2
  have hm : 0<C := by dsimp [C,M]; linarith [min_le_right (T-1) (log B-1)]
  have hscore (q : Param) (hq : q∈D) : 0<score q := by
    change 0<1+|log (closedChart q).2.1|+(q.2.2)⁻¹
    have hqpos := hq.1.2
    positivity
  have hlim : ∀ᵐ y ∂ν,∀ ε>0, ∃ W∈𝓝 (0:ℝ),
      ∀ q∈D∩(fun q ↦ (score q)⁻¹) ⁻¹' W, logChartDensity y q≤M+ε := by
    apply ae_of_all
    intro y ε hε
    let R := 1+C+B*|y|+exp (2*C)+B/exp M+1
    have hR : 0<R := by unfold R; positivity
    refine ⟨Iio R⁻¹,Iio_mem_nhds (inv_pos.mpr hR),?_⟩
    intro q hq
    by_contra! h
    have hqD := hq.1.1
    have hh := point_chart_bound hqD hq.1.2 y (by linarith : M≤logChartDensity y q)
    dsimp only at hh
    have hrpos : 0<(closedChart q).2.1 := by unfold closedChart; exact mul_pos hqD.2 (exp_pos _)
    have hlo := log_le_log (exp_pos _) hh.2.1.1
    rw [log_exp] at hlo
    have hhi := log_le_log hrpos hh.2.1.2
    rw [log_mul (exp_pos _).ne' (exp_pos _).ne',log_exp,log_exp] at hhi
    have habs : |log (closedChart q).2.1|≤C+B*|y|+exp (2*C) := by
      rw [abs_le]
      constructor <;> dsimp [C] at * <;> linarith [exp_pos (2*(log B-M))]
    have hsc : score q<R := by
      unfold score R
      linarith [hh.2.2.2]
    have h' : (score q)⁻¹<R⁻¹ := hq.2
    have hcontra := (inv_lt_inv₀ (hscore q hq.1) hR).mp h'
    linarith
  have hgap : (∫ y : ℝ,M ∂ν)<T := by
    rw [integral_const]
    simp [Measure.real]
    exact (min_le_left _ _).trans_lt (by linarith : T-1<T)
  obtain ⟨U,g,hU,hU0,hmg,hig,hbg,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=ν) (target:=T) (domain:=D) (embed:=fun q ↦ (score q)⁻¹)
      (L:=logChartDensity) (floor:=fun _ ↦ M) (upper:=fun _ ↦ log B)
      (fun q _ ↦ (logChartDensity_continuous q).measurable)
      (fun y ↦ (pgw_chart_continuousOn y).mono (fun q hq ↦ hq.1))
      measurable_const (integrable_const M) (integrable_const (log B))
      (ae_of_all _ fun y q hq ↦ bounded_shape_log_upper hq.1 hq.2 y) hlim
      hgap
  obtain ⟨r,hr,hrU⟩ := Metric.isOpen_iff.mp hU 0 hU0
  let R := r⁻¹
  let K := Icc (exp (M-1)) B ×ˢ (Icc (exp (-R)) (exp R) ×ˢ Icc 0 R)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hKD : K⊆UnivariateML.PGWEnvelope.chartDomain := fun q hq ↦
    ⟨(exp_pos _).trans_le hq.1.1,(exp_pos _).trans_le hq.2.1.1,hq.2.2.1⟩
  let S₁ := {q∈D | R<score q}
  let S₂ := {q∈D | q.1<exp (M-1)}
  have hbound₁ : ∀ᵐ y ∂ν,∀ q∈S₁, logChartDensity y q≤g y := by
    filter_upwards [hbg] with y hy
    intro q hq
    apply hy q
    refine ⟨hq.1,hrU ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hscore q hq.1))]
    have H := (inv_lt_inv₀ (hscore q hq.1) (inv_pos.mpr hr)).mpr hq.2
    simpa [R] using H
  have hbound₂ : ∀ᵐ y ∂ν,∀ q∈S₂, logChartDensity y q≤M := by
    apply ae_of_all
    intro y q hq
    have H := log_lt_log hq.1.1.1 hq.2
    rw [log_exp] at H
    linarith [bounded_shape_log_upper hq.1.1 le_rfl y]
  have ht := (logChartDensity_continuous p).measurable
  have hi := pgw_truth_log_integrable hp
  obtain ⟨δ₁,hδ₁,H₁⟩ := excludes_of_envelope s ht hi hmg hig hbound₁ hg
  obtain ⟨δ₂,hδ₂,H₂⟩ := excludes_of_envelope s ht hi measurable_const (integrable_const M) hbound₂
    hgap
  refine ⟨K,hK,hKD,min δ₁ δ₂,lt_min hδ₁ hδ₂,(H₁.union H₂).mono ?_ le_rfl⟩
  intro q hq
  by_contra! h
  have hD : q∈D := hq.1
  have hs : score q≤R := le_of_not_gt (fun h' ↦ h (Or.inl ⟨hD,h'⟩))
  have hb : exp (M-1)≤q.1 := le_of_not_gt (fun h' ↦ h (Or.inr ⟨hD,h'⟩))
  have hh : 0≤(closedChart q).2.2 := by unfold closedChart; exact inv_nonneg.mpr hD.1.2.le
  have hpos : 0<(closedChart q).2.1 := by unfold closedChart; exact mul_pos hD.1.2 (exp_pos _)
  have hlog : |log (closedChart q).2.1|≤R := by
    unfold score at hs
    linarith
  have hrange : exp (-R)≤(closedChart q).2.1 ∧ (closedChart q).2.1≤exp R := by
    obtain ⟨hlo,hhi⟩ := abs_le.mp hlog
    exact ⟨by rw [← exp_log hpos]; exact exp_le_exp.mpr hlo,
      by rw [← exp_log hpos]; exact exp_le_exp.mpr hhi⟩
  apply hq.2
  exact ⟨⟨hb,hD.2⟩,hrange,⟨hh,by unfold score at hs; linarith [abs_nonneg (log (closedChart q).2.1)]⟩⟩

/-- Whole all-free domain confinement in the compactified PGW chart. -/
theorem closed_chart_confines
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Param} (hp : p∈WeibullClan.chartDomain) (s : IIDSample P (logChartLaw p)) :
    ∃ K : Set Param, IsCompact K ∧ K⊆UnivariateML.PGWEnvelope.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s logChartDensity p)
        (WeibullClan.chartDomain \ closedChart ⁻¹' K) δ := by
  obtain ⟨B,hB,δ₁,hδ₁,H₁⟩ := pgw_large_shape_excludes hp s
  obtain ⟨K,hK,hKD,δ₂,hδ₂,H₂⟩ := bounded_shape_closed_chart_excludes hp s hB
  refine ⟨K,hK,hKD,min δ₁ δ₂,lt_min hδ₁ hδ₂,(H₁.union H₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : B<q.1
  · exact Or.inl ⟨hq.1,h⟩
  · exact Or.inr ⟨⟨hq.1,le_of_not_gt h⟩,hq.2⟩

end Asymptotics.PGW
end
