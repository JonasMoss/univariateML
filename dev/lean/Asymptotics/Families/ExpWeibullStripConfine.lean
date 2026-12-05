module

public import Asymptotics.Families.WeibullClanLargeShape

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ExpWeibull
open WeibullClan
open UnivariateML.EVExpWeibull (jointProfile times H loss residue)

/-- A finite distinct block has cooperative parameters in a compact
nuisance box whenever the shape is bounded away from both ends. -/
theorem strip_superlevel_bounded {n : ℕ} (hn : 2≤n) (y : Fin n → ℝ)
    (hy : Function.Injective y) {a B : ℝ} (ha : 0<a) (M : ℝ) :
    ∃ R>0, ∀ p∈WeibullClan.chartDomain, a≤p.1 → p.1≤B →
      M≤(∑ i,logChartDensity (y i) p) →
      1+|p.2.1|+p.2.2+(p.2.2)⁻¹≤R := by
  have hn' : 0<n := by omega
  have hnR : (0:ℝ)<n := by exact_mod_cast hn'
  let m := minObs y
  let d (i : Fin n) := y i-m
  obtain ⟨j,hj⟩ := minObs_attained hn' y
  have hd (i : Fin n) : 0≤d i := sub_nonneg.mpr (minObs_le y i)
  have hdj : d j=0 := sub_eq_zero.mpr hj
  have hne : ∃ i,0<d i := by
    by_contra! h
    have he (i : Fin n) : y i=m := by
      have hh := le_antisymm (h i) (hd i)
      exact sub_eq_zero.mp hh
    have h := hy ((he ⟨0,by omega⟩).trans (he ⟨1,by omega⟩).symm)
    exact (by decide : (0:ℕ)≠1) (congrArg Fin.val h)
  let K := (Icc a B ×ˢ Ioi (0:ℝ)) ∩
    (fun p : ℝ × ℝ ↦ jointProfile d p.1 p.2) ⁻¹' Ici M
  have hK : IsCompact K := UnivariateML.EVExpWeibull.strip_compact hd hne hdj ha
  have hu (p : ℝ × ℝ) (hp : p∈K) : 0<p.2 := hp.1.2
  have hb (p : ℝ × ℝ) (hp : p∈K) : 0<p.1 := ha.trans_le hp.1.1.1
  let q (p : ℝ × ℝ) := m-log p.2/p.1
  have hq : ContinuousOn q K := by
    intro p hp
    apply ContinuousAt.continuousWithinAt
    unfold q
    have hu' := (hu p hp).ne'
    have hb' := (hb p hp).ne'
    fun_prop (disch := assumption)
  let h (p : ℝ × ℝ) := H d p.1 p.2
  have hhpos (p : ℝ × ℝ) (hp : p∈K) : 0<h p := by
    unfold h H loss
    apply Finset.sum_pos
    · intro i _
      have ht : 0<times d p.1 p.2 i := mul_pos (hu p hp) (exp_pos _)
      have h₁ : 0<1-exp (-(times d p.1 p.2 i)) :=
        sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos ht))
      have h₂ : 1-exp (-(times d p.1 p.2 i))<1 := by linarith [exp_pos (-(times d p.1 p.2 i))]
      exact neg_pos.mpr (log_neg h₁ h₂)
    · exact ⟨j,Finset.mem_univ _⟩
  have hhc : ContinuousOn h K := by
    unfold h H
    apply continuousOn_finsetSum
    intro i _
    intro p hp
    apply ContinuousAt.continuousWithinAt
    unfold loss times
    have hpos : 1-exp (-(p.2*exp (p.1*d i)))≠0 :=
      (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos (hu p hp) (exp_pos _))))).ne'
    fun_prop (disch := assumption)
  have hqc : ContinuousOn (fun p ↦ |q p|+h p+(h p)⁻¹) K :=
    (hq.abs.add hhc).add (hhc.inv₀ (fun p hp ↦ (hhpos p hp).ne'))
  obtain ⟨U,hU⟩ := hK.bddAbove_image hqc
  let U₀ := max 1 U
  have hU₀ : 0<U₀ := zero_lt_one.trans_le (le_max_left _ _)
  let R := 1+U₀+2*U₀*(|M|+(n:ℝ)*(|log B|+|log (2*U₀*n)|+1)+1)+
    exp ((n:ℝ)*(|log B|)+|M|+1)
  have hR : 0<R := by unfold R; positivity
  refine ⟨R,hR,?_⟩
  intro p hp hpa hpB hpM
  let u := exp (p.1*(m-p.2.1))
  let x : Fin n → ℝ := fun i ↦ exp (y i)
  have hux : 0<u := exp_pos _
  have hprofile := UnivariateML.EVExpWeibull.exponent_profile (x:=x)
    hn' (fun i ↦ exp_pos _) (b:=p.1) (m:=m) (a:=exp p.2.1) (exp_pos _)
  simp only [log_exp,x] at hprofile
  change 0<(n:ℝ)/H d p.1 u ∧ _ at hprofile
  have hMprof : M≤jointProfile d p.1 u := by
    have H₁ := hprofile.2.2 p.2.2 hp.2
    rw [hprofile.2.1] at H₁
    rw [expweibull_log_sum hp] at hpM
    change UnivariateML.ShapeFacesExpWeibull.logLik x p.1 (exp p.2.1) p.2.2≤_ at H₁
    linarith
  have hmem : (p.1,u)∈K := ⟨⟨⟨hpa,hpB⟩,hux⟩,hMprof⟩
  have H₀ := (hU ⟨(p.1,u),hmem,rfl⟩).trans (le_max_right 1 U)
  have hqeq : q (p.1,u)=p.2.1 := by
    unfold q u
    simp only [log_exp]
    field_simp [hp.1.ne']
    <;> ring
  change |q (p.1,u)| + h (p.1,u)+(h (p.1,u))⁻¹≤U₀ at H₀
  rw [hqeq] at H₀
  have hH := hhpos (p.1,u) hmem
  have hHlo : 1/U₀≤h (p.1,u) := by
    have H := show (h (p.1,u))⁻¹≤U₀ by linarith [abs_nonneg p.2.1,hH.le]
    exact (div_le_iff₀ hU₀).mpr (by
      have H' := mul_le_mul_of_nonneg_right H hH.le
      rwa [inv_mul_cancel₀ hH.ne',mul_comm] at H')
  have hμ : |p.2.1|≤U₀ := by linarith [hH.le,inv_nonneg.mpr hH.le]
  have hsum : (∑ i,logChartDensity (y i) p)≤
      (n:ℝ)*(log B+log p.2.2)-p.2.2*h (p.1,u) := by
    have hpoint (i : Fin n) : logChartDensity (y i) p≤
        log B+log p.2.2-p.2.2*loss (times d p.1 u i) := by
      let z := p.1*(y i-p.2.1)
      have hz : times d p.1 u i=exp z := by unfold times d u z; rw [← exp_add]; congr 1; ring
      have hR : residueZ z≤0 := by
        have h : exp z * exp (-exp z)≤1-exp (-exp z) := by
          have H := mul_le_mul_of_nonneg_right (add_one_le_exp (exp z)) (exp_pos (-exp z)).le
          rw [add_mul,one_mul,← exp_add (exp z) (-exp z),add_neg_cancel,exp_zero] at H
          linarith
        have H := log_le_log (mul_pos (exp_pos z) (exp_pos (-exp z))) h
        rw [log_mul (exp_pos _).ne' (exp_pos _).ne',log_exp,log_exp] at H
        unfold residueZ logcdfZ
        linarith
      rw [hz]
      change log p.1+log p.2.2+residueZ z+p.2.2*logcdfZ z≤_
      unfold loss logcdfZ
      linarith [log_le_log hp.1 hpB]
    have H := Finset.sum_le_sum (fun i (_ : i∈(Finset.univ : Finset (Fin n))) ↦ hpoint i)
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,← Finset.mul_sum] at H
    exact H
  have hclog : -((n:ℝ)*|log B|+|M|)≤log p.2.2 := by
    have H : M≤(n:ℝ)*(log B+log p.2.2) := by linarith [mul_pos hp.2 hH]
    have H' : -(n:ℝ)*|log B|-|M|≤(n:ℝ)*log p.2.2 := by
      nlinarith [mul_le_mul_of_nonneg_left (le_abs_self (log B)) hnR.le,neg_abs_le M]
    have hn1 : (1:ℝ)≤n := by exact_mod_cast (show 1≤n by omega)
    by_cases hc : 0≤log p.2.2
    · linarith [mul_nonneg hnR.le (abs_nonneg (log B)),abs_nonneg M]
    · have hc' : (n:ℝ)*log p.2.2≤log p.2.2 := by
        nlinarith only [mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hn1) (le_of_not_ge hc)]
      linarith only [H',hc']
  have hcInv : (p.2.2)⁻¹≤exp ((n:ℝ)*|log B|+|M|+1) := by
    rw [← exp_log hp.2,← exp_neg]
    exact exp_le_exp.mpr (by linarith)
  have hcUpper : p.2.2≤2*U₀*(|M|+(n:ℝ)*(|log B|+|log (2*U₀*n)|+1)+1) := by
    have hk : 0<2*U₀*n := by positivity
    have H := log_le_sub_one_of_pos (div_pos hp.2 hk)
    rw [log_div hp.2.ne' hk.ne'] at H
    have he : (n:ℝ)*(p.2.2/(2*U₀*n))=p.2.2/(2*U₀) := by field_simp
    have H' := mul_le_mul_of_nonneg_left H hnR.le
    rw [mul_sub,mul_sub,mul_one,he] at H'
    have hlim := mul_le_mul_of_nonneg_left hHlo hp.2.le
    rw [mul_one_div] at hlim
    have he2 : p.2.2/U₀=2*(p.2.2/(2*U₀)) := by field_simp
    rw [he2] at hlim
    have Hlog := mul_le_mul_of_nonneg_left (le_abs_self (log B)) hnR.le
    have Hlog' := mul_le_mul_of_nonneg_left (le_abs_self (log (2*U₀*n))) hnR.le
    have h : p.2.2/(2*U₀)≤|M|+(n:ℝ)*(|log B|+|log (2*U₀*n)|+1)+1 := by
      nlinarith only [hpM,hsum,H',hlim,Hlog,Hlog',neg_abs_le M,hnR.le]
    have H'' := (div_le_iff₀ (show 0<2*U₀ by positivity)).mp h
    linarith
  unfold R
  linarith

/-- Uniform probabilistic nuisance confinement for every fixed positive
shape strip, with both scale and exponent free. -/
theorem bounded_shape_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) {a B : ℝ} (ha : 0<a) :
    ∃ K : Set Param, IsCompact K ∧ K⊆WeibullClan.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s logChartDensity p)
        ({q∈WeibullClan.chartDomain | a≤q.1 ∧ q.1≤B} \ K) δ := by
  let ν := logChartLaw p
  letI : IsProbabilityMeasure ν := logChartLaw_probability hp.1 hp.2
  let μ := Measure.pi (fun _ : Fin 2 ↦ ν)
  let D := {q∈WeibullClan.chartDomain | a≤q.1 ∧ q.1≤B}
  let T := ∫ y,logChartDensity y p ∂ν
  let M := 2*(T-1)
  let score (q : Param) := 1+|q.2.1|+q.2.2+(q.2.2)⁻¹
  let L (y : Fin 2 → ℝ) (q : Param) := ∑ i,logChartDensity (y i) q
  let f (x : ℝ × ℝ) := GenGamma.spike (x.2-x.1)
  let upper (y : Fin 2 → ℝ) := 2*pairAverage f y
  have hν (x : ℝ) : ν {x}=0 := withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable f (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (logChartDensity_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (logChartDensity_exp_upper hp.1 hp.2) rfl
  have hf : Measurable f := GenGamma.spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hui : Integrable upper μ := (pairAverage_integrable hf hsp).const_mul 2
  have hbound : ∀ᵐ y ∂μ,∀ q∈D, L y q≤upper y := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro q hq
    have H := concave_log_block_bound (logChartDensity_concave hq.1.2.le)
      (logChartDensity_continuous q) (logChartDensity_integrable hq.1.1 hq.1.2)
      (logChartDensity_integral hq.1.1 hq.1.2) (by decide : 2≤2) y hy
    unfold L upper pairAverage f at *
    norm_num at *
    linarith
  have hscore (q : Param) (hq : q∈D) : 0<score q := by
    unfold score
    have hc := hq.1.2
    positivity
  have hlim : ∀ᵐ y ∂μ,∀ ε>0,∃ W∈𝓝 (0:ℝ),
      ∀ q∈D∩(fun q ↦ (score q)⁻¹) ⁻¹' W,L y q≤M+ε := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro ε hε
    obtain ⟨R,hR,H⟩ := strip_superlevel_bounded (by decide : 2≤2) y hy ha M
    refine ⟨Iio R⁻¹,Iio_mem_nhds (inv_pos.mpr hR),?_⟩
    intro q hq
    by_contra! hh
    have H' := H q hq.1.1 hq.1.2.1 hq.1.2.2 (by change M≤L y q; linarith)
    change score q≤R at H'
    have hs : (score q)⁻¹<R⁻¹ := hq.2
    exact (not_lt_of_ge H') ((inv_lt_inv₀ (hscore q hq.1) hR).mp hs)
  have hme (q : Param) (_ : q∈D) : Measurable (fun y ↦ L y q) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (logChartDensity_continuous q).measurable.comp (measurable_pi_apply i)
  have hce (y : Fin 2 → ℝ) : ContinuousOn (L y) D :=
    continuousOn_finsetSum _ fun i _ ↦ (expweibull_chart_continuousOn (y i)).mono (fun q hq ↦ hq.1)
  have hgap : (∫ _ : Fin 2 → ℝ,M ∂μ)<2*T := by
    rw [integral_const]
    simp [Measure.real,M]
  obtain ⟨W,g,hW,hW0,hgm,hgi,hgb,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=μ) (domain:=D) (embed:=fun q ↦ (score q)⁻¹)
      hme hce measurable_const (integrable_const M) hui hbound hlim hgap
  obtain ⟨r,hr,hrW⟩ := Metric.isOpen_iff.mp hW 0 hW0
  let R := max 1 (r⁻¹)
  let K := Icc a B ×ˢ (Icc (-R) R ×ˢ Icc (R⁻¹) R)
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hKD : K⊆WeibullClan.chartDomain := fun q hq ↦
    ⟨ha.trans_le hq.1.1,(inv_pos.mpr hR).trans_le hq.2.2.1⟩
  have hbig (q : Param) (hq : q∈D \ K) : R<score q := by
    by_contra! h
    have hc := hq.1.1.2
    have hn := inv_nonneg.mpr hc.le
    have habs : |q.2.1|≤R := by unfold score at h; linarith
    have hcR : q.2.2≤R := by unfold score at h; linarith [abs_nonneg q.2.1]
    have hcInv : (q.2.2)⁻¹≤R := by unfold score at h; linarith [abs_nonneg q.2.1]
    have hclo : R⁻¹≤q.2.2 := by
      have H := (inv_le_inv₀ hR (inv_pos.mpr hc)).mpr hcInv
      simpa using H
    exact hq.2 ⟨hq.1.2,abs_le.mp habs,⟨hclo,hcR⟩⟩
  refine ⟨K,hK,hKD,?_⟩
  apply excludes_of_block_envelope s (by decide : 0<2) (logChartDensity_continuous p).measurable
    (expweibull_truth_log_integrable hp) hgm hgi ?_ ?_
  · filter_upwards [hgb] with y hy
    intro q hq
    apply hy q
    refine ⟨hq.1,hrW ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hscore q hq.1))]
    have H := (le_max_right 1 r⁻¹).trans_lt (hbig q hq)
    have H' := (inv_lt_inv₀ (hscore q hq.1) (inv_pos.mpr hr)).mpr H
    simpa using H'
  · exact hg

end Asymptotics.ExpWeibull
end
