module
public import Asymptotics.Families.GB2GammaTruthGeometry
public import Asymptotics.Families.GB2GammaTruthComparison
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.BurrSeamConfine

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2GammaTruth
noncomputable section
open GB2DoubleParetoEnvelope
open GB2GammaCompletion
theorem excludes_bounded_doublePareto {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {c M B : ℝ} (hc : 0<c) (hM : 0<M) :
    ∃ A>0, ∃ δ>0, Excludes P (gap sample p)
      {q∈GB2.domain | A≤q 0 ∧
        (q 0*q 1,q 0*q 2,log (q 3),0)∈dpBox c M B} δ := by
  obtain ⟨d,hd,G,hG,hgood⟩ := dp_compact_exclusion hp sample (M:=M) (B:=B) hc
  obtain ⟨A,hA,hA'⟩ := bounded_rates_envelope hM (half_pos hd)
  refine ⟨A,hA,d/2,half_pos hd,G,hG,?_⟩
  intro n ω hω q hq
  let z : Chart := (q 0*q 1,q 0*q 2,log (q 3),0)
  have hz : z∈dpBox c M B := hq.2.2
  have hh := hgood n ω hω z hz
  have hb (y : ℝ) : GB2.logDensity y q≤genericComparison p dpLog y z+d/2 := by
    rw [genericComparison_eq (fun he ↦ hc.not_ge (he ▸ hz).1.1)]
    change GB2.logDensity y q≤_
    exact hA' (q 0) (q 1) (q 2) _ y hq.2.1 hq.1.2.1 hq.1.2.2.1 hz.1.2 hz.2.1.2
  have hm := mul_le_mul_of_nonneg_left
    (Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ hb (sample.obs i ω))
    (show 0≤(n:ℝ)⁻¹ by positivity)
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_add] at hm
  have hsum : (n:ℝ)⁻¹*((n:ℝ)*(d/2))≤d/2 := by
    by_cases hn : n=0
    · simp [hn]; positivity
    · rw [← mul_assoc,inv_mul_cancel₀ (by exact_mod_cast hn),one_mul]
  have ht (y:ℝ) : genericComparison p dpLog y (0,0,0,0)=TrGamma.logDensity y p := genericComparison_truth p dpLog y
  unfold meanGap at hh
  simp_rw [ht] at hh
  unfold gap empiricalMean at *
  simp only [smul_eq_mul] at *
  linarith


theorem excludes_large_location {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {c M : ℝ} (hc : 0<c) (hM : 0<M) :
    ∃ A>0, ∃ B>0, ∃ δ>0, Excludes P (gap sample p)
      {q∈GB2.domain | A≤q 0 ∧ q 0*q 1∈Icc c M ∧ q 0*q 2∈Icc c M ∧ B≤|log (q 3)|} δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  obtain ⟨A,hA,hA'⟩ := bounded_rates_envelope hM one_pos
  let J := ∫ y,|y| ∂TrGamma.law p
  let L := ∫ y,TrGamma.logDensity y p ∂TrGamma.law p
  let B := max 1 ((log M+2+c*J-L)/c)
  have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
  have hB' := (div_le_iff₀ hc).mp (le_max_right 1 ((log M+2+c*J-L)/c))
  refine ⟨A,hA,B,hB,?_⟩
  have hi : Integrable (fun y : ℝ ↦ y) (TrGamma.law p) := by
    simpa using TrGamma.power_integrable hp 1
  apply excludes_of_mean_bound sample (t:=fun y ↦ TrGamma.logDensity y p)
    (g:=fun y ↦ log M+1-c*B+c*|y|)
    (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
    (by fun_prop) ((integrable_const _).add (hi.abs.const_mul c)) ?_
    (fun _ ↦ univ) (by simp)
  · intro n w hw q hq
    have hb (y : ℝ) : GB2.logDensity y q≤log M+1-c*B+c*|y| := by
      have h := hA' (q 0) (q 1) (q 2) (log (q 3)) y hq.2.1 hq.1.2.1 hq.1.2.2.1
        hq.2.2.1.2 hq.2.2.2.1.2
      have hL := limit_location_penalty hc hq.2.2.1 hq.2.2.2.1 (log (q 3)) y
      have hB'' := mul_le_mul_of_nonneg_left hq.2.2.2.2 hc.le
      change GB2.logDensity y q≤_ at h
      linarith
    unfold gap
    linarith only [BurrSeamConfine.mean_le sample (n:=n) (w:=w) hb]
  · rw [integral_add (integrable_const _) (hi.abs.const_mul c),
      integral_const,integral_const_mul]
    simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul]
    change log M+1-c*B+c*J<L
    change log M+2+c*J-L≤B*c at hB'
    linarith

/-- Entire double-Pareto escape family with both log-tail rates bounded
above: no restriction on scale or on their lower bounds. -/
theorem excludes_large_power_bounded_tail_rates {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {M : ℝ} (hM : 0<M) :
    ∃ A>0,∃ δ>0,Excludes P (gap sample p)
      {q∈GB2.domain | A≤q 0 ∧ q 0*q 1≤M ∧ q 0*q 2≤M} δ := by
  obtain ⟨c,hc,d₀,hd₀,h₀⟩ := excludes_small_tail_rates hp sample
  obtain ⟨A₁,hA₁,B,hB,d₁,hd₁,h₁⟩ := excludes_large_location hp sample hc hM
  obtain ⟨A₂,hA₂,d₂,hd₂,h₂⟩ := excludes_bounded_doublePareto hp sample (B:=B) hc hM
  refine ⟨max A₁ A₂,hA₁.trans_le (le_max_left _ _),min (min d₀ d₁) d₂,
    lt_min (lt_min hd₀ hd₁) hd₂,((h₀.union h₁).union h₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases hsmall : q 0*q 1≤c ∨ q 0*q 2≤c
  · exact Or.inl (Or.inl ⟨hq.1,hsmall⟩)
  have hP : q 0*q 1∈Icc c M := ⟨by by_contra! h; exact hsmall (Or.inl h.le),hq.2.2.1⟩
  have hQ : q 0*q 2∈Icc c M := ⟨by by_contra! h; exact hsmall (Or.inr h.le),hq.2.2.2⟩
  by_cases hloc : B≤|log (q 3)|
  · exact Or.inl (Or.inr ⟨hq.1,(le_max_left _ _).trans hq.2.1,hP,hQ,hloc⟩)
  · exact Or.inr ⟨hq.1,(le_max_right _ _).trans hq.2.1,hP,hQ,abs_le.mp (le_of_not_ge hloc),rfl⟩

theorem excludes_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ A>0,∃ δ>0,Excludes P (gap s p)
      {q∈GB2.domain | A≤q 0} δ := by
  obtain ⟨A₁,hA₁,M,hM,δ₁,hδ₁,h₁⟩ := excludes_mixed_large_power hp s
  obtain ⟨A₂,hA₂,δ₂,hδ₂,h₂⟩ :=
    excludes_large_power_bounded_tail_rates hp s hM
  refine ⟨max A₁ A₂,hA₁.trans_le (le_max_left _ _),min δ₁ δ₂,lt_min hδ₁ hδ₂,
    (h₁.union h₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : M≤q 0*q 1 ∨ M≤q 0*q 2
  · exact Or.inl ⟨hq.1,(le_max_left _ _).trans hq.2,h⟩
  · push_neg at h
    exact Or.inr ⟨hq.1,(le_max_right _ _).trans hq.2,h.1.le,h.2.le⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open GB2
theorem excludes_middle_geometry {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {a A : ℝ} (ha : 0<a) (hA : 0<A) :
    ∃ B>0,∃ M≥0,∃ δ>0,Excludes P (gap s p)
      {q∈GB2.domain | a≤q 0 ∧ q 0≤A ∧ (B<min (q 1) (q 2) ∨ M < |logMode q|)} δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  let c := (∫ y,TrGamma.logDensity y p ∂TrGamma.law p)-1
  obtain ⟨B,hB,G,hG,hg⟩ := min_shape_event hp s ha hA c
  obtain ⟨D,M₀,H,hH,hh⟩ := empirical_mode_bound hp s c
  let M := max M₀ 0
  refine ⟨B,hB,M,le_max_right _ _,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ TrGamma.logDensity y p) (g:=fun _ ↦ c)
    (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
    measurable_const (integrable_const _) (by simp [c]) (fun n ↦ G n∩H n)
    (BurrSeamConfine.intersect_event hG hH)
  intro n w hw q hq
  have hn := (hg n w hw.1).1
  have hbad : empiricalMean s (fun y ↦ GB2.logDensity y q) n w<c := by
    by_contra! hc
    have hb := (hg n w hw.1).2 q hq.1 hq.2.1 hq.2.2.1 hc
    have hm := ((hh n w hw.2).2 q hq.1 hc).2.2
    rcases hq.2.2.2 with h|h
    · exact h.not_ge hb
    · exact h.not_ge (hm.trans (le_max_left _ _))
  have he : empiricalMean s (fun _ ↦ c) n w=c := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn c 0 (fun _ ↦ 0)
  rw [he]
  unfold gap
  linarith

theorem confines {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (s : IIDSample P (TrGamma.law p)) :
    ∃ K : Set Chart,IsCompact K ∧ K⊆GB2GammaCompletion.domain ∧
      ∃ δ>0,Excludes P (gap s p) {q∈GB2.domain | encode q∉K} δ := by
  obtain ⟨a,ha,d₁,hd₁,h₁⟩ := excludes_small_power hp s
  obtain ⟨A,hA,d₂,hd₂,h₂⟩ := excludes_large_power hp s
  obtain ⟨c,hc,d₃,hd₃,h₃⟩ := excludes_small_tail_rates hp s
  obtain ⟨B,hB,M,hM,d₄,hd₄,h₄⟩ := excludes_middle_geometry hp s ha hA
  let b := c/A
  have hb : 0<b := div_pos hc hA
  let C := B+1
  have hC : 0<C := by linarith
  have hBC : B≤C := by dsimp [C]; linarith
  obtain ⟨d₅,hd₅,h₅⟩ := excludes_reflected_gamma hp s (B:=B) (M:=M) (T:=C⁻¹) ha hb hA
  let K := box a A b C M b⁻¹
  refine ⟨K,box_compact _ _ _ _ _ _,box_subset ha hb,
    min (min (min (min d₁ d₂) d₃) d₄) d₅,
    lt_min (lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄) hd₅,?_⟩
  apply ((((h₁.union h₂).union h₃).union h₄).union h₅).mono _ le_rfl
  intro q hq
  have hqd : q∈GB2.domain := hq.1
  by_cases hsmall : q 0≤a
  · exact Or.inl (Or.inl (Or.inl (Or.inl ⟨hqd,hsmall⟩)))
  by_cases hlarge : A≤q 0
  · exact Or.inl (Or.inl (Or.inl (Or.inr ⟨hqd,hlarge⟩)))
  by_cases htail : q 0*q 1≤c ∨ q 0*q 2≤c
  · exact Or.inl (Or.inl (Or.inr ⟨hqd,htail⟩))
  have hqa : a≤q 0 := le_of_lt (lt_of_not_ge hsmall)
  have hqA : q 0≤A := le_of_lt (lt_of_not_ge hlarge)
  push Not at htail
  have hqb₁ : b≤q 1 := (div_le_iff₀ hA).mpr
    (htail.1.le.trans (mul_le_mul_of_nonneg_right hqA hqd.2.1.le) |>.trans_eq (mul_comm _ _))
  have hqb₂ : b≤q 2 := (div_le_iff₀ hA).mpr
    (htail.2.le.trans (mul_le_mul_of_nonneg_right hqA hqd.2.2.1.le) |>.trans_eq (mul_comm _ _))
  by_cases hgeom : B<min (q 1) (q 2) ∨ M < |logMode q|
  · exact Or.inl (Or.inr ⟨hqd,hqa,hqA,hgeom⟩)
  push Not at hgeom
  have hmode : (encode q).2.2.1∈Icc (-M) M := abs_le.mp hgeom.2
  by_cases hq₁ : C<q 1
  · have hq₂' : q 2≤B := by
      by_contra! hh
      exact (lt_min (hBC.trans_lt hq₁) hh).not_ge hgeom.1
    have ht : (q 1)⁻¹≤C⁻¹ := by
      have hh := (inv_le_inv₀ hqd.2.1 hC).mpr hq₁.le
      exact hh
    refine Or.inr ⟨hqd,?_⟩
    rw [reflect_encode hqd]
    exact ⟨⟨hqa,hqA⟩,⟨hqb₂,hq₂'⟩,⟨by linarith [hmode.2],by linarith [hmode.1]⟩,
      ⟨(inv_pos.mpr hqd.2.1).le,ht⟩⟩
  exfalso
  apply hq.2
  exact ⟨⟨hqa,hqA⟩,⟨hqb₁,le_of_not_gt hq₁⟩,hmode,
    ⟨(inv_pos.mpr hqd.2.2.1).le,(inv_le_inv₀ hqd.2.2.1 hb).mpr hqb₂⟩⟩

def toSeam (z : Chart) : GammaFace.Parameter :=
  GammaFace.seamParam (gammaParam z) z.2.2.2

def toMode (x : GammaFace.Parameter) : Chart :=
  (x 1,x 0,log (x 2)+log (x 0)/x 1,x 3)

theorem toMode_mem {x : GammaFace.Parameter} (hx : x∈GammaFace.domain) :
    toMode x∈GB2GammaCompletion.domain :=
  ⟨hx.1.2.1,hx.1.1,hx.2⟩

theorem toSeam_mem {z : Chart} (hz : z∈GB2GammaCompletion.domain) :
    toSeam z∈GammaFace.domain := by
  exact ⟨gamma_mem hz,hz.2.2⟩

theorem toSeam_toMode {x : GammaFace.Parameter} (hx : x∈GammaFace.domain) :
    toSeam (toMode x)=x := by
  ext i
  fin_cases i
  · rfl
  · rfl
  · change exp (log (x 2)+log (x 0)/x 1-log (x 0)/x 1)=x 2
    rw [add_sub_cancel_right,exp_log (show 0<x 2 from hx.1.2.2)]
  · rfl

theorem encode_finite {z : Chart} (hz : z∈GB2GammaCompletion.domain) (ht : 0<z.2.2.2) :
    encode (finiteParam z)=z := by
  change (z.1,z.2.1,log (exp (z.2.2.1-log (z.2.1*z.2.2.2)/z.1))+
    log (z.2.1/(z.2.2.2)⁻¹)/z.1,((z.2.2.2)⁻¹)⁻¹)=z
  rw [log_exp,div_inv_eq_mul,sub_add_cancel,inv_inv]

theorem L_toSeam {z : Chart} (hz : z∈GB2GammaCompletion.domain) (y : ℝ) :
    L y z=GammaFace.logDensity y (toSeam z) := by
  unfold L GammaFace.logDensity
  rw [baseLog_eq hz]
  change _=TrGamma.logDensity y (gammaParam z)+GammaRatioSeam.ratioExt z.2.1 z.2.2.2+
    GammaRatioSeam.kernelExt z.2.1 (GammaFace.poweredObs y (gammaParam z)) z.2.2.2
  have he : GammaFace.poweredObs y (gammaParam z)=Y z y := by
    unfold GammaFace.poweredObs gammaParam Y
    change exp (z.1*(y-log (exp (z.2.2.1-log z.2.1/z.1))))=_
    rw [log_exp,show z.1*(y-(z.2.2.1-log z.2.1/z.1))=log z.2.1+z.1*(y-z.2.2.1) by
      field_simp [hz.1.ne']; ring,exp_add,exp_log hz.2.1]
  rw [he]

theorem continuousOn_toSeam : ContinuousOn toSeam GB2GammaCompletion.domain := by
  intro z hz
  apply ContinuousAt.continuousWithinAt
  unfold toSeam GammaFace.seamParam gammaParam
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · change ContinuousAt (fun z : Chart ↦ z.2.1) z; fun_prop
  · change ContinuousAt (fun z : Chart ↦ z.1) z; fun_prop
  · change ContinuousAt (fun z : Chart ↦ exp (z.2.2.1-log z.2.1/z.1)) z
    fun_prop (disch := first | exact hz.1.ne' | exact hz.2.1.ne')
  · change ContinuousAt (fun z : Chart ↦ z.2.2.2) z; fun_prop

theorem continuousOn_toMode : ContinuousOn toMode GammaFace.domain := by
  intro x hx
  apply ContinuousAt.continuousWithinAt
  unfold toMode
  fun_prop (disch := first | exact hx.1.1.ne' | exact hx.1.2.1.ne' | exact hx.1.2.2.ne')

theorem seam_continuousOn (y : ℝ) : ContinuousOn (GammaFace.logDensity y) GammaFace.domain := by
  apply ((continuousOn_L y).comp continuousOn_toMode (fun x hx ↦ toMode_mem hx)).congr
  intro x hx
  change GammaFace.logDensity y x = L y (toMode x)
  rw [L_toSeam (toMode_mem hx),toSeam_toMode hx]

theorem confinement_completed {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ K : Set GammaFace.Parameter, IsCompact K ∧ K⊆GammaFace.domain ∧ GammaFace.truth p∈K ∧
      ∃ δ>0,Excludes P (meanGap s GammaFace.logDensity (GammaFace.truth p)) (GammaFace.domain\K) δ := by
  obtain ⟨C,hC,hCd,d,hd,G,hG,hgood⟩ := confines hp s
  let K := toSeam '' C ∪ {GammaFace.truth p}
  have hK : IsCompact K := (hC.image_of_continuousOn (continuousOn_toSeam.mono hCd)).union isCompact_singleton
  have hKd : K⊆GammaFace.domain := union_subset
    (by rintro x ⟨z,hz,rfl⟩; exact toSeam_mem (hCd hz))
    (by simpa using GammaFace.truth_mem hp)
  refine ⟨K,hK,hKd,Or.inr rfl,d/2,half_pos hd,G,hG,?_⟩
  intro n w hw x hx
  have hb (z : Chart) (hz : z∈GB2GammaCompletion.domain)
      (ht : 0<z.2.2.2) (hnC : z∉C) :
      d < meanGap s GammaFace.logDensity (GammaFace.truth p) n w (toSeam z) := by
    have hh := hgood n w hw (finiteParam z) ⟨finite_mem hz ht,by rwa [encode_finite hz ht]⟩
    have htrue (y : ℝ) : GammaFace.logDensity y (GammaFace.truth p)=TrGamma.logDensity y p := by
      rw [GammaFace.logDensity_face y _ rfl]
      exact congrArg (TrGamma.logDensity y) (GammaFace.nuisance_seamParam p 0)
    unfold gap at hh
    unfold meanGap
    simpa only [htrue,← L_toSeam hz,finite_eq hz ht] using hh
  let z := toMode x
  have hz := toMode_mem hx.1
  have hnC : z∉C := fun he ↦ hx.2 (Or.inl ⟨z,he,toSeam_toMode hx.1⟩)
  let v (k : ℕ) : Chart := (z.1,z.2.1,z.2.2.1,z.2.2.2+1/((k:ℝ)+1))
  have hv (k : ℕ) : v k∈GB2GammaCompletion.domain := ⟨hz.1,hz.2.1,by
    change 0≤z.2.2.2+1/((k:ℝ)+1); have := hz.2.2; positivity⟩
  have hvpos (k : ℕ) : 0<(v k).2.2.2 := by
    change 0<z.2.2.2+1/((k:ℝ)+1)
    have := hz.2.2
    positivity
  have hlim : Tendsto v atTop (𝓝 z) := by
    have hi : Tendsto (fun k : ℕ ↦ 1/((k:ℝ)+1)) atTop (𝓝 0) := by
      simpa [one_div,Function.comp_def] using (tendsto_inv_atTop_zero.comp
        (tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop))
    exact tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds
      (tendsto_const_nhds.prodMk_nhds (by change Tendsto (fun k : ℕ ↦ z.2.2.2 + 1/((k:ℝ)+1)) atTop (𝓝 z.2.2.2); simpa only [add_zero] using (tendsto_const_nhds (x:=z.2.2.2)).add hi)))
  have hnot : ∀ᶠ k in atTop, v k∉C := hlim (hC.isClosed.isOpen_compl.mem_nhds hnC)
  have hgap : ContinuousOn (fun x ↦ meanGap s GammaFace.logDensity (GammaFace.truth p) n w x)
      GammaFace.domain := by
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    exact continuousOn_const.sub (continuousOn_const.mul
      (continuousOn_finsetSum _ fun i _ ↦ seam_continuousOn (s.obs i w)))
  have htend := (hgap.comp continuousOn_toSeam (fun _ hz ↦ toSeam_mem hz) z hz).tendsto
  have hlimit := htend.comp (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall hv⟩)
  have hle := le_of_tendsto_of_tendsto tendsto_const_nhds hlimit (hnot.mono fun k hk ↦ (hb (v k) (hv k) (hvpos k) hk).le)
  change d≤meanGap s GammaFace.logDensity (GammaFace.truth p) n w (toSeam z) at hle
  rw [toSeam_toMode hx.1] at hle
  linarith

theorem seam_eq (y : ℝ) {x : GammaFace.Parameter} (hx : x∈GammaFace.domain) :
    GammaFace.logDensity y x=L y (toMode x) := by
  rw [L_toSeam (toMode_mem hx),toSeam_toMode hx]

theorem seam_distinct {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    {x : GammaFace.Parameter} (hx : x∈GammaFace.domain) (hne : x≠GammaFace.truth p) :
    ¬ (fun y ↦ GammaFace.logDensity y x)=fun y ↦ GammaFace.logDensity y (GammaFace.truth p) := by
  have ht (y : ℝ) : GammaFace.logDensity y (GammaFace.truth p)=TrGamma.logDensity y p := by
    rw [GammaFace.logDensity_face y _ rfl,GammaFace.truth,GammaFace.nuisance_seamParam]
  simp_rw [ht]
  rcases hx.2.eq_or_lt with h|h
  · simp_rw [GammaFace.logDensity_face _ _ h.symm]
    intro he
    have hh := TrGamma.logDensity_identifiable hx.1 hp he
    apply hne
    rw [← GammaFace.seamParam_eta x,hh,← h,GammaFace.truth]
  · simp_rw [seam_eq _ hx,finite_eq (toMode_mem hx) h]
    exact finite_distinct hp (finite_mem (toMode_mem hx) h)

theorem compact_seam_excludes {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {K A : Set GammaFace.Parameter}
    (hK : IsCompact K) (hKd : K⊆GammaFace.domain) (hpK : GammaFace.truth p∈K)
    (hA : IsCompact A) (hAK : A⊆K) (hpA : GammaFace.truth p∉A) :
    ∃ δ>0,Excludes P (meanGap s GammaFace.logDensity (GammaFace.truth p)) A δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  have ht (y : ℝ) : GammaFace.logDensity y (GammaFace.truth p)=TrGamma.logDensity y p := by
    rw [GammaFace.logDensity_face y _ rfl,GammaFace.truth,GammaFace.nuisance_seamParam]
  have hc (x : GammaFace.Parameter) (hx : x∈K) :
      Continuous (fun y ↦ GammaFace.logDensity y x) := by
    simp_rw [seam_eq _ (hKd hx)]
    exact continuous_observation (toMode_mem (hKd hx))
  have hB : BddAbove ((fun x : GammaFace.Parameter ↦ log (x 1*x 0)) '' K) :=
    (hK.image_of_continuousOn (by
      intro x hx
      apply ContinuousAt.continuousWithinAt
      have hp0 : 0<x 0 := (hKd hx).1.1
      have hp1 : 0<x 1 := (hKd hx).1.2.1
      fun_prop (disch := exact (mul_pos hp1 hp0).ne'))).bddAbove
  obtain ⟨M,hM⟩ := hB
  refine BetaPrimeCommon.compact_excludes_of_rootRatio s hA hAK hpK hpA
    (fun x hx ↦ (hc x hx).measurable) ?_ (fun y ↦ (seam_continuousOn y).mono hKd)
    (M:=M) ?_ ?_ ?_ ?_
  · simp_rw [ht]; exact TrGamma.integrable_logDensity_truth hp
  · intro y x hx
    rw [seam_eq y (hKd hx)]
    exact (log_upper (toMode_mem (hKd hx)) y).trans (hM ⟨x,hx,rfl⟩)
  · simp_rw [ht]; exact inverse_root_integrable hp
  · intro x hx
    simp_rw [ht]
    apply normalized_ratio hp (hc x hx).measurable
    simp_rw [seam_eq _ (hKd hx)]
    exact normalized (toMode_mem (hKd hx))
  · intro x hx hn he
    exact seam_distinct hp (hKd hx) hn
      (Measure.eq_of_ae_eq ((TrGamma.law_volume_ac hp).ae_eq he) (hc x hx) (hc _ hpK))

theorem consistent_restricted {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {D : Set GammaFace.Parameter}
    (hD : D⊆GammaFace.domain) (ht : GammaFace.truth p∈D)
    (m : EstimatorSequence Ω GammaFace.Parameter)
    (hm : MaximizesInProbability s GammaFace.logDensity D m) :
    Consistent P m.estimate (GammaFace.truth p) := by
  obtain ⟨K,hK,hKd,hpK,δ,hδ,hconf⟩ := confinement_completed hp s
  apply consistent_of_positive_excludes m (K:=K) (domain:=D)
    (C:=meanGap s GammaFace.logDensity (GammaFace.truth p)) (slack:=fun _ _ ↦ 0)
    ⟨δ,hδ,hconf.mono (fun x hx ↦ ⟨hD hx.1,hx.2⟩) le_rfl⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K∩{q | ε≤dist q (GammaFace.truth p)}
    have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : GammaFace.truth p∉A := by
      intro h
      have hh := h.2
      change ε≤dist (GammaFace.truth p) (GammaFace.truth p) at hh
      rw [dist_self] at hh
      exact hε.not_ge hh
    exact compact_seam_excludes hp s hK hKd hpK hA inter_subset_left hpA
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hg
    apply hw
    refine ⟨hg.1,?_⟩
    have hh := hg.2 ht
    change sampleLogLikelihood s GammaFace.logDensity n w (GammaFace.truth p)≤
      sampleLogLikelihood s GammaFace.logDensity n w (m.estimate n w) at hh
    unfold meanGap empiricalMean
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hh (by positivity : 0≤(n:ℝ)⁻¹))

open Face Matrix RealInnerProductSpace
open scoped InnerProductSpace Matrix

def nullDomain : Set GammaFace.Parameter := GammaFace.domain ∩ {x | x 3=0}

theorem null_subset : nullDomain⊆GammaFace.domain := inter_subset_left

theorem null_convex : Convex ℝ nullDomain := by
  apply GammaFace.domain_convex.inter
  exact (convex_singleton (0:ℝ)).linear_preimage
    ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3).toLinearMap)

theorem null_truth {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    GammaFace.truth p∈nullDomain := ⟨GammaFace.truth_mem hp,rfl⟩

theorem eventually_local {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (z : GammaFace.Parameter) (hz : 0≤z 3) :
    ∀ᶠ n in atTop, z∈localDomain GammaFace.domain (GammaFace.truth p) n := by
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  filter_upwards [hscale.eventually (eventually_gt_atTop (|z 0|/p 0)),
    hscale.eventually (eventually_gt_atTop (|z 1|/p 1)),
    hscale.eventually (eventually_gt_atTop (|z 2|/p 2))] with n hn₀ hn₁ hn₂
  change (0<p 0+(Face.scale n)⁻¹*z 0 ∧ 0<p 1+(Face.scale n)⁻¹*z 1 ∧
    0<p 2+(Face.scale n)⁻¹*z 2) ∧ 0≤0+(Face.scale n)⁻¹*z 3
  have hs := Face.scale_pos n
  refine ⟨⟨?_,?_,?_⟩,by simpa using mul_nonneg (inv_nonneg.mpr hs.le) hz⟩
  · have h := (div_lt_iff₀ hp.1).mp hn₀
    rw [inv_mul_eq_div]
    have hh : -p 0<z 0/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 0)])
    linarith
  · have h := (div_lt_iff₀ hp.2.1).mp hn₁
    rw [inv_mul_eq_div]
    have hh : -p 1<z 1/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 1)])
    linarith
  · have h := (div_lt_iff₀ hp.2.2).mp hn₂
    rw [inv_mul_eq_div]
    have hh : -p 2<z 2/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [neg_abs_le (z 2)])
    linarith

theorem fit_tangent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    tangent GammaFace.domain (GammaFace.truth p) =
      {z | 0≤⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ} := by
  have he : {z : GammaFace.Parameter | 0≤⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ} =
      {z | 0≤z 3} := by
    ext z
    change 0≤⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ ↔ 0≤z 3
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 3))
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : 0≤(Face.scale n)⁻¹*z 3 := by
      have h := hn.2
      simpa only [localMap_apply,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,
        show GammaFace.truth p 3=0 from rfl,zero_add] using h
    exact nonneg_of_mul_nonneg_right hh (inv_pos.mpr (Face.scale_pos n))
  · intro z hz
    obtain ⟨n,hn⟩ := (eventually_local hp z hz).exists
    exact local_subset_tangent _ _ n hn

theorem null_tangent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    tangent nullDomain (GammaFace.truth p) =
      {z | ⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ=0} := by
  have he : {z : GammaFace.Parameter | ⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ=0} =
      {z | z 3=0} := by
    ext z
    change ⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ=0 ↔ z 3=0
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 3) continuous_const)
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : (Face.scale n)⁻¹*z 3=0 := by
      have h : localMap (GammaFace.truth p) n z 3=0 := hn.2
      simpa only [localMap_apply,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,
        show GammaFace.truth p 3=0 from rfl,zero_add] using h
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  · intro z hz
    have hz0 : z 3=0 := hz
    obtain ⟨n,hn⟩ := (eventually_local hp z hz0.ge).exists
    apply local_subset_tangent _ _ n
    exact ⟨hn,by simp [localMap_apply,PiLp.add_apply,PiLp.smul_apply,hz0,
      show GammaFace.truth p 3=0 from rfl]⟩

theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω GammaFace.Parameter)
    (hm : MaximizesInProbability s GammaFace.logDensity GammaFace.domain m) :
    Consistent P m.estimate (GammaFace.truth p) ∧
      let b := Face.argmax (C := Face.tangent GammaFace.domain (GammaFace.truth p)) isClosed_closure
        (Face.zero_mem_tangent _ _ (GammaFace.truth_mem hp)) (GammaFace.positiveInformation hp)
      TendstoInDistribution (rootNError m.estimate (GammaFace.truth p)) atTop
        (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (GammaFace.information p) : GammaFace.Parameter → GammaFace.Parameter))
        (fun _ ↦ P) (multivariateGaussian 0 (GammaFace.information p)⁻¹) := by
  have hc := consistent_restricted hp s Subset.rfl (GammaFace.truth_mem hp) m hm
  exact ⟨hc,(GammaFace.local_limit_of_consistency hp Subset.rfl GammaFace.domain_convex
    (GammaFace.truth_mem hp) s m hm hc).1⟩

local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "V" => GammaFace.Parameter

theorem sample_measurable {p : TrGamma.Parameter} (s : IIDSample P (TrGamma.law p))
    {v : Ω→V} (hv : AEMeasurable v P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s GammaFace.logDensity n w (v w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    GammaFace.aemeasurable_logDensity (s.law i).aemeasurable hv

theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s GammaFace.logDensity GammaFace.domain m)
    (hf : MaximizesInProbability s GammaFace.logDensity nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s GammaFace.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood s GammaFace.logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  let J := GammaFace.information p
  let I := GammaFace.positiveInformation hp
  let v := EuclideanSpace.basisFun (Fin 4) ℝ 3
  have hv : v ≠ 0 := by
    intro he
    have hh := congrArg (fun q : V ↦ q 3) he
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit hp s m hm).2
  have hc := consistent_restricted hp s null_subset (null_truth hp) f hf
  have hF := (GammaFace.local_limit_of_consistency hp null_subset null_convex (null_truth hp) s f hf hc).1
  have hl := Face.likelihood_ratio_limit GammaFace.domain_convex null_convex
    (GammaFace.truth_mem hp) (null_truth hp) I
    (GammaFace.score_clt hp s) (GammaFace.joint_expansions hp s Subset.rfl).1
    (GammaFace.joint_expansions hp s null_subset).1 m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))
  let w := op J⁻¹ v
  have hmid (x : V) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp (GammaFace.information_posDef hp).isUnit),map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op J⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr (GammaFace.information_posDef hp)).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate
    (Matrix.posDef_inv_iff.mpr (GammaFace.information_posDef hp)).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ GammaFace.domain_convex (GammaFace.truth_mem hp))
    (tangent_convex _ _ null_convex (null_truth hp))
    (zero_mem_tangent _ _ (GammaFace.truth_mem hp)) (zero_mem_tangent _ _ (null_truth hp))
    I (fit_tangent hp) (null_tangent hp)
    (fun z : V ↦ (rfl : op J z=op J z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:V) J⁻¹).map
      (fun z ↦ 2 * (criterion (op J) (op J z)
        (argmax (C:=tangent nullDomain (GammaFace.truth p)) isClosed_closure
          (zero_mem_tangent _ _ (null_truth hp)) I (op J z)) -
        criterion (op J) (op J z)
        (argmax (C:=tangent GammaFace.domain (GammaFace.truth p)) isClosed_closure
          (zero_mem_tangent _ _ (GammaFace.truth_mem hp)) I (op J z)))) =
      FaceHessianCommon.chiBarLaw := by
    unfold FaceHessianCommon.chiBarLaw
    convert hLaw.map_eq using 1
    simp only [J]
    congr 1
  simp only [J] at he
  simpa only [Measure.map_id,he] using hl.tendsto

end
end Asymptotics.GB2GammaTruth
end
