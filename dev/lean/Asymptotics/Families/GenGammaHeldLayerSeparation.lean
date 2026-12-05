module

public import Asymptotics.Families.GenGammaBlockWald
public import Asymptotics.Families.LocalRootExtended
public import Asymptotics.Threshold.Exponential

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenGammaHeldLayerSeparation

noncomputable def rootRatio (a d : ℝ) (p : GenGamma.Parameter) : ℝ :=
  exp ((GenGamma.logDensity (-d) p-log a+a*d)/2)

theorem ratio_measurable (a : ℝ) (p : GenGamma.Parameter) :
    Measurable (fun d ↦ rootRatio a d p) := by
  unfold rootRatio
  exact ((((GenGamma.measurable_logDensity p).comp measurable_neg).sub_const _).add
    (measurable_id.const_mul a)).div_const 2 |>.exp

/-- A finite generalized gamma spends strictly positive mass outside the
power truth's support. Its squared root ratio therefore has expectation
strictly less than one, even if its log likelihood is not integrable. -/
theorem ratio_square {a : ℝ} (ha : 0<a) {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) :
    Integrable (fun d ↦ (rootRatio a d p)^2) (expMeasure a) ∧
    (∫ d,(rootRatio a d p)^2 ∂expMeasure a)<1 := by
  let f (d : ℝ) := GenGamma.density p (-d)
  have hf : Integrable f := by
    have h := (integrable_comp_mul_left_iff (GenGamma.density p) (show (-1:ℝ)≠0 by norm_num)).2
      (GenGamma.density_integrable hp)
    simpa [f] using h
  have hfI : ∫ d,f d=1 := by
    have h := Measure.integral_comp_mul_left (GenGamma.density p) (-1)
    simpa [f,GenGamma.density_normalized hp] using h
  have hm : Measurable (exponentialPDF a) := (measurable_exponentialPDFReal a).ennreal_ofReal
  have ht : ∀ᵐ d ∂(volume:Measure ℝ), exponentialPDF a d<∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have he : (fun d ↦ (exponentialPDF a d).toReal • (rootRatio a d p)^2) =
      (Ici (0:ℝ)).indicator f := by
    funext d
    by_cases hd : 0≤d
    · rw [exponentialPDF_of_nonneg hd,ENNReal.toReal_ofReal (by positivity),smul_eq_mul,
        indicator_of_mem (show d∈Ici (0:ℝ) from hd)]
      unfold rootRatio f GenGamma.density
      rw [← exp_nat_mul]
      norm_num
      rw [show 2*((GenGamma.logDensity (-d) p-log a+a*d)/2)=
        GenGamma.logDensity (-d) p-log a+a*d by ring,
        mul_assoc, ← exp_add]
      rw [show -(a*d)+(GenGamma.logDensity (-d) p-log a+a*d)=
        GenGamma.logDensity (-d) p-log a by ring,exp_sub,exp_log ha]
      field_simp
    · rw [exponentialPDF_of_neg (lt_of_not_ge hd),
        indicator_of_notMem (show d∉Ici (0:ℝ) from hd)]
      simp
  have hpdf : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  have hi : Integrable (fun d ↦ (rootRatio a d p)^2) (expMeasure a) := by
    rw [hpdf,integrable_withDensity_iff_integrable_smul' hm ht,he]
    exact hf.indicator measurableSet_Ici
  refine ⟨hi,?_⟩
  rw [hpdf,integral_withDensity_eq_integral_toReal_smul hm ht,he,integral_indicator measurableSet_Ici]
  have hpos : 0<∫ d in Iio (0:ℝ),f d := by
    rw [← integral_indicator measurableSet_Iio]
    apply (integral_pos_iff_support_of_nonneg (fun d ↦ indicator_nonneg
      (fun _ _ ↦ (GenGamma.density_pos p _).le) _) (hf.indicator measurableSet_Iio)).2
    have hs : (Iio (0:ℝ))⊆Function.support ((Iio (0:ℝ)).indicator f) := by
      intro d hd
      rw [Function.mem_support,indicator_of_mem hd]
      exact (GenGamma.density_pos p _).ne'
    exact (by simp : 0<(volume:Measure ℝ) (Iio 0)).trans_le (measure_mono hs)
  have hsum := integral_add_compl (s:=Ici (0:ℝ)) measurableSet_Ici hf
  rw [compl_Ici,hfI] at hsum
  linarith

theorem ratio_integrable {a : ℝ} (ha : 0<a) {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) :
    Integrable (fun d ↦ rootRatio a d p) (expMeasure a) := by
  let := isProbabilityMeasure_expMeasure ha
  exact ((memLp_two_iff_integrable_sq (ratio_measurable a p).aestronglyMeasurable).2
    (ratio_square ha hp).1).integrable (by norm_num)

theorem ratio_gap {a : ℝ} (ha : 0<a) {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) :
    (∫ d,rootRatio a d p ∂expMeasure a)<1 := by
  let := isProbabilityMeasure_expMeasure ha
  have h := ratio_square ha hp
  apply LocalRootExtended.ratio_integral_lt_one (ratio_integrable ha hp) h.1 h.2.le
  intro he
  have hEq : (∫ d,(rootRatio a d p)^2 ∂expMeasure a)=1 := by
    rw [integral_congr_ae (show (fun d ↦ (rootRatio a d p)^2) =ᵐ[expMeasure a] fun _ ↦ 1 by
      filter_upwards [he] with d hd
      simp [hd])]
    simp
  linarith [h.2]

theorem half_exp_integrable {a : ℝ} (ha : 0<a) :
    Integrable (fun d : ℝ ↦ exp (a*d/2)) (expMeasure a) := by
  have hm (r : ℝ) : Measurable (exponentialPDF r) := (measurable_exponentialPDFReal r).ennreal_ofReal
  have ht (r : ℝ) : ∀ᵐ d ∂(volume:Measure ℝ), exponentialPDF r d<∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have hpdf (r : ℝ) : expMeasure r=volume.withDensity (exponentialPDF r) := rfl
  let := isProbabilityMeasure_expMeasure (half_pos ha)
  have hI : Integrable (fun d : ℝ ↦ (exponentialPDF (a/2) d).toReal) := by
    have h : Integrable (fun _ : ℝ ↦ (1:ℝ)) (expMeasure (a/2)) := integrable_const _
    rw [hpdf,integrable_withDensity_iff_integrable_smul' (hm _) (ht _)] at h
    simpa [smul_eq_mul] using h
  rw [hpdf,integrable_withDensity_iff_integrable_smul' (hm a) (ht a)]
  have he : (fun d ↦ (exponentialPDF a d).toReal • exp (a*d/2)) =
      fun d ↦ 2*(exponentialPDF (a/2) d).toReal := by
    funext d
    by_cases hd : 0≤d
    · rw [exponentialPDF_of_nonneg hd,exponentialPDF_of_nonneg hd,
        ENNReal.toReal_ofReal (by positivity),ENNReal.toReal_ofReal (by positivity),smul_eq_mul,
        mul_assoc,← exp_add]
      rw [show -(a*d)+a*d/2=-(a/2*d) by ring]
      ring
    · rw [exponentialPDF_of_neg (lt_of_not_ge hd),exponentialPDF_of_neg (lt_of_not_ge hd)]
      simp
  rw [he]
  exact hI.const_mul 2

/-- Compact family separation from the actual power truth, including
the normal seam. The sentinel is only the zero contrast at truth. -/
noncomputable def criterion (a d : ℝ) (p : GenGamma.Parameter) : ℝ :=
  if p=0 then 0 else rootRatio a d p-1

theorem compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set GenGamma.Parameter} (hK : IsCompact K) (hKD : K⊆GenGamma.domain)
    {δ : ℝ} (hδ : 0<δ) (hscale : ∀ p∈K, δ≤p 1) :
    ∃ ε>0, Excludes P (meanGap s (criterion a) 0) K ε := by
  let := isProbabilityMeasure_expMeasure ha
  have hp0 (p : GenGamma.Parameter) (hp : p∈K) : p≠0 := by
    intro h
    have H : 0<p 1 := hKD hp
    simp [h] at H
  have he (p : GenGamma.Parameter) (hp : p∈K) (d : ℝ) :
      criterion a d p=rootRatio a d p-1 := by simp [criterion,hp0 p hp]
  obtain ⟨C,hC⟩ := GenGamma.scaled_peak_bounded
  let B := exp ((C-log δ-log a)/2)
  have hbound (p : GenGamma.Parameter) (hp : p∈K) (d : ℝ) :
      criterion a d p≤B*exp (a*d/2) := by
    rw [he p hp]
    have hpD : 0<p 1 := hKD hp
    have hd : δ≤p 1*(1+|p 2|) := by nlinarith [hscale p hp,mul_nonneg hpD.le (abs_nonneg (p 2))]
    have h := (GenGamma.log_upper hC (hKD hp) (-d)).trans
      (by linarith [log_le_log hδ hd] : C-log (p 1*(1+|p 2|))≤C-log δ)
    have hr : rootRatio a d p≤B*exp (a*d/2) := by
      unfold rootRatio B
      rw [← exp_add]
      exact exp_le_exp.mpr (by linarith)
    linarith
  apply compact_excludes_of_continuous s hK subset_rfl
    (fun h ↦ hp0 0 h rfl)
  · simp [criterion]
  · simp [criterion]
  · intro p hp
    simpa only [he p hp] using (ratio_measurable a p).sub_const 1
  · intro p hp
    exact ((ratio_integrable ha (hKD hp)).sub (integrable_const 1)).congr
      (ae_of_all _ fun d ↦ (he p hp d).symm)
  · intro d
    apply ContinuousOn.congr ?_ (fun p hp ↦ he p hp d)
    unfold rootRatio
    have h : ContinuousOn (fun p ↦ (GenGamma.logDensity (-d) p-log a+a*d)/2) K :=
      (((((GenGamma.continuousOn_logDensity (-d)).mono hKD).sub continuousOn_const).add
      continuousOn_const).div_const 2)
    exact (Real.continuous_exp.comp_continuousOn h).sub continuousOn_const
  · intro p hp
    refine ⟨univ,fun d ↦ B*exp (a*d/2),isOpen_univ,mem_univ _,
      (half_exp_integrable ha).const_mul B,ae_of_all _ fun d q hq ↦ hbound q hq.1 d⟩
  · intro p hp _
    have h₁ : (fun d ↦ criterion a d p) = (fun d ↦ rootRatio a d p-1) := funext (he p hp)
    have h₂ : (fun d ↦ criterion a d 0) = fun _ ↦ 0 := by funext d; simp [criterion]
    rw [h₁,h₂,integral_sub (ratio_integrable ha (hKD hp)) (integrable_const 1)]
    simp only [integral_const,probReal_univ,one_smul,smul_zero]
    linarith [ratio_gap ha (hKD hp)]

/-- Compact separation expressed as a strict total-likelihood comparison,
not merely separation of the Hellinger surrogate. -/
theorem compact_log_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set GenGamma.Parameter} (hK : IsCompact K) (hKD : K⊆GenGamma.domain)
    {δ : ℝ} (hδ : 0<δ) (hscale : ∀ p∈K, δ≤p 1) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ p∈K,
        (∑ i : Fin n,GenGamma.logDensity (-s.obs i ω) p) <
          ∑ i : Fin n, (log a-a*s.obs i ω) := by
  obtain ⟨ε,hε,G,hG,hb⟩ := compact_exclusion ha s hK hKD hδ hscale
  refine ⟨G,hG,?_⟩
  intro n ω hn hw p hp
  have h := hb n ω hw p hp
  have hp0 : p≠0 := by
    intro h
    have H : 0<p 1 := hKD hp
    simp [h] at H
  have hsum : (∑ i : Fin n, (rootRatio a (s.obs i ω) p-1))<0 := by
    unfold meanGap empiricalMean at h
    simp [criterion,hp0,smul_eq_mul] at h
    rw [← Fin.sum_univ_eq_sum_range] at h
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    by_contra! hbad
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hbad
    linarith [mul_nonneg (inv_nonneg.mpr hnR.le) hbad]
  have hall (i : Fin n) :
      GenGamma.logDensity (-s.obs i ω) p-(log a-a*s.obs i ω) ≤
        2*(rootRatio a (s.obs i ω) p-1) := by
    unfold rootRatio
    linarith [add_one_le_exp ((GenGamma.logDensity (-s.obs i ω) p-log a+a*s.obs i ω)/2)]
  have hle := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hle
  linarith

/-- Uniform effective-scale confinement at a held location when the
observed mean log distance is bounded away from zero. -/
theorem scale_bounds (m L : ℝ) (hm : 0<m) :
    ∃ δ D : ℝ, 0<δ ∧ 0<D ∧
      ∀ {n : ℕ} (hn : 0<n) (x : Fin n → ℝ), (∀ i,0≤x i) →
        (n:ℝ)*m≤∑ i,x i →
        ∀ p : GenGamma.Parameter, p∈GenGamma.domain → p 0=0 →
          (n:ℝ)*L≤∑ i,GenGamma.logDensity (-x i) p →
          δ≤p 1*(1+|p 2|) ∧ p 1*(1+|p 2|)≤D := by
  obtain ⟨C,hC⟩ := GenGamma.scaled_peak_bounded
  let c := exp (-1)/2
  let r := c*m/2
  have hc : 0<c := by dsimp [c]; positivity
  have hr : 0<r := by dsimp [r]; positivity
  let δ := r/(|C+c-1-log r-L|+1)
  let D := exp (C-L+1)
  have hδ : 0<δ := div_pos hr (by positivity)
  have hD : 0<D := exp_pos _
  refine ⟨δ,D,hδ,hD,?_⟩
  intro n hn x hx hmean p hp hp0 hfit
  let d := p 1*(1+|p 2|)
  have hp1 : 0<p 1 := hp
  have hd : 0<d := mul_pos hp1 (by positivity)
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hU (i : Fin n) : GenGamma.logDensity (-x i) p≤C-log d :=
    GenGamma.log_upper hC hp _
  have hV (i : Fin n) : GenGamma.logDensity (-x i) p≤C-log d+c-c/d*x i := by
    have h := GenGamma.scaled_density_upper hC hp (-x i)
    rw [hp0,sub_zero,abs_neg,abs_of_nonneg (hx i)] at h
    change _≤C-log d-c*(x i/d-1) at h
    calc
      _≤_ := h
      _=C-log d+c-c/d*x i := by ring
  have hsU := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hU i)
  have hsV := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hV i)
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hsU
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum] at hsV
  have hhigh : L≤C-log d := (le_of_mul_le_mul_left (hfit.trans hsU) hnR)
  have hlow : L≤C-log d+c-c/d*m := by
    have h := mul_le_mul_of_nonneg_left hmean (div_pos hc hd).le
    apply le_of_mul_le_mul_left (a:= (n:ℝ)) _ hnR
    nlinarith
  constructor
  · by_contra! hsmall
    have hlog := log_le_sub_one_of_pos (div_pos hr hd)
    rw [log_div hr.ne' hd.ne'] at hlog
    change d<δ at hsmall
    have hR : |C+c-1-log r-L|+1<r/d := by
      apply (lt_div_iff₀ hd).mpr
      dsimp [δ] at hsmall
      have h := (lt_div_iff₀ (show 0 < |C+c-1-log r-L|+1 by positivity)).mp hsmall
      linarith
    have he : c/d*m=2*(r/d) := by dsimp [r]; ring
    rw [he] at hlow
    linarith [le_abs_self (C+c-1-log r-L)]
  · by_contra! hbig
    change D<d at hbig
    have hlog := log_lt_log hD hbig
    unfold D at hlog
    rw [log_exp] at hlog
    linarith

/-- The opposite infinite-shape wall is strictly inferior on a sample
with positive mean distance, once its effective scale is confined. -/
theorem wrong_wall_bound (m L δ D : ℝ) (hm : 0<m) (hδ : 0<δ) (hD : 0<D) :
    ∃ M>0, ∀ {n : ℕ} (hn : 0<n) (x : Fin n → ℝ), (∀ i,0≤x i) →
      (n:ℝ)*m≤∑ i,x i →
      ∀ p : GenGamma.Parameter, p∈GenGamma.domain → p 0=0 →
        δ≤p 1*(1+|p 2|) → p 1*(1+|p 2|)≤D →
        p 2 < -M → (∑ i,GenGamma.logDensity (-x i) p)<(n:ℝ)*L := by
  obtain ⟨C,hC⟩ := GenGamma.scaled_peak_bounded
  let M := D*(|C-log δ+1/2-L|+1)/m
  have hM : 0<M := by dsimp [M]; positivity
  refine ⟨M,hM,?_⟩
  intro n hn x hx hmean p hp hp0 hlo hhi hq
  have hp1 : 0<p 1 := hp
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hqneg : p 2<0 := by linarith
  have hσ : p 1*M < D := by
    have H := mul_lt_mul_of_pos_left
      (show M<1+|p 2| by rw [abs_of_neg hqneg]; linarith) hp1
    exact H.trans_le hhi
  have hbound (i : Fin n) : GenGamma.logDensity (-x i) p≤C-log δ+1/2-(M/D)*x i := by
    have hsign : 0≤p 2*((-x i-p 0)/p 1) := by
      rw [hp0,sub_zero]
      exact mul_nonneg_of_nonpos_of_nonpos hqneg.le (div_nonpos_of_nonpos_of_nonneg (by linarith [hx i]) hp1.le)
    have h := GenGamma.wall_log_upper hC hp (-x i) hsign
    rw [hp0,sub_zero,neg_div,neg_sq] at h
    have hlog := log_le_log hδ hlo
    have hh : (M/D)*x i≤x i/p 1 := by
      apply (le_div_iff₀ hp1).mpr
      have hpD : (M/D)*p 1 < 1 := by
        rw [div_mul_eq_mul_div]
        exact (div_lt_iff₀ hD).mpr (by linarith)
      have H := mul_le_mul_of_nonneg_right hpD.le (hx i)
      nlinarith only [H]
    nlinarith [sq_nonneg (x i/p 1-1)]
  have hs := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hbound i)
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum] at hs
  have hmul := mul_le_mul_of_nonneg_left hmean (div_pos hM hD).le
  have he : M/D*m=|C-log δ+1/2-L|+1 := by dsimp [M]; field_simp
  have ht : C-log δ+1/2-M/D*m < L := by rw [he]; linarith [le_abs_self (C-log δ+1/2-L)]
  nlinarith only [hs,hmul,mul_lt_mul_of_pos_left ht hnR]

end Asymptotics.GenGammaHeldLayerSeparation
