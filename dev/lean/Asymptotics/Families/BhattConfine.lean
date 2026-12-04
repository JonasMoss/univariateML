module

public import Asymptotics.Families.BhattEnvelopes
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.SkewLSGaussian
open scoped ENNReal

namespace Asymptotics.Bhatt

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem obs_integrable {p : Param} (hp : p ∈ fitDomain) :
    Integrable (fun x : ℝ ↦ x) (law p) := by
  apply Integrable.mono' (power_integrable hp 1) measurable_id.aestronglyMeasurable
  exact ae_of_all _ fun x ↦ by simp [Real.norm_eq_abs]

theorem law_singleton (p : Param) (x : ℝ) : law p {x}=0 :=
  (withDensity_absolutelyContinuous _ _) (measure_singleton x)

theorem abs_dev_pos {p : Param} (hp : p ∈ fitDomain) (b : ℝ) :
    0 < ∫ x,|x-b| ∂law p := by
  let := law_probability hp
  have hi := ((obs_integrable hp).sub (integrable_const b)).abs
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ abs_nonneg _)
  intro h
  have hz := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun x ↦ abs_nonneg (x-b)) hi).mp h
  have he : ∀ᵐ x ∂law p, x=b := hz.mono (fun x hx ↦ sub_eq_zero.mp (abs_eq_zero.mp hx))
  have hn : ∀ᵐ x ∂law p, x≠b := by rw [ae_iff]; simpa using law_singleton p b
  have hfalse : ∀ᵐ x ∂law p, False := (he.and hn).mono fun x h ↦ h.2 h.1
  have hz : law p=0 := by simpa using hfalse
  have hh := congrArg (fun m : Measure ℝ ↦ m univ) hz
  simpa using hh

/-- Two empirical moments give a spread lower bound at every proposed location. -/
theorem empirical_abs_lower {p : Param} (s : IIDSample P (law p))
    {n : ℕ} (hn : 0<n) (w : Ω) (a m : ℝ) :
    (empiricalMean s (fun x ↦ |x-a|) n w -
      |empiricalMean s id n w-a|)/2 ≤ empiricalMean s (fun x ↦ |x-m|) n w := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  let S := ∑ i ∈ Finset.range n, |s.obs i w-m|
  let T := ∑ i ∈ Finset.range n, |s.obs i w-a|
  let X := ∑ i ∈ Finset.range n, s.obs i w
  have htri : T ≤ S+n*|m-a| := by
    have hh := Finset.sum_le_sum (s:=Finset.range n)
      (fun i _ ↦ abs_sub_le (s.obs i w) m a)
    simpa [T,S,Finset.sum_add_distrib,nsmul_eq_mul] using hh
  have hJ : |X-n*m|≤S := by
    have h := Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦ s.obs i w-m)
    simpa [X,S,Finset.sum_sub_distrib,nsmul_eq_mul] using h
  have htri2 : n*|m-a|≤S+|X-n*a| := by
    calc
      _ = |(n:ℝ)*(m-a)| := by rw [abs_mul,abs_of_pos hn']
      _ = |(X-n*a)-(X-n*m)| := by congr 1; ring
      _ ≤ |X-n*a|+|X-n*m| := by simpa [abs_sub_comm] using abs_sub_le (X-n*a) 0 (X-n*m)
      _ ≤ _ := by linarith
  have hD : T-|X-n*a|≤2*S := by linarith
  unfold empiricalMean
  simp only [smul_eq_mul,id_eq]
  change ((n:ℝ)⁻¹*T-|((n:ℝ)⁻¹*X-a)|)/2 ≤ (n:ℝ)⁻¹*S
  have he : |(n:ℝ)⁻¹*X-a|=(n:ℝ)⁻¹*|X-n*a| := by
    calc
      _ = |(n:ℝ)⁻¹*(X-n*a)| := by congr 1; field_simp
      _ = _ := by rw [abs_mul,abs_of_nonneg (inv_nonneg.mpr hn'.le)]
  rw [he]
  linarith [mul_le_mul_of_nonneg_left hD (inv_nonneg.mpr hn'.le)]

theorem empirical_abs_location {p : Param} (s : IIDSample P (law p))
    {n : ℕ} (hn : 0<n) (w : Ω) (m : ℝ) :
    |m|-empiricalMean s (fun x ↦ |x|) n w ≤ empiricalMean s (fun x ↦ |x-m|) n w := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h := Finset.sum_le_sum (s:=Finset.range n) (f:=fun _ ↦ |m|)
    (g:=fun i ↦ |s.obs i w|+|s.obs i w-m|) (fun i _ ↦ by
      have h := abs_sub_le (0:ℝ) (s.obs i w) m
      simpa using h)
  simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,Finset.sum_add_distrib] at h
  unfold empiricalMean
  simp only [smul_eq_mul]
  have hN : (n:ℝ)⁻¹*n=1 := inv_mul_cancel₀ hn'.ne'
  nlinarith [mul_le_mul_of_nonneg_left h (inv_nonneg.mpr hn'.le),
    congrArg (fun u : ℝ ↦ u*|m|) hN]

theorem empirical_linear_bound {p q : Param} (hq : q ∈ fitDomain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0<n) (w : Ω) :
    empiricalMean s (fun x ↦ fitLog x q) n w ≤
      Real.log (φ 0)-Real.log q.2.2+1/2+
      (q.1-empiricalMean s (fun x ↦ |x-q.2.1|) n w)/q.2.2 := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ fitLog_linear_bound hq (s.obs i w))
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at h
  have hN : (n:ℝ)⁻¹*n=1 := inv_mul_cancel₀ hn'.ne'
  unfold empiricalMean
  simp only [smul_eq_mul]
  simp only [div_eq_mul_inv,← Finset.sum_mul] at h ⊢
  nlinarith [mul_le_mul_of_nonneg_left h (inv_nonneg.mpr hn'.le),
    congrArg (fun u : ℝ ↦ u*(Real.log (φ 0)-Real.log q.2.2+1/2+q.1*q.2.2⁻¹)) hN]

theorem mean_le_const {p : Param} (s : IIDSample P (law p))
    {n : ℕ} (hn : 0<n) (w : Ω) {f : ℝ → ℝ} {C : ℝ}
    (hf : ∀ x, f x≤C) : empiricalMean s f n w≤C := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h := Finset.sum_le_sum (s:=Finset.range n) (g:=fun _ ↦ C) (fun i _ ↦ hf (s.obs i w))
  simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul] at h
  unfold empiricalMean
  simp only [smul_eq_mul]
  have hh := mul_le_mul_of_nonneg_left h (inv_nonneg.mpr hn'.le)
  rwa [← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at hh

/-- On a mean-log superlevel with fixed positive spread and bounded
empirical absolute first moment, both scales are bounded above, their
joint collapse is excluded, and location is bounded. -/
theorem coarse_superlevel {p q : Param} (hq : q ∈ fitDomain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0<n) (w : Ω)
    {M d C a : ℝ} (hd : 0<d) (hC : 0≤C)
    (hfit : M≤empiricalMean s (fun x ↦ fitLog x q) n w)
    (hspread : 2*d ≤ empiricalMean s (fun x ↦ |x-a|) n w -
      |empiricalMean s id n w-a|)
    (hobs : empiricalMean s (fun x ↦ |x|) n w≤C) :
    let A := Real.exp (-M)/2
    let S := φ 0*Real.exp (-M)
    let T := Real.log (φ 0)-Real.log (d/4)-1/2-M
    let B := d/(4*(max T 0+1))
    let R := A+C+1+S*(max (Real.log (φ 0)-1/2-M) 0+1)
    q.1≤A ∧ q.2.2≤S ∧ (d/2≤q.1 ∨ B≤q.2.2) ∧ |q.2.1|≤R := by
  dsimp
  have ha : 0≤q.1 := hq.1
  have hs : 0<q.2.2 := hq.2
  have hA : q.1≤Real.exp (-M)/2 := by
    by_cases h : q.1=0
    · rw [h]; positivity
    · have hpos : 0<q.1 := lt_of_le_of_ne ha (Ne.symm h)
      have H := mean_le_const s hn w (f:=fun x ↦ fitLog x q) (C:=Real.log (1/(2*q.1))) (fun x ↦
        Real.log_le_log (fitDensity_pos hq x) (fitDensity_width_bound hq hpos x))
      have h := hfit.trans H
      rw [Real.log_div one_ne_zero (mul_ne_zero two_ne_zero hpos.ne'),Real.log_one,zero_sub] at h
      have he := Real.exp_le_exp.mpr (show Real.log (2*q.1)≤ -M by linarith)
      rw [Real.exp_log (by positivity)] at he
      linarith
  have hS : q.2.2≤φ 0*Real.exp (-M) := by
    have H := mean_le_const s hn w (f:=fun x ↦ fitLog x q) (C:=Real.log (φ 0/q.2.2))
      (fun x ↦ Real.log_le_log (fitDensity_pos hq x) (fitDensity_scale_bound hq x))
    have h := hfit.trans H
    rw [Real.log_div (phi_pos 0).ne' hs.ne'] at h
    have he := Real.exp_le_exp.mpr (show Real.log q.2.2≤Real.log (φ 0)-M by linarith)
    rw [Real.exp_log hs,Real.exp_sub,Real.exp_log (phi_pos 0)] at he
    simpa [Real.exp_neg,div_eq_mul_inv] using he
  have hspread' : d≤empiricalMean s (fun x ↦ |x-q.2.1|) n w := by
    have h := empirical_abs_lower s hn w a q.2.1
    linarith
  have hlin := empirical_linear_bound hq s hn w
  have hjoint : d/2≤q.1 ∨ d/(4*(max (Real.log (φ 0)-Real.log (d/4)-1/2-M) 0+1))≤q.2.2 := by
    by_cases h : d/2≤q.1
    · exact Or.inl h
    · right
      have hU : M≤Real.log (φ 0)-Real.log q.2.2+1/2-d/(2*q.2.2) := by
        apply hfit.trans (hlin.trans _)
        have h' := (div_le_div_iff_of_pos_right hs).mpr
          (show q.1-empiricalMean s (fun x ↦ |x-q.2.1|) n w≤ -d/2 by linarith)
        have he : (-d/2)/q.2.2 = -(d/(2*q.2.2)) := by ring
        rw [he] at h'
        linarith
      have hlog := Real.log_le_sub_one_of_pos (show 0<d/4/q.2.2 by positivity)
      rw [Real.log_div (by positivity) hs.ne'] at hlog
      have hU' : d/(4*q.2.2)≤Real.log (φ 0)-Real.log (d/4)-1/2-M := by
        have he : d/(2*q.2.2)=2*(d/4/q.2.2) := by ring
        have he' : d/(4*q.2.2)=d/4/q.2.2 := by ring
        rw [he] at hU
        rw [he']
        linarith
      have h := hU'.trans (le_max_left _ 0)
      have H := (div_le_iff₀ (mul_pos four_pos hs)).mp h
      apply (div_le_iff₀ (show 0<4*(max (Real.log (φ 0)-Real.log (d/4)-1/2-M) 0+1) by positivity)).mpr
      nlinarith
  have hR : |q.2.1|≤Real.exp (-M)/2+C+1+φ 0*Real.exp (-M)*(max (Real.log (φ 0)-1/2-M) 0+1) := by
    have hloc := empirical_abs_location s hn w q.2.1
    have hh := Real.log_le_sub_one_of_pos (inv_pos.mpr hs)
    rw [Real.log_inv] at hh
    have hnum : q.1-empiricalMean s (fun x ↦ |x-q.2.1|) n w ≤ Real.exp (-M)/2+C-|q.2.1| := by linarith
    have h' := (div_le_div_iff_of_pos_right hs).mpr hnum
    have h'' : M≤Real.log (φ 0)-1/2+(Real.exp (-M)/2+C+1-|q.2.1|)/q.2.2 := by
      have h := hfit.trans hlin
      rw [sub_div,add_div,show (1:ℝ)/q.2.2=q.2.2⁻¹ by ring]
      rw [sub_div,sub_div] at h'
      rw [sub_div] at h 
      linarith
    have he : |q.2.1|-(Real.exp (-M)/2+C+1) ≤ (Real.log (φ 0)-1/2-M)*q.2.2 := by
      have H : M-Real.log (φ 0)+1/2≤(Real.exp (-M)/2+C+1-|q.2.1|)/q.2.2 := by linarith
      have H' := (le_div_iff₀ hs).mp H
      linarith
    have H := mul_le_mul (le_max_left (Real.log (φ 0)-1/2-M) 0) hS hs.le (le_max_right _ _)
    nlinarith [he,H]
  exact ⟨hA,hS,hjoint,hR⟩

theorem tail_bin_positive {p : Param} (hp : p ∈ fitDomain) (R : ℝ) :
    0 < ∫ x, (Ioo R (R+1)).indicator (fun _ ↦ (1:ℝ)) x ∂law p := by
  let := law_probability hp
  have hA : MeasurableSet (Ioo R (R+1)) := measurableSet_Ioo
  have hvol : volume ≪ law p :=
    withDensity_absolutelyContinuous' (measurable_fitDensity p).ennreal_ofReal.aemeasurable
      (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (fitDensity_pos hp x)).ne')
  have hn : law p (Ioo R (R+1)) ≠ 0 := by
    intro h
    have H := hvol h
    rw [Real.volume_Ioo] at H
    have h' : R+1-R=1 := by ring
    simp [h'] at H
  rw [integral_indicator hA,integral_const,smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply MeasurableSet.univ,univ_inter]
  exact ENNReal.toReal_pos hn (measure_ne_top _ _)

theorem empirical_penalty {p : Param} (s : IIDSample P (law p))
    {n : ℕ} (hn : 0<n) (w : Ω) {f : ℝ → ℝ} {U D : ℝ} {A : Set ℝ}
    (hb : ∀ x, f x≤U) (hd : ∀ x ∈ A, f x≤U-D) :
    empiricalMean s f n w≤U-D*empiricalMean s (A.indicator (fun _ ↦ (1:ℝ))) n w := by
  classical
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h : ∀ x, f x≤U-D*A.indicator (fun _ ↦ (1:ℝ)) x := by
    intro x
    by_cases hx : x ∈ A
    · simpa [Set.indicator_of_mem hx] using hd x hx
    · simpa [Set.indicator_of_notMem hx] using hb x
  have H := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ h (s.obs i w))
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at H
  unfold empiricalMean
  simp only [smul_eq_mul]
  have hN : (n:ℝ)⁻¹*n=1 := inv_mul_cancel₀ hn'.ne'
  nlinarith [mul_le_mul_of_nonneg_left H (inv_nonneg.mpr hn'.le),congrArg (fun y : ℝ ↦ y*U) hN]

theorem empirical_measurable {p : Param} (s : IIDSample P (law p))
    {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean s f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹

/-- The four empirical moments control every escape, including scale
collapse toward the uniform limit. No compactification at scale zero is
needed when the truth has full real support. -/
theorem compact_confinement {p : Param} (hp : p ∈ fitDomain) (s : IIDSample P (law p)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ fitDomain ∧
      ∃ δ > 0, Excludes P (meanGap s fitLog p) (fitDomain \ K) δ := by
  let := law_probability hp
  let a := ∫ x,x ∂law p
  let E := ∫ x,|x-a| ∂law p
  have hE : 0<E := abs_dev_pos hp a
  let d := E/4
  have hd : 0<d := by dsimp [d]; positivity
  let M := (∫ x,fitLog x p ∂law p)-2
  let C := (∫ x,|x| ∂law p)+1
  have hC : 0≤C := by dsimp [C]; linarith [integral_nonneg (μ:=law p) (fun x : ℝ ↦ abs_nonneg x)]
  let A := Real.exp (-M)/2
  let S := φ 0*Real.exp (-M)
  let T := Real.log (φ 0)-Real.log (d/4)-1/2-M
  let B := d/(4*(max T 0+1))
  let R := A+C+1+S*(max (Real.log (φ 0)-1/2-M) 0+1)
  have hB : 0<B := by dsimp [B]; positivity
  let I := Ioo (R+A+1) (R+A+1+1)
  let f := I.indicator (fun _ ↦ (1:ℝ))
  have hf : Measurable f := measurable_const.indicator measurableSet_Ioo
  have hfi : Integrable f (law p) := (integrable_const (1:ℝ)).indicator measurableSet_Ioo
  let c := (∫ x,f x ∂law p)/2
  have hc : 0<c := by dsimp [c,f,I]; exact half_pos (tail_bin_positive hp _)
  let U := Real.log (1/d)
  let Z := (max (U-M) 0+1)/c
  have hZ : 0<Z := by dsimp [Z]; positivity
  let δs := min (B/2) (1/(4+|Real.log (φ 0)-U+Z|))
  have hδs : 0<δs := lt_min (by positivity) (by positivity)
  let K := Icc 0 A ×ˢ Icc (-R) R ×ˢ Icc δs S
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ M+1<empiricalMean s (fun x ↦ fitLog x p) n w ∧
    2*d<empiricalMean s (fun x ↦ |x-a|) n w-|empiricalMean s id n w-a| ∧
    empiricalMean s (fun x ↦ |x|) n w<C ∧ c<empiricalMean s f n w}
  have hmL : Measurable (fun x ↦ fitLog x p) := (measurable_fitDensity p).log
  have hiL := fitLog_integrable hp hp
  have hmD : Measurable (fun x : ℝ ↦ |x-a|) := by fun_prop
  have hiD : Integrable (fun x : ℝ ↦ |x-a|) (law p) :=
    ((obs_integrable hp).sub (integrable_const a)).abs
  have hiabs : Integrable (fun x : ℝ ↦ |x|) (law p) := (obs_integrable hp).abs
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have h1 := nullMeasurableSet_lt (aemeasurable_const (b:=M+1)) (empirical_measurable s hmL n)
      have h2 := nullMeasurableSet_lt (aemeasurable_const (b:=2*d))
        ((empirical_measurable s hmD n).sub
          (continuous_abs.measurable.comp_aemeasurable ((empirical_measurable s measurable_id n).sub_const a)))
      have h3 := nullMeasurableSet_lt (empirical_measurable s continuous_abs.measurable n)
        (aemeasurable_const (b:=C))
      have h4 := nullMeasurableSet_lt (aemeasurable_const (b:=c)) (empirical_measurable s hf n)
      by_cases hn : 0<n
      · simpa [G,hn,← Set.ofPred_and] using h1.inter (h2.inter (h3.inter h4))
      · simp [G,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hmL hiL,s.empiricalMean_tendsto_ae hmD hiD,
        s.empiricalMean_tendsto_ae measurable_id (obs_integrable hp),
        s.empiricalMean_tendsto_ae continuous_abs.measurable hiabs,
        s.empiricalMean_tendsto_ae hf hfi] with w hL hmad hmean habs hfreq
      have ht : Tendsto (fun n ↦ |empiricalMean s id n w-a|) atTop (𝓝 0) := by
        have h := (hmean.sub_const a).abs
        simpa [a,id] using h
      have hlim := hmad.sub ht
      simp only [sub_zero] at hlim
      filter_upwards [eventually_gt_atTop (0:ℕ),
        hL.eventually (Ioi_mem_nhds (show M+1 < ∫ x,fitLog x p ∂law p by dsimp [M]; linarith)),
        hlim.eventually (Ioi_mem_nhds (show 2*d<E by dsimp [d]; linarith)),
        habs.eventually (Iio_mem_nhds (show (∫ x,|x| ∂law p)<C by dsimp [C]; linarith)),
        hfreq.eventually (Ioi_mem_nhds (show c<∫ x,f x ∂law p by dsimp [c] at hc ⊢; linarith))] with n hn h1 h2 h3 h4
      exact ⟨hn,h1,h2,h3,h4⟩
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,1,one_pos,G,hG,?_⟩
  · intro q hq
    exact ⟨hq.1.1,hδs.trans_le hq.2.2.1⟩
  · intro n w hw q hq
    have hg := hw
    change 0<n ∧ _ at hg
    by_contra! hbad
    have hfit : M≤empiricalMean s (fun x ↦ fitLog x q) n w := by
      unfold meanGap at hbad
      linarith [hg.2.1]
    have hh := coarse_superlevel hq.1 s hg.1 w hd hC hfit hg.2.2.1.le hg.2.2.2.1.le
    have hA : q.1≤A := hh.1
    have hS : q.2.2≤S := hh.2.1
    have hR : |q.2.1|≤R := hh.2.2.2
    have hδ : δs≤q.2.2 := by
      by_contra! hsmall
      have hB' : q.2.2<B := hsmall.trans_le ((min_le_left _ _).trans (by linarith))
      have ha : d/2≤q.1 := hh.2.2.1.resolve_right hB'.not_ge
      have hqpos : 0<q.1 := (half_pos hd).trans_le ha
      have hs : 0<q.2.2 := hq.1.2
      have hb (x : ℝ) : fitLog x q≤U := by
        apply (Real.log_le_log (fitDensity_pos hq.1 x) ((fitDensity_width_bound hq.1 hqpos x).trans ?_))
        exact div_le_div_of_nonneg_left zero_le_one hd (by linarith)
      have htail (x : ℝ) (hx : x ∈ I) : fitLog x q≤U-Z := by
        have hx' : R+A+1<x := hx.1
        have hgap : 1≤|x-q.2.1|-q.1 := by linarith [(abs_le.mp hR).2,le_abs_self (x-q.2.1)]
        have h := fitLog_tail_bound hq.1 x
        have hD : (1/q.2.2)^2≤(max (|x-q.2.1|-q.1) 0/q.2.2)^2 :=
          pow_le_pow_left₀ (by positivity)
            ((div_le_div_iff_of_pos_right hs).mpr (hgap.trans (le_max_left _ _))) 2
        have hlog := Real.log_le_sub_one_of_pos (inv_pos.mpr hs)
        rw [Real.log_inv] at hlog
        have hsmall' : q.2.2 < 1/(4+|Real.log (φ 0)-U+Z|) :=
          hsmall.trans_le (min_le_right _ _)
        have hv : 4+|Real.log (φ 0)-U+Z| < q.2.2⁻¹ := by
          have H := (lt_div_iff₀ (show 0<4+|Real.log (φ 0)-U+Z| by positivity)).mp hsmall'
          rw [← one_div]
          apply (lt_div_iff₀ hs).mpr
          simpa [mul_comm] using H
        have hv4 : 4≤q.2.2⁻¹ := by linarith [abs_nonneg (Real.log (φ 0)-U+Z)]
        have hvpos : 0≤q.2.2⁻¹ := inv_nonneg.mpr hs.le
        have hsq : 2*q.2.2⁻¹≤(q.2.2⁻¹)^2/2 := by nlinarith [mul_nonneg hvpos (sub_nonneg.mpr hv4)]
        rw [one_div] at hD
        linarith [le_abs_self (Real.log (φ 0)-U+Z)]
      have hpen := empirical_penalty s hg.1 w hb htail
      have hfreq : c<empiricalMean s f n w := hg.2.2.2.2
      have hmul := mul_lt_mul_of_pos_left hfreq hZ
      have he : Z*c=max (U-M) 0+1 := by dsimp [Z]; field_simp [hc.ne']
      change empiricalMean s (fun x ↦ fitLog x q) n w ≤ U-Z*empiricalMean s f n w at hpen
      linarith [le_max_left (U-M) 0]
    exact hq.2 ⟨⟨hq.1.1,hA⟩,⟨(abs_le.mp hR),⟨hδ,hS⟩⟩⟩

end Asymptotics.Bhatt

end
