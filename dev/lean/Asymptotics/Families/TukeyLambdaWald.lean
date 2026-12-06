module

public import Asymptotics.Families.TukeyLambdaCompact
public import Asymptotics.Families.TukeyLambdaConfine
public import Asymptotics.Families.BetaPrimeCommon

set_option linter.style.header false

/-! # Compact support-aware Hellinger Wald for Tukey lambda -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

noncomputable def ratio (p q : V) (x : ℝ) := sqrt (density x q/density x p)

theorem ratio_sq {p q : V} (hp : p∈domain) (hq : q∈compactDomain) (x : ℝ) :
    (ratio p q x)^2=density x q/density x p :=
  sq_sqrt (div_nonneg (density_nonneg_wide hq.1 x) (truth_density_pos hp x).le)

theorem compact_density_continuous {q : V} (hq : q∈compactDomain) :
    Continuous (fun x ↦ density x q) := by
  rw [← continuousOn_univ]
  exact density_joint.comp (continuousOn_id.prodMk continuousOn_const) (fun x hx ↦ ⟨hx,hq⟩)

theorem ratio_measurable {p q : V} (hp : p∈domain) (hq : q∈compactDomain) :
    Measurable (ratio p q) :=
  (Real.continuous_sqrt.comp ((compact_density_continuous hq).div
    (truth_density_continuous hp) (fun x ↦ (truth_density_pos hp x).ne'))).measurable

theorem ratio_continuousOn {p : V} (hp : p∈domain) (x : ℝ) :
    ContinuousOn (fun q ↦ ratio p q x) compactDomain := by
  apply Real.continuous_sqrt.comp_continuousOn
  apply ContinuousOn.div_const
  exact density_joint.comp (continuousOn_const.prodMk continuousOn_id)
    (fun q hq ↦ ⟨mem_univ _,hq⟩)

theorem withDensity_integrable_iff {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (truth_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg (truth_fit hp) _),smul_eq_mul]

theorem ratio_sq_integrable {p q : V} (hp : p∈domain) (hq : q∈compactDomain) :
    Integrable (fun x ↦ (ratio p q x)^2) (law p) := by
  rw [withDensity_integrable_iff hp]
  apply (density_compact_integrable hq).1.congr
  filter_upwards [] with x
  rw [ratio_sq hp hq]
  field_simp [(truth_density_pos hp x).ne']

theorem ratio_sq_mean {p q : V} (hp : p∈domain) (hq : q∈compactDomain) :
    (∫ x,(ratio p q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (truth_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_nonneg (truth_fit hp) _),smul_eq_mul,ratio_sq hp hq]
  have he (x : ℝ) : density x p*(density x q/density x p)=density x q := by
    field_simp [(truth_density_pos hp x).ne']
  simp_rw [he]
  exact (density_compact_integrable hq).2

theorem ratio_integrable {p q : V} (hp : p∈domain) (hq : q∈compactDomain) :
    Integrable (ratio p q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_sq_integrable hp hq)).mono' (ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤ratio p q x from sqrt_nonneg _)]
  change ratio p q x≤1+(ratio p q x)^2
  nlinarith [sq_nonneg (ratio p q x-1)]

theorem ratio_truth {p : V} (hp : p∈domain) (x : ℝ) : ratio p p x=1 := by
  simp [ratio,(truth_density_pos hp x).ne']

theorem ratio_strict {p q : V} (hp : p∈domain) (hq : q∈compactDomain) (hne : q≠p) :
    (∫ x,ratio p q x ∂law p)<1 := by
  letI := probability hp
  let r := ratio p q
  have hi := ratio_integrable hp hq
  have hi₂ := ratio_sq_integrable hp hq
  have hn := ratio_sq_mean hp hq
  have hsq : Integrable (fun x ↦ (r x-1)^2) (law p) := by
    have h := (hi₂.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))
    refine h.congr (ae_of_all _ fun x ↦ ?_)
    change r x^2-2*r x+1=(r x-1)^2
    ring
  have hs : (∫ x, (r x-1)^2 ∂law p) = 2-2*(∫ x, r x ∂law p) := by
    have he (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [he]
    have h := integral_add (hi₂.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x, r x^2-2*r x+1 ∂law p) = _ at h
    rw [h]
    change (∫ x, r x^2-2*r x ∂law p)+(∫ _ : ℝ, (1:ℝ) ∂law p) = _
    have h' := integral_sub hi₂ (hi.const_mul 2)
    change (∫ x, r x^2-2*r x ∂law p) = _ at h'
    rw [h']
    simp only [integral_const,probReal_univ,one_smul]
    rw [show (∫ x, 2*r x ∂law p) = 2*∫ x, r x ∂law p from integral_const_mul _ _]
    change (∫ x, (ratio p q x)^2 ∂law p)-_+1 = _
    rw [hn]
    ring
  have hpos : 0 < ∫ x, (r x-1)^2 ∂law p := by
    apply lt_of_le_of_ne' (integral_nonneg fun x ↦ sq_nonneg _)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun x ↦ sq_nonneg (r x-1)) hsq).mp hz
    have he : (fun x ↦ ratio p q x) =ᵐ[law p] fun _ ↦ 1 := by
      filter_upwards [hae] with x hx
      change (r x-1)^2=0 at hx
      nlinarith
    have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
    apply hne
    apply (quantile_identifiable hp hq _).symm
    filter_upwards [hac.ae_eq he] with x hx
    have hh := ratio_sq hp hq x
    rw [show ratio p q x=1 from hx,one_pow] at hh
    field_simp [(truth_density_pos hp x).ne'] at hh
    linarith
  rw [hs] at hpos
  linarith

noncomputable def rootUpper (p : V) (x : ℝ) (q : V) := logDensity x p+2*(ratio p q x-1)

theorem rootUpper_dom {p q : V} (hp : p∈domain) (hq : q∈compactDomain) (x : ℝ) :
    logE x q≤(rootUpper p x q:EReal) := by
  by_cases h : density x q=0
  · simp [logE,h]
  · rw [logE,if_neg h,EReal.coe_le_coe_iff,rootUpper,logDensity_eq hp]
    have hpos := lt_of_le_of_ne (density_nonneg_wide hq.1 x) (Ne.symm h)
    have hr : ratio p q x=exp ((log (density x q)-log (density x p))/2) := by
      rw [ratio,sqrt_eq_rpow,rpow_def_of_pos (div_pos hpos (truth_density_pos hp x)),
        log_div hpos.ne' (truth_density_pos hp x).ne']
      congr 1
      ring
    rw [hr]
    have hh := add_one_le_exp ((log (density x q)-log (density x p))/2)
    linarith

theorem compact_radial {M H : ℝ} (hM : 0≤M) (hH : 0≤H) {q : V}
    (hq : q∈fitDomain) (hm : |q 0|≤M) (hs : |log (q 1)|≤H) (x : ℝ) :
    density x q≤(513*exp H*(2*(1+M^2+exp H^2)))/(1+x^2) := by
  let z := (x-q 0)/q 1
  let K := 2*(1+M^2+exp H^2)
  have hS : q 1≤exp H := by rw [← exp_log hq.1]; exact exp_le_exp.mpr (abs_le.mp hs).2
  have hL : exp (-H)≤q 1 := by rw [← exp_log hq.1]; exact exp_le_exp.mpr (abs_le.mp hs).1
  have h1 : x=q 0+q 1*z := by dsimp [z]; field_simp [hq.1.ne']; ring
  have h0 := pow_le_pow_left₀ (abs_nonneg _) hm 2
  rw [sq_abs] at h0
  have h2 := pow_le_pow_left₀ hq.1.le hS 2
  have h3 : 1+x^2≤K*(1+z^2) := by
    rw [h1]
    dsimp [K]
    nlinarith only [sq_nonneg (q 0-q 1*z),h0,h2,
      mul_nonneg (sub_nonneg.mpr h2) (sq_nonneg z),
      sq_nonneg z,sq_nonneg M,sq_nonneg (exp H),
      mul_nonneg (sq_nonneg M) (sq_nonneg z)]
  have hi : 1/q 1≤exp H := by
    have hh := inv_anti₀ (exp_pos (-H)) hL
    rw [exp_neg,inv_inv] at hh
    simpa [one_div] using hh
  calc
    _ ≤ 513/(q 1*(1+z^2)) := density_radial hq x
    _ = 513*(1/q 1)/(1+z^2) := by rw [mul_one_div,div_div]
    _ ≤ 513*exp H/(1+z^2) := by gcongr
    _ ≤ 513*exp H*K/(1+x^2) := by
      apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
      nlinarith only [mul_le_mul_of_nonneg_left h3 (show 0≤513*exp H by positivity)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_exclusion_with_envelope {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {A K : Set V} (hA : IsCompact A) (hAK : A⊆K) (hpA : p∉A)
    (hK : K⊆compactDomain) (g : ℝ→ℝ) (hgi : Integrable g (law p))
    (hu : ∀ q∈K, ∀ x,ratio p q x≤g x) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE) A δ := by
  letI := probability hp
  have hpC : p∈compactDomain := ⟨fit_wide (truth_fit hp),hp.2.2.le.trans (by norm_num)⟩
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable hp hpC) (ratio_integrable hp hpC)
    (fun q hq ↦ ratio_measurable hp (hK hq)) (fun q hq ↦ ratio_integrable hp (hK hq))
    (fun x ↦ (ratio_continuousOn hp x).mono hK)
    (fun q hq ↦ ⟨univ,g,isOpen_univ,mem_univ _,
      hgi,ae_of_all _ fun x u hu' ↦ hu u hu'.1 x⟩)
    (by intro q hq hn; simpa only [ratio_truth hp,integral_const,probReal_univ,one_smul] using ratio_strict hp (hK hq) hn)
  have hF : Excludes P (fun n w q ↦ empiricalMean sample (fun x ↦ logDensity x p) n w -
        empiricalMean sample (fun x ↦ rootUpper p x q) n w) A (2*δ) := by
    obtain ⟨G,hG,hE⟩ := hE
    refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
    have h := hE n w hw q hq
    have he : empiricalMean sample (fun x ↦ rootUpper p x q) n w =
        empiricalMean sample (fun x ↦ logDensity x p) n w +
        2*(empiricalMean sample (ratio p q) n w - empiricalMean sample (ratio p p) n w) := by
      simp only [empiricalMean,rootUpper,smul_eq_mul,Finset.sum_add_distrib,← Finset.mul_sum,
        Finset.sum_sub_distrib,ratio_truth hp]
      ring
    change 2*δ < empiricalMean sample (fun x ↦ logDensity x p) n w -
      empiricalMean sample (fun x ↦ rootUpper p x q) n w
    rw [he]
    unfold meanGap at h
    linarith
  exact ⟨min (2*δ) (1/2),lt_min (by positivity) (by norm_num),
    hF.extended_of_dom sample (ae_of_all _ fun x q hq ↦ rootUpper_dom hp (hK (hAK hq)) x)⟩

theorem compact_exclusion {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {A K : Set V} (hA : IsCompact A) (hAK : A⊆K) (hpA : p∉A)
    (hK : K⊆compactDomain) (hfit : K⊆fitDomain) {M H : ℝ} (hM : 0≤M) (hH : 0≤H)
    (hbox : ∀ q∈K, |q 0|≤M ∧ |log (q 1)|≤H) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE) A δ := by
  letI := probability hp
  let C := 513*exp H*(2*(1+M^2+exp H^2))
  let g (x : ℝ) := C*(1+x^2)^(-1:ℝ)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a:=1) (b:=0) (by norm_num)).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [withDensity_integrable_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(truth_density_pos hp x).ne']
  have hpC : p∈compactDomain := ⟨fit_wide (truth_fit hp),hp.2.2.le.trans (by norm_num)⟩
  have hu : ∀ q∈K, ∀ x, ratio p q x≤1+g x/density x p := by
    intro q hq x
    have hd := compact_radial hM hH (hfit hq) (hbox q hq).1 (hbox q hq).2 x
    have hh : density x q≤g x := by simpa [g,C,rpow_neg_one,div_eq_mul_inv] using hd
    have hb := div_le_div_of_nonneg_right hh (truth_density_pos hp x).le
    rw [← ratio_sq hp (hK hq)] at hb
    nlinarith [sq_nonneg (ratio p q x-1)]
  exact compact_exclusion_with_envelope hp sample hA hAK hpA hK _ ((integrable_const 1).add hratio) hu

theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE)
      (fitDomain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hN⟩ := nuisance_excludes hp sample
  have hP := positive_shape_excludes hp sample (ε:=1/2) (by norm_num) M H
  let K : Set V := {q | |q 0|≤M ∧ exp (-H)≤q 1 ∧ q 1≤exp H ∧ -1≤q 2 ∧ q 2≤1/2}
  have hK : K⊆compactDomain := by
    intro q hq
    exact ⟨⟨(exp_pos (-H)).trans_le hq.2.1,hq.2.2.2.2.trans (by norm_num)⟩,hq.2.2.2.2⟩
  have hcl : IsClosed K := by
    exact (isClosed_le ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).abs) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const))))
  have hcompact : IsCompact K := by
    apply (isCompact_closedBall (0:V) (M+exp H+1)).of_isClosed_subset hcl
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.1 2
    have h1 := pow_le_pow_left₀ (hK hq).1.1.le hq.2.2.1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg (q 2))
      (abs_le.mpr ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩) 2
    rw [sq_abs] at h0 h2
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity : 0≤M+exp H+1)).mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    nlinarith only [h0,h1,h2,hM,exp_pos H,mul_nonneg hM (exp_pos H).le]
  have hbox : ∀ q∈K, |q 0|≤M ∧ |log (q 1)|≤H := by
    intro q hq
    refine ⟨hq.1,abs_le.mpr ⟨?_,?_⟩⟩
    · have hh := log_le_log (exp_pos (-H)) hq.2.1
      rw [log_exp] at hh
      exact hh
    · have hh := log_le_log (hK hq).1.1 hq.2.2.1
      rw [log_exp] at hh
      exact hh
  let A := K \ Metric.ball p r
  have hA : IsCompact A := hcompact.diff Metric.isOpen_ball
  have hpA : p∉A := fun h ↦ h.2 (Metric.mem_ball_self hr)
  have hfit : K⊆fitDomain := fun q hq ↦ ⟨(hK hq).1.1,hq.2.2.2.1,(hK hq).1.2⟩
  obtain ⟨δ,hδ,hW⟩ := compact_exclusion hp sample hA diff_subset hpA hK hfit hM hH hbox
  refine ⟨min (min (1/2) (1/2)) δ,lt_min (by norm_num) hδ,((hN.union hP).union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q 0|≤M ∧ |log (q 1)|≤H
  · by_cases hl : (1/2:ℝ)≤q 2
    · exact Or.inl (Or.inr ⟨hq.1,h.1,h.2,hl⟩)
    · right
      have hS : exp (-H)≤q 1 := by rw [← exp_log hq.1.1]; exact exp_le_exp.mpr (abs_le.mp h.2).1
      have hT : q 1≤exp H := by rw [← exp_log hq.1.1]; exact exp_le_exp.mpr (abs_le.mp h.2).2
      exact ⟨⟨h.1,hS,hT,hq.1.2.1,(lt_of_not_ge hl).le⟩,hq.2⟩
  · exact Or.inl (Or.inl ⟨hq.1,h⟩)

end Asymptotics.TukeyLambdaRegular
