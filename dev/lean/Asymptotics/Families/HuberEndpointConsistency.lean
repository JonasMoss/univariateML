module

public import Asymptotics.Families.HuberClosure
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HuberEndpointConsistency
open HuberRegular
open UnivariateML.Huber (rho rho_eq_piecewise)

local notation "V" => EuclideanSpace ℝ (Fin 3)

/-- Both closure ends are identifiable even against interior Huber
densities. The proof compares the quadratic core and linear tail,
not the finite-shape information. -/
theorem endpoint_identifiable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain)
    (hface : p 2=0 ∨ p 2=1) (he : ∀ x,chartLog x p=chartLog x q) : p=q := by
  have hm : p 0=q 0 := by
    by_contra h
    have ha := chart_peak hp (Ne.symm h)
    have hb := chart_peak hq h
    rw [he (q 0),he (p 0)] at ha
    linarith
  have hC (x : ℝ) : lossExt (p 2) (x*exp (-p 1))=lossExt (q 2) (x*exp (-q 1)) := by
    rw [← chart_contrast hp,← chart_contrast hq,hm,he,he]
  have hshape : p 2=q 2 := by
    rcases hface with h0|h1
    · by_cases hq0 : q 2=0
      · rw [h0,hq0]
      · exfalso
        by_cases hq1 : q 2=1
        · have ha := hC 1
          have hb := hC 2
          rw [h0,hq1] at ha hb
          simp only [lossExt,if_true,one_ne_zero,if_false,one_mul] at ha hb
          rw [abs_of_pos (exp_pos _)] at ha
          rw [abs_of_pos (mul_pos (by norm_num : (0:ℝ)<2) (exp_pos _))] at hb
          nlinarith [exp_pos (-p 1)]
        · have ht : q 2∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hq.1 (Ne.symm hq0),lt_of_le_of_ne hq.2 hq1⟩
          let c := cut (q 2)
          let b := width c
          have hc : 0<c := cut_pos ht
          have hb : 0<b := width_pos hc
          let d := c*b*exp (q 1)/3
          have hd : 0<d := by dsimp [d]; positivity
          have hCore (x : ℝ) (hx : 0<x) (hx' : x≤2*d) :
              x*exp (-p 1)=(x*exp (-q 1)/b)^2/2 := by
            have H := hC x
            have hcore : x*exp (-q 1)/b≤c := by
              have hh := mul_le_mul_of_nonneg_right hx' (exp_pos (-q 1)).le
              dsimp [d] at hh
              have hE : exp (q 1)*exp (-q 1)=1 := by rw [← exp_add,add_neg_cancel,exp_zero]
              apply (div_le_iff₀ hb).mpr
              rw [show 2*(c*b*exp (q 1)/3)*exp (-q 1) = 2*(c*b)/3 by
                calc
                  _ = 2*(c*b)*(exp (q 1)*exp (-q 1))/3 := by ring
                  _ = _ := by rw [hE]; ring] at hh
              nlinarith only [hh,mul_pos hc hb]
            rw [h0,lossExt,if_pos rfl,lossExt,if_neg hq0,if_neg hq1,
              rho_eq_piecewise hc.le,abs_of_pos (mul_pos hx (exp_pos _)),
              abs_of_pos (div_pos (mul_pos hx (exp_pos _)) hb),if_pos hcore] at H
            exact H
          have hA := hCore d hd (by linarith)
          have hB := hCore (2*d) (by positivity) le_rfl
          rw [show 2*d*exp (-q 1)/b=2*(d*exp (-q 1)/b) by ring] at hB
          nlinarith [mul_pos hd (exp_pos (-p 1))]
    · by_cases hq1 : q 2=1
      · rw [h1,hq1]
      · exfalso
        by_cases hq0 : q 2=0
        · have ha := hC 1
          have hb := hC 2
          rw [h1,hq0] at ha hb
          simp only [lossExt,if_true,one_ne_zero,if_false,one_mul] at ha hb
          rw [abs_of_pos (exp_pos _)] at ha
          rw [abs_of_pos (mul_pos (by norm_num : (0:ℝ)<2) (exp_pos _))] at hb
          nlinarith [exp_pos (-q 1)]
        · have ht : q 2∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hq.1 (Ne.symm hq0),lt_of_le_of_ne hq.2 hq1⟩
          let c := cut (q 2)
          let b := width c
          have hc : 0<c := cut_pos ht
          have hb : 0<b := width_pos hc
          let R := c*b*exp (q 1)+1
          have hR : 0<R := by dsimp [R]; positivity
          have hTail (x : ℝ) (hx : R≤x) :
              (x*exp (-p 1))^2/2=c*(x*exp (-q 1)/b-c/2) := by
            have H := hC x
            have hx' : 0<x := hR.trans_le hx
            have ht' : c<x*exp (-q 1)/b := by
              apply (lt_div_iff₀ hb).mpr
              have hh := mul_le_mul_of_nonneg_right hx (exp_pos (-q 1)).le
              dsimp [R] at hh
              have hE : exp (q 1)*exp (-q 1)=1 := by rw [← exp_add,add_neg_cancel,exp_zero]
              rw [add_mul, mul_assoc (c*b),hE,mul_one,one_mul] at hh
              linarith [exp_pos (-q 1)]
            rw [h1,lossExt,if_neg one_ne_zero,if_pos rfl,lossExt,if_neg hq0,if_neg hq1,
              rho_eq_piecewise hc.le,abs_of_pos (div_pos (mul_pos hx' (exp_pos _)) hb),
              if_neg ht'.not_ge] at H
            exact H
          have ha := hTail R le_rfl
          have hb' := hTail (R+1) (by linarith)
          have hz := hTail (R+2) (by linarith)
          have hzero : exp (-p 1)^2=0 := by linear_combination hz-2*hb'+ha
          exact (pow_ne_zero _ (exp_ne_zero _)) hzero
  have hs : p 1=q 1 := by
    have h := hC 1
    rw [← hshape] at h
    rcases hface with h0|h1
    · simp only [h0,lossExt,if_pos rfl,one_mul] at h
      rw [abs_of_pos (exp_pos _),abs_of_pos (exp_pos _)] at h
      exact neg_inj.mp (exp_injective h)
    · simp only [h1,lossExt,one_ne_zero,if_false,if_true,one_mul] at h
      have hh : exp (-p 1)=exp (-q 1) := by nlinarith [exp_pos (-p 1),exp_pos (-q 1)]
      exact neg_inj.mp (exp_injective hh)
  ext i
  fin_cases i <;> assumption

noncomputable def chartLaw (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (chartDensity x p))

theorem chart_density_pos (p : V) (x : ℝ) : 0<chartDensity x p := exp_pos _

theorem chart_density_continuous {p : V} (hp : p∈chartDomain) :
    Continuous (fun x ↦ chartDensity x p) := (chartLog_continuous hp).rexp

theorem chart_density_integrable {p : V} (hp : p∈chartDomain) :
    Integrable (fun x ↦ chartDensity x p) :=
  Integrable.of_integral_ne_zero ((chartDensity_integral hp).trans_ne one_ne_zero)

theorem chart_probability {p : V} (hp : p∈chartDomain) : IsProbabilityMeasure (chartLaw p) := by
  constructor
  rw [chartLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (chart_density_integrable hp)
      (ae_of_all _ fun x ↦ (chart_density_pos p x).le),chartDensity_integral hp,ENNReal.ofReal_one]

theorem chart_law_null_iff {p : V} (hp : p∈chartDomain) (S : Set ℝ) :
    chartLaw p S=0 ↔ volume S=0 := by
  rw [chartLaw,withDensity_apply_eq_zero (chart_density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (chartDensity x p)≠0}=univ := by
    ext x
    simp [chart_density_pos]
  rw [he,univ_inter]

theorem chart_integrable_iff {p : V} (hp : p∈chartDomain) (f : ℝ→ℝ) :
    Integrable f (chartLaw p) ↔ Integrable (fun x ↦ chartDensity x p*f x) := by
  rw [chartLaw,integrable_withDensity_iff_integrable_smul' (chart_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (chart_density_pos p _).le,smul_eq_mul]

theorem chart_envelope {p : V} (hp : p∈chartDomain) :
    ∃ C a : ℝ,0<C ∧ 0<a ∧ ∀ x,chartDensity x p≤C*exp (-a*|x|) := by
  obtain ⟨C,a,hC,ha,h⟩ := chart_exp_envelope (K:={p}) isCompact_singleton (by simpa using hp)
  exact ⟨C,a,hC,ha,fun x ↦ h x p (mem_singleton _)⟩

theorem chart_moment {p : V} (hp : p∈chartDomain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x|^k) (chartLaw p) := by
  obtain ⟨C,a,hC,ha,h⟩ := chart_envelope hp
  rw [chart_integrable_iff hp]
  apply ((Asymptotics.Burr.integrable_abs_pow_exp k ha).const_mul C).mono'
  · exact ((chart_density_continuous hp).mul (continuous_abs.pow k)).aestronglyMeasurable
  · filter_upwards [] with x
    rw [Real.norm_of_nonneg (by positivity [chart_density_pos p x])]
    have hh := mul_le_mul_of_nonneg_right (h x) (pow_nonneg (abs_nonneg x) k)
    linarith only [hh,show chartDensity x p*|x|^k=chartDensity x p*|x|^k from rfl,
      show C*(|x|^k*exp (-a*|x|))=(C*exp (-a*|x|))*|x|^k by ring]

theorem endpoint_log_integrable {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1) :
    Integrable (fun x ↦ chartLog x p) (chartLaw p) := by
  letI := chart_probability hp
  let c := |p 1+log (normExt (p 2))|
  let b := exp (-p 1)
  have h2 : Integrable (fun x : ℝ ↦ |x|^2) (chartLaw p) := chart_moment hp 2
  have h1 : Integrable (fun x : ℝ ↦ |x|) (chartLaw p) := by simpa using chart_moment hp 1
  rcases hface with h0|h1'
  · apply ((integrable_const (c+b*|p 0|)).add (h1.const_mul b)).mono'
      (chartLog_continuous hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := abs_sub x (p 0)
    rw [Real.norm_eq_abs,chartLog,h0,lossExt,if_pos rfl,abs_mul,abs_of_pos (exp_pos _)]
    have h := abs_sub (-p 1-log (normExt 0)) (|x-p 0| *exp (-p 1))
    rw [abs_of_nonneg (mul_nonneg (abs_nonneg _) (exp_pos _).le),
      show -p 1-log (normExt 0)=-(p 1+log (normExt 0)) by ring,abs_neg] at h
    rw [show -(p 1+log (normExt 0))= -p 1-log (normExt 0) by ring] at h
    dsimp [c,b]
    rw [h0]
    nlinarith [mul_le_mul_of_nonneg_right hh (exp_pos (-p 1)).le]
  · apply ((integrable_const (c+b^2*|p 0|^2)).add (h2.const_mul (b^2))).mono'
      (chartLog_continuous hp).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_eq_abs,chartLog,h1',lossExt,if_neg one_ne_zero,if_pos rfl]
    have h := abs_sub (-p 1-log (normExt 1)) (((x-p 0)*exp (-p 1))^2/2)
    rw [abs_of_nonneg (by positivity : 0≤((x-p 0)*exp (-p 1))^2/2),
      show -p 1-log (normExt 1)=-(p 1+log (normExt 1)) by ring,abs_neg] at h
    rw [show -(p 1+log (normExt 1))= -p 1-log (normExt 1) by ring] at h
    dsimp [c,b]
    rw [h1']
    have hsq : (x-p 0)^2≤2*(|x|^2+|p 0|^2) := by
      rw [sq_abs,sq_abs]
      nlinarith [sq_nonneg (x+p 0)]
    have hh := mul_le_mul_of_nonneg_right hsq (show 0≤exp (-p 1)^2 by positivity)
    nlinarith only [h,hh]

theorem chart_interval_bound {p : V} (hp : p∈chartDomain) {C : ℝ}
    (hC : ∀ x,chartDensity x p≤C) (m d : ℝ) (hd : 0<d) :
    (chartLaw p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (chart_density_integrable hp).restrict (s:=S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ chartDensity x p := ae_of_all _ fun x ↦ (chart_density_pos p x).le
  change (chartLaw p S).toReal≤_
  rw [chartLaw,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

open BetaPrimeCommon (rootRatio)

theorem end_ratio_sq (x : ℝ) {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    (rootRatio chartLog p q x)^2=chartDensity x q/chartDensity x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x p)/2)=
    chartLog x q-chartLog x p by ring,exp_sub]
  rfl

theorem end_ratio_sq_integrable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Integrable (fun x ↦ (rootRatio chartLog p q x)^2) (chartLaw p) := by
  rw [chart_integrable_iff hp]
  apply (Integrable.of_integral_ne_zero ((chartDensity_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [end_ratio_sq x hp hq]
  field_simp [(chart_density_pos p x).ne']

theorem end_ratio_sq_mean {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    (∫ x,(rootRatio chartLog p q x)^2 ∂chartLaw p)=1 := by
  rw [chartLaw,integral_withDensity_eq_integral_toReal_smul (chart_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (chart_density_pos p _).le,smul_eq_mul,end_ratio_sq _ hp hq]
  have he (x : ℝ) : chartDensity x p*(chartDensity x q/chartDensity x p)=chartDensity x q := by
    field_simp [(chart_density_pos p x).ne']
  simp_rw [he]
  exact chartDensity_integral hq

theorem end_ratio_measurable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Measurable (rootRatio chartLog p q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (hp))).div_const 2).rexp.measurable

theorem end_ratio_integrable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Integrable (rootRatio chartLog p q) (chartLaw p) := by
  letI := chart_probability hp
  apply ((integrable_const 1).add (end_ratio_sq_integrable hp hq)).mono' (end_ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog p q x‖≤1+(rootRatio chartLog p q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog p q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog p q x-1)]

theorem end_ratio_strict {p q : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1) (hq : q∈chartDomain) (hne : q≠p) :
    (∫ x,rootRatio chartLog p q x ∂chartLaw p)<1 := by
  letI := chart_probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (end_ratio_integrable hp hq)
    (end_ratio_sq_integrable hp hq) (end_ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ chartLaw p := fun A hA ↦ (chart_law_null_iff hp A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ:=volume) (chartLog_continuous (hp))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  exact (endpoint_identifiable hp hq hface (fun x ↦ (congrFun hEq x).symm)).symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 800000 in
theorem end_compact_chart_excludes {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1) (sample : IIDSample P (chartLaw p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆chartDomain) (hpA : p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog p) A δ := by
  letI := chart_probability hp
  obtain ⟨C,a,hC,ha,hD⟩ := chart_exp_envelope hK hKD
  let g (x : ℝ) := C*exp (-a*|x|)
  have hgi : Integrable g := by simpa [g] using (Asymptotics.Burr.integrable_abs_pow_exp 0 ha).const_mul C
  have hratio : Integrable (fun x ↦ g x/chartDensity x p) (chartLaw p) := by
    rw [chart_integrable_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(chart_density_pos p x).ne']
  let R (x : ℝ) (q : V) := rootRatio chartLog p q x
  have htruth (x : ℝ) : R x p=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (end_ratio_measurable hp (hp)) (end_ratio_integrable hp (hp))
    (fun q hq ↦ end_ratio_measurable hp (hKD hq)) (fun q hq ↦ end_ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/chartDensity x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (chart_density_pos p x).le
      rw [← end_ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog p u x-1)])
    (fun q hq hn ↦ by
      have h := end_ratio_strict hp hface (hKD hq) hn
      change (∫ x,R x q ∂chartLaw p)<∫ x,R x p ∂chartLaw p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) p)
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) p) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) p)/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0≤(n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]

theorem end_nuisance_excludes {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1)
    (sample : IIDSample P (chartLaw p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap sample chartLog p)
      (chartDomain \ {q | |q 0|≤M ∧ |q 1|≤H}) 1 := by
  letI := chart_probability hp
  obtain ⟨B,hB⟩ := chart_log_upper
  obtain ⟨C,a,hC,ha,hD⟩ := chart_envelope hp
  have hpeak (x : ℝ) : chartDensity x p≤C :=
    (hD x).trans (mul_le_of_le_one_right hC.le (exp_le_one_iff.mpr (by nlinarith [mul_nonneg ha.le (abs_nonneg x)])))
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=chartLaw p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (chart_interval_bound hp hpeak) (u:=7/8) (by norm_num)
  exact StudentNuisance.nuisance_exclusion sample chartLog p chartDomain id
    (chartLog_continuous hp).measurable (endpoint_log_integrable hp hface)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using hB x q hq)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)

/-- Uniform exclusion of every chart parameter outside a fixed
neighborhood of either closure endpoint. -/
theorem endpoint_excludes {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1)
    (sample : IIDSample P (chartLaw p)) {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample chartLog p) (chartDomain\Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := end_nuisance_excludes hp hface sample
  let R := sqrt (M^2+H^2+1)
  let K : Set V := chartDomain ∩ Metric.closedBall 0 R
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left (StudentSmallDf.closedDomain_closed 1)
  have hKD : K⊆chartDomain := inter_subset_left
  let A := K ∩ {q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh : r≤dist p p := h.2
    simpa [not_le.mpr hr] using hh
  obtain ⟨δ,hδ,hsep⟩ := end_compact_chart_excludes hp hface sample hK hA inter_subset_left hKD hpA
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q 0|≤M ∧ |q 1|≤H
  · apply Or.inr
    have hnorm : ‖q‖≤R := by
      apply (Real.le_sqrt (norm_nonneg _) (by positivity)).mpr
      rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
      have h0 := pow_le_pow_left₀ (abs_nonneg _) h.1 2
      have h1 := pow_le_pow_left₀ (abs_nonneg _) h.2 2
      have h2 := pow_le_pow_left₀ hq.1.1 hq.1.2 2
      simp only [sq_abs] at h0 h1
      nlinarith
    exact ⟨⟨hq.1,by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm⟩,
      show r≤dist q p from le_of_not_gt hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

/-- Global MLE consistency at the two Huber closure ends in effective
location, log-scale and compact cutoff coordinates. -/
theorem endpoint_consistent {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1)
    (sample : IIDSample P (chartLaw p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample chartLog chartDomain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=chartDomain) (C:=meanGap sample chartLog p)
    (domain:=chartDomain) (truth:=p) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := endpoint_excludes hp hface sample hε
    refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
    intro q hq
    exact ⟨hq.1,fun hh ↦ (not_lt_of_ge hq.2) (Metric.mem_ball.mp hh)⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 hp) (by positivity))⟩

end Asymptotics.HuberEndpointConsistency
end
