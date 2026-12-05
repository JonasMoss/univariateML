module
public import Asymptotics.Families.BhattNormalLogTaylor
public import Asymptotics.Families.BhattNormalConsistency
public import Asymptotics.Basic.Empirical
import all Asymptotics.Families.BhattNormalLogTaylor

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.BhattHeldNormalWidth
open Asymptotics.BhattNormalContrast Asymptotics.BhattNormalLogTaylor
open Asymptotics.Bhatt
open UnivariateML.SkewLSGaussian (phi_formula)

local notation "ν" => law (0,0,1)
noncomputable def ℓ (x a : ℝ) := fitLog x (a,0,1)

theorem contrast_eq {a : ℝ} (ha : 0≤a) (x : ℝ) :
    ℓ x a-ℓ x 0=BhattNormalLogTaylor.H x a := by
  have hp := fitDensity_pos (show (a,(0:ℝ),1)∈fitDomain from ⟨ha,one_pos⟩) x
  have h0 := fitDensity_pos (show ((0:ℝ),(0:ℝ),1)∈fitDomain from ⟨le_rfl,one_pos⟩) x
  unfold ℓ fitLog BhattNormalLogTaylor.H
  rw [←log_div hp.ne' h0.ne',normal_ratio_integral ha one_pos]
  simp [BhattNormalContrast.average,kernel]

theorem quartic_eq (x : ℝ) : quartic x=(-x^4-4*x^2+2)/180 := by unfold quartic;ring

theorem quartic_moments :
    Integrable quartic ν ∧ (∫ x,quartic x ∂ν)= -1/36 := by
  rw [standard_normal_law]
  have h2 := Face.StudentT.gaussian_power_integrable 2
  have h4 := Face.StudentT.gaussian_power_integrable 4
  obtain ⟨m2,m4,_,_⟩ := Face.StudentT.gaussian_even_moments
  have he : quartic=fun x : ℝ ↦ (-x^4-4*x^2+2)/180 := funext quartic_eq
  rw [he]
  have hi : Integrable (fun x : ℝ ↦ -x^4-4*x^2) (gaussianReal 0 1) :=
    h4.neg.sub (h2.const_mul 4)
  have hj : Integrable (fun x : ℝ ↦ -x^4) (gaussianReal 0 1) := h4.neg
  have hk : Integrable (fun x : ℝ ↦ 4*x^2) (gaussianReal 0 1) := h2.const_mul 4
  refine ⟨(hi.add (integrable_const _)).div_const _,?_⟩
  rw [integral_div,integral_add hi (integrable_const _),integral_sub hj hk,
    integral_neg,integral_const_mul,m4,m2,integral_const]
  norm_num

noncomputable def envelope (x : ℝ) := 500*(B x)^5

theorem envelope_integrable : Integrable envelope ν := by
  rw [standard_normal_law]
  have hi := ((Face.StudentT.gaussian_power_integrable 6).add (integrable_const (1:ℝ))).const_mul 16000
  apply hi.mono' (show AEStronglyMeasurable envelope _ from (show Measurable envelope by unfold envelope B;fun_prop).aestronglyMeasurable)
  filter_upwards [] with x
  have hB : 0<B x := B_pos x
  rw [Real.norm_of_nonneg (show 0≤envelope x by unfold envelope; positivity)]
  unfold envelope
  by_cases hx : |x|≤1
  · have he : B x≤2 := by unfold B;linarith
    have hh := pow_le_pow_left₀ hB.le he 5
    have hx6 : 0≤x^6 := by positivity
    change 500*(B x)^5≤16000*(x^6+1)
    norm_num at hh
    linarith
  · have hx1 : 1≤|x| := le_of_not_ge hx
    have he : B x≤2*|x| := by unfold B;linarith
    have hh := pow_le_pow_left₀ hB.le he 5
    rw [mul_pow] at hh
    have h56 := pow_le_pow_right₀ hx1 (show 5≤6 by decide)
    have he6 : |x|^6=x^6 := by rw [←abs_pow,abs_of_nonneg (by positivity)]
    rw [he6] at h56
    change 500*(B x)^5≤16000*(x^6+1)
    norm_num at hh
    linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem width_consistent (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s ℓ (Ici 0) m) : Consistent P m.estimate 0 := by
  let f : ℝ→Param := fun a ↦ (a,0,1)
  have hf : Isometry f := Isometry.of_dist_eq fun a b ↦ by simp [f]
  have htruth : f 0∈fitDomain := ⟨le_rfl,one_pos⟩
  have hdomain : f ⁻¹' fitDomain=Ici 0 := by ext a; simp [f,fitDomain]
  refine Held.consistent_of_excludes (L:=fitLog) s hf htruth (K:=fitDomain) ?_ ?_ m ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes htruth s hε
  · rw [hdomain]
    exact hm

noncomputable def S (s : IIDSample P ν) := normalizedScore s widthSqScore
noncomputable def C (s : IIDSample P ν) := empiricalMean s quartic
noncomputable def E (s : IIDSample P ν) := empiricalMean s envelope

theorem empirical_limits (s : IIDSample P ν) :
    TendstoInMeasure P (C s) atTop (fun _ ↦ -1/36) ∧
    TendstoInMeasure P (E s) atTop (fun _ ↦ ∫ x,envelope x ∂ν) := by
  have hq : Measurable quartic := by unfold quartic;fun_prop
  have he : Measurable envelope := by unfold envelope B;fun_prop
  obtain ⟨hi,hm⟩ := quartic_moments
  have hc := s.empiricalMean_tendsto_ae hq hi
  rw [hm] at hc
  refine ⟨?_,?_⟩
  · apply tendstoInMeasure_of_tendsto_ae _ hc
    intro n
    unfold empiricalMean
    exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ hq.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)).aestronglyMeasurable
  · apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae he envelope_integrable)
    intro n
    unfold empiricalMean
    exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ he.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)).aestronglyMeasurable

noncomputable def W (n : ℕ) (a : ℝ) := sqrt (n:ℝ)*a^2
noncomputable def criterion (s : IIDSample P ν) (n : ℕ) (w : Ω) (a : ℝ) :=
  sampleLogLikelihood s ℓ n w a-sampleLogLikelihood s ℓ n w 0

theorem criterion_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a : ℝ} (ha : a∈Icc (0:ℝ) 1) :
    |criterion s n w a-(W n a*S s n w+(W n a)^2*C s n w)|≤
      a*(W n a)^2*E s n w := by
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs := sqrt_pos.mpr hn0
  have hsq := sq_sqrt hn0.le
  have he : criterion s n w a=∑ i ∈ Finset.range n, BhattNormalLogTaylor.H (s.obs i w) a := by
    unfold criterion sampleLogLikelihood
    rw [←Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    exact contrast_eq ha.1 _
  rw [he]
  unfold W S C E normalizedScore empiricalMean
  simp only [smul_eq_mul,mul_pow]
  rw [hsq]
  have hh : sqrt (n:ℝ)*a^2*((sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n,widthSqScore (s.obs i w))=
        a^2*∑ i∈Finset.range n,widthSqScore (s.obs i w) := by field_simp [hs.ne']
  rw [hh,show (n:ℝ)*(a^2)^2*((n:ℝ)⁻¹*∑ i ∈ Finset.range n,quartic (s.obs i w))=
      a^4*∑ i∈Finset.range n,quartic (s.obs i w) by field_simp [hn0.ne'] <;> ring,
      show a*((n:ℝ)*(a^2)^2)*((n:ℝ)⁻¹*∑ i ∈ Finset.range n,envelope (s.obs i w))=
      a^5*∑ i∈Finset.range n,envelope (s.obs i w) by field_simp [hn0.ne'] <;> ring]
  rw [Finset.mul_sum,Finset.mul_sum,←Finset.sum_add_distrib,←Finset.sum_sub_distrib,Finset.mul_sum]
  refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
  have h := log_taylor_bound (z:=s.obs i w) ha
  unfold envelope
  convert h using 1 <;> ring_nf

noncomputable def proj (s : ℝ) := max 0 (18*s)
noncomputable def Q (s w : ℝ) := w*s-w^2/36
noncomputable def trial (n : ℕ) (s : ℝ) := sqrt (proj s/sqrt (n:ℝ))

theorem projection_gap (s w : ℝ) (hw : 0≤w) :
    (w-proj s)^2/36≤Q s (proj s)-Q s w := by
  unfold proj Q
  rcases le_or_gt s 0 with h|h
  · rw [max_eq_left (by linarith)]
    nlinarith [mul_nonpos_of_nonneg_of_nonpos hw h]
  · rw [max_eq_right (by linarith)]
    ring_nf
    rfl

theorem trial_nonneg (n : ℕ) (s : ℝ) : 0≤trial n s := sqrt_nonneg _

theorem trial_W {n : ℕ} (hn : 0<n) (s : ℝ) :
    W n (trial n s)=proj s := by
  unfold W trial
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0<(n:ℝ))
  rw [sq_sqrt (div_nonneg (show 0≤proj s from le_max_left _ _) hs.le)]
  field_simp [hs.ne']

theorem proj_bound {s K : ℝ} (hs : |s|≤K) (hK : 0≤K) : proj s≤18*K := by
  unfold proj
  exact max_le (by positivity) (mul_le_mul_of_nonneg_left ((le_abs_self _).trans hs) (by norm_num))

theorem trial_small {n : ℕ} (hn : 0<n) {s K δ : ℝ} (hs : |s|≤K)
    (hK : 0≤K) (hδ : 0≤δ) (hnδ : 18*K≤sqrt (n:ℝ)*δ^2) :
    trial n s≤δ := by
  have hs0 := sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0<(n:ℝ))
  unfold trial
  apply (sqrt_le_iff).mpr
  exact ⟨hδ,(div_le_iff₀ hs0).mpr ((proj_bound hs hK).trans (by simpa [mul_comm] using hnδ))⟩

/-- Deterministic MLE transfer of the valid fourth-order contrast.
The only stochastic inputs needed later are the score bound, empirical
coefficient/envelope and consistency making the fitted width small. -/
theorem projected_fit_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a δ K M : ℝ} (hδ : 0≤δ) (hδ1 : δ≤1) (hK : 0≤K) (hM : 0≤M)
    (ha : a∈Icc (0:ℝ) δ)
    (hS : |S s n w|≤K) (hC : |C s n w+1/36|≤δ) (hE : E s n w≤M)
    (hsmall : δ*(1+M)≤1/72)
    (htrial : trial n (S s n w)≤δ)
    (hmax : IsMaxOn (sampleLogLikelihood s ℓ n w) (Ici 0) a) :
    (W n a-proj (S s n w))^2≤
      36*(δ*(1+M))*((72*K)^2+(18*K)^2) := by
  let u := S s n w
  let v := W n a
  let b := trial n u
  let p := proj u
  let d := δ*(1+M)
  have hd : 0≤d := by dsimp [d]; positivity
  have hv : 0≤v := by unfold v W; positivity
  have hb : 0≤b := trial_nonneg n u
  have hp : 0≤p := le_max_left _ _
  have hpK : p≤18*K := proj_bound hS hK
  have hbW : W n b=p := trial_W hn u
  have happrox (z : ℝ) (hz : z∈Icc (0:ℝ) δ) :
      |criterion s n w z-Q u (W n z)|≤d*(W n z)^2 := by
    have h := criterion_bound s hn w ⟨hz.1,hz.2.trans hδ1⟩
    have hE' : 0≤E s n w := by
      unfold E empiricalMean
      apply smul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _))
      apply Finset.sum_nonneg
      intro i hi
      unfold envelope
      have := B_pos (s.obs i w)
      positivity
    have hC' := mul_le_mul_of_nonneg_left hC (sq_nonneg (W n z))
    have hZE := mul_le_mul hz.2 hE hE' hδ
    have hZ := mul_le_mul_of_nonneg_right hZE (sq_nonneg (W n z))
    unfold Q u
    calc
      _ = |(criterion s n w z-(W n z*S s n w+(W n z)^2*C s n w))+
          (W n z)^2*(C s n w+1/36)| := by congr 1; ring
      _ ≤ |criterion s n w z-(W n z*S s n w+(W n z)^2*C s n w)|+
          |(W n z)^2*(C s n w+1/36)| := abs_add_le _ _
      _ ≤ d*(W n z)^2 := by
        rw [show |(W n z)^2*(C s n w+1/36)|=(W n z)^2*|C s n w+1/36| by
          rw [abs_mul,abs_of_nonneg (sq_nonneg _)]]
        dsimp [d]
        nlinarith only [h,hC',hZ]
  have hA := abs_le.mp (happrox a ha)
  have hB := abs_le.mp (happrox b ⟨hb,htrial⟩)
  change -(d*v^2)≤criterion s n w a-Q u v ∧ criterion s n w a-Q u v≤d*v^2 at hA
  rw [hbW] at hB
  have hnon : 0≤criterion s n w a := sub_nonneg.mpr (hmax (show (0:ℝ)∈Ici 0 from le_rfl))
  have hfit : criterion s n w b≤criterion s n w a :=
    sub_le_sub_right (hmax (show b∈Ici 0 from hb)) _
  have hvK : v≤72*K := by
    by_cases hz : v=0
    · rw [hz]; positivity
    · have hv0 : 0<v := lt_of_le_of_ne hv (Ne.symm hz)
      have hu : u≤K := (le_abs_self _).trans hS
      have hlin := mul_le_mul_of_nonneg_left hu hv
      have hsmall' : d≤1/72 := hsmall
      have hquad := mul_le_mul_of_nonneg_right hsmall' (sq_nonneg v)
      have hv2 : v^2≤72*K*v := by
        unfold Q at hA
        nlinarith only [hA.2,hnon,hlin,hquad]
      apply (le_of_mul_le_mul_right _ hv0)
      nlinarith
  have hgap := projection_gap u v hv
  have hgap' : Q u p-Q u v≤d*(v^2+p^2) := by
    nlinarith only [hA.2,hB.1,hfit]
  have hh := hgap.trans hgap'
  have hv2 := pow_le_pow_left₀ hv hvK 2
  have hp2 := pow_le_pow_left₀ hp hpK 2
  have hsum := mul_le_mul_of_nonneg_left (add_le_add hv2 hp2) hd
  have hfinal := hh.trans hsum
  nlinarith

theorem projected_linearization (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s ℓ (Ici 0) m) :
    TendstoInMeasure P (fun n w ↦ W n (m.estimate n w)-proj (S s n w))
      atTop (fun _ ↦ 0) := by
  have hc := width_consistent s m hm
  obtain ⟨hC,hE⟩ := empirical_limits s
  have hS := boundedInProbability_of_limit (widthSq_score_clt s)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  constructor
  · intro b hb; exact Eventually.of_forall fun n ↦ hb.trans_le bot_le
  · intro η hη
    have hη5 : 0<η/5 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨K0,hK0,hKt⟩ := hS (η/5) hη5
    let K := K0+1
    have hK : 0<K := by dsimp [K];linarith
    let μ := ∫ x,envelope x ∂ν
    let M := |μ|+1
    have hM : 0<M := by dsimp [M]; positivity
    let D := (72*K)^2+(18*K)^2
    have hD : 0<D := by dsimp [D]; positivity
    let δ := min (1/2) (min (1/(144*(1+M))) (ε^2/(72*(1+M)*D)))
    have hδ : 0<δ := by dsimp [δ]; positivity
    have hδ1 : δ≤1 := (min_le_left _ _).trans (by norm_num)
    have hsmall : δ*(1+M)≤1/72 := by
      have h := (min_le_right (1/2:ℝ) _).trans (min_le_left (1/(144*(1+M))) (ε^2/(72*(1+M)*D)))
      have hh := (le_div_iff₀ (show 0<144*(1+M) by positivity)).mp h
      change δ*(144*(1+M))≤1 at hh
      nlinarith
    have herr : 36*(δ*(1+M))*D<ε^2 := by
      have h := (min_le_right (1/2:ℝ) _).trans (min_le_right (1/(144*(1+M))) (ε^2/(72*(1+M)*D)))
      have hh := (le_div_iff₀ (show 0<72*(1+M)*D by positivity)).mp h
      change δ*(72*(1+M)*D)≤ε^2 at hh
      nlinarith [sq_pos_of_pos hε]
    have hlarge : ∀ᶠ n : ℕ in atTop,18*K≤sqrt (n:ℝ)*δ^2 := by
      exact ((Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).atTop_mul_const
        (sq_pos_of_pos hδ)).eventually (eventually_ge_atTop (18*K))
    filter_upwards [hKt,(tendstoInMeasure_iff_norm.mp hC δ hδ).eventually (Iio_mem_nhds hη5),
      (tendstoInMeasure_iff_norm.mp hE 1 one_pos).eventually (Iio_mem_nhds hη5),
      (tendstoInMeasure_iff_norm.mp hc δ hδ).eventually (Iio_mem_nhds hη5),
      hm.eventually (Iio_mem_nhds hη5),hlarge,eventually_gt_atTop (0:ℕ)] with n h1 h2 h3 h4 h5 hnδ hn
    let A := {w | K0<‖S s n w‖}
    let Bc := {w | δ≤‖C s n w-(-1/36:ℝ)‖}
    let Be := {w | 1≤‖E s n w-μ‖}
    let Ba := {w | δ≤‖m.estimate n w-(0:ℝ)‖}
    let Bm := {w | ¬(m.estimate n w∈Ici 0 ∧ IsMaxOn (sampleLogLikelihood s ℓ n w) (Ici 0) (m.estimate n w))}
    have hsub : {w | ε≤‖W n (m.estimate n w)-proj (S s n w)-(0:ℝ)‖}⊆
        A∪Bc∪Be∪Ba∪Bm := by
      intro w hw
      by_contra hbad
      simp only [mem_union,not_or] at hbad
      have hs : |S s n w|≤K := by
        have ht : ‖S s n w‖≤K0 := le_of_not_gt hbad.1.1.1.1
        rw [Real.norm_eq_abs] at ht
        exact ht.trans (by dsimp [K]; linarith)
      have hcv : |C s n w+1/36|≤δ := by
        have ht : ‖C s n w-(-1/36:ℝ)‖<δ := lt_of_not_ge hbad.1.1.1.2
        rw [Real.norm_eq_abs] at ht
        rw [show C s n w-(-1/36:ℝ)=C s n w+1/36 by ring] at ht
        exact ht.le
      have hev : E s n w≤M := by
        have ht : ‖E s n w-μ‖<1 := lt_of_not_ge hbad.1.1.2
        rw [Real.norm_eq_abs] at ht
        dsimp [M]
        linarith [(abs_lt.mp ht).2,le_abs_self μ]
      have hfit := not_not.mp hbad.2
      have hav : m.estimate n w∈Icc (0:ℝ) δ := by
        have ht : ‖m.estimate n w-(0:ℝ)‖<δ := lt_of_not_ge hbad.1.2
        rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg hfit.1] at ht
        exact ⟨hfit.1,ht.le⟩
      have ht := projected_fit_bound s hn w hδ.le hδ1 hK.le hM.le hav hs hcv hev hsmall
        (trial_small hn hs hK.le hδ.le hnδ) hfit.2
      change ε≤‖W n (m.estimate n w)-proj (S s n w)-(0:ℝ)‖ at hw
      rw [sub_zero,Real.norm_eq_abs] at hw
      have hsq := pow_le_pow_left₀ hε.le hw 2
      rw [sq_abs] at hsq
      exact (not_lt_of_ge (hsq.trans ht)) herr
    have hsum : P (A∪Bc∪Be∪Ba∪Bm)≤P A+P Bc+P Be+P Ba+P Bm := by
      calc
        _ ≤ P (A∪Bc∪Be∪Ba)+P Bm := measure_union_le _ _
        _ ≤ P (A∪Bc∪Be)+P Ba+P Bm := by gcongr;exact measure_union_le _ _
        _ ≤ P (A∪Bc)+P Be+P Ba+P Bm := by gcongr;exact measure_union_le _ _
        _ ≤ _ := by gcongr;exact measure_union_le _ _
    have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add h1 h2) h3) h4) h5
    have heq : η/5+η/5+η/5+η/5+η/5=η := by
      calc
        _ = (η/5)*5 := by ring
        _ = _ := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
    exact ((measure_mono hsub).trans hsum).trans_lt (by rwa [heq] at hh)

/-- All asymptotically maximizing sequences in the standard held
location and scale normal-member model have the projected squared-width
root-n law. No local rate or stochastic expansion is assumed. -/
theorem squared_width_fit_limit (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s ℓ (Ici 0) m) :
    TendstoInDistribution (fun n w ↦ W n (m.estimate n w))
      atTop proj (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal)) := by
  have h := (widthSq_score_clt s).continuous_comp (show Continuous proj by unfold proj;fun_prop)
  exact limit_of_sub_tendstoInMeasure h
    (fun n ↦ (show AEMeasurable (fun w ↦ W n (m.estimate n w)) P from
      ((show Continuous (W n) by unfold W;fun_prop).measurable.comp (m.measurable_estimate n)).aemeasurable))
    (projected_linearization s m hm)

/-- Transfer the projected squared-width limit back to the reported
nonnegative half-width. Any invalid estimator values on failure events
are harmless because their probabilities tend to zero. -/
theorem width_fit_limit (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability s ℓ (Ici 0) m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w)
      atTop (fun z ↦ sqrt (proj z)) (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal)) := by
  have h := (squared_width_fit_limit s m hm).continuous_comp continuous_sqrt
  have he : TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w-
      sqrt (W n (m.estimate n w))) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw hgood
    have hnon : 0≤m.estimate n w := hgood.1
    have hzero : sqrt (W n (m.estimate n w))=sqrt (sqrt (n:ℝ))*m.estimate n w := by
      unfold W
      rw [sqrt_mul (sqrt_nonneg _),sqrt_sq hnon]
    change ε≤‖sqrt (sqrt (n:ℝ))*m.estimate n w-sqrt (W n (m.estimate n w))-(0:ℝ)‖ at hw
    rw [hzero,sub_self,sub_zero,norm_zero] at hw
    exact hε.not_ge hw
  exact limit_of_sub_tendstoInMeasure h
    (fun n ↦ ((m.measurable_estimate n).const_mul _).aemeasurable) he

theorem normal_law {m s : ℝ} (hs : 0<s) :
    law (0,m,s)=gaussianReal m ((s^2).toNNReal) := by
  have hv : (s^2).toNNReal≠0 := by
    intro h
    have h' := congrArg (fun x : ℝ≥0 ↦ (x:ℝ)) h
    rw [Real.coe_toNNReal _ (sq_nonneg s),NNReal.coe_zero] at h'
    exact (sq_pos_of_pos hs).ne' h'
  rw [gaussianReal_of_var_ne_zero m hv,law]
  congr 1
  funext x
  rw [normal_member,gaussianPDF,gaussianPDFReal,phi_formula,Real.coe_toNNReal _ (sq_nonneg s)]
  have he : sqrt (2*Real.pi*s^2)=sqrt (2*Real.pi)*s := by
    rw [sqrt_mul (by positivity : 0≤2*Real.pi),sqrt_sq hs.le]
  rw [he]
  congr 1
  rw [show -(((x-m)/s)^2/2)=-(x-m)^2/(2*s^2) by ring]
  rw [mul_comm (sqrt (2*Real.pi)) s]
  field_simp [hs.ne',(sqrt_pos.mpr (by positivity : 0<2*Real.pi)).ne']

theorem standardize_law {m s : ℝ} (hs : 0<s) :
    (law (0,m,s)).map (fun x ↦ (x-m)/s)=ν := by
  rw [normal_law hs,standard_normal_law]
  have he : (fun x : ℝ ↦ (x-m)/s)=(fun x : ℝ ↦ x/s) ∘ (fun x : ℝ ↦ x-m) := rfl
  rw [he,←Measure.map_map (by fun_prop) (by fun_prop),
    gaussianReal_map_sub_const,gaussianReal_map_div_const,sub_self,zero_div]
  congr 1
  have h : NNReal.mk (s^2) (sq_nonneg s)=(s^2).toNNReal := by
    apply NNReal.eq
    rw [Real.coe_toNNReal _ (sq_nonneg s)]
    rfl
  rw [h,div_self (by intro hz; have hz' := congrArg (fun x : ℝ≥0 ↦ (x:ℝ)) hz; rw [Real.coe_toNNReal _ (sq_nonneg s),NNReal.coe_zero] at hz'; exact (sq_pos_of_pos hs).ne' hz')]

theorem standardize_log {m s a : ℝ} (hs : 0<s) (ha : 0≤a) (x : ℝ) :
    fitLog x (a,m,s)=ℓ ((x-m)/s) (a/s)-log s := by
  have hp : (a,m,s)∈fitDomain := ⟨ha,hs⟩
  have hq : (a/s,(0:ℝ),1)∈fitDomain := ⟨div_nonneg ha hs.le,one_pos⟩
  have he : fitDensity x (a,m,s)=fitDensity ((x-m)/s) (a/s,0,1)/s := by
    rw [fitDensity_average hp,fitDensity_average hq]
    simp only [sub_zero,div_one,mul_one]
    have h (u : ℝ) : (x-m+a*u)/s=(x-m)/s+a/s*u := by ring
    simp_rw [h]
    ring
  unfold ℓ fitLog
  rw [he,log_div (fitDensity_pos hq _).ne' hs.ne']

noncomputable def standardSample {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s))) :
    IIDSample P ν where
  obs i w := (sample.obs i w-m)/s
  independent := sample.independent.comp (fun _ x ↦ (x-m)/s) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x : ℝ ↦ (x-m)/s) ν (law (0,m,s)) from
    ⟨by fun_prop,standardize_law hs⟩).comp (sample.law i)

noncomputable def standardEstimator (s : ℝ) (m : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ m.estimate n w/s,fun n ↦ (m.measurable_estimate n).div_const _⟩

theorem standard_maximizes {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (a : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ fitLog x (t,m,s)) (Ici 0) a) :
    MaximizesInProbability (standardSample hs sample) ℓ (Ici 0) (standardEstimator s a) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hw hgood
  apply hw
  have ha : 0≤a.estimate n w := hgood.1
  refine ⟨div_nonneg ha hs.le,?_⟩
  intro b hb
  have h := hgood.2 (show s*b∈Ici 0 from mul_nonneg hs.le hb)
  change sampleLogLikelihood sample (fun x t ↦ fitLog x (t,m,s)) n w (s*b) ≤
    sampleLogLikelihood sample (fun x t ↦ fitLog x (t,m,s)) n w (a.estimate n w) at h
  change sampleLogLikelihood (standardSample hs sample) ℓ n w b ≤
    sampleLogLikelihood (standardSample hs sample) ℓ n w (a.estimate n w/s)
  have hf (t : ℝ) (ht : 0≤t) :
      sampleLogLikelihood sample (fun x z ↦ fitLog x (z,m,s)) n w t =
      sampleLogLikelihood (standardSample hs sample) ℓ n w (t/s)-
        ∑ _ ∈ Finset.range n, log s := by
    unfold sampleLogLikelihood
    rw [←Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    exact standardize_log hs ht _
  rw [hf (s*b) (mul_nonneg hs.le hb),hf _ ha,
    show s*b/s=b by field_simp] at h
  exact (sub_le_sub_iff_right _).mp h

/-- Held location and scale, normal member: physical reported width
has the quartic-root rate with the projected Gaussian law. -/
theorem reported_width_fit_limit {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (a : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ fitLog x (t,m,s)) (Ici 0) a) :
    Consistent P a.estimate 0 ∧
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (sqrt (n:ℝ))*a.estimate n w)
      atTop (fun z ↦ s*sqrt (proj z)) (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal)) := by
  let b := standardEstimator s a
  let sample' := standardSample hs sample
  have hmax := standard_maximizes hs sample a hm
  have hc := width_consistent sample' b hmax
  have h := (width_fit_limit sample' b hmax).continuous_comp (continuous_const.mul continuous_id : Continuous (fun x : ℝ ↦ s*x))
  constructor
  · rw [Consistent,tendstoInMeasure_iff_norm] at hc ⊢
    intro ε hε
    have H := hc (ε/s) (div_pos hε hs)
    apply H.congr
    intro n
    congr 1
    ext w
    simp only [sub_zero,Real.norm_eq_abs,b,standardEstimator,mem_setOf_eq,abs_div,abs_of_pos hs]
    exact div_le_div_iff_of_pos_right hs
  · apply h.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      change s*(sqrt (sqrt (n:ℝ))*(a.estimate n w/s))=_
      field_simp [hs.ne']

#print axioms contrast_eq
#print axioms quartic_eq
#print axioms quartic_moments
#print axioms envelope_integrable
#print axioms width_consistent
#print axioms empirical_limits
#print axioms criterion_bound
#print axioms projection_gap
#print axioms trial_nonneg
#print axioms trial_W
#print axioms proj_bound
#print axioms trial_small
#print axioms projected_fit_bound
#print axioms projected_linearization
#print axioms squared_width_fit_limit
#print axioms width_fit_limit
#print axioms normal_law
#print axioms standardize_law
#print axioms standardize_log
#print axioms standard_maximizes
#print axioms reported_width_fit_limit

end Asymptotics.BhattHeldNormalWidth
end
