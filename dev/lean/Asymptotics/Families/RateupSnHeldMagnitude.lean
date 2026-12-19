module

public import Asymptotics.Families.SkewNormalHeldScaleRate
public import Asymptotics.Inference.Variance
import all Asymptotics.Singular.SkewNormalExpectation
import all Asymptotics.Singular.SkewNormalMoments
import all Asymptotics.Singular.SkewNormalLimit

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.RateupSnHeldMagnitude
open Singular.SkewNormal SkewNormalHeldScaleRate Chaining
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

theorem held_scale_le_one {p : V} (hp : p∈heldDomain 1) : p 1≤1 := by
  have he : p 1*sqrt (1+(tOfGamma (p 2))^2)=1 := hp.2
  have hs : 1≤sqrt (1+(tOfGamma (p 2))^2) := by
    calc
      1 = sqrt 1 := sqrt_one.symm
      _ ≤ _ := sqrt_le_sqrt (le_add_of_nonneg_right (sq_nonneg _))
  have hσ : 0<p 1 := hp.1.1
  nlinarith [mul_le_mul_of_nonneg_left hs hσ.le]

theorem held_gamma_bound {p : V} (hp : p∈heldDomain 1) (hσ : 1/2≤p 1) :
    |p 2|≤k*(sqrt (8*|p 1-1|))^3 := by
  let t := tOfGamma (p 2)
  have he : p 1*sqrt (1+t^2)=1 := hp.2
  have he2 := congrArg (fun x : ℝ ↦ x^2) he
  rw [mul_pow,sq_sqrt (by positivity),one_pow] at he2
  have hs : p 1≤1 := held_scale_le_one hp
  have hrel : (p 1)^2*t^2=1-(p 1)^2 := by nlinarith only [he2]
  have h1 : (1/4:ℝ)*t^2≤(p 1)^2*t^2 := by
    apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
    nlinarith
  have h2 : 1-(p 1)^2≤2*|p 1-1| := by
    rw [abs_of_nonpos (sub_nonpos.mpr hs)]
    nlinarith [sq_nonneg (p 1-1)]
  have ht : |t|≤sqrt (8*|p 1-1|) := by
    rw [← sqrt_sq_eq_abs]
    exact sqrt_le_sqrt (by linarith)
  have hg : p 2=k*t^3 := by rw [← gammaOfT_tOfGamma (p 2)]; rfl
  rw [hg,abs_mul,abs_of_pos k_pos,abs_pow]
  exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) ht _) k_pos.le

/-- The leading half-space projection of the centered score. -/
noncomputable def projected (u : V) : V := WithLp.toLp 2 ![u 0,min 0 (u 1/2),0]

theorem projected_gap (u a : V) (ha : a 1≤0) :
    (a 0-u 0)^2/2+(a 1-min 0 (u 1/2))^2 ≤
      (⟪informationEquiv a,a⟫_ℝ/2-⟪u,a⟫_ℝ)-
      (⟪informationEquiv (projected u),projected u⟫_ℝ/2-⟪u,projected u⟫_ℝ)+
      u 2*a 2 := by
  rw [show ⟪informationEquiv a,a⟫_ℝ = a 0^2+2*a 1^2+a 2^2/6 by
    change ⟪(informationEquiv : V→L[ℝ] V) a,a⟫_ℝ=_
    rw [informationEquiv_operator,information_inner]]
  rw [show ⟪informationEquiv (projected u),projected u⟫_ℝ =
      (projected u 0)^2+2*(projected u 1)^2+(projected u 2)^2/6 by
    change ⟪(informationEquiv : V→L[ℝ] V) (projected u),projected u⟫_ℝ=_
    rw [informationEquiv_operator,information_inner]]
  simp only [PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply]
  simp [projected]
  rcases le_or_gt (u 1/2) 0 with h|h
  · rw [min_eq_right h]
    nlinarith [sq_nonneg (a 2)]
  · rw [min_eq_left h.le]
    have h' : 0≤u 1 := by linarith
    nlinarith [mul_nonpos_of_nonneg_of_nonpos h' ha,sq_nonneg (a 2)]

/-- Exact feasible trial with the projected regular mean and scale. -/
noncomputable def trial (n : ℕ) (u : V) : V :=
  let s := 1+min 0 (u 1/2)/sqrt (n:ℝ)
  let t := sqrt (s⁻¹^2-1)
  WithLp.toLp 2 ![u 0/sqrt (n:ℝ),s,gammaOfT t]

theorem trial_mem {n : ℕ} (_hn : 0<n) (u : V)
    (hs : sqrt c < 1+min 0 (u 1/2)/sqrt (n:ℝ)) :
    trial n u∈heldDomain 1 := by
  let s := 1+min 0 (u 1/2)/sqrt (n:ℝ)
  let t := sqrt (s⁻¹^2-1)
  have hs0 : 0<s := (sqrt_pos.2 c_pos).trans hs
  have hs1 : s≤1 := by dsimp [s]; linarith [div_nonpos_of_nonpos_of_nonneg (min_le_left (0:ℝ) (u 1/2)) (sqrt_nonneg (n:ℝ))]
  have ht2 : t^2=s⁻¹^2-1 := by
    apply sq_sqrt
    have h : 1≤s⁻¹ := (one_le_inv₀ hs0).mpr hs1
    nlinarith
  have hc : c<s^2 := by
    have h := sq_sqrt c_pos.le
    nlinarith [mul_pos (sub_pos.mpr hs) (add_pos hs0 (sqrt_pos.2 c_pos))]
  have htvalid : 0<b^2-c*t^2 := by
    rw [ht2]
    have h : c*s⁻¹^2<1 := by
      rw [inv_pow,← div_eq_mul_inv]
      exact (div_lt_one (sq_pos_of_pos hs0)).mpr hc
    unfold c at *
    nlinarith only [h]
  refine ⟨⟨hs0,?_⟩,?_⟩
  · rw [← gamma_valid_iff]; change 0<b^2-c*(tOfGamma (gammaOfT t))^2; rw [tOfGamma_gammaOfT]
    exact htvalid
  · change s*sqrt (1+(tOfGamma (gammaOfT t))^2)=1
    rw [tOfGamma_gammaOfT,ht2,show 1+(s⁻¹^2-1)=s⁻¹^2 by ring,sqrt_sq (inv_nonneg.mpr hs0.le),mul_inv_cancel₀ hs0.ne']

theorem trial_regular {n : ℕ} (hn : 0<n) (u : V) :
    (sqrt (n:ℝ) • (trial n u-truth)) 0=u 0 ∧
    (sqrt (n:ℝ) • (trial n u-truth)) 1=min 0 (u 1/2) := by
  have hn' : 0<sqrt (n:ℝ) := sqrt_pos.2 (Nat.cast_pos.mpr hn)
  simp [trial,truth,PiLp.smul_apply,PiLp.sub_apply,smul_eq_mul]
  constructor <;> field_simp

theorem scaled_gamma_bound {p : V} (hp : p∈heldDomain 1) (hσ : 1/2≤p 1)
    {N R : ℝ} (hN : 0<N) (hR : 0≤R) (h : N*|p 1-1|≤R) :
    N*|p 2|≤k*(sqrt (8*R))^3/sqrt N := by
  have hh := held_gamma_bound hp hσ
  have hs : |p 1-1|≤R/N := (le_div_iff₀ hN).mpr (by simpa [mul_comm] using h)
  have hs' := sqrt_le_sqrt (mul_le_mul_of_nonneg_left hs (by norm_num : (0:ℝ)≤8))
  have hP := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (sqrt_nonneg _) hs' 3) k_pos.le
  have hbound := mul_le_mul_of_nonneg_left (hh.trans hP) hN.le
  refine hbound.trans_eq ?_
  rw [show 8*(R/N)=(8*R)/N by ring,sqrt_div (by positivity),div_pow]
  have hNs : 0<sqrt N := sqrt_pos.2 hN
  field_simp [hNs.ne']
  rw [sq_sqrt hN.le]; ring

theorem trial_uniform {N : ℕ} (hN : 0<N) {R : ℝ} (hR : 0≤R)
    (hlarge : R/sqrt (N:ℝ)<min (1/2) (1-sqrt c))
    (u : V) (hu : ‖u‖≤R) :
    trial N u∈heldDomain 1 ∧ 1/2≤trial N u 1 ∧
      |(sqrt (N:ℝ) • (trial N u-truth)) 2|≤k*(sqrt (8*R))^3/sqrt (sqrt (N:ℝ)) := by
  have hn : 0<sqrt (N:ℝ) := sqrt_pos.2 (Nat.cast_pos.mpr hN)
  have hcoord : |u 1|≤R := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le u 1 : |u 1|≤‖u‖).trans hu
  have hmin : |min 0 (u 1/2)|≤R := by
    rcases le_or_gt (u 1/2) 0 with h|h
    · rw [min_eq_right h,abs_div]
      norm_num
      linarith
    · simp [min_eq_left h.le,hR]
  have hlo : -R≤min 0 (u 1/2) := (abs_le.mp hmin).1
  have hlow : 1-R/sqrt (N:ℝ)≤1+min 0 (u 1/2)/sqrt (N:ℝ) := by
    rw [sub_eq_add_neg,← neg_div]
    gcongr
  have hsc : sqrt c < 1+min 0 (u 1/2)/sqrt (N:ℝ) := by
    linarith [hlarge.trans_le (min_le_right _ _)]
  have hp := trial_mem hN u hsc
  have hhalf : 1/2≤trial N u 1 := by
    change 1/2≤1+min 0 (u 1/2)/sqrt (N:ℝ)
    linarith [hlarge.trans_le (min_le_left _ _)]
  have hor := (trial_regular hN u).2
  have hδ : sqrt (N:ℝ)*|trial N u 1-1|≤R := by
    change sqrt (N:ℝ)*(trial N u 1-1)=min 0 (u 1/2) at hor
    rw [← abs_of_pos hn,← abs_mul,hor]
    exact hmin
  refine ⟨hp,hhalf,?_⟩
  have h := scaled_gamma_bound hp hhalf hn hR hδ
  change |sqrt (N:ℝ)*(trial N u 2-0)|≤_
  simpa [abs_mul,abs_of_pos hn] using h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem held_competitive (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hw hf
  exact hw ⟨hf.1.1,hf.2 held_truth_mem⟩

/-- Root-n centered mean and scale agree with the half-space
projection of the ordinary Gaussian score. The third, signed-cubic
coordinate is smaller at this held-scale rate. -/
theorem held_regular_projection (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate truth n w-
      projected (normalizedScore sample score n w)) atTop (fun _ ↦ 0) := by
  let U := normalizedScore sample score
  let A := rootNError m.estimate truth
  have hfit := held_competitive sample m hm
  have hcons := competitive_consistent sample m hfit
  have hA := competitive_rootN sample m hfit
  have hclt := scoreMoments.inverse_information_clt sample
  have hu := hclt.continuous_comp (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)).continuous
  have hU : BoundedInProbability P U := by
    have he (v : V) : Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)
        (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)⁻¹ v)=v := by
      rw [← mul_apply_eq_comp,← map_mul,
        Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef one_pos).isUnit),map_one]
      rfl
    exact boundedInProbability_of_limit (hu.congr (fun n ↦ ae_of_all P fun w ↦ he _) (ae_of_all _ fun _ ↦ rfl))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let ζ := min 1 η/6
  have hζ : 0<ζ := ENNReal.div_pos (lt_min one_pos hη).ne' (by norm_num)
  obtain ⟨R₁,hR₁,hUt⟩ := hU ζ hζ
  obtain ⟨R₂,hR₂,hAt⟩ := hA ζ hζ
  let R := max 1 (max R₁ R₂)
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  have hR1 : R₁≤R := (le_max_left _ _).trans (le_max_right _ _)
  have hR2 : R₂≤R := (le_max_right _ _).trans (le_max_right _ _)
  let β := min 1 (ε^2/(100*(R+1)))
  have hβ : 0<β := lt_min one_pos (by positivity)
  have hβ1 : β≤1 := min_le_left _ _
  let δ := ε^2/(100*(1+(3*R+1)^2))
  have hδ : 0<δ := by dsimp [δ]; positivity
  let H := shellLikelihood
  obtain ⟨r₁,hr₁,hmean⟩ := H.mean_expansion δ hδ
  obtain ⟨r₂,hr₂,hr₂H,hstoch⟩ := H.toShellFields.peeling (by decide) (by decide) sample δ hδ ζ hζ
  let r := min (1/2) (min H.radius (min r₁ r₂))
  have hr : 0<r := lt_min (by norm_num) (lt_min H.radius_pos (lt_min hr₁ hr₂))
  have hrH : r≤H.radius := (min_le_right _ _).trans (min_le_left _ _)
  have hr1 : r≤r₁ := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hr2 : r≤r₂ := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  have hnear := ((tendstoInMeasure_iff_norm.mp hcons) r hr).eventually (Iio_mem_nhds hζ)
  have hcs : sqrt c<1 := by
    have hc : c<1 := by unfold c; linarith [sq_pos_of_pos b_pos]
    simpa using (sqrt_lt_sqrt c_pos.le hc)
  have hN : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hsmall : Tendsto (fun n : ℕ ↦ k*(sqrt (8*R))^3/sqrt (sqrt (n:ℝ))) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp hN)
  have htrialN : ∀ᶠ n : ℕ in atTop, R/sqrt (n:ℝ)<min (1/2) (1-sqrt c) :=
    (tendsto_const_nhds.div_atTop hN).eventually (Iio_mem_nhds (lt_min (by norm_num) (sub_pos.mpr hcs)))
  have hNclose : ∀ᶠ n : ℕ in atTop, (3*R+1)/sqrt (n:ℝ)<r :=
    (tendsto_const_nhds.div_atTop hN).eventually (Iio_mem_nhds hr)
  filter_upwards [hUt,hAt,hnear,hm.eventually (Iio_mem_nhds hζ),eventually_gt_atTop (0:ℕ),
    hsmall.eventually (Iio_mem_nhds hβ),htrialN,hNclose] with n hnU hnA hnnear hnfit hn hγ htrial hclose
  let BadU := {w | R₁<‖U n w‖}
  let BadA := {w | R₂<‖A n w‖}
  let BadC := {w | r≤‖m.estimate n w-truth‖}
  let BadF := {w | ¬ (m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))}
  let BadS := {w | ¬ ∀ h : V, ‖h‖≤r₂ → sqrt (n:ℝ)*|empiricalProcess sample (shellResidual logDensity score truth) n h w|≤δ*(1+‖sqrt (n:ℝ) • h‖^2)}
  have hsub : {w | ε≤‖(A n w-projected (U n w))-0‖}⊆ BadU∪BadA∪BadC∪BadF∪BadS := by
    intro w hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    let u := U n w
    let a := A n w
    let p := m.estimate n w
    let t := trial n u
    let v := sqrt (n:ℝ) • (t-truth)
    have hU' : ‖u‖≤R := (not_lt.mp hh.1.1.1.1).trans hR1
    have hA' : ‖a‖≤R := (not_lt.mp hh.1.1.1.2).trans hR2
    have hC : ‖p-truth‖<r := not_le.mp hh.1.1.2
    have hF : p∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) p := not_not.mp hh.1.2
    have hS := not_not.mp hh.2
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.2 (Nat.cast_pos.mpr hn)
    have hhalf : 1/2≤p 1 := by
      have hc : |p 1-1|≤‖p-truth‖ := by simpa [truth,Real.norm_eq_abs] using PiLp.norm_apply_le (p-truth) 1
      have h := hc.trans (hC.le.trans (min_le_left _ _))
      linarith [(abs_le.mp h).1]
    have hscale : sqrt (n:ℝ)*|p 1-1|≤R := by
      have H : |a 1|≤R := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le a 1 : |a 1|≤‖a‖).trans hA'
      change |sqrt (n:ℝ)*(p 1-1)|≤R at H
      simpa [abs_mul,abs_of_pos hs] using H
    have haγ : |a 2|<β := by
      have H := scaled_gamma_bound hF.1 hhalf hs hR.le hscale
      change |sqrt (n:ℝ)*(p 2-0)|<β
      simpa [abs_mul,abs_of_pos hs] using H.trans_lt hγ
    obtain ⟨ht,htHalf,hvγ⟩ := trial_uniform hn hR.le htrial u hU'
    have hvγ' : |v 2|<β := hvγ.trans_lt hγ
    have hvreg := trial_regular hn u
    have hv0 : v 0=u 0 := hvreg.1
    have hv1 : v 1=min 0 (u 1/2) := hvreg.2
    have hcoord (i : Fin 3) : |u i|≤R := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le u i : |u i|≤‖u‖).trans hU'
    have hv1' : |v 1|≤R := by
      rw [hv1]
      rcases le_or_gt (u 1/2) 0 with h|h
      · rw [min_eq_right h,abs_div]; norm_num; linarith [hcoord 1]
      · simp [min_eq_left h.le,hR.le]
    have hvnorm : ‖v‖≤3*R+1 := by
      rw [EuclideanSpace.norm_eq,Fin.sum_univ_three]
      apply sqrt_le_iff.mpr
      refine ⟨by positivity,?_⟩
      simp only [Real.norm_eq_abs,sq_abs]
      have h0 := pow_le_pow_left₀ (abs_nonneg (v 0)) (hv0 ▸ hcoord 0) 2
      have h1 := pow_le_pow_left₀ (abs_nonneg (v 1)) hv1' 2
      have h2 := pow_le_pow_left₀ (abs_nonneg (v 2)) (hvγ'.le.trans hβ1) 2
      rw [sq_abs] at h0 h1 h2
      nlinarith [sq_nonneg R]
    have htnear : ‖t-truth‖<r := by
      have h : ‖t-truth‖≤(3*R+1)/sqrt (n:ℝ) := by
        apply (le_div_iff₀ hs).mpr
        rw [mul_comm,← Real.norm_of_nonneg hs.le,← norm_smul]
        exact hvnorm
      exact h.trans_lt hclose
    have haE := H.relative_expansion sample hn w p hδ.le (hS _ (hC.le.trans hr2))
      (hmean _ (hC.le.trans hrH) (hC.trans_le hr1))
    have hvE := H.relative_expansion sample hn w t hδ.le (hS _ (htnear.le.trans hr2))
      (hmean _ (htnear.le.trans hrH) (htnear.trans_le hr1))
    let Q (x : V) := ⟪informationEquiv x,x⟫_ℝ/2-⟪u,x⟫_ℝ
    let B (x : V) := sampleLogLikelihood sample logDensity n w truth-sampleLogLikelihood sample logDensity n w x
    change |B p-Q a|≤2*δ*(1+‖a‖^2) at haE
    change |B t-Q v|≤2*δ*(1+‖v‖^2) at hvE
    have hcmp : B p≤B t := by
      have H := hF.2 ht
      change sampleLogLikelihood sample logDensity n w t≤sampleLogLikelihood sample logDensity n w p at H
      dsimp [B]; linarith
    have hgap := projected_gap u a (by change sqrt (n:ℝ)*(p 1-1)≤0; exact mul_nonpos_of_nonneg_of_nonpos hs.le (sub_nonpos.mpr (held_scale_le_one hF.1)))
    change (a 0-u 0)^2/2+(a 1-min 0 (u 1/2))^2≤Q a-Q (projected u)+u 2*a 2 at hgap
    have hQv : Q v-Q (projected u)=v 2^2/12-u 2*v 2 := by
      unfold Q
      have he (x : V) : ⟪informationEquiv x,x⟫_ℝ=x 0^2+2*x 1^2+x 2^2/6 := by
        change ⟪(informationEquiv : V→L[ℝ] V) x,x⟫_ℝ=_
        rw [informationEquiv_operator,information_inner]
      rw [he,he]
      simp [PiLp.inner_apply,Fin.sum_univ_three,projected,hv0,hv1]
      ring
    have hErrA := (abs_le.mp haE).1
    have hErrV := (abs_le.mp hvE).2
    have hδbound : 2*δ*(1+(3*R+1)^2)=ε^2/50 := by dsimp [δ]; field_simp; ring
    have hAerr : 2*δ*(1+‖a‖^2)≤ε^2/50 := by
      rw [← hδbound]
      gcongr
      exact hA'.trans (by linarith)
    have hVerr : 2*δ*(1+‖v‖^2)≤ε^2/50 := by rw [← hδbound]; gcongr
    have hβbound : β*(R+1)≤ε^2/100 := by
      have H := min_le_right (1:ℝ) (ε^2/(100*(R+1)))
      have HH := (le_div_iff₀ (show 0<100*(R+1) by positivity)).mp H
      change β*(100*(R+1))≤ε^2 at HH
      linarith only [HH]
    have haProd : |u 2*a 2|≤R*β := by rw [abs_mul]; exact mul_le_mul (hcoord 2) haγ.le (abs_nonneg _) hR.le
    have hvProd : |u 2*v 2|≤R*β := by rw [abs_mul]; exact mul_le_mul (hcoord 2) hvγ'.le (abs_nonneg _) hR.le
    have haSq : a 2^2≤β := by
      have h := pow_le_pow_left₀ (abs_nonneg _) haγ.le 2
      rw [sq_abs] at h
      exact h.trans (by nlinarith only [mul_nonneg hβ.le (sub_nonneg.mpr hβ1)])
    have hvSq : v 2^2≤β := by
      have h := pow_le_pow_left₀ (abs_nonneg _) hvγ'.le 2
      rw [sq_abs] at h
      exact h.trans (by nlinarith only [mul_nonneg hβ.le (sub_nonneg.mpr hβ1)])
    have hnorm : ‖a-projected u‖^2<ε^2 := by
      rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
      change (a 0-u 0)^2+(a 1-min 0 (u 1/2))^2+(a 2-0)^2<ε^2
      rw [sub_zero]
      have hβle : β≤ε^2/100 := by nlinarith only [hβbound,mul_nonneg hR.le hβ.le]
      nlinarith only [hgap,hErrA,hErrV,hcmp,hQv,hAerr,hVerr,hβbound,hβle,haSq,hvSq,
        (abs_le.mp haProd).2,(abs_le.mp hvProd).1,sq_nonneg (a 1-min 0 (u 1/2)),sq_pos_of_pos hε]
    have hw' : ε≤‖a-projected u‖ := by simpa [a,u] using hw
    have H := pow_le_pow_left₀ hε.le hw' 2
    linarith only [hnorm,H]
  calc
    _ ≤ P (BadU∪BadA∪BadC∪BadF∪BadS) := measure_mono hsub
    _ ≤ P BadU+P BadA+P BadC+P BadF+P BadS := (measure_union_le _ _).trans
      (add_le_add ((measure_union_le _ _).trans (add_le_add ((measure_union_le _ _).trans
        (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)) le_rfl)
    _ < η := by
      have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnU hnA) hnnear) hnfit)
        (hstoch n hn)
      have hsum : ζ+ζ+ζ+ζ+ζ≤η := by
        calc
          _ = ζ*5 := by ring
          _ ≤ ζ*6 := by gcongr; norm_num
          _ = min 1 η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
          _ ≤ η := min_le_right _ _
      exact h.trans_le hsum

theorem projected_continuous : Continuous projected := by
  unfold projected
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ _
  · exact continuous_const.min ((PiLp.continuous_apply 2 _ _).div_const _)
  · exact continuous_const

/-- The normalized score converges to the information image of the
inverse-information Gaussian. -/
theorem score_limit (sample : IIDSample P N0) :
    TendstoInDistribution (normalizedScore sample score) atTop
      (fun z : V ↦ WithLp.toLp 2 ![z 0,2*z 1,z 2/6]) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹) := by
  let I := Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)
  have h := (scoreMoments.inverse_information_clt sample).continuous_comp I.continuous
  have he (v : V) : I (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)⁻¹ v)=v := by
    dsimp [I]
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef one_pos).isUnit),map_one]
    rfl
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ he _) (ae_of_all _ fun z ↦ ?_)
  ext i; fin_cases i <;> simp [I,information,Matrix.mulVec_diagonal]; ring

theorem held_projected_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (rootNError m.estimate truth) atTop
      (fun z : V ↦ WithLp.toLp 2 ![z 0,min 0 (z 1),0]) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹) := by
  have H : TendstoInDistribution (fun n w ↦ projected (normalizedScore sample score n w)) atTop
      (fun z : V ↦ WithLp.toLp 2 ![z 0,min 0 (z 1),0]) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹) :=
    ((score_limit sample).continuous_comp projected_continuous).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ by ext i; fin_cases i <;> simp [projected])
  exact limit_of_sub_tendstoInMeasure H
    (fun n ↦ by unfold rootNError; exact (((m.measurable_estimate n).sub_const truth).const_smul (sqrt (n:ℝ))).aemeasurable)
    (held_regular_projection sample m hm)

/-- The exact held-scale constraint expresses the squared direct
shape in terms of the centered scale. -/
theorem held_shape_square {p : V} (hp : p∈heldDomain 1) (hpos : c<(p 1)^2) :
    (toDirect p 2)^2 = (1-(p 1)^2)/((p 1)^2-c) := by
  have h := centered_scale_identity (toDirect p) hp.2
  rw [toCentered_toDirect hp.1] at h
  apply (eq_div_iff (sub_pos.mpr hpos).ne').mpr
  nlinarith only [h]

/-- The squared shape over the centered scale error, as a function of the scale. -/
noncomputable def shapeRatio (x : ℝ) : ℝ := (1+x)/(x^2-c)

theorem shapeRatio_measurable : Measurable shapeRatio := by unfold shapeRatio; fun_prop

theorem shapeRatio_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInMeasure P (fun n w ↦ shapeRatio (m.estimate n w 1)) atTop (fun _ ↦ 2/b^2) := by
  have hφ : ContinuousAt shapeRatio 1 := by
    apply (continuous_const.add continuous_id).continuousAt.div ((continuous_id.pow 2).sub continuous_const).continuousAt
    change (1:ℝ)^2-c≠0
    unfold c
    nlinarith [sq_pos_of_pos b_pos]
  have hφ1 : shapeRatio 1=2/b^2 := by unfold shapeRatio c; norm_num
  have hcons := competitive_consistent sample m (held_competitive sample m hm)
  have hs : TendstoInMeasure P (fun n w ↦ m.estimate n w 1) atTop (fun _ ↦ 1) :=
    consistent_map hcons (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt
  have h := consistent_map hs hφ
  rwa [hφ1] at h

/-- On fits, the quarter-root shape magnitude is an exact function of
the root-n scale error and the fitted scale. -/
theorem magnitude_error (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|-
      sqrt (-(rootNError m.estimate truth n w) 1*shapeRatio (m.estimate n w 1))) atTop (fun _ ↦ 0) := by
  let a (n : ℕ) (w : Ω) := (rootNError m.estimate truth n w) 1
  let s (n : ℕ) (w : Ω) := m.estimate n w 1
  have hcons := competitive_consistent sample m (held_competitive sample m hm)
  have hs : TendstoInMeasure P s atTop (fun _ ↦ 1) :=
    consistent_map hcons (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hc : 0<1-c := by unfold c; nlinarith [sq_pos_of_pos b_pos]
  have hclose : Tendsto (fun n ↦ P {w | (1-c)/4≤dist (s n w) 1}) atTop (𝓝 0) :=
    tendstoInMeasure_iff_dist.mp hs _ (by positivity)
  have h := hm.add hclose
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using h)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t:={w | ¬ (m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))} ∪
    {w | (1-c)/4≤dist (s n w) 1}) ?_).trans (by simpa only [not_and] using (measure_union_le
      (μ:=P) {w | ¬ (m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))}
      {w | (1-c)/4≤dist (s n w) 1}))
  intro w hw
  by_contra hh
  have hfit : m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w) :=
    not_not.mp (fun h ↦ hh (Or.inl h))
  have hnear : dist (s n w) 1<(1-c)/4 := not_le.mp (fun h ↦ hh (Or.inr h))
  rw [Real.dist_eq] at hnear
  have hp : c<(s n w)^2 := by
    nlinarith [(abs_lt.mp hnear).1,sq_nonneg (s n w-1)]
  have hsq := held_shape_square hfit.1 hp
  have hEq : sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|=
      sqrt (-(rootNError m.estimate truth n w) 1*shapeRatio (m.estimate n w 1)) := by
    have hsq' : (sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|)^2=-a n w*shapeRatio (s n w) := by
      rw [mul_pow,sq_sqrt (sqrt_nonneg _),sq_abs,hsq]
      change sqrt (n:ℝ)*((1-(s n w)^2)/((s n w)^2-c))= -(sqrt (n:ℝ)*(s n w-1))*((1+s n w)/((s n w)^2-c))
      field_simp; ring
    rw [← hsq',sqrt_sq (by positivity)]
  exact hε.not_ge (by simpa [hEq] using hw)

theorem held_shape_magnitude_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|)
      atTop (fun z : V ↦ sqrt (-(min 0 (z 1))*(2/b^2))) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1)⁻¹) := by
  have hscale : TendstoInDistribution (fun n w ↦ (rootNError m.estimate truth n w) 1) atTop
      (fun z : V ↦ min 0 (z 1)) (fun _ ↦ P) (multivariateGaussian 0 (information 1)⁻¹) :=
    (held_projected_limit sample m hm).continuous_comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)
  have H := TendstoInDistribution.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g:=fun x : ℝ×ℝ ↦ sqrt (-x.1*x.2)) (continuous_sqrt.comp (continuous_fst.neg.mul continuous_snd))
    hscale (shapeRatio_limit sample m hm) (fun n : ℕ ↦ shapeRatio_measurable.comp
      ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp (m.measurable_estimate n)) |>.aemeasurable)
  apply limit_of_sub_tendstoInMeasure H
    (fun n ↦ (continuous_abs.measurable.comp ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).measurable.comp
      (toDirect_measurable.comp (m.measurable_estimate n)))).const_mul _ |>.aemeasurable)
    (magnitude_error sample m hm)

end Asymptotics.RateupSnHeldMagnitude
end
