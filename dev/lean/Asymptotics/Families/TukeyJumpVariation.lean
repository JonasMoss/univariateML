module
public import Asymptotics.Families.TukeyHeldScaleScore
public import Asymptotics.Families.SupportEdgeTruncation
import all Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldScaleSmoothContact
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Threshold UnivariateML.LocScaleTukeyLambda

theorem clampedCDF_monotone {l : ℝ} (hl : 0<l) : Monotone (clampedCDF hl) := by
  intro x y h
  have hx : quantile l (clampedCDF hl x)=(clampQuantile hl x:ℝ) := by
    change quantile l ((boundedQuantileHomeo hl).symm (clampQuantile hl x) : ℝ)=_
    rw [←boundedQuantileHomeo_apply hl]
    exact congrArg Subtype.val ((boundedQuantileHomeo hl).apply_symm_apply (clampQuantile hl x))
  have hy : quantile l (clampedCDF hl y)=(clampQuantile hl y:ℝ) := by
    change quantile l ((boundedQuantileHomeo hl).symm (clampQuantile hl y) : ℝ)=_
    rw [←boundedQuantileHomeo_apply hl]
    exact congrArg Subtype.val ((boundedQuantileHomeo hl).apply_symm_apply (clampQuantile hl y))
  apply ((quantile_strictMonoOn hl).le_iff_le (clampedCDF_mem hl x) (clampedCDF_mem hl y)).mp
  rw [hx,hy]
  exact max_le_max_left _ (min_le_min_left _ h)

noncomputable def jumpVariationU (l u : ℝ) :=
  u^(l-2)-(1-u)^(l-2)+(u^(l-1)-(1-u)^(l-1))

noncomputable def jumpVariation {l : ℝ} (hl : 0<l) (x : ℝ) :=
  jumpVariationU l (clampedCDF hl x)

theorem jumpVariation_monotone {l : ℝ} (hl : 2<l) :
    Monotone (jumpVariation (by linarith : 0<l)) := by
  let hL : 0<l := by linarith
  have hm : MonotoneOn (jumpVariationU l) (Icc (0:ℝ) 1) := by
    intro u hu v hv huv
    have ha := rpow_le_rpow hu.1 huv (show 0≤l-2 by linarith)
    have hb := rpow_le_rpow (sub_nonneg.mpr hv.2) (show 1-v≤1-u by linarith) (show 0≤l-2 by linarith)
    have hc := rpow_le_rpow hu.1 huv (show 0≤l-1 by linarith)
    have hd := rpow_le_rpow (sub_nonneg.mpr hv.2) (show 1-v≤1-u by linarith) (show 0≤l-1 by linarith)
    unfold jumpVariationU
    linarith
  intro x y h
  exact hm (clampedCDF_mem hL x) (clampedCDF_mem hL y) (clampedCDF_monotone hL h)

theorem jumpVariation_continuous {l : ℝ} (hl : 2<l) :
    Continuous (jumpVariation (by linarith : 0<l)) := by
  have h (a : ℝ) (ha : 0≤a) : Continuous (fun u : ℝ ↦ u^a-(1-u)^a) :=
    (continuous_rpow_const ha).sub ((continuous_rpow_const ha).comp (continuous_const.sub continuous_id))
  exact ((h (l-2) (by linarith)).add (h (l-1) (by linarith))).comp (clampedCDF_continuous _)

theorem jumpVariation_abs_le {l : ℝ} (hl : 2<l) (x : ℝ) :
    |jumpVariation (by linarith : 0<l) x|≤2 := by
  let hL : 0<l := by linarith
  let u := clampedCDF hL x
  have hu : u∈Icc (0:ℝ) 1 := clampedCDF_mem hL x
  have h (a : ℝ) (ha : 0≤a) : u^a∈Icc (0:ℝ) 1 ∧ (1-u)^a∈Icc (0:ℝ) 1 := by
    refine ⟨⟨rpow_nonneg hu.1 _,by simpa using rpow_le_rpow hu.1 hu.2 ha⟩,
      ⟨rpow_nonneg (sub_nonneg.mpr hu.2) _,?_⟩⟩
    simpa using rpow_le_rpow (sub_nonneg.mpr hu.2) (show 1-u≤1 by linarith [hu.1]) ha
  obtain ⟨h1,h2⟩ := h (l-2) (by linarith)
  obtain ⟨h3,h4⟩ := h (l-1) (by linarith)
  rw [abs_le]
  change _≤jumpVariationU l u ∧ jumpVariationU l u≤_
  unfold jumpVariationU
  exact ⟨by linarith [h1.1,h2.2,h3.1,h4.2],by linarith [h1.2,h2.1,h3.2,h4.1]⟩

/-- Finite variation control of the actual score for the whole smooth
jump range, including the non-Lipschitz interval 2<lambda<3. -/
theorem jumpLocationScore_variation {l : ℝ} (hl : 2<l) :
    ∃ C≥0,∀ x y : ℝ,|jumpLocationScore (by linarith : 0<l) y-
      jumpLocationScore (by linarith : 0<l) x|≤C*|jumpVariation (by linarith : 0<l) y-
        jumpVariation (by linarith : 0<l) x| := by
  let hL : 0<l := by linarith
  let D := jumpWeightDenom l
  let A := jumpWeightSlope l
  have hdc : Continuous D := (continuous_rpow_const (by linarith : 0≤l-1)).add
    ((continuous_rpow_const (by linarith : 0≤l-1)).comp (continuous_const.sub continuous_id))
  obtain ⟨u,hu,hm⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr (by norm_num : (0:ℝ)≤1)) hdc.continuousOn
  let d := D u
  have hd : 0<d := jumpWeightDenom_pos_closed hl hu
  let C := (l-1)/d^2+4*(l-1)/d^4
  have hC : 0≤C := by dsimp [C]; exact add_nonneg (div_nonneg (by linarith) (sq_nonneg _)) (div_nonneg (by linarith) (by positivity))
  refine ⟨C,hC,?_⟩
  have hbound (u v : ℝ) (hu : u∈Icc 0 1) (hv : v∈Icc 0 1) (huv : u≤v) :
      |A v/(D v)^2-A u/(D u)^2|≤C*(jumpVariationU l v-jumpVariationU l u) := by
    let X := v^(l-2)-u^(l-2)+((1-u)^(l-2)-(1-v)^(l-2))
    let Y := v^(l-1)-u^(l-1)+((1-u)^(l-1)-(1-v)^(l-1))
    have hpow (a : ℝ) (ha : 0≤a) :
        u^a≤v^a ∧ (1-v)^a≤(1-u)^a := ⟨rpow_le_rpow hu.1 huv ha,
          rpow_le_rpow (sub_nonneg.mpr hv.2) (by linarith) ha⟩
    obtain ⟨hX1,hX2⟩ := hpow (l-2) (by linarith)
    obtain ⟨hY1,hY2⟩ := hpow (l-1) (by linarith)
    have hX : 0≤X := by dsimp [X]; linarith
    have hY : 0≤Y := by dsimp [Y]; linarith
    have hA : |A v-A u|=(l-1)*X := by
      change |(l-1)*(v^(l-2)-(1-v)^(l-2))-(l-1)*(u^(l-2)-(1-u)^(l-2))|=_
      rw [show (l-1)*(v^(l-2)-(1-v)^(l-2))-(l-1)*(u^(l-2)-(1-u)^(l-2))=(l-1)*X by dsimp [X]; ring,
        abs_of_nonneg (mul_nonneg (by linarith) hX)]
    have hD : |D v-D u|≤Y := by
      change |v^(l-1)+(1-v)^(l-1)-(u^(l-1)+(1-u)^(l-1))|≤_
      rw [show v^(l-1)+(1-v)^(l-1)-(u^(l-1)+(1-u)^(l-1))=
        (v^(l-1)-u^(l-1))-((1-u)^(l-1)-(1-v)^(l-1)) by ring]
      exact (abs_sub _ _).trans_eq (by rw [abs_of_nonneg (sub_nonneg.mpr hY1),abs_of_nonneg (sub_nonneg.mpr hY2)])
    have hp (w : ℝ) (hw : w∈Icc 0 1) : d≤D w ∧ D w≤2 ∧ |A w|≤l-1 := by
      have h (a : ℝ) (ha : 0≤a) : w^a∈Icc (0:ℝ) 1 ∧ (1-w)^a∈Icc (0:ℝ) 1 := by
        exact ⟨⟨rpow_nonneg hw.1 _,by simpa using rpow_le_rpow hw.1 hw.2 ha⟩,
          ⟨rpow_nonneg (sub_nonneg.mpr hw.2) _,by
            simpa using (rpow_le_rpow (sub_nonneg.mpr hw.2) (show 1-w≤1 by linarith [hw.1]) ha)⟩⟩
      refine ⟨hm hw,?_,?_⟩
      · obtain ⟨h1,h2⟩ := h (l-1) (by linarith)
        change w^(l-1)+(1-w)^(l-1)≤2
        linarith [h1.2,h2.2]
      · obtain ⟨h1,h2⟩ := h (l-2) (by linarith)
        change |(l-1)*(w^(l-2)-(1-w)^(l-2))|≤l-1
        rw [abs_mul,abs_of_pos (by linarith : 0<l-1)]
        exact mul_le_of_le_one_right (by linarith) (abs_le.mpr ⟨by linarith [h1.1,h2.2],by linarith [h1.2,h2.1]⟩)
    obtain ⟨hdu,hDu,hAu⟩ := hp u hu
    obtain ⟨hdv,hDv,hAv⟩ := hp v hv
    have hdu' := hd.trans_le hdu
    have hdv' := hd.trans_le hdv
    have he : A v/(D v)^2-A u/(D u)^2=(A v-A u)/(D v)^2+
        A u*((D u)^2-(D v)^2)/((D v)^2*(D u)^2) := by
      field_simp [hdu'.ne',hdv'.ne']; ring
    have hsq : |(D u)^2-(D v)^2|≤4*Y := by
      rw [show (D u)^2-(D v)^2=(D u-D v)*(D u+D v) by ring,abs_mul,abs_sub_comm (D u) (D v),
        abs_of_pos (add_pos hdu' hdv')]
      exact (mul_le_mul hD (show D u+D v≤4 by linarith) (add_pos hdu' hdv').le hY).trans_eq (by ring)
    rw [he]
    apply (abs_add_le _ _).trans
    simp only [abs_div,abs_mul,abs_pow,abs_of_pos hdu',abs_of_pos hdv',hA]
    have hT1 : (l-1)*X/(D v)^2≤(l-1)/d^2*X := by
      rw [show (l-1)/d^2*X=(l-1)*X/d^2 by ring]
      exact div_le_div_of_nonneg_left (mul_nonneg (by linarith) hX) (sq_pos_of_pos hd)
        (pow_le_pow_left₀ hd.le hdv 2)
    have hT2 : |A u| *|(D u)^2-(D v)^2|/((D v)^2*(D u)^2)≤4*(l-1)/d^4*Y := by
      rw [show 4*(l-1)/d^4*Y=(l-1)*(4*Y)/d^4 by ring]
      apply (div_le_div_of_nonneg_right (mul_le_mul hAu hsq (abs_nonneg _) (by linarith)) (by positivity)).trans
      apply div_le_div_of_nonneg_left (mul_nonneg (by linarith) (mul_nonneg (by norm_num) hY)) (by positivity)
      rw [show d^4=d^2*d^2 by ring]
      exact mul_le_mul (pow_le_pow_left₀ hd.le hdv 2) (pow_le_pow_left₀ hd.le hdu 2) (sq_nonneg _) (sq_nonneg _)
    have hXY : jumpVariationU l v-jumpVariationU l u=X+Y := by unfold jumpVariationU X Y; ring
    rw [hXY]
    have ha : 0≤(l-1)/d^2 := div_nonneg (by linarith) (sq_nonneg _)
    have hb : 0≤4*(l-1)/d^4 := div_nonneg (by linarith) (by positivity)
    unfold C
    nlinarith only [hT1,hT2,mul_nonneg ha hY,mul_nonneg hb hX]
  intro x y
  let u := clampedCDF hL x
  let v := clampedCDF hL y
  have hu := clampedCDF_mem hL x
  have hv := clampedCDF_mem hL y
  have hscore (x : ℝ) : jumpLocationScore hL x=A (clampedCDF hL x)/(D (clampedCDF hL x))^2 := by
    unfold jumpLocationScore jumpClampedSlope jumpLogSlope
    rw [neg_div,neg_neg]
  rw [hscore,hscore]
  change |A v/(D v)^2-A u/(D u)^2|≤C*|jumpVariationU l v-jumpVariationU l u|
  rcases le_total u v with h|h
  · exact (hbound u v hu hv h).trans (mul_le_mul_of_nonneg_left (le_abs_self _) hC)
  · rw [abs_sub_comm (A v/ D v^2),abs_sub_comm (jumpVariationU l v)]
    exact (hbound v u hv hu h).trans (mul_le_mul_of_nonneg_left (le_abs_self _) hC)

noncomputable def jumpVariationIncrement {l : ℝ} (hl : 0<l) (δ x : ℝ) :=
  jumpVariation hl (x+δ)-jumpVariation hl (x-δ)

theorem jumpVariationIncrement_nonneg {l : ℝ} (hl : 2<l) {δ : ℝ} (hδ : 0≤δ) (x : ℝ) :
    0≤jumpVariationIncrement (by linarith : 0<l) δ x :=
  sub_nonneg.mpr (jumpVariation_monotone hl (by linarith))

theorem jumpVariationIncrement_integrable {l : ℝ} (hl : 2<l) (δ : ℝ)
    (ν : Measure ℝ) [IsFiniteMeasure ν] :
    Integrable (jumpVariationIncrement (by linarith : 0<l) δ) ν := by
  have hc := jumpVariation_continuous hl
  have hI : Continuous (jumpVariationIncrement (by linarith : 0<l) δ) :=
    (hc.comp (continuous_id.add continuous_const)).sub (hc.comp (continuous_id.sub continuous_const))
  apply Integrable.of_bound hI.measurable.aestronglyMeasurable 4
  exact ae_of_all _ fun x ↦ by
    rw [Real.norm_eq_abs]
    unfold jumpVariationIncrement
    exact (abs_sub _ _).trans (by linarith [jumpVariation_abs_le hl (x+δ),jumpVariation_abs_le hl (x-δ)])

set_option maxHeartbeats 400000 in
/-- Integrating the two-sided BV increment against the true bounded
density costs only the shift length. This is stronger than a global
Hölder bound applied separately at every observation. -/
theorem jumpVariationIncrement_mean {l : ℝ} (hl : 2<l) :
    ∃ K≥0,∀ δ≥0,
      (∫ x,jumpVariationIncrement (by linarith : 0<l) δ x ∂boundedQuantileLaw 0 1 l)≤K*δ := by
  let hL : 0<l := by linarith
  let q := boundedQuantileLaw 0 1 l
  let H := jumpVariation hL
  let a := -1/l
  let b := 1/l
  have hab : a<b := by dsimp [a,b]; rw [neg_div]; linarith [one_div_pos.mpr hL]
  obtain ⟨L,U,hL0,hLU,hw⟩ := weight_compact_bounds (show 1<l by linarith)
  have hU : 0<U := hL0.trans_le hLU
  refine ⟨8*U,by positivity,?_⟩
  intro δ hδ
  let G := jumpVariationIncrement hL δ
  have hcont : Continuous H := jumpVariation_continuous hl
  have hG : Continuous G := (hcont.comp (continuous_id.add continuous_const)).sub (hcont.comp (continuous_id.sub continuous_const))
  have hg (x : ℝ) : 0≤G x := jumpVariationIncrement_nonneg hl hδ x
  have hI (c d : ℝ) : IntervalIntegrable H volume c d := hcont.intervalIntegrable _ _
  have hshift : (∫ x in a..b,G x)=(∫ x in b-δ..b+δ,H x)-(∫ x in a-δ..a+δ,H x) := by
    change (∫ x in a..b,H (x+δ)-H (x-δ))=_
    have hi1 : IntervalIntegrable (fun x : ℝ ↦ H (x+δ)) volume a b := (hcont.comp (continuous_id.add continuous_const)).intervalIntegrable _ _
    have hi2 : IntervalIntegrable (fun x : ℝ ↦ H (x-δ)) volume a b := (hcont.comp (continuous_id.sub continuous_const)).intervalIntegrable _ _
    rw [intervalIntegral.integral_sub hi1 hi2,
      intervalIntegral.integral_comp_add_right,intervalIntegral.integral_comp_sub_right]
    have h₁ := intervalIntegral.integral_add_adjacent_intervals (hI (a-δ) (a+δ)) (hI (a+δ) (b+δ))
    have h₂ := intervalIntegral.integral_add_adjacent_intervals (hI (a-δ) (b-δ)) (hI (b-δ) (b+δ))
    linarith
  have hbound (c : ℝ) : |∫ x in c-δ..c+δ,H x|≤4*δ := by
    have h := intervalIntegral.norm_integral_le_of_norm_le_const (a:=c-δ) (b:=c+δ)
      (f:=H) (C:=2) (fun x _ ↦ by rw [Real.norm_eq_abs]; exact jumpVariation_abs_le hl x)
    rw [Real.norm_eq_abs,show c+δ-(c-δ)=2*δ by ring,abs_of_nonneg (by positivity : 0≤2*δ)] at h
    linarith
  have hval : (∫ x in a..b,G x)≤8*δ := by
    rw [hshift]
    linarith [le_abs_self (∫ x in b-δ..b+δ,H x),neg_abs_le (∫ x in a-δ..a+δ,H x),
      hbound a,hbound b]
  have hden : q=volume.withDensity (fun x ↦ (Ioo a b).indicator
        (fun y ↦ ENNReal.ofReal (clampedDensity hL 0 1 y)) x) := by
    simpa only [q,a,b,leftEdge,rightEdge,zero_sub,zero_add,neg_div] using boundedQuantileLaw_density (m:=0) (s:=1) one_pos (show 1<l by linarith)
  have hm : Measurable (fun x ↦ (Ioo a b).indicator
        (fun y ↦ ENNReal.ofReal (clampedDensity hL 0 1 y)) x) :=
    ((clampedDensity_measurable hL one_pos 0).ennreal_ofReal.indicator measurableSet_Ioo)
  have htop : ∀ᵐ x ∂volume,(Ioo a b).indicator (fun y ↦ ENNReal.ofReal (clampedDensity hL 0 1 y)) x≠⊤ := by
    exact ae_of_all _ fun x ↦ by by_cases h : x∈Ioo a b <;> simp [indicator_of_mem,indicator_of_notMem,h]
  have hdenpos (x : ℝ) : 0≤clampedDensity hL 0 1 x := (clampedDensity_pos (show 1<l by linarith) one_pos 0 x).le
  have hbnd (x : ℝ) : clampedDensity hL 0 1 x≤U := by
    unfold clampedDensity
    simp only [sub_zero,div_one]
    exact (hw _ (clampedCDF_mem hL x)).2
  have he : (fun x ↦ ((Ioo a b).indicator (fun y ↦ ENNReal.ofReal (clampedDensity hL 0 1 y)) x).toReal • G x)=
      (Ioo a b).indicator (fun x ↦ clampedDensity hL 0 1 x*G x) := by
    funext x
    by_cases h : x∈Ioo a b
    · rw [indicator_of_mem h,indicator_of_mem h,ENNReal.toReal_ofReal (hdenpos x),smul_eq_mul]
    · simp only [indicator_of_notMem h,ENNReal.toReal_zero,zero_smul]
  have hcD : Continuous (clampedDensity hL 0 1) := by
    have hc := (weight_continuousOn l).comp_continuous (clampedCDF_continuous hL) (fun x ↦ clampedCDF_mem hL x)
    have he : clampedDensity hL 0 1=fun x ↦ weight l (clampedCDF hL x) := by
      funext x
      unfold clampedDensity
      simp
    rw [he]
    exact hc
  have heq : (∫ x,G x ∂q)=(∫ x in Ioo a b, clampedDensity hL 0 1 x*G x) := by
    rw [hden,integral_withDensity_eq_integral_toReal_smul hm (htop.mono fun _ hx ↦ lt_top_iff_ne_top.mpr hx),he,integral_indicator measurableSet_Ioo]
  change (∫ x,G x ∂q)≤8*U*δ
  rw [heq]
  calc
    _ ≤ ∫ x in Ioo a b,U*G x := by
      apply integral_mono_ae
        (((hcD.mul hG).intervalIntegrable a b).1.mono_set Ioo_subset_Ioc_self)
        (((hG.const_mul U).intervalIntegrable a b).1.mono_set Ioo_subset_Ioc_self)
      exact ae_of_all _ fun x ↦ mul_le_mul_of_nonneg_right (hbnd x) (hg x)
    _ = U*(∫ x in a..b,G x) := by
      rw [←integral_Ioc_eq_integral_Ioo,←intervalIntegral.integral_of_le hab.le,intervalIntegral.integral_const_mul]
    _ ≤ _ := (mul_le_mul_of_nonneg_left hval hU.le).trans_eq (by ring)

open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem heldScale_contact_of_uniform_score {l K : ℝ} (hl : 2<l) (hK : 0≤K)
    (sample : IIDSample P (boundedQuantileLaw 0 1 l)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i : Fin n,sample.obs i ω∈Icc (-1/l) (1/l))
    (v : ℝ) (p : Fin n→ℝ)
    (hp : (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1)
    (hm : ∀ (t : ℝ) (q : Fin n→ℝ), (t,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1 →
      graphLikelihood l 1 (t,q)≤graphLikelihood l 1 (v,p))
    (hShift : ∀ t∈Icc (sampleMax sample n ω-1/l) (sampleMin sample n ω+1/l),
      |(∑ i : Fin n,jumpLocationScore (by linarith : 0<l) (sample.obs i ω-t))-
        (∑ i : Fin n,jumpLocationScore (by linarith : 0<l) (sample.obs i ω))|≤K) :
    let A := sampleMax sample n ω-1/l
    let B := sampleMin sample n ω+1/l
    let S := ∑ i : Fin n,jumpLocationScore (by linarith : 0<l) (sample.obs i ω)
    (K<S → v=B) ∧
      (S< -(K) → v=A) := by
  dsimp only
  let A := sampleMax sample n ω-1/l
  let B := sampleMin sample n ω+1/l
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let S := ∑ i,g (x i)
  have hfeas := held_scale_location_feasible_iff (by norm_num : (0:ℝ)<1) hL sample hn ω
  have hv : v∈Icc A B := (hfeas v).mp ⟨p,hp⟩
  have hAB : A≤B := hv.1.trans hv.2
  let F (t : ℝ) := ∑ i,Real.log (weight l (clampedCDF hL (x i-t)))
  have hc : Continuous F := by
    apply continuous_finsetSum _ fun i _ ↦ ?_
    have h0 : Continuous (fun t : ℝ ↦ clampedCDF hL (x i-t)) :=
      (clampedCDF_continuous hL).comp (continuous_const.sub continuous_id)
    have h := (weight_continuousOn l).comp_continuous h0 (fun t ↦ clampedCDF_mem hL _)
    exact h.log fun t ↦ ((weight_pos (clampedCDF_mem hL _)).mpr
      (Or.inl (by linarith : ¬l<1))).ne'
  have hder (t : ℝ) (ht : t∈Ioo A B) :
      HasDerivAt F (∑ i,g (x i-t)) t := by
    unfold F
    apply HasDerivAt.fun_sum
    intro i _
    have hmin := (UnivariateML.Endpoint.min_spec hn x).1 i
    have hmax := (UnivariateML.Endpoint.max_spec hn x).1 i
    rw [←sampleMin_eq_fin sample hn ω] at hmin
    rw [←sampleMax_eq_fin sample hn ω] at hmax
    change sampleMin sample n ω ≤ x i at hmin
    change x i ≤ sampleMax sample n ω at hmax
    have h1 : sampleMax sample n ω - 1/l < t := ht.1
    have h2 : t < sampleMin sample n ω + 1/l := ht.2
    have hstrict : x i-t∈Ioo (-1/l) (1/l) :=
      ⟨by rw [neg_div]; linarith only [hmin,h2],by linarith only [hmax,h1]⟩
    have h := (jump_log_deriv (by linarith : 1<l) hstrict).comp t
      ((hasDerivAt_id t).const_sub (x i))
    convert h using 1
    all_goals try rfl
    all_goals try simp [g,jumpLocationScore,jumpClampedSlope]
  have hshift (t : ℝ) (ht : t∈Icc A B) : |(∑ i,g (x i-t))-S|≤K :=
    hShift t ht
  have hlog (t : ℝ) (q : Fin n→ℝ) (hq : (t,q)∈heldScaleGraph x l 1) :
      F t=Real.log (graphLikelihood l 1 (t,q)) := by
    rw [clampLog_graph (by linarith : 1<l) x (by norm_num) q hq]
    unfold F clampLog clampedDensity
    simp
  have hpos (t : ℝ) (q : Fin n→ℝ) (hq : (t,q)∈heldScaleGraph x l 1) :
      0<graphLikelihood l 1 (t,q) := by
    unfold graphLikelihood
    exact Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hq i).1).mpr (Or.inl (by linarith : ¬l<1))) one_pos
  have hmax (t : ℝ) (ht : t∈Icc A B) : F t≤F v := by
    obtain ⟨q,hq⟩ := (hfeas t).mpr ht
    rw [hlog t q hq,hlog v p hp]
    exact Real.log_le_log (hpos t q hq) (hm t q hq)
  constructor
  · intro hS
    by_contra hn'
    have hlt : v<B := lt_of_le_of_ne hv.2 hn'
    have hmon : StrictMonoOn F (Icc A B) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _) hc.continuousOn
      intro t ht
      rw [interior_Icc] at ht
      rw [(hder t ht).deriv]
      have h := (abs_le.mp (hshift t (Ioo_subset_Icc_self ht))).1
      linarith
    exact (hmon hv ⟨hAB,le_rfl⟩ hlt).not_ge (hmax B ⟨hAB,le_rfl⟩)
  · intro hS
    by_contra hn'
    have hlt : A<v := lt_of_le_of_ne hv.1 (fun he ↦ hn' he.symm)
    have hmon : StrictAntiOn F (Icc A B) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) hc.continuousOn
      intro t ht
      rw [interior_Icc] at ht
      rw [(hder t ht).deriv]
      have h := (abs_le.mp (hshift t (Ioo_subset_Icc_self ht))).2
      linarith
    exact (hmon ⟨le_rfl,hAB⟩ hv hlt).not_ge (hmax A ⟨le_rfl,hAB⟩)

theorem jumpVariation_sum_small {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) {C R : ℝ} (hC : 0≤C) (hR : 0≤R) :
    TendstoInMeasure P (fun n ω ↦ C*(∑ i∈Finset.range n,
      jumpVariationIncrement (by linarith : 0<l) (R/(n:ℝ)) (s.obs i ω))/(Real.sqrt n))
      atTop (fun _ ↦ 0) := by
  let hL : 0<l := by linarith
  let ν := boundedQuantileLaw 0 1 l
  let : IsProbabilityMeasure ν := boundedQuantileLaw_probability 0 1 hL
  let G (n : ℕ) (x : ℝ) := C/(Real.sqrt n)*jumpVariationIncrement hL (R/n) x
  have hm (n : ℕ) : Measurable (G n) := by
    have hc := jumpVariation_continuous hl
    unfold G jumpVariationIncrement
    exact (((hc.comp (continuous_id.add continuous_const)).sub
      (hc.comp (continuous_id.sub continuous_const))).measurable).const_mul _
  have hi (n : ℕ) : Integrable (G n) ν :=
    (jumpVariationIncrement_integrable hl (R/n) ν).const_mul _
  have hn (n : ℕ) : ∀ᵐ x ∂ν,0≤G n x :=
    ae_of_all _ fun x ↦ mul_nonneg (div_nonneg hC (sqrt_nonneg _)) (jumpVariationIncrement_nonneg hl (by positivity) x)
  obtain ⟨K,hK,hb⟩ := jumpVariationIncrement_mean hl
  have hMean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,G n x ∂ν)) atTop (𝓝 0) := by
    have h := ((Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop).const_mul (C*K*R)
    rw [mul_zero] at h
    change Tendsto (fun n : ℕ ↦ C*K*R*(Real.sqrt n)⁻¹) atTop (𝓝 0) at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg_of_ae (hn n))
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
      have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
      have hs := sqrt_pos.mpr hn0
      have hh := hb (R/n) (by positivity)
      unfold G
      rw [integral_const_mul]
      calc
        _ ≤ (n:ℝ)*(C/Real.sqrt n*(K*(R/n))) :=
          mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hh (div_nonneg hC hs.le)) hn0.le
        _ = _ := by field_simp [hn0.ne',hs.ne']
  have H := SupportEdgeTruncation.nonnegativeRows_negligible s hm hi hn hMean
  apply H.congr_left
  intro n
  exact ae_of_all _ fun ω ↦ by
    change (∑ i∈Finset.range n,G n (s.obs i ω))=_
    unfold G
    rw [←Finset.mul_sum]
    ring

/-- Uniform finite-sample bound over the local location window.
The clamping permits shifts at the closed support contacts. -/
theorem jumpVariation_score_sum_bound {l C : ℝ} (hl : 2<l) (hC : 0≤C)
    (hV : ∀ x y : ℝ,|jumpLocationScore (by linarith : 0<l) y-jumpLocationScore (by linarith : 0<l) x|≤
      C*|jumpVariation (by linarith : 0<l) y-jumpVariation (by linarith : 0<l) x|)
    {n : ℕ} (x : Fin n→ℝ) {δ t : ℝ} (ht : |t|≤δ) :
    |(∑ i,jumpLocationScore (by linarith : 0<l) (x i-t))-(∑ i,jumpLocationScore (by linarith : 0<l) (x i))|≤
      C*∑ i,jumpVariationIncrement (by linarith : 0<l) δ (x i) := by
  rw [←Finset.sum_sub_distrib,Finset.mul_sum]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply Finset.sum_le_sum
  intro i _
  apply (hV (x i) (x i-t)).trans
  apply mul_le_mul_of_nonneg_left _ hC
  have hδ : 0≤δ := (abs_nonneg t).trans ht
  have hm := jumpVariation_monotone hl
  have h1 := hm (show x i-δ≤x i-t by linarith [(abs_le.mp ht).2])
  have h2 := hm (show x i-t≤x i+δ by linarith [(abs_le.mp ht).1])
  have h3 := hm (show x i-δ≤x i by linarith)
  have h4 := hm (show x i≤x i+δ by linarith)
  apply abs_le.mpr
  unfold jumpVariationIncrement
  constructor <;> linarith

theorem heldScale_bv_contact_probability {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    let g := jumpLocationScore (by linarith : 0<l)
    Tendsto (fun n ↦ P {ω | m.estimate n ω ≠
      if 0<normalizedScore s g n ω then sampleMin s n ω+1/l
      else sampleMax s n ω-1/l}) atTop (𝓝 0) := by
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let A n ω := sampleMax s n ω-1/l
  let B n ω := sampleMin s n ω+1/l
  let Z := normalizedScore s g
  let Q := gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal
  obtain ⟨hg,h2,hmean,hvar⟩ := jumpLocationScore_moments (show 2<l by linarith)
  have hv : Var[g;boundedQuantileLaw 0 1 l].toNNReal≠0 := by
    exact ne_of_gt (Real.toNNReal_pos.mpr hvar)
  let : NullSingletonClass Q := nullSingletonClass_gaussianReal hv
  have hclt : TendstoInDistribution Z atTop id (fun _ ↦ P) Q := jumpLocationScore_clt (by linarith) s
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show (0:ℝ)<1 by norm_num))
  have hmap : Continuous (fun z : ℝ×ℝ ↦ (-z.2,z.1)) := by fun_prop
  let : IsProbabilityMeasure (((expMeasure (1/1)).prod (expMeasure (1/1))).map (fun z : ℝ×ℝ ↦ (-z.2,z.1))) :=
    (Measure.isProbabilityMeasure_map_iff hmap.measurable.aemeasurable).mpr inferInstance
  have hinterval := held_scale_location_interval_limit (m:=0) (s:=1) one_pos (show 1<l by linarith) s
  have ht : BoundedInProbability P (fun n ω ↦ ((n:ℝ)*A n ω,(n:ℝ)*B n ω)) := by
    simpa [A,B] using boundedInProbability_of_limit hinterval
  obtain ⟨C,hC,hLip⟩ := jumpLocationScore_variation hl
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Icc (-1/l) (1/l) := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x∈Icc (-1/l) (1/l)) measurableSet_Icc.mem).mpr
    have h := bounded_support (m:=0) (s:=1) one_pos hL
    exact h.mono fun x hx ↦ by simpa [leftEdge,rightEdge,neg_div] using Ioo_subset_Icc_self hx
  change Tendsto (fun n ↦ P {ω | m.estimate n ω ≠ if 0<Z n ω then B n ω else A n ω}) atTop (𝓝 0)
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim,?_⟩
  intro η hη
  have hηthird : 0<η/3 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨R,hR,hRt⟩ := ht (η/3) hηthird
  let D (k : ℕ) : Set ℝ := Icc (-(1/(k+1:ℝ))) (1/(k+1:ℝ))
  have hD : Antitone D := by
    intro a b hab
    have hh : 1/(b+1:ℝ)≤1/(a+1:ℝ) := one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.succ_le_succ hab)
    exact Icc_subset_Icc (neg_le_neg hh) hh
  have hi : (⋂ k,D k)={0} := by
    ext x
    simp only [mem_iInter,mem_singleton_iff,D,mem_Icc,← abs_le]
    constructor
    · intro h
      by_contra hn
      obtain ⟨k,hk⟩ := exists_nat_gt (1 / |x|)
      have hp : 0 < |x| := abs_pos.mpr hn
      have hh := h k
      have hh' := (le_div_iff₀ (show 0<(k+1:ℝ) by positivity)).mp hh
      have hk' := (div_lt_iff₀ hp).mp hk
      nlinarith
    · rintro rfl k
      simp <;> positivity
  have hdlim : Tendsto (fun k ↦ Q (D k)) atTop (𝓝 0) := by
    have h := tendsto_measure_iInter_atTop (μ:=Q) (fun k ↦ measurableSet_Icc.nullMeasurableSet) hD
      ⟨0,measure_ne_top _ _⟩
    change Tendsto (fun k ↦ Q (D k)) atTop (𝓝 (Q (⋂ k,D k))) at h
    rw [hi,measure_singleton] at h
    exact h
  obtain ⟨k,hk⟩ := (hdlim.eventually (Iio_mem_nhds hηthird)).exists
  have hclosed : IsClosed (D k) := isClosed_Icc
  have hsmall := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hclt.tendsto hclosed
  change limsup (fun n ↦ (P.map (Z n)) (D k)) atTop ≤ (Q.map id) (D k) at hsmall
  rw [Measure.map_id] at hsmall
  have hsmall' := eventually_lt_of_limsup_lt (hsmall.trans_lt hk)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (Z n)) (D k)) from
      ⟨⊤,Eventually.of_forall fun _ ↦ le_top⟩)

  let W n ω := C*(∑ i∈Finset.range n,jumpVariationIncrement hL (R/(n:ℝ)) (s.obs i ω))/(Real.sqrt n)
  have hW := jumpVariation_sum_small hl s hC hR
  have hW' := hW (ENNReal.ofReal (1/(k+1:ℝ))) (ENNReal.ofReal_pos.mpr (by positivity))
  have hW'' : Tendsto (fun n ↦ P {ω | 1/(k+1:ℝ)≤|W n ω|}) atTop (𝓝 0) := by
    apply hW'.congr
    intro n
    congr 1
    ext ω
    change ENNReal.ofReal (1/(k+1:ℝ))≤edist (W n ω) 0 ↔ _
    rw [edist_dist,Real.dist_eq,sub_zero,ENNReal.ofReal_le_ofReal_iff (abs_nonneg _)]
    rfl
  filter_upwards [hRt,hsmall',hW''.eventually (Iio_mem_nhds hηthird),eventually_gt_atTop (0:ℕ)]
    with n htail hscore hmod hn
  rw [Measure.map_apply_of_aemeasurable (hclt.forall_aemeasurable n) hclosed.measurableSet] at hscore
  let E := {ω | R < ‖((n:ℝ)*A n ω,(n:ℝ)*B n ω)‖}
  let F := Z n ⁻¹' D k
  let H := {ω | 1/(k+1:ℝ)≤|W n ω|}
  have hsub : ∀ᵐ ω ∂P, ω∈{ω | m.estimate n ω ≠ if 0<Z n ω then B n ω else A n ω} → ω∈(E∪F)∪H := by
    filter_upwards [hm n hn,hsupp] with ω hfit hw
    rintro hbad
    by_contra hnot
    have hE : ‖((n:ℝ)*A n ω,(n:ℝ)*B n ω)‖≤R := le_of_not_gt (fun h ↦ hnot (Or.inl (Or.inl h)))
    have hF : |Z n ω| > 1/(k+1:ℝ) := by
      by_contra! hh
      exact hnot (Or.inl (Or.inr (abs_le.mp hh)))
    have hH : |W n ω| < 1/(k+1:ℝ) := lt_of_not_ge fun h ↦ hnot (Or.inr h)
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hA : |A n ω|≤R/(n:ℝ) := by
      have h := (norm_fst_le ((n:ℝ)*A n ω,(n:ℝ)*B n ω)).trans hE
      rw [Real.norm_eq_abs,abs_mul,abs_of_pos hn0] at h
      exact (le_div_iff₀ hn0).2 (by linarith only [h])
    have hB : |B n ω|≤R/(n:ℝ) := by
      have h := (norm_snd_le ((n:ℝ)*A n ω,(n:ℝ)*B n ω)).trans hE
      rw [Real.norm_eq_abs,abs_mul,abs_of_pos hn0] at h
      exact (le_div_iff₀ hn0).2 (by linarith only [h])
    let K := C*∑ i : Fin n,jumpVariationIncrement hL (R/(n:ℝ)) (s.obs i ω)
    have hK : 0≤K := mul_nonneg hC (Finset.sum_nonneg fun _ _ ↦ jumpVariationIncrement_nonneg hl (by positivity) _)
    have hshift : ∀ t∈Icc (A n ω) (B n ω),
      |(∑ i : Fin n,g (s.obs i ω-t))-(∑ i : Fin n,g (s.obs i ω))|≤K := by
      intro t ht
      have ht' : |t|≤R/(n:ℝ) := by
        apply abs_le.mpr
        exact ⟨((abs_le.mp hA).1).trans ht.1,ht.2.trans (abs_le.mp hB).2⟩
      exact jumpVariation_score_sum_bound hl hC hLip (fun i ↦ s.obs i ω) ht'
    have hpos : 0<Real.sqrt n := sqrt_pos.mpr hn0
    have hZ : Z n ω * Real.sqrt n=∑ i : Fin n,g (s.obs i ω) := by
      unfold Z normalizedScore
      rw [←Fin.sum_univ_eq_sum_range]
      simp only [smul_eq_mul]
      field_simp [hpos.ne']
    have hW : W n ω=K/Real.sqrt n := by unfold W K; rw [←Fin.sum_univ_eq_sum_range]
    rw [hW,abs_of_nonneg (div_nonneg hK hpos.le)] at hH
    have hsmall := (div_lt_iff₀ hpos).mp hH
    obtain ⟨p,hp,hopt⟩ := hfit
    have hsel := heldScale_contact_of_uniform_score hl hK s hn ω (fun i ↦ hw i) (m.estimate n ω) p hp hopt hshift
    dsimp only at hsel
    change (K < _ → m.estimate n ω=B n ω) ∧
      (_ < -K → m.estimate n ω=A n ω) at hsel
    by_cases hz : 0<Z n ω
    · rw [if_pos hz] at hbad
      apply hbad (hsel.1 ?_)
      rw [←hZ]
      rw [abs_of_pos hz] at hF
      exact hsmall.trans_le (mul_le_mul_of_nonneg_right hF.le hpos.le)
    · rw [if_neg hz] at hbad
      apply hbad (hsel.2 ?_)
      rw [←hZ]
      rw [abs_of_nonpos (le_of_not_gt hz)] at hF
      have hh := mul_le_mul_of_nonneg_right hF.le hpos.le
      linarith
  have hbound := (measure_mono_ae hsub).trans (measure_union_le (E∪F) H)
  have hsum : η/3+η/3+η/3=η := by
    rw [←ENNReal.add_div,←ENNReal.add_div]
    rw [←two_mul,←add_one_mul]
    norm_num
    rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
  exact hbound.trans_lt ((add_le_add_left (measure_union_le E F) _).trans_lt (hsum ▸ ENNReal.add_lt_add
    (ENNReal.add_lt_add htail hscore) hmod))

theorem heldScale_bv_contact_tails {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) {t : ℝ} (ht : 0≤t) :
    Tendsto (fun (n : ℕ) ↦ P.real {ω | t<(n:ℝ)*m.estimate n ω}) atTop (𝓝 (Real.exp (-t)/2)) ∧
    Tendsto (fun (n : ℕ) ↦ P.real {ω | (n:ℝ)*m.estimate n ω≤ -t}) atTop (𝓝 (Real.exp (-t)/2)) := by
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let Z := normalizedScore s g
  let A (n : ℕ) ω := (n:ℝ)*(1/l-sampleMax s n ω)
  let B (n : ℕ) ω := (n:ℝ)*(sampleMin s n ω+1/l)
  let H n := {ω | m.estimate n ω≠ if 0<Z n ω then sampleMin s n ω+1/l else sampleMax s n ω-1/l}
  let v := Var[g;boundedQuantileLaw 0 1 l].toNNReal
  have hv : v≠0 := (Real.toNNReal_pos.mpr (jumpLocationScore_moments (show 2<l by linarith)).2.2.2).ne'
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let := nullSingletonClass_gaussianReal (μ:=0) hv
  let := exp_nullSingleton (a:=1)
  have hH : Tendsto (fun n ↦ P (H n)) atTop (𝓝 0) := heldScale_bv_contact_probability hl s m hm
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (-1/l) (1/l) := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x∈Ioo (-1/l) (1/l)) measurableSet_Ioo.mem).mpr
    exact (bounded_support (m:=0) (s:=1) one_pos hL).mono fun x hx ↦ by
      simpa [leftEdge,rightEdge,neg_div] using hx
  have hAB : ∀ᶠ n in atTop,∀ᵐ ω ∂P,0<A n ω ∧ 0<B n ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    filter_upwards [hsupp] with ω hw
    have ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun j : Fin n ↦ s.obs j ω)).2
    have ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn (fun j : Fin n ↦ s.obs j ω)).2
    dsimp [A,B]
    rw [sampleMin_eq_fin s hn ω,sampleMax_eq_fin s hn ω,←hi,←hj]
    exact ⟨mul_pos (Nat.cast_pos.mpr hn) (sub_pos.mpr (hw j).2),
      mul_pos (Nat.cast_pos.mpr hn) (by linarith only [(hw i).1,show -1/l= -(1/l) by ring])⟩
  have hsel : ∀ (n : ℕ) ω,ω∉H n→
      (n:ℝ)*m.estimate n ω=if 0<Z n ω then B n ω else -A n ω := by
    intro n ω h
    have hh : m.estimate n ω=if 0<Z n ω then sampleMin s n ω+1/l else sampleMax s n ω-1/l := not_not.mp h
    rw [hh]
    split_ifs <;> dsimp [A,B] <;> ring
  have hLJ : TendstoInDistribution (fun n ω ↦ (B n ω,Z n ω)) atTop id (fun _ ↦ P)
      ((expMeasure 1).prod (gaussianReal 0 v)) := jumpLocationScore_left_joint (by linarith) s
  have hRJ : TendstoInDistribution (fun n ω ↦ (A n ω,-Z n ω)) atTop id (fun _ ↦ P)
      ((expMeasure 1).prod (gaussianReal 0 v)) := jumpLocationScore_right_joint (by linarith) s
  have hpos := jumpContact_rectangle hv hLJ (Ioi t) (Ioi 0) measurableSet_Ioi measurableSet_Ioi
    (by rw [frontier_Ioi]; exact measure_singleton _) (by rw [frontier_Ioi]; exact measure_singleton _)
  rw [exp_tail one_pos,if_pos ht,(gaussian_jump_half hv).1] at hpos
  simp only [one_mul,mul_one_div] at hpos
  have hneg := jumpContact_rectangle hv hRJ (Ici t) (Ici 0) measurableSet_Ici measurableSet_Ici
    (by rw [frontier_Ici]; exact measure_singleton _) (by rw [frontier_Ici]; exact measure_singleton _)
  have hex : (expMeasure 1).real (Ici t)=Real.exp (-t) := by
    rw [show Ici t=Ioi t∪{t} by ext x; simp [le_iff_lt_or_eq]]
    have heq : expMeasure 1 (Ioi t∪{t})=expMeasure 1 (Ioi t) := le_antisymm
      (by simpa using (measure_union_le (μ:=expMeasure 1) (Ioi t) {t})) (measure_mono subset_union_left)
    rw [measureReal_def,heq,←measureReal_def,exp_tail one_pos,if_pos ht,one_mul]
  rw [hex,(gaussian_jump_half hv).2,mul_one_div] at hneg
  constructor
  · apply contact_tail_transfer (H:=H) _ _ hH hpos
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      intro hh
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change t<(n:ℝ)*m.estimate n ω at hh
        rw [hsel n ω h] at hh
        by_cases hz : 0<Z n ω
        · exact ⟨by simpa [hz] using hh,hz⟩
        · rw [if_neg hz] at hh
          linarith [hw.1]
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      rintro ⟨hb,hz⟩
      change 0<Z n ω at hz
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change t<(n:ℝ)*m.estimate n ω
        rw [hsel n ω h,if_pos hz]
        exact hb
  · apply contact_tail_transfer (H:=H) _ _ hH hneg
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      intro hh
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change (n:ℝ)*m.estimate n ω≤ -t at hh
        rw [hsel n ω h] at hh
        by_cases hz : 0<Z n ω
        · rw [if_pos hz] at hh
          linarith [hw.2]
        · rw [if_neg hz] at hh
          exact ⟨show t≤A n ω from by linarith only [hh],show 0≤ -Z n ω from neg_nonneg.mpr (le_of_not_gt hz)⟩
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      rintro ⟨ha,hz⟩
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change (n:ℝ)*m.estimate n ω≤ -t
        have hz' : ¬0<Z n ω := by change 0≤ -Z n ω at hz; linarith
        rw [hsel n ω h,if_neg hz']
        exact neg_le_neg ha

/-- Actual held-scale location selection for every smooth non-uniform jump shape. -/
theorem heldScale_bv_contact_limit {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw := by
  apply distribution_of_tails (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul _)
  intro t
  rw [symmetricContactLaw_tail]
  by_cases ht : 0≤t
  · rw [if_pos ht]
    exact (heldScale_bv_contact_tails hl s m hm ht).1
  · rw [if_neg ht]
    have h := (heldScale_bv_contact_tails hl s m hm (t:= -t) (by linarith)).2
    have he (n : ℕ) : {ω | t<(n:ℝ)*m.estimate n ω} =
        {ω | (n:ℝ)*m.estimate n ω≤ t}ᶜ := by ext ω; simp [not_le]
    have ht := (tendsto_const_nhds (x:= (1:ℝ))).sub h
    rw [neg_neg] at ht
    apply ht.congr
    intro n
    change 1-P.real {ω | (n:ℝ)*m.estimate n ω≤ t}=_
    rw [show (fun ω ↦ (n:ℝ)*m.estimate n ω) ⁻¹' Ioi t={ω | t<(n:ℝ)*m.estimate n ω} by rfl,he,
      probReal_compl_eq_one_sub]
    exact (measurableSet_le ((m.measurable_estimate n).const_mul _) measurable_const)

end Asymptotics.TukeyLambdaRegular
end
