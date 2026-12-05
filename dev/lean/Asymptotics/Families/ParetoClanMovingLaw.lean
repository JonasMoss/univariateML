module

public import Asymptotics.Families.GB2LogLaw
public import Asymptotics.Families.GB2LocalDerivatives
public import Asymptotics.Families.LocalRootExtended
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Real Filter Topology
open scoped ENNReal

namespace Asymptotics.ParetoClanMoving

/-- The physical-excess law with a moving threshold. The beta pair is
lower, upper, so p=1 gives Pareto IV and p=q=1 gives Pareto III. -/
noncomputable def density (μ s γ p q x : ℝ) : ℝ :=
  if μ < x then exp (GB2LogLaw.logDensity (log s) γ p q (log (x-μ))-log (x-μ))
  else 0

theorem density_nonneg (μ s γ p q x : ℝ) : 0 ≤ density μ s γ p q x := by
  unfold density
  split_ifs <;> positivity

theorem density_pos {μ s γ p q x : ℝ} (hx : μ<x) : 0 < density μ s γ p q x := by
  rw [density,ite_eq_left hx]
  exact exp_pos _

theorem density_measurable (μ s γ p q : ℝ) : Measurable (density μ s γ p q) := by
  unfold density
  apply Measurable.ite (measurableSet_lt measurable_const measurable_id)
  · exact (((GB2LogLaw.measurable_logDensity (log s) γ p q).comp
      (Real.measurable_log.comp (measurable_id.sub_const μ))).sub
        (Real.measurable_log.comp (measurable_id.sub_const μ))).exp
  · exact measurable_const

theorem density_normalized (μ : ℝ) {s γ p q : ℝ} (hγ : 0<γ) (hp : 0<p) (hq : 0<q) :
    (∫⁻ x, ENNReal.ofReal (density μ s γ p q x))=1 := by
  let e (y : ℝ) := μ+exp y
  have he (y : ℝ) : HasDerivWithinAt e (exp y) univ y :=
    ((Real.hasDerivAt_exp y).const_add μ).hasDerivWithinAt
  have hi : InjOn e univ := by
    intro y _ z _ hz
    exact exp_injective (add_left_cancel hz)
  have hr : e '' univ = Ioi μ := by
    ext x
    constructor
    · rintro ⟨y,_,rfl⟩
      exact lt_add_of_pos_right μ (exp_pos y)
    · intro hx
      refine ⟨log (x-μ),mem_univ _,?_⟩
      unfold e
      rw [exp_log (sub_pos.mpr hx)]
      ring
  have heq (y : ℝ) : |exp y| *density μ s γ p q (e y) =
      exp (GB2LogLaw.logDensity (log s) γ p q y) := by
    have hy : μ<e y := lt_add_of_pos_right μ (exp_pos y)
    rw [abs_of_pos (exp_pos y),density,ite_eq_left hy]
    change exp y*exp (GB2LogLaw.logDensity (log s) γ p q
      (log (μ+exp y-μ))-log (μ+exp y-μ))=_
    rw [add_sub_cancel_left,log_exp,← exp_add]
    congr 1
    ring
  have h := lintegral_image_eq_lintegral_abs_deriv_mul MeasurableSet.univ
    (fun y _ ↦ he y) hi (fun x ↦ ENNReal.ofReal (density μ s γ p q x))
  rw [hr,Measure.restrict_univ] at h
  simp_rw [← ENNReal.ofReal_mul (abs_nonneg _),heq] at h
  rw [GB2LogLaw.density_normalized (log s) hγ hp hq] at h
  rw [← lintegral_indicator measurableSet_Ioi] at h
  convert h using 1
  apply lintegral_congr
  intro x
  by_cases hx : μ < x
  · simp [Set.indicator_of_mem (show x∈Ioi μ from hx)]
  · simp [density,hx]

theorem density_integrable (μ : ℝ) {s γ p q : ℝ} (hγ : 0<γ) (hp : 0<p) (hq : 0<q) :
    Integrable (density μ s γ p q) ∧ ∫ x, density μ s γ p q x=1 := by
  have hm := (density_measurable μ s γ p q).aestronglyMeasurable (μ:=volume)
  have hn := ae_of_all (volume : Measure ℝ) (density_nonneg μ s γ p q)
  have h := density_normalized μ (s:=s) hγ hp hq
  refine ⟨(lintegral_ofReal_ne_top_iff_integrable hm hn).mp (by rw [h]; simp),?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae hn hm,h]
  simp

noncomputable def law (μ s γ p q : ℝ) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density μ s γ p q x))

theorem law_probability (μ : ℝ) {s γ p q : ℝ} (hγ : 0<γ) (hp : 0<p) (hq : 0<q) :
    IsProbabilityMeasure (law μ s γ p q) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  exact density_normalized μ hγ hp hq


/-- The leading positive-gap power controls the physical density at the
lower endpoint, including the truth-edge exponent of all three families. -/
theorem density_edge_bound {μ s γ p q x : ℝ} (hx : μ<x)
    (hp : 0<p) (hq : 0<q) :
    density μ s γ p q x ≤
      exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s)*(x-μ)^(p*γ-1) := by
  unfold density
  rw [ite_eq_left hx,GB2LogLaw.logDensity_eq,Real.rpow_def_of_pos (sub_pos.mpr hx),
    ← exp_add]
  apply exp_le_exp.mpr
  have hlog : 0≤ log (1+exp (γ*(log (x-μ)-log s))) :=
    Real.log_nonneg (by linarith [exp_pos (γ*(log (x-μ)-log s))])
  nlinarith [mul_nonneg (add_nonneg hp.le hq.le) hlog]

theorem lower_edge_bound (μ : ℝ) {s γ p q t : ℝ} (ht : 0<t) (hp : 0<p) (hq : 0<q)
    (hreg : 1≤p*γ) :
    law μ s γ p q (Iic (μ+t)) ≤
      ENNReal.ofReal (exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s)*t^(p*γ)) := by
  let C := exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s)
  let B := ENNReal.ofReal (C*t^(p*γ-1))
  rw [law,withDensity_apply _ measurableSet_Iic,← lintegral_indicator measurableSet_Iic]
  have he : (Iic (μ+t)).indicator (fun x ↦ ENNReal.ofReal (density μ s γ p q x)) =
      (Ioc μ (μ+t)).indicator (fun x ↦ ENNReal.ofReal (density μ s γ p q x)) := by
    funext x
    by_cases hx : μ<x
    · by_cases ht' : x≤μ+t <;> simp [Set.mem_Ioc,Set.mem_Iic,hx,ht']
    · simp [Set.mem_Ioc,hx,density]
  rw [he,lintegral_indicator measurableSet_Ioc]
  calc
    _ ≤ ∫⁻ _ : ℝ in Ioc μ (μ+t), B := by
      apply lintegral_mono_ae
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      apply ENNReal.ofReal_le_ofReal
      calc
        _ ≤ C*(x-μ)^(p*γ-1) := density_edge_bound hx.1 hp hq
        _ ≤ _ := mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow (sub_pos.mpr hx.1).le (by linarith [hx.2]) (by linarith)) (exp_pos _).le
    _ = _ := by
      rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc,add_sub_cancel_left]
      unfold B C
      rw [← ENNReal.ofReal_mul (by positivity)]
      apply congrArg ENNReal.ofReal
      rw [mul_assoc,← Real.rpow_add_one ht.ne']
      congr 2
      ring

/-- All three Pareto-clan regular moving-threshold models have an
observation clearance wider than root-n, without assuming an abstract
edge-probability bound. -/
theorem clearance {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ s γ p q : ℝ} (hp : 0<p) (hq : 0<q)
    (hreg : 2<p*γ) (sample : IIDSample P (law μ s γ p q)) :
    ∃ a : ℕ → ℝ, (∀ n, 0<a n) ∧ Tendsto a atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*a n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n, sample.obs i w≤μ+a n}) atTop (𝓝 0) := by
  have h := (div_lt_iff₀ (show 0<p*γ by linarith)).mpr (show 1<(1/2:ℝ)*(p*γ) by linarith)
  obtain ⟨β,hβ,hβ'⟩ := exists_between h
  apply LocalRootExtended.polynomial_clearance sample
    (C:=exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s)) (α:=p*γ) (β:=β)
    (exp_pos _).le ((div_pos one_pos (by linarith : 0<p*γ)).trans hβ)
    ((div_lt_iff₀ (by linarith : 0<p*γ)).mp hβ) hβ'
  exact fun t ht ↦ lower_edge_bound μ ht hp hq (by linarith)


/-- Positive-part power formula. The strict regular edge condition
makes the density, unlike the logarithm, continuous across its moving
support boundary. -/
theorem density_eq {μ s γ p q x : ℝ} (hs : 0<s) (_hγ : 0<γ) (hreg : 1<p*γ) :
    density μ s γ p q x =
      exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s) *
        (max (x-μ) 0)^(p*γ-1) /
          (1+s^(-γ)*(max (x-μ) 0)^γ)^(p+q) := by
  by_cases hx : μ<x
  · have hd := sub_pos.mpr hx
    rw [density,ite_eq_left hx,max_eq_left hd.le,GB2LogLaw.logDensity_eq]
    have hpow : exp (γ*(log (x-μ)-log s))=s^(-γ)*(x-μ)^γ := by
      rw [← Real.log_div hd.ne' hs.ne',mul_comm γ,← Real.rpow_def_of_pos (div_pos hd hs),
        Real.div_rpow hd.le hs.le,Real.rpow_neg hs.le,div_eq_mul_inv,mul_comm]
    rw [hpow]
    have hden : 0<1+s^(-γ)*(x-μ)^γ := by positivity
    rw [Real.rpow_def_of_pos (y:=p+q) hden,
      Real.rpow_def_of_pos (y:=p*γ-1) hd,← exp_add,← exp_sub]
    congr 1
    ring
  · have hd : x-μ≤0 := sub_nonpos.mpr (le_of_not_gt hx)
    rw [density,ite_eq_right hx,max_eq_right hd,Real.zero_rpow (sub_pos.mpr hreg).ne']
    simp

abbrev Param := ℝ × GB2.Parameter

def domain : Set Param := {w | w.2∈GB2.domain ∧ 2<w.2 1*w.2 0}

noncomputable def D (x : ℝ) (w : Param) : ℝ :=
  density w.1 (w.2 3) (w.2 0) (w.2 1) (w.2 2) x

theorem isOpen_domain : IsOpen domain := by
  exact (GB2.isOpen_domain.preimage continuous_snd).inter
    (isOpen_lt continuous_const
      (((PiLp.continuous_apply 2 _ 1).comp continuous_snd).mul
        ((PiLp.continuous_apply 2 _ 0).comp continuous_snd)))

theorem continuous_density {w : Param} (hw : w∈domain) :
    Continuous (fun x ↦ D x w) := by
  have hz : 1<w.2 1*w.2 0 := by linarith [hw.2]
  have hγ := hw.1.1
  have hs := hw.1.2.2.2
  have he (x : ℝ) := density_eq (μ:=w.1) (x:=x) (q:=w.2 2) hs hγ hz
  simp_rw [D,he]
  have H : Continuous (fun x : ℝ ↦ max (x-w.1) 0) := (continuous_id.sub continuous_const).max continuous_const
  apply Continuous.div
  · exact continuous_const.mul (H.rpow_const (fun _ ↦ Or.inr (by linarith)))
  · apply (continuous_const.add (continuous_const.mul
      (H.rpow_const (fun _ ↦ Or.inr hγ.le)))).rpow_const
    intro x
    apply Or.inl
    change 1+(w.2 3)^(-w.2 0)*(max (x-w.1) 0)^(w.2 0) ≠ 0
    have hh : 0≤(w.2 3)^(-w.2 0)*(max (x-w.1) 0)^(w.2 0) :=
      mul_nonneg (Real.rpow_nonneg hs.le _) (Real.rpow_nonneg (le_max_right _ _) _)
    linarith
  · intro x
    exact (Real.rpow_pos_of_pos (by positivity) _).ne'

theorem continuousOn_logBeta :
    ContinuousOn (fun w : Param ↦ UnivariateML.Beta.logBeta (w.2 1,w.2 2)) domain := by
  have h (i : Fin 4) : Continuous (fun w : Param ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  apply ContinuousOn.congr (f:=fun w : Param ↦
    log (Real.Gamma (w.2 1))+log (Real.Gamma (w.2 2))-log (Real.Gamma (w.2 1+w.2 2)))
  · have hG {f : Param → ℝ} (hf : Continuous f) (hp : ∀ w∈domain,0<f w) :
        ContinuousOn (fun w ↦ log (Gamma (f w))) domain := by
      intro w hw
      exact (((Real.hasDerivAt_Gamma_of_pos (hp w hw)).continuousAt.log
        (Gamma_pos_of_pos (hp w hw)).ne').comp hf.continuousAt).continuousWithinAt
    exact ((hG (h 1) (fun w hw ↦ hw.1.2.1)).add
      (hG (h 2) (fun w hw ↦ hw.1.2.2.1))).sub
      (hG ((h 1).add (h 2)) (fun w hw ↦ add_pos hw.1.2.1 hw.1.2.2.1))
  · intro w hw
    exact (BetaPrime.logBeta_eq hw.1.2.1 hw.1.2.2.1)

theorem continuousOn_parameter (x : ℝ) : ContinuousOn (D x) domain := by
  have h (i : Fin 4) : Continuous (fun w : Param ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have H : Continuous (fun w : Param ↦ max (x-w.1) 0) :=
    (continuous_const.sub continuous_fst).max continuous_const
  have hβ := continuousOn_logBeta
  have hlogγ : ContinuousOn (fun w : Param ↦ log (w.2 0)) domain :=
    (h 0).continuousOn.log (fun w hw ↦ hw.1.1.ne')
  have hlogs : ContinuousOn (fun w : Param ↦ log (w.2 3)) domain :=
    (h 3).continuousOn.log (fun w hw ↦ hw.1.2.2.2.ne')
  have hc := Real.continuous_exp.comp_continuousOn
    ((hlogγ.sub hβ).sub (((h 1).mul (h 0)).continuousOn.mul hlogs))
  have hm : ContinuousOn (fun w : Param ↦ w.2 1*w.2 0-1) domain :=
    (((h 1).mul (h 0)).sub continuous_const).continuousOn
  have hpow : ContinuousOn (fun w : Param ↦ (max (x-w.1) 0)^(w.2 1*w.2 0-1)) domain :=
    H.continuousOn.rpow hm (fun w hw ↦ Or.inr (by linarith [hw.2]))
  have hsγ : ContinuousOn (fun w : Param ↦ (w.2 3)^(-w.2 0)) domain :=
    (h 3).continuousOn.rpow (h 0).neg.continuousOn (fun w hw ↦ Or.inl hw.1.2.2.2.ne')
  have hxγ : ContinuousOn (fun w : Param ↦ (max (x-w.1) 0)^(w.2 0)) domain :=
    H.continuousOn.rpow (h 0).continuousOn (fun w hw ↦ Or.inr hw.1.1)
  have hden := (continuousOn_const.add (hsγ.mul hxγ) : ContinuousOn
    (fun w : Param ↦ 1+(w.2 3)^(-w.2 0)*(max (x-w.1) 0)^(w.2 0)) domain)
  have hdenpos (w : Param) (hw : w∈domain) :
      0<1+(w.2 3)^(-w.2 0)*(max (x-w.1) 0)^(w.2 0) := by
    have hh := mul_nonneg (Real.rpow_nonneg hw.1.2.2.2.le (-w.2 0))
      (Real.rpow_nonneg (le_max_right (x-w.1) 0) (w.2 0))
    linarith
  have hD := hden.rpow ((h 1).add (h 2)).continuousOn (fun w hw ↦ Or.inl (hdenpos w hw).ne')
  apply (hc.mul hpow |>.div hD (fun w hw ↦ (Real.rpow_pos_of_pos (hdenpos w hw) _).ne')).congr
  intro w hw
  exact density_eq hw.1.2.2.2 hw.1.1 (by linarith [hw.2])


/-- The density is identifiable in physical coordinates, including the
threshold. Different thresholds cannot have the same positive support;
on equal thresholds the GB2 log-observation identification applies. -/
theorem identifiable {w v : Param} (hw : w∈domain) (hv : v∈domain)
    (he : (fun x ↦ D x w) =ᵐ[volume] fun x ↦ D x v) : w=v := by
  have h := Measure.eq_of_ae_eq he (continuous_density hw) (continuous_density hv)
  have hμ : w.1=v.1 := by
    by_contra hne
    rcases lt_or_gt_of_ne hne with hlt|hlt
    · let x := (w.1+v.1)/2
      have hx : w.1<x := by dsimp [x]; linarith
      have hx' : ¬ v.1<x := by dsimp [x]; linarith
      have hh := congrFun h x
      unfold D at hh
      rw [density,ite_eq_left hx,density,ite_eq_right hx'] at hh
      exact (exp_pos _).ne' hh
    · let x := (w.1+v.1)/2
      have hx : ¬ w.1<x := by dsimp [x]; linarith
      have hx' : v.1<x := by dsimp [x]; linarith
      have hh := congrFun h x
      unfold D at hh
      rw [density,ite_eq_right hx,density,ite_eq_left hx'] at hh
      exact (exp_pos _).ne' hh.symm
  refine Prod.ext hμ (GB2.identifiable hw.1 hv.1 ?_)
  funext y
  have hx : w.1<w.1+exp y := lt_add_of_pos_right _ (exp_pos _)
  have hx' : v.1<w.1+exp y := by rwa [← hμ]
  have hh := congrFun h (w.1+exp y)
  unfold D at hh
  rw [density,ite_eq_left hx,density,ite_eq_left hx',← hμ,add_sub_cancel_left,log_exp] at hh
  have heq := exp_injective hh
  change GB2.logDensity y w.2-y=GB2.logDensity y v.2-y at heq
  linarith

/-- Physical observations are the translated exponentials of normalized
GB2 log observations, with exactly the density specified above. -/
theorem law_eq_map (μ s γ p q : ℝ) :
    law μ s γ p q = (GB2LogLaw.law (log s) γ p q).map (fun y ↦ μ+exp y) := by
  let e (y : ℝ) := μ+exp y
  have hem : Measurable e := measurable_const.add Real.measurable_exp
  have hei : Function.Injective e := fun y z hz ↦ exp_injective (add_left_cancel hz)
  have her : range e=Ioi μ := by
    ext x
    constructor
    · rintro ⟨y,rfl⟩
      exact lt_add_of_pos_right _ (exp_pos _)
    · intro hx
      refine ⟨log (x-μ),?_⟩
      unfold e
      rw [exp_log (sub_pos.mpr hx)]
      ring
  apply Measure.ext
  intro S hS
  let T := e ⁻¹' S
  have hT : MeasurableSet T := hem hS
  rw [Measure.map_apply hem hS,law,GB2LogLaw.law,withDensity_apply _ hS,withDensity_apply _ hT]
  have hset : e '' T=S∩Ioi μ := by rw [image_preimage_eq_inter_range,her]
  have hder (y : ℝ) : HasDerivWithinAt e (exp y) T y :=
    ((Real.hasDerivAt_exp y).const_add μ).hasDerivWithinAt
  have h := lintegral_image_eq_lintegral_abs_deriv_mul hT
    (fun y _ ↦ hder y) hei.injOn (fun x ↦ ENNReal.ofReal (density μ s γ p q x))
  rw [hset] at h
  have he (y : ℝ) : ENNReal.ofReal |exp y| * ENNReal.ofReal (density μ s γ p q (e y)) =
      ENNReal.ofReal (exp (GB2LogLaw.logDensity (log s) γ p q y)) := by
    rw [← ENNReal.ofReal_mul (abs_nonneg _),abs_of_pos (exp_pos _),density,
      ite_eq_left (show μ<e y from lt_add_of_pos_right _ (exp_pos _))]
    unfold e
    rw [add_sub_cancel_left,log_exp,← exp_add]
    congr 2
    ring
  simp_rw [he] at h
  rw [← h]
  rw [← lintegral_indicator hS,← lintegral_indicator (hS.inter measurableSet_Ioi)]
  apply lintegral_congr
  intro x
  by_cases hx : μ<x
  · by_cases hxs : x∈S <;> simp [Set.mem_inter_iff,hx,hxs]
  · simp [Set.mem_inter_iff,density,hx]

theorem truth_log_integrable {w : Param} (hw : w∈domain) :
    Integrable (fun x ↦ log (D x w)) (law w.1 (w.2 3) (w.2 0) (w.2 1) (w.2 2)) := by
  rw [law_eq_map]
  have hm : Measurable (fun x ↦ log (D x w)) :=
    Real.measurable_log.comp (continuous_density hw).measurable
  have hmap : Measurable (fun y : ℝ ↦ w.1+exp y) := measurable_const.add Real.measurable_exp
  rw [integrable_map_measure hm.aestronglyMeasurable hmap.aemeasurable]
  have hy : Integrable (fun y : ℝ ↦ y) (GB2.law w.2) :=
    integrable_of_mem_interior_integrableExpSet
      (GB2LogLaw.expSet_interior _ hw.1.1 hw.1.2.1 hw.1.2.2.1)
  apply ((GB2.integrable_logDensity hw.1 hw.1).sub hy).congr
  filter_upwards [] with y
  change GB2.logDensity y w.2-y = log (D (w.1+exp y) w)
  rw [D,density,ite_eq_left (lt_add_of_pos_right _ (exp_pos _)),
    add_sub_cancel_left,log_exp,log_exp]
  rfl


theorem density_tail_bound {μ s γ p q x : ℝ} (hx : μ<x)
    (hp : 0<p) (hq : 0<q) :
    density μ s γ p q x ≤
      exp (log γ-UnivariateML.Beta.logBeta (p,q)+q*γ*log s)*(x-μ)^(-q*γ-1) := by
  unfold density
  rw [ite_eq_left hx,GB2LogLaw.logDensity_eq,Real.rpow_def_of_pos (sub_pos.mpr hx),
    ← exp_add]
  apply exp_le_exp.mpr
  have hlog : γ*(log (x-μ)-log s)≤log (1+exp (γ*(log (x-μ)-log s))) := by
    nth_rw 1 [← log_exp (γ*(log (x-μ)-log s))]
    exact Real.log_le_log (exp_pos _) (by linarith)
  nlinarith [mul_nonneg (add_nonneg hp.le hq.le) (sub_nonneg.mpr hlog)]

/-- A deterministic integrable envelope valid on a compact regular
rectangle. The first coefficient bound is for the lower edge, the
second for the long upper tail. -/
theorem density_envelope_of_bounds {K : Set Param} (hKD : K⊆domain)
    {M C ε : ℝ} (hM : 1≤M) (hC : 0≤C) (hε : 0<ε)
    (hμ : ∀ w∈K, |w.1|≤M)
    (hcoef₁ : ∀ w∈K, exp (log (w.2 0)-UnivariateML.Beta.logBeta (w.2 1,w.2 2)
      -w.2 1*w.2 0*log (w.2 3))≤C)
    (hcoef₂ : ∀ w∈K, exp (log (w.2 0)-UnivariateML.Beta.logBeta (w.2 1,w.2 2)
      +w.2 2*w.2 0*log (w.2 3))≤C)
    (hrate : ∀ w∈K, ε≤w.2 2*w.2 0) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x,0≤G x) ∧ Integrable G ∧
      ∀ x w, w∈K → D x w≤G x := by
  let B := 2*M+2
  let G : ℝ → ℝ := (Icc (-M) B).indicator (fun _ ↦ C) +
    (Ioi B).indicator (fun x ↦ C*(2:ℝ)^(1+ε)*x^(-ε-1))
  have hB : 0 < B := by dsimp [B]; linarith
  have h1 : Integrable ((Icc (-M) B).indicator (fun _ : ℝ ↦ C)) := by
    rw [integrable_indicator_iff measurableSet_Icc]
    exact integrableOn_const measure_Icc_lt_top.ne
  have h2 : Integrable ((Ioi B).indicator (fun x : ℝ ↦ C*(2:ℝ)^(1+ε)*x^(-ε-1))) := by
    rw [integrable_indicator_iff measurableSet_Ioi]
    exact (integrableOn_Ioi_rpow_of_lt (by linarith : -ε-1< -1) hB).const_mul _
  have hGn (x : ℝ) : 0≤G x := by
    unfold G
    apply add_nonneg
    · exact indicator_nonneg (fun _ _ ↦ hC) _
    · exact indicator_nonneg (fun y hy ↦
        mul_nonneg (mul_nonneg hC (Real.rpow_nonneg (by norm_num) _))
          (Real.rpow_nonneg (hB.trans hy).le _)) _
  refine ⟨G,?_,hGn,h1.add h2,?_⟩
  · apply (measurable_const.indicator measurableSet_Icc).add
    have htail : Measurable (fun x : ℝ ↦ C*(2:ℝ)^(1+ε)*exp (log x*(-ε-1))) :=
      measurable_const.mul ((Real.measurable_log.mul_const _).exp)
    convert htail.indicator (measurableSet_Ioi : MeasurableSet (Ioi B)) using 1
    ext x
    by_cases hx : x∈Ioi B
    · simp only [Set.indicator_of_mem hx]
      rw [Real.rpow_def_of_pos (hB.trans hx)]
    · simp [Set.indicator_of_notMem hx]
  intro x w hw
  have hwd := hKD hw
  have hμw := abs_le.mp (hμ w hw)
  by_cases hx : w.1<x
  · have hd := sub_pos.mpr hx
    have hlower := density_edge_bound (s:=w.2 3) (γ:=w.2 0) (p:=w.2 1) (q:=w.2 2)
      hx hwd.1.2.1 hwd.1.2.2.1
    have hupper := density_tail_bound (s:=w.2 3) (γ:=w.2 0) (p:=w.2 1) (q:=w.2 2)
      hx hwd.1.2.1 hwd.1.2.2.1
    by_cases hxB : x≤B
    · have hG : G x=C := by
        unfold G
        simp [Set.indicator_of_mem (show x∈Icc (-M) B from ⟨hμw.1.trans hx.le,hxB⟩),
          Set.indicator_of_notMem (show x∉Ioi B from not_lt.mpr hxB)]
      rw [hG]
      unfold D
      by_cases hd1 : x-w.1≤1
      · exact hlower.trans ((mul_le_mul_of_nonneg_left
          (Real.rpow_le_one hd.le hd1 (by linarith [hwd.2])) (exp_pos _).le).trans
            (by simpa using hcoef₁ w hw))
      · exact hupper.trans ((mul_le_mul_of_nonneg_left
          (Real.rpow_le_one_of_one_le_of_nonpos (le_of_not_ge hd1) (by
            have hh := hrate w hw; linarith)) (exp_pos _).le).trans
            (by simpa using hcoef₂ w hw))
    · have hxB' : B<x := lt_of_not_ge hxB
      have hG : G x=C*(2:ℝ)^(1+ε)*x^(-ε-1) := by
        unfold G
        simp [Set.indicator_of_notMem (show x∉Icc (-M) B from fun h ↦ hxB h.2),
          Set.indicator_of_mem (show x∈Ioi B from hxB')]
      have hd1 : 1≤x-w.1 := by dsimp [B] at hxB'; linarith
      have hx2 : x/2≤x-w.1 := by dsimp [B] at hxB'; linarith
      have hxpos : 0<x := hB.trans hxB'
      rw [hG]
      unfold D
      calc
        _ ≤ _ := hupper
        _ ≤ C*(x-w.1)^(-w.2 2*w.2 0-1) :=
          mul_le_mul_of_nonneg_right (hcoef₂ w hw) (Real.rpow_nonneg hd.le _)
        _ ≤ C*(x-w.1)^(-ε-1) := mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow_of_exponent_le hd1 (by have hh := hrate w hw; linarith)) hC
        _ ≤ C*(x/2)^(-ε-1) := mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow_of_nonpos (by positivity) hx2 (by linarith)) hC
        _ = _ := by
          rw [Real.div_rpow hxpos.le (by norm_num)]
          rw [show -ε-1= -(1+ε) by ring]
          rw [Real.rpow_neg (by norm_num : 0≤(2:ℝ))]
          simp [div_eq_mul_inv,mul_comm,mul_left_comm]
  · unfold D
    rw [density,ite_eq_right hx]
    exact hGn x


theorem density_envelope {K : Set Param} (hK : IsCompact K) (hn : K.Nonempty) (hKD : K⊆domain) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x,0≤G x) ∧ Integrable G ∧
      ∀ x w, w∈K → D x w≤G x := by
  have h (i : Fin 4) : Continuous (fun w : Param ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  obtain ⟨u,hu,hu'⟩ := hK.exists_isMaxOn hn
    (continuous_fst.abs.continuousOn : ContinuousOn (fun w : Param ↦ |w.1|) K)
  obtain ⟨v,hv,hv'⟩ := hK.exists_isMinOn hn (((h 2).mul (h 0)).continuousOn)
  have hvpos : 0<v.2 2*v.2 0 := mul_pos (hKD hv).1.2.2.1 (hKD hv).1.1
  have hlogγ : ContinuousOn (fun w : Param ↦ log (w.2 0)) domain :=
    (h 0).continuousOn.log (fun w hw ↦ hw.1.1.ne')
  have hlogs : ContinuousOn (fun w : Param ↦ log (w.2 3)) domain :=
    (h 3).continuousOn.log (fun w hw ↦ hw.1.2.2.2.ne')
  have hc₁ := Real.continuous_exp.comp_continuousOn
    ((hlogγ.sub continuousOn_logBeta).sub (((h 1).mul (h 0)).continuousOn.mul hlogs))
  have hc₂ := Real.continuous_exp.comp_continuousOn
    ((hlogγ.sub continuousOn_logBeta).add (((h 2).mul (h 0)).continuousOn.mul hlogs))
  obtain ⟨z,hz,hz'⟩ := hK.exists_isMaxOn hn (hc₁.mono hKD)
  obtain ⟨t,ht,ht'⟩ := hK.exists_isMaxOn hn (hc₂.mono hKD)
  let C₁ := exp (log (z.2 0)-UnivariateML.Beta.logBeta (z.2 1,z.2 2)-z.2 1*z.2 0*log (z.2 3))
  let C₂ := exp (log (t.2 0)-UnivariateML.Beta.logBeta (t.2 1,t.2 2)+t.2 2*t.2 0*log (t.2 3))
  have hC : 0≤max C₁ C₂ := (exp_pos _).le.trans (le_max_left _ _)
  apply density_envelope_of_bounds hKD (M:=max 1 |u.1|) (C:=max C₁ C₂)
    (ε:=v.2 2*v.2 0) (le_max_left _ _) hC hvpos
  · exact fun w hw ↦ (hu' hw).trans (le_max_right _ _)
  · exact fun w hw ↦ (hz' hw).trans (le_max_left _ _)
  · exact fun w hw ↦ (ht' hw).trans (le_max_right _ _)
  · exact fun w hw ↦ hv' hw

theorem exists_compact_neighborhood {w : Param} (hw : w∈domain) :
    ∃ K : Set Param, IsCompact K ∧ K⊆domain ∧ w∈interior K := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds hw)
  refine ⟨Metric.closedBall w (r/2),isCompact_closedBall _ _,?_,?_⟩
  · exact subset_trans (Metric.closedBall_subset_ball (by linarith)) hsub
  · apply interior_mono (Metric.ball_subset_closedBall (x:=w) (ε:=r/2))
    rw [Metric.isOpen_ball.interior_eq]
    exact Metric.mem_ball_self (by positivity)

end Asymptotics.ParetoClanMoving
end
