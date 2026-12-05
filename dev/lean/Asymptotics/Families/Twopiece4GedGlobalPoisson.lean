module
public import Asymptotics.Families.Twopiece4GedPathLaw
public import Asymptotics.Families.RateupMarkedArgmax
import Mathlib.Analysis.SpecificLimits.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedGlobalPoisson
open Twopiece4UniformSoftmin Twopiece4GedPathLaw

noncomputable def globalProfile (z : Z) (τ : ℝ) :=
  edgeProfile (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ

theorem globalProfile_eq {z : Z} (hw : z.1∈goodTail) (hz : 0<z.2.2)
    {R : ℝ} (hR : 0<R) (τ : Icc (0:ℝ) R) :
    poissonPath R hR z τ=globalProfile z τ := by
  unfold poissonPath
  rw [dite_eq_left hw,trianglePath_eval _ _ _ _ (show z.2.1<z.2.1+z.2.2 by linarith)]
  rfl

theorem upper_linear {w : ℕ→ℝ}
    (hw : Tendsto (fun i : ℕ ↦ offset w i/(i:ℝ)) atTop (𝓝 1)) :
    ∃ D≥0,∀ i,offset w i≤D+(5/4:ℝ)*i := by
  obtain ⟨N,hN⟩ := eventually_atTop.1 (hw.eventually (Iio_mem_nhds (by norm_num : (1:ℝ)<5/4)))
  let D := ∑ j∈Finset.range (max 1 N),offset w j
  refine ⟨D,Finset.sum_nonneg fun i _ ↦ offset_nonneg w i,fun i ↦ ?_⟩
  by_cases hi : max 1 N ≤ i
  · have hi0 : 0<(i:ℝ) := Nat.cast_pos.mpr (by omega)
    have h := (div_lt_iff₀ hi0).mp (hN i ((le_max_right _ _).trans hi))
    linarith [show 0≤D from Finset.sum_nonneg fun j _ ↦ offset_nonneg w j]
  · have hh : offset w i≤D := Finset.single_le_sum (fun j _ ↦ offset_nonneg w j)
      (Finset.mem_range.mpr (lt_of_not_ge hi))
    linarith [show 0≤(5/4:ℝ)*i by positivity]

/-- A geometrically summed lower bound for the limiting shot noise.
The rate-one arrival process eventually gives at least 3τ/4 mass
at large temperatures. -/
theorem shot_lower {z : Z} (hw : z.1∈goodTail) (hz : 0<z.2.2)
    (haverage : Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ τ : ℝ in atTop, 3/4*τ≤1+tail (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ := by
  obtain ⟨D,hD,hD'⟩ := upper_linear haverage
  let C := z.2.2+D
  have hC : 0<C := by dsimp [C]; linarith
  have hlim : Tendsto (fun τ : ℝ ↦ exp (-C/τ)) atTop (𝓝 1) := by
    have h := (tendsto_inv_atTop_zero.const_mul (-C))
    have hh := continuous_exp.continuousAt.tendsto.comp h
    simpa only [Function.comp_def,div_eq_mul_inv,neg_mul,mul_zero,neg_zero,exp_zero] using hh
  filter_upwards [eventually_gt_atTop (0:ℝ),hlim.eventually (Ioi_mem_nhds (by norm_num : (15/16:ℝ)<1))] with τ ht hC'
  let q := exp (-(5/4:ℝ)/τ)
  have hq : 0<q := exp_pos _
  have hq' : q<1 := exp_lt_one_iff.mpr (by exact div_neg_of_neg_of_pos (by norm_num) ht)
  have hs : Summable (fun i ↦ exp ((z.2.1-(z.2.1+z.2.2+offset z.1 i))/τ)) := by
    convert (offset_summable hw ht).mul_left (exp (-z.2.2/τ)) using 1
    ext i
    rw [← exp_add]
    congr 1
    ring
  have hgeom : Summable (fun i : ℕ ↦ exp (-C/τ)*q^i) :=
    (summable_geometric_of_lt_one hq.le hq').mul_left _
  have hbound : exp (-C/τ)/(1-q)≤tail (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ := by
    rw [tail]
    simp only [ite_eq_right ht.ne']
    have h := hgeom.tsum_le_tsum (fun i ↦ by
      dsimp [q]
      rw [← exp_nat_mul,← exp_add]
      apply exp_le_exp.mpr
      have hd := div_le_div_of_nonneg_right (hD' i) ht.le
      dsimp [C]
      field_simp [ht.ne'] at hd ⊢
      linarith) hs
    rw [tsum_mul_left,tsum_geometric_of_lt_one hq.le hq',← div_eq_mul_inv] at h
    exact h
  have hd : 0<1-q := sub_pos.mpr hq'
  have hqbound : 1-q≤(5/4:ℝ)/τ := by
    have h := add_one_le_exp (-(5/4:ℝ)/τ)
    dsimp [q]
    rw [neg_div] at h ⊢
    norm_num at h ⊢
    linarith
  have hl : 3/4*τ≤exp (-C/τ)/(1-q) := by
    apply (le_div_iff₀ hd).2
    have hh := mul_le_mul_of_nonneg_left hqbound (by positivity : 0≤3/4*τ)
    rw [show (3/4:ℝ)*τ*(5/4/τ)=15/16 by field_simp [ht.ne']; ring] at hh
    exact hh.trans (le_of_lt hC')
  linarith [hl.trans hbound,tail_nonneg (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ]

/-- The profiled Poisson contrast is eventually strictly below the
hard trace. This supplies global, rather than merely window, existence. -/
theorem eventual_below_zero {z : Z} (hw : z.1∈goodTail) (hz : 0<z.2.2)
    (haverage : Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ τ : ℝ in atTop,globalProfile z τ<globalProfile z 0 := by
  filter_upwards [shot_lower hw hz haverage,eventually_gt_atTop (0:ℝ)] with τ hτ ht
  have hh : log (3/4*τ)≤log (1+tail (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ) :=
    log_le_log (by positivity) hτ
  rw [log_mul (by norm_num : (3/4:ℝ)≠0) ht.ne'] at hh
  have hgap : eulerMascheroniConstant-1<log (3/4:ℝ) := by
    have h := log_lt_sub_one_of_pos (by norm_num : 0<(4/3:ℝ)) (by norm_num : (4/3:ℝ)≠1)
    have he : log (3/4:ℝ)= -log (4/3:ℝ) := by rw [show (3/4:ℝ)=(4/3)⁻¹ by norm_num,log_inv]
    linarith [eulerMascheroniConstant_lt_two_thirds]
  have he := mul_lt_mul_of_pos_right hgap ht
  rw [globalProfile,globalProfile,edgeProfile_zero,edgeProfile]
  nlinarith [mul_le_mul_of_nonneg_left hh ht.le]


/-- Use the existing measurable compact argmax selector, transported
to [0,R] by a continuous clamping map. -/
theorem selector_exists (R : ℝ) (hR : 0<R) :
    ∃ a : C(↑(Icc (0:ℝ) R),ℝ)→↑(Icc (0:ℝ) R),Measurable a ∧
      ∀ f : C(↑(Icc (0:ℝ) R),ℝ),IsMaxOn (f:↑(Icc (0:ℝ) R)→ℝ) univ (a f) := by
  let clamp (t : ℝ) : ↑(Icc (0:ℝ) R) := ⟨max 0 (min R t),⟨le_max_left _ _,
    max_le hR.le (min_le_left _ _)⟩⟩
  have hc : Continuous clamp := (continuous_const.max (continuous_const.min continuous_id)).subtype_mk _
  have hF : Continuous (fun z : C(↑(Icc (0:ℝ) R),ℝ)×ℝ ↦ z.1 (clamp z.2)) :=
    continuous_eval.comp (continuous_fst.prodMk (hc.comp continuous_snd))
  obtain ⟨b,hb,hbmax⟩ := exists_measurable_argmax_on_compact (F:=fun f : C(↑(Icc (0:ℝ) R),ℝ) ↦ fun t ↦ f (clamp t)) isCompact_Icc
    ⟨0,left_mem_Icc.mpr hR.le⟩ hF
  refine ⟨fun f ↦ ⟨b f,(hbmax f).1⟩,hb.subtype_mk,?_⟩
  intro f t _
  have h := (hbmax f).2 t.property
  have hcl (u : ℝ) (hu : u∈Icc (0:ℝ) R) : (clamp u:ℝ)=u := by
    simp [clamp,min_eq_right hu.2,max_eq_right hu.1]
  have he : clamp (t:ℝ)=t := Subtype.ext (hcl _ t.property)
  have he' : clamp (b f)=⟨b f,(hbmax f).1⟩ := Subtype.ext (hcl _ (hbmax f).1)
  change f (clamp t)≤f (clamp (b f)) at h
  rwa [he,he'] at h

noncomputable def selector (R : ℝ) (hR : 0<R) := (selector_exists R hR).choose

theorem selector_measurable (R : ℝ) (hR : 0<R) : Measurable (selector R hR) :=
  (selector_exists R hR).choose_spec.1

theorem selector_max (R : ℝ) (hR : 0<R) (f : C(↑(Icc (0:ℝ) R),ℝ)) :
    IsMaxOn f univ (selector R hR f) := (selector_exists R hR).choose_spec.2 f

theorem poisson_good : ∀ᵐ z ∂law,z.1∈goodTail ∧ 0<z.2.2 ∧
    Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1) := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have htail : ∀ᵐ z ∂law,z.1∈goodTail := by
    unfold law
    apply (Measure.ae_prod_iff_ae_ae (goodTail_measurable.preimage measurable_fst)).2
    exact goodTail_ae.mono fun _ hw ↦ ae_of_all _ fun _ ↦ hw
  have hpos : ∀ᵐ z ∂law,0<z.2.2 := by
    unfold law
    apply (Measure.ae_prod_iff_ae_ae (measurableSet_lt measurable_const measurable_snd.snd)).2
    apply ae_of_all
    intro w
    apply (Measure.ae_prod_iff_ae_ae (measurableSet_lt measurable_const measurable_snd)).2
    exact ae_of_all _ fun _ ↦ TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure 1))
  have hmean : ∀ᵐ z ∂law,Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1) := by
    have hm : MeasurePreserving (Prod.fst : Z→ℕ→ℝ) law stdExpSpace := by
      constructor
      · exact measurable_fst
      · unfold law; simp
    exact hm.quasiMeasurePreserving.ae offset_average_ae
  filter_upwards [htail,hpos,hmean] with z hz hp hm
  exact ⟨hz,hp,hm⟩

theorem global_unique_ae : ∀ᵐ z ∂law,∃ t≥0,IsMaxOn (globalProfile z) (Ici 0) t ∧
    ∀ u≥0,IsMaxOn (globalProfile z) (Ici 0) u→u=t := by
  have huniq : ∀ᵐ z ∂law,∀ k : ℕ,∀ a b : ↑(Icc (0:ℝ) ((k:ℝ)+1)),
      IsMaxOn (poissonPath ((k:ℝ)+1) (by positivity) z) univ a →
      IsMaxOn (poissonPath ((k:ℝ)+1) (by positivity) z) univ b → a=b := by
    apply ae_all_iff.2
    intro k
    exact poissonPath_unique ((k:ℝ)+1) (by positivity)
  filter_upwards [poisson_good,huniq] with z hz hu
  obtain ⟨B,hB⟩ := eventually_atTop.mp (eventual_below_zero hz.1 hz.2.1 hz.2.2)
  obtain ⟨k,hk⟩ := exists_nat_gt (max B 0)
  let R := (k:ℝ)+1
  have hR : 0<R := by dsimp [R]; positivity
  let a := selector R hR (poissonPath R hR z)
  have hmax := selector_max R hR (poissonPath R hR z)
  have hmax' : IsMaxOn (globalProfile z) (Icc 0 R) a := by
    intro t ht
    have hh := hmax (mem_univ (⟨t,ht⟩:Icc (0:ℝ) R))
    change poissonPath R hR z ⟨t,ht⟩≤poissonPath R hR z a at hh
    rw [globalProfile_eq hz.1 hz.2.1 hR _,globalProfile_eq hz.1 hz.2.1 hR _] at hh
    exact hh
  have hglobal : IsMaxOn (globalProfile z) (Ici 0) a := by
    intro t ht
    by_cases hle : t≤R
    · exact hmax' ⟨ht,hle⟩
    · have hh : B≤t := by dsimp [R] at hle; linarith [le_max_left B 0]
      exact (hB t hh).le.trans (hmax' ⟨le_rfl,hR.le⟩)
  refine ⟨a,a.property.1,hglobal,fun u hu0 hum ↦ ?_⟩
  have huR : u≤R := by
    by_contra! hlt
    have h1 : B≤u := by dsimp [R] at hlt; linarith [le_max_left B 0]
    exact (hB u h1).not_ge (hum (show (0:ℝ)∈Ici 0 from le_rfl))
  have hb : IsMaxOn (poissonPath R hR z) univ (⟨u,hu0,huR⟩:Icc (0:ℝ) R) := by
    intro t _
    simp only [globalProfile_eq hz.1 hz.2.1 hR]
    exact hum t.property.1
  exact congrArg Subtype.val (hu k ⟨u,hu0,huR⟩ a hb hmax)

noncomputable def globalShape (z : Z) : ℝ := by
  classical
  exact if h : ∃ t≥0,IsMaxOn (globalProfile z) (Ici 0) t then h.choose else 0

noncomputable def globalTuple (z : Z) :=
  (globalShape z,(eulerMascheroniConstant-1)*globalShape z-globalProfile z (globalShape z))

noncomputable def windowTuple (R : ℝ) (hR : 0<R) (f : C(↑(Icc (0:ℝ) R),ℝ)) :=
  ((selector R hR f:ℝ),(eulerMascheroniConstant-1)*(selector R hR f:ℝ)-f (selector R hR f))

theorem windowTuple_measurable (R : ℝ) (hR : 0<R) : Measurable (windowTuple R hR) := by
  have ha := selector_measurable R hR
  have hv := measurable_subtype_coe.comp ha
  exact hv.prodMk ((measurable_const.mul hv).sub
    (continuous_eval.measurable.comp (measurable_id.prodMk ha)))

noncomputable def windowStat (R : ℝ) (z : Z) : ℝ×ℝ := by
  classical
  exact if hR : 0<R then windowTuple R hR (poissonPath R hR z) else (0,0)

theorem windowStat_measurable (R : ℝ) : Measurable (windowStat R) := by
  by_cases hR : 0<R
  · rw [show windowStat R=windowTuple R hR ∘ poissonPath R hR by funext z; simp [windowStat,hR]]
    exact (windowTuple_measurable R hR).comp (poissonPath_measurable R hR)
  · rw [show windowStat R=fun _ ↦ (0,0) by funext z; simp [windowStat,hR]]
    exact measurable_const

/-- The compatible Poisson windows eventually attain exactly the
global optimizing shape and its natural log-width coordinate. -/
theorem windowStat_ae_eventually : ∀ᵐ z ∂law,∀ᶠ R : ℝ in atTop,windowStat R z=globalTuple z := by
  filter_upwards [poisson_good,global_unique_ae] with z hz hmax
  obtain ⟨t,ht,hm,hu⟩ := hmax
  have he : globalShape z=t := by
    have h : ∃ t≥0,IsMaxOn (globalProfile z) (Ici 0) t := ⟨t,ht,hm⟩
    unfold globalShape
    rw [dite_eq_left h]
    exact hu _ h.choose_spec.1 h.choose_spec.2
  obtain ⟨B,hB⟩ := eventually_atTop.mp (eventual_below_zero hz.1 hz.2.1 hz.2.2)
  filter_upwards [eventually_gt_atTop (max 0 (max B t))] with R hR
  have hp : 0<R := (le_max_left _ _).trans_lt hR
  have htR : t≤R := (le_max_right B t).trans ((le_max_right _ _).trans hR.le)
  let a := selector R hp (poissonPath R hp z)
  have ha := selector_max R hp (poissonPath R hp z)
  have hmax' : IsMaxOn (globalProfile z) (Ici 0) a := by
    intro u hu0
    have hh := ha (mem_univ (⟨t,ht,htR⟩:Icc (0:ℝ) R))
    change poissonPath R hp z ⟨t,ht,htR⟩≤poissonPath R hp z a at hh
    rw [show poissonPath R hp z ⟨t,ht,htR⟩=globalProfile z t from globalProfile_eq hz.1 hz.2.1 hp _,
      globalProfile_eq hz.1 hz.2.1 hp a] at hh
    exact (hm hu0).trans hh
  have haeq : (a:ℝ)=t := hu a a.property.1 hmax'
  rw [windowStat,dite_eq_left hp,globalTuple,he,windowTuple]
  change ((a:ℝ),_ -poissonPath R hp z a)=(t,_)
  rw [globalProfile_eq hz.1 hz.2.1 hp a,haeq]

theorem globalTuple_aemeasurable : AEMeasurable globalTuple law := by
  apply aemeasurable_of_tendsto_metrizable_ae atTop
    (fun R ↦ (windowStat_measurable R).aemeasurable)
  filter_upwards [windowStat_ae_eventually] with z hz
  exact tendsto_const_nhds.congr' (hz.mono fun _ hr ↦ hr.symm)

theorem windowStat_limit : TendstoInDistribution windowStat atTop globalTuple (fun _ ↦ law) law := by
  apply tendstoInDistribution_of_ae_tendsto (fun R ↦ (windowStat_measurable R).aemeasurable) globalTuple_aemeasurable
  filter_upwards [windowStat_ae_eventually] with z hz
  exact tendsto_const_nhds.congr' (hz.mono fun _ hr ↦ hr.symm)

#print axioms global_unique_ae
#print axioms windowStat_limit
#print axioms eventual_below_zero
end Asymptotics.Twopiece4GedGlobalPoisson
