module
public import Asymptotics.Families.HalfHeldGlobalConfine
public import Asymptotics.Families.Twopiece2MovingUniformPeel
public import Asymptotics.ExpFamily.DataTransform
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfHeldCrossingRate
open HalfHeldGlobalConfine SgedHalfFaceExperiment
open SgedHalfHeldChart (leftWidth rightWidth total)

noncomputable def edgeMean (v b a d : ℝ) := peak v b*d^(v+1)/(a^v*(v+1))

/-- A strict negative mean contrast margin, for every positive held
shape, not just the locally convex shapes. The normalization contribution
is one per width fraction, rather than the half-density peak. -/
theorem strict_crossing_margin {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    jPrime v b*peak v b-1<edgeMean v b b (jPrime v b) := by
  let k := HalfFaceHeldGeometry.slope v
  have hk : 0<k := HalfFaceHeldGeometry.slope_pos hv
  have hΓ : 0<Gamma (1+1/v) := Gamma_pos_of_pos (by positivity)
  have hΓ' : 1<Gamma (1+1/v)*(1+1/v) := by
    rw [mul_comm,← Gamma_add_one (by positivity : 1+1/v≠0)]
    have h := Gamma_strictMonoOn_Ici (show (2:ℝ)∈Ici 2 by simp)
      (show 1+1/v+1∈Ici (2:ℝ) by change (2:ℝ)≤1+1/v+1; have := one_div_pos.mpr hv; linarith)
      (show (2:ℝ)<1+1/v+1 by change (2:ℝ)<1+1/v+1; have := one_div_pos.mpr hv; linarith)
    simpa [Gamma_two] using h
  have hΓ'' : v/(v+1)<Gamma (1+1/v) := by
    apply (div_lt_iff₀ (by positivity : 0<v+1)).mpr
    have he : Gamma (1+1/v)*(1+1/v)*v=Gamma (1+1/v)*(v+1) := by
      field_simp [hv.ne']<;> ring <;> norm_num
    rw [← he]
    simpa using mul_lt_mul_of_pos_right hΓ' hv
  have hpow := one_add_mul_self_le_rpow_one_add (s:=k-1)
    (by linarith : -1≤k-1) (show 1≤v+1 by linarith)
  rw [show 1+(k-1)=k by ring] at hpow
  have hbound : k- v/(v+1)≤k^(v+1)/(v+1) := by
    apply (le_div_iff₀ (by positivity : 0<v+1)).mpr
    have he : (k-v/(v+1))*(v+1)=1+(v+1)*(k-1) := by
      field_simp [show v+1≠0 by positivity]; ring
    rwa [he]
  have hfinal : k-Gamma (1+1/v)<k^(v+1)/(v+1) := by linarith
  have hE : edgeMean v b b (jPrime v b)=k^(v+1)/(Gamma (1+1/v)*(v+1)) := by
    unfold edgeMean jPrime peak
    change (b*Gamma (1+1/v))⁻¹*(b*k)^(v+1)/(b^v*(v+1))=_
    rw [mul_rpow hb.le hk.le,rpow_add_one hb.ne']
    field_simp [hb.ne',hΓ.ne', (rpow_pos_of_pos hb v).ne',show v+1≠0 by positivity]
  rw [hE]
  have hej : jPrime v b*peak v b=k/Gamma (1+1/v) := by
    unfold jPrime peak
    change b*k*(b*Gamma (1+1/v))⁻¹=_
    field_simp [hb.ne',hΓ.ne']
  rw [hej]
  -- cancel the positive Gamma factor
  rw [show k/Gamma (1+1/v)-1=(k-Gamma (1+1/v))/Gamma (1+1/v) by field_simp [hΓ.ne']]
  rw [mul_comm (Gamma (1+1/v)),← div_div]
  exact div_lt_div_of_pos_right hfinal hΓ

noncomputable def edgeLoss (v a d t x : ℝ) := (max (d-x/t) 0/a)^v

theorem edgeLoss_measurable (v a d t : ℝ) : Measurable (edgeLoss v a d t) := by unfold edgeLoss; fun_prop

theorem edgeLoss_nonneg {v a d t x : ℝ} (ha : 0<a) :
    0≤edgeLoss v a d t x := rpow_nonneg (div_nonneg (le_max_right _ _) ha.le) _

theorem edgeLoss_bound {v a d t x : ℝ} (hv : 0<v) (ha : 0<a) (hd : 0<d)
    (ht : 0<t) (hx : 0≤x) :
    edgeLoss v a d t x≤(d/a)^v := by
  apply rpow_le_rpow (div_nonneg (le_max_right _ _) ha.le) _ hv.le
  exact div_le_div_of_nonneg_right (max_le (sub_le_self _ (div_nonneg hx ht.le)) hd.le) ha.le

theorem edgeLoss_mono {v a d t u x : ℝ} (hv : 0<v) (ha : 0<a)
    (ht : 0<t) (htu : t≤u) (hx : 0≤x) :
    edgeLoss v a d t x≤edgeLoss v a d u x := by
  apply rpow_le_rpow (div_nonneg (le_max_right _ _) ha.le) _ hv.le
  apply div_le_div_of_nonneg_right _ ha.le
  exact max_le_max (sub_le_sub_left (div_le_div_of_nonneg_left hx ht htu) _) le_rfl

/-- The expectation is exactly the integral in scaled coordinates; this
identity works for arbitrary real widths, as required by peeling. -/
theorem edgeLoss_integral {v b a d t : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (ht : 0<t) :
    (∫ x,edgeLoss v a d t x ∂halfLaw v b)=
      t*(∫ u in Ioo (0:ℝ) d,halfDensity v b (t*u)*((d-u)/a)^v) := by
  rw [integral_half hv hb]
  have hEq : (fun x : ℝ ↦ halfDensity v b x*edgeLoss v a d t x)=
      (Iio (d*t)).indicator (fun x ↦ halfDensity v b x*((d-x/t)/a)^v) := by
    funext x
    by_cases hx : x<d*t
    · have hx' : 0<d-x/t := sub_pos.mpr ((div_lt_iff₀ ht).mpr hx)
      simp [edgeLoss,indicator_of_mem (show x∈Iio (d*t) from hx),max_eq_left hx'.le]
    · have hx' : d-x/t≤0 := sub_nonpos.mpr ((le_div_iff₀ ht).mpr (le_of_not_gt hx))
      simp [edgeLoss,indicator_of_notMem (show x∉Iio (d*t) from hx),max_eq_right hx',zero_rpow hv.ne']
  rw [hEq,integral_indicator measurableSet_Iio,Measure.restrict_restrict measurableSet_Iio]
  have hset : Iio (d*t)∩Ioi (0:ℝ)=Ioo 0 (d*t) := by ext x; simp [and_comm]
  rw [hset]
  let f (u : ℝ) := t*u
  have him : f '' Ioo (0:ℝ) d=Ioo 0 (d*t) := by
    ext x
    constructor
    · rintro ⟨u,hu,rfl⟩
      exact ⟨mul_pos ht hu.1,by dsimp [f]; nlinarith [mul_lt_mul_of_pos_left hu.2 ht]⟩
    · intro hx
      refine ⟨x/t,⟨div_pos hx.1 ht,(div_lt_iff₀ ht).mpr hx.2⟩,?_⟩
      dsimp [f]; field_simp [ht.ne']
  have hder (u : ℝ) : HasDerivAt f t u := by simpa [f] using (hasDerivAt_id u).const_mul t
  have hinj : InjOn f (Ioo 0 d) := fun x _ y _ h ↦ mul_left_cancel₀ ht.ne' h
  have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo
    (fun u _ ↦ (hder u).hasDerivWithinAt) hinj
    (fun x ↦ halfDensity v b x*((d-x/t)/a)^v)
  rw [him] at h
  simp only [abs_of_pos ht,smul_eq_mul,integral_const_mul] at h
  rw [h]
  congr 1
  apply setIntegral_congr_fun measurableSet_Ioo
  intro u hu
  dsimp [f]
  rw [mul_comm t u,mul_div_cancel_right₀ _ ht.ne',mul_comm u t]

theorem power_window_integral {v a d : ℝ} (hv : 0<v) (ha : 0<a) (hd : 0<d) :
    (∫ u in Ioo (0:ℝ) d,((d-u)/a)^v)=d^(v+1)/(a^v*(v+1)) := by
  rw [← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le hd.le]
  rw [intervalIntegral.integral_comp_sub_left (f:=fun x : ℝ ↦ (x/a)^v) d,sub_self,sub_zero]
  rw [intervalIntegral.integral_of_le hd.le]
  have he : ∫ x in Ioc (0:ℝ) d,(x/a)^v = ∫ x in Ioc (0:ℝ) d,a^(-v)*x^v := by
    apply setIntegral_congr_fun measurableSet_Ioc
    intro x hx
    change (x/a)^v=a^(-v)*x^v
    rw [div_rpow hx.1.le ha.le,rpow_neg ha.le,div_eq_mul_inv,mul_comm]
  rw [he,integral_const_mul,← intervalIntegral.integral_of_le hd.le,integral_rpow (Or.inl (by linarith)),
    zero_rpow (by linarith : v+1≠0),sub_zero,rpow_neg ha.le]
  field_simp [(rpow_pos_of_pos ha v).ne',show v+1≠0 by positivity]
  <;> ring <;> norm_num

theorem edgeLoss_mean_tendsto {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a) (hd : 0<d) :
    Tendsto (fun t : ℝ ↦ (∫ x,edgeLoss v a d t x ∂halfLaw v b)/t) (𝓝[>] (0:ℝ))
      (𝓝 (edgeMean v b a d)) := by
  let g (t u : ℝ) := halfDensity v b (t*u)*((d-u)/a)^v
  have hlim : Tendsto (fun t : ℝ ↦ ∫ u in Ioo (0:ℝ) d,g t u) (𝓝[>] (0:ℝ))
      (𝓝 (edgeMean v b a d)) := by
    unfold edgeMean
    rw [mul_div_assoc,← power_window_integral hv ha hd,← integral_const_mul]
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ peak v b*(d/a)^v)
    · exact Eventually.of_forall fun t ↦ (show Measurable (g t) by unfold g; exact ((halfDensity_measurable v b).comp (by fun_prop)).mul (by fun_prop)).aestronglyMeasurable
    · filter_upwards [self_mem_nhdsWithin] with t ht
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
      have ht0 : 0<t := ht
      have hD : halfDensity v b (t*u)≤peak v b := by
        unfold halfDensity
        exact mul_le_of_le_one_right (peak_pos hv hb).le
          (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (by positivity [hu.1]) _)))
      have hP : 0≤((d-u)/a)^v := rpow_nonneg (div_nonneg (sub_nonneg.mpr hu.2.le) ha.le) _
      rw [Real.norm_of_nonneg (mul_nonneg (halfDensity_nonneg hv hb _) hP)]
      exact mul_le_mul hD (rpow_le_rpow (div_nonneg (sub_nonneg.mpr hu.2.le) ha.le)
        (div_le_div_of_nonneg_right (sub_le_self _ hu.1.le) ha.le) hv.le) hP (peak_pos hv hb).le
    · exact integrable_const _
    · filter_upwards [] with u
      have hh : Tendsto (fun t : ℝ ↦ halfDensity v b (t*u)) (𝓝[>] (0:ℝ)) (𝓝 (peak v b)) := by
        have hc : Continuous (halfDensity v b) := by unfold halfDensity; fun_prop
        have h := hc.continuousAt.tendsto.comp ((continuous_id.mul continuous_const).continuousAt.tendsto :
          Tendsto (fun t : ℝ ↦ t*u) (𝓝 (0:ℝ)) (𝓝 (0*u)))
        change Tendsto (fun t : ℝ ↦ halfDensity v b (t*u)) (𝓝 (0:ℝ)) (𝓝 (halfDensity v b (0*u))) at h
        simpa [halfDensity,zero_rpow hv.ne'] using h.mono_left nhdsWithin_le_nhds
      exact hh.mul tendsto_const_nhds
  apply hlim.congr'
  filter_upwards [self_mem_nhdsWithin] with t ht
  have ht0 : 0<t := ht
  rw [edgeLoss_integral hv hb ha hd ht0,mul_comm,mul_div_cancel_right₀ _ ht0.ne']

theorem choose_crossing {v b M : ℝ} (hv : 0<v) (hb : 0<b)
    (hM : M<edgeMean v b b (jPrime v b)) :
    ∃ a>b,∃ d>0,d<jPrime v b ∧ M<edgeMean v b a d := by
  have hj : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  have hc : ContinuousAt (fun ε : ℝ ↦ edgeMean v b (b+ε) (jPrime v b-ε)) 0 := by
    unfold edgeMean
    apply ContinuousAt.div
    · exact continuousAt_const.mul ((continuousAt_const.sub continuousAt_id).rpow_const (Or.inr (by linarith)))
    · exact ((continuousAt_const.add continuousAt_id).rpow_const (Or.inr hv.le)).mul continuousAt_const
    · simp only [add_zero]
      exact mul_ne_zero (rpow_pos_of_pos hb v).ne' (by positivity)
  have hlim : Tendsto (fun ε : ℝ ↦ edgeMean v b (b+ε) (jPrime v b-ε)) (𝓝[>] (0:ℝ))
      (𝓝 (edgeMean v b b (jPrime v b))) := by
    simpa using hc.tendsto.mono_left nhdsWithin_le_nhds
  have hnear := hlim.eventually (Ioi_mem_nhds hM)
  obtain ⟨ε,hε,hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  change 0<ε at hε
  let r := min ε (jPrime v b)/2
  have hr : 0<r := half_pos (lt_min hε hj)
  have hrε : r<ε := by dsimp [r]; linarith [min_le_left ε (jPrime v b)]
  have hrj : r<jPrime v b := by dsimp [r]; linarith [min_le_right ε (jPrime v b)]
  exact ⟨b+r,by linarith,jPrime v b-r,sub_pos.mpr hrj,by linarith,hε' ⟨hr,hrε⟩⟩

noncomputable def crossing (v b x w : ℝ) :=
  (max (SgedHalfHeldChart.join (μ v b) v (σ v b) w-x) 0/leftWidth v (σ v b) w)^v

theorem crossing_dom {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : b<a)
    (hd : d<jPrime v b) :
    ∃ δ>0, δ≤1 ∧ ∀ w∈Ioo (0:ℝ) δ,∀ x,edgeLoss v a d w x≤crossing v b x w := by
  let J := SgedHalfHeldChart.join (μ v b) v (σ v b)
  let A := leftWidth v (σ v b)
  have he := chart_zero hv hb
  have hJ0 : J 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) he
  have hA0 : A 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) he
  have hJ : Tendsto (fun w ↦ J w/w) (𝓝[>] (0:ℝ)) (𝓝 (jPrime v b)) := by
    simpa [J,hJ0,smul_eq_mul,div_eq_mul_inv,mul_comm] using (join_derivative hv hb).tendsto_slope_zero_right
  have hA : Tendsto (fun w ↦ A w/w) (𝓝[>] (0:ℝ)) (𝓝 b) := by
    simpa [A,hA0,smul_eq_mul,div_eq_mul_inv,mul_comm] using (left_derivative hv hb).tendsto_slope_zero_right
  have hnear : ∀ᶠ w in 𝓝[>] (0:ℝ),d<J w/w ∧ A w/w<a := by
    filter_upwards [hJ.eventually (Ioi_mem_nhds hd),hA.eventually (Iio_mem_nhds ha)] with w h1 h2
    exact ⟨h1,h2⟩
  obtain ⟨ε,hε,hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  refine ⟨min ε 1,lt_min hε zero_lt_one,min_le_right _ _,?_⟩
  intro w hw x
  have hwi : w∈Ioo (0:ℝ) 1 := ⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩
  have hp : 0<A w := (chart_mem hv hb hwi).2.1
  have h := hε' ⟨hw.1,hw.2.trans_le (min_le_left _ _)⟩
  have heq : crossing v b x w=(max (J w/w-x/w) 0/(A w/w))^v := by
    unfold crossing
    change (max (J w-x) 0/A w)^v=_
    rw [← sub_div,div_eq_mul_inv (J w-x)]
    have hh := max_mul_of_nonneg (J w-x) 0 (inv_nonneg.mpr hw.1.le)
    rw [zero_mul] at hh
    rw [← hh]
    congr 1
    field_simp [hp.ne',hw.1.ne']
  rw [heq]
  apply rpow_le_rpow (div_nonneg (le_max_right _ _) (hb.trans ha).le) _ hv.le
  calc
    _ ≤ max (d-x/w) 0/(A w/w) :=
      div_le_div_of_nonneg_left (le_max_right _ _) (div_pos hp hw.1) h.2.le
    _ ≤ _ := div_le_div_of_nonneg_right (max_le_max (sub_le_sub_right h.1.le _) le_rfl) (div_nonneg hp.le hw.1.le)

theorem log_ratio_eq {v b x w : ℝ} (hv : 0<v) (hb : 0<b)
    (hw : w∈Ioo (0:ℝ) 1) : log (ratio v b x w)=survivor v b x w-crossing v b x w := by
  have he : log (halfDensity v b x)=halfLogDensity v b x := by
    unfold halfDensity halfLogDensity peak
    rw [log_mul (inv_ne_zero (mul_ne_zero hb.ne' (Gamma_pos_of_pos (by positivity : 0<1+1/v)).ne')) (exp_pos _).ne',
      log_exp,log_inv,log_mul hb.ne' (Gamma_pos_of_pos (by positivity : 0<1+1/v)).ne']
    ring
  rw [ratio,ite_eq_right hw.1.ne',ite_eq_right hw.2.ne,
    log_div (SgedKernel.density_pos _ _).ne' (half_pos hv hb x).ne',he]
  change log (exp (SgedKernel.logDensity x (chart v b w)))-halfLogDensity v b x=_
  rw [log_exp]
  unfold chart halfLogDensity
  rw [HalfFaceHeldGeometry.logDensity_split hb]
  rfl


section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def edgeSum {v b : ℝ} (s : IIDSample P (halfLaw v b)) (n : ℕ)
    (a d t : ℝ) (ω : Ω) := ∑ i ∈ Finset.range n, edgeLoss v a d t (s.obs i ω)

theorem edgeSum_lower_tail {v b a d t L M U : ℝ} (hv : 0<v) (hb : 0<b)
    (ha : 0<a) (hd : 0<d) (ht : 0<t) (hML : M<L)
    (hL : L*t≤∫ x,edgeLoss v a d t x ∂halfLaw v b)
    (hU : (∫ x,edgeLoss v a d t x ∂halfLaw v b)≤U*t)
    (s : IIDSample P (halfLaw v b)) {n : ℕ} (hn : 0<n) :
    P {ω | edgeSum s n a d t ω<M*(n:ℝ)*t}≤
      ENNReal.ofReal (((d/a)^v*U/(L-M)^2)/((n:ℝ)*t)) := by
  let _ := half_probability hv hb
  let f := edgeLoss v a d t
  let X (i : ℕ) (ω : Ω) := f (s.obs i ω)
  let m := ∫ x,f x ∂halfLaw v b
  let A := (d/a)^v
  have hA : 0<A := rpow_pos_of_pos (div_pos hd ha) _
  have hf : Measurable f := edgeLoss_measurable _ _ _ _
  have hLp : MemLp f 2 (halfLaw v b) := MemLp.of_bound hf.aestronglyMeasurable A (by
    filter_upwards [half_support (v:=v) (b:=b)] with x hx
    rw [Real.norm_of_nonneg (edgeLoss_nonneg ha)]
    exact edgeLoss_bound hv ha hd ht hx.le)
  have hX (i : ℕ) : MemLp (X i) 2 P := (s.law i).memLp_fun_comp hLp
  have hmean (i : ℕ) : (∫ ω,X i ω ∂P)=m := (s.law i).integral_comp hf.aestronglyMeasurable
  have hs (i : ℕ) : (∫ ω,X i ω^2 ∂P)≤A*m := by
    have he : (∫ ω,X i ω^2 ∂P)=∫ x,f x^2 ∂halfLaw v b :=
      (s.law i).integral_comp (hf.pow_const 2).aestronglyMeasurable
    rw [he,← integral_const_mul]
    apply integral_mono_ae ((memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hLp)
      ((hLp.integrable one_le_two).const_mul _)
    filter_upwards [half_support (v:=v) (b:=b)] with x hx
    have h0 : 0≤f x := edgeLoss_nonneg ha
    have h1 : f x≤A := edgeLoss_bound hv ha hd ht hx.le
    nlinarith [mul_nonneg h0 (sub_nonneg.mpr h1)]
  have hind : iIndepFun X P := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : edgeSum s n a d t=∑ i ∈ Finset.range n,X i := by
    funext ω; simp [edgeSum,X,f,Finset.sum_apply]
  have hsum : MemLp (edgeSum s n a d t) 2 P := by rw [he]; exact memLp_finsetSum' _ (fun i _ ↦ hX i)
  have hmeanSum : (∫ ω,edgeSum s n a d t ω ∂P)=(n:ℝ)*m := by
    rw [he]
    simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hmean,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hvar : variance (edgeSum s n a d t) P≤(n:ℝ)*(A*m) := by
    rw [he,IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i ∈ Finset.range n,A*m := by
        apply Finset.sum_le_sum
        intro i hi
        rw [variance_eq_sub (hX i)]
        exact (sub_le_self _ (sq_nonneg _)).trans (hs i)
      _ = _ := by simp [nsmul_eq_mul]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let c := (L-M)*(n:ℝ)*t
  have hc : 0<c := by dsimp [c]; positivity [sub_pos.mpr hML]
  have h := meas_ge_le_variance_div_sq hsum hc
  rw [hmeanSum] at h
  refine (measure_mono (t:={ω | c≤|edgeSum s n a d t ω-(n:ℝ)*m|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro ω hω
    change edgeSum s n a d t ω<M*(n:ℝ)*t at hω
    have hh : (n:ℝ)*(L*t)≤(n:ℝ)*m := mul_le_mul_of_nonneg_left hL hn'.le
    have h' : c≤ - (edgeSum s n a d t ω-(n:ℝ)*m) := by dsimp [c]; linarith
    exact h'.trans (neg_le_abs _)
  · calc
      _ ≤ ((n:ℝ)*(A*m))/c^2 := div_le_div_of_nonneg_right hvar (sq_nonneg _)
      _ ≤ ((n:ℝ)*(A*(U*t)))/c^2 := by gcongr
      _ = _ := by
        dsimp [c,A]
        field_simp [hn'.ne',ht.ne',sub_ne_zero.mpr (ne_of_gt hML)]
        <;> ring <;> norm_num

/-- Geometric peeling of actual crossing loss, with any coefficient
strictly below its limiting scaled mean. -/
theorem edge_uniform_lower {v b a d M : ℝ} (hv : 0<v) (hb : 0<b)
    (ha : 0<a) (hd : 0<d) (hM : 0<M) (hM' : M<edgeMean v b a d)
    (s : IIDSample P (halfLaw v b)) :
    ∃ δ>0,∃ C>0,∀ {n : ℕ},0<n→∀ {B : ℝ},0<B→
      P {ω | ∃ w : ℝ, B/(n:ℝ)≤w ∧ w<δ ∧ edgeSum s n a d w ω<M*(n:ℝ)*w}
        ≤ ENNReal.ofReal (C/B) := by
  obtain ⟨M',hMM',hM'⟩ := exists_between hM'
  obtain ⟨L,hML,hL⟩ := exists_between hM'
  let U := edgeMean v b a d+1
  have hU : edgeMean v b a d<U := by dsimp [U]; linarith
  have hnear : ∀ᶠ t in 𝓝[>] (0:ℝ), L<(∫ x,edgeLoss v a d t x ∂halfLaw v b)/t ∧
    (∫ x,edgeLoss v a d t x ∂halfLaw v b)/t<U :=
    (edgeLoss_mean_tendsto hv hb ha hd).eventually (Ioo_mem_nhds hL hU)
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  obtain ⟨q,hq,hq'⟩ := exists_between (show (1:ℝ)<M'/M from (lt_div_iff₀ hM).mpr (by simpa using hMM'))
  have hqM : M*q<M' := by have := (lt_div_iff₀ hM).mp hq'; nlinarith
  have hq0 : 0<q := zero_lt_one.trans hq
  have hU0 : 0<U := hM.trans ((hMM'.trans hML).trans (hL.trans hU))
  let C₀ := (d/a)^v*U/(L-M')^2
  have hC₀ : 0<C₀ := by dsimp [C₀]; positivity [sub_pos.mpr hML]
  let C := C₀/(1-q⁻¹)
  have hqinv : q⁻¹<1 := inv_lt_one_of_one_lt₀ hq
  have hC : 0<C := div_pos hC₀ (sub_pos.mpr hqinv)
  refine ⟨δ,hδ,C,hC,?_⟩
  intro n hn B hB
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let t (k : ℕ) := B*q^k/(n:ℝ)
  have ht (k : ℕ) : 0<t k := by dsimp [t]; positivity
  let Bad (k : ℕ) : Set Ω := {ω | t k<δ ∧ edgeSum s n a d (t k) ω<M'*(n:ℝ)*t k}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (C₀/B)*(ENNReal.ofReal q⁻¹)^k := by
    by_cases hk : t k<δ
    · have h := hδ' ⟨ht k,hk⟩
      have hl := (lt_div_iff₀ (ht k)).mp h.1
      have hu := (div_lt_iff₀ (ht k)).mp h.2
      refine (measure_mono (s:=Bad k) (t:={ω | edgeSum s n a d (t k) ω<M'*(n:ℝ)*t k}) (fun ω hω ↦ hω.2)).trans
        ((edgeSum_lower_tail hv hb ha hd (ht k) hML hl.le hu.le s hn).trans ?_)
      rw [← ENNReal.ofReal_pow (by positivity : 0≤q⁻¹),← ENNReal.ofReal_mul (by positivity : 0≤C₀/B)]
      apply ENNReal.ofReal_le_ofReal
      change C₀/((n:ℝ)*t k)≤C₀/B*(q⁻¹)^k
      rw [inv_pow]
      dsimp [t]
      field_simp [hn'.ne',hB.ne', (pow_ne_zero _ hq0.ne')]
      <;> ring <;> norm_num
    · have he : Bad k=∅ := by ext ω; simp [Bad,hk]
      simp [he]
  have hunion : P (⋃ k,Bad k)≤ENNReal.ofReal (C/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (C₀/B)*(ENNReal.ofReal q⁻¹)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric,
        ← ENNReal.ofReal_one,← ENNReal.ofReal_sub 1 (by positivity : 0≤q⁻¹),
        ← ENNReal.ofReal_inv_of_pos (sub_pos.mpr hqinv),← ENNReal.ofReal_mul (by positivity : 0≤C₀/B)]
      congr 1
      dsimp [C]
      ring
  refine (measure_mono_ae ?_).trans hunion
  have hobs (i : ℕ) : ∀ᵐ ω ∂P,0<s.obs i ω := by
    have h := half_support (v:=v) (b:=b)
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  filter_upwards [ae_all_iff.mpr hobs] with ω hω
  rintro ⟨w,hw,hwδ,hS⟩
  have hw0 : 0<w := (div_pos hB hn').trans_le hw
  have hrat : 1≤(n:ℝ)*w/B := by
    apply (le_div_iff₀ hB).mpr
    have hh := (div_le_iff₀ hn').mp hw
    linarith
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hrat hq
  have htk : t k≤w := by
    dsimp [t]
    have hh := (le_div_iff₀ hB).mp hk
    apply (div_le_iff₀ hn').mpr
    nlinarith
  have htk' : w<q*t k := by
    dsimp [t]
    have hh := (div_lt_iff₀ hB).mp hk'
    rw [pow_succ] at hh
    rw [← mul_div_assoc]
    apply (lt_div_iff₀ hn').mpr
    nlinarith
  have hmono : edgeSum s n a d (t k) ω≤edgeSum s n a d w ω := by
    unfold edgeSum
    exact Finset.sum_le_sum fun i _ ↦ edgeLoss_mono hv ha (ht k) htk (hω i).le
  apply mem_iUnion.mpr
  refine ⟨k,htk.trans_lt hwδ,?_⟩
  calc
    _ ≤ edgeSum s n a d w ω := hmono
    _ < M*(n:ℝ)*w := hS
    _ ≤ M*(n:ℝ)*(q*t k) := mul_le_mul_of_nonneg_left htk'.le (by positivity)
    _ ≤ M'*(n:ℝ)*t k := by nlinarith [mul_le_mul_of_nonneg_right hqM.le (show 0≤(n:ℝ)*t k by positivity)]
/-- All-held half-GED: every globally competitive estimator on the
closed skew-fraction chart has tight n-scaled leakage. This is uniform
over the entire positive held-shape domain. -/
theorem likelihood_rate {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*m.estimate n ω) := by
  let _ := half_probability hv hb
  have hj : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  have hmean : 0<edgeMean v b b (jPrime v b) := by unfold edgeMean; positivity [peak_pos hv hb]
  obtain ⟨M,hM,hME⟩ := exists_between (max_lt (by exact hmean) (strict_crossing_margin hv hb))
  have hM0 : 0<M := (le_max_left _ _).trans_lt hM
  have hMdrift : jPrime v b*peak v b-1<M := (le_max_right _ _).trans_lt hM
  obtain ⟨a,ha,d,hd,hdj,hM'⟩ := choose_crossing hv hb hME
  obtain ⟨δ₁,hδ₁,hδ₁1,g,hgm,hgi,hgb,hgg⟩ := survivor_upper hv hb hMdrift
  obtain ⟨δ₂,hδ₂,hδ₂1,hcross⟩ := crossing_dom hv hb ha hdj
  obtain ⟨δ₃,hδ₃,C,hC,hpeel⟩ := edge_uniform_lower hv hb (hb.trans ha) hd hM0 hM' s
  let δ := min δ₁ (min δ₂ δ₃)
  have hδ : 0<δ := lt_min hδ₁ (lt_min hδ₂ hδ₃)
  obtain ⟨δg,hδg,G,hG,hGe⟩ := excludes_away hv hb s hδ
  let H (n : ℕ) : Set Ω := {ω | empiricalMean s g n ω<M}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      apply nullMeasurableSet_lt _ aemeasurable_const
      unfold empiricalMean
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
    · filter_upwards [s.empiricalMean_tendsto_ae hgm hgi] with ω hω
      exact hω.eventually (Iio_mem_nhds hgg)
  let E : Set Ω := {ω | ∀ i,∀ w∈Ioo (0:ℝ) δ₁,survivor v b (s.obs i ω) w/w≤g (s.obs i ω)}
  have hE : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    rw [← (s.law i).map_eq] at hgb
    exact ae_of_ae_map (s.law i).aemeasurable hgb
  let F (n : ℕ) : Set Ω := {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (H n)ᶜ+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hH).add hfit
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have heη : e+e≤η := by
    change min η 1/2+min η 1/2≤η
    rw [ENNReal.add_halves]
    exact min_le_left _ _
  obtain ⟨B,hB,hB'⟩ : ∃ B>0,ENNReal.ofReal (C/B)<e := by
    have hlim : Tendsto (fun B : ℝ ↦ ENNReal.ofReal (C/B)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp (tendsto_inv_atTop_zero.const_mul C)
    obtain ⟨B,hB,hB'⟩ := ((eventually_gt_atTop (0:ℝ)).and (hlim.eventually (Iio_mem_nhds he))).exists
    exact ⟨B,hB,hB'⟩
  refine ⟨B,hB.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Iio_mem_nhds he)] with n hn hnG
  let Bad := {ω | ∃ w : ℝ, B/(n:ℝ)≤w ∧ w<δ₃ ∧ edgeSum s n a d w ω<M*(n:ℝ)*w}
  have hsub : {ω | B<‖(n:ℝ)*m.estimate n ω‖}⊆((G n)ᶜ∪(H n)ᶜ)∪F n∪Eᶜ∪Bad := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hfit' : m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω) := by
      simpa only [F,mem_setOf_eq,not_not] using hbad.1.1.2
    let w := m.estimate n ω
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hwB : B<(n:ℝ)*w := by
      change B<‖(n:ℝ)*w‖ at hω
      have hw_nonneg : 0≤w := hfit'.1.1
      rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hn'.le hw_nonneg)] at hω
      exact hω
    have hw0 : 0<w := (div_pos hB hn').trans ((div_lt_iff₀ hn').mpr (by linarith))
    have hwδ : w<δ := by
      by_contra! h
      exact (not_lt_of_ge (product_competitive hv hb s n ω w hfit'.2))
        (hδg.trans (hGe n ω hbad.1.1.1.1 w ⟨h,hfit'.1.2⟩))
    have hw1 : w<δ₁ := hwδ.trans_le (min_le_left _ _)
    have hw2 : w<δ₂ := hwδ.trans_le ((min_le_right _ _).trans (min_le_left _ _))
    have hw3 : w<δ₃ := hwδ.trans_le ((min_le_right _ _).trans (min_le_right _ _))
    have hwi : w∈Ioo (0:ℝ) 1 := ⟨hw0,hw1.trans_le hδ₁1⟩
    have hsum : ∑ i ∈ Finset.range n,survivor v b (s.obs i ω) w<M*(n:ℝ)*w := by
      have hh : empiricalMean s g n ω<M := hbad.1.1.1.2
      unfold empiricalMean at hh
      rw [smul_eq_mul,← div_eq_inv_mul] at hh
      have hg := (div_lt_iff₀ hn').mp hh
      have hbound : ∑ i ∈ Finset.range n,survivor v b (s.obs i ω) w/w≤
          ∑ i ∈ Finset.range n,g (s.obs i ω) :=
        Finset.sum_le_sum fun i _ ↦ hbad.1.2 i w ⟨hw0,hw1⟩
      rw [← Finset.sum_div] at hbound
      exact (div_lt_iff₀ hw0).mp (hbound.trans_lt hg)
    have hcross' : M*(n:ℝ)*w≤∑ i ∈ Finset.range n,crossing v b (s.obs i ω) w := by
      have hnot : M*(n:ℝ)*w≤edgeSum s n a d w ω := by
        by_contra! h
        exact hbad.2 ⟨w,((div_lt_iff₀ hn').mpr (by linarith)).le,hw3,h⟩
      exact hnot.trans (Finset.sum_le_sum fun i _ ↦ hcross w ⟨hw0,hw2⟩ (s.obs i ω))
    have hlog : 0≤∑ i ∈ Finset.range n,log (ratio v b (s.obs i ω) w) := by
      rw [← log_prod (fun i _ ↦ by
        rw [ratio,ite_eq_right hwi.1.ne',ite_eq_right hwi.2.ne]
        exact div_ne_zero (SgedKernel.density_pos _ _).ne' (half_pos hv hb _).ne')]
      exact log_nonneg hfit'.2
    simp_rw [log_ratio_eq hv hb hwi,Finset.sum_sub_distrib] at hlog
    linarith
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (F n)+P Eᶜ+P Bad := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)
    _ = P (G n)ᶜ+P (H n)ᶜ+P (F n)+P Bad := by rw [hE,add_zero]
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (F n)+ENNReal.ofReal (C/B) :=
      add_le_add_right (hpeel hn hB) _
    _ < e+e := ENNReal.add_lt_add hnG hB'
    _ ≤ η := heη

/-- A translated or reflected half law. The inward coordinate always
has support x>0, and the reported fraction is complemented on reflection. -/
noncomputable def toPhysical (right : Bool) (e x : ℝ) : ℝ :=
  e+(if right then x else -x)

noncomputable def toInward (right : Bool) (e x : ℝ) : ℝ :=
  if right then x-e else e-x

theorem inward_measurable (right : Bool) (e : ℝ) : Measurable (toInward right e) := by
  cases right <;> unfold toInward <;> simp <;> fun_prop

theorem physical_measurable (right : Bool) (e : ℝ) : Measurable (toPhysical right e) := by
  cases right <;> unfold toPhysical <;> simp <;> fun_prop

theorem inward_physical (right : Bool) (e x : ℝ) : toInward right e (toPhysical right e x)=x := by
  cases right <;> simp [toInward,toPhysical] <;> ring

noncomputable def translatedLaw (right : Bool) (e v b : ℝ) :=
  (halfLaw v b).map (toPhysical right e)

noncomputable def physicalChart (right : Bool) (e v b w : ℝ) : SgedKernel.Parameter :=
  let q := chart v b w
  if right then (q.1,e+q.2.1,q.2.2.1,q.2.2.2)
  else (q.1,e-q.2.1,q.2.2.2,q.2.2.1)

theorem physical_chart_log (right : Bool) (e v b x w : ℝ) :
    SgedKernel.logDensity x (physicalChart right e v b w)=
      SgedKernel.logDensity (toInward right e x) (chart v b w) := by
  cases right
  · simp only [physicalChart,toInward,Bool.false_eq_true,ite_false,SgedKernel.logDensity,SgedKernel.width,SgedKernel.loss]
    rw [show e-(chart v b w).2.1-x=e-x-(chart v b w).2.1 by ring,
      show x-(e-(chart v b w).2.1)=(chart v b w).2.1-(e-x) by ring]
    ring
  · simp only [physicalChart,toInward,ite_true,SgedKernel.logDensity,SgedKernel.width,SgedKernel.loss]
    rw [show e+(chart v b w).2.1-x=(chart v b w).2.1-(x-e) by ring,
      show x-(e+(chart v b w).2.1)=x-e-(chart v b w).2.1 by ring]

/-- The translated reflected chart has exactly the fixed physical
mean/SD/shape, with the physical skew fraction reversed on the left. -/
theorem physical_chart_held (right : Bool) (e v b w : ℝ) :
    physicalChart right e v b w=
      (v,SgedHalfHeldChart.join (toPhysical right e (μ v b)) v (σ v b) (if right then w else 1-w),
        leftWidth v (σ v b) (if right then w else 1-w),rightWidth v (σ v b) (if right then w else 1-w)) := by
  cases right
  · simp only [physicalChart,toPhysical,Bool.false_eq_true,ite_false,chart]
    have ht := SgedHalfHeldChart.total_reflect v (σ v b) w
    unfold SgedHalfHeldChart.join leftWidth rightWidth
    rw [ht]
    congr 1 <;> try ring
    all_goals ring
  · simp only [physicalChart,toPhysical,ite_true,chart]
    unfold SgedHalfHeldChart.join
    congr 1
    congr 1
    ring

noncomputable def translatedRatio (right : Bool) (e v b x w : ℝ) :=
  ratio v b (toInward right e x) w

theorem translatedRatio_interior (right : Bool) (e : ℝ) {v b x w : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) :
    translatedRatio right e v b x w=
      SgedKernel.density (physicalChart right e v b w) x/halfDensity v b (toInward right e x) := by
  unfold translatedRatio ratio
  rw [ite_eq_right hw.1.ne',ite_eq_right hw.2.ne]
  change exp (SgedKernel.logDensity (toInward right e x) (chart v b w))/_=exp (SgedKernel.logDensity x (physicalChart right e v b w))/_
  rw [physical_chart_log]

/-- Full-shape n-rate tightness in the reported inward leakage fraction,
at any translated right or left half-family truth. -/
theorem translated_likelihood_rate (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, translatedRatio right e v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*m.estimate n ω) := by
  have hmap : (translatedLaw right e v b).map (toInward right e)=halfLaw v b := by
    unfold translatedLaw
    rw [Measure.map_map (inward_measurable right e) (physical_measurable right e)]
    have he : toInward right e ∘ toPhysical right e=id := funext (inward_physical right e)
    rw [he,Measure.map_id]
  let s' : IIDSample P (halfLaw v b) := {
    obs := fun i ω ↦ toInward right e (s.obs i ω)
    independent := s.independent.comp (fun _ ↦ toInward right e) (fun _ ↦ inward_measurable right e)
    law := fun i ↦ by
      have h := (s.mapObservations (inward_measurable right e)).law i
      change HasLaw (fun ω ↦ toInward right e (s.obs i ω)) ((translatedLaw right e v b).map (toInward right e)) P at h
      rw [hmap] at h
      exact h }
  have hs (i : ℕ) (ω : Ω) : s'.obs i ω=toInward right e (s.obs i ω) := rfl
  apply likelihood_rate hv hb s' m
  convert hfit using 3
  ext ω
  simp_rw [hs]
  rfl

#print axioms translated_likelihood_rate
#print axioms physical_chart_held
#print axioms likelihood_rate
#print axioms edge_uniform_lower
#print axioms strict_crossing_margin

end Sample

end Asymptotics.HalfHeldCrossingRate
end
