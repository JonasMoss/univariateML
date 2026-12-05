module
public import Asymptotics.Families.SgedSubunitShift
public import Asymptotics.Families.GedCuspMean
import all Asymptotics.Families.GedCuspMean
import all Asymptotics.Families.L2PathShell

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_measurable)

theorem join_score_joint_measurable (p : Parameter) :
    Measurable (fun z : ℝ × ℝ ↦ joinScore (shift p z.1) z.2) := by
  unfold joinScore shift
  apply Measurable.ite (measurableSet_lt measurable_snd measurable_fst)
  · fun_prop
  · apply Measurable.ite (measurableSet_lt measurable_fst measurable_snd)
    · fun_prop
    · exact measurable_const

theorem shifted_log_continuous {p : Parameter} (hp : p∈domain) (x : ℝ) :
    Continuous (fun t ↦ logDensity x (shift p t)) := by
  unfold logDensity shift width loss
  dsimp
  exact continuous_const.sub (((continuous_rpow_const hp.1.le).comp
    ((continuous_id.sub continuous_const).max continuous_const |>.div_const _)).add
    ((continuous_rpow_const hp.1.le).comp
    ((continuous_const.sub continuous_id).max continuous_const |>.div_const _)))

theorem joinScore_eq_left {p : Parameter} (x t : ℝ) (h : x≤t) :
    joinScore (shift p t) x=GedSubunit.locationScore (t,p.2.2.1,p.1) x := by
  rcases lt_or_eq_of_le h with h|rfl
  · unfold joinScore shift
    dsimp only
    rw [ite_eq_left h]
    simp [GedSubunit.locationScore,NonSmooth.absSlope,sub_neg.mpr h,
      not_lt_of_ge (sub_neg.mpr h).le,abs_of_neg (sub_neg.mpr h),neg_sub]
  · simp [joinScore,shift,GedSubunit.locationScore,NonSmooth.absSlope]

theorem joinScore_eq_right {p : Parameter} (x t : ℝ) (h : t≤x) :
    joinScore (shift p t) x=GedSubunit.locationScore (t,p.2.2.2,p.1) x := by
  rcases lt_or_eq_of_le h with h|rfl
  · unfold joinScore shift
    dsimp only
    rw [ite_eq_right (not_lt_of_ge h.le),ite_eq_left h]
    simp [GedSubunit.locationScore,NonSmooth.absSlope,sub_pos.mpr h,
      abs_of_pos (sub_pos.mpr h)]
  · simp [joinScore,shift,GedSubunit.locationScore,NonSmooth.absSlope]

theorem join_score_derivative {p : Parameter} (hp : p∈domain) (x t : ℝ) (hx : x≠t) :
    HasDerivAt (fun u ↦ logDensity x (shift p u)) (joinScore (shift p t) x) t := by
  rcases lt_or_gt_of_ne hx with h|h
  · rw [joinScore_eq_left x t h.le]
    have hd := GedSubunit.location_score_derivative
      (p := (t,p.2.2.1,p.1)) ⟨hp.2.1,hp.1⟩ h.ne
    apply (hd.add_const (-log (width p)-log (Gamma (1+1/p.1))+
      log (2*p.2.2.1*Gamma (1+1/p.1)))).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds h] with u hu
    have he : x<u := hu
    unfold SgedKernel.logDensity
    rw [loss_left (shift_mem hp u) he.le]
    change _ = _
    unfold GedSubunit.logDensity Ged.logDensity
    simp [shift,width,abs_of_neg (sub_neg.mpr he),neg_sub]
    ring
  · rw [joinScore_eq_right x t h.le]
    have hd := GedSubunit.location_score_derivative
      (p := (t,p.2.2.2,p.1)) ⟨hp.2.2,hp.1⟩ h.ne'
    apply (hd.add_const (-log (width p)-log (Gamma (1+1/p.1))+
      log (2*p.2.2.2*Gamma (1+1/p.1)))).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds h] with u hu
    have he : u<x := hu
    unfold SgedKernel.logDensity
    rw [loss_right (shift_mem hp u) he.le]
    change _ = _
    unfold GedSubunit.logDensity Ged.logDensity
    simp [shift,width,abs_of_pos (sub_pos.mpr he)]
    ring

theorem join_score_intervalIntegrable {p : Parameter} (hp : p∈domain) (x s t : ℝ) :
    IntervalIntegrable (fun u ↦ joinScore (shift p u) x) volume s t := by
  have hL := GedSubunit.location_score_intervalIntegrable (p := (0,p.2.2.1,p.1)) ⟨hp.2.1,hp.1⟩ x s t
  have hR := GedSubunit.location_score_intervalIntegrable (p := (0,p.2.2.2,p.1)) ⟨hp.2.2,hp.1⟩ x s t
  rw [intervalIntegrable_iff] at hL hR ⊢
  have hmeas : Measurable (fun u ↦ joinScore (shift p u) x) :=
    (join_score_joint_measurable p).comp (measurable_id.prodMk measurable_const)
  apply (hL.norm.add hR.norm).mono' hmeas.aestronglyMeasurable
  filter_upwards [] with u
  rcases le_total x u with h|h
  · rw [joinScore_eq_left x u h]
    exact le_add_of_nonneg_right (norm_nonneg _)
  · rw [joinScore_eq_right x u h]
    exact le_add_of_nonneg_left (norm_nonneg _)

theorem join_increment_integral {p : Parameter} (hp : p∈domain) (x s t : ℝ) :
    (∫ u in s..t, joinScore (shift p u) x) =
      logDensity x (shift p t)-logDensity x (shift p s) := by
  let g (u : ℝ) := joinScore (shift p u) x
  let F (u : ℝ) := logDensity x (shift p u)
  have hcont : Continuous F := shifted_log_continuous hp x
  have hd (u : ℝ) (hu : u≠x) : HasDerivAt F (g u) u :=
    join_score_derivative hp x u hu.symm
  have hleft (a b : ℝ) (hab : a≤b) (hbx : b≤x) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hu.2.trans_le hbx).ne) (join_score_intervalIntegrable hp x a b)
  have hright (a b : ℝ) (hab : a≤b) (hxa : x≤a) : (∫ u in a..b,g u)=F b-F a :=
    intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hab hcont.continuousOn
      (fun u hu ↦ hd u (hxa.trans_lt hu.1).ne') (join_score_intervalIntegrable hp x a b)
  have hle (a b : ℝ) (hab : a≤b) : (∫ u in a..b,g u)=F b-F a := by
    by_cases hbx : b≤x
    · exact hleft a b hab hbx
    by_cases hxa : x≤a
    · exact hright a b hab hxa
    have hax : a≤x := le_of_lt (lt_of_not_ge hxa)
    have hxb : x≤b := le_of_lt (lt_of_not_ge hbx)
    rw [← intervalIntegral.integral_add_adjacent_intervals
      (join_score_intervalIntegrable hp x a x) (join_score_intervalIntegrable hp x x b),
      hleft a x hax le_rfl,hright x b hxb le_rfl]
    ring
  change (∫ u in s..t,g u)=F t-F s
  rcases le_total s t with h | h
  · exact hle s t h
  · rw [intervalIntegral.integral_symm,hle t s h]
    ring

theorem join_unitPath {p : Parameter} (hp : p∈domain) (x s h : ℝ) (hh : h≠0) :
    (∫ u, joinScore (shift p (s+u*h)) x ∂Chaining.unitPath) =
      (logDensity x (shift p (s+h))-logDensity x (shift p (s)))/h := by
  unfold Chaining.unitPath
  rw [integral_Icc_eq_integral_Ioc,← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  have he := intervalIntegral.integral_comp_add_mul (f := fun u ↦ joinScore (shift p (u)) x)
    (a := 0) (b := 1) hh s
  simp only [mul_zero,mul_one,add_zero,smul_eq_mul] at he
  simp_rw [mul_comm _ h]
  rw [he,join_increment_integral hp x s (s+h)]
  ring

theorem join_unitPath_residual {p : Parameter} (hp : p∈domain) {s h : ℝ} (hh : h≠0)
    (x : ℝ) :
    (∫ u, (joinScore (shift p (s+u*h)) x-joinScore p x) ∂Chaining.unitPath) =
      (logDensity x (shift p (s+h))-logDensity x (shift p (s)))/h-joinScore p x := by
  have hi : Integrable (fun u ↦ joinScore (shift p (s+u*h)) x) Chaining.unitPath := by
    unfold Chaining.unitPath
    change IntegrableOn (fun u ↦ joinScore (shift p (s+u*h)) x) (Icc (0:ℝ) 1) volume
    rw [← intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num : (0:ℝ)≤1) (by finiteness)]
    -- use the direct affine substitution for integrability
    have h' := (join_score_intervalIntegrable hp x s (s+h)).comp_add_left s
    simp only [sub_self,add_sub_cancel_left] at h'
    have h'' := h'.comp_mul_left (c := h) (by finiteness) (by finiteness)
    simpa [mul_comm,div_self hh] using h''
  rw [integral_sub hi (integrable_const _),join_unitPath hp x s h hh,integral_const]
  simp

theorem join_normalizedL2 {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) :
    Tendsto (fun h : ℝ ↦ ∫ x,((logDensity x (shift p (p.2.1+h))-logDensity x p)/h-
      joinScore p x)^2 ∂law p) (𝓝[≠] 0) (𝓝 0) := by
  let := probability hp
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have hl := join_score_L2_continuous hp hv hv1
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp (hl.eventually (Iio_mem_nhds (half_pos hε)))
  have hnear : ∀ᶠ h : ℝ in 𝓝[≠] 0, |h|<δ :=
    nhdsWithin_le_nhds (by
      have he : {x : ℝ | |x|<δ}=Metric.ball 0 δ := by ext x; simp [Metric.mem_ball]
      rw [show {x : ℝ | |x|<δ}=Metric.ball 0 δ from he]
      exact Metric.ball_mem_nhds 0 hδ)
  have hnz : ∀ᶠ h : ℝ in 𝓝[≠] 0, h≠0 := self_mem_nhdsWithin
  filter_upwards [hnear,hnz] with h hh h0
  let g (u : ℝ) (x : ℝ) := joinScore (shift p (p.2.1+u*h)) x-joinScore p x
  have hg : Measurable (Function.uncurry g) :=
    ((join_score_joint_measurable p).comp (by
      show Measurable (fun z : ℝ × ℝ ↦ (p.2.1+z.1*h,z.2));fun_prop)).sub
      ((joinScore_measurable p).comp measurable_snd)
  have hLp (u : ℝ) : MemLp (g u) 2 (law p) :=
    ((score_shift_bounds hp hv hv1 (p.2.1+u*h)).1).sub (joinScore_memLp hp hv)
  have hbound (u : ℝ) (hu : u∈Icc (0:ℝ) 1) : (∫ x,g u x^2 ∂law p)≤ε/2 := by
    apply le_of_lt
    apply hsmall
    rw [Metric.mem_ball,Real.dist_eq,add_sub_cancel_left,abs_mul,abs_of_nonneg hu.1]
    exact (mul_le_of_le_one_left (abs_nonneg h) hu.2).trans_lt hh
  have hAE : ∀ᵐ u ∂Chaining.unitPath, u∈Icc (0:ℝ) 1 := by
    unfold Chaining.unitPath
    exact ae_restrict_mem measurableSet_Icc
  have hI := Chaining.path_integral_sq_le (μ := Chaining.unitPath) g hg (C := ε/2)
    (by positivity) (ae_of_all _ hLp) (hAE.mono hbound)
  have he (x : ℝ) : (∫ u,g u x ∂Chaining.unitPath) =
      (logDensity x (shift p (p.2.1+h))-logDensity x p)/h-joinScore p x :=
    join_unitPath_residual hp h0 x
  have h' := hI.2
  simp_rw [he] at h'
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (integral_nonneg fun x ↦ sq_nonneg _)]
  exact h'.trans_lt (by linarith)

theorem join_ratio_normalized {p : Parameter} (hp : p∈domain) (t : ℝ) :
    (∫ x,exp (logDensity x (shift p (t))-logDensity x p) ∂law p)=1 := by
  unfold law
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = exp (logDensity x p) :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul,← exp_add,add_sub_cancel]
  exact integral_density (shift_mem hp t)


theorem join_contrast_integrable {p : Parameter} (hp : p∈domain) (hv1 : p.1≤1) (t : ℝ) :
    Integrable (fun x ↦ logDensity x (shift p t)-logDensity x p) (law p) := by
  let := probability hp
  exact (MemLp.of_bound ((SgedKernel.logDensity_measurable (shift p t)).sub
    (SgedKernel.logDensity_measurable p)).aestronglyMeasurable (shiftBound p t)
    (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact contrast_bound hp hv1 t x) :
    MemLp _ 2 (law p)).integrable (by norm_num)

theorem join_mean_quadratic {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) :
    Tendsto (fun h : ℝ ↦ (∫ x,logDensity x (shift p (p.2.1+h))-logDensity x p ∂law p)/h^2)
      (𝓝[≠] 0) (𝓝 (-joinInformation p/2)) := by
  let := probability hp
  let Δ (h x : ℝ) := logDensity x (shift p (p.2.1+h))-logDensity x p
  have hF : ∀ᶠ h : ℝ in 𝓝[≠] 0, MemLp (fun x ↦ Δ h x/h) 2 (law p) := by
    apply Eventually.of_forall
    intro h
    apply MemLp.of_bound (((SgedKernel.logDensity_measurable (shift p (p.2.1+h))).sub
      (SgedKernel.logDensity_measurable p)).div_const h).aestronglyMeasurable
      (shiftBound p (p.2.1+h)/|h|)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_div]
      exact div_le_div_of_nonneg_right (contrast_bound hp hv1 _ x) (abs_nonneg _)
  have hsmall (ε : ℝ) (hε : 0<ε) :
      ∀ᶠ h : ℝ in 𝓝[≠] 0, ∀ x, |Δ h x|<ε := by
    have hc : Tendsto (fun h : ℝ ↦ shiftBound p (p.2.1+h)) (𝓝 0) (𝓝 0) := by
      apply (shiftBound_continuousAt hp).comp
      have hc : Continuous (fun h : ℝ ↦ p.2.1+h) := by fun_prop
      simpa only [add_zero] using hc.continuousAt (x := (0:ℝ)).tendsto
    filter_upwards [nhdsWithin_le_nhds (hc.eventually (Iio_mem_nhds hε))] with h hh x
    exact (contrast_bound hp hv1 _ x).trans_lt hh
  have h := Chaining.normalized_scalar_mean Δ (joinScore p) (joinScore_memLp hp hv)
    hF (join_normalizedL2 hp hv hv1) hsmall (Eventually.of_forall fun h ↦ join_ratio_normalized hp _)
  rw [joinScore_information hp hv] at h
  exact h

end Asymptotics.SgedSubunit
end
