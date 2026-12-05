module
public import Asymptotics.Families.GedCuspMean
public import Asymptotics.Families.GedSubunitLocation
public import Asymptotics.Held.Coordinates
import all Asymptotics.Families.GedCuspL2
import Mathlib.Tactic.FinCases

set_option linter.style.header false
set_option maxHeartbeats 400000
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit

local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 1)

theorem norm_coord (u : U) : ‖u‖=|u 0| := by
  apply (sq_eq_sq₀ (norm_nonneg _) (abs_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,sq_abs]

theorem scalar_inner (a : ℝ) (u : U) : ⟪Held.scalar a,u⟫=a*u 0 := by
  simp [Held.scalar,PiLp.inner_apply,mul_comm]

noncomputable def scoreField (p : Parameter) (x : ℝ) (u : U) : U :=
  Held.scalar (locationScore (u 0,p.2.1,p.2.2) x)

noncomputable def criterion (p : Parameter) (x : ℝ) (u : U) :=
  logDensity x (u 0,p.2.1,p.2.2)

noncomputable def info (p : Parameter) : Matrix (Fin 1) (Fin 1) ℝ :=
  !![locationInformation p]

theorem score_moments {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) :
    ScoreMoments (law p) (fun x ↦ scoreField p x (Held.scalar p.1)) (info p) := by
  let := law_isProbabilityMeasure hp
  have hI := locationInformation_pos hp hv
  have hi : (info p).PosDef := by
    have he : info p=Matrix.diagonal (fun _ : Fin 1 ↦ locationInformation p) := by
      ext i j;fin_cases i;fin_cases j;rfl
    rw [he,Matrix.posDef_diagonal_iff]
    exact fun _ ↦ hI
  refine ⟨hi,Held.measurable_scalar.comp (location_score_measurable p),?_,?_,?_⟩
  · intro u
    simp_rw [scoreField,scalar_inner]
    exact (location_score_memLp hp hv).mul_const _
  · intro u
    simp_rw [scoreField,scalar_inner]
    change (∫ x,locationScore p x*u 0 ∂law p)=0
    rw [integral_mul_const,location_score_centered hp,zero_mul]
  · intro u
    simp_rw [scoreField,scalar_inner]
    rw [variance_mul_const]
    change Var[locationScore p;law p]*(u 0)^2= _
    rw [location_score_variance hp hv,real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [info,Matrix.mulVec,dotProduct,locationInformation]
    ring

noncomputable def scoreError (p : Parameter) (t : ℝ) :=
  ∫ x,(locationScore (t,p.2.1,p.2.2) x-locationScore p x)^2 ∂law p

theorem scoreError_bound {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    {r : ℝ} (_hr : 0≤r) {t : ℝ} (ht : |t-p.1|≤r) :
    scoreError p t≤2*(exp ((r/p.2.1)^p.2.2)+1)*locationInformation p := by
  have hp1 := hp.1
  have h := score_shift_bounds hp hv hv1 t
  have h0 := location_score_memLp hp hv
  unfold scoreError
  calc
    _ ≤ ∫ x,2*(locationScore (t,p.2.1,p.2.2) x^2+locationScore p x^2) ∂law p := by
      apply integral_mono (h.1.sub h0).integrable_sq
        ((h.1.integrable_sq.add h0.integrable_sq).const_mul _)
      intro x
      change (locationScore (t,p.2.1,p.2.2) x-locationScore p x)^2 ≤
        2*(locationScore (t,p.2.1,p.2.2) x^2+locationScore p x^2)
      nlinarith [sq_nonneg (locationScore (t,p.2.1,p.2.2) x+locationScore p x)]
    _ ≤ _ := by
      rw [integral_const_mul,integral_add h.1.integrable_sq h0.integrable_sq,location_information hp hv]
      have hc := exp_le_exp.mpr (rpow_le_rpow (div_nonneg (abs_nonneg _) hp1.le)
        (div_le_div_of_nonneg_right ht hp1.le) hp.2.le)
      have hI := locationInformation_pos hp hv
      have hu := h.2.2.trans (mul_le_mul_of_nonneg_right hc hI.le)
      change _ ≤ 2*(exp ((r/p.2.1)^p.2.2)+1)*locationInformation p
      unfold locationInformation at hu ⊢
      linarith

noncomputable def radiusError (p : Parameter) (r : ℝ) :=
  sSup (scoreError p '' {t : ℝ | |t-p.1|≤r})

theorem radius_bdd {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    {r : ℝ} (hr : 0≤r) : BddAbove (scoreError p '' {t : ℝ | |t-p.1|≤r}) :=
  ⟨_,by rintro y ⟨t,ht,rfl⟩; exact scoreError_bound hp hv hv1 hr ht⟩

theorem radius_nonempty (p : Parameter) {r : ℝ} (hr : 0≤r) :
    (scoreError p '' {t : ℝ | |t-p.1|≤r}).Nonempty :=
  ⟨_,⟨p.1,by simpa, rfl⟩⟩

theorem radius_nonneg {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    {r : ℝ} (hr : 0≤r) : 0≤radiusError p r := by
  have h := le_csSup (radius_bdd hp hv hv1 hr)
    (show scoreError p p.1∈scoreError p '' {t : ℝ | |t-p.1|≤r} from ⟨_,by simpa,rfl⟩)
  exact (integral_nonneg fun x ↦ sq_nonneg _).trans h

noncomputable def Lmod (p : Parameter) (r : ℝ) : ℝ≥0 :=
  ⟨sqrt (radiusError p r),sqrt_nonneg _⟩

theorem Lmod_sq {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    {r : ℝ} (hr : 0≤r) : (Lmod p r : ℝ)^2=radiusError p r :=
  sq_sqrt (radius_nonneg hp hv hv1 hr)

theorem Lmod_bounded {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    ∃ M : ℝ≥0, ∀ r, 0<r → r≤1 → Lmod p r≤M := by
  refine ⟨Lmod p 1,fun r hr hr1 ↦ ?_⟩
  have h := csSup_le (radius_nonempty p hr.le) (fun y hy ↦
    le_csSup (radius_bdd hp hv hv1 (by norm_num : (0:ℝ)≤1)) (by
      obtain ⟨t,ht,rfl⟩ := hy
      exact ⟨t,ht.trans hr1,rfl⟩))
  change sqrt (radiusError p r)≤sqrt (radiusError p 1)
  exact sqrt_le_sqrt h

theorem Lmod_vanish {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    Tendsto (Lmod p) (𝓝[>] 0) (𝓝 0) := by
  apply NNReal.tendsto_coe.mp
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp
    ((location_score_L2_continuous hp hv hv1).eventually (Iio_mem_nhds (show 0<(ε/2)^2 by positivity)))
  have hevr : ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r ∧ r<δ := by
    exact (show ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r from self_mem_nhdsWithin).and
      (nhdsWithin_le_nhds (Iio_mem_nhds hδ))
  filter_upwards [hevr] with r hr
  change dist (sqrt (radiusError p r)) 0<ε
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (sqrt_nonneg _)]
  have h : radiusError p r≤(ε/2)^2 := csSup_le (radius_nonempty p hr.1.le) (by
    rintro y ⟨t,ht,rfl⟩
    apply le_of_lt
    apply hsmall
    rw [Metric.mem_ball,Real.dist_eq]
    exact ht.trans_lt hr.2)
  have h' := sqrt_le_sqrt h
  rw [sqrt_sq (by positivity : 0≤ε/2)] at h'
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- With the positive GED shape and standard deviation fixed, the free
location has the ordinary Gaussian limit throughout the finite-information
cusp stratum, including shape one. -/
theorem location_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion p) univ m) :
    Consistent P m.estimate (Held.scalar p.1) ∧
      Efficient P m.estimate (Held.scalar p.1) (info p) := by
  let := law_isProbabilityMeasure hp
  let θ : InteriorPoint U := ⟨univ,isOpen_univ,Held.scalar p.1,mem_univ _⟩
  let ms : EstimatorSequence Ω ℝ := ⟨fun n w ↦ m.estimate n w 0,
    fun n ↦ (PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)⟩
  have hms : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ ms := by
    unfold MaximizesInProbability at hm ⊢
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have h := hgood.2 (show Held.scalar t∈univ from mem_univ _)
    change sampleLogLikelihood sample (criterion p) n w (Held.scalar t) ≤
      sampleLogLikelihood sample (criterion p) n w (m.estimate n w) at h
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w t ≤
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (ms.estimate n w)
    exact h
  have hc0 := location_consistent hp sample ms hms
  have hc : Consistent P m.estimate θ.truth := by
    rw [Consistent,tendstoInMeasure_iff_dist] at hc0 ⊢
    intro ε hε
    refine (hc0 ε hε).congr ?_
    intro n
    apply congrArg P
    ext w
    simp only [dist_eq_norm,norm_coord]
    rfl
  have hℓ (q : U) : Measurable (fun x ↦ criterion p x q) := measurable_logDensity _
  have hcont (x : ℝ) : ContinuousOn (criterion p x) (Metric.closedBall θ.truth 1) := by
    change ContinuousOn (fun q : U ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-
      (|x-q 0|/p.2.1)^p.2.2) _
    exact (continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub (PiLp.continuous_apply 2 _ 0)).abs.div_const _))).continuousOn
  have hmeas : Measurable (fun z : ℝ × U ↦ scoreField p z.1 z.2) := by
    have hm1 : Measurable (fun z : ℝ × U ↦ (z.2 0,z.1)) :=
      (((PiLp.continuous_apply 2 _ 0).measurable.comp measurable_snd).prodMk measurable_fst)
    exact Held.measurable_scalar.comp ((location_score_joint_measurable p.2.1 p.2.2).comp hm1)
  have hS (q : U) (_ : q∈Metric.closedBall θ.truth 1) :
      MemLp (fun x ↦ scoreField p x q) 2 (law p) := by
    apply memLp_piLp_iff.mpr
    intro i
    simpa [scoreField,Held.scalar] using (score_shift_bounds hp hv hv1 (q 0)).1
  have hLp (r : ℝ) (hr : 0<r) (_ : r≤1) (q : U) (hq : q∈Metric.closedBall θ.truth r) :
      (∫ x,‖scoreField p x q-scoreField p x θ.truth‖^2 ∂law p)≤(Lmod p r : ℝ)^2 := by
    simp_rw [norm_coord,PiLp.sub_apply,sq_abs]
    rw [Lmod_sq hp hv hv1 hr.le]
    change scoreError p (q 0)≤radiusError p r
    apply le_csSup (radius_bdd hp hv hv1 hr.le)
    refine ⟨_,?_,rfl⟩
    simpa [Metric.mem_closedBall,dist_eq_norm,norm_coord,θ,Held.scalar] using hq
  have hpath (x : ℝ) (q q' : U) (_ : q∈Metric.closedBall θ.truth 1) (_ : q'∈Metric.closedBall θ.truth 1) :
      criterion p x q-criterion p x q'-⟪scoreField p x θ.truth,q-q'⟫ =
        ∫ t,⟪scoreField p x (q'+t • (q-q'))-scoreField p x θ.truth,q-q'⟫ ∂Chaining.unitPath := by
    let d := q 0-q' 0
    have he (t : ℝ) : ⟪scoreField p x (q'+t • (q-q'))-scoreField p x θ.truth,q-q'⟫ =
        (locationScore (q' 0+t*d,p.2.1,p.2.2) x-locationScore p x)*d := by
      simp only [inner_sub_left,scoreField,scalar_inner,PiLp.sub_apply,PiLp.add_apply,PiLp.smul_apply]
      change locationScore (q' 0+t*d,p.2.1,p.2.2) x*d-locationScore p x*d = _
      ring
    simp_rw [he,integral_mul_const,scoreField,scalar_inner,PiLp.sub_apply]
    by_cases hd : d=0
    · have hq : q 0=q' 0 := sub_eq_zero.mp hd
      simp [criterion,d,hd,hq]
    have h := location_unitPath_residual hp (s := q' 0) hd x
    have hdq : q' 0+d=q 0 := by dsimp [d]; ring
    rw [h,hdq]
    change criterion p x q-criterion p x q'-locationScore p x*d =
      ((logDensity x (q 0,p.2.1,p.2.2)-logDensity x (q' 0,p.2.1,p.2.2))/d-locationScore p x)*d
    unfold criterion
    field_simp
  have hmean : ∀ ε>0, ∃ δ>0, ∀ h : U, ‖h‖≤1 → ‖h‖<δ →
      |(∫ x, Chaining.shellResidual (criterion p) (fun x ↦ scoreField p x θ.truth) θ.truth h x ∂law p) +
        ⟪op (info p) h,h⟫/2|≤ε*‖h‖^2 := by
    intro ε hε
    obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhdsWithin_iff.mp
      ((location_mean_quadratic hp hv hv1).eventually (Metric.ball_mem_nhds _ hε))
    refine ⟨δ,hδ,fun h _ hh ↦ ?_⟩
    by_cases he : h 0=0
    · have hz : h=0 := by rw [← Held.scalar_coord h,he];rfl
      simp [hz,Chaining.shellResidual]
    have h' := hsmall (show h 0∈Metric.ball 0 δ ∩ {0}ᶜ from
      ⟨by simpa [Metric.mem_ball,Real.dist_eq,norm_coord] using hh,by simpa using he⟩)
    change dist ((∫ x,logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p ∂law p)/(h 0)^2)
      (-locationInformation p/2)<ε at h'
    rw [Real.dist_eq] at h'
    have hΔ : Integrable (fun x ↦ logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p) (law p) :=
      (integrable_logDensity hp (show (p.1+h 0,p.2.1,p.2.2)∈domain from hp)).sub (integrable_logDensity_truth hp)
    have hR : (∫ x,Chaining.shellResidual (criterion p) (fun x ↦ scoreField p x θ.truth) θ.truth h x ∂law p) =
        ∫ x,logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p ∂law p := by
      unfold Chaining.shellResidual criterion scoreField
      simp_rw [PiLp.add_apply,scalar_inner]
      change (∫ x,logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p-locationScore p x*h 0 ∂law p)=_
      rw [integral_sub hΔ ((location_score_memLp hp hv).integrable (by norm_num) |>.mul_const _),
        integral_mul_const,location_score_centered hp,zero_mul,sub_zero]
    have hI : ⟪op (info p) h,h⟫=locationInformation p*(h 0)^2 := by
      rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
      simp [info,Matrix.mulVec,dotProduct]
      ring
    rw [hR,hI,norm_coord,sq_abs]
    have hs : 0<(h 0)^2 := sq_pos_of_ne_zero he
    have hEq : (∫ x,logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p ∂law p)/(h 0)^2 -
        -locationInformation p/2 =
        ((∫ x,logDensity x (p.1+h 0,p.2.1,p.2.2)-logDensity x p ∂law p)+locationInformation p*(h 0)^2/2)/(h 0)^2 := by
      field_simp
      ring
    rw [hEq,abs_div,abs_of_pos hs] at h'
    exact (div_lt_iff₀ hs).mp h' |>.le
  have hnear : NearLocal.NearMaximizes sample (criterion p) θ.domain m := by
    intro ε hε
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono (by
        intro w hbad hgood
        apply hbad
        exact ⟨hgood.1,fun q hq ↦ (hgood.2 hq).trans (le_add_of_nonneg_right hε.le)⟩))
  exact (Chaining.nonsmooth_mle_limit_of_L2_path θ (criterion p) (scoreField p)
    (info p) (score_moments hp hv) (by norm_num : 0<(1:ℝ)) (subset_univ _)
    hℓ hcont hmeas hS (Lmod p) (Lmod_bounded hp hv hv1) (Lmod_vanish hp hv hv1) hLp hpath hmean
    (by decide) (by decide) sample m hc hnear).2


/-- The fixed reported standard deviation uses the actual positive-shape
conversion, not the clamped chart for free shape. -/
@[expose] noncomputable def heldReportedParam (μ σ v : ℝ) : Parameter :=
  (μ,σ/UnivariateML.Ged.sdFactor v,v)

theorem heldReportedParam_mem {μ σ v : ℝ} (hσ : 0<σ) (hv : 0<v) :
    heldReportedParam μ σ v∈domain := by
  have hf : 0<UnivariateML.Ged.sdFactor v := by
    unfold UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hv))
      (Gamma_pos_of_pos (one_div_pos.mpr hv)))
  exact ⟨div_pos hσ hf,hv⟩

theorem held_reported_finLogLikelihood_eq {μ σ v : ℝ} (hσ : 0<σ) (hv : 0<v)
    {n : ℕ} (x : Fin n → ℝ) (q : U) :
    finLogLikelihood (criterion (heldReportedParam μ σ v)) x q =
      UnivariateML.Ged.logLik v x (q 0,σ) := by
  have hp := heldReportedParam_mem (μ := μ) hσ hv
  change finLogLikelihood Ged.logDensity x (q 0,σ/UnivariateML.Ged.sdFactor v,v) = _
  rw [Ged.finLogLikelihood_eq]
  change UnivariateML.TwoPieceGED.kernelLogLik v x (q 0) (σ/UnivariateML.Ged.sdFactor v) = _
  have hb : 0<σ/UnivariateML.Ged.sdFactor v := hp.1
  rw [UnivariateML.TwoPieceGED.kernelLogLik_eq hv hb]
  have hf : 0<UnivariateML.Ged.sdFactor v := by
    unfold UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hv))
      (Gamma_pos_of_pos (one_div_pos.mpr hv)))
  simp [hf.ne']

theorem held_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion (heldReportedParam μ σ v)) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧
      Efficient P m.estimate (Held.scalar μ)
        (!![(v/(σ/UnivariateML.Ged.sdFactor v))^2*Gamma ((2*v-1)/v)/Gamma (1/v)]) :=
  location_mle_limit (heldReportedParam_mem hσ (by linarith)) hv hv1 sample m hm

end Asymptotics.GedSubunit
end
