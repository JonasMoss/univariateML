module
public import Asymptotics.Families.SgedFixedShapeMoments
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 4)
local notation "W" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

noncomputable def unitLoss (p : Parameter) (x : ℝ) := halfPower p true 1 x+halfPower p false 1 x
noncomputable def unitLogPower (p : Parameter) (x : ℝ) := unitLoss p x*log (unitLoss p x)
noncomputable def unitShapeScore (p : Parameter) (x : ℝ) := (∫ y,unitLogPower p y ∂law p)-unitLogPower p x
noncomputable def unitScore (p : Parameter) (x : ℝ) : V :=
  WithLp.toLp 2 ![joinScore p x,halfRateScore p true x,halfRateScore p false x,unitShapeScore p x]
noncomputable def unitInformation (p : Parameter) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ unitScore p x i) (fun x ↦ unitScore p x j) (law p)

theorem unitLoss_memLp {p : Parameter} (hp : p∈domain) :
    MemLp (unitLoss p) 4 (law p) := by
  let := probability hp
  have h (left : Bool) : MemLp (halfPower p left 1) 4 (law p) := by
    apply (integrable_norm_rpow_iff (halfPower_measurable p left _).aestronglyMeasurable
      (by norm_num) (by norm_num)).mp
    have hi := halfPower_integrable hp left (k := 4) (by norm_num)
    apply hi.congr
    exact ae_of_all _ fun x ↦ by
      change halfPower p left 4 x=‖halfPower p left 1 x‖ ^ (4:ℝ≥0∞).toReal
      rw [Real.norm_of_nonneg (halfPower_nonneg p hp left _ _),ENNReal.toReal_ofNat]
      cases left
      · by_cases hx : x∈Ioi p.2.1 <;> simp [halfPower,indicator_of_mem,indicator_of_notMem,hx]
      · by_cases hx : x∈Iio p.2.1 <;> simp [halfPower,indicator_of_mem,indicator_of_notMem,hx]
  exact (h true).add (h false)

theorem mul_log_bound {t : ℝ} (ht : 0≤t) : |t*log t|≤1+t^2 := by
  rcases eq_or_lt_of_le ht with rfl|ht
  · simp
  by_cases h : 1≤t
  · rw [abs_of_nonneg (mul_nonneg ht.le (log_nonneg h))]
    nlinarith [mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos ht) ht.le]
  · rw [abs_of_nonpos (mul_nonpos_of_nonneg_of_nonpos ht.le (log_nonpos ht.le (le_of_not_ge h)))]
    have hh := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (inv_pos.mpr ht)) ht.le
    rw [log_inv,mul_sub,mul_inv_cancel₀ ht.ne'] at hh
    nlinarith

theorem unitLogPower_memLp {p : Parameter} (hp : p∈domain) : MemLp (unitLogPower p) 2 (law p) := by
  let := probability hp
  have h4 := unitLoss_memLp hp
  have h2 : MemLp (fun x ↦ unitLoss p x^2) 2 (law p) := by
    exact (memLp_two_iff_integrable_sq ((h4.aestronglyMeasurable.pow 2))).mpr (by
      have hh := (integrable_norm_rpow_iff h4.aestronglyMeasurable (by norm_num) (by norm_num)).mpr h4
      convert hh using 1
      ext x
      change (unitLoss p x ^ 2)^2=‖unitLoss p x‖ ^ (4:ℝ≥0∞).toReal
      rw [ENNReal.toReal_ofNat,Real.norm_of_nonneg (show 0≤unitLoss p x from add_nonneg (halfPower_nonneg p hp true _ _) (halfPower_nonneg p hp false _ _))]
      rw [show (4:ℝ)=(4:ℕ) by norm_num,rpow_natCast]
      ring)

  have hm : Measurable (unitLoss p) := (halfPower_measurable p true _).add (halfPower_measurable p false _)
  refine ((memLp_const (1:ℝ)).add h2).mono' (hm.mul hm.log).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_eq_abs]
  exact mul_log_bound (add_nonneg (halfPower_nonneg p hp true _ _) (halfPower_nonneg p hp false _ _))

theorem unitShapeScore_memLp {p : Parameter} (hp : p∈domain) : MemLp (unitShapeScore p) 2 (law p) := by
  let := probability hp
  exact (memLp_const _).sub (unitLogPower_memLp hp)

theorem unitShapeScore_mean {p : Parameter} (hp : p∈domain) : (∫ x,unitShapeScore p x ∂law p)=0 := by
  let := probability hp
  unfold unitShapeScore
  rw [integral_sub (integrable_const _) ((unitLogPower_memLp hp).integrable (by norm_num)),integral_const]
  simp

theorem unitScore_coord_measurable (p : Parameter) (i : Fin 4) : Measurable (fun x ↦ unitScore p x i) := by
  fin_cases i
  · exact joinScore_measurable p
  · exact measurable_const.sub (halfPower_measurable p true p.1)
  · exact measurable_const.sub (halfPower_measurable p false p.1)
  · have hm : Measurable (unitLoss p) := (halfPower_measurable p true _).add (halfPower_measurable p false _)
    exact measurable_const.sub (hm.mul hm.log)

theorem unitScore_coord_memLp {p : Parameter} (hp : p∈domain) (hv : p.1=1) (i : Fin 4) :
    MemLp (fun x ↦ unitScore p x i) 2 (law p) := by
  fin_cases i
  · exact joinScore_memLp hp (by rw [hv];norm_num)
  · exact halfRateScore_memLp hp true
  · exact halfRateScore_memLp hp false
  · exact unitShapeScore_memLp hp

theorem unitScore_coord_mean {p : Parameter} (hp : p∈domain) (i : Fin 4) :
    (∫ x,unitScore p x i ∂law p)=0 := by
  fin_cases i
  · exact joinScore_mean hp
  · exact halfRateScore_mean hp true
  · exact halfRateScore_mean hp false
  · exact unitShapeScore_mean hp

theorem unitScore_inner (p : Parameter) (u : V) (x : ℝ) :
    ⟪unitScore p x,u⟫=⟪fixedScore p x,WithLp.toLp 2 ![u 0,u 1,u 2]⟫+unitShapeScore p x*u 3 := by
  rw [fixedScore_inner]
  simp [unitScore,PiLp.inner_apply,Fin.sum_univ_four]
  ring

theorem unitScore_projection_memLp {p : Parameter} (hp : p∈domain) (hv : p.1=1) (u : V) :
    MemLp (fun x ↦ ⟪unitScore p x,u⟫) 2 (law p) := by
  simp_rw [unitScore_inner]
  exact (fixedScore_projection_memLp hp (by rw [hv];norm_num) _).add ((unitShapeScore_memLp hp).mul_const _)

theorem unitScore_projection_mean {p : Parameter} (hp : p∈domain) (hv : p.1=1) (u : V) :
    (∫ x,⟪unitScore p x,u⟫ ∂law p)=0 := by
  let := probability hp
  have hv' : 1/2<p.1 := by rw [hv]; norm_num
  simp_rw [unitScore_inner]
  rw [integral_add ((fixedScore_projection_memLp hp hv' _).integrable (by norm_num))
    (((unitShapeScore_memLp hp).mul_const _).integrable (by norm_num)),fixedScore_projection_mean hp hv',
    integral_mul_const,unitShapeScore_mean hp,zero_mul,add_zero]

theorem unitLoss_left {p : Parameter} {x : ℝ} (hx : x<p.2.1) :
    unitLoss p x=(p.2.1-x)/p.2.2.1 := by
  simp [unitLoss,halfPower,indicator_of_mem (show x∈Iio p.2.1 from hx),
    indicator_of_notMem (show x∉Ioi p.2.1 from not_lt_of_ge hx.le)]
theorem unitLoss_right {p : Parameter} {x : ℝ} (hx : p.2.1<x) :
    unitLoss p x=(x-p.2.1)/p.2.2.2 := by
  simp [unitLoss,halfPower,indicator_of_mem (show x∈Ioi p.2.1 from hx),
    indicator_of_notMem (show x∉Iio p.2.1 from not_lt_of_ge hx.le)]

theorem unitScore_independent {p : Parameter} (hp : p∈domain) (hv : p.1=1) (u : V)
    (hae : (fun x ↦ ⟪unitScore p x,u⟫)=ᵐ[law p] (fun _ ↦ 0)) : u=0 := by
  let a : W := WithLp.toLp 2 ![u 0,u 1,u 2]
  have hac : (volume : Measure ℝ)≪law p := fun A hA ↦ (SgedKernel.law_null_iff p A).mp hA
  let c := ∫ y,unitLogPower p y ∂law p
  have heR {x : ℝ} (hx : p.2.1<x) :
      ⟪unitScore p x,u⟫ =
      (1/p.2.2.2)*u 0+leftFraction p*u 1+
        (rightFraction p-(x-p.2.1)/p.2.2.2)*u 2+
        (c-((x-p.2.1)/p.2.2.2)*log ((x-p.2.1)/p.2.2.2))*u 3 := by
    rw [unitScore_inner, fixedScore_right hp _ hx, hv]
    unfold unitShapeScore unitLogPower
    rw [unitLoss_right hx]
    simp [c,unitLogPower]
  have hcR : ContinuousOn (fun x ↦ ⟪unitScore p x,u⟫) (Ioi p.2.1) := by
    apply (show Continuous (fun x : ℝ ↦ (1/p.2.2.2)*u 0+leftFraction p*u 1+
        (rightFraction p-(x-p.2.1)/p.2.2.2)*u 2+
        (c-((x-p.2.1)/p.2.2.2)*log ((x-p.2.1)/p.2.2.2))*u 3) by
      have h : Continuous (fun x : ℝ ↦ (x-p.2.1)/p.2.2.2) := by fun_prop
      exact (continuous_const.add ((continuous_const.sub h).mul continuous_const)).add
        ((continuous_const.sub h.mul_log).mul continuous_const)).continuousOn.congr
    intro x hx
    exact heR hx
  have hright := Measure.eqOn_open_of_ae_eq (μ := volume) (ae_restrict_of_ae (hac.ae_eq hae)) isOpen_Ioi hcR continuousOn_const
  have he (t : ℝ) (ht : 0<t) :
      (1/p.2.2.2)*u 0+leftFraction p*u 1+(rightFraction p-t)*u 2+(c-t*log t)*u 3=0 := by
    have hx : p.2.1<p.2.1+p.2.2.2*t := by linarith [mul_pos hp.2.2 ht]
    have h := hright (show p.2.1+p.2.2.2*t∈Ioi p.2.1 from hx)
    change ⟪unitScore p (p.2.1+p.2.2.2*t),u⟫=0 at h
    rw [heR hx,show (p.2.1+p.2.2.2*t-p.2.1)/p.2.2.2=t by field_simp [hp.2.2.ne'];ring] at h
    exact h
  have h1 := he 1 one_pos
  have h2 := he 2 (by norm_num)
  have h4 := he 4 (by norm_num)
  rw [show (4:ℝ)=2*2 by norm_num,log_mul (by norm_num) (by norm_num)] at h4
  norm_num [log_one] at h1 h2 h4
  have hlog : 0<log 2 := log_pos (by norm_num)
  have hzero : log 2*u 3=0 := by linarith
  have hu3 := (mul_eq_zero.mp hzero).resolve_left hlog.ne'
  have hae' : (fun x ↦ ⟪fixedScore p x,a⟫)=ᵐ[law p] (fun _ ↦ 0) := by
    filter_upwards [hae] with x hx
    rw [unitScore_inner,hu3,mul_zero,add_zero] at hx
    exact hx
  have ha := fixedScore_independent hp a hae'
  ext i
  fin_cases i
  · exact congrArg (fun z : W ↦ z 0) ha
  · exact congrArg (fun z : W ↦ z 1) ha
  · exact congrArg (fun z : W ↦ z 2) ha
  · exact hu3
theorem unitScore_measurable (p : Parameter) : Measurable (unitScore p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  exact measurable_pi_iff.mpr (unitScore_coord_measurable p)

theorem unitScore_variance {p : Parameter} (hp : p∈domain) (hv : p.1=1) (u : V) :
    Var[fun x ↦ ⟪unitScore p x,u⟫;law p]=⟪op (unitInformation p) u,u⟫ := by
  let := probability hp
  have h := unitScore_coord_memLp hp hv
  rw [← covariance_self (unitScore_projection_memLp hp hv u).aemeasurable,
    real_inner_comm u (op (unitInformation p) u),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (u i)) (fun i ↦ (h i).mul_const (u i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,Finset.mul_sum,unitInformation]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem unitInformation_posDef {p : Parameter} (hp : p∈domain) (hv : p.1=1) :
    (unitInformation p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,unitInformation,covariance_comm]
  intro x hx
  let u : V := WithLp.toLp 2 x
  suffices h : 0<Var[fun y ↦ ⟪unitScore p y,u⟫;law p] by
    rw [unitScore_variance hp hv,real_inner_comm,Matrix.inner_toEuclideanCLM] at h
    simpa [u] using h
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (unitScore_projection_memLp hp hv u) hzero
  rw [unitScore_projection_mean hp hv] at hae
  exact hx (congrArg WithLp.ofLp (unitScore_independent hp hv u hae))

theorem unitScore_moments {p : Parameter} (hp : p∈domain) (hv : p.1=1) :
    ScoreMoments (law p) (unitScore p) (unitInformation p) :=
  ⟨unitInformation_posDef hp hv,unitScore_measurable p,unitScore_projection_memLp hp hv,
    unitScore_projection_mean hp hv,unitScore_variance hp hv⟩
end Asymptotics.SgedSubunit
end
