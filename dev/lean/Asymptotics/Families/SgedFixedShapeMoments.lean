module
public import Asymptotics.Families.SgedHalfPowerMoments
public import Asymptotics.Families.SgedFixedShapeConsistency
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

noncomputable def fixedScore (p : Parameter) (x : ℝ) : V :=
  WithLp.toLp 2 ![joinScore p x,halfRateScore p true x,halfRateScore p false x]
noncomputable def fixedInformation (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ fixedScore p x i) (fun x ↦ fixedScore p x j) (law p)

theorem fixedScore_coord_measurable (p : Parameter) (i : Fin 3) :
    Measurable (fun x ↦ fixedScore p x i) := by
  fin_cases i
  · exact joinScore_measurable p
  · exact measurable_const.sub (halfPower_measurable p true p.1)
  · exact measurable_const.sub (halfPower_measurable p false p.1)

theorem fixedScore_measurable (p : Parameter) : Measurable (fixedScore p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp
  exact measurable_pi_iff.mpr (fixedScore_coord_measurable p)

theorem fixedScore_coord_memLp {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (i : Fin 3) :
    MemLp (fun x ↦ fixedScore p x i) 2 (law p) := by
  fin_cases i
  · exact joinScore_memLp hp hv
  · exact halfRateScore_memLp hp true
  · exact halfRateScore_memLp hp false

theorem fixedScore_coord_mean {p : Parameter} (hp : p∈domain) (i : Fin 3) :
    (∫ x,fixedScore p x i ∂law p)=0 := by
  fin_cases i
  · exact joinScore_mean hp
  · exact halfRateScore_mean hp true
  · exact halfRateScore_mean hp false

theorem fixedScore_inner (p : Parameter) (u : V) (x : ℝ) :
    ⟪fixedScore p x,u⟫=joinScore p x*u 0+halfRateScore p true x*u 1+halfRateScore p false x*u 2 := by
  simp [fixedScore,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply]
  ring

theorem fixedScore_projection_memLp {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (u : V) :
    MemLp (fun x ↦ ⟪fixedScore p x,u⟫) 2 (law p) := by
  simp_rw [fixedScore_inner]
  exact (((joinScore_memLp hp hv).mul_const _).add ((halfRateScore_memLp hp true).mul_const _)).add
    ((halfRateScore_memLp hp false).mul_const _)

theorem fixedScore_projection_mean {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (u : V) :
    (∫ x,⟪fixedScore p x,u⟫ ∂law p)=0 := by
  let := probability hp
  simp_rw [fixedScore_inner]
  have hL := ((joinScore_memLp hp hv).mul_const (u 0)).integrable (by norm_num)
  have hA := ((halfRateScore_memLp hp true).mul_const (u 1)).integrable (by norm_num)
  have hB := ((halfRateScore_memLp hp false).mul_const (u 2)).integrable (by norm_num)
  have hLA : Integrable (fun x ↦ joinScore p x*u 0+halfRateScore p true x*u 1) (law p) := hL.add hA
  rw [integral_add hLA hB,integral_add hL hA,integral_mul_const,integral_mul_const,integral_mul_const,
    joinScore_mean hp,halfRateScore_mean hp true,halfRateScore_mean hp false]
  ring

theorem fixedScore_variance {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (u : V) :
    Var[fun x ↦ ⟪fixedScore p x,u⟫;law p]=⟪op (fixedInformation p) u,u⟫ := by
  let := probability hp
  have h := fixedScore_coord_memLp hp hv
  rw [← covariance_self (fixedScore_projection_memLp hp hv u).aemeasurable,
    real_inner_comm u (op (fixedInformation p) u),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (u i)) (fun i ↦ (h i).mul_const (u i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,Finset.mul_sum,fixedInformation]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem fixedScore_left {p : Parameter} (hp : p∈domain) (u : V) {x : ℝ} (hx : x<p.2.1) :
    ⟪fixedScore p x,u⟫ =
      -(p.1/p.2.2.1)*((p.2.1-x)/p.2.2.1)^(p.1-1)*u 0+
      (leftFraction p/p.1-((p.2.1-x)/p.2.2.1)^p.1)*u 1+(rightFraction p/p.1)*u 2 := by
  rw [fixedScore_inner]
  unfold joinScore halfRateScore halfLoss halfPower
  rw [ite_eq_left hx]
  simp [indicator_of_mem (show x∈Iio p.2.1 from hx),indicator_of_notMem (show x∉Ioi p.2.1 from not_lt_of_ge hx.le)]

theorem fixedScore_right {p : Parameter} (hp : p∈domain) (u : V) {x : ℝ} (hx : p.2.1<x) :
    ⟪fixedScore p x,u⟫ =
      (p.1/p.2.2.2)*((x-p.2.1)/p.2.2.2)^(p.1-1)*u 0+
      (leftFraction p/p.1)*u 1+(rightFraction p/p.1-((x-p.2.1)/p.2.2.2)^p.1)*u 2 := by
  rw [fixedScore_inner]
  unfold joinScore halfRateScore halfLoss halfPower
  rw [ite_eq_right (not_lt_of_ge hx.le),ite_eq_left hx]
  simp [indicator_of_mem (show x∈Ioi p.2.1 from hx),indicator_of_notMem (show x∉Iio p.2.1 from not_lt_of_ge hx.le)]

theorem power_linear_independent_tail {v A B C : ℝ} (hv : 0<v)
    (he : ∀ t>0, A*t^(v-1)+B+C*t^v=0) : C=0 := by
  have h1 : Tendsto (fun t : ℝ ↦ A*t^(-1:ℝ)+B*t^(-v)+C) atTop (𝓝 C) := by
    have h := (tendsto_rpow_neg_atTop (show (0:ℝ)<1 by norm_num)).const_mul A
    have h' := (tendsto_rpow_neg_atTop hv).const_mul B
    simpa using (h.add h').add_const C
  have h0 : Tendsto (fun t : ℝ ↦ A*t^(-1:ℝ)+B*t^(-v)+C) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have h := he t ht
    have h' := congrArg (fun z : ℝ ↦ z*t^(-v)) h
    simp only [zero_mul,add_mul] at h'
    rw [mul_assoc A,← rpow_add ht,show v-1+ -v= -1 by ring,
      mul_assoc C,← rpow_add ht,show v+ -v=0 by ring,rpow_zero,mul_one] at h'
    exact h'.symm
  exact tendsto_nhds_unique h1 h0

theorem fixedScore_independent {p : Parameter} (hp : p∈domain) (u : V)
    (hae : (fun x ↦ ⟪fixedScore p x,u⟫)=ᵐ[law p] (fun _ ↦ 0)) : u=0 := by
  have hac : (volume : Measure ℝ)≪law p := fun A hA ↦ (SgedKernel.law_null_iff p A).mp hA
  have hcL : ContinuousOn (fun x ↦ ⟪fixedScore p x,u⟫) (Iio p.2.1) := by
    have hc (k : ℝ) : ContinuousOn (fun x : ℝ ↦ ((p.2.1-x)/p.2.2.1)^k) (Iio p.2.1) :=
      ((continuous_const.sub continuous_id).div_const _).continuousOn.rpow_const
        (fun x hx ↦ Or.inl (div_pos (sub_pos.mpr hx) hp.2.1).ne')
    apply ((((hc (p.1-1)).const_mul (-(p.1/p.2.2.1))).mul_const (u 0)).add
      ((continuousOn_const.sub (hc p.1)).mul_const (u 1))).add
        (continuousOn_const : ContinuousOn (fun _ : ℝ ↦ rightFraction p/p.1*u 2) (Iio p.2.1)) |>.congr
    intro x hx
    exact fixedScore_left hp u hx
  have hcR : ContinuousOn (fun x ↦ ⟪fixedScore p x,u⟫) (Ioi p.2.1) := by
    have hc (k : ℝ) : ContinuousOn (fun x : ℝ ↦ ((x-p.2.1)/p.2.2.2)^k) (Ioi p.2.1) :=
      ((continuous_id.sub continuous_const).div_const _).continuousOn.rpow_const
        (fun x hx ↦ Or.inl (div_pos (sub_pos.mpr hx) hp.2.2).ne')
    apply ((((hc (p.1-1)).const_mul (p.1/p.2.2.2)).mul_const (u 0)).add
      (continuousOn_const : ContinuousOn (fun _ : ℝ ↦ leftFraction p/p.1*u 1) (Ioi p.2.1))).add
        ((continuousOn_const.sub (hc p.1)).mul_const (u 2)) |>.congr
    intro x hx
    exact fixedScore_right hp u hx
  have hleft := Measure.eqOn_open_of_ae_eq (μ := volume) (ae_restrict_of_ae (hac.ae_eq hae)) isOpen_Iio hcL continuousOn_const
  have hright := Measure.eqOn_open_of_ae_eq (μ := volume) (ae_restrict_of_ae (hac.ae_eq hae)) isOpen_Ioi hcR continuousOn_const
  have heL (t : ℝ) (ht : 0<t) :
      -(p.1/p.2.2.1)*t^(p.1-1)*u 0+(leftFraction p/p.1-t^p.1)*u 1+rightFraction p/p.1*u 2=0 := by
    have hx : p.2.1-p.2.2.1*t<p.2.1 := by linarith [mul_pos hp.2.1 ht]
    have h := hleft (show p.2.1-p.2.2.1*t∈Iio p.2.1 from hx)
    change ⟪fixedScore p (p.2.1-p.2.2.1*t),u⟫=0 at h
    rw [fixedScore_left hp u hx,
      show (p.2.1-(p.2.1-p.2.2.1*t))/p.2.2.1=t by field_simp [hp.2.1.ne'];ring] at h
    exact h
  have heR (t : ℝ) (ht : 0<t) :
      p.1/p.2.2.2*t^(p.1-1)*u 0+leftFraction p/p.1*u 1+(rightFraction p/p.1-t^p.1)*u 2=0 := by
    have hx : p.2.1<p.2.1+p.2.2.2*t := by linarith [mul_pos hp.2.2 ht]
    have h := hright (show p.2.1+p.2.2.2*t∈Ioi p.2.1 from hx)
    change ⟪fixedScore p (p.2.1+p.2.2.2*t),u⟫=0 at h
    rw [fixedScore_right hp u hx,
      show (p.2.1+p.2.2.2*t-p.2.1)/p.2.2.2=t by field_simp [hp.2.2.ne'];ring] at h
    exact h
  have h1 : -u 1=0 := power_linear_independent_tail hp.1 (A := -(p.1/p.2.2.1)*u 0)
    (B := leftFraction p/p.1*u 1+rightFraction p/p.1*u 2) (fun t ht ↦ by linarith [heL t ht])
  have h2 : -u 2=0 := power_linear_independent_tail hp.1 (A := p.1/p.2.2.2*u 0)
    (B := leftFraction p/p.1*u 1+rightFraction p/p.1*u 2) (fun t ht ↦ by linarith [heR t ht])
  have hu1 : u 1=0 := neg_eq_zero.mp h1
  have hu2 : u 2=0 := neg_eq_zero.mp h2
  have h := heR 1 one_pos
  simp only [hu1,hu2,one_rpow,mul_one,mul_zero,add_zero] at h
  have hu0 : u 0=0 := (mul_eq_zero.mp h).resolve_left (div_ne_zero hp.1.ne' hp.2.2.ne')
  ext i
  fin_cases i <;> first | exact hu0 | exact hu1 | exact hu2

theorem fixedInformation_posDef {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) :
    (fixedInformation p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,fixedInformation,covariance_comm]
  intro x hx
  let u : V := WithLp.toLp 2 x
  suffices h : 0<Var[fun y ↦ ⟪fixedScore p y,u⟫;law p] by
    rw [fixedScore_variance hp hv,real_inner_comm,Matrix.inner_toEuclideanCLM] at h
    simpa [u] using h
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (fixedScore_projection_memLp hp hv u) hzero
  rw [fixedScore_projection_mean hp hv] at hae
  exact hx (congrArg WithLp.ofLp (fixedScore_independent hp u hae))

theorem fixedScore_moments {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) :
    ScoreMoments (law p) (fixedScore p) (fixedInformation p) :=
  ⟨fixedInformation_posDef hp hv,fixedScore_measurable p,fixedScore_projection_memLp hp hv,
    fixedScore_projection_mean hp hv,fixedScore_variance hp hv⟩
theorem fixedInformation_entry {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (i j : Fin 3) :
    fixedInformation p i j=∫ x,fixedScore p x i*fixedScore p x j ∂law p := by
  let := probability hp
  unfold fixedInformation
  rw [covariance_eq_sub (fixedScore_coord_memLp hp hv i) (fixedScore_coord_memLp hp hv j),
    fixedScore_coord_mean hp i,fixedScore_coord_mean hp j,zero_mul,sub_zero]
  rfl

theorem halfRateScore_second {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,halfRateScore p left x^2 ∂law p)=
      let w := if left then leftFraction p else rightFraction p
      w*(1/p.1+1)*(1/p.1)-(w/p.1)^2 := by
  let := probability hp
  let c := (if left then leftFraction p else rightFraction p)/p.1
  have h : MemLp (halfLoss p left) 2 (law p) := halfPower_memLp hp left (by linarith [hp.1])
  have he (x : ℝ) : halfRateScore p left x^2=c^2+halfLoss p left x^2-2*c*halfLoss p left x := by
    unfold halfRateScore c
    ring
  simp_rw [he]
  have hi : Integrable (fun x ↦ c^2+halfLoss p left x^2) (law p) :=
    (integrable_const _).add h.integrable_sq
  rw [integral_sub hi ((h.integrable (by norm_num)).const_mul _),
    integral_add (integrable_const _) h.integrable_sq,integral_const,halfLoss_second hp,
    integral_const_mul,halfLoss_mean hp]
  simp
  unfold c
  ring

theorem halfRateScore_cross {p : Parameter} (hp : p∈domain) :
    (∫ x,halfRateScore p true x*halfRateScore p false x ∂law p)=
      -(leftFraction p/p.1)*(rightFraction p/p.1) := by
  let := probability hp
  let a := leftFraction p/p.1
  let b := rightFraction p/p.1
  have hA : Integrable (halfLoss p true) (law p) := halfPower_integrable hp true (by linarith [hp.1])
  have hB : Integrable (halfLoss p false) (law p) := halfPower_integrable hp false (by linarith [hp.1])
  have he (x : ℝ) : halfRateScore p true x*halfRateScore p false x=
      a*b-a*halfLoss p false x-b*halfLoss p true x := by
    unfold halfRateScore
    simp only [ite_true,Bool.false_eq_true,ite_false]
    have hz : halfLoss p true x*halfLoss p false x=0 := halfPower_cross p p.1 p.1 x
    dsimp [a,b]
    nlinarith [hz]
  simp_rw [he]
  have hi : Integrable (fun x ↦ a*b-a*halfLoss p false x) (law p) :=
    (integrable_const _).sub (hB.const_mul _)
  rw [integral_sub hi (hA.const_mul _),integral_sub (integrable_const _) (hB.const_mul _),
    integral_const,integral_const_mul,integral_const_mul,halfLoss_mean hp,halfLoss_mean hp]
  simp [a,b]
  ring

theorem joinScore_rateScore_cross {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (left : Bool) :
    (∫ x,joinScore p x*halfRateScore p left x ∂law p)=
      (if left then p.1 else -p.1)/(width p*Gamma (1/p.1)) := by
  let := probability hp
  let c := (if left then leftFraction p else rightFraction p)/p.1
  have hL := joinScore_memLp hp hv
  have hA : MemLp (halfLoss p left) 2 (law p) := halfPower_memLp hp left (by linarith [hp.1])
  have he (x : ℝ) : joinScore p x*halfRateScore p left x= c*joinScore p x-joinScore p x*halfLoss p left x := by
    unfold halfRateScore c
    ring
  simp_rw [he]
  have hi : Integrable (fun x ↦ joinScore p x*halfLoss p left x) (law p) := hL.integrable_mul hA
  rw [integral_sub ((hL.integrable (by norm_num)).const_mul _) hi,integral_const_mul,
    joinScore_mean hp,joinScore_halfLoss_integral hp]
  cases left <;> simp <;> ring

noncomputable def explicitInformation (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  let a := leftFraction p
  let b := rightFraction p
  let g := p.1/(width p*Gamma (1/p.1))
  !![joinInformation p,g,-g;
    g,a*(1/p.1+1)*(1/p.1)-(a/p.1)^2,-(a/p.1)*(b/p.1);
    -g,-(a/p.1)*(b/p.1),b*(1/p.1+1)*(1/p.1)-(b/p.1)^2]

theorem fixedInformation_explicit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) :
    fixedInformation p=explicitInformation p := by
  ext i j
  rw [fixedInformation_entry hp hv i j]
  fin_cases i <;> fin_cases j
  · change (∫ x,joinScore p x*joinScore p x ∂law p)=joinInformation p
    simp_rw [← pow_two]
    exact joinScore_information hp hv
  · exact joinScore_rateScore_cross hp hv true
  · change (∫ x,joinScore p x*halfRateScore p false x ∂law p)=_
    simpa [explicitInformation,neg_div] using joinScore_rateScore_cross hp hv false
  · change (∫ x,halfRateScore p true x*joinScore p x ∂law p)=_
    simp_rw [mul_comm (halfRateScore p true _)]
    exact joinScore_rateScore_cross hp hv true
  · change (∫ x,halfRateScore p true x*halfRateScore p true x ∂law p)=_
    simp_rw [← pow_two]
    exact halfRateScore_second hp true
  · exact halfRateScore_cross hp
  · change (∫ x,halfRateScore p false x*joinScore p x ∂law p)=_
    simp_rw [mul_comm (halfRateScore p false _)]
    simpa [explicitInformation,neg_div] using joinScore_rateScore_cross hp hv false
  · change (∫ x,halfRateScore p false x*halfRateScore p true x ∂law p)=_
    simp_rw [mul_comm (halfRateScore p false _)]
    exact halfRateScore_cross hp
  · change (∫ x,halfRateScore p false x*halfRateScore p false x ∂law p)=_
    simp_rw [← pow_two]
    exact halfRateScore_second hp false
end Asymptotics.SgedSubunit
end
