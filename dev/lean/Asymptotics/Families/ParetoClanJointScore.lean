module

public import Asymptotics.Families.ParetoClanThresholdScore

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- The reported free-coordinate order is threshold, power, lower beta
shape, upper beta shape, physical scale. -/
def tail (v : W) : V := WithLp.toLp 2 (fun i ↦ v i.succ)

noncomputable def score (y : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases (ParetoClanThreshold.score y p) (fun i ↦ GB2.score y p i))

theorem score_zero (y : ℝ) (p : V) : score y p 0=ParetoClanThreshold.score y p := rfl

theorem score_succ (y : ℝ) (p : V) (i : Fin 4) : score y p i.succ=GB2.score y p i := rfl

theorem projected_score (y : ℝ) (p : V) (v : W) :
    ⟪score y p,v⟫_ℝ=ParetoClanThreshold.score y p*v 0+⟪GB2.score y p,tail v⟫_ℝ := by
  rw [PiLp.inner_apply,Fin.sum_univ_succ,PiLp.inner_apply]
  simp [score_zero,score_succ,tail,mul_comm]

theorem continuous_score (p : V) : Continuous (fun y ↦ score y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 5 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact ParetoClanThreshold.score_continuous p
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) j).comp (GB2.continuous_score p)

theorem projection_memLp {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (v : W) :
    MemLp (fun y ↦ ⟪score y p,v⟫_ℝ) 2 (GB2.law p) := by
  have hs := (memLp_two_iff_integrable_sq
    (ParetoClanThreshold.score_continuous p).aestronglyMeasurable).mpr
    (ParetoClanThreshold.score_sq_integrable hp hreg)
  have h := (hs.mul_const (v 0)).add ((GB2.scoreMoments hp).square_integrable (tail v))
  change MemLp (fun y ↦ ParetoClanThreshold.score y p*v 0+⟪GB2.score y p,tail v⟫_ℝ) 2
    (GB2.law p) at h
  simpa only [projected_score] using h

theorem projection_mean {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (v : W) :
    (∫ y,⟪score y p,v⟫_ℝ ∂GB2.law p)=0 := by
  let := GB2.law_isProbabilityMeasure hp
  simp_rw [projected_score]
  rw [integral_add ((ParetoClanThreshold.score_integrable hp hreg).mul_const _)
    (((GB2.scoreMoments hp).square_integrable (tail v)).integrable (by norm_num)),
    integral_mul_const,ParetoClanThreshold.score_centered hp hreg,
    (GB2.scoreMoments hp).centered,zero_mul,add_zero]

theorem coordinate_memLp {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (i : Fin 5) :
    MemLp (fun y ↦ score y p i) 2 (GB2.law p) := by
  have h := projection_memLp hp hreg (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

theorem coordinate_mean {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (i : Fin 5) :
    (∫ y,score y p i ∂GB2.law p)=0 := by
  have h := projection_mean hp hreg (EuclideanSpace.single i 1)
  simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Finset.sum_mul,Pi.single_apply] using h

/-- Nuisance scores grow at most polynomially in the log excess and
therefore are negligible compared to the threshold score at the edge. -/
theorem nuisance_negligible {p : V} (hp : p∈GB2.domain) (v : V) :
    Tendsto (fun y ↦ exp y*⟪GB2.score y p,v⟫_ℝ) atBot (𝓝 0) := by
  obtain ⟨C,hC,N,hbound⟩ := GB2.score_hessian_growth (S:={p})
    isCompact_singleton (singleton_subset_iff.mpr hp)
  have hlin : Tendsto (fun y : ℝ ↦ 2-y) atBot atTop :=
    tendsto_atTop_add_const_left _ 2 tendsto_neg_atBot_atTop
  have H := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero N).comp hlin).const_mul (C*‖v‖*exp 2)
  have H' : Tendsto (fun y : ℝ ↦ C*‖v‖*(2-y)^N*exp y) atBot (𝓝 0) := by
    simp only [mul_zero] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    change C*‖v‖*exp 2*((2-y)^N*exp (-(2-y)))=_
    rw [show -(2-y)=y-2 by ring,exp_sub]
    field_simp
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
  have hb := (hbound y p (mem_singleton p)).1
  have hprof : TrGamma.growthProfile 0 y=2-y := by
    unfold TrGamma.growthProfile
    rw [zero_mul,exp_zero,abs_of_nonpos hy]
    ring
  rw [hprof] at hb
  calc
    _ ≤ exp y*(‖GB2.score y p‖*‖v‖) :=
      mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) (exp_pos _).le
    _ ≤ exp y*(C*(2-y)^N*‖v‖) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hb (norm_nonneg _)) (exp_pos _).le
    _ = _ := by ring

/-- Full score rank including the moving threshold. Its inverse-gap
pole cannot be cancelled by any fixed-support nuisance score. -/
theorem score_independent {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (v : W) (h : ∃ c : ℝ, ∀ y, ⟪score y p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := h
  have he (y : ℝ) : (1-GB2.obsDerivative y p)*v 0+
      exp y*⟪GB2.score y p,tail v⟫_ℝ=exp y*c := by
    have hh := hc y
    rw [projected_score,ParetoClanThreshold.score] at hh
    have he := congrArg (fun x : ℝ ↦ exp y*x) hh
    dsimp at he
    rw [mul_add,show exp y*((1-GB2.obsDerivative y p)*exp (-y)*v 0)=
      (1-GB2.obsDerivative y p)*v 0 by
        rw [exp_neg]; field_simp] at he
    exact he
  have hL := (((GB2.obsDerivative_atBot hp).const_sub 1).mul_const (v 0)).add
    (nuisance_negligible hp (tail v))
  have hR := tendsto_exp_atBot.mul_const c
  have hL' : Tendsto (fun y ↦ exp y*c) atBot (𝓝 ((1-p 0*p 1)*v 0)) := by
    simp only [add_zero] at hL
    exact hL.congr' (Eventually.of_forall he)
  have hz : (1-p 0*p 1)*v 0=0 := by
    have hh := tendsto_nhds_unique hL' hR
    simpa using hh
  have hv0 : v 0=0 := (mul_eq_zero.mp hz).resolve_left (by linarith)
  have ht : tail v=0 := by
    apply GB2.score_independent hp
    refine ⟨c,fun y ↦ ?_⟩
    have hh := hc y
    rw [projected_score,hv0,mul_zero,zero_add] at hh
    exact hh
  ext i
  refine Fin.cases hv0 (fun j ↦ ?_) i
  exact congrArg (fun z : V ↦ z j) ht

noncomputable def information (p : V) : Matrix (Fin 5) (Fin 5) ℝ :=
  fun i j ↦ cov[fun y ↦ score y p i,fun y ↦ score y p j;GB2.law p]

theorem projection_variance {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (v : W) :
    Var[fun y ↦ ⟪score y p,v⟫_ℝ;GB2.law p]=⟪op (information p) v,v⟫_ℝ := by
  let := GB2.law_isProbabilityMeasure hp
  have h := coordinate_memLp hp hreg
  rw [← covariance_self (projection_memLp hp hreg v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    (information p).PosDef := by
  let := GB2.law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : W := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪score y p,v⟫_ℝ;GB2.law p] by
    rw [projection_variance hp hreg,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp hp hreg v) hzero
  have hac : (volume : Measure ℝ)≪GB2.law p := GB2LogLaw.law_volume_ac _ _ _ _
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_score p).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_independent hp hreg v ⟨_,congrFun he⟩))

theorem scoreMoments {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) :
    ScoreMoments (GB2.law p) (fun y ↦ score y p) (information p) :=
  ⟨information_posDef hp hreg,(continuous_score p).measurable,
    projection_memLp hp hreg,projection_mean hp hreg,projection_variance hp hreg⟩


/-- Observation derivative of the nuisance score, also the parameter
gradient of the log-observation derivative A. -/
noncomputable def obsScore (y : ℝ) (p : V) : V :=
  let z := y-log (p 3)
  let u := sigmoid (p 0*z)
  let k := (p 1+p 2)*u*(1-u)
  let w := p 1-(p 1+p 2)*u
  WithLp.toLp 2 ![w-p 0*z*k,p 0*(1-u),-(p 0)*u,p 0^2*k/(p 3)]

theorem obsScore_coord_deriv {p : V} (hp : p∈GB2.domain) (y : ℝ) (i : Fin 4) :
    HasDerivAt (fun x ↦ GB2.score x p i) (obsScore y p i) y := by
  have hz := (hasDerivAt_id y).sub_const (log (p 3))
  have hu := (hasDerivAt_sigmoid (p 0*(y-log (p 3)))).comp y (hz.const_mul (p 0))
  have hw := (hu.const_mul (-(p 1+p 2))).const_add (p 1)
  have hu0 := hu.log (sigmoid_pos _).ne'
  have hu1 := (hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'
  fin_cases i
  · convert (hz.mul hw).const_add (p 0)⁻¹ using 1
    · funext x; simp [GB2.score,sub_eq_add_neg] <;> ring <;> simp
    · simp [obsScore]; ring
  · convert hu0.const_add (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 1)) using 1
    · rfl
    · simp [obsScore]; field_simp [(sigmoid_pos (p 0*(y-log (p 3)))).ne']
  · convert hu1.const_add (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 2)) using 1
    · rfl
    · simp [obsScore]; field_simp [(sub_pos.mpr (sigmoid_lt_one (p 0*(y-log (p 3))))).ne']
  · convert (hw.const_mul (-(p 0))).div_const (p 3) using 1
    · funext x; simp [GB2.score,sub_eq_add_neg] <;> ring <;> simp
    · simp [obsScore]; ring

theorem obsScore_continuous (p : V) : Continuous (fun y ↦ obsScore y p) := by
  unfold obsScore
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> fun_prop

theorem obsScore_growth {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain) :
    ∃ C≥0, ∃ N : ℕ, ∀ i y p, p∈S → |obsScore y p i|≤C*(TrGamma.growthProfile 0 y)^N := by
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have g (i : Fin 4) : GB2.Growth S 0 (fun _ p ↦ p i) :=
    GB2.Growth.coeff hS (hc i).continuousOn
  have gl : GB2.Growth S 0 (fun _ p ↦ log (p 3)) :=
    GB2.Growth.coeff hS ((hc 3).continuousOn.log (fun p hp ↦ (hSD hp).2.2.2.ne'))
  have gi : GB2.Growth S 0 (fun _ p ↦ (p 3)⁻¹) :=
    GB2.Growth.coeff hS ((hc 3).continuousOn.inv₀ (fun p hp ↦ (hSD hp).2.2.2.ne'))
  have gz := (GB2.Growth.obs (S:=S) (B:=0)).sub gl
  have gu : GB2.Growth S 0 (fun y p ↦ sigmoid (p 0*(y-log (p 3)))) :=
    ⟨1,one_pos.le,0,fun y p hp ↦ by
      rw [pow_zero,mul_one,abs_of_pos (sigmoid_pos _)]
      exact (sigmoid_lt_one _).le⟩
  have gv := (GB2.Growth.const (S:=S) (B:=0) 1).sub gu
  have gw := (g 1).sub (((g 1).add (g 2)).mul gu)
  have gk := (((g 1).add (g 2)).mul gu).mul gv
  apply GB2.growth_uniform_fin (f:=fun i y p ↦ obsScore y p i)
  intro i
  fin_cases i
  · exact gw.sub (((g 0).mul gz).mul gk)
  · exact (g 0).mul gv
  · exact (g 0).neg.mul gu
  · simpa [obsScore,div_eq_mul_inv] using (((g 0).pow 2).mul gk).mul gi

theorem obsScore_memLp {p : V} (hp : p∈GB2.domain) (i : Fin 4) :
    MemLp (fun y ↦ obsScore y p i) 2 (GB2.law p) := by
  obtain ⟨C,hC,N,hb⟩ := obsScore_growth (S:={p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  have hm := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).comp (obsScore_continuous p)
  apply (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
  apply ((GB2.growthProfile_pow_integrable hp (N*2)).const_mul (C^2)).mono'
    (hm.pow 2).aestronglyMeasurable
  filter_upwards [] with y
  change ‖(obsScore y p i)^2‖ ≤ C^2*(TrGamma.growthProfile 0 y)^(N*2)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hh := pow_le_pow_left₀ (abs_nonneg _) (hb i y p (mem_singleton p)) 2
  rw [sq_abs,mul_pow,← pow_mul] at hh
  exact hh

theorem nuisance_negligible_top {p : V} (hp : p∈GB2.domain) (v : V) :
    Tendsto (fun y ↦ exp (-y)*⟪GB2.score y p,v⟫_ℝ) atTop (𝓝 0) := by
  obtain ⟨C,hC,N,hbound⟩ := GB2.score_hessian_growth (S:={p})
    isCompact_singleton (singleton_subset_iff.mpr hp)
  have hlin : Tendsto (fun y : ℝ ↦ 2+y) atTop atTop :=
    tendsto_atTop_add_const_left _ 2 tendsto_id
  have H := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero N).comp hlin).const_mul (C*‖v‖*exp 2)
  have H' : Tendsto (fun y : ℝ ↦ C*‖v‖*(2+y)^N*exp (-y)) atTop (𝓝 0) := by
    simp only [mul_zero] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    change C*‖v‖*exp 2*((2+y)^N*exp (-(2+y)))=_
    rw [show -(2+y)=-y-2 by ring,exp_sub]
    field_simp
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_ge_atTop (0:ℝ)] with y hy
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
  have hb := (hbound y p (mem_singleton p)).1
  have hprof : TrGamma.growthProfile 0 y=2+y := by
    unfold TrGamma.growthProfile
    rw [zero_mul,exp_zero,abs_of_nonneg hy]
    ring
  rw [hprof] at hb
  calc
    _ ≤ exp (-y)*(‖GB2.score y p‖*‖v‖) :=
      mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) (exp_pos _).le
    _ ≤ exp (-y)*(C*(2+y)^N*‖v‖) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hb (norm_nonneg _)) (exp_pos _).le
    _ = _ := by ring

/-- The mixed threshold--nuisance Bartlett identity. The expectation
of the true mixed Hessian equals minus the score covariance, again
with the moving-boundary terms evaluated explicitly. -/
theorem cross_mean {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (i : Fin 4) :
    (∫ y, -obsScore y p i*exp (-y) ∂GB2.law p) =
      -(∫ y, ParetoClanThreshold.score y p*GB2.score y p i ∂GB2.law p) := by
  let G (y : ℝ) := GB2.score y p i*ParetoClanThreshold.weightedDensity p (-1) y
  have hs : MemLp (fun y ↦ GB2.score y p i) 2 (GB2.law p) := by
    have h := (GB2.scoreMoments hp).square_integrable (EuclideanSpace.single i 1)
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h
  have hμ := (memLp_two_iff_integrable_sq
    (ParetoClanThreshold.score_continuous p).aestronglyMeasurable).mpr
    (ParetoClanThreshold.score_sq_integrable hp hreg)
  have he : MemLp (fun y : ℝ ↦ exp (-y)) 2 (GB2.law p) := by
    apply (memLp_two_iff_integrable_sq (continuous_exp.comp continuous_neg).aestronglyMeasurable).mpr
    have h := ParetoClanThreshold.exp_integrable hp (t:= -2) (by linarith)
      (by have hh := mul_pos hp.1 hp.2.2.1; linarith)
    convert h using 1
    funext y
    change (exp (-y))^2=exp (-2*y)
    rw [← exp_nat_mul]
    norm_num
  have hi : Integrable (fun y ↦ -obsScore y p i*exp (-y)) (GB2.law p) :=
    (obsScore_memLp hp i).neg.integrable_mul he
  have hj : Integrable (fun y ↦ ParetoClanThreshold.score y p*GB2.score y p i) (GB2.law p) :=
    hμ.integrable_mul hs
  have hd (y : ℝ) : HasDerivAt G
      (-(exp (GB2.logDensity y p)*(-obsScore y p i*exp (-y)+
        ParetoClanThreshold.score y p*GB2.score y p i))) y := by
    have H := (obsScore_coord_deriv hp y i).mul (ParetoClanThreshold.weightedDensity_deriv p (-1) y)
    convert H using 1
    unfold ParetoClanThreshold.weightedDensity ParetoClanThreshold.score
    rw [exp_add]
    ring
  have hInt := ((ParetoClanThreshold.integrable_density_mul p _).mp (hi.add hj)).neg
  have hb := nuisance_negligible hp (EuclideanSpace.single i 1)
  have ht := nuisance_negligible_top hp (EuclideanSpace.single i 1)
  have hb' : Tendsto (fun y ↦ exp y*GB2.score y p i) atBot (𝓝 0) := by
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using hb
  have ht' : Tendsto (fun y ↦ exp (-y)*GB2.score y p i) atTop (𝓝 0) := by
    simpa [PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using ht
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := hb'.mul (ParetoClanThreshold.weightedDensity_bot hp (t:= -2) (by linarith))
    simp only [zero_mul] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G ParetoClanThreshold.weightedDensity
    rw [mul_comm (exp y),mul_assoc,← exp_add]
    congr 2
    ring
  have htop : Tendsto G atTop (𝓝 0) := by
    have H := ht'.mul (ParetoClanThreshold.weightedDensity_top hp (t:=0)
      (by have hh := mul_pos hp.1 hp.2.2.1; linarith))
    simp only [zero_mul] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G ParetoClanThreshold.weightedDensity
    rw [mul_comm (exp (-y)),mul_assoc,← exp_add]
    congr 2
    ring
  have H := integral_of_hasDerivAt_of_tendsto hd hInt hbot htop
  rw [integral_neg,sub_self,neg_eq_zero,← ParetoClanThreshold.integral_density_mul] at H
  have hh := integral_add hi hj
  change (∫ y, -obsScore y p i*exp (-y)+ParetoClanThreshold.score y p*GB2.score y p i ∂GB2.law p)=_ at hh
  rw [hh] at H
  linarith

end Asymptotics.ParetoClanJoint
end
