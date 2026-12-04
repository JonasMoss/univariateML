module

public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Local.Gaussian
public import Asymptotics.ExpFamily.DataTransform
public import UnivariateML.Family.Discrete2
import all UnivariateML.Family.Discrete2
import Mathlib.Analysis.PSeries
import Mathlib.Data.PNat.Equiv
import Mathlib.NumberTheory.Harmonic.Bounds
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.YuleSimonRegular

/-- Observation k is the positive count k+1; the sole coordinate is the
reported shape, not its logarithm. -/
abbrev Parameter := EuclideanSpace ℝ (Fin 1)
def domain : Set Parameter := {p | 0 < p 0}

noncomputable def logDensity (k : ℕ) (p : Parameter) : ℝ :=
  UnivariateML.YuleSimon.logLik (fun _ : Fin 1 ↦ k+1) (p 0)

noncomputable def mass (p : Parameter) (k : ℕ) : ℝ := Real.exp (logDensity k p)

theorem mass_pos (p : Parameter) (k : ℕ) : 0 < mass p k := Real.exp_pos _

noncomputable def harm (n : ℕ) : ℝ := ∑ j ∈ Finset.range n, ((j:ℝ)+1)⁻¹
theorem harm_nonneg (n : ℕ) : 0 ≤ harm n := Finset.sum_nonneg fun j _ ↦ by positivity

theorem harm_tendsto : Tendsto harm atTop atTop := by
  have hnot : ¬Summable (fun j : ℕ ↦ ((j:ℝ)+1)⁻¹) := by
    intro h
    apply Real.not_summable_natCast_inv
    exact (summable_nat_add_iff (f := fun n : ℕ ↦ (n:ℝ)⁻¹) 1).mp (by simpa using h)
  exact (not_summable_iff_tendsto_nat_atTop_of_nonneg (fun j ↦ by positivity)).mp hnot

theorem harm_log (n : ℕ) : Real.log (n+1:ℝ) ≤ harm n := by
  have h := log_add_one_le_harmonic n
  simpa [harm,harmonic,Nat.cast_add, Nat.cast_one] using h

noncomputable def logs (ρ : ℝ) (n : ℕ) : ℝ :=
  ∑ j ∈ Finset.range n, (Real.log ((j:ℝ)+1)-Real.log (ρ+((j:ℝ)+1)))

noncomputable def survival (ρ : ℝ) (n : ℕ) : ℝ := Real.exp (logs ρ n)

theorem log_gap_bounds {u v : ℝ} (hu : 0 < u) (huv : u ≤ v) :
    (v-u)/v ≤ Real.log v-Real.log u ∧ Real.log v-Real.log u ≤ (v-u)/u := by
  have hv := hu.trans_le huv
  have h0 := Real.log_le_sub_one_of_pos (div_pos hu hv)
  have h1 := Real.log_le_sub_one_of_pos (div_pos hv hu)
  rw [Real.log_div hu.ne' hv.ne'] at h0
  rw [Real.log_div hv.ne' hu.ne'] at h1
  constructor
  · rw [sub_div,div_self hv.ne']
    linarith
  · rw [sub_div,div_self hu.ne']
    exact h1

theorem logs_bound {ρ : ℝ} (hρ : 0 < ρ) (n : ℕ) :
    -ρ*harm n ≤ logs ρ n ∧ logs ρ n ≤ -(ρ/(ρ+1))*harm n := by
  unfold logs harm
  rw [Finset.mul_sum,Finset.mul_sum]
  constructor
  · apply Finset.sum_le_sum
    intro j _
    have hj : 0 < (j:ℝ)+1 := by positivity
    have h := (log_gap_bounds hj (by linarith : (j:ℝ)+1 ≤ ρ+((j:ℝ)+1))).2
    rw [show ρ+((j:ℝ)+1)-((j:ℝ)+1)=ρ by ring] at h
    rw [div_eq_mul_inv] at h
    linarith
  · apply Finset.sum_le_sum
    intro j _
    have hj : 0 < (j:ℝ)+1 := by positivity
    have h := (log_gap_bounds hj (by linarith : (j:ℝ)+1 ≤ ρ+((j:ℝ)+1))).1
    rw [show ρ+((j:ℝ)+1)-((j:ℝ)+1)=ρ by ring] at h
    have hl : ρ/(ρ+1)*((j:ℝ)+1)⁻¹ ≤ ρ/(ρ+((j:ℝ)+1)) := by
      rw [← div_eq_mul_inv,div_div]
      apply div_le_div_of_nonneg_left hρ.le (by positivity)
      nlinarith [mul_nonneg hρ.le (Nat.cast_nonneg (α := ℝ) j)]
    linarith

theorem survival_tendsto {ρ : ℝ} (hρ : 0 < ρ) : Tendsto (survival ρ) atTop (𝓝 0) := by
  have hc : 0 < ρ/(ρ+1) := by positivity
  have h := tendsto_neg_atTop_atBot.comp (harm_tendsto.const_mul_atTop hc)
  have he := Real.tendsto_exp_atBot.comp h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
  · exact Eventually.of_forall fun _ ↦ (Real.exp_pos _).le
  · exact Eventually.of_forall fun n ↦ Real.exp_le_exp.mpr (by
      change logs ρ n ≤ -(ρ/(ρ+1)*harm n)
      linarith [(logs_bound hρ n).2])

theorem logDensity_formula (p : Parameter) (k : ℕ) :
    logDensity k p = Real.log (p 0)+logs (p 0) (k+1)-Real.log (k+1:ℝ) := by
  simp [logDensity,UnivariateML.YuleSimon.logLik,logs]

theorem survival_succ {ρ : ℝ} (hρ : 0 < ρ) (n : ℕ) :
    survival ρ (n+1) = survival ρ n*((n:ℝ)+1)/(ρ+((n:ℝ)+1)) := by
  unfold survival logs
  rw [Finset.sum_range_succ,Real.exp_add,Real.exp_sub,Real.exp_log (by positivity),
    Real.exp_log (by positivity)]
  ring

theorem mass_telescopes {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    mass p k = survival (p 0) k-survival (p 0) (k+1) := by
  rw [mass,logDensity_formula,Real.exp_sub,Real.exp_add,Real.exp_log hp,
    Real.exp_log (by positivity),survival_succ hp]
  change p 0*survival (p 0) (k+1)/((k:ℝ)+1) = _
  rw [survival_succ hp]
  have hp0 : 0 < p 0 := hp
  field_simp [show (p 0+((k:ℝ)+1)) ≠ 0 by positivity,show ((k:ℝ)+1) ≠ 0 by positivity,
    show (1+p 0+(k:ℝ)) ≠ 0 by positivity]
  ring

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1 := by
  apply (hasSum_iff_tendsto_nat_of_nonneg (fun k ↦ (mass_pos p k).le) _).mpr
  have h (n : ℕ) : ∑ k ∈ Finset.range n, mass p k = 1-survival (p 0) n := by
    induction n with
    | zero => simp [survival,logs]
    | succ n ih => rw [Finset.sum_range_succ,ih,mass_telescopes hp]; ring
  simp_rw [h]
  simpa using (survival_tendsto hp).const_sub 1

noncomputable def law (p : Parameter) : Measure ℕ := by
  classical
  exact if p ∈ domain then Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k)
    else Measure.dirac 0

theorem law_eq {p : Parameter} (hp : p ∈ domain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by simp [law,hp]

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ domain
  · rw [law_eq hp]
    exact (mass_normalized hp).isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos p k).le)
  · simp [law,hp]
    infer_instance

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos p k).le]

noncomputable def LR (u w : Parameter) (k : ℕ) := Real.exp (logDensity k w-logDensity k u)

theorem log_ratio_bound {u w : Parameter} (hu : u ∈ domain) (huw : u 0 ≤ w 0) (k : ℕ) :
    logDensity k w-logDensity k u ≤ Real.log (w 0/u 0)-
      ((w 0-u 0)/(w 0+1))*harm (k+1) := by
  have hu0 : 0 < u 0 := hu
  have hw : 0 < w 0 := hu0.trans_le huw
  rw [logDensity_formula,logDensity_formula,Real.log_div hw.ne' hu0.ne']
  have hs : logs (w 0) (k+1)-logs (u 0) (k+1) ≤ -((w 0-u 0)/(w 0+1))*harm (k+1) := by
    unfold logs harm
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    apply Finset.sum_le_sum
    intro j _
    have hj : 0 < (j:ℝ)+1 := by positivity
    have h := (log_gap_bounds (show 0 < u 0+((j:ℝ)+1) by positivity)
      (show u 0+((j:ℝ)+1) ≤ w 0+((j:ℝ)+1) by linarith)).1
    rw [show w 0+((j:ℝ)+1)-(u 0+((j:ℝ)+1))=w 0-u 0 by ring] at h
    have hl : (w 0-u 0)/(w 0+1)*((j:ℝ)+1)⁻¹ ≤ (w 0-u 0)/(w 0+((j:ℝ)+1)) := by
      rw [← div_eq_mul_inv,div_div]
      apply div_le_div_of_nonneg_left (sub_nonneg.mpr huw) (by positivity)
      nlinarith [mul_nonneg hw.le (Nat.cast_nonneg (α := ℝ) j)]
    linarith
  linarith

theorem mass_ratio_bound {u w : Parameter} (hu : u ∈ domain) (huw : u 0 ≤ w 0) (k : ℕ) :
    mass w k ≤ (w 0/u 0)*Real.exp (-((w 0-u 0)/(w 0+1))*harm (k+1))*mass u k := by
  have hu0 : 0 < u 0 := hu
  have hw : 0 < w 0 := hu0.trans_le huw
  have h := Real.exp_le_exp.mpr (log_ratio_bound hu huw k)
  rw [Real.exp_sub,Real.exp_sub,Real.exp_log (div_pos hw hu0)] at h
  rw [neg_mul,Real.exp_neg,← div_eq_mul_inv]
  exact (div_le_iff₀ (mass_pos u k)).mp h

theorem harm_exp_bound {c h : ℝ} (hc : 0 < c) (hh : 0 ≤ h) :
    Real.exp (-c*h)*h^2 ≤ (2/c)^2 := by
  have h1 := Real.add_one_le_exp (c*h/2)
  have h2 : 0 ≤ c*h/2 := by positivity
  have h3 : h ≤ (2/c)*Real.exp (c*h/2) := by
    rw [div_mul_eq_mul_div]
    apply (le_div_iff₀ hc).mpr
    linarith
  have h4 := pow_le_pow_left₀ hh h3 2
  rw [mul_pow,← Real.exp_nat_mul] at h4
  norm_num at h4
  rw [show (2:ℝ)*(c*h/2)=c*h by ring] at h4
  calc
    _ ≤ Real.exp (-c*h)*((2/c)^2*Real.exp (c*h)) := mul_le_mul_of_nonneg_left h4 (Real.exp_pos _).le
    _ = _ := by rw [← mul_assoc,mul_comm (Real.exp (-c*h)),mul_assoc,← Real.exp_add,show -c*h+c*h=0 by ring,Real.exp_zero,mul_one]

theorem harm_memLp {p : Parameter} (hp : p ∈ domain) :
    MemLp (fun k : ℕ ↦ harm (k+1)) 2 (law p) := by
  have hp0 : 0 < p 0 := hp
  let u : Parameter := WithLp.toLp 2 ![p 0/2]
  have hu : u ∈ domain := half_pos hp0
  let c := (p 0-u 0)/(p 0+1)
  have hc : 0 < c := by dsimp [c,u]; change 0 < (p 0-p 0/2)/(p 0+1); exact div_pos (by linarith) (by positivity)
  have huw : u 0 ≤ p 0 := by change p 0/2 ≤ p 0; linarith
  have hsum : Summable (fun k : ℕ ↦ mass p k*(harm (k+1))^2) := by
    refine Summable.of_nonneg_of_le (fun k ↦ mul_nonneg (mass_pos p k).le (sq_nonneg _))
      (fun k ↦ ?_) ((mass_normalized hu).summable.mul_left (p 0/u 0*(2/c)^2))
    have h := mul_le_mul_of_nonneg_right (mass_ratio_bound hu huw k) (sq_nonneg (harm (k+1)))
    have h' := mul_le_mul_of_nonneg_left (harm_exp_bound hc (harm_nonneg (k+1)))
      (mul_nonneg (div_nonneg hp0.le (show 0 ≤ u 0 from (show 0 < u 0 from hu).le)) (mass_pos u k).le)
    change _ ≤ p 0/u 0*Real.exp (-c*harm (k+1))*mass u k*(harm (k+1))^2 at h
    nlinarith only [h,h']
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [law_eq hp,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simpa only [ENNReal.toReal_ofReal (mass_pos p _).le,Real.norm_of_nonneg (sq_nonneg _)] using hsum

theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law p) := by
  have hp0 : 0 < p 0 := hp
  have hi := (harm_memLp hp).integrable (by norm_num)
  have hB : Integrable (fun k : ℕ ↦ |Real.log (p 0)|+(p 0+1)*harm (k+1)) (law p) :=
    (integrable_const _).add (hi.const_mul _)
  apply hB.mono' Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun k ↦ ?_
  have hlog : Real.log (k+1:ℝ) ≤ harm (k+1) := by
    exact (Real.log_le_log (by positivity) (by push_cast; linarith : (k:ℝ)+1 ≤ ((k+1:ℕ):ℝ)+1)).trans (harm_log (k+1))
  have hh := logs_bound hp0 (k+1)
  have hle : logDensity k p ≤ 0 := by
    exact DiscreteCommon.logDensity_nonpos (L := logDensity)
      (fun q hq ↦ mass_normalized hq) hp k
  rw [Real.norm_of_nonpos hle,logDensity_formula]
  nlinarith [neg_abs_le (Real.log (p 0))]

theorem mass_zero {p : Parameter} (hp : p ∈ domain) : mass p 0 = p 0/(p 0+1) := by
  rw [mass,logDensity_formula]
  simp only [Nat.zero_add,logs,Finset.sum_range_one,Nat.cast_zero,zero_add,Real.log_one,zero_sub,sub_zero]
  rw [← sub_eq_add_neg,Real.exp_sub,Real.exp_log hp,Real.exp_log (show 0 < p 0+1 from add_pos hp zero_lt_one)]

noncomputable def recover (q : ℝ) : Parameter := WithLp.toLp 2 ![q/(1-q)]

theorem recover_mass {p : Parameter} (hp : p ∈ domain) : recover (mass p 0) = p := by
  have hp0 : 0 < p 0 := hp
  rw [mass_zero hp]
  ext i
  fin_cases i
  change (p 0/(p 0+1))/(1-p 0/(p 0+1)) = p 0
  have h : 1-p 0/(p 0+1)=1/(p 0+1) := by field_simp [show p 0+1 ≠ 0 by positivity]; ring
  rw [h]
  field_simp [show p 0+1 ≠ 0 by positivity]

theorem recover_continuousAt {p : Parameter} (hp : p ∈ domain) : ContinuousAt recover (mass p 0) := by
  have h : 1-mass p 0 ≠ 0 := by
    rw [mass_zero hp]
    exact (sub_pos.mpr ((div_lt_one (add_pos hp zero_lt_one)).mpr (by linarith))).ne'
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 1 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  exact continuousAt_id.div (continuousAt_const.sub continuousAt_id) h

theorem mass_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p → δ ≤ |mass q 0-mass p 0| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have hh := h (show dist (mass q 0) (mass p 0) < δ by simpa [Real.dist_eq] using hn)
  rw [recover_mass hp,recover_mass hq] at hh
  exact (not_lt_of_ge hdist) hh

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation hp hε
  exact DiscreteCommon.excludes_of_count_law sample
    (fun q hq ↦ mass_normalized hq) hp (integrable_logDensity hp) (singleton hp)
    ({0}:Finset ℕ) hd (fun q hq ↦ ⟨hq.1,0,by simp,h q hq.1 hq.2⟩)

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 1)

theorem isOpen_domain : IsOpen domain :=
  isOpen_lt continuous_const (pr 0).continuous

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,isOpen_domain,p,hp⟩

noncomputable def radius (p : Parameter) := p 0/2

theorem radius_pos {p : Parameter} (hp : p ∈ domain) : 0 < radius p := half_pos hp

theorem ball_interval {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) : p 0/2 ≤ q 0 ∧ q 0 ≤ 2*p 0 := by
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h : |q 0-p 0| ≤ radius p := (PiLp.norm_apply_le (q-p) 0).trans hd
  have hh := abs_le.mp h
  have hp0 : 0 < p 0 := hp
  unfold radius at hh
  constructor <;> linarith [hh.1,hh.2]

theorem ball_subset {p : Parameter} (hp : p ∈ domain) :
    Metric.closedBall p (radius p) ⊆ domain := fun q hq ↦ (half_pos hp).trans_le (ball_interval hp hq).1

noncomputable def scalarScore (k : ℕ) (ρ : ℝ) :=
  ρ⁻¹-∑ j ∈ Finset.range (k+1), (ρ+((j:ℝ)+1))⁻¹
noncomputable def scalarHessian (k : ℕ) (ρ : ℝ) :=
  -(ρ⁻¹)^2+∑ j ∈ Finset.range (k+1), ((ρ+((j:ℝ)+1))⁻¹)^2

noncomputable def score (k : ℕ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![scalarScore k (p 0)]

noncomputable def hessianMatrix (k : ℕ) (p : Parameter) : Matrix (Fin 1) (Fin 1) ℝ :=
  fun _ _ ↦ scalarHessian k (p 0)

noncomputable def hessian (k : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter := op (hessianMatrix k p)

theorem op_apply (A : Matrix (Fin 1) (Fin 1) ℝ) (v : Parameter) (i : Fin 1) :
    (op A v) i = A i 0*v 0 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_one]

theorem logDensity_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (logDensity k) (innerSL ℝ (score k p)) p := by
  have hp0 : 0 < p 0 := hp
  have h0 := (pr 0).hasFDerivAt (x := p)
  have hterm (j : ℕ) : HasFDerivAt (fun q : Parameter ↦ Real.log ((j:ℝ)+1)-Real.log (q 0+((j:ℝ)+1)))
      (-(p 0+((j:ℝ)+1))⁻¹ • pr 0) p := by
    have h := (hasFDerivAt_const (Real.log ((j:ℝ)+1)) p).sub
      ((h0.add_const ((j:ℝ)+1)).log (show p 0+((j:ℝ)+1) ≠ 0 by positivity))
    apply h.congr_fderiv
    ext v
    simp [smul_apply]
  have h := ((h0.log hp0.ne').add (HasFDerivAt.fun_sum (u := Finset.range (k+1)) (fun j _ ↦ hterm j))).sub_const
    (Real.log (k+1:ℝ))
  refine (h.congr_of_eventuallyEq (Eventually.of_forall fun q ↦ logDensity_formula q k)).congr_fderiv ?_
  ext v
  simp [score,scalarScore,PiLp.inner_apply,Fin.sum_univ_one,smul_apply,ContinuousLinearMap.sum_apply,
    ← Finset.sum_neg_distrib,← Finset.sum_mul]
  rw [Finset.sum_neg_distrib,← Finset.sum_mul]
  ring

theorem scalarScore_deriv (k : ℕ) {ρ : ℝ} (hρ : 0 < ρ) :
    HasDerivAt (scalarScore k) (scalarHessian k ρ) ρ := by
  have h (j : ℕ) : HasDerivAt (fun x : ℝ ↦ (x+((j:ℝ)+1))⁻¹)
      (-((ρ+((j:ℝ)+1))⁻¹)^2) ρ := by
    convert ((hasDerivAt_id ρ).add_const ((j:ℝ)+1)).inv (show ρ+((j:ℝ)+1) ≠ 0 by positivity) using 1 <;> first | rfl | (simp [_root_.zpow_neg,inv_pow,div_eq_mul_inv])
  have h0 := hasDerivAt_inv hρ.ne'
  have hh := h0.sub (HasDerivAt.fun_sum (u := Finset.range (k+1)) fun j _ ↦ h j)
  convert hh using 1 <;> first | rfl | (unfold scalarHessian; simp [Finset.sum_neg_distrib,inv_pow,div_eq_mul_inv])

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (score k) (hessian k p) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  have h := (scalarScore_deriv k hp).comp_hasFDerivAt p ((pr 0).hasFDerivAt)
  change HasFDerivAt (fun p : Parameter ↦ scalarScore k (p 0)) _ p
  refine h.congr_fderiv ?_
  ext v
  simp [hessian,op_apply,hessianMatrix,smul_apply]

noncomputable def B (p : Parameter) (k : ℕ) := 2/p 0+harm (k+1)
noncomputable def D (p : Parameter) (k : ℕ) := (2/p 0)^2+harm (k+1)

theorem B_nonneg {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 ≤ B p k :=
  add_nonneg (div_nonneg (by norm_num) (show 0 < p 0 from hp).le) (harm_nonneg _)

theorem D_nonneg (p : Parameter) (k : ℕ) : 0 ≤ D p k := add_nonneg (sq_nonneg _) (harm_nonneg _)

theorem B_memLp (p u : Parameter) (hu : u ∈ domain) : MemLp (B p) 2 (law u) :=
  (memLp_const _).add (harm_memLp hu)

theorem D_integrable (p u : Parameter) (hu : u ∈ domain) : Integrable (D p) (law u) :=
  (integrable_const _).add ((harm_memLp hu).integrable (by norm_num))

theorem inv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) : (q 0)⁻¹ ≤ 2/p 0 := by
  have hp0 : 0 < p 0 := hp
  have h := (inv_le_inv₀ (ball_subset hp hq) (half_pos hp0)).mpr (ball_interval hp hq).1
  simpa [show (p 0/2)⁻¹ = 2/p 0 by field_simp [hp0.ne']] using h

theorem score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 1) : ‖score k q i‖ ≤ B p k := by
  have hq0 : 0 < q 0 := ball_subset hp hq
  have hh : 0 ≤ ∑ j ∈ Finset.range (k+1), (q 0+((j:ℝ)+1))⁻¹ :=
    Finset.sum_nonneg fun j _ ↦ by positivity
  have hsum : (∑ j ∈ Finset.range (k+1), (q 0+((j:ℝ)+1))⁻¹) ≤ harm (k+1) := by
    apply Finset.sum_le_sum
    intro j _
    exact (inv_le_inv₀ (by positivity) (by positivity)).mpr (by linarith)
  fin_cases i
  change |scalarScore k (q 0)| ≤ B p k
  unfold scalarScore B
  refine (abs_sub _ _).trans ?_
  rw [abs_of_nonneg (inv_nonneg.mpr hq0.le),abs_of_nonneg hh]
  linarith [inv_bound hp hq]

theorem hessian_entry_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i j : Fin 1) :
    ‖hessianMatrix k q i j‖ ≤ D p k := by
  have hq0 : 0 < q 0 := ball_subset hp hq
  have hh : 0 ≤ ∑ j ∈ Finset.range (k+1), ((q 0+((j:ℝ)+1))⁻¹)^2 :=
    Finset.sum_nonneg fun j _ ↦ by positivity
  have hsum : (∑ j ∈ Finset.range (k+1), ((q 0+((j:ℝ)+1))⁻¹)^2) ≤ harm (k+1) := by
    apply Finset.sum_le_sum
    intro j _
    have h : (q 0+((j:ℝ)+1))⁻¹ ≤ ((j:ℝ)+1)⁻¹ :=
      (inv_le_inv₀ (by positivity) (by positivity)).mpr (by linarith)
    have h1 : (q 0+((j:ℝ)+1))⁻¹ ≤ 1 := (inv_le_one₀ (by positivity)).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
    have h0 : 0 ≤ (q 0+((j:ℝ)+1))⁻¹ := by positivity
    nlinarith [mul_nonneg h0 (sub_nonneg.mpr h1)]
  change |scalarHessian k (q 0)| ≤ D p k
  unfold scalarHessian D
  refine (abs_add_le _ _).trans ?_
  rw [abs_neg,abs_of_nonneg (sq_nonneg _),abs_of_nonneg hh]
  linarith [pow_le_pow_left₀ (inv_nonneg.mpr hq0.le) (inv_bound hp hq) 2]

theorem norm_score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) : ‖score k q‖ ≤ B p k := by
  have h : ‖score k q‖ = ‖score k q 0‖ := by
    rw [EuclideanSpace.norm_eq,Fin.sum_univ_one,Real.sqrt_sq (norm_nonneg _)]
  rw [h]
  exact score_bound hp hq k 0

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) : ‖hessian k q‖ ≤ D p k := by
  apply ContinuousLinearMap.opNorm_le_bound _ (D_nonneg p k)
  intro v
  have h : ‖hessian k q v‖ = ‖hessian k q v 0‖ := by
    rw [EuclideanSpace.norm_eq,Fin.sum_univ_one,Real.sqrt_sq (norm_nonneg _)]
  rw [h,hessian,op_apply,norm_mul]
  exact mul_le_mul (hessian_entry_bound hp hq k 0 0) (PiLp.norm_apply_le v 0)
    (norm_nonneg _) (D_nonneg p k)

open scoped Matrix.Norms.Elementwise in
theorem hessian_continuousOn (k : ℕ) : ContinuousOn (hessian k) domain := by
  have hOp : Continuous (op : Matrix (Fin 1) (Fin 1) ℝ → _) :=
    (op : Matrix (Fin 1) (Fin 1) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have h0 := (pr 0).continuous.continuousOn (s := domain)
  have hi := h0.inv₀ (fun p hp ↦ (show 0 < p 0 from hp).ne')
  have hf (i : ℕ) : ContinuousOn (fun p : Parameter ↦ ((p 0+((i:ℝ)+1))⁻¹)^2) domain :=
    ((h0.add_const ((i:ℝ)+1)).inv₀ (fun p hp ↦ (add_pos (show 0 < p 0 from hp) (by positivity)).ne')).pow 2
  exact (hi.pow 2).neg.add (continuousOn_finsetSum _ fun i _ ↦ hf i)

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  ⟨radius p,radius_pos hp,ball_subset hp,fun k q hq ↦ logDensity_deriv (ball_subset hp hq) k,
    fun k q hq ↦ score_deriv (ball_subset hp hq) k,
    fun k ↦ (hessian_continuousOn k).mono (ball_subset hp),
    fun _ _ ↦ Measurable.of_discrete,D p,D_integrable p p hp,
    fun k q hq ↦ norm_hessian_bound hp hq k⟩

theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p (radius p)) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample (radius p) (radius_pos hp)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro q hq
  exact ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p (radius p) ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample ε hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨ball_subset hp hq.1,hq.2⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := Metric.closedBall p (radius p))
    (slack := fun _ _ ↦ 0) (confined hp sample) (compact_separation hp sample)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))

noncomputable def ref (p : Parameter) : Parameter := WithLp.toLp 2 ![p 0/2]

theorem ref_mem {p : Parameter} (hp : p ∈ domain) : ref p ∈ domain := by
  change 0 < p 0/2
  exact half_pos hp

noncomputable def Rconst (_p : Parameter) : ℝ := 4

theorem ratio_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) : LR (ref p) q k ≤ Rconst p := by
  have hp0 : 0 < p 0 := hp
  have hq0 : 0 < q 0 := ball_subset hp hq
  have hb := ball_interval hp hq
  have h := log_ratio_bound (ref_mem hp) (show (ref p) 0 ≤ q 0 from hb.1) k
  have h' : logDensity k q-logDensity k (ref p) ≤ Real.log 4 := by
    have hcoef : 0 ≤ (q 0-(ref p) 0)/(q 0+1) := div_nonneg (sub_nonneg.mpr hb.1) (by positivity)
    have hn := mul_nonneg hcoef (harm_nonneg (k+1))
    have hrat : q 0/(ref p) 0 ≤ 4 := by
      change q 0/(p 0/2) ≤ 4
      apply (div_le_iff₀ (half_pos hp0)).mpr
      linarith [hb.2]
    have hlog : logDensity k q-logDensity k (ref p) ≤ Real.log (q 0/(ref p) 0) := by linarith only [h,hn]
    exact hlog.trans (Real.log_le_log (div_pos hq0 (show 0 < (ref p) 0 from ref_mem hp)) hrat)
  unfold LR Rconst
  exact (Real.exp_le_exp.mpr h').trans_eq (Real.exp_log (by norm_num))

theorem law_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    law w = (law u).withDensity (fun k ↦ ENNReal.ofReal (LR u w k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_eq hw,law_eq hu,withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,Measure.sum_smul_dirac_singleton,Measure.sum_smul_dirac_singleton,
    ← ENNReal.ofReal_mul (show 0 ≤ LR u w k from (Real.exp_pos _).le)]
  unfold LR mass
  rw [← Real.exp_add]
  congr 2
  ring

theorem integral_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) (f : ℕ → ℝ) :
    (∫ k, f k ∂law w) = ∫ k, LR u w k * f k ∂law u := by
  rw [law_ratio hu hw,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ LR u w k from (Real.exp_pos _).le),smul_eq_mul]

theorem ratio_integral_one {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    (∫ k, LR u w k ∂law u) = 1 := by
  have h := integral_ratio hu hw (fun _ ↦ (1:ℝ))
  simpa using h.symm

noncomputable def ratioDeriv (u w : Parameter) (k : ℕ) : Parameter →L[ℝ] ℝ :=
  LR u w k • innerSL ℝ (score k w)

theorem ratio_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) :
    HasFDerivAt (fun q ↦ LR u q k) (ratioDeriv u w k) w :=
  ((logDensity_deriv hw k).sub_const (logDensity k u)).exp

noncomputable def weightedDeriv (u w : Parameter) (k : ℕ) (i : Fin 1) : Parameter →L[ℝ] ℝ :=
  LR u w k • (score k w i • innerSL ℝ (score k w) + (pr i).comp (hessian k w))

theorem weighted_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) (i : Fin 1) :
    HasFDerivAt (fun q ↦ LR u q k * score k q i) (weightedDeriv u w k i) w := by
  have h := (ratio_deriv (u := u) hw k).mul ((pr i).hasFDerivAt.comp w (score_deriv hw k))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [ratioDeriv,weightedDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem ratioDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖ratioDeriv (ref p) q k‖ ≤ Rconst p * (B p k) := by
  unfold ratioDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le),innerSL_apply_norm]
  exact mul_le_mul (ratio_bound hp hq k) (norm_score_bound hp hq k) (norm_nonneg _) (by norm_num [Rconst])

theorem weightedDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 1) :
    ‖weightedDeriv (ref p) q k i‖ ≤ Rconst p*((B p k)^2+D p k) := by
  have hS := score_bound hp hq k i
  change ‖score k q i‖ ≤ B p k at hS
  have hN := norm_score_bound hp hq k
  have hH := norm_hessian_bound hp hq k
  have hprod := mul_le_mul hS hN (norm_nonneg _) (B_nonneg hp k)
  have hproj : ‖pr i‖ ≤ 1 := by
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro v
    simpa using PiLp.norm_apply_le v i
  have hc : ‖(pr i).comp (hessian k q)‖ ≤ D p k :=
    (ContinuousLinearMap.opNorm_comp_le _ _).trans (by
      simpa using mul_le_mul hproj hH (norm_nonneg _) zero_le_one)
  have hsum : ‖score k q i • innerSL ℝ (score k q) + (pr i).comp (hessian k q)‖ ≤
      (B p k)^2+D p k := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    nlinarith only [hprod,hc]
  unfold weightedDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le)]
  exact mul_le_mul (ratio_bound hp hq k) hsum (norm_nonneg _) (by norm_num [Rconst])

theorem ratioDeriv_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (ratioDeriv (ref p) p) (law (ref p)) := by
  have h := (((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num))).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ ratioDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)

theorem weightedDeriv_integrable {p : Parameter} (hp : p ∈ domain) (i : Fin 1) :
    Integrable (fun k ↦ weightedDeriv (ref p) p k i) (law (ref p)) := by
  have h := (((B_memLp p (ref p) (ref_mem hp)).integrable_sq).add
    (D_integrable p (ref p) (ref_mem hp))).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ weightedDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem ratioDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ k, ratioDeriv (ref p) p k ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (LR (ref p) p) (law (ref p)) := by
    apply (integrable_const (Rconst p)).mono' Measurable.of_discrete.aestronglyMeasurable
    exact ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
      exact ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k) (F' := fun q k ↦ ratioDeriv (ref p) q k)
    (bound := fun k ↦ Rconst p*(B p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ ratioDeriv_bound hp hq k)
    ((((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num))).const_mul _)
    (ae_of_all _ fun k q hq ↦ ratio_deriv (ball_subset hp hq) k)
  have he : (fun q ↦ ∫ k, LR (ref p) q k ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with q hq
    exact ratio_integral_one (ref_mem hp) (ball_subset hp hq)
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

def axis (i : Fin 1) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)

theorem inner_axis (v : Parameter) (i : Fin 1) : ⟪v,axis i⟫_ℝ = v i := by
  fin_cases i
  simp [PiLp.inner_apply,axis,Finset.sum_ite_eq]

theorem score_mean_coord {p : Parameter} (hp : p ∈ domain) (i : Fin 1) :
    (∫ k, score k p i ∂law p) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (ratioDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (ratioDeriv_integrable hp)] at h
  have he : (∫ k, score k p i ∂law p) = ∫ k, LR (ref p) p k * score k p i ∂law (ref p) :=
    integral_ratio (ref_mem hp) hp _
  rw [he]
  simpa [ratioDeriv,smul_apply,inner_axis] using h

theorem weightedDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) (i : Fin 1) :
    (∫ k, weightedDeriv (ref p) p k i ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (fun k ↦ LR (ref p) p k * score k p i) (law (ref p)) := by
    have h := ((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num)).const_mul (Rconst p)
    apply h.mono' Measurable.of_discrete.aestronglyMeasurable
    refine ae_of_all _ fun k ↦ ?_
    rw [norm_mul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
    exact mul_le_mul (ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
      (score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)
      (norm_nonneg _) (by norm_num [Rconst])
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k * score k q i)
    (F' := fun q k ↦ weightedDeriv (ref p) q k i)
    (bound := fun k ↦ Rconst p*((B p k)^2+D p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ weightedDeriv_bound hp hq k i)
    ((((B_memLp p (ref p) (ref_mem hp)).integrable_sq).add
        (D_integrable p (ref p) (ref_mem hp))).const_mul _)
    (ae_of_all _ fun k q hq ↦ weighted_deriv (ball_subset hp hq) k i)
  have he : (fun q ↦ ∫ k, LR (ref p) q k * score k q i ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hS] with q hq
    rw [← integral_ratio (ref_mem hp) (ball_subset hp hq),score_mean_coord (ball_subset hp hq) i]
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 1) :
    MemLp (fun k ↦ score k p i) 2 (law p) :=
  (B_memLp p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun k ↦ ⟪score k p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 1) (Fin 1) ℝ :=
  fun i j ↦ cov[fun k ↦ score k p i,fun k ↦ score k p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem score_projection_constant {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ k : ℕ, ⟪score k p,v⟫_ℝ = c) : v = 0 := by
  have hp0 : 0 < p 0 := hp
  have h0 := h 0
  have h1 := h 1
  simp [score,scalarScore,PiLp.inner_apply,Finset.sum_range_succ] at h0 h1
  have he : (p 0+2)⁻¹*v 0 = 0 := by
    linear_combination h0-h1
  have hv := (mul_eq_zero.mp he).resolve_left (inv_ne_zero (by positivity))
  ext i
  fin_cases i
  exact hv

theorem information_posDef {p : Parameter} (hp : p ∈ domain) : (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score k p,v⟫_ℝ = ∫ x, ⟪score x p,v⟫_ℝ ∂law p := by
    apply he
    intro hz
    have hh := singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos p k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp h))

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ k, ⟪score k p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [PiLp.inner_apply,Fin.sum_univ_one,Real.inner_apply]
  rw [integral_mul_const,score_mean_coord hp 0,zero_mul]

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,score_projection_memLp hp,score_mean hp,score_variance hp⟩

theorem hessian_axis (p : Parameter) (k : ℕ) (i j : Fin 1) :
    hessian k p (axis j) i = hessianMatrix k p i j := by
  rw [hessian,op_apply]
  fin_cases j <;> simp [axis]

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ domain) (i j : Fin 1) :
    Integrable (fun k ↦ hessianMatrix k p i j) (law p) :=
  (D_integrable p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ hessian_entry_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i j)

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ domain) (i j : Fin 1) :
    (∫ k, hessianMatrix k p i j ∂law p) = -(information p i j) := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedDeriv_integrable hp i)] at h
  have he (k : ℕ) : weightedDeriv (ref p) p k i (axis j) =
      LR (ref p) p k*(score k p i*score k p j+hessianMatrix k p i j) := by
    change LR (ref p) p k * (score k p i * ⟪score k p,axis j⟫_ℝ +
      hessian k p (axis j) i) = _
    rw [inner_axis,hessian_axis]
  simp_rw [he] at h
  have he' := integral_ratio (ref_mem hp) hp (fun k ↦ score k p i*score k p j+hessianMatrix k p i j)
  rw [← he'] at h
  have hc := covariance_eq_sub (score_memLp hp i) (score_memLp hp j)
  rw [score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero] at hc
  change information p i j = (∫ k, score k p i * score k p j ∂law p) at hc
  have hsum : (∫ k, score k p i * score k p j + hessianMatrix k p i j ∂law p) =
      (∫ k, score k p i * score k p j ∂law p) + ∫ k, hessianMatrix k p i j ∂law p :=
    integral_add ((score_memLp hp i).integrable_mul (score_memLp hp j))
      (hessian_entry_integrable hp i j)
  rw [hsum,← hc] at h
  change information p i j + (∫ k, hessianMatrix k p i j ∂law p) = 0 at h
  linarith

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ k, hessian k p ∂law p) = -op (information p) := by
  have hi : Integrable (fun k ↦ hessian k p) (law p) :=
    (D_integrable p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ k, hessian k p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ k, (hessian k p v) i ∂law p) = _
  simp_rw [hessian,op_apply]
  rw [integral_mul_const,hessian_entry_mean hp i 0]
  simp [op_apply]


/-- Yule--Simon in the reported positive shape coordinate. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent hp sample m hm
  have hs := scoreMoments hp
  have h := (localLikelihood hp).efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩


/-- Actual positive counts, via the fixed type equivalence with zero-based
counts. No parameter-dependent transformation is applied. -/
instance : MeasurableSpace ℕ+ := ⊤
instance : DiscreteMeasurableSpace ℕ+ := ⟨fun _ ↦ MeasurableSpace.measurableSet_top⟩

noncomputable def positiveLaw (p : Parameter) : Measure ℕ+ := (law p).map Equiv.pnatEquivNat.symm

noncomputable instance (p : Parameter) : IsProbabilityMeasure (positiveLaw p) := by
  unfold positiveLaw
  infer_instance

theorem positiveLaw_map_back (p : Parameter) : (positiveLaw p).map Equiv.pnatEquivNat = law p := by
  rw [positiveLaw,Measure.map_map Measurable.of_discrete Measurable.of_discrete]
  simp [Function.comp_def]

noncomputable def encodeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Parameter}
    (sample : IIDSample P (positiveLaw p)) : IIDSample P (law p) :=
  ⟨fun i ↦ Equiv.pnatEquivNat ∘ sample.obs i,
    (sample.mapObservations (e := Equiv.pnatEquivNat) Measurable.of_discrete).independent,
    fun i ↦ positiveLaw_map_back p ▸ (sample.mapObservations (e := Equiv.pnatEquivNat) Measurable.of_discrete).law i⟩

theorem encoded_logDensity (x : ℕ+) (p : Parameter) :
    logDensity (Equiv.pnatEquivNat x) p = UnivariateML.YuleSimon.logLik (fun _ : Fin 1 ↦ (x:ℕ)) (p 0) := by
  unfold logDensity
  congr 1
  funext i
  change (x:ℕ)-1+1 = (x:ℕ)
  have hx := x.pos
  omega

theorem positive_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (positiveLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample
      (fun x q ↦ UnivariateML.YuleSimon.logLik (fun _ : Fin 1 ↦ (x:ℕ)) (q 0)) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply mle_limit hp (encodeSample sample) m
  unfold MaximizesInProbability sampleLogLikelihood at *
  simpa only [encodeSample,Function.comp_apply,encoded_logDensity] using hm

end Asymptotics.YuleSimonRegular
end
