module

public import Asymptotics.LogLocScale.InvWeibull
public import UnivariateML.Family.Frechet
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.FinCases
import Mathlib.MeasureTheory.Function.L2Space

set_option linter.style.header false

/-! # Linear independence of the Fréchet score shapes -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

/-- Shape derivative on strict support. -/
theorem hasDerivAt_shape {k s y : ℝ} (hk : 0 < k) (hs : 0 < s) (hy : 0 < y) :
    HasDerivAt (fun a ↦ UnivariateML.Frechet.logDensity a s y)
      (k⁻¹+((y/s)^(-k)-1)*Real.log (y/s)) k := by
  let b := y/s
  have hb : 0 < b := div_pos hy hs
  have hlog := (Real.hasDerivAt_log hk.ne').sub_const (Real.log s)
  have hlin := ((hasDerivAt_id k).const_add 1).mul_const (Real.log b)
  have hexp := (((hasDerivAt_id k).neg).const_mul (Real.log b)).exp
  have h := (hlog.sub hlin).sub hexp
  convert h using 1
  · funext a
    simp [UnivariateML.Frechet.logDensity, b, Real.rpow_def_of_pos (div_pos hy hs)]
  · simp [id_eq, b, Real.rpow_def_of_pos (div_pos hy hs)]
    ring

/-- Threshold derivative on strict support. -/
theorem hasDerivAt_threshold {k s μ x : ℝ} (_hk : 0 < k) (hs : 0 < s) (hx : μ < x) :
    HasDerivAt (fun m ↦ UnivariateML.Frechet.logDensity k s (x-m))
      ((1+k-k*((x-μ)/s)^(-k))/(x-μ)) μ := by
  let b := (x-μ)/s
  have hb : 0 < b := div_pos (sub_pos.mpr hx) hs
  have hg := ((hasDerivAt_id μ).const_sub x).div_const s
  have hl := hg.log (show (x-id μ)/s ≠ 0 from hb.ne')
  have hexp := (hl.mul_const (-k)).exp
  have h := ((hl.const_mul (1+k)).const_sub (Real.log k-Real.log s)).sub hexp
  have heq : (fun m ↦ UnivariateML.Frechet.logDensity k s (x-m)) =ᶠ[𝓝 μ]
      (fun m ↦ Real.log k-Real.log s-(1+k)*Real.log ((x-m)/s)-
      Real.exp (Real.log ((x-m)/s)*(-k))) := by
    filter_upwards [Iio_mem_nhds hx] with m hm
    rw [UnivariateML.Frechet.logDensity,Real.rpow_def_of_pos (div_pos (sub_pos.mpr hm) hs)]
  refine (h.congr_of_eventuallyEq heq).congr_deriv ?_
  simp only [id_eq]
  rw [← Real.rpow_def_of_pos hb]
  dsimp [b]
  field_simp [hs.ne', (sub_pos.mpr hx).ne']

/-- Physical-scale derivative on strict support. -/
theorem hasDerivAt_scale {k s y : ℝ} (hk : 0 < k) (hs : 0 < s) (hy : 0 < y) :
    HasDerivAt (fun v ↦ UnivariateML.Frechet.logDensity k v y)
      (k*(1-(y/s)^(-k))/s) s := by
  let b := y/s
  have hb : 0 < b := div_pos hy hs
  have hg := (hasDerivAt_const s y).div (hasDerivAt_id s) hs.ne'
  have hl := hg.log (show y/id s ≠ 0 from hb.ne')
  have hexp := (hl.mul_const (-k)).exp
  have h := (((Real.hasDerivAt_log hs.ne').const_sub (Real.log k)).sub
    (hl.const_mul (1+k))).sub hexp
  have heq : (fun v ↦ UnivariateML.Frechet.logDensity k v y) =ᶠ[𝓝 s]
      (fun v ↦ Real.log k-Real.log v-(1+k)*Real.log (y/v)-
      Real.exp (Real.log (y/v)*(-k))) := by
    filter_upwards [Ioi_mem_nhds hs] with v hv
    rw [UnivariateML.Frechet.logDensity,Real.rpow_def_of_pos (div_pos hy hv)]
  refine (h.congr_of_eventuallyEq heq).congr_deriv ?_
  simp only [Pi.div_apply,id_eq, zero_mul, mul_one, zero_sub]
  rw [← Real.rpow_def_of_pos hb]
  dsimp [b]
  field_simp [hs.ne',hy.ne'] <;> ring

/-- The standardized score shapes, with nonzero coordinate factors omitted.
Here `t = ((x-mu)/sigma)^(-lambda)` and `r = 1/lambda`.
The logarithmic growth at zero first isolates the shape direction; the
superlinear growth at infinity then isolates the threshold direction. -/
theorem score_shapes_independent {k r : ℝ} (hk : 0 < k) (hr : 0 < r)
    {a b c d : ℝ}
    (h : ∀ t > 0,
      a*(1+(1-t)*Real.log t) + b*(t^r*(1+k-k*t)) + c*(1-t) = d) :
    a = 0 ∧ b = 0 ∧ c = 0 ∧ d = 0 := by
  have ha : a = 0 := by
    by_contra ha
    have hz : Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have hpow : Tendsto (fun t : ℝ ↦ t^r) (𝓝[>] 0) (𝓝 0) := by
      simpa [Real.zero_rpow hr.ne'] using
        ((Real.continuous_rpow_const hr.le).continuousAt (x := (0:ℝ))).tendsto.mono_left
          nhdsWithin_le_nhds
    have hB := hpow.mul (((tendsto_const_nhds (x := 1+k)).sub (hz.const_mul k)))
    have hC := tendsto_const_nhds (x := (1:ℝ)) |>.sub hz
    have hn := ((tendsto_const_nhds (x := d-a)).sub (hB.const_mul b)).sub (hC.const_mul c)
    have hd := hC.const_mul a
    have hf := hn.div hd (by simpa using ha)
    have heq : (fun t : ℝ ↦ Real.log t) =ᶠ[𝓝[>] 0]
        fun t ↦ (d-a-b*(t^r*(1+k-k*t))-c*(1-t))/(a*(1-t)) := by
      filter_upwards [eventually_mem_nhdsWithin, hz.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1))] with t ht ht1
      have hden : a*(1-t) ≠ 0 := mul_ne_zero ha (sub_ne_zero.mpr (ne_of_gt ht1))
      apply (eq_div_iff hden).mpr
      have h' := h t ht
      nlinarith only [h']
    have hfin := hf.congr' heq.symm
    exact not_tendsto_nhds_of_tendsto_atBot Real.tendsto_log_nhdsGT_zero _ hfin
  have hb : b = 0 := by
    by_contra hb
    have hi : Tendsto (fun t : ℝ ↦ t⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
    have hn := (hi.const_mul d).sub ((hi.sub (tendsto_const_nhds (x := (1:ℝ)))).const_mul c)
    have hd := ((hi.const_mul (1+k)).sub (tendsto_const_nhds (x := k))).const_mul b
    have hf := hn.div hd (by simp [hb,hk.ne'])
    have heq : (fun t : ℝ ↦ t^r) =ᶠ[atTop]
        fun t ↦ (d*t⁻¹-c*(t⁻¹-1))/(b*((1+k)*t⁻¹-k)) := by
      filter_upwards [eventually_gt_atTop (max 1 ((1+k)/k))] with t ht
      have ht0 : 0 < t := zero_lt_one.trans (lt_of_le_of_lt (le_max_left _ _) ht)
      have hkt : 1+k < k*t := by
        have hh := (div_lt_iff₀ hk).mp (lt_of_le_of_lt (le_max_right _ _) ht)
        linarith
      have hden : b*((1+k)*t⁻¹-k) ≠ 0 := by
        apply mul_ne_zero hb
        apply ne_of_lt
        rw [← div_eq_mul_inv]
        exact sub_neg.mpr ((div_lt_iff₀ ht0).mpr (by linarith))
      apply (eq_div_iff hden).mpr
      have h' := h t ht0
      rw [ha,zero_mul,zero_add] at h'
      field_simp [ht0.ne']
      linear_combination h'
    have hfin := hf.congr' heq.symm
    exact not_tendsto_nhds_of_tendsto_atTop (tendsto_rpow_atTop hr) _ hfin
  have hd : d = 0 := by
    simpa [ha,hb] using (h 1 one_pos).symm
  have hc : c = 0 := by
    have h2 := h 2 (by norm_num)
    norm_num [ha,hb,hd] at h2
    linarith
  exact ⟨ha,hb,hc,hd⟩

/-- The reported-coordinate score components are linearly independent
even modulo arbitrary constants, on the entire strict support. -/
theorem reported_score_projection_constant {k s : ℝ} (hk : 0 < k) (hs : 0 < s)
    {a b c d : ℝ}
    (h : ∀ y > 0,
      a*(k⁻¹+((y/s)^(-k)-1)*Real.log (y/s)) +
      b*((1+k-k*(y/s)^(-k))/y) +
      c*(k*(1-(y/s)^(-k))/s) = d) :
    a = 0 ∧ b = 0 ∧ c = 0 ∧ d = 0 := by
  have he (t : ℝ) (ht : 0 < t) :
      (a/k)*(1+(1-t)*Real.log t) +
      (b/s)*(t^(k⁻¹)*(1+k-k*t)) +
      (c*k/s)*(1-t) = d := by
    let y := s*t^(-k⁻¹)
    have hy : 0 < y := mul_pos hs (Real.rpow_pos_of_pos ht _)
    have hbase : y/s = t^(-k⁻¹) := by
      dsimp [y]
      field_simp [hs.ne']
    have hpow : (y/s)^(-k) = t := by
      rw [hbase, ← Real.rpow_mul ht.le,
        show (-k⁻¹)*(-k) = 1 by field_simp [hk.ne'], Real.rpow_one]
    have hlog : Real.log (y/s) = -k⁻¹*Real.log t := by
      rw [hbase, Real.log_rpow ht]
    have hinv : y⁻¹ = t^(k⁻¹)/s := by
      dsimp [y]
      rw [Real.rpow_neg ht.le, mul_inv_rev, inv_inv, div_eq_mul_inv]
    have hh := h y hy
    rw [hpow, hlog] at hh
    simp only [div_eq_mul_inv, hinv] at hh
    linear_combination hh
  obtain ⟨ha,hb,hc,hd⟩ := score_shapes_independent hk (inv_pos.mpr hk) he
  refine ⟨(div_eq_zero_iff.mp ha).resolve_right hk.ne',
    (div_eq_zero_iff.mp hb).resolve_right hs.ne',?_,hd⟩
  exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hc).resolve_right hs.ne')).resolve_right hk.ne'

/-! ## Score moments on the standardized Gumbel observation -/

local notation "V3" => EuclideanSpace ℝ (Fin 3)
local notation "d" => LocScale.baseDensity Gumbel.loss
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def standardLaw : Measure ℝ :=
  volume.withDensity (fun z ↦ ENNReal.ofReal (d z))

theorem standardLaw_probability : IsProbabilityMeasure standardLaw := by
  let q : EuclideanSpace ℝ (Fin 2) := !₂[0,1]
  have hq : q ∈ LocScale.domain := by norm_num [q,LocScale.domain]
  have he : standardLaw = LocScale.law Gumbel.loss q := by
    simp [standardLaw,LocScale.law,LocScale.logDensity,LocScale.baseDensity,q]
  rw [he]
  exact Gumbel.isProbabilityMeasure_law hq

/-- Coordinates are shape, free threshold, physical scale. The observation
`z` is the standard Gumbel transform at the truth. -/
@[expose] noncomputable def standardScore (k s z : ℝ) : V3 :=
  !₂[(1-z+z*Real.exp (-z))/k,
    Real.exp (-(k⁻¹*z))*(1+k-k*Real.exp (-z))/s,
    k*(1-Real.exp (-z))/s]

theorem continuous_standardScore (k s : ℝ) : Continuous (standardScore k s) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [standardScore] <;> fun_prop

private theorem weighted_monomial_integrable (j : ℕ) {r : ℝ} (hr : 0 ≤ r) :
    Integrable (fun z ↦ d z * (z^j*Real.exp (-(r*z)))) := by
  have hi := Gumbel.integrable_weight j hr
  refine hi.mono' (by unfold LocScale.baseDensity Gumbel.loss; fun_prop)
    (ae_of_all _ fun z ↦ ?_)
  simp only [Real.norm_eq_abs,abs_mul,abs_pow,LocScale.baseDensity,
    abs_of_pos (Real.exp_pos _)]
  ring_nf
  exact le_rfl

private theorem monomial_memLp (j : ℕ) {r : ℝ} (hr : 0 ≤ r) :
    MemLp (fun z : ℝ ↦ z^j*Real.exp (-(r*z))) 2 standardLaw := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine (weighted_monomial_integrable (j*2) (r:=2*r) (by positivity)).congr ?_
  apply ae_of_all
  intro z
  change d z*(z^(j*2)*Real.exp (-(2*r*z))) =
    (ENNReal.ofReal (d z)).toReal • (z^j*Real.exp (-(r*z)))^2
  rw [ENNReal.toReal_ofReal (show 0 ≤ d z from (Real.exp_pos _).le),smul_eq_mul]
  congr 1
  rw [pow_mul,mul_pow,← Real.exp_nat_mul]
  congr 2
  push_cast
  ring

theorem standardScore_memLp {k s : ℝ} (hk : 0 < k) (i : Fin 3) :
    MemLp (fun z ↦ standardScore k s z i) 2 standardLaw := by
  let := standardLaw_probability
  have h0 := monomial_memLp 0 (r:=0) le_rfl
  have h1 := monomial_memLp 1 (r:=0) le_rfl
  have ht := monomial_memLp 0 (r:=1) (by norm_num)
  have hzt := monomial_memLp 1 (r:=1) (by norm_num)
  have hpow := monomial_memLp 0 (r:=k⁻¹) (inv_nonneg.mpr hk.le)
  have hpowt := monomial_memLp 0 (r:=k⁻¹+1) (by positivity)
  simp only [pow_zero,pow_one,zero_mul,neg_zero,Real.exp_zero,mul_one,one_mul] at *
  fin_cases i
  · simpa [standardScore,div_eq_mul_inv] using ((h0.sub h1).add hzt).mul_const k⁻¹
  · have h := ((hpow.mul_const (1+k)).sub (hpowt.mul_const k)).mul_const s⁻¹
    refine h.ae_eq ?_
    apply ae_of_all
    intro z
    change (Real.exp (-(k⁻¹*z))*(1+k)-Real.exp (-((k⁻¹+1)*z))*k)*s⁻¹ =
      Real.exp (-(k⁻¹*z))*(1+k-k*Real.exp (-z))/s
    rw [show -( (k⁻¹+1)*z) = -(k⁻¹*z) + -z by ring,Real.exp_add]
    ring
  · simpa [standardScore,div_eq_mul_inv,mul_comm,mul_assoc] using
      ((h0.sub ht).const_mul k).mul_const s⁻¹

private theorem density_hasDerivAt (z : ℝ) :
    HasDerivAt d (d z*(Real.exp (-z)-1)) z := by
  have h := (((hasDerivAt_id z).add (((hasDerivAt_id z).neg).exp)).neg).exp
  convert h using 1
  · rfl
  · simp [LocScale.baseDensity,Gumbel.loss]
    ring

theorem standardScore_mean_coord {k s : ℝ} (hk : 0 < k) (i : Fin 3) :
    (∫ z, standardScore k s z i ∂standardLaw) = 0 := by
  let := standardLaw_probability
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  have hme : Measurable (fun z ↦ standardScore k s z i) :=
    (PiLp.continuous_apply 2 _ i).measurable.comp (continuous_standardScore k s).measurable
  have hi := (standardScore_memLp (s:=s) hk i).integrable (by norm_num)
  rw [standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  have hd0 (z : ℝ) : 0 ≤ d z := (Real.exp_pos _).le
  simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul] at hi
  rw [standardLaw,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul]
  fin_cases i
  · have hA : Integrable (fun z ↦ d z*z/k) := by
      simpa using (weighted_monomial_integrable 1 (r:=0) le_rfl).div_const k
    apply integral_eq_zero_of_hasDerivAt_of_integrable (f := fun z ↦ d z*z/k) _ hi hA
    intro z
    refine (((density_hasDerivAt z).mul (hasDerivAt_id z)).div_const k).congr_deriv ?_
    simp [standardScore, id_eq]
    ring
  · have hA : Integrable (fun z ↦ (-k/s)*(d z*Real.exp (-(k⁻¹*z)))) := by
      simpa using (weighted_monomial_integrable 0 (r:=k⁻¹) (inv_nonneg.mpr hk.le)).const_mul (-k/s)
    apply integral_eq_zero_of_hasDerivAt_of_integrable
      (f := fun z ↦ (-k/s)*(d z*Real.exp (-(k⁻¹*z)))) _ hi hA
    intro z
    have hE := (((hasDerivAt_id z).const_mul k⁻¹).neg).exp
    refine ((density_hasDerivAt z).mul hE |>.const_mul (-k/s)).congr_deriv ?_
    simp [standardScore,id_eq]
    field_simp [hk.ne'] <;> ring
  · have hA : Integrable (fun z ↦ (-k/s)*d z) := by
      simpa using (weighted_monomial_integrable 0 (r:=0) le_rfl).const_mul (-k/s)
    apply integral_eq_zero_of_hasDerivAt_of_integrable (f := fun z ↦ (-k/s)*d z) _ hi hA
    intro z
    refine ((density_hasDerivAt z).const_mul (-k/s)).congr_deriv ?_
    simp [standardScore]
    ring

/-- Standardization at a fixed truth leaves the reported score unchanged. -/
theorem standardScore_eq_reported {k s y : ℝ} (hk : 0 < k) (hs : 0 < s) (hy : 0 < y) :
    standardScore k s (k*Real.log (y/s)) =
      !₂[k⁻¹+((y/s)^(-k)-1)*Real.log (y/s),
        (1+k-k*(y/s)^(-k))/y, k*(1-(y/s)^(-k))/s] := by
  have hb := div_pos hy hs
  have ht : Real.exp (-(k*Real.log (y/s))) = (y/s)^(-k) := by
    rw [Real.rpow_def_of_pos hb]
    congr 1
    ring
  have hpow : Real.exp (-(k⁻¹*(k*Real.log (y/s)))) = (y/s)⁻¹ := by
    rw [show -(k⁻¹*(k*Real.log (y/s))) = -Real.log (y/s) by field_simp [hk.ne'],
      Real.exp_neg,Real.exp_log hb]
  ext i
  fin_cases i
  · simp [standardScore,ht]
    field_simp [hk.ne'] <;> ring
  · simp [standardScore,ht,hpow]
    field_simp [hs.ne',hy.ne']
  · simp [standardScore,ht]

theorem standardScore_projection_constant {k s : ℝ} (hk : 0 < k) (hs : 0 < s)
    {v : V3} {c : ℝ} (h : ∀ z : ℝ, ⟪standardScore k s z,v⟫_ℝ = c) :
    v = 0 := by
  have he : ∀ y > 0, v 0*(k⁻¹+((y/s)^(-k)-1)*Real.log (y/s)) +
      v 1*((1+k-k*(y/s)^(-k))/y) + v 2*(k*(1-(y/s)^(-k))/s) = c := by
    intro y hy
    have hh := h (k*Real.log (y/s))
    rw [standardScore_eq_reported hk hs hy] at hh
    simp only [PiLp.inner_apply,Fin.sum_univ_three,Matrix.cons_val_zero,Matrix.cons_val_one,
      Matrix.cons_val_two,Matrix.head_cons,Matrix.tail_cons,Real.inner_apply] at hh
    linear_combination hh
  obtain ⟨h0,h1,h2,_⟩ := reported_score_projection_constant hk hs he
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact h0
  · exact h1
  · exact h2

/-- Fisher information in the physical reported coordinates, defined as
the covariance of the actual log-density score of the Frechet law. -/
@[expose] noncomputable def information (k s : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun z ↦ standardScore k s z i,fun z ↦ standardScore k s z j;standardLaw]

theorem standardScore_projection_memLp {k s : ℝ} (hk : 0 < k) (v : V3) :
    MemLp (fun z ↦ ⟪standardScore k s z,v⟫_ℝ) 2 standardLaw := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (standardScore_memLp hk i).mul_const (v i)

theorem standardScore_mean {k s : ℝ} (hk : 0 < k) (v : V3) :
    (∫ z, ⟪standardScore k s z,v⟫_ℝ ∂standardLaw) = 0 := by
  let := standardLaw_probability
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((standardScore_memLp (s:=s) hk i).integrable
    (by norm_num)).mul_const (v i))]
  simp [integral_mul_const,standardScore_mean_coord hk]

theorem standardScore_variance {k s : ℝ} (hk : 0 < k) (v : V3) :
    Var[fun z ↦ ⟪standardScore k s z,v⟫_ℝ;standardLaw] =
      ⟪op (information k s) v,v⟫_ℝ := by
  let := standardLaw_probability
  have h := standardScore_memLp (s:=s) hk
  rw [← covariance_self (standardScore_projection_memLp hk v).aemeasurable,
    real_inner_comm v (op (information k s) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {k s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    (information k s).PosDef := by
  let := standardLaw_probability
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V3 := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun z ↦ ⟪standardScore k s z,v⟫_ℝ;standardLaw] by
    rw [standardScore_variance hk,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (standardScore_projection_memLp hk v) hzero
  have hac : (volume : Measure ℝ) ≪ standardLaw := by
    unfold standardLaw
    apply withDensity_absolutelyContinuous' (by
      unfold LocScale.baseDensity Gumbel.loss
      fun_prop)
    exact ae_of_all _ fun z ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_standardScore k s).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (standardScore_projection_constant hk hs (congrFun he)))

theorem standardScoreMoments {k s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    ScoreMoments standardLaw (standardScore k s) (information k s) :=
  ⟨information_posDef hk hs,(continuous_standardScore k s).measurable,
    standardScore_projection_memLp hk,standardScore_mean hk,standardScore_variance hk⟩

private theorem locScale_standardized_law {p : EuclideanSpace ℝ (Fin 2)}
    (hp : p ∈ LocScale.domain) :
    (LocScale.law Gumbel.loss p).map (fun z ↦ (z-p 0)/p 1) = standardLaw := by
  let := Gumbel.isProbabilityMeasure_law hp
  let := standardLaw_probability
  have hm : Measurable (fun z : ℝ ↦ (z-p 0)/p 1) := by fun_prop
  let : IsProbabilityMeasure ((LocScale.law Gumbel.loss p).map (fun z ↦ (z-p 0)/p 1)) :=
    (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr inferInstance
  apply Measure.ext
  intro A hA
  let F : ℝ → ℝ := A.indicator (fun _ ↦ 1)
  have hF : Measurable F := measurable_const.indicator hA
  have h := LocScale.integral_standardized hp Gumbel.contDiff_loss.continuous F
  rw [← integral_map hm.aemeasurable hF.aestronglyMeasurable] at h
  have hi : (∫ z,F z ∂standardLaw) = ∫ z,d z*F z := by
    rw [standardLaw,integral_withDensity_eq_integral_toReal_smul
      (by unfold LocScale.baseDensity Gumbel.loss; fun_prop)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have hd0 (z : ℝ) : 0 ≤ d z := (Real.exp_pos _).le
    simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul]
  change (∫ z,F z ∂(LocScale.law Gumbel.loss p).map (fun z ↦ (z-p 0)/p 1)) =
    ∫ z,d z*F z at h
  rw [← hi] at h
  simp only [F,integral_indicator hA,setIntegral_const,smul_eq_mul,mul_one] at h
  exact (ENNReal.toReal_eq_toReal_iff' (measure_ne_top _ _) (measure_ne_top _ _)).mp h

/-- The same shifted inverse-Weibull law as in the confinement module,
in the physical parameters. -/
@[expose] noncomputable def reportedLaw (k μ s : ℝ) : Measure ℝ :=
  (LogLocScale.InvWeibull.law !₂[k,s]).map
    (fun y : LogLocScale.Positive ↦ μ+(y:ℝ))

@[expose] noncomputable def standardize (k μ s x : ℝ) : ℝ :=
  k*Real.log ((x-μ)/s)

theorem measurable_standardize (k μ s : ℝ) : Measurable (standardize k μ s) := by
  unfold standardize
  fun_prop

theorem standardize_map_reportedLaw {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    (reportedLaw k μ s).map (standardize k μ s) = standardLaw := by
  let r : EuclideanSpace ℝ (Fin 2) := !₂[k,s]
  let l := LogLocScale.toLatent false r
  have hr : r ∈ LogLocScale.shapeScaleDomain := ⟨hk,hs⟩
  have hl : l ∈ LocScale.domain := (LogLocScale.toLatent_mem false r).mpr hr
  have hl0 : l 0 = Real.log s := by simp [l,r,LogLocScale.toLatent,hk,hs,LogLocScale.sign]
  have hl1 : l 1 = k⁻¹ := by simp [l,r,LogLocScale.toLatent,hk,hs]
  have hm : Measurable (fun y : LogLocScale.Positive ↦ μ+(y:ℝ)) :=
    measurable_const.add measurable_subtype_coe
  unfold reportedLaw LogLocScale.InvWeibull.law LogLocScale.shapeScaleLaw LogLocScale.law
  rw [Measure.map_map (measurable_standardize k μ s) hm,
    Measure.map_map ((measurable_standardize k μ s).comp hm)
      (LogLocScale.dataEquiv false).measurable]
  have he : (standardize k μ s ∘ (fun y : LogLocScale.Positive ↦ μ+(y:ℝ))) ∘
      LogLocScale.dataEquiv false = fun z ↦ (z-l 0)/l 1 := by
    funext z
    simp only [Function.comp_apply,standardize,add_sub_cancel_left,
      LogLocScale.coe_dataEquiv,LogLocScale.sign,ite_false,false_ne_true,one_mul]
    rw [Real.log_div (Real.exp_pos _).ne' hs.ne',Real.log_exp,hl0,hl1,div_inv_eq_mul,mul_comm]
    simp
  rw [he]
  exact locScale_standardized_law hl

@[expose] noncomputable def reportedScore (k μ s x : ℝ) : V3 :=
  standardScore k s (standardize k μ s x)

theorem reportedScore_eq {k μ s x : ℝ} (hk : 0 < k) (hs : 0 < s) (hx : μ < x) :
    reportedScore k μ s x =
      !₂[k⁻¹+(((x-μ)/s)^(-k)-1)*Real.log ((x-μ)/s),
        (1+k-k*((x-μ)/s)^(-k))/(x-μ), k*(1-((x-μ)/s)^(-k))/s] :=
  standardScore_eq_reported hk hs (sub_pos.mpr hx)

theorem reportedScoreMoments {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    ScoreMoments (reportedLaw k μ s) (reportedScore k μ s) (information k s) := by
  have H := standardScoreMoments hk hs
  have hL : HasLaw (standardize k μ s) standardLaw (reportedLaw k μ s) :=
    ⟨(measurable_standardize k μ s).aemeasurable,standardize_map_reportedLaw hk hs⟩
  refine ⟨H.posDef,H.measurable_score.comp (measurable_standardize k μ s),
    fun t ↦ hL.memLp_comp (H.square_integrable t),?_,?_⟩
  · intro t
    exact (hL.integral_comp (H.square_integrable t).aestronglyMeasurable).trans (H.centered t)
  · intro t
    let F (z : ℝ) := ⟪standardScore k s z,t⟫_ℝ
    have hF : Measurable F :=
      ((continuous_standardScore k s).inner continuous_const).measurable
    have hFm : AEMeasurable (F ∘ standardize k μ s) (reportedLaw k μ s) :=
      hF.comp_aemeasurable hL.aemeasurable
    change Var[fun x ↦ F (standardize k μ s x);reportedLaw k μ s] = _
    have hFm' : AEMeasurable (fun x ↦ F (standardize k μ s x)) (reportedLaw k μ s) := hFm
    rw [← covariance_self hFm',hL.covariance_fun_comp hF.aemeasurable hF.aemeasurable,
      covariance_self hF.aemeasurable]
    exact H.variance t

/-- The inverse-information score has the required Gaussian limit in the
reported Frechet coefficients. -/
theorem inverse_information_score_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s)
    (sample : IIDSample P (reportedLaw k μ s)) :
    TendstoInDistribution
      (fun n ω ↦ op (information k s)⁻¹
        (normalizedScore sample (reportedScore k μ s) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information k s)⁻¹) :=
  (reportedScoreMoments hk hs).inverse_information_clt sample

end Asymptotics.Frechet

end
