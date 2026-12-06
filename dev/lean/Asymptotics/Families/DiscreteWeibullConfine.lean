module

public import Asymptotics.Families.DiscreteWeibull
public import Asymptotics.Families.ConcaveConfine
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
open UnivariateML.DiscreteWeibull

namespace Asymptotics.DiscreteWeibull

theorem survival_tendsto {p : Param} (hp : p ∈ domain) :
    Tendsto (fun k : ℕ ↦ survival k p) atTop (𝓝 0) := by
  have hb : 0<p.2 := hp.2
  have he : Tendsto (fun k : ℕ ↦ endpoint k p) atTop atTop :=
    (tendsto_atTop_add_const_left _ p.1
      ((Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).const_mul_atTop hb))
  have h := Real.tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (Real.tendsto_exp_atTop.comp he))
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  simp [survival,hn.ne',Function.comp_def]

theorem mass_hasSum {p : Param} (hp : p ∈ domain) : HasSum (fun k : ℕ ↦ mass k p) 1 := by
  rw [hasSum_iff_tendsto_nat_of_nonneg (fun k ↦ (mass_pos_at hp k).le)]
  have h := (survival_tendsto hp).const_sub 1
  simp only [sub_zero] at h
  apply h.congr
  intro n
  simp only [mass,Finset.sum_range_sub',survival]
  simp

@[expose] noncomputable def law (p : Param) : Measure ℕ :=
  Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass k p) • Measure.dirac k)

theorem law_probability {p : Param} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,Measure.sum_apply _ MeasurableSet.univ]
  simp only [Measure.smul_apply,Measure.dirac_apply_of_mem (mem_univ _),smul_eq_mul,mul_one]
  rw [← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ (mass_pos_at hp k).le) (mass_hasSum hp).summable,
    (mass_hasSum hp).tsum_eq,ENNReal.ofReal_one]

theorem law_cell (p : Param) (k : ℕ) : law p {k} = ENNReal.ofReal (mass k p) := by
  rw [law,Measure.sum_apply _ (measurableSet_singleton k)]
  rw [tsum_eq_single k]
  · simp
  · intro j hj
    simp [Measure.dirac_apply,Set.indicator_of_notMem (show j∉({k}:Set ℕ) by simpa using hj)]

theorem survival_pos (k : ℕ) (p : Param) : 0<survival k p := by
  by_cases h : k=0 <;> simp [survival,h,Real.exp_pos]

theorem survival_le_one (k : ℕ) (p : Param) : survival k p≤1 := by
  by_cases h : k=0 <;> simp [survival,h,Real.exp_le_one_iff,(Real.exp_pos _).le]

theorem mass_le_one {p : Param} (hp : p ∈ domain) (k : ℕ) : mass k p≤1 := by
  unfold mass
  linarith [survival_le_one k p,survival_pos (k+1) p]

theorem logMass_nonpos {p : Param} (hp : p ∈ domain) (k : ℕ) :
    Real.log (mass k p)≤0 := Real.log_nonpos (mass_pos_at hp k).le (mass_le_one hp k)

theorem endpoint_exp_eq {p : Param} {k : ℕ} (hk : 0<k) :
    Real.exp (endpoint k p) = Real.exp p.1*(k:ℝ)^p.2 := by
  rw [endpoint,Real.exp_add,Real.rpow_def_of_pos (Nat.cast_pos.mpr hk),mul_comm p.2]

/-- All polynomial moments exist; a sufficiently high exponential
series term gives a summable power majorant. -/
theorem power_integrable {p : Param} (hp : p ∈ domain) (j : ℝ) :
    Integrable (fun k : ℕ ↦ ((k:ℝ)+1)^j) (law p) := by
  have hb : 0<p.2 := hp.2
  obtain ⟨N,hN⟩ := exists_nat_gt ((max j 0+2)/p.2)
  have hN' : max j 0+2 < p.2*(N:ℝ) := by
    have h := (div_lt_iff₀ hb).mp hN
    simpa [mul_comm] using h
  let C := (Nat.factorial N:ℝ)/(Real.exp p.1)^N
  have hC : 0<C := by dsimp [C]; positivity
  have hsum : Summable (fun k : ℕ ↦ C*2^(max j 0)*(k:ℝ)^ (max j 0-p.2*N)) :=
    (Real.summable_nat_rpow.mpr (by linarith : max j 0-p.2*N < -1)).mul_left _
  rw [law]
  apply integrable_sum_dirac (fun _ ↦ ENNReal.ofReal_ne_top)
  simp only [ENNReal.toReal_ofReal (mass_pos_at hp _).le]
  apply Summable.of_norm_bounded_eventually_nat hsum
  filter_upwards [eventually_gt_atTop (0:ℕ)] with k hk'
  have hk : k≠0 := hk'.ne'
  rw [Real.norm_of_nonneg (mul_nonneg (mass_pos_at hp k).le (norm_nonneg _))]
  have hkR : 0<(k:ℝ) := Nat.cast_pos.mpr hk'
  have hk1 : 1≤(k:ℝ) := by exact_mod_cast hk'
  have hmass : mass k p≤Real.exp (-(Real.exp p.1*(k:ℝ)^p.2)) := by
    unfold mass
    rw [survival,ite_eq_right hk,endpoint_exp_eq hk']
    linarith [survival_pos (k+1) p]
  have h := Real.pow_div_factorial_le_exp (Real.exp p.1*(k:ℝ)^p.2)
    (by positivity) N
  have hpos : 0<(Nat.factorial N:ℝ) := by exact_mod_cast Nat.factorial_pos N
  rw [mul_pow,← Real.rpow_mul_natCast hkR.le] at h
  have hE : Real.exp (-(Real.exp p.1*(k:ℝ)^p.2)) ≤ C*(k:ℝ)^(-(p.2*N)) := by
    rw [Real.exp_neg,Real.rpow_neg hkR.le]
    have H := (inv_le_inv₀ (Real.exp_pos (Real.exp p.1*(k:ℝ)^p.2))
      (show 0<Real.exp p.1^N*(k:ℝ)^(p.2*N)/(Nat.factorial N:ℝ) by positivity)).mpr h
    refine H.trans_eq ?_
    dsimp [C]
    field_simp
  have hpow : ((k:ℝ)+1)^j ≤ (2*(k:ℝ))^(max j 0) := by
    apply (Real.rpow_le_rpow_of_exponent_le (by linarith : 1≤(k:ℝ)+1) (le_max_left _ _)).trans
    exact Real.rpow_le_rpow (by positivity) (by linarith) (le_max_right _ _)
  rw [Real.mul_rpow (by norm_num : 0≤(2:ℝ)) hkR.le] at hpow
  rw [Real.norm_of_nonneg (Real.rpow_nonneg (by positivity) _)]
  calc
    _ ≤ (C*(k:ℝ)^(-(p.2*N)))*(2^(max j 0)*(k:ℝ)^(max j 0)) :=
      mul_le_mul (hmass.trans hE) hpow (Real.rpow_nonneg (by positivity) _) (by positivity)
    _ = _ := by
      rw [show C*(k:ℝ)^(-(p.2*N))*(2^(max j 0)*(k:ℝ)^(max j 0)) =
        C*2^(max j 0)*((k:ℝ)^(-(p.2*N))*(k:ℝ)^(max j 0)) by ring,
        ← Real.rpow_add hkR,show -(p.2*N)+max j 0=max j 0-p.2*N by ring]
theorem log_gap_lower {k : ℕ} (hk : 0<k) :
    1/((k:ℝ)+1)≤Real.log ((k:ℝ)+1)-Real.log (k:ℝ) := by
  have hkp : 0<(k:ℝ) := Nat.cast_pos.mpr hk
  have h := Real.log_le_sub_one_of_pos (div_pos hkp (by positivity : 0<(k:ℝ)+1))
  rw [Real.log_div hkp.ne' (by positivity)] at h
  have he : (k:ℝ)/((k:ℝ)+1)-1= -(1/((k:ℝ)+1)) := by field_simp; ring
  linarith

theorem gap_positive_lower {q : Param} (hq : q ∈ domain) {k : ℕ} (hk : 0<k) :
    Real.exp q.1*q.2/((k:ℝ)+1) ≤ Real.exp (endpoint (k+1) q)-Real.exp (endpoint k q) := by
  have hb : 0<q.2 := hq.2
  have hkR : 1≤(k:ℝ) := by exact_mod_cast hk
  let Δ := endpoint (k+1) q-endpoint k q
  have hΔ : q.2/((k:ℝ)+1)≤Δ := by
    have h := mul_le_mul_of_nonneg_left (log_gap_lower hk) hb.le
    unfold Δ endpoint
    simp only [Nat.cast_add,Nat.cast_one]
    rw [div_eq_mul_inv] at *
    linarith
  have ht : Real.exp q.1≤Real.exp (endpoint k q) := by
    apply Real.exp_le_exp.mpr
    unfold endpoint
    linarith [mul_nonneg hb.le (Real.log_nonneg hkR)]
  have he : Real.exp (endpoint (k+1) q)-Real.exp (endpoint k q) =
      Real.exp (endpoint k q)*(Real.exp Δ-1) := by
    rw [show Δ=endpoint (k+1) q-endpoint k q from rfl,Real.exp_sub]
    field_simp [Real.exp_ne_zero]
  rw [he]
  have h1 := Real.add_one_le_exp Δ
  have h2 := mul_le_mul ht (show q.2/((k:ℝ)+1)≤Real.exp Δ-1 by linarith)
    (by positivity) (Real.exp_pos _).le
  simpa [mul_div_assoc] using h2

theorem neg_log_one_sub_exp_le {d : ℝ} (hd : 0<d) :
    -Real.log (1-Real.exp (-d))≤d⁻¹ := by
  have h := Real.add_one_le_exp d
  have hE : 0<Real.exp d := Real.exp_pos _
  have hd1 : 0<1+d := by linarith
  have hh : d/(1+d)≤1-Real.exp (-d) := by
    rw [Real.exp_neg,sub_eq_add_neg]
    have H := (inv_le_inv₀ hE hd1).mpr (by linarith)
    have he : d/(1+d)=1-(1+d)⁻¹ := by field_simp; ring
    linarith
  have hlog := Real.log_le_log (div_pos hd hd1) hh
  rw [Real.log_div hd.ne' hd1.ne'] at hlog
  have hlog' := Real.log_le_sub_one_of_pos (div_pos hd1 hd)
  rw [Real.log_div hd1.ne' hd.ne'] at hlog'
  have he : (1+d)/d-1=d⁻¹ := by field_simp; ring
  linarith

theorem logMass_bound {q : Param} (hq : q ∈ domain) {k : ℕ} (hk : 0<k) :
    |Real.log (mass k q)|≤Real.exp q.1*(k:ℝ)^q.2+
      ((k:ℝ)+1)/(Real.exp q.1*q.2) := by
  let A := Real.exp (endpoint k q)
  let d := Real.exp (endpoint (k+1) q)-A
  have hD := gap_positive_lower hq hk
  have hd : 0<d := (div_pos (mul_pos (Real.exp_pos _) hq.2) (by positivity)).trans_le hD
  have hm : mass k q = Real.exp (-A)*(1-Real.exp (-d)) := by
    unfold mass survival
    rw [ite_eq_right hk.ne',ite_eq_right (Nat.add_one_ne_zero _)]
    dsimp [A,d]
    rw [mul_sub,mul_one,← Real.exp_add]
    congr 1
    congr 1
    ring
  have hlog := neg_log_one_sub_exp_le hd
  have hI := (inv_le_inv₀ hd (show 0<Real.exp q.1*q.2/((k:ℝ)+1) by exact div_pos (mul_pos (Real.exp_pos _) hq.2) (by positivity))).mpr hD
  rw [inv_div] at hI
  rw [abs_of_nonpos (logMass_nonpos hq k),hm,
    Real.log_mul (Real.exp_pos _).ne' (sub_pos.mpr (Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr hd))).ne',
    Real.log_exp,← endpoint_exp_eq hk]
  change _≤A+_
  linarith

theorem logMass_integrable {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun k : ℕ ↦ Real.log (mass k q)) (law p) := by
  let := law_probability hp
  let C := |Real.log (mass 0 q)|
  have hI := ((integrable_const C).add ((power_integrable hp q.2).const_mul (Real.exp q.1))).add
    ((power_integrable hp 1).const_mul (Real.exp q.1*q.2)⁻¹)
  refine hI.mono' Measurable.of_discrete.aestronglyMeasurable ?_
  exact ae_of_all _ fun k ↦ by
    have hb : 0<q.2 := hq.2
    rw [Real.norm_eq_abs]
    simp only [Pi.add_apply]
    change |Real.log (mass k q)| ≤ C+Real.exp q.1*((k:ℝ)+1)^q.2+
      (Real.exp q.1*q.2)⁻¹*((k:ℝ)+1)^1
    rw [Real.rpow_one]
    by_cases hk : k=0
    · subst k
      dsimp [C]
      have h1 : 0≤Real.exp q.1*((0:ℝ)+1)^q.2 := by positivity
      have h2 : 0≤(Real.exp q.1*q.2)⁻¹*((0:ℝ)+1) := by positivity
      simp only [Nat.cast_zero,zero_add,Real.one_rpow,mul_one] at *
      linarith
    · have h := logMass_bound hq (Nat.pos_of_ne_zero hk)
      have hpow := Real.rpow_le_rpow (show 0≤(k:ℝ) by positivity) (show (k:ℝ)≤(k:ℝ)+1 by linarith) hb.le
      rw [div_eq_mul_inv,mul_comm ((k:ℝ)+1)] at h
      dsimp [C]
      linarith [mul_le_mul_of_nonneg_left hpow (Real.exp_pos q.1).le,abs_nonneg (Real.log (mass 0 q))]

noncomputable def zeroKernelInner (s : ℝ) : ℝ := log (1 - exp (-s))
noncomputable def zeroKernel (v : ℝ) : ℝ := zeroKernelInner (exp v)

theorem zeroKernel_deriv (v : ℝ) :
    HasDerivAt zeroKernel (exp v / (exp (exp v) - 1)) v := by
  have he : 0 < exp (exp v) - 1 := sub_pos.mpr (one_lt_exp_iff.mpr (exp_pos _))
  have hn : 0 < 1 - exp (-exp v) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _)))
  have hd := (((hasDerivAt_exp v).neg.exp).const_sub 1).log hn.ne'
  convert hd using 1
  · rfl
  change _ = -(exp (-exp v) * -exp v) / (1 - exp (-exp v))
  rw [exp_neg]
  field_simp [he.ne', (exp_pos (exp v)).ne']

theorem zeroKernel_strictConcave : StrictConcaveOn ℝ univ zeroKernel := by
  apply StrictAntiOn.strictConcaveOn_of_deriv convex_univ
  · exact (continuous_iff_continuousAt.mpr fun x ↦ (zeroKernel_deriv x).continuousAt).continuousOn
  · simp only [interior_univ]
    intro x _ y _ hxy
    rw [(zeroKernel_deriv x).deriv, (zeroKernel_deriv y).deriv]
    have hx := exp_pos x
    have hy := exp_pos y
    have hlt := exp_lt_exp.mpr hxy
    let b := exp x / exp y
    have hb : 0 < b := div_pos hx hy
    have ha : 0 < 1 - b := sub_pos.mpr ((div_lt_one hy).mpr hlt)
    have hby : b * exp y = exp x := div_mul_cancel₀ _ hy.ne'
    have hs := strictConvexOn_exp.2 (mem_univ (0 : ℝ)) (mem_univ (exp y))
      (ne_of_lt hy) ha hb (sub_add_cancel 1 b)
    simp only [smul_eq_mul, mul_zero, zero_add, exp_zero, mul_one, hby] at hs
    apply (div_lt_div_iff₀ (sub_pos.mpr (one_lt_exp_iff.mpr hy))
      (sub_pos.mpr (one_lt_exp_iff.mpr hx))).mpr
    have hh : exp (exp x) - 1 < b * (exp (exp y) - 1) := by linarith
    have hm := mul_lt_mul_of_pos_right hh hy
    rwa [mul_right_comm, hby, mul_comm] at hm

theorem logMass_concave (k : ℕ) : ConcaveOn ℝ domain (fun p ↦ Real.log (mass k p)) := by
  by_cases hk : 0<k
  · exact (strictConcave_log_mass hk).concaveOn
  · have h : k=0 := by omega
    subst k
    have he (p : Param) : Real.log (mass 0 p)=zeroKernel p.1 := by
      simp [mass,survival,endpoint,zeroKernel,zeroKernelInner]
    refine ⟨convex_univ.prod (convex_Ioi _),?_⟩
    intro p _ q _ a b ha hb hab
    simpa [he,Prod.smul_fst,smul_eq_mul] using
      zeroKernel_strictConcave.concaveOn.2 (mem_univ p.1) (mem_univ q.1) ha hb hab

theorem likelihood_ratio_integral {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun k ↦ Real.exp (Real.log (mass k q)-Real.log (mass k p))) (law p) ∧
    (∫ k,Real.exp (Real.log (mass k q)-Real.log (mass k p)) ∂law p)=1 := by
  let R (k : ℕ) := Real.exp (Real.log (mass k q)-Real.log (mass k p))
  have hR (k : ℕ) : mass k p*R k=mass k q := by
    unfold R
    rw [Real.exp_sub,Real.exp_log (mass_pos_at hp k),Real.exp_log (mass_pos_at hq k)]
    field_simp [(mass_pos_at hp k).ne']
  have hi : Integrable R (law p) := by
    rw [law,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
    have he (k : ℕ) : (ENNReal.ofReal (mass k p)).toReal*‖R k‖ = mass k q := by
      rw [ENNReal.toReal_ofReal (mass_pos_at hp k).le,
        Real.norm_of_nonneg (show 0≤R k from (Real.exp_pos _).le),hR]
    simp_rw [he]
    exact (mass_hasSum hq).summable
  refine ⟨hi,?_⟩
  change (∫ k,R k ∂law p)=1
  rw [integral_countable hi]
  have he (k : ℕ) : (law p).real {k} • R k=mass k q := by
    rw [measureReal_def,law_cell,ENNReal.toReal_ofReal (mass_pos_at hp k).le,smul_eq_mul,hR]
  simp_rw [he]
  exact (mass_hasSum hq).tsum_eq

/-- Strict expected log mass separation, already certified by the first
two cells. -/
theorem expected_logMass_lt {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q≠p) :
    (∫ k,Real.log (mass k q) ∂law p)<∫ k,Real.log (mass k p) ∂law p := by
  let := law_probability hp
  let L (k : ℕ) := Real.log (mass k q)-Real.log (mass k p)
  let U (k : ℕ) := Real.exp (L k)-1-L k
  have hL : Integrable L (law p) := (logMass_integrable hp hq).sub (logMass_integrable hp hp)
  have hr := likelihood_ratio_integral hp hq
  have hU : Integrable U (law p) := (hr.1.sub (integrable_const _)).sub hL
  have hUnn (k : ℕ) : 0≤U k := by
    dsimp [U]
    linarith [Real.add_one_le_exp (L k)]
  have hUint : (∫ k,U k ∂law p) =
      (∫ k,Real.log (mass k p) ∂law p)-(∫ k,Real.log (mass k q) ∂law p) := by
    have hA : Integrable (fun k ↦ Real.exp (L k)-1) (law p) := hr.1.sub (integrable_const _)
    change (∫ k,Real.exp (L k)-1-L k ∂law p)=_
    rw [integral_sub hA hL,integral_sub hr.1 (integrable_const _)]
    have hh : (∫ k,Real.exp (L k) ∂law p)=1 := hr.2
    change _ - (∫ k, L k ∂law p)=_
    have hL' : (∫ k,L k ∂law p)=(∫ k,Real.log (mass k q) ∂law p)-(∫ k,Real.log (mass k p) ∂law p) :=
      integral_sub (logMass_integrable hp hq) (logMass_integrable hp hp)
    rw [hh,hL']
    simp
  have hpos : 0<∫ k,U k ∂law p := by
    apply lt_of_le_of_ne' (integral_nonneg hUnn)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hUnn) hU).mp hz
    have he (k : ℕ) : U k=0 := by
      by_contra h
      have hh : law p {k}≤law p {j | U j≠0} := measure_mono (by
        intro j hj
        have hj' : j=k := mem_singleton_iff.mp hj
        subst j
        exact h)
      have hzero : law p {j | U j≠0}=0 := mem_ae_iff.mp hae
      rw [hzero,law_cell] at hh
      exact (not_le_of_gt (ENNReal.ofReal_pos.mpr (mass_pos_at hp k))) hh
    have hall (k : ℕ) : mass k q=mass k p := by
      by_contra hn
      have hlog : L k≠0 := by
        intro h
        apply hn
        have h' : Real.log (mass k q)=Real.log (mass k p) := sub_eq_zero.mp h
        exact Real.log_injOn_pos (mass_pos_at hq k) (mass_pos_at hp k) h'
      have hExp : Real.exp (L k)≠1 := by simpa using hlog
      have h := Real.log_lt_sub_one_of_pos (Real.exp_pos (L k)) hExp
      rw [Real.log_exp] at h
      have hh := he k
      dsimp [U] at hh
      linarith
    exact hne (first_two_cells_identifiable (hall 0) (hall 1))
  rw [hUint] at hpos
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A compact sphere in the joint log-log probability chart controls
every escape by concavity. The common upper envelope is zero. -/
theorem full_domain_excludes {p : Param} (hp : p ∈ domain) (s : IIDSample P (law p))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ > 0, Excludes P (meanGap s (fun k q ↦ Real.log (mass k q)) p)
      (domain ∩ {q | ε≤dist q p}) δ := by
  let := law_probability hp
  let r := min ε (p.2/2)
  have hr : 0<r := lt_min hε (half_pos hp.2)
  let K := Metric.closedBall p r
  have hK : K⊆domain := by
    intro q hq
    have h := Metric.mem_closedBall.mp hq
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq] at h
    have h2 := (le_max_right _ _).trans h
    have hr' : r≤p.2/2 := min_le_right _ _
    have hp' : 0<p.2 := hp.2
    refine ⟨mem_univ _,?_⟩
    change 0<q.2
    linarith [(abs_le.mp h2).1]
  have hsep : ∃ δ>0, Excludes P (meanGap s (fun k q ↦ Real.log (mass k q)) p)
      (Metric.sphere p r) δ := by
    apply compact_excludes_of_continuous s (K:=K) (isCompact_sphere p r)
      Metric.sphere_subset_closedBall (by simp [hr.ne,hr.ne'])
      Measurable.of_discrete (logMass_integrable hp hp) (fun _ _ ↦ Measurable.of_discrete)
      (fun q hq ↦ logMass_integrable hp (hK hq)) ?_ ?_ ?_
    · intro k q hq
      exact (logMass_contDiffAt (hK hq) k).continuousAt.continuousWithinAt
    · intro q hq
      refine ⟨univ,fun _ ↦ 0,isOpen_univ,mem_univ _,integrable_const _,?_⟩
      exact ae_of_all _ fun k q hq ↦ logMass_nonpos (hK hq.1) k
    · exact fun q hq hne ↦ expected_logMass_lt hp (hK hq) hne
  obtain ⟨δ,hδ,hE⟩ := hsep
  have H := excludes_outside_ball_of_concave s hp logMass_concave hr hδ
    (hE.mono (show domain ∩ Metric.sphere p r⊆Metric.sphere p r from inter_subset_right) le_rfl)
  refine ⟨δ,hδ,H.mono ?_ le_rfl⟩
  intro q hq
  refine ⟨hq.1,?_⟩
  change r≤dist q p
  exact (min_le_left _ _).trans hq.2

theorem consistent_of_gap {p : Param} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap s (fun k q ↦ Real.log (mass k q)) p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=domain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes hp s hε

end Asymptotics.DiscreteWeibull

end
