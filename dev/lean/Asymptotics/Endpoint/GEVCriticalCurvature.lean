module

public import Asymptotics.Endpoint.GEVLocalUniform
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
public import Asymptotics.Endpoint.TriangFit
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Asymptotics.Local.Uniform

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The critical logarithmic divergence replaces the fractional single-band
curvature argument. The truncation is fixed before the strong law. -/
theorem critical_uniform_inverse_square {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2 := by
  let := distanceLaw_probability (α:=2) ha
  let k := coefficient a 2
  have hEdge := edgeLaw ha (by norm_num : (0:ℝ)<2)
  have hDensity := edgeDensity ha (by norm_num : (1:ℝ)<2)
  have hk : 0<k := hEdge.coefficient_pos
  have hl := Edge.Gaussian.critical_second_limit hEdge hDensity
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  let B' := max B 1
  have hB' : 0<B' := lt_of_lt_of_le one_pos (le_max_right _ _)
  obtain ⟨m,hm⟩ := ((hl.eventually (Ioi_mem_nhds (show k/2<k by linarith))).and
    (hlog.eventually (eventually_gt_atTop (8*B'/k)))).exists
  let δ := criticalCutoff m
  have hδ : 0<δ := criticalCutoff_pos m
  let g := fun x ↦ (tailInverse δ x)^2
  have hg : Measurable g := (measurable_tailInverse δ).pow_const 2
  have hgi : Integrable g (distanceLaw a 2) :=
    (memLp_two_iff_integrable_sq (tailInverse_memLp hδ _).aestronglyMeasurable).mp
      (tailInverse_memLp hδ _)
  have hgap : 4*B' < ∫ x,g x ∂distanceLaw a 2 := by
    have hn : 0<Real.log (m:ℝ) := (div_pos (by positivity) hk).trans hm.2
    have h1 := (lt_div_iff₀ hn).mp hm.1
    have h2 := (div_lt_iff₀ hk).mp hm.2
    change 8*B' < Real.log (m:ℝ)*k at h2
    change (k/2)*Real.log (m:ℝ) < ∫ x,g x ∂distanceLaw a 2 at h1
    nlinarith
  have hs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := hEdge.distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨δ,hδ,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hg hgi,hs] with ω hw hpos
  filter_upwards [hw.eventually (Ioi_mem_nhds hgap),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  change 4*B' < (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,g (s.obs i ω) at hn
  have hfixed : 4*B'*(n:ℝ)≤∑ i∈Finset.range n,g (s.obs i ω) :=
    ((lt_div_iff₀ hn').mp (by simpa [div_eq_mul_inv,mul_comm] using hn :
      4*B' < (∑ i ∈ Finset.range n,g (s.obs i ω))/(n:ℝ))).le
  intro e he hf
  have hh := Triang.fixed_curvature_point (d:=fun i ↦ s.obs i ω) hδ
    (fun i _ ↦ hpos i) hfixed ⟨abs_nonneg _,he⟩ ⟨abs_nonneg _,he⟩
  apply (mul_le_mul_of_nonneg_right (le_max_left B 1) hn'.le).trans (hh.trans ?_)
  apply Finset.sum_le_sum
  intro i hi
  have hp : 0<s.obs i ω+|e| := by linarith [hpos i,abs_nonneg e]
  have hq := hf i (Finset.mem_range.mp hi)
  have hle : e+s.obs i ω≤s.obs i ω+|e| := by linarith [le_abs_self e]
  have hinv := (inv_le_inv₀ hp hq).mpr hle
  have hsquare := pow_le_pow_left₀ (inv_nonneg.mpr hp.le) hinv 2
  simpa [mul_comm,mul_inv,pow_two] using hsquare

theorem critical_uniform_inverse_cross {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2) := by
  let := distanceLaw_probability (α := 2) ha
  let ν := distanceLaw a 2
  have hα : (0:ℝ) < 2 := by norm_num
  have hcdf : Tendsto (fun d : ℝ ↦ ν.real (Iic d)) (𝓝[>] 0) (𝓝 0) := by
    have hh := (Real.continuousAt_rpow_const 0 2 (Or.inr hα.le)).tendsto.mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
    rw [Real.zero_rpow hα.ne'] at hh
    have ht := (edgeLaw ha hα).tail.mul hh
    rw [mul_zero] at ht
    refine ht.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
    rw [div_mul_cancel₀ _ (Real.rpow_pos_of_pos hd 2).ne']
  obtain ⟨D,hD,hsmall⟩ := ((show ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioi 0 from self_mem_nhdsWithin).and
    (hcdf.eventually (Iio_mem_nhds (show 0 < η/4 by linarith)))).exists
  have hDp : 0 < D := hD
  let f : ℝ → ℝ := (Iio D).indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator measurableSet_Iio
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Iio
  have hmean : (∫ d,f d ∂ν) < η/4 := by
    rw [show f = (Iio D).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Iio,
      setIntegral_const,smul_eq_mul,mul_one]
    exact (measureReal_mono Iio_subset_Iic_self).trans_lt hsmall
  let B := 16/(η*D^2)
  obtain ⟨δ,hδ,hcurv⟩ := critical_uniform_inverse_square ha s B
  let δ' := min δ (D/2)
  refine ⟨δ',lt_min hδ (by positivity),?_⟩
  filter_upwards [hcurv,s.empiricalMean_tendsto_ae hfm hfi] with ω hw hlln
  filter_upwards [hw,hlln.eventually (Iio_mem_nhds hmean),eventually_gt_atTop (0:ℕ)] with n hn hm hn0
  intro e he hf
  have hsplit := inverse_cross_split (fun i ↦ s.obs i ω) hDp (he.trans (min_le_right _ _)) hf
  let m := ((Finset.range n).filter (fun i ↦ s.obs i ω<D)).card
  let Q := ∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2
  have hmc : (m:ℝ) ≤ η/4*(n:ℝ) := by
    have heq : ∑ i ∈ Finset.range n, f (s.obs i ω) = (m:ℝ) := by
      unfold f m
      classical
      have hh : (↑((Finset.range n).filter (fun i ↦ s.obs i ω < D)).card : ℝ) = ∑ i ∈ (Finset.range n).filter (fun i ↦ s.obs i ω < D), (1:ℝ) := by simp
      rw [hh,Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : s.obs i ω < D <;> simp [Set.indicator,hi]
    have hmp : empiricalMean s f n ω < η/4 := hm
    unfold empiricalMean at hmp
    rw [smul_eq_mul,heq,← div_eq_inv_mul] at hmp
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hmp).le
  have hQ : B*(n:ℝ) ≤ Q := hn e (he.trans (min_le_left _ _)) hf
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn0
  have hfirst := mul_le_mul_of_nonneg_right hmc (show 0 ≤ 2*Q by positivity)
  have hsecond : 8*(n:ℝ)^2/D^2 ≤ η/2*(n:ℝ)*Q := by
    have hh := mul_le_mul_of_nonneg_left hQ (show 0 ≤ η/2*(n:ℝ) by positivity)
    unfold B at hh
    field_simp [hη.ne',hDp.ne'] at hh ⊢
    nlinarith
  change _ ≤ η*(n:ℝ)*Q
  exact hsplit.trans (by change 2*(m:ℝ)*Q+8*(n:ℝ)^2/D^2 ≤ _; nlinarith)

theorem uniform_localPower_mean_below_three {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 3)
    (s : IIDSample P (distanceLaw a α)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,α) ≤ δ →
      |empiricalMean s (fun d ↦ localPower d q) n ω-1| < ε := by
  let t : Param := (0,Real.log a,α)
  let ρ := min 1 (min ((α-1)/2) ((3-α)/2))
  have hρ : 0 < ρ := lt_min one_pos (lt_min (by linarith) (by linarith))
  let K := Metric.closedBall t ρ
  have hK : IsCompact K := isCompact_closedBall _ _
  letI : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let tK : K := ⟨t,Metric.mem_closedBall_self hρ.le⟩
  letI : Nonempty K := ⟨tK⟩
  have hcoord (q : K) : |q.val.1| ≤ 1 ∧ |q.val.2.1-Real.log a| ≤ 1 ∧ 1 ≤ q.val.2.2 ∧ q.val.2.2 ≤ 3 := by
    have h := q.prop
    change dist q.val t ≤ ρ at h
    rw [Prod.dist_eq,Prod.dist_eq] at h
    have h₀ := (le_max_left _ _).trans h
    have h₁ := (le_max_left _ _).trans ((le_max_right _ _).trans h)
    have h₂ := (le_max_right _ _).trans ((le_max_right _ _).trans h)
    change dist q.val.1 0 ≤ ρ at h₀
    change dist q.val.2.1 (Real.log a) ≤ ρ at h₁
    change dist q.val.2.2 α ≤ ρ at h₂
    rw [Real.dist_eq,sub_zero] at h₀
    rw [Real.dist_eq] at h₁ h₂
    have hρ0 : ρ ≤ 1 := min_le_left _ _
    have hρ1 : ρ ≤ (α-1)/2 := (min_le_right _ _).trans (min_le_left _ _)
    have hρ2 : ρ ≤ (3-α)/2 := (min_le_right _ _).trans (min_le_right _ _)
    exact ⟨h₀.trans hρ0,h₁.trans hρ0,by linarith [(abs_le.mp h₂).1],by linarith [(abs_le.mp h₂).2]⟩
  have hcont (d : ℝ) : Continuous (fun q : K ↦ localPower d q.val) := by
    unfold localPower
    apply Continuous.mul (by fun_prop)
    apply Continuous.rpow (by fun_prop) (by fun_prop)
    intro q
    exact Or.inr (lt_of_lt_of_le zero_lt_one (hcoord q).2.2.1)
  have hm (q : K) : Measurable (fun d ↦ localPower d q.val) := by unfold localPower; fun_prop
  let C := Real.exp (3*(|Real.log a|+1))
  let E (d : ℝ) := C*(1+(|d|+1)^3)
  have hE : Integrable E (distanceLaw a α) := by
    let := distanceLaw_probability (α := α) ha
    have hi1 := distance_power_integrable (β := 1) ha h1 (by linarith)
    have hi2 := distance_power_integrable (β := 2) ha h1 (by linarith)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) (distanceLaw a α) := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha h1 (by linarith)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) (distanceLaw a α) := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num, Real.rpow_natCast] using hi3
    have hh := (((integrable_const (2:ℝ)).add (hi1.abs.const_mul 3)).add
      (hi2'.const_mul 3)).add hi3'.abs
    apply (hh.const_mul C).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*|d|) (sq_abs d)]
  have hbound (d : ℝ) (q : K) : ‖localPower d q.val‖ ≤ E d := by
    obtain ⟨he,hw,hαl,hαu⟩ := hcoord q
    have hw' : |q.val.2.1| ≤ |Real.log a|+1 := by
      have h := abs_add_le (q.val.2.1-Real.log a) (Real.log a)
      rw [sub_add_cancel] at h
      linarith
    have hC : Real.exp (-q.val.2.2*q.val.2.1) ≤ C := by
      apply Real.exp_le_exp.mpr
      have hh := mul_le_mul hαu hw' (abs_nonneg _) (by norm_num : 0 ≤ (3:ℝ))
      have h := mul_le_mul_of_nonneg_left (neg_le_abs q.val.2.1) (show 0 ≤ q.val.2.2 by linarith)
      nlinarith
    have hD : max (q.val.1+d) 0 ≤ |d|+1 := by
      apply max_le
      · linarith [le_abs_self d,le_abs_self q.val.1]
      · positivity
    have hpow : (max (q.val.1+d) 0)^q.val.2.2 ≤ 1+(|d|+1)^3 := by
      by_cases h : max (q.val.1+d) 0 ≤ 1
      · exact (Real.rpow_le_one (le_max_right _ _) h (by linarith)).trans (by linarith [show 0≤(|d|+1)^3 by positivity])
      · have hh := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) hαu
        rw [show (3:ℝ)=(3:ℕ) by norm_num, Real.rpow_natCast] at hh
        exact hh.trans ((pow_le_pow_left₀ (le_max_right _ _) hD 3).trans (by linarith))
    unfold localPower E
    rw [Real.norm_of_nonneg (by positivity)]
    exact mul_le_mul hC hpow (Real.rpow_nonneg (le_max_right _ _) _) (Real.exp_pos _).le
  have hu := s.uniform_strong_law hcont hm hE hbound
  let v (d : ℝ) : C(K,ℝ) := ⟨fun q ↦ localPower d q.val,hcont d⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hm
  have hvi : Integrable v (distanceLaw a α) := hE.mono' hv.aestronglyMeasurable (ae_of_all _ fun d ↦
    (ContinuousMap.norm_le (v d) ((norm_nonneg _).trans (hbound d tK))).mpr (hbound d))
  let pop : C(K,ℝ) := ∫ d,v d ∂distanceLaw a α
  have hpop (q : K) : pop q = ∫ d,localPower d q.val ∂distanceLaw a α := by
    exact ((ContinuousMap.evalCLM ℝ q).integral_comp_comm hvi).symm
  have htpop : pop tK = 1 := by rw [hpop]; exact localPower_mean ha h1
  have hnear := pop.continuous.continuousAt.eventually (Metric.ball_mem_nhds (pop tK) (show 0 < ε/2 by linarith))
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  let δ := min ρ (r/2)
  refine ⟨δ,lt_min hρ (by linarith),?_⟩
  filter_upwards [hu] with ω hw
  filter_upwards [hw (ε/2) (by linarith)] with n hn
  intro q hq
  let qK : K := ⟨q,hq.trans (min_le_left _ _)⟩
  have hq' : qK ∈ Metric.ball tK r := by
    change dist q t < r
    have hh := hq.trans (min_le_right _ _)
    linarith
  have hpop' := hsub hq'
  change dist (pop qK) (pop tK) < ε/2 at hpop'
  rw [htpop,Real.dist_eq,hpop] at hpop'
  have hl := hn qK
  rw [Real.norm_eq_abs] at hl
  have he : |empiricalMean s (fun d ↦ localPower d q) n ω-1| ≤
      |empiricalMean s (fun d ↦ localPower d q) n ω-(∫ d,localPower d q ∂distanceLaw a α)|+
      |(∫ d,localPower d q ∂distanceLaw a α)-1| := by
    rw [← sub_add_sub_cancel (empiricalMean s (fun d ↦ localPower d q) n ω) (∫ d,localPower d q ∂distanceLaw a α) 1]
    exact abs_add_le _ _
  linarith

theorem band_nuisance_bound_below_three {β : ℝ} (hβ : 1 ≤ β) (hβ2 : β ≤ 3)
    {n : ℕ} (T A : ℕ → ℝ) (S : Finset ℕ) (hS : S ⊆ Finset.range n)
    {k M : ℝ} (hk : 0 < k) (hM : 0 ≤ M) (hT : ∀ i < n, 0 ≤ T i)
    (hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M)
    (hcount : (n:ℝ)/4 ≤ S.card) (y z : ℝ) :
    let lam0 := min (k/8) (1/(18*M^2+9))
    lam0*(n:ℝ)*(y^2+z^2) ≤
      (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2 := by
  let lam0 := min (k/8) (1/(18*M^2+9))
  have hLam : 0 < lam0 := lt_min (by linarith) (by positivity)
  have hLamk : lam0 ≤ k/8 := min_le_left _ _
  have hLamM : lam0*(2*M^2+1) ≤ 1/9 := by
    have hh := min_le_right (k/8) (1/(18*M^2+9))
    have h := (le_div_iff₀ (by positivity : 0 < 18*M^2+9)).mp hh
    linarith
  let R := ∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
  have hR : 0 ≤ R := Finset.sum_nonneg fun i hi ↦ mul_nonneg (hT i (Finset.mem_range.mp hi)) (sq_nonneg _)
  have hpoint (i : ℕ) (hi : i ∈ S) : k*y^2 ≤ 2*T i*(-β*y+z*A i)^2+2*k*M^2*z^2 := by
    have h := hband i hi
    have hAz : (A i)^2 ≤ M^2 := by nlinarith [sq_abs (A i),abs_nonneg (A i)]
    have hy : y^2 ≤ (β*y)^2 := by
      rw [mul_pow]
      nlinarith [mul_le_mul_of_nonneg_right (show 1 ≤ β^2 by nlinarith) (sq_nonneg y)]
    have hsum : (β*y)^2 ≤ 2*(-β*y+z*A i)^2+2*M^2*z^2 := by
      have hh := mul_le_mul_of_nonneg_right hAz (sq_nonneg z)
      nlinarith [sq_nonneg (-β*y+2*z*A i)]
    have hh := mul_le_mul_of_nonneg_left (hy.trans hsum) hk.le
    have ht := mul_le_mul_of_nonneg_right h.1 (sq_nonneg (-β*y+z*A i))
    linarith
  have hsum := Finset.sum_le_sum (s:=S) (fun i hi ↦ hpoint i hi)
  simp only [Finset.sum_const, nsmul_eq_mul,Finset.sum_add_distrib,← Finset.mul_sum] at hsum
  have hRsub : (∑ i ∈ S,T i*(-β*y+z*A i)^2) ≤ R :=
    Finset.sum_le_sum_of_subset_of_nonneg hS (fun i hi _ ↦ mul_nonneg (hT i (Finset.mem_range.mp hi)) (sq_nonneg _))
  simp only [mul_assoc, ← Finset.mul_sum] at hsum
  have hcard0 : 0 ≤ (S.card:ℝ) := by positivity
  have hcard : (n:ℝ)/4 ≤ S.card := hcount
  have hβ' : 0 < β := by linarith
  have hbase : (n:ℝ)*z^2/9 ≤ (n:ℝ)*z^2/β^2 :=
    div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hβ') (by nlinarith)
  -- Multiply the band inequality by lam0/k, keeping the band count in the nuisance bound.
  have hband' : (S.card:ℝ)*y^2 ≤ 2*R/k+2*(S.card:ℝ)*M^2*z^2 := by
    by_contra! hc
    have hh := mul_lt_mul_of_pos_left hc hk
    have he : k*(2*R/k+2*(S.card:ℝ)*M^2*z^2) =
        2*R+2*k*(S.card:ℝ)*M^2*z^2 := by
      field_simp [hk.ne']
    rw [he] at hh
    nlinarith
  have hcardn : 0 ≤ (n:ℝ) := Nat.cast_nonneg n
  have hcase : y^2 ≤ 2*M^2*z^2 ∨ 2*M^2*z^2 < y^2 := le_or_gt _ _
  change lam0*(n:ℝ)*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+R
  rcases hcase with hcase|hcase
  · have h := mul_le_mul_of_nonneg_left hcase (mul_nonneg hLam.le hcardn)
    have hh := mul_le_mul_of_nonneg_right hLamM (mul_nonneg hcardn (sq_nonneg z))
    nlinarith
  · have h := mul_le_mul_of_nonneg_right hcount (sub_nonneg.mpr hcase.le)
    have h' : (n:ℝ)/4*(y^2-2*M^2*z^2) ≤ 2*R/k := by nlinarith
    have hh := mul_le_mul_of_nonneg_left h' (show 0 ≤ 4*lam0 by positivity)
    have hk' : 8*lam0/k ≤ 1 := (div_le_iff₀ hk).mpr (by linarith)
    have hRR := mul_le_mul_of_nonneg_right hk' hR
    have hh' : lam0*(n:ℝ)*(y^2-2*M^2*z^2) ≤ (8*lam0/k)*R := by
      convert hh using 1 <;> ring
    have hzz := mul_le_mul_of_nonneg_right hLamM (mul_nonneg hcardn (sq_nonneg z))
    nlinarith

theorem smooth_cross_envelope_below_three {D β w γ W L : ℝ}
    (hD : 0 < D) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hw : |w| ≤ W) (hL : 1 ≤ L) (hDL : D ≤ L) :
    let T := Real.exp (β*(Real.log D-w))
    T/D ≤ Real.exp (3*W)*L^2 ∧
    T/D*|Real.log D-w| ≤ Real.exp (3*W)*(1/γ+L^3+W*L^2) := by
  have hW : 0 ≤ W := (abs_nonneg _).trans hw
  have hb : 0 ≤ β := by linarith
  have hE : Real.exp (-β*w) ≤ Real.exp (3*W) := by
    apply Real.exp_le_exp.mpr
    have h := mul_le_mul_of_nonneg_left ((neg_le_abs w).trans hw) hb
    have h' := mul_le_mul_of_nonneg_right hβ2 hW
    nlinarith
  have hT : Real.exp (β*(Real.log D-w))/D =
      Real.exp (-β*w)*D^(β-1) := by
    rw [show β*(Real.log D-w) = -β*w+Real.log D*β by ring, Real.exp_add, ← Real.rpow_def_of_pos hD, mul_div_assoc, ← Real.rpow_sub_one hD.ne']
  have hpow : D^(β-1) ≤ L^2 := by
    by_cases h : D ≤ 1
    · exact (Real.rpow_le_one hD.le h (by linarith)).trans (by nlinarith)
    · exact (Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) (show β-1 ≤ 2 by linarith)).trans
        (by rw [Real.rpow_two]; exact pow_le_pow_left₀ hD.le hDL 2)
  have hlog : D^(β-1)*|Real.log D| ≤ 1/γ+L^3 := by
    by_cases h : D ≤ 1
    · have hh := Real.abs_log_mul_self_rpow_lt D γ hD h hγ
      rw [abs_mul,abs_of_pos (Real.rpow_pos_of_pos hD γ),mul_comm] at hh
      have hp := mul_le_mul_of_nonneg_right
        (Real.rpow_le_rpow_of_exponent_ge hD h (show γ ≤ β-1 by linarith)) (abs_nonneg (Real.log D))
      linarith [show 0≤L^3 by positivity]
    · have hl : |Real.log D| ≤ L := by
        rw [abs_of_nonneg (Real.log_nonneg (le_of_not_ge h))]
        linarith [Real.log_le_sub_one_of_pos hD]
      have hh := mul_le_mul hpow hl (abs_nonneg _) (sq_nonneg L)
      nlinarith [div_pos one_pos hγ]
  dsimp only
  rw [hT]
  refine ⟨mul_le_mul hE hpow (Real.rpow_nonneg hD.le _) (Real.exp_pos _).le,?_⟩
  have hA : |Real.log D-w| ≤ |Real.log D|+W :=
    (abs_sub _ _).trans (by linarith)
  have hpw := mul_le_mul_of_nonneg_right hpow hW
  have hh := mul_le_mul_of_nonneg_left hA (Real.rpow_nonneg hD.le (β-1))
  have hbound : D^(β-1)*|Real.log D-w| ≤ 1/γ+L^3+W*L^2 := by nlinarith
  rw [mul_assoc]
  exact mul_le_mul hE hbound (by positivity) (Real.exp_pos _).le

theorem curvature_of_blocks_below_three {n : ℕ} (D T A : ℕ → ℝ) {β γ lam C : ℝ}
    (hn : 0 < n) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hlam : 0 < lam) (hC : 0 ≤ C)
    (hD : ∀ i < n, 0 < D i) (hT : ∀ i < n, 0 ≤ T i)
    (hblock : ∀ y z : ℝ, lam*(n:ℝ)*(y^2+z^2) ≤
        (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2)
    (hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2)
    (hS : ∑ i ∈ Finset.range n,T i/D i ≤ C*(n:ℝ))
    (hSA : ∑ i ∈ Finset.range n,T i/D i*|A i| ≤ C*(n:ℝ))
    (hQ : (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (hV : (∑ i ∈ Finset.range n,(D i)⁻¹)^2 ≤
        γ*lam/32*(n:ℝ)*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (x y z : ℝ) (hnz : x ≠ 0 ∨ y ≠ 0 ∨ z ≠ 0) :
    (γ*(∑ i ∈ Finset.range n,(D i)⁻¹^2)/2)*x^2+lam*(n:ℝ)/4*(y^2+z^2) <
      ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y) := by
  let Q := ∑ i ∈ Finset.range n,(D i)⁻¹^2
  let V := ∑ i ∈ Finset.range n,(D i)⁻¹
  let S := ∑ i ∈ Finset.range n,T i/D i
  let R := ∑ i ∈ Finset.range n,T i/D i*A i
  let B := -β^2*S
  let F := β*R+S-V
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hb : 0 ≤ β := by linarith
  have hs0 : 0 ≤ S := Finset.sum_nonneg fun i hi ↦ div_nonneg (hT i (Finset.mem_range.mp hi)) (hD i (Finset.mem_range.mp hi)).le
  have hR : |R| ≤ C*(n:ℝ) := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    convert hSA using 1
    apply Finset.sum_congr rfl
    intro i hi
    rw [abs_mul,abs_of_nonneg (div_nonneg (hT i (Finset.mem_range.mp hi)) (hD i (Finset.mem_range.mp hi)).le)]
  have hB : |B| ≤ 9*C*(n:ℝ) := by
    unfold B
    rw [abs_mul,abs_neg,abs_of_nonneg (sq_nonneg β),abs_of_nonneg hs0]
    have h := mul_le_mul (show β^2 ≤ 9 by nlinarith) hS hs0 (by norm_num : 0 ≤ (9:ℝ))
    linarith
  have hF0 : |β*R+S| ≤ 4*C*(n:ℝ) := by
    have h := abs_add_le (β*R) S
    rw [abs_mul,abs_of_nonneg hb,abs_of_nonneg hs0] at h
    have hh := mul_le_mul hβ2 hR (abs_nonneg R) (by norm_num : 0 ≤ (3:ℝ))
    linarith
  have hB2 := pow_le_pow_left₀ (abs_nonneg B) hB 2
  have hF2 := pow_le_pow_left₀ (abs_nonneg (β*R+S)) hF0 2
  rw [sq_abs] at hB2 hF2
  have hcross : B^2+F^2 < (γ*Q/2)*(lam*(n:ℝ)/4) := by
    have hF : F^2 ≤ 2*(β*R+S)^2+2*V^2 := by unfold F; nlinarith [sq_nonneg (β*R+S+V)]
    have hq := mul_le_mul_of_nonneg_right hQ hn'.le
    change V^2 ≤ γ*lam/32*(n:ℝ)*Q at hV
    nlinarith
  let N := ∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
  let M := (n:ℝ)-∑ i ∈ Finset.range n,T i
  have hM : |2*M*z*y| ≤ lam*(n:ℝ)/2*(y^2+z^2) := by
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ))]
    have h := mul_le_mul_of_nonneg_right hmean (show 0 ≤ 2*|z| * |y| by positivity)
    have hh := mul_le_mul_of_nonneg_left
      (show 2*|z| * |y| ≤ y^2+z^2 by nlinarith [sq_nonneg (|z|-|y|),sq_abs y,sq_abs z])
      (show 0 ≤ lam*(n:ℝ)/2 by positivity)
    change |M| ≤ _ at hmean
    change 2*|M| * |z| * |y| ≤ _
    nlinarith
  have hN : lam*(n:ℝ)/2*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+N+2*M*z*y := by
    have h := hblock y z
    have hh := (neg_abs_le (2*M*z*y)).trans' (neg_le_neg hM)
    change lam*(n:ℝ)*(y^2+z^2) ≤ (n:ℝ)*z^2/β^2+N at h
    linarith
  let K := ∑ i ∈ Finset.range n, ((β-1)+β*(β-1)*T i)*(D i)⁻¹^2
  have hK : γ*Q ≤ K := by
    unfold Q K
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i hi
    apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
    have hh : 0 ≤ β*(β-1)*T i := by
      exact mul_nonneg (mul_nonneg hb (by linarith)) (hT i (Finset.mem_range.mp hi))
    linarith
  have hQpos : 0 < γ*Q := by
    change (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*Q at hQ
    have hh : 0 < (228*C^2+1)*(n:ℝ) := by positivity
    by_contra! h
    have hh' := mul_nonpos_of_nonpos_of_nonneg h (show 0 ≤ lam/16 by positivity)
    nlinarith
  have hpos : 0 < γ*Q/2*x^2+2*x*(B*y+F*z)+lam*(n:ℝ)/4*(y^2+z^2) := by
    have hh := schur_positive (show 0 < γ*Q/2 by positivity) (show 0 < lam*(n:ℝ)/4 by positivity) hcross
      (D:=lam*(n:ℝ)/4) (E:=0) (F:=lam*(n:ℝ)/4)
      (fun y z ↦ by ring_nf; rfl) x y z hnz
    linear_combination hh
  have hKx := mul_le_mul_of_nonneg_right hK (sq_nonneg x)
  have heq : ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y) =
      K*x^2+2*x*(B*y+F*z)+(n:ℝ)*z^2/β^2+N+2*M*z*y := by
    unfold K B F S R V N M
    have hnSum : (n:ℝ) = ∑ i ∈ Finset.range n,(1:ℝ) := by simp
    rw [hnSum]
    simp only [div_eq_mul_inv, Finset.mul_sum, Finset.sum_mul,
      ← Finset.sum_add_distrib, ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    ring
  rw [heq]
  linarith



theorem critical_uniform_lineCurvature_mixed {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) :
    ∃ δ > 0, δ < ((2:ℝ)-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,2) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) := by
  let := distanceLaw_probability (α := 2) ha
  let ν := distanceLaw a 2
  let γ := ((2:ℝ)-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let W := |Real.log a|+1
  have hW : 0 ≤ W := by dsimp [W]; positivity
  let l := distanceQuantile a 2 (1/4)
  let u := distanceQuantile a 2 (3/4)
  have hα : (0:ℝ) < 2 := by norm_num
  have hl : 0 < l := mul_pos ha (Real.rpow_pos_of_pos
    (neg_pos.mpr (Real.log_neg (by norm_num) (by norm_num))) _)
  have hlu : l < u := distanceQuantile_strictMono ha hα (by norm_num) (by norm_num) (by norm_num)
  let M := |Real.log (l/2)|+|Real.log (u+1)|+W
  have hM : 0 ≤ M := by dsimp [M]; positivity
  let k := Real.exp (-3*M)
  have hk : 0 < k := Real.exp_pos _
  let lam := min (k/8) (1/(18*M^2+9))
  have hlam : 0 < lam := lt_min (by positivity) (by positivity)
  have hlam1 : lam ≤ 1 := (min_le_right _ _).trans (by
    apply (div_le_iff₀ (show 0 < 18*M^2+9 by positivity)).mpr
    nlinarith only [sq_nonneg M])
  let c := min 1 (min (γ/2) (lam/4))
  have hc : 0 < c := lt_min one_pos (lt_min (by positivity) (by positivity))
  let f : ℝ → ℝ := (Ioc l u).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ioc
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Ioc
  have hfm : (∫ d,f d ∂ν) = 1/2 := by
    unfold f ν
    rw [integral_indicator measurableSet_Ioc,setIntegral_const,smul_eq_mul,mul_one,
      ← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hlu.le) measurableSet_Iic,
      show (distanceLaw a 2).real (Iic u)=3/4 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num),
      show (distanceLaw a 2).real (Iic l)=1/4 from distanceQuantile_cdf ha hα (by norm_num) (by norm_num)]
    norm_num
  let E (d : ℝ) := Real.exp (3*W)*(1/γ+(|d|+1)^3+(W+1)*(|d|+1)^2)
  have hEm : Measurable E := by unfold E; fun_prop
  have hEi : Integrable E ν := by
    have hi1 := distance_power_integrable (β := 1) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    have hi2 := distance_power_integrable (β := 2) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) ν := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) ν := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast] using hi3
    have hh := (((integrable_const (1/γ+W+2)).add (hi1.abs.const_mul (2*W+5))).add
      (hi2'.const_mul (W+4))).add hi3'.abs
    apply (hh.const_mul (Real.exp (3*W))).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*W) (sq_abs d)]
  let C := (∫ d,E d ∂ν)+1
  have hC : 0 ≤ C := by
    have hh : 0 ≤ ∫ d,E d ∂ν := integral_nonneg fun d ↦ by unfold E; positivity
    dsimp [C]; linarith
  obtain ⟨δ1,hδ1,hQ⟩ := critical_uniform_inverse_square ha s ((228*C^2+1)/(γ*lam/16))
  obtain ⟨δ2,hδ2,hV⟩ := critical_uniform_inverse_cross ha s (η:=γ*lam/32) (by positivity)
  obtain ⟨δ3,hδ3,hT⟩ := uniform_localPower_mean_below_three ha (by norm_num : (1:ℝ)<2) (by norm_num : (2:ℝ)<3) s (ε:=lam/2) (by positivity)
  let δ := min (min (min δ1 δ2) δ3) (min 1 (min (γ/2) (min ((1/2:ℝ)) (l/2))))
  have hδ : 0 < δ := by
    dsimp [δ]
    exact lt_min (lt_min (lt_min hδ1 hδ2) hδ3)
      (lt_min one_pos (lt_min (by positivity) (lt_min (by linarith) (by positivity))))
  have hδa : δ ≤ δ1 := (min_le_left _ _).trans ((min_le_left _ _).trans (min_le_left _ _))
  have hδb : δ ≤ δ2 := (min_le_left _ _).trans ((min_le_left _ _).trans (min_le_right _ _))
  have hδc : δ ≤ δ3 := (min_le_left _ _).trans (min_le_right _ _)
  have hδd : δ ≤ 1 := (min_le_right _ _).trans (min_le_left _ _)
  have hδe : δ ≤ γ/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδf : δ ≤ (1/2:ℝ) := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
  have hδg : δ ≤ l/2 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _)))
  refine ⟨δ,hδ,by dsimp [γ] at hδe; linarith,c,hc,?_⟩
  filter_upwards [hQ,hV,hT,s.empiricalMean_tendsto_ae hf hfi,s.empiricalMean_tendsto_ae hEm hEi] with ω hq hv ht hff hee
  rw [hfm] at hff
  filter_upwards [hq,hv,ht,hff.eventually (Ioi_mem_nhds (show (1:ℝ)/4 < 1/2 by norm_num)),
    hee.eventually (Iio_mem_nhds (show (∫ d,E d ∂ν) < C by dsimp [C]; linarith)),
    eventually_gt_atTop (0:ℕ)] with n hqn hvn htn hfn hen hn
  refine ⟨hn,?_⟩
  intro q p hq hf
  by_cases hpn : p = 0
  · subst p
    simp [lineCurvature]
  have hqdist := hq
  let e := q.1
  let w := q.2.1
  let β := q.2.2
  let D (i : ℕ) := e+s.obs i ω
  let A (i : ℕ) := Real.log (D i)-w
  let T (i : ℕ) := Real.exp (β*A i)
  have hD : ∀ i < n, 0 < D i := hf
  have hT0 : ∀ i < n, 0 ≤ T i := fun _ _ ↦ (Real.exp_pos _).le
  rw [Prod.dist_eq,Prod.dist_eq] at hq
  have h0 := (le_max_left _ _).trans hq
  have hW0 := (le_max_left _ _).trans ((le_max_right _ _).trans hq)
  have hb0 := (le_max_right _ _).trans ((le_max_right _ _).trans hq)
  change dist e 0 ≤ δ at h0
  change dist w (Real.log a) ≤ δ at hW0
  change dist β 2 ≤ δ at hb0
  rw [Real.dist_eq,sub_zero] at h0
  rw [Real.dist_eq] at hW0 hb0
  have hw : |w| ≤ W := by
    have hh := abs_add_le (w-Real.log a) (Real.log a)
    rw [sub_add_cancel] at hh
    dsimp [W]; linarith
  have hb : 1+γ ≤ β := by
    have hg : γ=(1/2:ℝ) := by norm_num [γ]
    rw [hg] at hδe ⊢
    linarith only [hδe,(abs_le.mp hb0).1]
  have hb2 : β ≤ 3 := by linarith only [hδf,(abs_le.mp hb0).2]
  let S := (Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u)
  have hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M := by
    intro i hi
    have hi' := (Finset.mem_filter.mp hi).2
    have hdl : l/2 ≤ D i := by dsimp [D]; linarith [hi'.1,(abs_le.mp h0).1]
    have hdu : D i ≤ u+1 := by dsimp [D]; linarith [hi'.2,(abs_le.mp h0).2]
    have hlogl := Real.log_le_log (show 0 < l/2 by positivity) hdl
    have hlogu := Real.log_le_log (hD i (Finset.mem_range.mp (Finset.mem_filter.mp hi).1)) hdu
    have hA : |A i| ≤ M := by
      apply abs_le.mpr
      dsimp [A,M]
      constructor <;> linarith [neg_abs_le (Real.log (l/2)),le_abs_self (Real.log (u+1)),(abs_le.mp hw).1,(abs_le.mp hw).2,
        abs_nonneg (Real.log (l/2)),abs_nonneg (Real.log (u+1))]
    refine ⟨Real.exp_le_exp.mpr ?_,hA⟩
    have h := mul_le_mul_of_nonneg_left (abs_le.mp hA).1 (show 0 ≤ β by linarith)
    have hh := mul_le_mul_of_nonneg_right hb2 hM
    change -3*M ≤ β*A i
    nlinarith only [h,hh]
  have hcount : (n:ℝ)/4 ≤ S.card := by
    have heq : ∑ i ∈ Finset.range n,f (s.obs i ω) = (S.card:ℝ) := by
      unfold f S
      classical
      rw [show (↑((Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u)).card:ℝ) =
        ∑ i ∈ (Finset.range n).filter (fun i ↦ s.obs i ω ∈ Ioc l u),(1:ℝ) by simp,Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i hi
      by_cases hh : s.obs i ω ∈ Ioc l u <;> simp [Set.indicator,hh]
    change 1/4 < empiricalMean s f n ω at hfn
    unfold empiricalMean at hfn
    rw [smul_eq_mul,heq,← div_eq_inv_mul] at hfn
    have hh := ((lt_div_iff₀ (Nat.cast_pos.mpr hn)).mp hfn).le
    linarith only [hh]
  have hblock (y z : ℝ) := band_nuisance_bound_below_three (show 1 ≤ β by linarith) hb2 T A S
    (Finset.filter_subset _ _) hk hM hT0 hband hcount y z
  have hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2 := by
    have hh := htn q (hqdist.trans hδc)
    unfold empiricalMean at hh
    rw [smul_eq_mul] at hh
    have heq : (∑ i ∈ Finset.range n,localPower (s.obs i ω) q) = ∑ i ∈ Finset.range n,T i := by
      apply Finset.sum_congr rfl
      intro i hi
      exact localPower_eq (hf i (Finset.mem_range.mp hi))
    rw [heq,← div_eq_inv_mul,div_sub_one (Nat.cast_ne_zero.mpr hn.ne'),abs_div,
      abs_of_pos (show 0 < (n:ℝ) from Nat.cast_pos.mpr hn)] at hh
    have h := (div_lt_iff₀ (Nat.cast_pos.mpr hn)).mp hh
    rw [abs_sub_comm] at h
    linarith only [h]
  have hE : ∑ i ∈ Finset.range n,E (s.obs i ω) ≤ C*(n:ℝ) := by
    change empiricalMean s E n ω < C at hen
    unfold empiricalMean at hen
    rw [smul_eq_mul,← div_eq_inv_mul] at hen
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn)).mp hen).le
  have henv (i : ℕ) (hi : i < n) :
      T i/D i ≤ E (s.obs i ω) ∧ T i/D i*|A i| ≤ E (s.obs i ω) := by
    have hL : 1 ≤ |s.obs i ω|+1 := by linarith [abs_nonneg (s.obs i ω)]
    have hDL : D i ≤ |s.obs i ω|+1 := by dsimp [D]; linarith [le_abs_self (s.obs i ω),le_abs_self e]
    have hh := smooth_cross_envelope_below_three (hD i hi) hγ hb hb2 hw hL hDL
    obtain ⟨hh1,hh2⟩ := hh
    have hp : 0 ≤ Real.exp (3*W) := (Real.exp_pos _).le
    have hg : 0 ≤ 1/γ := by positivity
    refine ⟨hh1.trans ?_,hh2.trans ?_⟩ <;> unfold E <;>
      apply mul_le_mul_of_nonneg_left _ hp <;>
        nlinarith only [hg,hL,sq_nonneg (|s.obs i ω|+1),
          show 0≤(|s.obs i ω|+1)^3 by positivity, mul_nonneg hW (sq_nonneg (|s.obs i ω|+1))]
  have hS := (Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).1)).trans hE
  have hSA := (Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).2)).trans hE
  have hQ := hqn e (h0.trans hδa) hf
  have hQ' : (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2 := by
    have hp : 0 < γ*lam/16 := by positivity
    have hh := mul_le_mul_of_nonneg_left hQ hp.le
    calc
      _ = (γ*lam/16)*((228*C^2+1)/(γ*lam/16)*(n:ℝ)) := by
        field_simp [hp.ne']
      _ ≤ _ := hh
  have hV := hvn e (h0.trans hδb) hf
  have hp' : p.1 ≠ 0 ∨ p.2.1 ≠ 0 ∨ p.2.2 ≠ 0 := by
    by_contra! h
    exact hpn (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
  have hh := curvature_of_blocks_below_three D T A hn hγ hb hb2 hlam hC hD hT0 hblock hmean hS hSA hQ' hV _ _ _ hp'
  let Q := ∑ i ∈ Finset.range n,(D i)⁻¹^2
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hQn : (n:ℝ) ≤ γ*Q/2 := by
    have hn' : 0 ≤ (n:ℝ) := Nat.cast_nonneg _
    have ha' := mul_le_mul_of_nonneg_right (show 1 ≤ 228*C^2+1 by nlinarith only [sq_nonneg C]) hn'
    have hb' := mul_le_mul_of_nonneg_left hlam1 (mul_nonneg hγ.le hQ0)
    change (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*Q at hQ'
    have h0 : (n:ℝ)≤γ*lam/16*Q := (by simpa only [one_mul] using ha' : (n:ℝ)≤_).trans hQ'
    have h1 : γ*lam/16*Q≤γ*Q/16 := by
      convert div_le_div_of_nonneg_right hb' (by norm_num : (0:ℝ)≤16) using 1 <;> ring
    have h2 : γ*Q/16≤γ*Q/2 :=
      div_le_div_of_nonneg_left (mul_nonneg hγ.le hQ0) (by norm_num) (by norm_num)
    exact h0.trans (h1.trans h2)
  have hc1 : c ≤ 1 := min_le_left _ _
  have hc2 : c ≤ lam/4 := (min_le_right _ _).trans (min_le_right _ _)
  have hcx : c ≤ γ/2 := (min_le_right _ _).trans (min_le_left _ _)
  have he := mul_le_mul_of_nonneg_right hc1 (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
  have hnx := mul_le_mul_of_nonneg_right (show c*(n:ℝ) ≤ γ*Q/2 by linarith only [he,hQn]) (sq_nonneg p.1)
  have hnyz := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right hc2 (Nat.cast_nonneg n : 0 ≤ (n:ℝ)))
    (show 0 ≤ p.2.1^2+p.2.2^2 by positivity)
  change γ*Q/2*p.1^2+lam*(n:ℝ)/4*(p.2.1^2+p.2.2^2) <
    ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p at hh
  refine ⟨by nlinarith only [hh,hnx,hnyz],?_⟩
  have hxx := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right hcx hQ0) (sq_nonneg p.1)
  change c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤ _
  nlinarith only [hh,hxx,hnyz]

theorem critical_uniform_smooth_cross {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) :
    ∃ δ > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,2) ≤ δ → (∀ i < n, 0 < q.1+s.obs i ω) →
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1|) ≤ C*(n:ℝ) := by
  let := distanceLaw_probability (α := 2) ha
  let ν := distanceLaw a 2
  let γ := ((2:ℝ)-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let W := |Real.log a|+1
  have hW : 0 ≤ W := by dsimp [W]; positivity
  let δ := min 1 (min γ ((1/2:ℝ)))
  have hδ : 0 < δ := lt_min one_pos (lt_min hγ (by linarith))
  let E (d : ℝ) := Real.exp (3*W)*(1/γ+(|d|+1)^3+(W+1)*(|d|+1)^2)
  have hEm : Measurable E := by unfold E; fun_prop
  have hEi : Integrable E ν := by
    have hi1 := distance_power_integrable (β := 1) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    have hi2 := distance_power_integrable (β := 2) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) ν := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha (by norm_num : (1:ℝ)<2) (by norm_num)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) ν := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast] using hi3
    have hh := (((integrable_const (1/γ+W+2)).add (hi1.abs.const_mul (2*W+5))).add
      (hi2'.const_mul (W+4))).add hi3'.abs
    apply (hh.const_mul (Real.exp (3*W))).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*W) (sq_abs d)]
  let C := (∫ d,E d ∂ν)+1
  have hC : 0 < C := by
    have hh : 0 ≤ ∫ d,E d ∂ν := integral_nonneg fun d ↦ by unfold E; positivity
    dsimp [C]; linarith
  refine ⟨δ,hδ,C,hC,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hEm hEi] with ω he
  filter_upwards [he.eventually (Iio_mem_nhds (show (∫ d,E d ∂ν)<C by dsimp [C]; linarith)),
    eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro q hq hf
  rw [Prod.dist_eq,Prod.dist_eq] at hq
  have h0 := (le_max_left _ _).trans hq
  have hw0 := (le_max_left _ _).trans ((le_max_right _ _).trans hq)
  have hb0 := (le_max_right _ _).trans ((le_max_right _ _).trans hq)
  change dist q.1 0 ≤ δ at h0
  change dist q.2.1 (Real.log a) ≤ δ at hw0
  change dist q.2.2 2 ≤ δ at hb0
  rw [Real.dist_eq,sub_zero] at h0
  rw [Real.dist_eq] at hw0 hb0
  have hδ1 : δ≤1 := min_le_left _ _
  have hδ2 : δ≤γ := (min_le_right _ _).trans (min_le_left _ _)
  have hδ3 : δ≤(1/2:ℝ) := (min_le_right _ _).trans (min_le_right _ _)
  have hw : |q.2.1| ≤ W := by
    have hh := abs_add_le (q.2.1-Real.log a) (Real.log a)
    rw [sub_add_cancel] at hh
    dsimp [W]; linarith only [hh,hw0,hδ1]
  have hb : 1+γ ≤ q.2.2 := by
    have hg : γ=(1/2:ℝ) := by norm_num [γ]
    rw [hg] at hδ2 ⊢
    linarith only [hδ2,(abs_le.mp hb0).1]
  have hb2 : q.2.2 ≤ 3 := by linarith only [hδ3,(abs_le.mp hb0).2]
  have henv (i : ℕ) (hi : i < n) :
      Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω) ≤ E (s.obs i ω) ∧
      Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1| ≤ E (s.obs i ω) := by
    have hL : 1 ≤ |s.obs i ω|+1 := by linarith only [abs_nonneg (s.obs i ω)]
    have hDL : q.1+s.obs i ω ≤ |s.obs i ω|+1 := by
      linarith only [le_abs_self (s.obs i ω),le_abs_self q.1,h0,hδ1]
    obtain ⟨hh1,hh2⟩ := smooth_cross_envelope_below_three (hf i hi) hγ hb hb2 hw hL hDL
    have hp : 0 ≤ Real.exp (3*W) := (Real.exp_pos _).le
    have hg : 0 ≤ 1/γ := by positivity
    refine ⟨hh1.trans ?_,hh2.trans ?_⟩ <;> unfold E <;>
      apply mul_le_mul_of_nonneg_left _ hp <;>
      nlinarith only [hg,hL,sq_nonneg (|s.obs i ω|+1),
          show 0≤(|s.obs i ω|+1)^3 by positivity, mul_nonneg hW (sq_nonneg (|s.obs i ω|+1))]
  have hsum : ∑ i ∈ Finset.range n,E (s.obs i ω) ≤ C*(n:ℝ) := by
    change empiricalMean s E n ω < C at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul] at hn
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hn).le
  exact ⟨(Finset.sum_le_sum (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).1)).trans hsum,
    (Finset.sum_le_sum (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).2)).trans hsum⟩

end Asymptotics.Endpoint.GEV
end
