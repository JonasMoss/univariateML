module

public import Asymptotics.Families.CuspChaining
public import Asymptotics.Families.CuspNormalizedContrast
public import Asymptotics.Families.CuspUniformProcess
public import Asymptotics.Families.CuspQuadraticArgmax

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Metric
open scoped ENNReal NNReal

namespace Asymptotics.Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- In the critical experiment the normalized second-moment metric
is rank one. Polarization yields a single common random linear term,
even though no fixed location score is square integrable. -/
theorem critical_L2_residual (D : ℕ→ℝ→X→ℝ)
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (h0 : ∀ n x, D n 0 x=0)
    (J : ℝ)
    (hlim : ∀ s t : ℝ, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n s x-D n t x)^2 ∂ν)
      atTop (𝓝 (J*(s-t)^2))) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n t x-t*D n 1 x)^2 ∂ν) atTop (𝓝 0) := by
  have hs (s : ℝ) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n s x)^2 ∂ν) atTop (𝓝 (J*s^2)) := by
    simpa [h0] using hlim s 0
  have H := (((hs t).const_mul (1-t)).add ((hs 1).const_mul (t^2-t))).add ((hlim t 1).const_mul t)
  have he : (1-t)*(J*t^2)+(t^2-t)*(J*1^2)+t*(J*(t-1)^2)=0 := by ring
  rw [he] at H
  apply H.congr
  intro n
  have hi := (h2 n t).integrable_sq
  have hj := (h2 n 1).integrable_sq
  have hk := ((h2 n t).sub (h2 n 1)).integrable_sq
  have hID : (∫ x,(D n t x-t*D n 1 x)^2 ∂ν) =
      (1-t)*(∫ x,(D n t x)^2 ∂ν)+(t^2-t)*(∫ x,(D n 1 x)^2 ∂ν)+
        t*(∫ x,(D n t x-D n 1 x)^2 ∂ν) := by
    simp_rw [show ∀ x, (D n t x-t*D n 1 x)^2 =
      (1-t)*(D n t x)^2+(t^2-t)*(D n 1 x)^2+t*(D n t x-D n 1 x)^2 by intro x; ring]
    have he := integral_add ((hi.const_mul (1-t)).add (hj.const_mul (t^2-t))) (hk.const_mul t)
    simp only [Pi.add_apply,Pi.sub_apply] at he
    rw [he,integral_add (hi.const_mul (1-t)) (hj.const_mul (t^2-t))]
    simp only [integral_const_mul]
  rw [hID]
  ring

/-- A vanishing L² norm of a triangular summand gives a vanishing
centered normalized sum. This is just the second-moment inequality,
and does not use an i.i.d. CLT with a fixed law. -/
theorem centered_normalized_row_small (sample : IIDSample P ν)
    (F : ℕ→X→ℝ) (hm : ∀ n, Measurable (F n)) (h2 : ∀ n, MemLp (F n) 2 ν)
    (hsmall : Tendsto (fun n ↦ ∫ x,(F n x)^2 ∂ν) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ normalizedScore sample (fun x ↦ F n x-∫ y,F n y ∂ν) n w)
      atTop (fun _ ↦ 0) := by
  let G (n : ℕ) := fun x ↦ F n x-∫ y,F n y ∂ν
  have hG (n : ℕ) : MemLp (G n) 2 ν := (h2 n).sub (memLp_const _)
  have hzero (n : ℕ) : ∫ x,G n x ∂ν=0 := by
    unfold G
    rw [integral_sub ((h2 n).integrable (by norm_num)) (integrable_const _),integral_const]
    simp
  have hB (n : ℕ) : (∫ w,(normalizedScore sample (G n) n w)^2 ∂P)≤∫ x,(F n x)^2 ∂ν := by
    have h : (∫ w,(normalizedScore sample (G n) n w)^2 ∂P)≤∫ x,(G n x)^2 ∂ν := by
      simpa only [Chaining.sumMomentConst_two, NNReal.coe_one, one_mul] using
        Chaining.iid_normalized_moment_le (p := 2) (by decide) sample ((hm n).sub_const _) (hG n)
          (hzero n) n
    refine h.trans ?_
    rw [← variance_of_integral_eq_zero (hG n).aemeasurable (hzero n)]
    exact (variance_sub_const (h2 n).aestronglyMeasurable _).trans_le
      (variance_le_expectation_sq (h2 n).aestronglyMeasurable)
  have hLp (n : ℕ) : MemLp (normalizedScore sample (G n) n) 2 P :=
    (memLp_finsetSum (Finset.range n) (fun i _ ↦ (sample.law i).memLp_comp (hG n))).const_smul (sqrt (n:ℝ))⁻¹
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hlim := ENNReal.continuous_ofReal.continuousAt.tendsto.comp (hsmall.div_const (ε^2))
  simp only [zero_div,ENNReal.ofReal_zero] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  let Z := normalizedScore sample (G n) n
  have hI := (hLp n).integrable_sq
  have hmeas : AEMeasurable (fun w ↦ ENNReal.ofReal ((Z w)^2)) P :=
    ((hLp n).aemeasurable.pow_const 2).ennreal_ofReal
  have hε0 : ENNReal.ofReal (ε^2)≠0 := by simp [not_le_of_gt (sq_pos_of_pos hε)]
  have hεt : ENNReal.ofReal (ε^2)≠∞ := ENNReal.ofReal_ne_top
  have hsub : {w | ε≤dist (Z w) 0}⊆{w | ENNReal.ofReal (ε^2)≤ENNReal.ofReal ((Z w)^2)} := by
    intro w hw
    apply ENNReal.ofReal_le_ofReal
    change ε≤dist (Z w) 0 at hw
    rw [Real.dist_eq,sub_zero] at hw
    simpa [sq_abs] using pow_le_pow_left₀ hε.le hw 2
  refine (measure_mono hsub).trans ((meas_ge_le_lintegral_div hmeas hε0 hεt).trans ?_)
  rw [← ofReal_integral_eq_lintegral_ofReal hI (ae_of_all _ fun w ↦ sq_nonneg _),
    ← ENNReal.ofReal_div_of_pos (sq_pos_of_pos hε)]
  exact ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (hB n) (sq_nonneg ε))

local notation "K" => Metric.closedBall (0:ℝ) 1

theorem unit_ball_distance_pow {s t : K} :
    dist s t^2 ≤ 2*dist s t^(3/2:ℝ) := by
  have hd : dist s t≤2 := by
    have hs : dist (s:ℝ) 0≤1 := s.property
    have ht : dist (t:ℝ) 0≤1 := t.property
    change dist (s:ℝ) (t:ℝ)≤2
    linarith [dist_triangle (s:ℝ) 0 (t:ℝ),dist_comm 0 (t:ℝ)]
  have hd0 : 0≤dist s t := dist_nonneg
  have hs : (dist s t)^(1/2:ℝ)≤2 := by
    rw [← sqrt_eq_rpow]
    apply (sqrt_le_iff).mpr
    exact ⟨by norm_num,by linarith⟩
  calc
    _ = (dist s t)^((3/2:ℝ)+1/2) := by rw [show (3/2:ℝ)+1/2=(2:ℕ) by norm_num,rpow_natCast]
    _ = (dist s t)^(3/2:ℝ)*(dist s t)^(1/2:ℝ) := rpow_add' hd0 (by norm_num)
    _ ≤ _ := (mul_le_mul_of_nonneg_left hs (rpow_nonneg hd0 _)).trans_eq (mul_comm _ _)

theorem critical_uniform_centered (sample : IIDSample P ν) (D : ℕ→ℝ→X→ℝ)
    (hm : ∀ n t, Measurable (D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (h0 : ∀ n x,D n 0 x=0) (hcont : ∀ n x,Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x,D n t x ∂ν))
    {J : ℝ} (hJ : 0<J)
    (hlim : ∀ s t : ℝ, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n s x-D n t x)^2 ∂ν)
      atTop (𝓝 (J*(s-t)^2)))
    (R : ℝ) (hR : 0<R) (M : ℝ≥0)
    (hmod : ∀ᶠ n : ℕ in atTop, ∀ s t : K,
      (n:ℝ)*∫ x,(D n (R*(s:ℝ)) x-D n (R*(t:ℝ)) x)^2 ∂ν ≤ (M:ℝ)*dist s t^(3/2:ℝ))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ t : K, ε≤|(∑ i ∈ Finset.range n,(D n (R*(t:ℝ)) (sample.obs i w) - ∫ x,D n (R*(t:ℝ)) x ∂ν)) -
      (R*(t:ℝ))*(∑ i ∈ Finset.range n,(D n 1 (sample.obs i w)-∫ x,D n 1 x ∂ν))|})
      atTop (𝓝 0) := by
  let F (n : ℕ) (t : K) (x : X) :=
    sqrt (n:ℝ)*(D n (R*(t:ℝ)) x-R*(t:ℝ)*D n 1 x)
  let G (n : ℕ) := Chaining.empiricalProcess sample (F n) n
  have hF (n : ℕ) (t : K) : Measurable (F n t) :=
    ((hm n _).sub ((hm n 1).const_mul _)).const_mul _
  have hF2 (n : ℕ) (t : K) : MemLp (F n t) 2 ν :=
    ((h2 n _).sub ((h2 n 1).const_mul _)).const_mul _
  have hcontG (n : ℕ) (w : Ω) : Continuous (fun t ↦ G n t w) := by
    unfold G Chaining.empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    have hpath (x : X) : Continuous (fun t : K ↦ F n t x) := by
      unfold F
      exact continuous_const.mul (((hcont n x).comp (continuous_const.mul continuous_subtype_val)).sub (continuous_const.mul continuous_subtype_val |>.mul_const _))
    have hmeanF : Continuous (fun t : K ↦ ∫ x,F n t x ∂ν) := by
      have he (t : K) : (∫ x,F n t x ∂ν)=sqrt (n:ℝ)*((∫ x,D n (R*(t:ℝ)) x ∂ν)-
          R*(t:ℝ)*(∫ x,D n 1 x ∂ν)) := by
        unfold F
        rw [integral_const_mul,integral_sub ((h2 n _).integrable (by norm_num))
          (((h2 n 1).integrable (by norm_num)).const_mul _),integral_const_mul]
      simp_rw [he]
      exact continuous_const.mul (((hmean n).comp (continuous_const.mul continuous_subtype_val)).sub
        ((continuous_const.mul continuous_subtype_val).mul_const _))
    exact (hpath (sample.obs i w)).sub hmeanF
  have hD1 : ∀ᶠ n : ℕ in atTop, (n:ℝ)*∫ x,(D n 1 x)^2 ∂ν≤J+1 := by
    have H := hlim 1 0
    simp only [h0,sub_zero,one_pow,mul_one] at H
    exact (H.eventually (Iio_mem_nhds (show J<J+1 by linarith))).mono fun _ h ↦ h.le
  let L : ℝ≥0 := ⟨2*(M:ℝ)+4*R^2*(J+1),by positivity⟩
  have hLip : ∀ᶠ n : ℕ in atTop, ∀ s t : K,
      (∫ x,(F n s x-F n t x)^2 ∂ν)≤(L:ℝ)*dist s t^(3/2:ℝ) := by
    filter_upwards [hmod,hD1] with n hn hD
    intro s t
    let A := fun x ↦ D n (R*(s:ℝ)) x-D n (R*(t:ℝ)) x
    let B := fun x ↦ R*((s:ℝ)-(t:ℝ))*D n 1 x
    have hA : Integrable (fun x ↦ (A x)^2) ν := ((h2 n (R*(s:ℝ))).sub (h2 n (R*(t:ℝ)))).integrable_sq
    have hB : Integrable (fun x ↦ (B x)^2) ν := ((h2 n 1).const_mul (R*((s:ℝ)-(t:ℝ)))).integrable_sq
    have hpt (x : X) : (F n s x-F n t x)^2≤(n:ℝ)*(2*(A x)^2+2*(B x)^2) := by
      have he : F n s x-F n t x=sqrt (n:ℝ)*(A x-B x) := by unfold F A B; ring
      rw [he,mul_pow,sq_sqrt (Nat.cast_nonneg n)]
      exact mul_le_mul_of_nonneg_left (by nlinarith [sq_nonneg (A x+B x)]) (Nat.cast_nonneg n)
    have hi := integral_mono ((hF2 n s).sub (hF2 n t)).integrable_sq
      (((hA.const_mul 2).add (hB.const_mul 2)).const_mul (n:ℝ)) hpt
    have hi' : (∫ x,(F n s x-F n t x)^2 ∂ν)≤
        2*((n:ℝ)*∫ x,(A x)^2 ∂ν)+2*((n:ℝ)*∫ x,(B x)^2 ∂ν) := by
      simp only [Pi.add_apply,Pi.sub_apply] at hi
      rw [integral_const_mul,integral_add (hA.const_mul 2) (hB.const_mul 2),integral_const_mul,integral_const_mul] at hi
      nlinarith only [hi]
    have hBn : (n:ℝ)*∫ x,(B x)^2 ∂ν≤2*R^2*(J+1)*dist s t^(3/2:ℝ) := by
      unfold B
      simp only [mul_pow,integral_const_mul]
      have he : ((s:ℝ)-(t:ℝ))^2=dist s t^2 := by change _=dist (s:ℝ) (t:ℝ)^2; rw [Real.dist_eq,sq_abs]
      rw [he]
      calc
        _ = R^2 * dist s t^2 * ((n:ℝ)*∫ x,D n 1 x^2 ∂ν) := by ring
        _ ≤ R^2*dist s t^2*(J+1) := mul_le_mul_of_nonneg_left hD (by positivity)
        _ ≤ _ := by
          have hpow := unit_ball_distance_pow (s:=s) (t:=t)
          have hf := mul_le_mul_of_nonneg_left hpow (show 0≤R^2*(J+1) by positivity)
          nlinarith only [hf]
    have hAn : (n:ℝ)*∫ x,(A x)^2 ∂ν≤(M:ℝ)*dist s t^(3/2:ℝ) := hn s t
    refine hi'.trans ?_
    calc
      _ ≤ 2*((M:ℝ)*dist s t^(3/2:ℝ))+2*(2*R^2*(J+1)*dist s t^(3/2:ℝ)) :=
        add_le_add (mul_le_mul_of_nonneg_left hAn (by norm_num)) (mul_le_mul_of_nonneg_left hBn (by norm_num))
      _ = _ := by change _=(2*(M:ℝ)+4*R^2*(J+1))*dist s t^(3/2:ℝ); ring
  have hpoint (t : K) : TendstoInMeasure P (fun n ↦ G n t) atTop (fun _ ↦ 0) := by
    apply centered_normalized_row_small sample (fun n ↦ F n t) (fun n ↦ hF n t) (fun n ↦ hF2 n t)
    have H := critical_L2_residual D h2 h0 J hlim (R*(t:ℝ))
    apply H.congr
    intro n
    unfold F
    simp only [mul_pow,sq_sqrt (Nat.cast_nonneg n),integral_const_mul]
  obtain ⟨c,hc,hcov⟩ := Chaining.scalar_unit_cover
  have hG : ∀ᶠ n in atTop, IsAEKolmogorovProcess (G n) P 2 (3/2:ℝ) L :=
    hLip.mono fun n hn ↦ by
      simpa only [Nat.cast_ofNat, Chaining.kolmogorovConst_two, one_mul] using
        Chaining.empiricalProcess_kolmogorov (p := 2) (by decide) sample (F n) (hF n) (hF2 n) L
          (by norm_num) hn n
  have H := Chaining.uniform_small_of_kolmogorov hc hcov (by norm_num) (by norm_num) L hG hcontG hpoint ε hε
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply congrArg P
  ext w
  have he (t : K) : G n t w =
      (∑ i ∈ Finset.range n,(D n (R*(t:ℝ)) (sample.obs i w) - ∫ x,D n (R*(t:ℝ)) x ∂ν)) -
      (R*(t:ℝ))*(∑ i ∈ Finset.range n,(D n 1 (sample.obs i w)-∫ x,D n 1 x ∂ν)) := by
    have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (Nat.cast_pos.mpr hn)
    unfold G Chaining.empiricalProcess normalizedScore F
    simp only [smul_eq_mul,integral_const_mul, integral_sub ((h2 n _).integrable (by norm_num))
      (((h2 n 1).integrable (by norm_num)).const_mul _),Finset.sum_sub_distrib,← Finset.mul_sum]
    field_simp [hs.ne']
    <;> ring
  constructor
  · rintro ⟨t,ht⟩
    exact ⟨t,by simpa only [he t] using ht⟩
  · rintro ⟨t,ht⟩
    exact ⟨t,by rwa [he t]⟩

end Asymptotics.Cusp
end
