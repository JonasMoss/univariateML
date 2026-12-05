module

public import Asymptotics.Families.GB2UniformMode
public import Asymptotics.Families.GB2SmallPower
public import Asymptotics.Families.GB2GammaCompletion
import all Asymptotics.Families.BurrSeamConfine
import all UnivariateML.Family.GBTGB2
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GB2GammaTruth
noncomputable section
open GB2

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def gap {p₀ : TrGamma.Parameter} (s : IIDSample P (TrGamma.law p₀)) (p : TrGamma.Parameter) (n : ℕ) (w : Ω) (q : Parameter) :=
  empiricalMean s (fun y ↦ TrGamma.logDensity y p) n w-empiricalMean s (fun y ↦ GB2.logDensity y q) n w

theorem clip_power_integrable {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) {R : ℝ} (hR : 0≤R) (j : ℕ) :
    Integrable (fun y ↦ (clip R y)^j) (TrGamma.law p) := by
  apply (TrGamma.power_integrable hp j).abs.mono'
    ((clip_continuous R).pow j).aestronglyMeasurable
  exact ae_of_all _ fun y ↦ by
    change |(clip R y)^j|≤|y^j|
    rw [abs_pow,abs_pow]
    exact pow_le_pow_left₀ (abs_nonneg _) (clip_abs_le hR y) _

theorem clip_power_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (j : ℕ) :
    Tendsto (fun n : ℕ ↦ ∫ y,(clip n y)^j ∂TrGamma.law p) atTop (𝓝 (∫ y : ℝ,y^j ∂TrGamma.law p)) := by
  apply tendsto_integral_of_dominated_convergence (fun y : ℝ ↦ |y^j|)
  · intro n
    exact ((clip_continuous n).pow j).aestronglyMeasurable
  · exact (TrGamma.power_integrable hp j).abs
  · intro n
    exact ae_of_all _ fun y ↦ by
      simp only [Real.norm_eq_abs,abs_pow]
      exact pow_le_pow_left₀ (abs_nonneg _) (clip_abs_le (Nat.cast_nonneg n) y) _
  · exact ae_of_all _ fun y ↦ by
      apply tendsto_const_nhds.congr'
      obtain ⟨N,hN⟩ := exists_nat_ge |y|
      filter_upwards [eventually_ge_atTop N] with n hn
      rw [clip_eq (hN.trans (by exact_mod_cast hn))]

def clipVariance (p : TrGamma.Parameter) (R : ℝ) :=
  (∫ y,(clip R y)^2 ∂TrGamma.law p)-(∫ y,clip R y ∂TrGamma.law p)^2

theorem clipVariance_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    Tendsto (fun n : ℕ ↦ clipVariance p n) atTop (𝓝 (TrGamma.varY p)) := by
  rw [TrGamma.varY_eq hp]
  have h1 : Tendsto (fun n : ℕ ↦ ∫ y,clip n y ∂TrGamma.law p) atTop (𝓝 (TrGamma.meanY p)) := by
    simpa [TrGamma.meanY] using clip_power_limit hp 1
  exact (clip_power_limit hp 2).sub (h1.pow 2)


theorem empClipVariance_event [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {R v : ℝ} (hR : 0≤R) (hv : v<clipVariance p R) :
    ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ v≤empClipVariance s R n w := by
  let G (n : ℕ) := {w | 0<n ∧ v≤empClipVariance s R n w}
  refine ⟨G,?_,fun n w hw ↦ hw⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · have h1 : AEMeasurable (empClipMean s R n) P := by
        unfold empClipMean empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (clip_continuous R).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      have h2 : AEMeasurable (empiricalMean s (fun y ↦ (clip R y)^2) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          ((clip_continuous R).pow 2).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      simpa [G,hn,empClipVariance] using nullMeasurableSet_le (aemeasurable_const (b:=v)) (h2.sub (h1.pow_const 2))
    · simp [G,hn]
  · have h1 : Integrable (clip R) (TrGamma.law p) := by simpa using clip_power_integrable hp hR 1
    filter_upwards [s.empiricalMean_tendsto_ae (clip_continuous R).measurable h1,
      s.empiricalMean_tendsto_ae ((clip_continuous R).pow 2).measurable (clip_power_integrable hp hR 2)] with w h1 h2
    have ht : Tendsto (fun n ↦ empClipVariance s R n w) atTop (𝓝 (clipVariance p R)) :=
      h2.sub (h1.pow 2)
    filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually_const_lt hv] with n hn hv'
    exact ⟨hn,hv'.le⟩

theorem excludes_small_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ ε>0,∃ δ>0,Excludes P (gap s p) {q∈domain | q 0≤ε} δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  let V := TrGamma.varY p
  have hV : 0<V := TrGamma.varY_pos hp
  let l := ∫ y,TrGamma.logDensity y p ∂TrGamma.law p
  let d := l-normalValue V
  have hd : 0<d := sub_pos.mpr (TrGamma.normalValue_lt_truth hp)
  let v₀ := V*exp (-d)
  have hv₀ : 0<v₀ := mul_pos hV (exp_pos _)
  have hv₀V : v₀<V := by
    dsimp [v₀]
    exact mul_lt_of_lt_one_right hV (exp_lt_one_iff.mpr (neg_neg_of_pos hd))
  let v₁ := (v₀+V)/2
  have hv₁ : 0<v₁ := by dsimp [v₁]; positivity
  have hv₁V : v₁<V := by dsimp [v₁]; linarith
  have hv₀₁ : v₀<v₁ := by dsimp [v₁]; linarith
  have hgap : normalValue v₀<l := by
    have he : normalValue v₀=normalValue V+d/2 := by
      unfold normalValue TrGamma.normalValue v₀
      rw [log_mul hV.ne' (exp_ne_zero _),log_exp]
      ring
    rw [he]
    unfold d
    linarith
  obtain ⟨N,hN⟩ := eventually_atTop.mp ((clipVariance_limit hp).eventually_const_lt hv₁V)
  let R : ℝ := (max 1 N:ℕ)
  have hR : 0<R := by
    unfold R
    exact_mod_cast (zero_lt_one.trans_le (le_max_left 1 N))
  have hVR : v₁<clipVariance p R := hN _ (le_max_right _ _)
  obtain ⟨G,hG,hg⟩ := empClipVariance_event hp s hR.le hVR
  let ε := log (v₁/v₀)/(2*R)
  have hε : 0<ε := div_pos (log_pos ((lt_div_iff₀ hv₀).mpr (by simpa using hv₀₁))) (by positivity)
  refine ⟨ε,hε,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ TrGamma.logDensity y p) (g:=fun _ ↦ normalValue v₀)
    (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
    measurable_const (integrable_const _) (by simpa using hgap) G hG
  intro n w hw q hq
  obtain ⟨hn,hVn⟩ := hg n w hw
  have he : exp (-q 0*(2*R))≥v₀/v₁ := by
    have h := mul_le_mul_of_nonneg_right hq.2 (show 0≤2*R by positivity)
    have hE : ε*(2*R)=log (v₁/v₀) := by unfold ε; field_simp
    rw [hE] at h
    -- The exponential is decreasing after the sign change.
    calc
      v₀/v₁ = exp (-(log (v₁/v₀))) := by rw [exp_neg,exp_log (div_pos hv₁ hv₀),inv_div]
      _ ≤ _ := exp_le_exp.mpr (by linarith)
  have hv : v₀≤exp (-q 0*(2*R))*empClipVariance s R n w := by
    calc
      v₀ = (v₀/v₁)*v₁ := by field_simp
      _ ≤ _ := mul_le_mul he hVn hv₁.le (exp_pos _).le
  have h := mean_logDensity_le_normalValue s hn w hq.1 hR.le hv₀ hv
  have hc : empiricalMean s (fun _ ↦ normalValue v₀) n w=normalValue v₀ := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn (normalValue v₀) 0 (fun _ ↦ 0)
  rw [hc]
  unfold gap
  linarith


/-- On a bounded-power collar away from zero, the smaller beta shape is
uniformly bounded on competitive superlevels. This removes the
simultaneous two-shapes-to-infinity escape. -/
theorem min_shape_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {a₀ A : ℝ} (ha : 0<a₀) (hA : 0<A) (c : ℝ) :
    ∃ M>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,w∈G n → 0<n ∧ ∀ q∈domain,
        a₀≤q 0 → q 0≤A → c≤empiricalMean s (fun y ↦ logDensity y q) n w →
        min (q 1) (q 2)≤M := by
  let := TrGamma.law_isProbabilityMeasure hp
  let v₀ := TrGamma.varY p/2
  have hv₀ : 0<v₀ := half_pos (TrGamma.varY_pos hp)
  have hv : v₀<TrGamma.varY p := by unfold v₀; linarith [TrGamma.varY_pos hp]
  obtain ⟨N,hN⟩ := eventually_atTop.mp ((clipVariance_limit hp).eventually_const_lt hv)
  let R : ℝ := (max 1 N:ℕ)
  have hR : 0<R := by unfold R; exact_mod_cast (zero_lt_one.trans_le (le_max_left 1 N))
  have hVR : v₀<clipVariance p R := hN _ (le_max_right _ _)
  obtain ⟨G,hG,hg⟩ := empClipVariance_event hp s hR.le hVR
  let v := exp (-A*(2*R))*v₀
  have hv' : 0<v := mul_pos (exp_pos _) hv₀
  have hlog : Tendsto (fun x : ℝ ↦ log x/x) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (hlog.eventually (Iio_mem_nhds (half_pos hv')))
  let B := max 1 (max B₀ (4*(|c|+|log (2*Real.pi)|+1)/v))
  have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
  let M := 2*B/a₀^2
  have hM : 0<M := by unfold M; positivity
  refine ⟨M,hM,G,hG,?_⟩
  intro n w hw
  obtain ⟨hn,hVn⟩ := hg n w hw
  refine ⟨hn,fun q hq hqa hqA hc ↦ ?_⟩
  have hExp : exp (-A*(2*R))≤exp (-q 0*(2*R)) := exp_le_exp.mpr (by
    nlinarith only [mul_le_mul_of_nonneg_right hqA (show 0≤2*R by positivity)])
  have hV : v≤exp (-q 0*(2*R))*empClipVariance s R n w :=
    mul_le_mul hExp hVn hv₀.le (exp_pos _).le
  have hmean := mean_logDensity_le_profile s hn w hq hR.le hv' hV
  let prec := precision (q 0) (q 1) (q 2)
  have hprec : 0<prec := precision_pos hq.1 hq.2.1 hq.2.2.1
  have hb : prec≤B := by
    by_contra! hh
    have hf : log prec/prec<v/2 := hB₀ _ ((le_max_left _ _).trans ((le_max_right _ _).trans hh.le))
    have hf' := (div_lt_iff₀ hprec).mp hf
    have hB' : 4*(|c|+|log (2*Real.pi)|+1)≤prec*v :=
      (div_le_iff₀ hv').mp ((le_max_right _ _).trans ((le_max_right _ _).trans hh.le))
    change empiricalMean s (fun y ↦ logDensity y q) n w≤
      log prec/2-log (2*Real.pi)/2-prec*v/2 at hmean
    nlinarith only [hc,hmean,hf',hB',le_abs_self c,neg_abs_le c,
      le_abs_self (log (2*Real.pi)),neg_abs_le (log (2*Real.pi))]
  have hshape : min (q 1) (q 2)/2≤q 1*q 2/(q 1+q 2) := by
    apply (le_div_iff₀ (add_pos hq.2.1 hq.2.2.1)).mpr
    rcases le_total (q 1) (q 2) with h|h
    · rw [min_eq_left h]
      nlinarith only [mul_le_mul_of_nonneg_left h hq.2.1.le]
    · rw [min_eq_right h]
      nlinarith only [mul_le_mul_of_nonneg_left h hq.2.2.1.le]
  have hmin : 0<min (q 1) (q 2) := lt_min hq.2.1 hq.2.2.1
  have hsq := pow_le_pow_left₀ ha.le hqa 2
  have hl : a₀^2*(min (q 1) (q 2)/2)≤prec := by
    calc
      _ ≤ (q 0)^2*(min (q 1) (q 2)/2) := mul_le_mul_of_nonneg_right hsq (by positivity)
      _ ≤ (q 0)^2*(q 1*q 2/(q 1+q 2)) := mul_le_mul_of_nonneg_left hshape (sq_nonneg _)
      _ = prec := by unfold prec precision; ring
  apply (le_div_iff₀ (sq_pos_of_pos ha)).mpr
  nlinarith only [hl,hb]


theorem interval_positive {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) {a b : ℝ} (hab : a<b) :
    0<TrGamma.law p (Ioo a b) := by
  by_contra! h
  have hz : TrGamma.law p (Ioo a b)=0 := le_antisymm h bot_le
  have hvol := TrGamma.law_volume_ac hp hz
  rw [Real.volume_Ioo] at hvol
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hvol

theorem empirical_mode_bound {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) (c : ℝ) :
    ∃ B M : ℝ, ∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈domain,
        c≤empiricalMean sample (fun y ↦ logDensity y q) n w →
        exp c≤exp (logDensity (logMode q) q) ∧
        exp (logDensity (logMode q) q)≤B ∧ |logMode q|≤M := by
  let := TrGamma.law_isProbabilityMeasure hp
  have hPos (a b : ℝ) (hab : a<b) : 0<TrGamma.law p (Ioo a b) := interval_positive hp hab
  obtain ⟨η₁,hη₁,hG₁⟩ := BurrSeamConfine.window_event sample hPos
    (show (-2:ℝ)< -1 by norm_num)
  obtain ⟨η₂,hη₂,hG₂⟩ := BurrSeamConfine.window_event sample hPos
    (show (1:ℝ)<2 by norm_num)
  let G (n : ℕ) := BurrSeamConfine.windowEvent sample (-2) (-1) η₁ n ∩
    BurrSeamConfine.windowEvent sample 1 2 η₂ n
  obtain ⟨B,M,hB⟩ := uniform_mode_bound (c:=c) (lt_min hη₁ hη₂)
  refine ⟨B,M,G,BurrSeamConfine.intersect_event hG₁ hG₂,?_⟩
  intro n w hw
  refine ⟨hw.1.1, fun q hq hc ↦ ?_⟩
  let y (i : Fin n) := sample.obs i.val w
  apply hB y hw.1.1 q hq
  · intro m
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ |sample.obs i w-m|) n]
    have h := BurrSeamConfine.mean_abs_lower sample hw.1 hw.2 m
    simpa [empiricalMean,smul_eq_mul,div_eq_inv_mul] using h
  · rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ logDensity (sample.obs i w) q) n]
    simpa [empiricalMean,smul_eq_mul,div_eq_inv_mul] using hc


theorem large_power_rates_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) (c : ℝ) :
    ∃ A M : ℝ, 0<A ∧ 0<M ∧ ∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈domain,
        c≤empiricalMean s (fun y ↦ logDensity y q) n w →
        A≤q 0 → q 0*q 1<M ∧ q 0*q 2<M := by
  let := TrGamma.law_isProbabilityMeasure hp
  obtain ⟨B,M₀,G₀,hG₀,hB⟩ := empirical_mode_bound hp s c
  let M₁ := max M₀ 0
  let B₁ := max B 1
  have hB₁ : 0<B₁ := zero_lt_one.trans_le (le_max_right _ _)
  have hPos (a b : ℝ) (hab : a<b) : 0<TrGamma.law p (Ioo a b) := interval_positive hp hab
  obtain ⟨η₁,hη₁,hG₁⟩ := BurrSeamConfine.window_event s hPos
    (show -M₁-4< -M₁-3 by linarith)
  obtain ⟨η₂,hη₂,hG₂⟩ := BurrSeamConfine.window_event s hPos
    (show M₁+3<M₁+4 by linarith)
  let η := min η₁ η₂
  have hη : 0<η := lt_min hη₁ hη₂
  let K := (|log B₁-c|+1)/η
  have hK : 0<K := div_pos (by positivity) hη
  let M := 4*K
  let A := max 1 (max (log 2) (log (M/exp c)))
  have hM : 0<M := by dsimp [M]; positivity
  have hA : 0<A := zero_lt_one.trans_le (le_max_left _ _)
  let G (n : ℕ) := G₀ n ∩
    (BurrSeamConfine.windowEvent s (-M₁-4) (-M₁-3) η₁ n ∩
      BurrSeamConfine.windowEvent s (M₁+3) (M₁+4) η₂ n)
  refine ⟨A,M,hA,hM,G,BurrSeamConfine.intersect_event hG₀
    (BurrSeamConfine.intersect_event hG₁ hG₂),?_⟩
  intro n w hw
  have hn := (hB n w hw.1).1
  refine ⟨hn,fun q hq hc hqa ↦ ?_⟩
  obtain ⟨hpk,hpkB,hm⟩ := (hB n w hw.1).2 q hq hc
  have hmode (y : ℝ) : logDensity y q≤logDensity (logMode q) q :=
    UnivariateML.GBTGB2.mode_max _ hq.1 hq.2.1 hq.2.2.1 _
  have hm' : |logMode q|≤M₁ := hm.trans (le_max_left _ _)
  have hpeak : logDensity (logMode q) q≤log B₁ := by
    rw [← log_exp (logDensity (logMode q) q)]
    exact log_le_log (exp_pos _) (hpkB.trans (le_max_left _ _))
  have hP : exp c≤q 0*q 1 := by
    have h := exp_le_exp.mpr (logDensity_le_tail_rates hq (logMode q)).1
    rw [exp_log (mul_pos hq.1 hq.2.1)] at h
    exact hpk.trans h
  have hQ : exp c≤q 0*q 2 := by
    have h := exp_le_exp.mpr (logDensity_le_tail_rates hq (logMode q)).2
    rw [exp_log (mul_pos hq.1 hq.2.2.1)] at h
    exact hpk.trans h
  have hE : 2≤exp (q 0) := by
    rw [← exp_log (by norm_num : (0:ℝ)<2)]
    exact exp_le_exp.mpr ((le_max_left _ _).trans ((le_max_right _ _).trans hqa))
  have hEM : M/exp c≤exp (q 0) := by
    rw [← exp_log (div_pos hM (exp_pos c))]
    exact exp_le_exp.mpr ((le_max_right _ _).trans ((le_max_right _ _).trans hqa))
  have hPE : M≤q 0*q 1*exp (q 0) := by
    calc
      _ = exp c*(M/exp c) := by field_simp
      _ ≤ _ := mul_le_mul hP hEM (div_pos hM (exp_pos c)).le (mul_pos hq.1 hq.2.1).le
  have hQE : M≤q 0*q 2*exp (q 0) := by
    calc
      _ = exp c*(M/exp c) := by field_simp
      _ ≤ _ := mul_le_mul hQ hEM (div_pos hM (exp_pos c)).le (mul_pos hq.1 hq.2.2.1).le
  have hgap : log B₁-K*η<c := by
    have he : K*η=|log B₁-c|+1 := by unfold K; field_simp
    rw [he]
    linarith [le_abs_self (log B₁-c)]
  constructor
  · by_contra! hrate
    have hder := left_slope hq hE hQE hrate
    have henvelope (y : ℝ) : logDensity y q≤
        log B₁-K*BurrSeamConfine.window (-M₁-4) (-M₁-3) y := by
      by_cases hy : y∈Ioo (-M₁-4) (-M₁-3)
      · rw [BurrSeamConfine.window,indicator_of_mem hy,mul_one]
        have hy' : y≤logMode q-2 := by
          linarith [hy.2,(abs_le.mp hm').1]
        exact (left_log_upper hq hK.le hder hy').trans (sub_le_sub_right hpeak K)
      · rw [BurrSeamConfine.window,indicator_of_notMem hy,mul_zero,sub_zero]
        exact (hmode _).trans hpeak
    have he := BurrSeamConfine.mean_le s (n:=n) (w:=w) henvelope
    rw [BurrSeamConfine.mean_affine s hn] at he
    have hwin : η≤empiricalMean s (BurrSeamConfine.window (-M₁-4) (-M₁-3)) n w :=
      (min_le_left _ _).trans hw.2.1.2
    linarith only [hc,he,hgap,mul_le_mul_of_nonneg_left hwin hK.le]
  · by_contra! hrate
    have hder := right_slope hq hE hPE hrate
    have henvelope (y : ℝ) : logDensity y q≤
        log B₁-K*BurrSeamConfine.window (M₁+3) (M₁+4) y := by
      by_cases hy : y∈Ioo (M₁+3) (M₁+4)
      · rw [BurrSeamConfine.window,indicator_of_mem hy,mul_one]
        have hy' : logMode q+2≤y := by
          linarith [hy.1,(abs_le.mp hm').2]
        exact (right_log_upper hq hK.le hder hy').trans (sub_le_sub_right hpeak K)
      · rw [BurrSeamConfine.window,indicator_of_notMem hy,mul_zero,sub_zero]
        exact (hmode _).trans hpeak
    have he := BurrSeamConfine.mean_le s (n:=n) (w:=w) henvelope
    rw [BurrSeamConfine.mean_affine s hn] at he
    have hwin : η≤empiricalMean s (BurrSeamConfine.window (M₁+3) (M₁+4)) n w :=
      (min_le_right _ _).trans hw.2.2.2
    linarith only [hc,he,hgap,mul_le_mul_of_nonneg_left hwin hK.le]

theorem excludes_mixed_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ A>0,∃ M>0,∃ δ>0,Excludes P (gap s p)
      {q∈domain | A≤q 0 ∧ (M≤q 0*q 1 ∨ M≤q 0*q 2)} δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  let c := (∫ y,TrGamma.logDensity y p ∂TrGamma.law p)-1
  obtain ⟨A,M,hA,hM,G,hG,hbound⟩ := large_power_rates_event hp s c
  refine ⟨A,hA,M,hM,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ TrGamma.logDensity y p) (g:=fun _ ↦ c)
    (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
    measurable_const (integrable_const _) (by simp [c]) G hG
  intro n w hw q hq
  obtain ⟨hn,h⟩ := hbound n w hw
  have hb : empiricalMean s (fun y ↦ logDensity y q) n w<c := by
    by_contra! hc
    obtain ⟨h1,h2⟩ := h q hq.1 hc hq.2.1
    rcases hq.2.2 with he|he
    · exact h1.not_ge he
    · exact h2.not_ge he
  have hc : empiricalMean s (fun _ ↦ c) n w=c := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn c 0 (fun _ ↦ 0)
  rw [hc]
  unfold gap
  linarith


theorem excludes_small_tail_rates {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ c>0,∃ δ>0,Excludes P (gap s p) {q∈GB2.domain | q 0*q 1≤c ∨ q 0*q 2≤c} δ := by
  let := TrGamma.law_isProbabilityMeasure hp
  let l := ∫ y,TrGamma.logDensity y p ∂TrGamma.law p
  let c := exp (l-1)
  refine ⟨c,exp_pos _,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ TrGamma.logDensity y p) (g:=fun _ ↦ l-1)
    (TrGamma.measurable_logDensity p) (TrGamma.integrable_logDensity_truth hp)
    measurable_const (integrable_const _) (by simp [l]) (fun n ↦ {w | 0<n})
    (by apply tendsto_const_nhds.congr'; filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn; simp [hn])
  intro n w hw q hq
  have hb (y : ℝ) : GB2.logDensity y q≤l-1 := by
    have h := GB2.logDensity_le_tail_rates hq.1 y
    rcases hq.2 with h1|h2
    · exact h.1.trans (by simpa [c] using log_le_log (mul_pos hq.1.1 hq.1.2.1) h1)
    · exact h.2.trans (by simpa [c] using log_le_log (mul_pos hq.1.1 hq.1.2.2.1) h2)
  unfold gap
  linarith only [BurrSeamConfine.mean_le s (n:=n) (w:=w) hb]

end
end Asymptotics.GB2GammaTruth
end
