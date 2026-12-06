module

public import Asymptotics.Families.BurrModel
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.NormNum

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Burr

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Chart}

@[expose] noncomputable def window (a b : ℝ) : ℝ → ℝ :=
  (Ioo a b).indicator (fun _ ↦ 1)

theorem window_measurable (a b : ℝ) : Measurable (window a b) :=
  measurable_const.indicator measurableSet_Ioo

theorem window_positive {a b : ℝ} (hp : p ∈ domain) (hab : a < b) :
    0 < ∫ y, window a b y ∂law p := by
  let := law_probability hp
  unfold window
  change 0 < ∫ y, (Ioo a b).indicator (1 : ℝ → ℝ) y ∂law p
  rw [integral_indicator_one measurableSet_Ioo,Measure.real]
  exact ENNReal.toReal_pos (law_interval_pos p hab).ne' (measure_ne_top _ _)

@[expose] def windowEvent (s : IIDSample P (law p)) (a b η : ℝ) (n : ℕ) : Set Ω :=
  {w | 0 < n ∧ η ≤ empiricalMean s (window a b) n w}

theorem window_event (s : IIDSample P (law p)) (hp : p ∈ domain) {a b : ℝ} (hab : a < b) :
    ∃ η > 0, Tendsto (fun n ↦ P (windowEvent s a b η n)ᶜ) atTop (𝓝 0) := by
  let := law_probability hp
  let η := (∫ y, window a b y ∂law p)/2
  have hη : 0 < η := half_pos (window_positive hp hab)
  refine ⟨η,hη,?_⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0 < n
    · have hm : AEMeasurable (empiricalMean s (window a b) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (window_measurable a b).comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      simpa [windowEvent,hn] using nullMeasurableSet_le aemeasurable_const hm
    · simp [windowEvent,hn]
  · have hi : Integrable (window a b) (law p) := (integrable_const _).indicator measurableSet_Ioo
    filter_upwards [s.empiricalMean_tendsto_ae (window_measurable a b) hi] with w hw
    have hh : η < ∫ y, window a b y ∂law p := by unfold η; linarith [window_positive hp hab]
    filter_upwards [hw.eventually_const_lt hh,eventually_gt_atTop (0:ℕ)] with n hn₁ hn₂
    exact ⟨hn₂,hn₁.le⟩

theorem intersect_event {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter];exact measure_union_le _ _

private theorem mean_le (s : IIDSample P (law p)) {n : ℕ} {w : Ω} {f g : ℝ → ℝ}
    (h : ∀ y, f y ≤ g y) :
    empiricalMean s f n w ≤ empiricalMean s g n w :=
  mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ h (s.obs i w)) (by positivity)

private theorem mean_affine (s : IIDSample P (law p)) {n : ℕ} {w : Ω}
    (hn : 0 < n) (a b : ℝ) (f : ℝ → ℝ) :
    empiricalMean s (fun y ↦ a-b*f y) n w = a-b*empiricalMean s f n w := by
  unfold empiricalMean
  simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul,Finset.mul_sum]
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp only [← Finset.mul_sum]
  field_simp

private theorem mean_mul (s : IIDSample P (law p)) (n : ℕ) (w : Ω)
    (a : ℝ) (f : ℝ → ℝ) :
    empiricalMean s (fun y ↦ a*f y) n w = a*empiricalMean s f n w := by
  unfold empiricalMean
  simp only [smul_eq_mul,← Finset.mul_sum]
  ring

/-- Two separated windows control the absolute-deviation mean uniformly
over every possible location. -/
theorem mean_abs_lower (s : IIDSample P (law p)) {n : ℕ} {w : Ω} {η₁ η₂ : ℝ}
    (h₁ : w ∈ windowEvent s (-2) (-1) η₁ n)
    (h₂ : w ∈ windowEvent s 1 2 η₂ n) (m : ℝ) :
    min η₁ η₂ * (1+|m|) ≤ empiricalMean s (fun y ↦ |y-m|) n w := by
  by_cases hm : 0 ≤ m
  · have hb (y : ℝ) : (1+|m|)*window (-2) (-1) y ≤ |y-m| := by
      by_cases hy : y ∈ Ioo (-2:ℝ) (-1)
      · rw [window,indicator_of_mem hy, mul_one,abs_of_nonneg hm,abs_of_neg (by linarith [hy.2])]
        linarith [hy.2]
      · simp [window,indicator_of_notMem hy,abs_nonneg]
    have h := mean_le s hb (n := n) (w := w)
    rw [mean_mul] at h
    have he := mul_le_mul_of_nonneg_left ((min_le_left η₁ η₂).trans h₁.2)
      (by positivity : 0 ≤ 1+|m|)
    linarith
  · have hb (y : ℝ) : (1+|m|)*window 1 2 y ≤ |y-m| := by
      by_cases hy : y ∈ Ioo (1:ℝ) 2
      · rw [window,indicator_of_mem hy,mul_one,abs_of_neg (lt_of_not_ge hm),
          abs_of_nonneg (by linarith [hy.1])]
        linarith [hy.1]
      · simp [window,indicator_of_notMem hy,abs_nonneg]
    have h := mean_le s hb (n := n) (w := w)
    rw [mean_mul] at h
    have he := mul_le_mul_of_nonneg_left ((min_le_right η₁ η₂).trans h₂.2)
      (by positivity : 0 ≤ 1+|m|)
    linarith

private theorem excludes_of_threshold (s : IIDSample P (law p)) (hp : p ∈ domain)
    {S : Set Chart} {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hn : ∀ n w, w ∈ G n → 0 < n)
    {M : ℝ} (hM : M < ∫ y, logDensity y p ∂law p)
    (hb : ∀ n w, w ∈ G n → ∀ q ∈ S, empiricalMean s (fun y ↦ logDensity y q) n w ≤ M) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) S δ := by
  let := law_probability hp
  apply excludes_of_mean_bound s (t := fun y ↦ logDensity y p) (g := fun _ ↦ M)
    (measurable_logDensity p) (integrable_logDensity hp hp) measurable_const (integrable_const _)
    (by simpa [Measure.real] using hM) G hG
  intro n w hw q hq
  have he : empiricalMean s (fun _ ↦ M) n w = M := by
    have h := mean_affine s (w := w) (hn n w hw) M 0 (fun _ ↦ 0)
    simpa using h
  rw [he,meanGap]
  linarith [hb n w hw q hq]

/-- Bounded first-shape region: every sufficiently competitive point
lies in a deterministic compact set, including the small-k Pareto escape. -/
theorem confines_low_shape (s : IIDSample P (law p)) (hp : p ∈ domain) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) ({q ∈ domain | q.1 ≤ 2} \ K) δ := by
  let M := (∫ y, logDensity y p ∂law p)-1
  obtain ⟨η₁,hη₁,hE₁⟩ := window_event s hp (show (-2:ℝ)< -1 by norm_num)
  obtain ⟨η₂,hη₂,hE₂⟩ := window_event s hp (show (1:ℝ)<2 by norm_num)
  let η := min η₁ η₂
  have hη : 0 < η := lt_min hη₁ hη₂
  let a₀ := exp M
  have ha₀ : 0 < a₀ := exp_pos _
  let C₀ := exp (M+1)
  have hC₀ : 0 < C₀ := exp_pos _
  let A := max 1 ((-1-log (η/4)-M)/(η/4))
  have hA : 0 < A := lt_of_lt_of_le zero_lt_one (le_max_left _ _)
  let B := max 1 ((log A-M)/(a₀*η/2))
  have hB : 0 < B := lt_of_lt_of_le zero_lt_one (le_max_left _ _)
  obtain ⟨η₃,hη₃,hE₃⟩ := window_event s hp (show -B-2 < -B-1 by linarith)
  let C := max 1 ((log A-M)/η₃)
  have hC : 0 < C := lt_of_lt_of_le zero_lt_one (le_max_left _ _)
  let K : Set Chart := Icc (a₀/C) 2 ×ˢ (Icc C₀ C ×ˢ Icc (-B) B)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,?_⟩
  · intro q hq
    exact ⟨(div_pos ha₀ hC).trans_le hq.1.1,hC₀.trans_le hq.2.1.1,mem_univ _⟩
  let G (n : ℕ) := (windowEvent s (-2) (-1) η₁ n ∩ windowEvent s 1 2 η₂ n) ∩
    windowEvent s (-B-2) (-B-1) η₃ n
  have hG := intersect_event (intersect_event hE₁ hE₂) hE₃
  apply excludes_of_threshold s hp (G := G) hG (fun n w hw ↦ hw.2.1)
    (show M < ∫ y, logDensity y p ∂law p by unfold M;linarith)
  intro n w hw q hq
  by_contra! hc
  apply hq.2
  have hqd : q ∈ domain := hq.1.1
  have hk : 0 < q.1 := hqd.1
  have hcp : 0 < q.2.1 := hqd.2.1
  have hk₂ : q.1 ≤ 2 := hq.1.2
  let a := q.1*q.2.1
  have ha : 0 < a := mul_pos hk hcp
  have hn : 0 < n := hw.2.1
  have hbase : empiricalMean s (fun y ↦ logDensity y q) n w ≤ log a -
      min q.2.1 a * empiricalMean s (fun y ↦ |y-q.2.2|) n w := by
    have h := mean_le s (fun y ↦ logDensity_penalty y hqd) (n := n) (w := w)
    rwa [mean_affine s hn] at h
  have hdist := mean_abs_lower s hw.1.1 hw.1.2 q.2.2
  have hmin : a/2 ≤ min q.2.1 a := by
    apply le_min
    · dsimp [a]; nlinarith [mul_le_mul_of_nonneg_right hk₂ hcp.le]
    · linarith
  have hpen := mul_le_mul hmin hdist (by positivity : 0 ≤ η*(1+|q.2.2|))
    (lt_min hcp ha).le
  have main : M ≤ log a - (a/2)*(η*(1+|q.2.2|)) := by linarith
  have hl : M ≤ log a := by
    have h : 0 ≤ (a/2)*(η*(1+|q.2.2|)) := by positivity
    linarith
  have halow : a₀ ≤ a := by rw [← exp_log ha];exact exp_le_exp.mpr hl
  have hlinear := log_le_sub_one_of_pos (mul_pos (show 0 < η/4 by positivity) ha)
  rw [log_mul (by positivity : η/4 ≠ 0) ha.ne'] at hlinear
  have hup : a ≤ A := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (show 0 < η/4 by positivity)).mpr
    nlinarith only [main,hlinear,mul_nonneg (mul_nonneg ha.le hη.le) (abs_nonneg q.2.2)]
  have hlog := log_le_log ha hup
  have hmb : |q.2.2| ≤ B := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (show 0 < a₀*η/2 by positivity)).mpr
    have hh := mul_le_mul_of_nonneg_right halow (show 0 ≤ η*|q.2.2| by positivity)
    nlinarith only [main,hlog,hh,mul_nonneg ha.le hη.le]
  have hcb : C₀ ≤ q.2.1 := by
    have h := mean_le s (fun y ↦ logDensity_upper y hqd) (n := n) (w := w)
    have he : empiricalMean s (fun _ ↦ log q.2.1-1) n w = log q.2.1-1 := by
      have hh := mean_affine s (w := w) hn (log q.2.1-1) 0 (fun _ ↦ 0)
      simpa using hh
    rw [he] at h
    unfold C₀
    rw [← exp_log hcp]
    exact exp_le_exp.mpr (by linarith)
  have hleft (y : ℝ) : logDensity y q ≤ log a - q.2.1*window (-B-2) (-B-1) y := by
    have hsp (t : ℝ) : 0 ≤ UnivariateML.BurrHeld.softplus t := (softplus_bound t).1
    have hge (t : ℝ) : t ≤ UnivariateML.BurrHeld.softplus t := by
      have h := hsp (-t)
      rw [softplus_shift] at h
      linarith
    unfold logDensity
    rw [← log_mul hk.ne' hcp.ne']
    by_cases hy : y ∈ Ioo (-B-2) (-B-1)
    · rw [window,indicator_of_mem hy,mul_one]
      have hz : z y q ≤ -q.2.1 := by
        unfold z
        nlinarith [mul_le_mul_of_nonneg_left (show y-q.2.2 ≤ -1 by
          linarith [hy.2,(abs_le.mp hmb).1]) hcp.le]
      have h := hsp (z y q)
      nlinarith only [hz,h,mul_nonneg hk.le h]
    · rw [window,indicator_of_notMem hy,mul_zero,sub_zero]
      have h := hge (z y q)
      have h' := hsp (z y q)
      nlinarith only [h,h',mul_nonneg hk.le h']
  have h := mean_le s hleft (n := n) (w := w)
  rw [mean_affine s hn] at h
  have hfreq : η₃ ≤ empiricalMean s (window (-B-2) (-B-1)) n w := hw.2.2
  have hcu : q.2.1 ≤ C := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ hη₃).mpr
    nlinarith only [h,hlog,hc,mul_le_mul_of_nonneg_left hfreq hcp.le]
  refine ⟨⟨?_,hk₂⟩,⟨hcb,hcu⟩,abs_le.mp hmb⟩
  apply (div_le_iff₀ hC).mpr
  exact halow.trans (mul_le_mul_of_nonneg_left hcu hk.le)

/-- The stable shifted location is the finite coordinate at the Weibull
face. -/
@[expose] noncomputable def shiftedLocation (q : Chart) : ℝ :=
  q.2.2-log q.1/q.2.1

theorem shiftedLocation_eq {q : Chart} (hq : q ∈ domain) (y : ℝ) :
    z y q + log q.1 = q.2.1*(y-shiftedLocation q) := by
  have hc : 0 < q.2.1 := hq.2.1
  unfold z shiftedLocation
  field_simp
  ring

/-- Large shape: confine both remaining coordinates in the stable chart
before excluding the Weibull face itself. -/
theorem confines_shifted (s : IIDSample P (law p)) (hp : p ∈ domain) :
    ∃ lo hi B : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < B ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p)
        {q ∈ domain | 2 ≤ q.1 ∧ ¬ (q.2.1 ∈ Icc lo hi ∧ |shiftedLocation q| ≤ B)} δ := by
  let M := (∫ y, logDensity y p ∂law p)-1
  obtain ⟨η₁,hη₁,hE₁⟩ := window_event s hp (show (-2:ℝ)< -1 by norm_num)
  obtain ⟨η₂,hη₂,hE₂⟩ := window_event s hp (show (1:ℝ)<2 by norm_num)
  let η := min η₁ η₂
  have hη : 0 < η := lt_min hη₁ hη₂
  let lo := exp (M+1)
  have hlo : 0 < lo := exp_pos _
  let hi := max 1 ((2*log 2-1-log (η/2)-M)/(η/2))
  have hhi : 0 < hi := zero_lt_one.trans_le (le_max_left _ _)
  let B := max 1 ((log hi+2*log 2-M)/(lo*η))
  have hB : 0 < B := zero_lt_one.trans_le (le_max_left _ _)
  refine ⟨lo,hi,B,hlo,hhi,hB,?_⟩
  let G (n : ℕ) := windowEvent s (-2) (-1) η₁ n ∩ windowEvent s 1 2 η₂ n
  apply excludes_of_threshold s hp (G := G) (intersect_event hE₁ hE₂)
    (fun n w hw ↦ hw.1.1) (show M < ∫ y, logDensity y p ∂law p by unfold M;linarith)
  intro n w hw q hq
  by_contra! hm
  apply hq.2.2
  have hqd : q ∈ domain := hq.1
  have hc : 0 < q.2.1 := hqd.2.1
  have hk : 2 ≤ q.1 := hq.2.1
  have hn : 0 < n := hw.1.1
  have hb (y : ℝ) : logDensity y q ≤ log q.2.1+2*log 2 -
      q.2.1*|y-shiftedLocation q| := by
    have h := shifted_upper y hqd hk
    rw [shiftedLocation_eq hqd,abs_mul,abs_of_pos hc] at h
    exact h
  have h := mean_le s hb (n := n) (w := w)
  rw [mean_affine s hn] at h
  have hdist := mean_abs_lower s hw.1 hw.2 (shiftedLocation q)
  have hpen := mul_le_mul_of_nonneg_left hdist hc.le
  have main : M ≤ log q.2.1+2*log 2-q.2.1*(η*(1+|shiftedLocation q|)) := by
    linarith
  have hlow : lo ≤ q.2.1 := by
    have h' := mean_le s (fun y ↦ logDensity_upper y hqd) (n := n) (w := w)
    have he : empiricalMean s (fun _ ↦ log q.2.1-1) n w = log q.2.1-1 := by
      have hh := mean_affine s (w := w) hn (log q.2.1-1) 0 (fun _ ↦ 0)
      simpa using hh
    rw [he] at h'
    unfold lo
    rw [← exp_log hc]
    exact exp_le_exp.mpr (by linarith)
  have hlinear := log_le_sub_one_of_pos (mul_pos (show 0 < η/2 by positivity) hc)
  rw [log_mul (by positivity : η/2 ≠ 0) hc.ne'] at hlinear
  have hup : q.2.1 ≤ hi := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (show 0 < η/2 by positivity)).mpr
    nlinarith only [main,hlinear,mul_nonneg (mul_nonneg hc.le hη.le) (abs_nonneg (shiftedLocation q))]
  have hlog := log_le_log hc hup
  have hmb : |shiftedLocation q| ≤ B := by
    apply le_trans _ (le_max_right _ _)
    apply (le_div_iff₀ (show 0 < lo*η by positivity)).mpr
    have hh := mul_le_mul_of_nonneg_right hlow (show 0 ≤ η*|shiftedLocation q| by positivity)
    nlinarith only [main,hlog,hh,mul_nonneg hc.le hη.le]
  exact ⟨⟨hlow,hup⟩,hmb⟩

end Asymptotics.Burr

end
