module
public import UnivariateML.Family.Sichel
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Sichel concentration at a positive Poisson rate

A linear path in GIG natural parameters can concentrate at any positive
intensity with any one of the three parameters held.

## Deviations

The nonattainment result applies only to constant or adjacent samples
of positive mean. It makes no classification for dispersed data.
-/

namespace UnivariateML.Sichel
open MixedPoisson

/-- A common likelihood-tilt concentration argument. A neighborhood of
the target supplies a fixed amount of prior mass, and outside it the
relative integrand is exponentially small. -/
theorem tilt_concentration {p : Parameter} (hp : p ∈ domain)
    {q : ℝ → Parameter} (hq : ∀ t, 0 < t → q t ∈ domain)
    (h : ℝ → ℝ) (h0 : ℝ) (k : ℕ) {m : ℝ} (hm : 0 < m) (hc : ContinuousAt h m) (hmh : h m = 0)
    (hw : ∀ t, 0 < t → ∀ w, 0 < w →
      weight (q t) w = weight p w * Real.exp (-t * (h w + h0)))
    (hnear : ∀ ε > (0 : ℝ), ∃ c > (0 : ℝ), ∀ w, 0 < w → h w < c →
      |pmf w k - pmf m k| ≤ ε) :
    Tendsto (fun t ↦ mass (q t) k) atTop (𝓝 (pmf m k)) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  obtain ⟨c,hc',hsmall⟩ := hnear (ε/2) (by positivity)
  obtain ⟨S,hsub,hopen,hmS⟩ := mem_nhds_iff.mp
    (inter_mem (Ioi_mem_nhds hm) (hc.preimage_mem_nhds (Iio_mem_nhds
      (show h m < c/2 by rw [hmh]; positivity))))
  let B := S.indicator (weight p)
  have hi : Integrable B base := (integrable_weight hp).indicator hopen.measurableSet
  let L := ∫ w, B w ∂base
  have hL : 0 < L := by
    have hn : 0 ≤ B := indicator_nonneg fun w _ ↦ (weight_pos p w).le
    unfold L
    rw [integral_pos_iff_support_of_nonneg hn hi]
    apply lt_of_lt_of_le (b := base S)
    · rw [base,Measure.restrict_apply hopen.measurableSet,
        inter_eq_left.mpr (fun w hw ↦ (hsub hw).1)]
      exact hopen.measure_pos volume ⟨m,hmS⟩
    · apply measure_mono
      intro w hw
      unfold B
      rw [Function.mem_support,indicator_of_mem hw]
      exact (weight_pos p w).ne'
  have hlim : Tendsto (fun t ↦ Real.exp (t*(-c/2)) * Z p) atTop (𝓝 0) := by
    simpa only [zero_mul, Function.comp_apply, id_eq] using ((Real.tendsto_exp_atBot.comp
      (tendsto_id.atTop_mul_neg (by linarith : -c/2 < 0) tendsto_const_nhds)).mul_const (Z p))
  filter_upwards [eventually_gt_atTop 0,
    hlim.eventually (Iio_mem_nhds (show 0 < ε/2 * L by positivity))] with t ht herr
  have hqt := hq t ht
  let C := Real.exp (-t*(c/2+h0))
  have hC : 0 < C := Real.exp_pos _
  have hlower : C*L ≤ Z (q t) := by
    unfold L
    rw [← integral_const_mul]
    apply integral_mono_ae (hi.const_mul C) (integrable_weight hqt)
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw'
    rw [hw t ht w hw']
    dsimp [B,C]
    by_cases hs : w ∈ S
    · rw [indicator_of_mem hs,mul_comm]
      apply mul_le_mul_of_nonneg_left _ (weight_pos p w).le
      rw [Real.exp_le_exp]
      have hv : h w < c/2 := (hsub hs).2
      nlinarith
    · rw [indicator_of_notMem hs,mul_zero]
      exact (mul_pos (weight_pos p w) (Real.exp_pos _)).le
  have hu : |mass (q t) k - pmf m k| * Z (q t) ≤
      ε/2 * Z (q t) + (C * Real.exp (t*(-c/2))) * Z p := by
    have hmul (u : ℝ) : |u| * Z (q t) = |u * Z (q t)| := by
      rw [abs_mul, abs_of_pos (Z_pos hqt)]
    rw [hmul, sub_mul, mass_eq hqt, div_mul_cancel₀ _ (Z_pos hqt).ne']
    rw [Z, Z, ← integral_const_mul, ← integral_sub (weighted_integrable hqt k)
      ((integrable_weight hqt).const_mul _), ← integral_const_mul, ← integral_const_mul,
      ← integral_add ((integrable_weight hqt).const_mul _) ((integrable_weight hp).const_mul _),
      ← Real.norm_eq_abs]
    refine (norm_integral_le_integral_norm _).trans ?_
    apply integral_mono_ae ((weighted_integrable hqt k).sub
      ((integrable_weight hqt).const_mul _)).norm
      (((integrable_weight hqt).const_mul _).add ((integrable_weight hp).const_mul _))
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw'
    simp only [Pi.add_apply,Pi.sub_apply]
    rw [Real.norm_eq_abs,mul_comm (pmf m k),← mul_sub,abs_mul,abs_of_pos (weight_pos _ w)]
    rcases lt_or_ge (h w) c with hlt|hle
    · apply le_add_of_le_of_nonneg
      · rw [mul_comm (ε/2)]
        exact mul_le_mul_of_nonneg_left (hsmall w hw' hlt) (weight_pos _ _).le
      · exact (mul_pos (mul_pos hC (Real.exp_pos _)) (weight_pos p w)).le
    · have hdiff : |pmf w k - pmf m k| ≤ 1 := by
        have hw0 : 0 < w := hw'
        rw [abs_le]
        constructor <;> linarith [pmf_pos hw0 k, pmf_pos hm k,
          pmf_le_one hw0.le k, pmf_le_one hm.le k]
      apply le_add_of_nonneg_of_le (mul_nonneg (by positivity) (weight_pos _ _).le)
      apply (mul_le_of_le_one_right (weight_pos _ _).le hdiff).trans
      rw [hw t ht w hw',mul_comm (C * _)]
      apply mul_le_mul_of_nonneg_left _ (weight_pos p w).le
      dsimp [C]
      rw [← Real.exp_add,Real.exp_le_exp]
      nlinarith
  have herr' : Real.exp (t*(-c/2)) * Z p < ε/2 * L := herr
  rw [Real.dist_eq]
  apply lt_of_mul_lt_mul_right _ (Z_pos hqt).le
  linarith [mul_lt_mul_of_pos_left herr' hC, mul_le_mul_of_nonneg_left hlower hε.le]


private noncomputable def gap (v : ℝ) := v - 1 - Real.log v

private theorem gap_lower {v : ℝ} (hv : 0 < v) :
    (Real.sqrt v - 1)^2 ≤ gap v := by
  have hs := Real.sqrt_pos.mpr hv
  have hh := Real.log_le_sub_one_of_pos hs
  have he : Real.log v = 2 * Real.log (Real.sqrt v) := by
    calc
      _ = Real.log ((Real.sqrt v)^2) := by rw [Real.sq_sqrt hv.le]
      _ = _ := by rw [Real.log_pow]; norm_num
  unfold gap
  linarith [Real.sq_sqrt hv.le]

private theorem gap_nonneg {v : ℝ} (hv : 0 < v) : 0 ≤ gap v :=
  sub_nonneg.mpr (Real.log_le_sub_one_of_pos hv)

/-- At a = b the index is held. At a = 0 the direct rate is held.
At b = 0 the reciprocal coefficient is held. -/
noncomputable def path (p : Parameter) (m a b t : ℝ) : Parameter :=
  ⟨p.index + t*(a-b), p.chi + 2*t*b*m, p.psi + 2*t*a/m⟩

theorem path_mem {p : Parameter} (hp : p ∈ domain) {m a b t : ℝ}
    (hm : 0 < m) (ha : 0 ≤ a) (hb : 0 ≤ b) (ht : 0 < t) :
    path p m a b t ∈ domain := by
  obtain ⟨hc,hd⟩ := hp
  unfold domain path
  simp only [mem_ofPred_eq]
  constructor <;> positivity

theorem path_mass {p : Parameter} (hp : p ∈ domain) {m a b : ℝ} (hm : 0 < m)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : 0 < a + b) (k : ℕ) :
    Tendsto (fun t ↦ mass (path p m a b t) k) atTop (𝓝 (pmf m k)) := by
  let h (w : ℝ) := a * gap (w/m) + b * gap (m/w)
  apply tilt_concentration hp (fun _ ht ↦ path_mem hp hm ha hb ht)
    h (a+b+(b-a)*Real.log m) k hm
  · unfold h gap
    have h0 := hm.ne'
    fun_prop (disch := positivity)
  · simp [h,gap,hm.ne']
  · intro t _ w hw
    simp only [weight,path,← Real.exp_add]
    congr 1
    dsimp [h,gap]
    rw [Real.log_div hw.ne' hm.ne',Real.log_div hm.ne' hw.ne']
    field_simp
    ring
  · intro ε hε
    rcases ha.eq_or_lt with h0|ha'
    · have hb' : 0 < b := by linarith
      have hcont : ContinuousAt (fun x ↦ pmf (m / x^2) k) 1 :=
        (continuous_pmf k).continuousAt.comp (by fun_prop (disch := norm_num))
      obtain ⟨r,hr,hclose⟩ := Metric.continuousAt_iff.mp hcont ε hε
      refine ⟨b*r^2,by positivity,fun w hw hs ↦ ?_⟩
      have hl : (Real.sqrt (m/w)-1)^2 < r^2 := by
        apply lt_of_mul_lt_mul_left _ hb'.le
        have hh := mul_le_mul_of_nonneg_left (gap_lower (div_pos hm hw)) hb
        dsimp [h] at hs
        rw [← h0,zero_mul,zero_add] at hs
        exact hh.trans_lt hs
      have hr' : dist (Real.sqrt (m/w)) 1 < r := by
        rw [Real.dist_eq, abs_lt]
        constructor <;> nlinarith
      have ht := hclose hr'
      rw [Real.dist_eq, Real.sq_sqrt (div_pos hm hw).le,
        show m / (m/w) = w by field_simp, one_pow, div_one] at ht
      exact ht.le
    · have hcont : ContinuousAt (fun x ↦ pmf (m*x^2) k) 1 :=
        (continuous_pmf k).continuousAt.comp (by fun_prop)
      obtain ⟨r,hr,hclose⟩ := Metric.continuousAt_iff.mp hcont ε hε
      refine ⟨a*r^2,by positivity,fun w hw hs ↦ ?_⟩
      have hl : (Real.sqrt (w/m)-1)^2 < r^2 := by
        apply lt_of_mul_lt_mul_left _ ha'.le
        have hh := mul_le_mul_of_nonneg_left (gap_lower (div_pos hw hm)) ha
        dsimp [h] at hs
        linarith [mul_nonneg hb (gap_nonneg (div_pos hm hw))]
      have hr' : dist (Real.sqrt (w/m)) 1 < r := by
        rw [Real.dist_eq, abs_lt]
        constructor <;> nlinarith
      have ht := hclose hr'
      rw [Real.dist_eq, Real.sq_sqrt (div_pos hw hm).le, mul_div_cancel₀ _ hm.ne', one_pow,
        mul_one] at ht
      exact ht.le

theorem path_logLikelihood {p : Parameter} (hp : p ∈ domain) {m a b : ℝ} (hm : 0 < m)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : 0 < a + b) (x : ℕ → ℕ) (n : ℕ) :
    Tendsto (fun t ↦ logLikelihood x n (path p m a b t)) atTop
      (𝓝 (∑ i ∈ Finset.range n, Real.log (pmf m (x i)))) :=
  tendsto_finsetSum _ (fun i _ ↦ (path_mass hp hm ha hb hab (x i)).log (pmf_pos hm _).ne')


/-- When at most one parameter is held, a Poisson limit dominates
every finite fit for data confined to adjacent counts. -/
theorem adjacent_no_max {n k : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    (hx : ∀ i < n, x i = k ∨ x i = k + 1)
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    {D : Set Parameter} (hD : D ⊆ domain)
    (hfree : (∀ p ∈ D, ∀ q ∈ domain, q.index = p.index → q ∈ D) ∨
      (∀ p ∈ D, ∀ q ∈ domain, q.chi = p.chi → q ∈ D) ∨
      (∀ p ∈ D, ∀ q ∈ domain, q.psi = p.psi → q ∈ D)) :
    ¬ ∃ p ∈ D, IsMaxOn (logLikelihood x n) D p := by
  rintro ⟨p,hp,hmax⟩
  have hs := adjacent_strict hn hx hm hmx (hD hp)
  have hcontra (a b : ℝ) (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : 0 < a + b)
      (hpath : ∀ t, 0 < t → path p m a b t ∈ D) : False := by
    have h := path_logLikelihood (hD hp) hm ha hb hab x n
    refine hs.not_ge (le_of_tendsto h ?_)
    filter_upwards [eventually_gt_atTop 0] with t ht
    exact hmax (hpath t ht)
  rcases hfree with h|h|h
  · apply hcontra 1 1 zero_le_one zero_le_one (by norm_num)
    intro t ht
    exact h p hp _ (path_mem (hD hp) hm zero_le_one zero_le_one ht) (by simp [path])
  · apply hcontra 1 0 zero_le_one le_rfl (by norm_num)
    intro t ht
    exact h p hp _ (path_mem (hD hp) hm zero_le_one le_rfl ht) (by simp [path])
  · apply hcontra 0 1 le_rfl zero_le_one (by norm_num)
    intro t ht
    exact h p hp _ (path_mem (hD hp) hm le_rfl zero_le_one ht) (by simp [path])
end UnivariateML.Sichel
end
