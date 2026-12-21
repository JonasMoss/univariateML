module

public import UnivariateML.Generic.AE3WeightedChart
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.PGWJointProfile

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.MeasureTheory.Function.Jacobian
import Mathlib.Tactic

set_option linter.style.header false

/-! Almost-everywhere uniqueness for the power generalized Weibull fit with
shape, exponent and scale all free.

The likelihood `PGWJointProfile.value` and the fitted domain
`PGWEnvelope.physicalDomain` are those of
`PGWJointProfile.all_free_criterion_and_uniqueness`. The proof works on the log
observations. The score in one log observation determines all three parameters,
so analytic incidence makes ties null once there are seven levels. The number
seven is what a pair of three-dimensional parameters needs in that argument and
is not claimed to be sharp. No sample condition beyond positivity is used. -/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE3WeightedChart (domain likelihood)
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE17PGW

noncomputable section

open PGWEnvelope PGWJointProfile

variable {n : ℕ}

private def functionV (c v : ℝ) : ℝ :=
  1 + (c - 1) * v / (1 + v) - c * v * exp ((c - 1) * log (1 + v))

private def score (b c m t : ℝ) : ℝ := b * functionV c (exp (b * (t - m)))

private def kernel (z : (Fin 3 → ℝ) × ℝ) : ℝ :=
  let y := z.1 0 * (z.2 - z.1 2)
  let L := log (1 + exp y)
  log (z.1 0) + log (z.1 1) + y + (z.1 1 - 1) * L - (exp (z.1 1 * L) - 1)

private def support : Set ((Fin 3 → ℝ) × ℝ) := {z | 0 < z.1 0 ∧ 0 < z.1 1}

private theorem hasScore (p : Fin 3 → ℝ) (t : ℝ) :
    HasDerivAt (fun s ↦ kernel (p, s)) (score (p 0) (p 1) (p 2) t) t := by
  have hy := ((hasDerivAt_id t).sub_const (p 2)).const_mul (p 0)
  have hL := (hy.exp.const_add 1).log (by positivity : 1 + exp (p 0 * (t - p 2)) ≠ 0)
  have hh := ((hy.const_add (log (p 0) + log (p 1))).add
    (hL.const_mul (p 1 - 1))).sub (((hL.const_mul (p 1)).exp).sub_const 1)
  convert hh using 1
  · rfl
  · simp only [score, functionV, id_eq]
    have he : exp (p 1 * log (1 + exp (p 0 * (t - p 2)))) =
        exp ((p 1 - 1) * log (1 + exp (p 0 * (t - p 2)))) *
          (1 + exp (p 0 * (t - p 2))) := by
      rw [show p 1 * log (1 + exp (p 0 * (t - p 2))) =
        (p 1 - 1) * log (1 + exp (p 0 * (t - p 2))) +
          log (1 + exp (p 0 * (t - p 2))) by ring,
        exp_add, exp_log (by positivity)]
    rw [he]
    field_simp [show 1 + exp (p 0 * (t - p 2)) ≠ 0 by positivity]

private theorem functionV_deriv_zero (c : ℝ) : HasDerivAt (functionV c) (-1) 0 := by
  have hv := hasDerivAt_id (0 : ℝ)
  have h1 := hv.const_add 1
  have he := ((h1.log (by norm_num)).const_mul (c - 1)).exp
  convert ((((hv.const_mul (c - 1)).div h1 (by norm_num)).const_add 1).sub
    ((hv.const_mul c).mul he)) using 1
  · rfl
  · norm_num

private theorem functionV_one_inj {c d : ℝ} (hc : 0 < c) (hd : 0 < d)
    (h : functionV c 1 = functionV d 1) : c = d := by
  have strict (a b : ℝ) (ha : 0 < a) (hab : a < b) : functionV b 1 < functionV a 1 := by
    have he : exp ((a - 1) * log 2) < exp ((b - 1) * log 2) :=
      exp_lt_exp.mpr (mul_lt_mul_of_pos_right (sub_lt_sub_right hab _) (log_pos (by norm_num)))
    have hE : 0 < exp ((a - 1) * log 2) - 1 / 2 := by
      have hzero : exp ((0 - 1) * log 2) = 1 / 2 := by
        rw [zero_sub, neg_mul, one_mul, exp_neg, exp_log (by norm_num), one_div]
      rw [sub_pos, ← hzero]
      exact exp_lt_exp.mpr (mul_lt_mul_of_pos_right (sub_lt_sub_right ha _) (log_pos (by norm_num)))
    have hm := (mul_lt_mul_of_pos_left (sub_lt_sub_right he (1 / 2)) ha).trans_le
      (mul_le_mul_of_nonneg_right hab.le (hE.trans (sub_lt_sub_right he (1 / 2))).le)
    unfold functionV
    norm_num at *
    nlinarith
  rcases lt_trichotomy c d with hlt | he | hgt
  · exact ((strict c d hc hlt).ne h.symm).elim
  · exact he
  · exact ((strict d c hd hgt).ne h).elim

/-- The limit at `-∞` gives the shape, the next term the location and one
further point the exponent. -/
private theorem identify {b c m b' c' m' : ℝ}
    (hb : 0 < b) (hc : 0 < c) (hb' : 0 < b') (hc' : 0 < c')
    (he : ∀ t, score b c m t = score b' c' m' t) :
    b = b' ∧ c = c' ∧ m = m' := by
  have ht (b c m : ℝ) (hb : 0 < b) : Tendsto (score b c m) atBot (𝓝 b) := by
    have h := tendsto_exp_atBot.comp
      ((tendsto_id.atBot_add (tendsto_const_nhds (x := -m))).const_mul_atBot hb)
    have hh := ((functionV_deriv_zero c).continuousAt.tendsto.comp h).const_mul b
    have h0 : b * functionV c 0 = b := by simp [functionV]
    rw [h0] at hh
    exact hh
  have hbb := tendsto_nhds_unique_of_eventuallyEq (ht b c m hb) (ht b' c' m' hb')
    (Eventually.of_forall he)
  subst b'
  let A := exp (-b * m)
  let A' := exp (-b * m')
  have hv (v : ℝ) (hv : 0 < v) : functionV c (A * v) = functionV c' (A' * v) := by
    have hh := mul_left_cancel₀ hb.ne' (he (log v / b))
    have he (t : ℝ) : exp (b * (log v / b - t)) = exp (-b * t) * v := by
      rw [mul_sub, mul_div_cancel₀ _ hb.ne', exp_sub, exp_log hv, neg_mul,
        exp_neg, div_eq_mul_inv, mul_comm]
    rwa [he, he] at hh
  have hside (c A : ℝ) :
      HasDerivWithinAt (fun v ↦ functionV c (A * v)) (-A) (Ici 0) 0 := by
    have h := HasDerivAt.comp (0 : ℝ) (h := fun v : ℝ ↦ A * v) (h₂ := functionV c) (h₂' := -1)
      (by simpa using functionV_deriv_zero c) ((hasDerivAt_id (0 : ℝ)).const_mul A)
    simpa [Function.comp_def, id_eq] using h.hasDerivWithinAt (s := Ici 0)
  have hD : -A = -A' := by
    have he : EqOn (fun v ↦ functionV c (A * v)) (fun v ↦ functionV c' (A' * v)) (Ici 0) := by
      intro v hv'
      rcases eq_or_lt_of_le (show 0 ≤ v from hv') with h | h
      · simp [← h, functionV]
      · exact hv v h
    have hd : UniqueDiffWithinAt ℝ (Ici (0 : ℝ)) 0 := uniqueDiffOn_Ici _ _ (by simp)
    exact ((hside c A).derivWithin hd).symm.trans
      (((hside c' A').congr he (he (by simp))).derivWithin hd)
  have hmm : m = m' :=
    mul_left_cancel₀ (neg_ne_zero.mpr hb.ne') (exp_injective (neg_injective hD))
  subst m'
  have hh := mul_left_cancel₀ hb.ne' (he m)
  rw [sub_self, mul_zero, exp_zero] at hh
  exact ⟨rfl, functionV_one_inj hc hc' hh, rfl⟩

private theorem chart_unique (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ y : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (domain support) (likelihood kernel (fun _ ↦ 0) w) y p →
      UniqueAE.Winner (domain support) (likelihood kernel (fun _ ↦ 0) w) y q → p = q := by
  let T := (Fin 3 → ℝ) × ℝ
  have ap (i : Fin 3) (z : T) : AnalyticAt ℝ (fun z : T ↦ z.1 i) z :=
    ((ContinuousLinearMap.proj i : (Fin 3 → ℝ) →L[ℝ] ℝ).comp
      (ContinuousLinearMap.fst ℝ (Fin 3 → ℝ) ℝ)).analyticAt z
  have at' (z : T) : AnalyticAt ℝ (fun z : T ↦ z.2) z :=
    (ContinuousLinearMap.snd ℝ (Fin 3 → ℝ) ℝ).analyticAt z
  let v (z : T) := exp (z.1 0 * (z.2 - z.1 2))
  let L (z : T) := log (1 + v z)
  have ay (z : T) : AnalyticAt ℝ (fun z : T ↦ z.1 0 * (z.2 - z.1 2)) z :=
    (ap 0 z).mul ((at' z).sub (ap 2 z))
  have av (z : T) : AnalyticAt ℝ v z := (ay z).rexp'
  have aL (z : T) : AnalyticAt ℝ L z :=
    (analyticAt_log (show 0 < 1 + v z by dsimp [v]; positivity)).comp (g := log) (x := z)
      (analyticAt_const.add (av z))
  have hopen : IsOpen support :=
    (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr
      fun z ↦ (ap 0 z).continuousAt)).inter
      (isOpen_lt continuous_const (continuous_iff_continuousAt.mpr
        fun z ↦ (ap 1 z).continuousAt))
  have hf : AnalyticOnNhd ℝ kernel support := by
    intro z hz
    have hlogb : AnalyticAt ℝ (fun z : T ↦ log (z.1 0)) z :=
      (analyticAt_log hz.1).comp (g := log) (x := z) (ap 0 z)
    have hlogc : AnalyticAt ℝ (fun z : T ↦ log (z.1 1)) z :=
      (analyticAt_log hz.2).comp (g := log) (x := z) (ap 1 z)
    exact ((((hlogb.add hlogc).add (ay z)).add
      (((ap 1 z).sub analyticAt_const).mul (aL z))).sub
      (((ap 1 z).mul (aL z)).rexp'.sub analyticAt_const))
  have hscore : AnalyticOnNhd ℝ (fun z : T ↦ score (z.1 0) (z.1 1) (z.1 2) z.2) support := by
    intro z _
    have hne : 1 + v z ≠ 0 := by dsimp [v]; positivity
    have h₁ := (ap 1 z).sub (analyticAt_const (v := (1 : ℝ)))
    have h₂ := (h₁.mul (av z)).div (analyticAt_const.add (av z)) hne
    have h₃ := ((ap 1 z).mul (av z)).mul ((h₁.mul (aL z)).rexp')
    exact (ap 0 z).mul ((analyticAt_const.add h₂).sub h₃)
  refine AE3WeightedChart.ae_unique_of_analytic_score (by omega : 3 + 3 < n)
    hopen hf.continuousOn hscore continuousOn_const (fun p t _ ↦ hasScore p t) ?_ ?_ w hw
  · intro p q
    by_cases h : (0 < p 0 ∧ 0 < p 1) ∧ 0 < q 0 ∧ 0 < q 1
    · rw [show {t : ℝ | (p, t) ∈ support ∧ (q, t) ∈ support} = univ from
        eq_univ_of_forall fun t ↦ h]
      exact isPreconnected_univ
    · rw [show {t : ℝ | (p, t) ∈ support ∧ (q, t) ∈ support} = ∅ from
        eq_empty_of_forall_notMem fun t ht ↦ h ht]
      exact isPreconnected_empty
  · rintro p q hne ⟨_, hp, hq⟩
    by_contra! h
    obtain ⟨h₀, h₁, h₂⟩ := identify hp.1 hp.2 hq.1 hq.2 (fun t ↦ h t hp hq)
    apply hne
    funext i
    fin_cases i
    · exact h₀
    · exact h₁
    · exact h₂

private theorem value_eq (w : Fin n → ℕ) (y : Fin n → ℝ) (p : Fin 3 → ℝ)
    (hb : 0 < p 0) (hc : 0 < p 1) :
    likelihood kernel (fun _ ↦ 0) w p y = value (expanded w y) (p 0, p 1, p 2) := by
  simp only [likelihood, zero_add]
  rw [← AE6Counts.sum_expanded w y (fun t ↦ kernel (p, t))]
  apply Finset.sum_congr rfl
  intro j _
  have he : 0 < 1 + exp (p 0 * (expanded w y j - p 2)) := by positivity
  simp only [kernel, loss, logistic, softplus]
  rw [log_mul (mul_pos hb hc).ne' (div_pos (exp_pos _) he).ne',
    log_mul hb.ne' hc.ne', log_div (exp_pos _).ne' he.ne', log_exp]
  ring

/-- On log observations: for almost every sample with at least seven levels and
fixed positive multiplicities, any two maximizers over the whole all-free PGW
domain are equal. -/
theorem all_free_log_ae_unique (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ y : Fin n → ℝ ∂volume,
      ∀ p ∈ physicalDomain, IsMaxOn (value (expanded w y)) physicalDomain p →
      ∀ q ∈ physicalDomain, IsMaxOn (value (expanded w y)) physicalDomain q → p = q := by
  filter_upwards [chart_unique hn w hw] with y hy
  have winner (p : ℝ × ℝ × ℝ) (hp : p ∈ physicalDomain)
      (hm : IsMaxOn (value (expanded w y)) physicalDomain p) :
      UniqueAE.Winner (domain support) (likelihood kernel (fun _ ↦ 0) w) y
        ![p.1, p.2.1, p.2.2] := by
    refine ⟨fun _ ↦ ⟨hp.1, hp.2.1⟩, fun r hr ↦ ?_⟩
    have hr' := hr ⟨0, by omega⟩
    rw [value_eq w y r hr'.1 hr'.2, value_eq w y _ hp.1 hp.2.1]
    exact hm (show (r 0, r 1, r 2) ∈ physicalDomain from ⟨hr'.1, hr'.2, mem_univ _⟩)
  intro p hp hpm q hq hqm
  have h := hy _ _ (winner p hp hpm) (winner q hq hqm)
  exact Prod.ext (congrFun h 0) (Prod.ext (congrFun h 1) (congrFun h 2))

/-- Coordinatewise logarithms pull null sets back to null sets of positive samples. -/
private theorem ae_log {P : (Fin n → ℝ) → Prop} (h : ∀ᵐ y : Fin n → ℝ ∂volume, P y) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → P (fun i ↦ log (x i)) := by
  have hd : DifferentiableOn ℝ (fun (y : Fin n → ℝ) i ↦ exp (y i)) {y | ¬ P y} := by
    fun_prop
  refine measure_mono_null ?_
    (addHaar_image_eq_zero_of_differentiableOn_of_addHaar_eq_zero volume hd (ae_iff.mp h))
  intro x hx
  obtain ⟨hpos, hP⟩ := Classical.not_imp.mp hx
  exact ⟨fun i ↦ log (x i), hP, funext fun i ↦ exp_log (hpos i)⟩

/-- For almost every positive sample with at least seven levels and fixed positive
multiplicities, any two maximizers of the all-free PGW likelihood over its whole
domain are equal, and a maximizer exists exactly when there is exactly one. -/
theorem all_free_ae_unique (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let L := value (fun j ↦ log (expanded w x j))
      (∀ p ∈ physicalDomain, IsMaxOn L physicalDomain p →
        ∀ q ∈ physicalDomain, IsMaxOn L physicalDomain q → p = q) ∧
      ((∃ p ∈ physicalDomain, IsMaxOn L physicalDomain p) ↔
        ∃! p, p ∈ physicalDomain ∧ IsMaxOn L physicalDomain p) := by
  filter_upwards [ae_log (all_free_log_ae_unique hn w hw)] with x hx hpos L
  have hu : ∀ p ∈ physicalDomain, IsMaxOn L physicalDomain p →
      ∀ q ∈ physicalDomain, IsMaxOn L physicalDomain q → p = q := hx hpos
  exact ⟨hu, (AE6Counts.existsUnique_iff_exists
    (fun p q hp hq ↦ hu p hp.1 hp.2 q hq.1 hq.2)).symm⟩

/-- The same result for the density in its original parameters: shape, scale and
exponent range over all positive triples. -/
theorem all_free_density_ae_unique (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦
        ShapeFacesPGW.logLik (expanded w x) p.1 p.2.1 p.2.2
      (∀ p ∈ D, IsMaxOn L D p → ∀ q ∈ D, IsMaxOn L D q → p = q) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  filter_upwards [all_free_ae_unique hn w hw] with x hx hpos D L
  have hy (j) : 0 < expanded w x j := hpos _
  have transfer (p : ℝ × ℝ × ℝ) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      (p.1, p.2.2, log p.2.1) ∈ physicalDomain ∧
        IsMaxOn (value (fun j ↦ log (expanded w x j))) physicalDomain
          (p.1, p.2.2, log p.2.1) := by
    refine ⟨⟨hp.1, hp.2.2, mem_univ _⟩, ?_⟩
    rintro ⟨b, c, m⟩ ⟨hb, hc, _⟩
    have h := isMaxOn_iff.mp hm (b, exp m, c) ⟨hb, exp_pos _, hc⟩
    have h₁ := physical_eq hy hb hc (exp_pos m)
    have h₂ := physical_eq hy hp.1 hp.2.2 hp.2.1
    rw [log_exp] at h₁
    change logProduct _ b c m ≤ logProduct _ p.1 p.2.2 (log p.2.1)
    rw [h₁, h₂]
    exact (add_le_add_iff_right _).mpr h
  have hu : ∀ p ∈ D, IsMaxOn L D p → ∀ q ∈ D, IsMaxOn L D q → p = q := by
    intro p hp hpm q hq hqm
    obtain ⟨hp', hpm'⟩ := transfer p hp hpm
    obtain ⟨hq', hqm'⟩ := transfer q hq hqm
    have h := (hx hpos).1 _ hp' hpm' _ hq' hqm'
    simp only [Prod.mk.injEq] at h
    exact Prod.ext h.1 (Prod.ext (log_injOn_pos hp.2.1 hq.2.1 h.2.2) h.2.1)
  exact ⟨hu, (AE6Counts.existsUnique_iff_exists
    (fun p q hp hq ↦ hu p hp.1 hp.2 q hq.1 hq.2)).symm⟩

end

end UnivariateML.AE17PGW

end
