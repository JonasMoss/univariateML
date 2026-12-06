module

public import Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Threshold

/-- The bounded rational contribution to the held-shape scale equation.
For half-t use a = ν, z = y², t = σ²; for Pareto II use
a = 1, z = y, t = σ. -/
noncomputable def scaleFraction (a z t : ℝ) : ℝ := z / (a*t+z)

theorem scaleFraction_bounds {a z t : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) : 0 ≤ scaleFraction a z t ∧ scaleFraction a z t ≤ 1 := by
  have hd : 0 < a*t+z := by positivity
  unfold scaleFraction
  exact ⟨div_nonneg hz hd.le, (div_le_iff₀ hd).2 (by nlinarith [mul_pos ha ht])⟩

/-- Exact secant identity; avoids selecting an intermediate point
in the random mean-value expansion. -/
theorem scaleFraction_secant {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (hu : 0 < u) :
    scaleFraction a z t - scaleFraction a z u =
      (u-t) * (a*z/((a*t+z)*(a*u+z))) := by
  have h₁ : 0 < a*t+z := by positivity
  have h₂ : 0 < a*u+z := by positivity
  unfold scaleFraction
  field_simp
  ring

theorem scaleFraction_antitone {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (htu : t ≤ u) :
    scaleFraction a z u ≤ scaleFraction a z t := by
  rw [← sub_nonneg, scaleFraction_secant ha hz ht (ht.trans_le htu)]
  have hu := ht.trans_le htu
  have hd : 0 ≤ u-t := sub_nonneg.mpr htu
  positivity

theorem scaleFraction_strict {a z t u : ℝ} (ha : 0 < a) (hz : 0 < z)
    (ht : 0 < t) (htu : t < u) :
    scaleFraction a z u < scaleFraction a z t := by
  rw [← sub_pos, scaleFraction_secant ha hz.le ht (ht.trans htu)]
  have hu := ht.trans htu
  have hd : 0 < u-t := sub_pos.mpr htu
  positivity

/-- The empirical crossing equation yields an exact linear expansion
with a random secant denominator, including at the true scale. -/
theorem scaleFraction_sum_expansion {ι : Type*} (I : Finset ι)
    (z : ι → ℝ) {a t u c : ℝ} (ha : 0 < a) (hz : ∀ i ∈ I, 0 ≤ z i)
    (ht : 0 < t) (hu : 0 < u)
    (hroot : ∑ i ∈ I, scaleFraction a (z i) u = c) :
    (∑ i ∈ I, scaleFraction a (z i) t) - c =
      (u-t) * ∑ i ∈ I, a*z i/((a*t+z i)*(a*u+z i)) := by
  rw [← hroot, ← Finset.sum_sub_distrib, Finset.mul_sum]
  exact Finset.sum_congr rfl fun i hi ↦ scaleFraction_secant ha (hz i hi) ht hu

/-- The secant coefficient is sandwiched by fixed-scale coefficients.
This is useful for LLN arguments without a uniform LLN. -/
theorem scaleFraction_secant_squeeze {a z t u l r : ℝ}
    (ha : 0 < a) (hz : 0 ≤ z) (ht : 0 < t) (hl : 0 < l)
    (hlu : l ≤ u) (hur : u ≤ r) :
    a*z/((a*t+z)*(a*r+z)) ≤ a*z/((a*t+z)*(a*u+z)) ∧
    a*z/((a*t+z)*(a*u+z)) ≤ a*z/((a*t+z)*(a*l+z)) := by
  have hu : 0 < u := hl.trans_le hlu
  have h₁ : 0 < (a*t+z)*(a*l+z) := by positivity
  have h₂ : 0 < (a*t+z)*(a*u+z) := by positivity
  constructor
  · apply div_le_div_of_nonneg_left (by positivity) h₂
    exact mul_le_mul_of_nonneg_left (add_le_add_left (mul_le_mul_of_nonneg_left hur ha.le) z) (by positivity)
  · apply div_le_div_of_nonneg_left (by positivity) h₁
    exact mul_le_mul_of_nonneg_left (add_le_add_left (mul_le_mul_of_nonneg_left hlu ha.le) z) (by positivity)

/-- A strict empirical sign bracket traps every positive root. -/
theorem scaleFraction_root_bracket {ι : Type*} (I : Finset ι)
    (z : ι → ℝ) {a l r u c : ℝ} (ha : 0 < a)
    (hz : ∀ i ∈ I, 0 ≤ z i) (_hl : 0 < l) (hr : 0 < r)
    (hu : 0 < u)
    (hroot : ∑ i ∈ I, scaleFraction a (z i) u = c)
    (hleft : c < ∑ i ∈ I, scaleFraction a (z i) l)
    (hright : (∑ i ∈ I, scaleFraction a (z i) r) < c) :
    l < u ∧ u < r := by
  constructor
  · by_contra! h
    have hs := Finset.sum_le_sum (fun i hi ↦ scaleFraction_antitone ha (hz i hi) hu h)
    rw [hroot] at hs
    linarith
  · by_contra! h
    have hs := Finset.sum_le_sum (fun i hi ↦ scaleFraction_antitone ha (hz i hi) hr h)
    rw [hroot] at hs
    linarith

/-- Endpoint perturbation on nonnegative residuals in the Pareto II chart. -/
theorem scaleFraction_residual_lipschitz {a t y v : ℝ}
    (ha : 0 < a) (ht : 0 < t) (hy : 0 ≤ y) (hv : 0 ≤ v) :
    |scaleFraction a y t - scaleFraction a v t| ≤ |y-v|/(a*t) := by
  have hA : 0 < a*t := mul_pos ha ht
  have h₁ : 0 < a*t+y := by positivity
  have h₂ : 0 < a*t+v := by positivity
  have he : scaleFraction a y t - scaleFraction a v t =
      (y-v)*(a*t)/((a*t+y)*(a*t+v)) := by
    unfold scaleFraction
    field_simp
    ring
  rw [he, abs_div, abs_mul, abs_of_pos hA, abs_of_pos (mul_pos h₁ h₂)]
  apply (div_le_div_iff₀ (mul_pos h₁ h₂) hA).2
  have hh : (a*t)*(a*t) ≤ (a*t+y)*(a*t+v) :=
    mul_le_mul (by linarith) (by linarith) hA.le h₁.le
  calc
    _ = |y-v| *((a*t)*(a*t)) := by ring
    _ ≤ _ := mul_le_mul_of_nonneg_left hh (abs_nonneg _)

/-- Global endpoint perturbation in the half-t and half-Cauchy charts.
The bound is independent of the residual, even for heavy tails. -/
theorem scaleFraction_squared_lipschitz {a t y v : ℝ}
    (ha : 0 < a) (ht : 0 < t) :
    |scaleFraction a (y^2) t - scaleFraction a (v^2) t| ≤
      |y-v| * (2*(1+(a*t)⁻¹)) := by
  let A := a*t
  have hA : 0 < A := mul_pos ha ht
  have h₁ : 0 < A+y^2 := by positivity
  have h₂ : 0 < A+v^2 := by positivity
  have he : scaleFraction a (y^2) t - scaleFraction a (v^2) t =
      (y-v)*(A*(y+v))/((A+y^2)*(A+v^2)) := by
    unfold scaleFraction A
    field_simp
    ring
  rw [he, abs_div, abs_mul, abs_mul, abs_of_pos hA, abs_of_pos (mul_pos h₁ h₂)]
  rw [mul_div_assoc]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  apply (div_le_iff₀ (mul_pos h₁ h₂)).2
  have hb (x : ℝ) : |x| ≤ 1+x^2 := by
    by_cases hx : 0 ≤ x
    · rw [abs_of_nonneg hx]
      nlinarith [sq_nonneg (x-1)]
    · rw [abs_of_nonpos (le_of_not_ge hx)]
      nlinarith [sq_nonneg (x+1)]
  have hc (x : ℝ) : |x| ≤ (1+A⁻¹)*(A+x^2) := by
    calc
      _ ≤ 1+x^2 := hb x
      _ ≤ _ := by rw [add_mul, inv_mul_eq_div, add_div, div_self hA.ne']; nlinarith [div_nonneg (sq_nonneg x) hA.le, hA.le]
  have hy := hc y
  have hv := hc v
  have hAy : A ≤ A+y^2 := by nlinarith [sq_nonneg y]
  have hAv : A ≤ A+v^2 := by nlinarith [sq_nonneg v]
  have hby := mul_le_mul hy hAv hA.le (by positivity : 0 ≤ (1+A⁻¹)*(A+y^2))
  have hbv := mul_le_mul hv hAy hA.le (by positivity : 0 ≤ (1+A⁻¹)*(A+v^2))
  have hab := mul_le_mul_of_nonneg_left (abs_add_le y v) hA.le
  nlinarith only [hby, hbv, hab]

/-- First-order condition for the positive-scale likelihood, unifying the
half-t (p=2) and Pareto II (p=1) equations. -/
theorem scaleFraction_max_root {ι : Type*} (I : Finset ι) (z : ι → ℝ)
    {a k s : ℝ} (p : ℕ) (ha : 0 < a) (hs : 0 < s)
    (hz : ∀ i ∈ I, 0 ≤ z i)
    (hm : IsMaxOn (fun q : ℝ ↦ ∑ i ∈ I,
      (-Real.log q - k * Real.log (1+z i/(a*q^p)))) (Ioi 0) s) :
    k*(p:ℝ)*(∑ i ∈ I, scaleFraction a (z i) (s^p)) = I.card := by
  have hp : 0 < a*s^p := by positivity
  have hd (i : ι) (hi : i ∈ I) : HasDerivAt
      (fun q : ℝ ↦ -Real.log q - k * Real.log (1+z i/(a*q^p)))
      ((-1 + k*(p:ℝ)*scaleFraction a (z i) (s^p))/s) s := by
    have hd := ((hasDerivAt_id s).pow p).const_mul a
    have hq := (hasDerivAt_const s (z i)).div hd hp.ne'
    have hpos : 0 < 1+z i/(a*s^p) := by have := hz i hi; positivity
    have hl := (hq.const_add 1).log hpos.ne'
    convert (Real.hasDerivAt_log hs.ne').neg.sub (hl.const_mul k) using 1
    · rfl
    unfold scaleFraction
    simp only [Pi.pow_apply, Pi.div_apply, id_eq]
    cases p with
    | zero => simp; ring
    | succ p =>
      simp only [Nat.cast_succ, Nat.succ_sub_one, pow_succ] at *
      have hh : 0 < a + 0 := by positivity
      have hh' : 0 < a*s^p*s+z i := by have := hz i hi; positivity
      field_simp
      ring
  have hD := HasDerivAt.sum (fun i hi ↦ hd i hi)
  have hD' : HasDerivAt (fun q : ℝ ↦ ∑ i ∈ I,
      (-Real.log q - k * Real.log (1+z i/(a*q^p))))
      (∑ i ∈ I, (-1 + k*(p:ℝ)*scaleFraction a (z i) (s^p))/s) s := by
    convert hD using 1
    ext q
    simp [Finset.sum_apply]
  have hzero := (hm.isLocalMax (Ioi_mem_nhds hs)).hasDerivAt_eq_zero hD'
  simp only [← Finset.sum_div, Finset.sum_add_distrib, Finset.sum_const,
    nsmul_eq_mul, ← Finset.mul_sum] at hzero
  have hzero' := (div_eq_zero_iff.mp hzero).resolve_right hs.ne'
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ}

/-- The fixed-scale half-t equation is insensitive to a rate-n tight
endpoint on the root-n scale. No residual moment is required. -/
theorem squared_scale_endpoint_perturbation (sample : IIDSample P ν)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t) (b : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ)*(b n ω-θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction a ((sample.obs i ω-b n ω)^2) t -
         scaleFraction a ((sample.obs i ω-θ)^2) t)) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure ν := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply jump_score_perturbation sample (fun e x ↦ scaleFraction a ((x-e)^2) t)
    θ b (fun _ ↦ 2*(1+(a*t)⁻¹)) measurable_const (integrable_const _) (fun _ ↦ by positivity)
    _ hb
  intro x e
  rw [Real.norm_eq_abs]
  convert scaleFraction_squared_lipschitz (y := x-e) (v := x-θ) ha ht using 1
  rw [show x-e-(x-θ) = -(e-θ) by ring, abs_neg]

/-- Clamped residuals extend the Pareto II score to all real endpoint
arguments without altering the score on its support. -/
theorem linear_scale_endpoint_perturbation (sample : IIDSample P ν)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t) (b : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ)*(b n ω-θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction a (max 0 (sample.obs i ω-b n ω)) t -
         scaleFraction a (max 0 (sample.obs i ω-θ)) t)) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure ν := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply jump_score_perturbation sample (fun e x ↦ scaleFraction a (max 0 (x-e)) t)
    θ b (fun _ ↦ (a*t)⁻¹) measurable_const (integrable_const _) (fun _ ↦ by positivity) _ hb
  intro x e
  rw [Real.norm_eq_abs, ← div_eq_mul_inv]
  apply (scaleFraction_residual_lipschitz ha ht (le_max_left _ _) (le_max_left _ _)).trans
  apply div_le_div_of_nonneg_right _ (by positivity)
  rw [← abs_neg (e-θ), show -(e-θ) = (x-e)-(x-θ) by ring]
  apply abs_sub_le_iff.2
  constructor <;> by_cases he : 0 ≤ x-e <;> by_cases hθ : 0 ≤ x-θ <;>
    (try rw [max_eq_right he]) <;> (try rw [max_eq_right hθ]) <;>
    (try rw [max_eq_left (le_of_not_ge he)]) <;>
    (try rw [max_eq_left (le_of_not_ge hθ)]) <;>
    linarith [le_abs_self ((x-e)-(x-θ)), neg_abs_le ((x-e)-(x-θ))]

omit [IsProbabilityMeasure P] in
/-- Consistency from high-probability sign brackets, allowing arbitrary
estimator values on vanishing-probability failure events. -/
theorem scale_root_consistency {u : ℕ → Ω → ℝ} {t : ℝ}
    (h : ∀ ε > 0, Tendsto (fun n ↦ P {ω | ¬ (t-ε < u n ω ∧ u n ω < t+ε)})
      atTop (𝓝 0)) : Consistent P u t := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h ε hε)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw
  change ε ≤ ‖u n ω-t‖ at hw
  rw [Real.norm_eq_abs] at hw
  change ¬ (t-ε < u n ω ∧ u n ω < t+ε)
  intro hh
  have hlt : |u n ω-t| < ε := abs_lt.mpr ⟨by linarith [hh.1], by linarith [hh.2]⟩
  exact (not_lt_of_ge hw) hlt

omit [IsProbabilityMeasure P] in
/-- A consistent root of a decreasing equation needs only pointwise
convergence at fixed scales on either side of the truth. The empirical
residual array may depend on the entire sample (for example a plug-in). -/
theorem scale_root_consistency_of_signs
    (z : (n : ℕ) → Ω → Fin n → ℝ) (u : ℕ → Ω → ℝ)
    {a t c : ℝ} (ha : 0 < a) (ht : 0 < t)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧
      (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)}) atTop (𝓝 0))
    (hleft : ∀ l, 0 < l → l < t → ∃ L > c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) l)/(n:ℝ))
        atTop (fun _ ↦ L))
    (hright : ∀ r, t < r → ∃ R < c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) r)/(n:ℝ))
        atTop (fun _ ↦ R)) :
    Consistent P u t := by
  apply scale_root_consistency
  intro ε hε
  let δ := min (t/2) (ε/2)
  have hd : 0 < δ := lt_min (by positivity) (by positivity)
  have hdt : δ ≤ t/2 := min_le_left _ _
  have hde : δ ≤ ε/2 := min_le_right _ _
  let l := t-δ
  let r := t+δ
  have hl : 0 < l := by dsimp [l]; linarith
  have hlt : l < t := by dsimp [l]; linarith
  have htr : t < r := by dsimp [r]; linarith
  obtain ⟨L,hL,hLm⟩ := hleft l hl hlt
  obtain ⟨R,hR,hRm⟩ := hright r htr
  have hL' := (tendstoInMeasure_iff_norm.mp hLm) (L-c) (sub_pos.mpr hL)
  have hR' := (tendstoInMeasure_iff_norm.mp hRm) (c-R) (sub_pos.mpr hR)
  have hsum := (hroot.add hL').add hR'
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let A := {ω | ¬ (0 < u n ω ∧ (∀ i, 0 ≤ z n ω i) ∧
    (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)}
  let B := {ω | L-c ≤ ‖(∑ i, scaleFraction a (z n ω i) l)/(n:ℝ)-L‖}
  let C := {ω | c-R ≤ ‖(∑ i, scaleFraction a (z n ω i) r)/(n:ℝ)-R‖}
  have hs : {ω | ¬ (t-ε < u n ω ∧ u n ω < t+ε)} ⊆ (A ∪ B) ∪ C := by
    intro ω hw
    by_contra h
    have hA : ω ∉ A := fun ha ↦ h (Or.inl (Or.inl ha))
    have hB : ω ∉ B := fun hb ↦ h (Or.inl (Or.inr hb))
    have hC : ω ∉ C := fun hc ↦ h (Or.inr hc)
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    have hh : 0 < u n ω ∧ (∀ i, 0 ≤ z n ω i) ∧
      (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c := not_not.mp hA
    have hbl : L-c > ‖(∑ i, scaleFraction a (z n ω i) l)/(n:ℝ)-L‖ :=
      lt_of_not_ge hB
    have hcr : c-R > ‖(∑ i, scaleFraction a (z n ω i) r)/(n:ℝ)-R‖ :=
      lt_of_not_ge hC
    rw [Real.norm_eq_abs] at hbl hcr
    have hbabs := abs_lt.mp hbl
    have hcabs := abs_lt.mp hcr
    have hb : (n:ℝ)*c < (∑ i, scaleFraction a (z n ω i) l) := by
      rw [mul_comm, ← lt_div_iff₀ hn']
      linarith [hbabs.1]
    have hc : (∑ i, scaleFraction a (z n ω i) r) < (n:ℝ)*c := by
      rw [mul_comm, ← div_lt_iff₀ hn']
      linarith [hcabs.2]
    have hbr := scaleFraction_root_bracket Finset.univ (z n ω) ha
      (fun i _ ↦ hh.2.1 i) hl (ht.trans htr) hh.1 hh.2.2 hb hc
    exact hw ⟨by dsimp [l] at hbr; linarith [hbr.1], by dsimp [r] at hbr; linarith [hbr.2]⟩
  calc
    _ ≤ P ((A ∪ B) ∪ C) := measure_mono hs
    _ ≤ P (A ∪ B) + P C := measure_union_le _ _
    _ ≤ P A + P B + P C := add_le_add_left (measure_union_le _ _) _

/-- A scalar influence expansion suffices: the score CLT and the joint
transfer are automatic. The law of the influence function determines the
reported-scale variance. -/
theorem jump_scalar_influence_joint (sample : IIDSample P ν) {θ f σ : ℝ}
    (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f))
    (g : ℝ → ℝ) (hg : Measurable g) (h2 : MemLp g 2 ν)
    (hm : ∫ x, g x ∂ν = 0)
    (m : EstimatorSequence Ω ℝ)
    (hexp : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    let := isProbabilityMeasure_expMeasure hf
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-θ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 Var[g; ν].toNNReal)) := by
  let : IsProbabilityMeasure ν := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let := isProbabilityMeasure_expMeasure hf
  let X : ℕ → Ω → ℝ := fun i ω ↦ g (sample.obs i ω)
  have hmean : (∫ ω, X 0 ω ∂P) = 0 :=
    ((sample.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hv : Var[X 0; P] = Var[g; ν] := by
    change Var[g ∘ sample.obs 0; P] = _
    rw [← variance_map hg.aemeasurable (sample.law 0).aemeasurable, (sample.law 0).map_eq]
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 Var[g; ν].toNNReal) := ⟨measurable_id.aemeasurable, by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((sample.law 0).memLp_comp h2)
    (sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg))
    (fun i ↦ (sample.identDistrib i 0).comp hg)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, X k ω -
      (n : ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  have hclt : TendstoInDistribution (normalizedScore sample g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g; ν].toNNReal) := by
    refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [normalizedScore, X, smul_eq_mul]
  have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate σ n) P :=
    ((m.measurable_estimate n).aemeasurable.sub_const σ).const_mul _
  have hj := jump_score_joint sample hf hslope g hg h2 hm hclt
  have hclt' := limit_of_sub_tendstoInMeasure hclt hmeas hexp
  exact ⟨jump_consistent_of_rootN_tight (boundedInProbability_of_limit hclt'),
    jump_joint_transfer hj (fun n ↦ ((aemeasurable_sampleMin sample n).sub_const θ).const_mul _)
      hmeas hexp⟩

/-- Half-Cauchy equation perturbation at the true scale. -/
theorem hcauchy_scale_score_plugin {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction 1 ((sample.obs i ω-sampleMin sample n ω)^2) (σ^2) -
         scaleFraction 1 ((sample.obs i ω-μ)^2) (σ^2))) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
  exact squared_scale_endpoint_perturbation sample one_pos (sq_pos_of_pos hσ) _
    (boundedInProbability_of_limit (hcauchy_endpoint_limit hσ sample))

/-- Held-shape half-t equation perturbation at the true scale. -/
theorem ht_scale_score_plugin {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction ν ((sample.obs i ω-sampleMin sample n ω)^2) (σ^2) -
         scaleFraction ν ((sample.obs i ω-μ)^2) (σ^2))) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ) by positivity)
  exact squared_scale_endpoint_perturbation sample hν (sq_pos_of_pos hσ) _
    (boundedInProbability_of_limit (ht_endpoint_limit hσ hν sample))

/-- Held-shape Pareto II equation perturbation in the clamped chart. -/
theorem pareto2_scale_score_plugin {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction 1 (max 0 (sample.obs i ω-sampleMin sample n ω)) σ -
         scaleFraction 1 (max 0 (sample.obs i ω-μ)) σ)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  exact linear_scale_endpoint_perturbation sample one_pos hσ _
    (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample))

end Asymptotics.Threshold

end
