module

public import Asymptotics.Families.TukeyPositiveConcave
public import Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-!
# Fixed-shape Tukey likelihood uniqueness

The coordinates (1/σ, μ/σ) make every standardized residual affine. For
shape in [0,1) the finite-likelihood region is convex in these coordinates.
Strict concavity comes from log inverse scale and the log density of each
standardized residual. Fixing either location or scale preserves convexity.

## Deviations

The deterministic result assumes a nonempty sample and a finite reference
likelihood. It proves uniqueness conditional on attainment. The probabilistic
result takes attainment with high probability from the estimator hypothesis.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix

namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes coe_sum_ereal)
open UnivariateML.TLHeldScale (Q)

noncomputable def standardized (l : ℝ) : V := !₂[0, 1, l]

def inverseDomain (l : ℝ) (n : ℕ) (x : ℕ → ℝ) : Set (ℝ × ℝ) :=
  {q | 0 < q.1 ∧ ∀ i ∈ Finset.range n, q.1 * x i - q.2 ∈ physical (standardized l) '' Ioo 0 1}

noncomputable def inverseLogLik (l : ℝ) (n : ℕ) (x : ℕ → ℝ) (q : ℝ × ℝ) : ℝ :=
  ∑ i ∈ Finset.range n, (log q.1 + log (density (q.1 * x i - q.2) (standardized l)))

private theorem mix_residual (p q : ℝ × ℝ) (x u v : ℝ) :
    (u • p + v • q).1 * x - (u • p + v • q).2 =
      u • (p.1 * x - p.2) + v • (q.1 * x - q.2) := by
  change (u * p.1 + v * q.1) * x - (u * p.2 + v * q.2) =
    u * (p.1 * x - p.2) + v * (q.1 * x - q.2)
  ring

theorem strictConcaveOn_inverseLogLik {l : ℝ} (hl : 0 ≤ l) (hu : l < 1)
    {n : ℕ} (hn : 0 < n) (x : ℕ → ℝ) :
    StrictConcaveOn ℝ (inverseDomain l n x) (inverseLogLik l n x) := by
  have hg := strictConcaveOn_log_density (p := standardized l) zero_lt_one hl hu
  constructor
  · intro p hp q hq u v hu hv huv
    refine ⟨convex_Ioi (0 : ℝ) hp.1 hq.1 hu hv huv, ?_⟩
    intro i hi
    rw [mix_residual]
    exact hg.1 (hp.2 i hi) (hq.2 i hi) hu hv huv
  intro p hp q hq hpq u v hu hv huv
  simp only [inverseLogLik, smul_eq_mul, Finset.mul_sum, ← Finset.sum_add_distrib]
  refine Finset.sum_lt_sum_of_nonempty ⟨0, Finset.mem_range.mpr hn⟩ ?_
  intro i hi
  rw [mix_residual]
  have hlog := strictConcaveOn_log_Ioi.concaveOn.2 hp.1 hq.1 hu.le hv.le huv
  change u * log p.1 + v * log q.1 ≤ log (u • p + v • q).1 at hlog
  simp only [smul_eq_mul]
  by_cases ha : p.1 = q.1
  · have hr : p.1 * x i - p.2 ≠ q.1 * x i - q.2 := by
      rw [ha]
      exact fun h ↦ hpq (Prod.ext ha (by linarith))
    have hs := hg.2 (hp.2 i hi) (hq.2 i hi) hr hu hv huv
    simp only [smul_eq_mul] at hs
    linarith only [hs, hlog]
  · have hs := strictConcaveOn_log_Ioi.2 hp.1 hq.1 ha hu hv huv
    change u * log p.1 + v * log q.1 < log (u • p + v • q).1 at hs
    have hw := hg.concaveOn.2 (hp.2 i hi) (hq.2 i hi) hu.le hv.le huv
    simp only [smul_eq_mul] at hw
    linarith only [hs, hw]

private noncomputable def encode (p : V) : ℝ × ℝ := ((p 1)⁻¹, p 0 / p 1)

private theorem residual_eq {p : V} (hp : p ∈ fitDomain) {l : ℝ} (hpl : p 2 = l)
    (u x : ℝ) :
    physical (standardized l) u = (encode p).1 * x - (encode p).2 ↔ physical p u = x := by
  change 0 + 1 * Q l u = (p 1)⁻¹ * x - p 0 / p 1 ↔ p 0 + p 1 * Q (p 2) u = x
  rw [hpl, zero_add, one_mul, inv_mul_eq_div, ← sub_div, eq_div_iff hp.1.ne']
  constructor <;> intro h <;> linarith

private theorem inverseDomain_of_finite {p : V} (hp : p ∈ fitDomain)
    {l : ℝ} (hu : l < 1) (hpl : p 2 = l) {n : ℕ} {x : ℕ → ℝ}
    (hf : ⊥ < ∑ i ∈ Finset.range n, logE (x i) p) : encode p ∈ inverseDomain l n x := by
  refine ⟨inv_pos.mpr hp.1, ?_⟩
  intro i hi
  have hx : x i ∈ physical p '' Ioo 0 1 := by
    by_contra h
    have hz := boundedCap_density_off_image hu ⟨fit_wide hp, hpl.le⟩ h
    rw [← Finset.add_sum_erase _ _ hi, logE, ite_eq_left hz, EReal.bot_add] at hf
    exact lt_irrefl _ hf
  obtain ⟨u, hmem, he⟩ := hx
  exact ⟨u, hmem, (residual_eq hp hpl u _).mpr he⟩

private theorem sum_eq_inverse {p : V} (hp : p ∈ fitDomain)
    {l : ℝ} (hpl : p 2 = l) {n : ℕ} {x : ℕ → ℝ}
    (hd : encode p ∈ inverseDomain l n x) :
    ∑ i ∈ Finset.range n, logE (x i) p = (inverseLogLik l n x (encode p) : EReal) := by
  rw [inverseLogLik, coe_sum_ereal]
  refine Finset.sum_congr rfl ?_
  intro i hi
  obtain ⟨u, hmem, he⟩ := hd.2 i hi
  have he' := (residual_eq hp hpl u _).mp he
  have hs : standardized l ∈ fitDomain := ⟨zero_lt_one, hpl ▸ hp.2⟩
  have hw := density_graph_pos hp hmem
  rw [← he, ← he', logE, ite_eq_right hw.ne', density_on_graph hp hmem, density_on_graph hs hmem]
  rw [density_on_graph hp hmem] at hw
  have hw' := pos_of_mul_pos_left (show 0 < UnivariateML.LocScaleTukeyLambda.weight (p 2) u *
      (p 1)⁻¹ by rwa [← div_eq_mul_inv]) (inv_nonneg.mpr hp.1.le)
  change ((log _ : ℝ) : EReal) =
    ((log (p 1)⁻¹ + log (UnivariateML.LocScaleTukeyLambda.weight l u / 1) : ℝ) : EReal)
  rw [log_div hw'.ne' hp.1.ne', log_inv, hpl, div_one, sub_eq_neg_add]

variable {k : ℕ} {p : V} {e : Fin k ↪ Fin 3}
  {y z : EuclideanSpace ℝ (Fin k)}

private theorem eq_of_encode (he : 2 ∉ range e)
    (hz : slice e p z ∈ fitDomain)
    (heq : encode (slice e p y) = encode (slice e p z)) : y = z := by
  have h1 : slice e p y 1 = slice e p z 1 := inv_injective (congrArg Prod.fst heq)
  have h0 : slice e p y 0 / slice e p y 1 = slice e p z 0 / slice e p z 1 :=
    congrArg Prod.snd heq
  rw [h1, div_left_inj₀ hz.1.ne'] at h0
  have h : slice e p y = slice e p z := by
    ext i
    fin_cases i
    · exact h0
    · exact h1
    · exact (Held.chart_held e p y he).trans (Held.chart_held e p z he).symm
  ext i
  exact (Held.chart_free e p y i).symm.trans
    ((congrArg (fun v : V ↦ v (e i)) h).trans (Held.chart_free e p z i))

private theorem midpoint_in_slice {s : ℝ × ℝ} (hp : p ∈ fitDomain)
    (hs : 0 < s.1)
    (hm : s = (1 / 2 : ℝ) • encode (slice e p y) + (1 / 2 : ℝ) • encode (slice e p z)) :
    ∃ t, slice e p t ∈ fitDomain ∧ encode (slice e p t) = s := by
  let w : V := !₂[s.2 / s.1, s.1⁻¹, p 2]
  have hw : w ∈ range (slice e p) := by
    rw [slice, Held.chart_range]
    intro i hi
    have hq : slice e p y i = p i := Held.chart_held e p y hi
    have hr : slice e p z i = p i := Held.chart_held e p z hi
    fin_cases i
    · change slice e p y 0 = p 0 at hq
      change slice e p z 0 = p 0 at hr
      change s.2 / s.1 = p 0
      rw [div_eq_iff hs.ne', hm]
      change 1 / 2 * (slice e p y 0 / slice e p y 1) + 1 / 2 * (slice e p z 0 / slice e p z 1) =
        p 0 * (1 / 2 * (slice e p y 1)⁻¹ + 1 / 2 * (slice e p z 1)⁻¹)
      rw [hq, hr]
      ring
    · change slice e p y 1 = p 1 at hq
      change slice e p z 1 = p 1 at hr
      change s.1⁻¹ = p 1
      rw [hm]
      change (1 / 2 * (slice e p y 1)⁻¹ + 1 / 2 * (slice e p z 1)⁻¹)⁻¹ = p 1
      rw [hq, hr, show 1 / 2 * (p 1)⁻¹ + 1 / 2 * (p 1)⁻¹ = (p 1)⁻¹ by ring, inv_inv]
    · rfl
  obtain ⟨t, ht⟩ := hw
  refine ⟨t, ?_⟩
  rw [ht]
  refine ⟨⟨inv_pos.mpr hs, hp.2⟩, Prod.ext (inv_inv s.1) ?_⟩
  change s.2 / s.1 / s.1⁻¹ = s.2
  field_simp [hs.ne']

/-- On every fixed-shape slice, a nonempty sample with a finite reference
likelihood has at most one global maximizer, including all support constraints. -/
theorem fixed_shape_eq_of_isMaxOn (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1)
    (he : 2 ∉ range e) {n : ℕ} (hn : 0 < n) {x : ℕ → ℝ}
    (hf : ⊥ < ∑ i ∈ Finset.range n, logE (x i) p)
    (hy : y ∈ slice e p ⁻¹' fitDomain ∧ IsMaxOn
      (fun q ↦ ∑ i ∈ Finset.range n, logE (x i) (slice e p q)) (slice e p ⁻¹' fitDomain) y)
    (hz : z ∈ slice e p ⁻¹' fitDomain ∧ IsMaxOn
      (fun q ↦ ∑ i ∈ Finset.range n, logE (x i) (slice e p q)) (slice e p ⁻¹' fitDomain) z) :
    y = z := by
  have hp : p ∈ fitDomain := ⟨hs, by linarith, hu.le⟩
  have hp' : p ∈ range (slice e p) := by
    rw [slice, Held.chart_range]
    exact fun _ _ ↦ rfl
  obtain ⟨b, hb⟩ := hp'
  have hb' : b ∈ slice e p ⁻¹' fitDomain := by rwa [mem_preimage, hb]
  rw [← hb] at hf
  have hshape (t) : slice e p t 2 = p 2 := Held.chart_held e p t he
  have dy := inverseDomain_of_finite (p := slice e p y) hy.1 hu (hshape y)
    (hf.trans_le (hy.2 hb'))
  have dz := inverseDomain_of_finite (p := slice e p z) hz.1 hu (hshape z)
    (hf.trans_le (hz.2 hb'))
  apply eq_of_encode he hz.1
  by_contra hne
  have hc := strictConcaveOn_inverseLogLik hl hu hn x
  have hh : (0 : ℝ) < 1 / 2 := by norm_num
  have hsum : (1 / 2 : ℝ) + 1 / 2 = 1 := by norm_num
  have hd := hc.1 dy dz hh.le hh.le hsum
  obtain ⟨t, ht, ht'⟩ := midpoint_in_slice hp hd.1 rfl
  have hlt := hc.2 dy dz hne hh hh hsum
  rw [← ht'] at hd hlt
  have hty := hy.2 (show t ∈ slice e p ⁻¹' fitDomain from ht)
  have htz := hz.2 (show t ∈ slice e p ⁻¹' fitDomain from ht)
  simp only [mem_ofPred_eq] at hty htz
  rw [sum_eq_inverse ht (hshape t) hd, sum_eq_inverse hy.1 (hshape y) dy,
    EReal.coe_le_coe_iff] at hty
  rw [sum_eq_inverse ht (hshape t) hd, sum_eq_inverse hz.1 (hshape z) dz,
    EReal.coe_le_coe_iff] at htz
  simp only [smul_eq_mul] at hlt
  linarith only [hty, htz, hlt]

/-- For a finite sample in the reference support, any exact maximizer is unique. -/
theorem fixed_shape_sample_unique (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1)
    (he : 2 ∉ range e) {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, x i ∈ physical p '' Ioo 0 1)
    (hy : y ∈ slice e p ⁻¹' fitDomain ∧ IsMaxOn
      (fun q ↦ ∑ i, logE (x i) (slice e p q)) (slice e p ⁻¹' fitDomain) y) :
    ∃! z, z ∈ slice e p ⁻¹' fitDomain ∧ IsMaxOn
      (fun q ↦ ∑ i, logE (x i) (slice e p q)) (slice e p ⁻¹' fitDomain) z := by
  let a (i : ℕ) := if h : i < n then x ⟨i, h⟩ else 0
  have heq (q : V) :
      ∑ i ∈ Finset.range n, logE (a i) q = ∑ i, logE (x i) q := by
    rw [← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦ by simp [a, i.isLt]
  have hp : p ∈ fitDomain := ⟨hs, by linarith, hu.le⟩
  have hf : ⊥ < ∑ i ∈ Finset.range n, logE (a i) p := by
    have hf' (i : Fin n) : logE (x i) p = (log (density (x i) p) : EReal) := by
      obtain ⟨u, hmem, hi⟩ := hx i
      rw [← hi, logE, ite_eq_right (density_graph_pos hp hmem).ne']
    rw [heq]
    simp only [hf', ← coe_sum_ereal]
    exact EReal.bot_lt_coe _
  refine ⟨y, hy, fun z hz ↦ fixed_shape_eq_of_isMaxOn hs hl hu he hn hf ?_ ?_⟩
  · simpa only [heq] using hz
  · simpa only [heq] using hy

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- With shape held in [0,1), exact maximization with probability tending to one
implies a unique extended-likelihood maximizer with probability tending to one. -/
theorem fixed_shape_unique (hs : 0 < p 1) (hl : 0 ≤ p 2) (hu : p 2 < 1)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 3) (he : 2 ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' fitDomain) m) :
    Tendsto (fun n ↦ P {w | ¬ ∃! z, z ∈ slice e p ⁻¹' fitDomain ∧
      IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, logE (s.obs i w) (slice e p q))
        (slice e p ⁻¹' fitDomain) z}) atTop (𝓝 0) := by
  have hp : p ∈ fitDomain := ⟨hs, by linarith, hu.le⟩
  have hcap : p ∈ boundedCap (p 2) := ⟨fit_wide hp, le_rfl⟩
  have hAE : ∀ᵐ w ∂P, ∀ i, 0 < density (s.obs i w) p :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p := fun x ↦ 0 < density x p)
      (measurableSet_lt measurable_const
        (boundedCap_fixed_density_continuous hu hcap).measurable).mem).mpr
          (boundedCap_density_positive_ae hu hcap)
  unfold ExtendedMaximizes at hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [hAE] with w hw
  intro h hfit
  have hf : ⊥ < ∑ i ∈ Finset.range n, logE (s.obs i w) p := by
    have heq (i : ℕ) : logE (s.obs i w) p = (log (density (s.obs i w) p) : EReal) :=
      ite_eq_right (hw i).ne'
    simp only [heq, ← coe_sum_ereal]
    exact EReal.bot_lt_coe _
  exact h ⟨_, hfit, fun z hz ↦ fixed_shape_eq_of_isMaxOn hs hl hu he hn
    (x := fun i ↦ s.obs i w) hf hz hfit⟩

end Asymptotics.TukeyLambdaRegular

end
