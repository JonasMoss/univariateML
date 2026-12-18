module

public import Asymptotics.Families.TukeyWideGlobal
public import Asymptotics.Families.TukeyAliasScore
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyLambdaCompact
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyHeldLocationJump
import all Asymptotics.Threshold.Uniform
import all UnivariateML.Family.AE1TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-!
# Global localization at both uniform representations

## Deviations

The slice passes through the principal representation. For data generated
at shape two, the principal scale is half the generating scale. Attainment
holds with probability tending to one. No uniqueness or rate is assumed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold Frechet
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {μ σ l b : ℝ} {k : ℕ}

/-- Uniform truth expressed on the principal branch in physical coordinates. -/
def principal (μ b : ℝ) : V := WithLp.toLp 2 ![μ, b, 1]

theorem principal_mem (μ : ℝ) (hb : 0 < b) (e : Fin k ↪ Fin 3) :
    principal μ b ∈ trialDomain e := by
  unfold trialDomain
  split
  · exact ⟨hb, (by norm_num : (-1 : ℝ) ≤ 1), le_rfl⟩
  · exact ⟨hb, le_rfl⟩

theorem principal_law (μ : ℝ) (hs : 0 < σ) (hl : l = 1 ∨ l = 2) :
    boundedQuantileLaw μ σ l = law (principal μ (σ / l)) := by
  have hl' : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  let b := σ / l
  have hb : 0 < b := div_pos hs hl'
  have h2 : 0 < 2 * b := by positivity
  let f := fun u : ℝ ↦ (μ - b) + (2 * b) * u
  have hf : Measurable f := by unfold f; fun_prop
  have he : boundedQuantileLaw μ σ l = (volume.restrict (Ioo (0 : ℝ) 1)).map f := by
    unfold boundedQuantileLaw
    rw [show uniformLaw 0 1 = volume.restrict (Ioo (0 : ℝ) 1) by simp [uniformLaw]]
    congr 1
    funext u
    rw [UnivariateML.AE1TukeyLambda.uniform_quantile _ hl]
    unfold f b
    ring
  have hpre : f ⁻¹' Ioo (μ-b) (μ+b) = Ioo 0 1 := by
    ext u
    simp only [mem_preimage, mem_Ioo, f]
    constructor
    · intro h
      constructor
      · exact (mul_pos_iff_of_pos_left h2).mp (by linarith [h.1])
      · exact (mul_lt_mul_iff_right₀ h2).mp (by linarith [h.2])
    · intro h
      constructor
      · exact lt_add_of_pos_right _ (mul_pos h2 h.1)
      · linarith [mul_lt_mul_of_pos_left h.2 h2]
  have hm : volume.map f = ENNReal.ofReal (1 / (2*b)) • volume := by
    change volume.map ((fun z ↦ μ-b+z) ∘ (fun u ↦ (2*b)*u)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop), Real.map_volume_mul_left h2.ne',
      Measure.map_smul, map_add_left_eq_self, abs_of_pos (inv_pos.mpr h2), one_div]
    fun_prop
  have hp : principal μ b ∈ wideDomain := ⟨hb, le_rfl⟩
  have hden : (fun x ↦ ENNReal.ofReal (density x (principal μ b))) =
      (Icc (μ-b) (μ+b)).indicator (fun _ ↦ ENNReal.ofReal (1 / (2*b))) := by
    funext x
    rw [show density x (principal μ b) = (Icc (μ-b) (μ+b)).indicator
        (fun _ ↦ 1/(2*b)) x from congrFun (fitted_uniform_density hp rfl) x]
    by_cases hx : x ∈ Icc (μ-b) (μ+b) <;> simp [hx]
  rw [he, ← hpre, ← Measure.restrict_map hf measurableSet_Ioo, hm, Measure.restrict_smul,
    law, hden, withDensity_indicator measurableSet_Icc, withDensity_const,
    restrict_Ioo_eq_restrict_Icc]

/-- The sample values are unchanged by the conversion of the truth. -/
def principalSample (hs : 0 < σ) (hl : l = 1 ∨ l = 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) : IIDSample P (law (principal μ (σ / l))) :=
  ⟨s.obs, s.independent, fun i ↦ by rw [← principal_law μ hs hl]; exact s.law i⟩

private theorem positive_radius (hs : 0 < σ) (hl : l = 1 ∨ l = 2) : 0 < σ / l :=
  div_pos hs (by rcases hl with rfl | rfl <;> norm_num)

/-- Global attainment and consistency for both generating shapes, with the
same observations as in the score and gap laws. -/
theorem global_fit (hs : 0 < σ) (hl : l = 1 ∨ l = 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) (e : Fin k ↪ Fin 3) :
    let p := principal μ (σ / l)
    let L := fun x z ↦ logE x (slice e p z)
    let D := slice e p ⁻¹' trialDomain e
    (∃ m, ExtendedMaximizes s L D m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s L D m slack → Consistent P m.estimate (Held.freeTruth e p) :=
  slice_global e (principal_mem μ (positive_radius hs hl) e) (principalSample hs hl s)

/-- Uniform control of physical location, relative radius and inward shape,
with closed support at one and strictly interior observations below one. -/
structure Localized (μ b ε : ℝ) (n : ℕ) (X : ℕ → ℝ) (q : V) : Prop where
  shape : q 2 ∈ Ioc (0 : ℝ) 1
  inward : 1 - q 2 < ε
  location : |(q 0 - μ) / b| < ε
  radius : |(q 1 / q 2) / b - 1| < ε
  positive : ∀ i < n, 0 < density (X i) q
  supported : ∀ i < n, |X i - q 0| ≤ q 1 / q 2
  interior : q 2 < 1 → ∀ i < n, |X i - q 0| < q 1 / q 2

private theorem local_ball (μ : ℝ) (hb : 0 < b) {ε : ℝ} (he : 0 < ε) :
    ∃ r > 0, ∀ q ∈ Metric.ball (principal μ b) r, q ∈ wideDomain →
      ∀ (n : ℕ) (X : ℕ → ℝ), (⊥ : EReal) < ∑ i ∈ Finset.range n, logE (X i) q →
        Localized μ b ε n X q := by
  let p := principal μ b
  have h0 : p 0 = μ := rfl
  have h1 : p 1 = b := rfl
  have h2 : p 2 = 1 := rfl
  have hc (i : Fin 3) : ContinuousAt (fun q : V ↦ q i) p :=
    (PiLp.continuous_apply 2 _ i).continuousAt
  have hnear : ∀ᶠ q : V in 𝓝 p, 0 < q 2 ∧ 1 - q 2 < ε ∧
      |(q 0 - μ) / b| < ε ∧ |(q 1 / q 2) / b - 1| < ε := by
    have hd := (hc 1).div (hc 2) (by rw [h2]; norm_num)
    refine ((hc 2).eventually (lt_mem_nhds (by rw [h2]; exact one_pos : (0 : ℝ) < p 2))).and ?_
    refine ((continuousAt_const.sub (hc 2)).eventually (gt_mem_nhds ?_)).and ?_
    · simpa [h2] using he
    refine (((((hc 0).sub_const μ).div_const b).abs).eventually (gt_mem_nhds ?_)).and ?_
    · simpa [h0] using he
    exact (((hd.div_const b).sub_const 1).abs).eventually
      (gt_mem_nhds (by simpa [h1, h2, hb.ne'] using he))
  obtain ⟨r, hr, hsub⟩ := Metric.mem_nhds_iff.mp hnear
  refine ⟨r, hr, ?_⟩
  intro q hq hw n X hf
  obtain ⟨hq2, hi, hμ, hr'⟩ := hsub hq
  have hpos (i : ℕ) (hi : i < n) : 0 < density (X i) q := by
    refine lt_of_le_of_ne' (density_nonneg_wide hw _) ?_
    intro hz
    rw [← Finset.add_sum_erase _ _ (Finset.mem_range.mpr hi), logE, ite_eq_left hz,
      EReal.bot_add] at hf
    exact lt_irrefl _ hf
  refine ⟨⟨hq2, hw.2⟩, hi, hμ, hr', hpos, ?_, ?_⟩
  · intro i hi
    exact le_of_not_gt fun h ↦ (hpos i hi).ne'
      (positive_shape_off_support ⟨hw.1, by linarith, hw.2⟩ hq2 h)
  · intro hl i hi
    have hm : X i ∈ physical q '' Ioo 0 1 := by
      by_contra hn
      exact (hpos i hi).ne' (boundedCap_density_off_image hl
        (show q ∈ boundedCap (q 2) from ⟨hw, le_rfl⟩) hn)
    rw [physical_image_positive hw.1 hq2] at hm
    exact abs_lt.mpr ⟨by linarith [hm.1], by linarith [hm.2]⟩

/-- On one event of probability tending to one, all competitors within a
small fixed per-observation loss of truth lie in the specified neighborhood.
The competitor can depend arbitrarily on the data. -/
theorem localization (hs : 0 < σ) (hl : l = 1 ∨ l = 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) (e : Fin k ↪ Fin 3)
    {ε : ℝ} (he : 0 < ε) :
    let b := σ / l
    let p := principal μ b
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ q ∈ trialDomain e ∩ range (slice e p),
        extendedTotal s logE n ω p ≤ extendedTotal s logE n ω q + (((n : ℝ) * δ : ℝ) : EReal) →
        Localized μ b ε n (fun i ↦ s.obs i ω) q := by
  intro b p
  let t := principalSample hs hl s
  have hb := positive_radius hs hl
  have hp : p ∈ trialDomain e := principal_mem μ hb e
  have ht : ∀ᵐ x ∂law p, logE x p = (log (density x p) : EReal) := by
    filter_upwards [fitted_density_positive_ae (trialDomain_wide e hp)] with x hx
    exact ite_eq_right hx.ne'
  obtain ⟨r, hr, hloc⟩ := local_ball μ hb he
  obtain ⟨δ, hd, hex⟩ := trialDomain_excludes e hp t r hr
  obtain ⟨G, hG, hgap⟩ := hex.benchmark hd.le ht
  let A := {ω | ∀ i, logE (s.obs i ω) p = (log (density (s.obs i ω) p) : EReal)}
  have hA : P Aᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have ha := ht
    rw [← (t.law i).map_eq] at ha
    exact ae_of_ae_map (t.law i).aemeasurable ha
  refine ⟨δ, hd, fun n ↦ G n ∩ A, ?_, ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ ?_
    rw [compl_inter]
    exact (measure_union_le _ _).trans_eq (by rw [hA, add_zero])
  intro n ω hw q hq hc
  have hball : q ∈ Metric.ball p r := by
    by_contra hout
    exact (hgap n ω hw.1 q ⟨hq, hout⟩).not_ge hc
  apply hloc q hball (trialDomain_wide e hq.1)
  have hfin : ⊥ < extendedTotal s logE n ω p := by
    have ha : ∀ i, logE (s.obs i ω) p = (log (density (s.obs i ω) p) : EReal) := hw.2
    unfold extendedTotal
    simp_rw [ha]
    rw [← coe_sum_ereal]
    exact EReal.bot_lt_coe _
  change ⊥ < extendedTotal s logE n ω q
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  rw [hz, EReal.bot_add] at hc
  exact hfin.not_ge hc

/-- Free location forces both ends to touch. Held location forces at least
one contact. This condition is only imposed on the uniform branch. -/
def Contacts (e : Fin k ↪ Fin 3) (n : ℕ) (X : ℕ → ℝ) (q : V) : Prop :=
  let left := ∃ i < n, X i = q 0 - q 1
  let right := ∃ i < n, X i = q 0 + q 1
  (left ∨ right) ∧ (0 ∈ range e → left ∧ right)

private theorem uniform_total {n : ℕ} {X : ℕ → ℝ} {q : V} (hpos : 0 < q 1) (hu : q 2 = 1)
    (hx : ∀ i < n, |X i - q 0| ≤ q 1) :
    (∑ i ∈ Finset.range n, logE (X i) q) =
      (((n : ℝ) * log (1 / (2 * q 1)) : ℝ) : EReal) := by
  rw [show (n : ℝ) * log (1 / (2 * q 1)) =
    ∑ _i ∈ Finset.range n, log (1 / (2 * q 1)) by simp, coe_sum_ereal]
  apply Finset.sum_congr rfl
  intro i hi
  have hd : density (X i) q = 1 / (2 * q 1) := by
    simp [density, hu, hx i (Finset.mem_range.mp hi)]
  rw [logE, hd, ite_eq_right (by positivity)]

/-- A smaller enclosing interval would improve a uniform maximum.
The comparison only changes location when that coordinate is free. -/
theorem uniform_contacts {n : ℕ} (hn : 0 < n) {e : Fin k ↪ Fin 3} (hs : 1 ∈ range e)
    {X : ℕ → ℝ} {p q : V} (hq : q ∈ trialDomain e ∩ range (slice e p))
    (hm : IsMaxOn (fun w ↦ ∑ i ∈ Finset.range n, logE (X i) w)
      (trialDomain e ∩ range (slice e p)) q)
    (hu : q 2 = 1) (hx : ∀ i < n, |X i - q 0| ≤ q 1) :
    Contacts e n X q := by
  have hq1 := (trialDomain_wide e hq.1).1
  have minimal (m : ℝ) (r : ℝ) (hr : 0 < r) (he : 0 ∉ range e → m = q 0)
      (h : ∀ i < n, |X i - m| ≤ r) : q 1 ≤ r := by
    let w := principal m r
    have hw : w ∈ range (slice e p) := by
      have hrq := hq.2
      rw [slice, Held.chart_range] at hrq ⊢
      intro i hi
      fin_cases i
      · exact (he hi).trans (hrq 0 hi)
      · exact (hi hs).elim
      · exact hu.symm.trans (hrq 2 hi)
    have hcmp : (∑ i ∈ Finset.range n, logE (X i) w) ≤
        ∑ i ∈ Finset.range n, logE (X i) q :=
      hm (show w ∈ trialDomain e ∩ range (slice e p) from ⟨principal_mem m hr e, hw⟩)
    rw [uniform_total (q := w) hr rfl h, uniform_total hq1 hu hx, EReal.coe_le_coe_iff] at hcmp
    by_contra! hlt
    have ht : 1 / (2 * q 1) < 1 / (2 * r) :=
      one_div_lt_one_div_of_lt (by positivity) (by linarith)
    exact (mul_lt_mul_of_pos_left (Real.log_lt_log (by positivity) ht)
      (Nat.cast_pos.mpr hn : 0 < (n : ℝ))).not_ge hcmp
  obtain ⟨a, ha, hmin⟩ := Finset.exists_min_image (Finset.range n) X
    ⟨0, Finset.mem_range.mpr hn⟩
  obtain ⟨c, hc, hmax⟩ := Finset.exists_max_image (Finset.range n) X
    ⟨0, Finset.mem_range.mpr hn⟩
  have ha' := Finset.mem_range.mp ha
  have hc' := Finset.mem_range.mp hc
  have hl := (abs_le.mp (hx a ha')).1
  have hr := (abs_le.mp (hx c hc')).2
  have hac := hmin c hc
  constructor
  · by_cases hleft : X a = q 0 - q 1
    · exact Or.inl ⟨a, ha', hleft⟩
    right
    refine ⟨c, hc', ?_⟩
    by_contra hright
    let d := max (q 0 - X a) (X c - q 0)
    have hd : d < q 1 := max_lt (by grind) (by grind)
    have hd0 : 0 ≤ d := by
      unfold d
      grind
    have h := minimal (q 0) ((d + q 1)/2) (by positivity) (fun _ ↦ rfl) (by
      intro i hi
      have hi' := Finset.mem_range.mpr hi
      have h1 : q 0 - X a ≤ d := le_max_left _ _
      have h2 : X c - q 0 ≤ d := le_max_right _ _
      exact abs_le.mpr ⟨by linarith [hmin i hi'], by linarith [hmax i hi']⟩)
    linarith
  · intro hfree
    let d := (X c - X a)/2
    have hd : d ≤ q 1 := by unfold d; linarith
    have hd0 : 0 ≤ d := by unfold d; linarith
    have h := minimal ((X a + X c)/2) ((d + q 1)/2) (by positivity)
      (fun h ↦ (h hfree).elim) (by
        intro i hi
        have hi' := Finset.mem_range.mpr hi
        unfold d at *
        exact abs_le.mpr ⟨by linarith [hmin i hi'], by linarith [hmax i hi']⟩)
    unfold d at h
    exact ⟨⟨a, ha', by linarith⟩, ⟨c, hc', by linarith⟩⟩

/-- Simultaneous conclusion for every global maximizer in physical coordinates. -/
theorem all_global (hs : 0 < σ) (hl : l = 1 ∨ l = 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) (e : Fin k ↪ Fin 3)
    (hscale : 1 ∈ range e) {ε : ℝ} (he : 0 < ε) :
    let b := σ / l
    let p := principal μ b
    let D := trialDomain e ∩ range (slice e p)
    let wins := fun n ω q ↦ q ∈ D ∧ IsMaxOn (extendedTotal s logE n ω) D q
    Tendsto (fun n ↦ P {ω | ¬ ((∃ q, wins n ω q) ∧
      ∀ q, wins n ω q → Localized μ b ε n (fun i ↦ s.obs i ω) q ∧
        (q 2 = 1 → Contacts e n (fun i ↦ s.obs i ω) q))}) atTop (𝓝 0) := by
  intro b p D wins
  obtain ⟨δ, hd, G, hG, hloc⟩ := localization hs hl s e he
  obtain ⟨m, hm⟩ := (global_fit hs hl s e).1
  have hlim := hG.add hm
  rw [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hbad
  by_contra hout
  obtain ⟨hg, hmax⟩ := not_or.mp hout
  have hw : ω ∈ G n := not_not.mp hg
  have hfit : m.estimate n ω ∈ slice e p ⁻¹' trialDomain e ∧
      IsMaxOn (fun z ↦ extendedTotal s logE n ω (slice e p z))
        (slice e p ⁻¹' trialDomain e) (m.estimate n ω) := not_not.mp hmax
  apply hbad
  constructor
  · refine ⟨slice e p (m.estimate n ω), ⟨hfit.1, _, rfl⟩, ?_⟩
    rintro _ ⟨hz, z, rfl⟩
    exact hfit.2 hz
  intro q hq
  have hp : p ∈ D := ⟨principal_mem μ (positive_radius hs hl) e,
    Held.freeTruth e p, by simp [slice, Held.chart]⟩
  have hc : extendedTotal s logE n ω p ≤ extendedTotal s logE n ω q := hq.2 hp
  have ha := hloc n ω hw q hq.1
    (hc.trans (le_add_of_nonneg_right (EReal.coe_nonneg.mpr
      (mul_nonneg (Nat.cast_nonneg n) hd.le))))
  refine ⟨ha, fun hu ↦ uniform_contacts hn hscale hq.1 hq.2 hu ?_⟩
  intro i hi
  simpa only [hu, div_one] using ha.supported i hi

end Asymptotics.TukeyLambdaRegular.Alias
end
end
