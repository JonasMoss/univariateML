module

public import Asymptotics.Threshold.JumpReduction
public import Asymptotics.Basic.ExtendedArgmax
public import Asymptotics.Face.BoundProbability
import all Asymptotics.Threshold.JumpReduction
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Joint maximum likelihood at an included lower endpoint

For decreasing excess log likelihoods the endpoint must be the sample
minimum. Selection on the shifted sample keeps the zero excess. A unique
nuisance optimum on samples with just one zero supplies a measurable
joint estimator and eventual almost sure uniqueness for atomless data.

## Deviations

The nuisance domain is fixed. The endpoint can be any real lower bound
of the observations. The likelihood must be finite at zero excess.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Threshold

/-- Unit Weibull shape gives the exponential law with the original rate. -/
theorem weibull_one {r : ℝ} (hr : 0 < r) :
    weibullExtremeLaw r 1 = expMeasure r := by
  let := weibullExtremeLaw_probability (α := 1) hr
  let := isProbabilityMeasure_expMeasure hr
  apply Measure.eq_of_cdf
  ext t
  rw [cdf_eq_real, cdf_eq_real, ← compl_Ioi, probReal_compl_eq_one_sub measurableSet_Ioi,
    probReal_compl_eq_one_sub measurableSet_Ioi, weibullExtremeLaw_tail hr one_pos,
    exp_tail hr, Real.rpow_one]

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

/-- The log likelihood on the full inclusive feasible set. A constant
independent of the two free parameters may be omitted. -/
def ContactFit {n : ℕ} (x : Fin n → ℝ) (ell : ℝ → E → ℝ) (D : Set E) (a : ℝ × E) : Prop :=
  let S := {b : ℝ × E | (∀ i, b.1 ≤ x i) ∧ b.2 ∈ D}
  a ∈ S ∧ IsMaxOn (fun b ↦ ∑ i, ell (x i - b.1) b.2) S a

theorem contact_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {ell : ℝ → E → ℝ} {D : Set E}
    (hd : ∀ q ∈ D, StrictAntiOn (fun y ↦ ell y q) (Ici 0)) (a : ℝ × E) :
    let b := UnivariateML.Endpoint.sampleMin hn x
    ContactFit x ell D a ↔ a.1 = b ∧ a.2 ∈ D ∧
      IsMaxOn (fun q ↦ ∑ i, ell (x i - b) q) D a.2 := by
  intro b
  have atMin (q) (hq : q ∈ D) := (jump_endpoint_argmax hn x (hd q hq) b).mpr rfl
  constructor
  · rintro ⟨⟨ha, hq⟩, hm⟩
    have he : a.1 = b := (jump_endpoint_argmax hn x (hd _ hq) a.1).mp
      ⟨ha, isMaxOn_iff.mpr fun z hz ↦ hm (show (z, a.2) ∈
        {c : ℝ × E | (∀ i, c.1 ≤ x i) ∧ c.2 ∈ D} from ⟨hz, hq⟩)⟩
    refine ⟨he, hq, isMaxOn_iff.mpr fun q h ↦ ?_⟩
    have hle := isMaxOn_iff.mp hm (b, q) ⟨(atMin q h).1, h⟩
    simpa only [he] using hle
  · rintro ⟨he, hq, hm⟩
    refine ⟨⟨he.symm ▸ (atMin _ hq).1, hq⟩, isMaxOn_iff.mpr ?_⟩
    rintro ⟨z, q⟩ ⟨hz, h⟩
    simpa only [he] using ((atMin q h).2 hz).trans (hm h)

/-- Compare against every threshold, including those outside the support.
The omitted constant in the log criterion is the same for every trial. -/
theorem contact_product_iff {n : ℕ} (x : Fin n → ℝ) {ell : ℝ → ℝ → ℝ}
    {F : ℝ × ℝ → ℝ} {c : ℝ}
    (hgood : ∀ b : ℝ × ℝ, 0 < b.2 → (∀ i, b.1 ≤ x i) →
      F b = Real.exp (∑ i, ell (x i - b.1) b.2 + c))
    (hbad : ∀ b : ℝ × ℝ, ¬ (∀ i, b.1 ≤ x i) → F b = 0)
    (a : ℝ × ℝ) :
    ContactFit x ell (Ioi 0) a ↔ 0 < a.2 ∧ IsMaxOn F {b | 0 < b.2} a := by
  constructor
  · rintro ⟨⟨ha, hp⟩, hm⟩
    refine ⟨hp, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
    rw [hgood a hp ha]
    by_cases h : ∀ i, b.1 ≤ x i
    · rw [hgood b hb h, Real.exp_le_exp, add_le_add_iff_right]
      exact isMaxOn_iff.mp hm b ⟨h, hb⟩
    · rw [hbad b h]
      exact (Real.exp_pos _).le
  · rintro ⟨hp, hm⟩
    have ha : ∀ i, a.1 ≤ x i := by
      by_contra h
      obtain ⟨v, hv⟩ := (Set.finite_range x).bddBelow
      have hle := isMaxOn_iff.mp hm (v, a.2) hp
      rw [hbad a h, hgood (v, a.2) hp (fun i ↦ hv (mem_range_self i))] at hle
      exact (Real.exp_pos _).not_ge hle
    refine ⟨⟨ha, hp⟩, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
    have hle := isMaxOn_iff.mp hm b hb.2
    rw [hgood a hp ha, hgood b hb.2 hb.1, Real.exp_le_exp, add_le_add_iff_right] at hle
    exact hle

/-- On the positive cone of data vectors select a maximizer whenever
attained. Truncation at zero extends the selector to arbitrary inputs. -/
theorem select_excess [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    {ell : ℝ → E → ℝ} {D : Set E} (hD : IsSigmaCompact D) (hne : D.Nonempty)
    (hc : ContinuousOn (Function.uncurry ell) (Ici 0 ×ˢ D)) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → E, Measurable f ∧ ∀ y, (∀ i, 0 ≤ y i) →
      (∃ q ∈ D, IsMaxOn (fun z ↦ ∑ i, ell (y i) z) D q) →
        f y ∈ D ∧ IsMaxOn (fun z ↦ ∑ i, ell (y i) z) D (f y) := by
  let F := fun (y : Fin n → ℝ) (q : E) ↦ ((∑ i, ell (max 0 (y i)) q : ℝ) : EReal)
  have hu (K : Set E) (hk : K ⊆ D) (_ : IsCompact K) (_ : K.Nonempty) :
      UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ K) := by
    apply ContinuousOn.upperSemicontinuousOn
    apply continuous_coe_real_ereal.comp_continuousOn
    apply continuousOn_finsetSum
    intro i _
    exact hc.comp (f := fun p : (Fin n → ℝ) × E ↦ (max 0 (p.1 i), p.2))
      (by fun_prop) (fun p hp ↦ ⟨le_max_left _ _, hk hp.2⟩)
  obtain ⟨f, hf, hm⟩ := exists_measurable_argmax_when_attained hD hne hu
  refine ⟨f, hf, fun y hy hex ↦ ?_⟩
  have h := hm y
  simp only [F, max_eq_right (hy _), isMaxOn_iff, EReal.coe_le_coe_iff] at h
  simp only [isMaxOn_iff] at hex ⊢
  exact ⟨h.1, h.2 hex⟩

variable [IsProbabilityMeasure P]

/-- All observations of an atomless iid sequence are distinct almost surely. -/
theorem ae_injective_obs [NullSingletonClass ν] (s : IIDSample P ν) :
    ∀ᵐ w ∂P, Function.Injective (fun i ↦ s.obs i w) := by
  let := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have h : ∀ᵐ w ∂P, ∀ i j, i ≠ j → s.obs i w ≠ s.obs j w := by
    refine ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ ?_
    by_cases hij : i = j
    · simp [hij]
    simp only [hij, ne_eq, not_false_eq_true, true_implies]
    let D := {p : ℝ × ℝ | p.1 = p.2}
    have hD : MeasurableSet D := (isClosed_eq continuous_fst continuous_snd).measurableSet
    have hnull : (ν.prod ν) D = 0 := by
      apply Measure.measure_prod_null_of_ae_null hD
      exact ae_of_all _ fun x ↦ by
        change ν (Prod.mk x ⁻¹' D) = 0
        rw [show Prod.mk x ⁻¹' D = {x} by ext y; simp [D, eq_comm], measure_singleton]
    have hi := (s.independent.indepFun hij).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq, (s.law j).map_eq] at hi
    rw [ae_iff]
    simp only [not_not]
    rw [← hnull, ← hi, Measure.map_apply_of_aemeasurable
      ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD]
    rfl
  exact h.mono fun w hw i j he ↦ by_contra fun hij ↦ hw i j hij he

/-- Unique maximization once the nuisance fit exists uniquely on
all nonnegative samples with a unique zero. -/
theorem contact_rule [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    [NullSingletonClass ν] (s : IIDSample P ν)
    {ell : ℝ → E → ℝ} {D : Set E} (hD : IsSigmaCompact D) (hne : D.Nonempty)
    (hc : ContinuousOn (Function.uncurry ell) (Ici 0 ×ˢ D))
    (hd : ∀ q ∈ D, StrictAntiOn (fun y ↦ ell y q) (Ici 0))
    (hu : ∀ᶠ n in atTop, ∀ y : Fin n → ℝ, (∀ i, 0 ≤ y i) → (∃! i, y i = 0) →
      ∃! q, q ∈ D ∧ IsMaxOn (fun z ↦ ∑ i, ell (y i) z) D q) :
    ∃ m : EstimatorSequence Ω (ℝ × E), ∀ᶠ n in atTop, ∀ᵐ w ∂P, ∀ a,
      ContactFit (fun i : Fin n ↦ s.obs i w) ell D a ↔ a = m.estimate n w := by
  choose f hf hfit using select_excess hD hne hc
  let Y := fun (n : ℕ) (w : Ω) (i : Fin n) ↦ s.obs i w - sampleMin s n w
  have hY (n) : AEMeasurable (Y n) P := AEMeasurable.of_eval
    fun i ↦ (s.law i).aemeasurable.sub (aemeasurable_sampleMin s n)
  let r := fun n w ↦ (sampleMin s n w, f n (Y n w))
  have hr (n) : AEMeasurable (r n) P :=
    (aemeasurable_sampleMin s n).prodMk ((hf n).comp_aemeasurable (hY n))
  refine ⟨⟨fun n ↦ (hr n).mk (r n), fun n ↦ (hr n).measurable_mk⟩, ?_⟩
  filter_upwards [hu, eventually_gt_atTop (0 : ℕ)] with n hn hn'
  filter_upwards [ae_injective_obs s, (hr n).ae_eq_mk] with w hi he
  let x := fun i : Fin n ↦ s.obs i w
  have hmin := sampleMin_eq_fin s hn' w
  have hy (i) : 0 ≤ Y n w i := by
    apply sub_nonneg.mpr
    rw [hmin]
    exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  have hz : ∃! i, Y n w i = 0 := by
    obtain ⟨i, _, hx⟩ := Finset.mem_image.mp
      (Finset.min'_mem (Finset.univ.image x) (by
        let : Nonempty (Fin n) := Fin.pos_iff_nonempty.mp hn'
        exact Finset.univ_nonempty.image _))
    have hj : s.obs i w = sampleMin s n w := hx.trans hmin.symm
    refine ⟨i, sub_eq_zero.mpr hj, ?_⟩
    intro j hj'
    exact Fin.ext (hi ((sub_eq_zero.mp hj').trans hj.symm))
  obtain ⟨q, hq, huniq⟩ := hn (Y n w) hy hz
  have hfq := huniq _ (hfit n (Y n w) hy ⟨q, hq⟩)
  intro a
  change ContactFit x ell D a ↔ a = (hr n).mk (r n) w
  have ht := contact_iff hn' x hd a
  dsimp only at ht
  rw [← he, ht, ← hmin]
  change (_ ∧ a.2 ∈ D ∧ IsMaxOn (fun z ↦ ∑ i, ell (Y n w i) z) D a.2) ↔
    a = (sampleMin s n w, f n (Y n w))
  rw [hfq]
  exact ⟨fun h ↦ Prod.ext h.1 (huniq _ h.2), fun h ↦ h.symm ▸ ⟨rfl, hq⟩⟩

/-- A measurable reported pair fits the full likelihood outside events
of vanishing probability. -/
def ContactMaximizes [MeasurableSpace E] (s : IIDSample P ν) (ell : ℝ → E → ℝ)
    (D : Set E) (m : EstimatorSequence Ω (ℝ × E)) : Prop :=
  ∀ᶠ nw in Face.highProbability P,
    ContactFit (fun i : Fin nw.1 ↦ s.obs i nw.2) ell D (m.estimate nw.1 nw.2)

/-- The nuisance coordinate of any joint estimator. -/
def nuisance [MeasurableSpace E] (m : EstimatorSequence Ω (ℝ × E)) : EstimatorSequence Ω E :=
  ⟨fun n w ↦ (m.estimate n w).2, fun n ↦ (m.measurable_estimate n).snd⟩

omit [IsProbabilityMeasure P] in
theorem contact_reduction [MeasurableSpace E] (s : IIDSample P ν)
    {ell : ℝ → E → ℝ} {D : Set E}
    (hd : ∀ q ∈ D, StrictAntiOn (fun y ↦ ell y q) (Ici 0))
    {m : EstimatorSequence Ω (ℝ × E)} (hm : ContactMaximizes s ell D m) :
    (∀ᶠ nw in Face.highProbability P, (m.estimate nw.1 nw.2).1 = sampleMin s nw.1 nw.2) ∧
      JumpMaximizes s ell D (nuisance m) := by
  have h : ∀ᶠ nw in Face.highProbability P,
      (m.estimate nw.1 nw.2).1 = sampleMin s nw.1 nw.2 ∧
      (m.estimate nw.1 nw.2).2 ∈ D ∧
      IsMaxOn (fun q ↦ ∑ i ∈ Finset.range nw.1, ell (s.obs i nw.2 - sampleMin s nw.1 nw.2) q)
        D (m.estimate nw.1 nw.2).2 := by
    unfold ContactMaximizes at hm
    filter_upwards [hm, Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with nw hf hn
    have ht := (contact_iff hn _ hd _).mp hf
    rw [← sampleMin_eq_fin s hn] at ht
    simp only [← Fin.sum_univ_eq_sum_range]
    exact ht
  exact ⟨h.mono fun _ hw ↦ hw.1, Face.highProbability_iff.mp (h.mono fun _ hw ↦ hw.2)⟩

end Asymptotics.Threshold

end
