module

public import Asymptotics.Families.HalfNormalSelectionReported
public import Asymptotics.Basic.ProductArgmax
import UnivariateML.Generic.LocationScale
import Asymptotics.Threshold.Extreme

set_option linter.style.header false

/-! # Global skew-normal fits at the half-normal faces

The inclusive contact convention makes the density jointly upper
semicontinuous in the observation and the closed slant chart. A single
measurable data rule therefore selects a global optimum whenever one
exists. The Gaussian envelope confines all competitors to a compact
set for every nonconstant sample. Under either orientation the
maximum is attained almost surely for every sample size at least two.

## Deviations

No finite-sample uniqueness is assumed or asserted.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewNormalAttainment

open HalfNormalSelectionConfine HalfNormalSelectionRate HalfNormalSelectionReported
open HalfStudentNormalConfine (Q kernel_normal kernel_pos)
open HalfHeldCrossingRate (translatedLaw toInward)
open UnivariateML.SkewLSGaussian (cdf_continuous cdf_atBot)
open TwoPieceStudentRegular (kernel)

private theorem sel_zero {s z : ℝ} (hs : s = 1 ∨ s = -1) (h : s * z < 0) :
    selection s z = 0 := by
  rcases hs with rfl | rfl
  · simp [selection, show ¬ 0 ≤ z by linarith]
  · norm_num [selection, show ¬ z ≤ 0 by linarith]

private theorem sel_usc {X : Type*} [TopologicalSpace X] {S : Set X} {x : X}
    (hx : x ∈ S) {s z : X → ℝ} (hs : ContinuousWithinAt s S x)
    (hz : ContinuousWithinAt z S x) (hS : MapsTo s S (Icc (-1 : ℝ) 1)) :
    UpperSemicontinuousWithinAt (fun y ↦ selection (s y) (z y)) S x := by
  by_cases he : s x = 1 ∨ s x = -1
  · intro b hb
    change selection (s x) (z x) < b at hb
    by_cases hneg : s x * z x < 0
    · rw [sel_zero he hneg] at hb
      obtain ⟨B, hB⟩ := eventually_atBot.1 (cdf_atBot.eventually (gt_mem_nhds hb))
      have h0 : 1 - |s x| = 0 := by rcases he with h | h <;> simp [h]
      have hlt : s x * z x - B * (1 - |s x|) < 0 := by simpa [h0] using hneg
      have hc := (hs.mul hz).sub (continuousWithinAt_const.mul
        (continuousWithinAt_const.sub hs.abs) :
          ContinuousWithinAt (fun y ↦ B * (1 - |s y|)) S x)
      filter_upwards [hc.tendsto.eventually (gt_mem_nhds hlt),
        (hs.mul hz).tendsto.eventually (gt_mem_nhds hneg), self_mem_nhdsWithin]
        with y hy hn hyS
      change selection (s y) (z y) < b
      by_cases he' : s y = 1 ∨ s y = -1
      · rwa [sel_zero he' hn]
      have hsy := hS hyS
      have hi : s y ∈ Ioo (-1 : ℝ) 1 :=
        ⟨lt_of_le_of_ne hsy.1 (Ne.symm (not_or.mp he').2),
          lt_of_le_of_ne hsy.2 (not_or.mp he').1⟩
      rw [selection, ite_eq_right hi.2.ne, ite_eq_right hi.1.ne', alpha, div_mul_eq_mul_div]
      exact hB _ ((div_lt_iff₀ (sub_pos.mpr (abs_lt.mpr hi))).mpr (sub_neg.mp hy)).le
    · have hsx : selection (s x) (z x) = 1 := by
        rcases he with h | h
        · simp [selection, h, show 0 ≤ z x by rw [h] at hneg; linarith]
        · norm_num [selection, h, show z x ≤ 0 by rw [h] at hneg; linarith]
      rw [hsx] at hb
      exact Eventually.of_forall fun _ ↦ lt_of_le_of_lt (sel_bounds _ _).2 hb
  · have hsy := hS hx
    have hi : s x ∈ Ioo (-1 : ℝ) 1 :=
      ⟨lt_of_le_of_ne hsy.1 (Ne.symm (not_or.mp he).2),
        lt_of_le_of_ne hsy.2 (not_or.mp he).1⟩
    have hd := sub_pos.mpr (abs_lt.mpr hi)
    have hf := (hs.div (continuousWithinAt_const.sub hs.abs) hd.ne').mul hz
    have hc := cdf_continuous.continuousAt.comp_continuousWithinAt hf
    apply UpperSemicontinuousWithinAt.congr_of_eventuallyEq
      hc.upperSemicontinuousWithinAt hx
    filter_upwards [hs.tendsto.eventually (isOpen_Ioo.mem_nhds hi)] with y hy
    simp [Function.comp, selection, hy.2.ne, hy.1.ne', alpha]

/-- Joint upper semicontinuity on the entire closed slant chart. -/
theorem density_usc :
    UpperSemicontinuousOn (Function.uncurry density) (univ ×ˢ D) := by
  let S : Set (ℝ × V) := univ ×ˢ D
  let z := fun y : ℝ × V ↦ (y.1 - y.2 0) / y.2 1
  let p := fun y : ℝ × V ↦ 2 / y.2 1 * kernel 0 (z y)
  have hc (i : Fin 3) : Continuous (fun y : ℝ × V ↦ y.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have hz : ContinuousOn z S := (continuous_fst.sub (hc 0)).continuousOn.div
    (hc 1).continuousOn (fun _ hy ↦ hy.2.1.ne')
  have hk : Continuous (kernel 0) := by rw [funext kernel_normal]; fun_prop
  have hp : ContinuousOn p S :=
    ((continuousOn_const (s := S) (c := (2 : ℝ))).div (hc 1).continuousOn
      (fun _ hy ↦ hy.2.1.ne')).mul
      (hk.comp_continuousOn hz)
  have hpos (y : ℝ × V) (hy : y ∈ S) : 0 < p y :=
    mul_pos (div_pos (by norm_num) hy.2.1) (kernel_pos _ _)
  intro x hx b hb
  change p x * selection (x.2 2) (z x) < b at hb
  rw [mul_comm, ← lt_div_iff₀ (hpos x hx)] at hb
  obtain ⟨a, ha, hab⟩ := exists_between hb
  have hu := sel_usc hx (hc 2).continuousWithinAt (hz x hx) (fun _ h ↦ h.2.2)
  have hdiv : ContinuousWithinAt (fun y ↦ b / p y) S x :=
    continuousWithinAt_const.div (hp x hx) (hpos x hx).ne'
  filter_upwards [hu a ha, hdiv.tendsto.eventually (lt_mem_nhds hab), self_mem_nhdsWithin]
    with y hy hy' hyS
  change p y * selection (y.2 2) (z y) < b
  rw [mul_comm, ← lt_div_iff₀ (hpos y hyS)]
  exact hy.trans hy'

/-- One rule for all samples, independent of the true location, scale and orientation. -/
theorem exists_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧ ∀ x, f x ∈ D ∧
      ((∃ q ∈ D, IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q) →
        IsMaxOn (fun p ↦ ∏ i, density (x i) p) D (f x)) := by
  have hc (i : Fin 3) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hD : IsLocallyClosed D :=
    (isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 1)).isLocallyClosed.inter
      (isClosed_Icc.preimage (hc 2)).isLocallyClosed
  let := hD.locallyCompactSpace
  have hσ : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_measurable_product_argmax_when_attained hσ ⟨_, truth_mem one_pos⟩
    (fun _ hp ↦ density_nonneg hp) density_usc n

private theorem product_measurable {n : ℕ} {f : (Fin n → ℝ) → V}
    (hf : Measurable f) (hd : ∀ x, f x ∈ D) :
    Measurable (fun x ↦ ((∏ i, density (x i) (f x) : ℝ) : EReal)) := by
  have hu := upperSemicontinuousOn_product (fun _ hp ↦ density_nonneg hp) density_usc n
  let g : (Fin n → ℝ) → (univ ×ˢ D : Set ((Fin n → ℝ) × V)) :=
    fun x ↦ ⟨(x, f x), mem_univ _, hd x⟩
  have hg : Measurable g := (measurable_id.prodMk hf).subtype_mk
  exact (upperSemicontinuousOn_iff_restrict.mpr hu).measurable.comp hg

/-- In a tie between a finite and a hard maximum, select the finite one.
The rule on the open chart may be arbitrary when its optimum is unattained.
Comparing the achieved values still detects exactly when a finite fit exists. -/
theorem prefer_finite_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧ ∀ x,
      let L := fun p ↦ ∏ i, density (x i) p
      (∃ q ∈ D, IsMaxOn L D q) →
        f x ∈ D ∧ IsMaxOn L D (f x) ∧ ((∃ q ∈ I, IsMaxOn L D q) ↔ f x ∈ I) := by
  classical
  have hc (i : Fin 3) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hi : IsOpen I := (isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 1)).inter
    (isOpen_Ioo.preimage (hc 2))
  let := hi.isLocallyClosed.locallyCompactSpace
  have hσ : IsSigmaCompact I := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hne : I.Nonempty := ⟨WithLp.toLp 2 ![0, 1, 0], by norm_num [I]⟩
  obtain ⟨g, hg, hg'⟩ := exists_measurable_product_argmax_when_attained hσ hne
    (fun _ hp ↦ density_nonneg (interior_subset hp))
    (density_usc.mono (fun _ h ↦ ⟨h.1, interior_subset h.2⟩)) n
  obtain ⟨f, hf, hf'⟩ := exists_rule n
  let L (x : Fin n → ℝ) (p : V) := ∏ i, density (x i) p
  let W := {x | (L x (f x) : EReal) ≤ (L x (g x) : EReal)}
  have hw : MeasurableSet W :=
    measurableSet_le (product_measurable hf (fun x ↦ (hf' x).1))
      (product_measurable hg (fun x ↦ interior_subset (hg' x).1))
  refine ⟨W.piecewise g f, Measurable.piecewise hw hg hf, ?_⟩
  intro x _ ha
  have hmax := (hf' x).2 ha
  by_cases hx : x ∈ W
  · rw [piecewise_eq_of_mem _ _ _ hx]
    have hle : L x (f x) ≤ L x (g x) := EReal.coe_le_coe_iff.mp hx
    have hm : IsMaxOn (L x) D (g x) :=
      isMaxOn_iff.mpr fun _ hp ↦ (hmax hp).trans hle
    exact ⟨interior_subset (hg' x).1, hm,
      fun _ ↦ (hg' x).1, fun h ↦ ⟨_, h, hm⟩⟩
  · rw [piecewise_eq_of_notMem _ _ _ hx]
    refine ⟨(hf' x).1, hmax, ?_, fun h ↦ ⟨_, h, hmax⟩⟩
    rintro ⟨q, hq, hm⟩
    have hgi := (hg' x).2
      ⟨q, hq, isMaxOn_iff.mpr fun _ ht ↦ hm (interior_subset ht)⟩
    exact (hx (EReal.coe_le_coe_iff.mpr ((hm (hf' x).1).trans (hgi hq)))).elim

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem lift_rule {ν : Measure ℝ} (s : IIDSample P ν) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P,
      let L := fun p ↦ ∏ i ∈ Finset.range n, density (s.obs i ω) p
      (∃ q ∈ D, IsMaxOn L D q) → m.estimate n ω ∈ D ∧ IsMaxOn L D (m.estimate n ω) ∧
        ((∃ q ∈ I, IsMaxOn L D q) ↔ m.estimate n ω ∈ I) := by
  choose f hf hmax using prefer_finite_rule
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, fun n ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  have heq : (fun p ↦ ∏ i ∈ Finset.range n, density (s.obs i ω) p) =
      fun p ↦ ∏ i : Fin n, density (obs i ω) p := by
    funext p
    simp_rw [hω]
    exact (Fin.prod_univ_eq_prod_range (fun i ↦ density (obs i ω) p) n).symm
  rw [heq]
  exact hmax n (fun i ↦ obs i ω)

open UnivariateML.LocationScale

private noncomputable def envelopeLoss (z : ℝ) := z^2/2 - (log 2 - log (2*π)/2)

private theorem envelope_bound {n : ℕ} (x : Fin n → ℝ) {q : V} (hq : q ∈ D)
    (hp : 0 < ∏ i, density (x i) q) :
    log (∏ i, density (x i) q) ≤ logLik envelopeLoss x (q 0, q 1) := by
  have hne (i : Fin n) (hi : i ∈ Finset.univ) : density (x i) q ≠ 0 :=
    fun h ↦ hp.ne' (Finset.prod_eq_zero hi h)
  rw [log_prod hne, logLik]
  apply Finset.sum_le_sum
  intro i hi
  have hpos := lt_of_le_of_ne (density_nonneg hq (x i)) (hne i hi).symm
  refine le_trans (log_le_log hpos (mul_le_of_le_one_right
    (mul_nonneg (div_nonneg (by norm_num : (0 : ℝ) ≤ 2) hq.1.le) (kernel_pos _ _).le)
      (sel_bounds _ _).2)) ?_
  rw [kernel_normal, log_mul (div_ne_zero two_ne_zero hq.1.ne') (exp_pos _).ne',
    log_div two_ne_zero hq.1.ne', log_exp]
  simp only [envelopeLoss]
  exact le_of_eq (by ring)

private noncomputable def decode (w : inverseDomain × ℝ) : V :=
  WithLp.toLp 2 ![w.1.val.2 / w.1.val.1, w.1.val.1⁻¹, w.2]

private theorem decode_cont : Continuous decode := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hp (w : inverseDomain × ℝ) : w.1.val.1 ≠ 0 := (show 0 < w.1.val.1 from w.1.2.1).ne'
  fin_cases i
  · exact (continuous_fst.subtype_val.snd.div continuous_fst.subtype_val.fst hp)
  · exact continuous_fst.subtype_val.fst.inv₀ hp
  · exact continuous_snd

/-- Every nonconstant data set admits a maximum in the closed chart.
The Gaussian envelope is coercive in inverse scale and scaled location. -/
theorem attained_nonconstant {n : ℕ} {x : Fin n → ℝ} (hx : ∃ i j, x i ≠ x j) :
    ∃ q ∈ D, IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q := by
  let L (q : V) := ∏ i, density (x i) q
  let q₀ : V := WithLp.toLp 2 ![0, 1, 0]
  have hi : q₀ ∈ I := by norm_num [q₀, I]
  have hp : 0 < L q₀ := Finset.prod_pos fun i _ ↦
    mul_pos (mul_pos (div_pos (by norm_num) hi.1) (kernel_pos _ _)) (sel_pos_interior hi.2)
  have hg : LinearLowerBound envelopeLoss := by
    refine ⟨1, one_pos, 1 + (log 2 - log (2*π)/2), fun z ↦ ?_⟩
    unfold envelopeLoss
    nlinarith [sq_nonneg (|z| - 1), sq_abs z]
  obtain ⟨B, hB, he⟩ := mem_cocompact.mp
    ((tendsto_inverseLogLik_cocompact hg hx).eventually (eventually_lt_atBot (log (L q₀))))
  let K := decode '' (B ×ˢ Icc (-1 : ℝ) 1)
  have hK : IsCompact K := (hB.prod isCompact_Icc).image decode_cont
  have hd : K ⊆ D := by
    rintro _ ⟨w, hw, rfl⟩
    exact ⟨inv_pos.mpr w.1.2.1, hw.2⟩
  have hbox (q) (hq : q ∈ D) (hc : L q₀ ≤ L q) : q ∈ K := by
    let p : domain := ⟨(q 0, q 1), trivial, hq.1⟩
    have hmem : inverseEquiv p ∈ B := by
      by_contra hn
      have hlt : inverseLogLik envelopeLoss x (inverseEquiv p) < log (L q₀) :=
        he (show inverseEquiv p ∈ Bᶜ from hn)
      rw [inverseLogLik_inverseEquiv] at hlt
      exact hlt.not_ge ((log_le_log hp hc).trans (envelope_bound x hq (hp.trans_le hc)))
    refine ⟨(inverseEquiv p, q 2), ⟨hmem, hq.2⟩, ?_⟩
    ext i
    fin_cases i <;> simp [decode, inverseEquiv, p, hq.1.ne']
  have h₀ := hbox q₀ (interior_subset hi) le_rfl
  obtain ⟨_, _, hm⟩ := exists_measurable_product_argmax hK ⟨_, h₀⟩
    (fun _ hp ↦ density_nonneg (hd hp)) (density_usc.mono (fun _ hy ↦ ⟨hy.1, hd hy.2⟩)) n
  obtain ⟨hq, hmax⟩ := hm x
  refine ⟨_, hd hq, isMaxOn_iff.mpr fun p hp ↦ ?_⟩
  rcases le_total (L q₀) (L p) with h | h
  · exact hmax (hbox p hp h)
  · exact h.trans (hmax h₀)

/-- The optimum value in the closure is also the finite-slant supremum,
including at contacts with an observation. -/
theorem finite_supremum {n : ℕ} (x : Fin n → ℝ) {q : V} (hq : q ∈ D)
    (hm : IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q) :
    IsLUB ((fun p ↦ ∏ i, density (x i) p) '' I) (∏ i, density (x i) q) := by
  refine ⟨?_, ?_⟩
  · rintro _ ⟨p, hp, rfl⟩
    exact hm (interior_subset hp)
  · intro b hb
    have ht := tendsto_finsetProd (Finset.univ : Finset (Fin n))
      (fun i _ ↦ density_approach hq (x i))
    apply le_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
      (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with e he he'
    exact hb ⟨_, approach_mem hq ⟨he, he'⟩, rfl⟩

variable [IsProbabilityMeasure P]

theorem attained_ae {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃ q, globalFit s n ω q := by
  let _ : NullSingletonClass (Q b) := by
    unfold HalfStudentNormalConfine.Q SgedHalfFaceExperiment.halfLaw
    infer_instance
  filter_upwards [Threshold.ae_nonconstant s hn] with ω hω
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  obtain ⟨q, hq, hm⟩ := attained_nonconstant (x := x) hω
  refine ⟨q, hq, fun p hp ↦ ?_⟩
  rw [← Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n,
    ← Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) q) n]
  exact hm hp

theorem attained {b : ℝ} (_hb : 0 < b) (s : IIDSample P (Q b)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ q, globalFit s n ω q}) atTop (𝓝 0) := by
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (attained_ae s hn)).symm

/-- Measurable global fits that detect finite-slant attainment even in a tie. -/
theorem exists_prefer_finite {b : ℝ} (s : IIDSample P (Q b)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      globalFit s n ω (m.estimate n ω) ∧
      ((∃ q ∈ I, globalFit s n ω q) ↔ m.estimate n ω ∈ I) := by
  obtain ⟨m, hm⟩ := lift_rule s
  refine ⟨m, fun n hn ↦ ?_⟩
  filter_upwards [hm n, attained_ae s hn] with ω hω ha
  obtain ⟨q, hq, hmax⟩ := ha
  obtain ⟨hp, h, he⟩ := hω ⟨q, hq, isMaxOn_iff.mpr hmax⟩
  have hf : globalFit s n ω (m.estimate n ω) := ⟨hp, isMaxOn_iff.mp h⟩
  refine ⟨hf, ?_, fun hi ↦ ⟨_, hi, hf⟩⟩
  rintro ⟨p, hi, _, hm⟩
  exact he.mp ⟨p, hi, isMaxOn_iff.mpr hm⟩

theorem exists_global_ae {b : ℝ} (s : IIDSample P (Q b)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P, globalFit s n ω (m.estimate n ω) := by
  obtain ⟨m, hm⟩ := exists_prefer_finite s
  exact ⟨m, fun n hn ↦ (hm n hn).mono (fun _ h ↦ h.1)⟩

/-- Measurable global fit with probability tending to one in inward units. -/
theorem exists_global {b : ℝ} (_hb : 0 < b) (s : IIDSample P (Q b)) :
    ∃ m : EstimatorSequence Ω V,
      Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨m, hm⟩ := exists_global_ae s
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (hm n hn)).symm

omit [IsProbabilityMeasure P] in
/-- A global optimum on the inward sample maps to a physical global optimum. -/
theorem global_fit_outward (right : Bool) (e : ℝ) {b : ℝ}
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) (n : ℕ) (ω : Ω) {q : V}
    (hf : globalFit (HalfNormalMLE.inwardSample right e (sqrt 2 * b) s) n ω q) :
    translatedFit right e s n ω (outwardParam right e q) := by
  refine ⟨outward_mem right e hf.1, fun p hp ↦ ?_⟩
  have h := hf.2 (inwardParam right e p) (inward_mem right e hp)
  have he (i : ℕ) : (HalfNormalMLE.inwardSample right e (sqrt 2 * b) s).obs i ω =
      toInward right e (s.obs i ω) := rfl
  have hq (i : ℕ) : density (toInward right e (s.obs i ω)) q =
      density (s.obs i ω) (outwardParam right e q) := by
    rw [← density_inward right e (s.obs i ω) (outwardParam right e q), inward_outward]
  simp_rw [he, density_inward, hq] at h
  exact h

/-- The same data rule works in physical units for either orientation. -/
theorem exists_translated_ae (right : Bool) (e : ℝ) {b : ℝ}
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      translatedFit right e s n ω (m.estimate n ω) := by
  obtain ⟨m, hm⟩ := lift_rule s
  refine ⟨m, fun n hn ↦ ?_⟩
  let t : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2 * b) s
  filter_upwards [hm n, attained_ae t hn] with ω hω ha
  obtain ⟨q, hq⟩ := ha
  obtain ⟨hp, hmax⟩ := global_fit_outward right e s n ω hq
  obtain ⟨hp', h, _⟩ := hω ⟨_, hp, isMaxOn_iff.mpr hmax⟩
  exact ⟨hp', isMaxOn_iff.mp h⟩

/-- Measurable global fit with probability tending to one in physical units. -/
theorem exists_translated (right : Bool) (e : ℝ) {b : ℝ} (_hb : 0 < b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) :
    ∃ m : EstimatorSequence Ω V,
      Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨m, hm⟩ := exists_translated_ae right e s
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (hm n hn)).symm

#print axioms attained_nonconstant
#print axioms finite_supremum
#print axioms exists_prefer_finite
#print axioms exists_global
#print axioms exists_translated

end Asymptotics.SkewNormalAttainment
end
