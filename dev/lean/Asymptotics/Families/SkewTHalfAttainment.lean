module

public import Asymptotics.Families.HalfSkewStudentConfine
public import Asymptotics.Basic.ProductArgmax
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # Global skew-t fits at half-t and half-normal truth

The inverse degrees of freedom and compactified slant are allowed to
reach their boundary values. A finite fit uses strictly positive inverse
degrees of freedom and strictly interior slant.

## Deviations

This module treats the all-free fit with degrees of freedom at least one.
No uniqueness assumption is needed.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfAttainment

open HalfSkewStudentConfine
open HalfNormalSelectionConfine (alpha)
open HalfStudentFiniteTruth (Q H H_pos)
open HalfStudentNormalConfine (kernel_pos kernel_bound kernel_eq)
open TwoPieceStudentRegular (V kernel)
open SkewStudentCDF (cdfInv cdfInv_continuousOn)

def finiteChart : Set V := {q | q ∈ I ∧ 0 < q 3}

theorem finite_subset : finiteChart ⊆ D := fun _ h ↦ interior_subset h.1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

def globalFit (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (q : V) : Prop :=
  q ∈ D ∧ ∀ p ∈ D, (∏ i ∈ Finset.range n, density (s.obs i ω) p) ≤
    ∏ i ∈ Finset.range n, density (s.obs i ω) q

theorem global_competitive (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (hx : ∀ i, 0 < s.obs i ω) {q : V}
    (hf : globalFit s n ω q) : fit s n ω q := by
  refine ⟨hf.1, ?_⟩
  have h := hf.2 (truth b t) (truth_mem hb ht)
  simp_rw [truth_density hb (hx _)] at h
  rw [Finset.prod_div_distrib]
  exact (one_le_div (Finset.prod_pos fun _ _ ↦ H_pos hb t _)).mpr h

theorem global_consistent [IsProbabilityMeasure P] (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b t) := by
  apply likelihood_consistent hb ht s m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono_ae ?_
  filter_upwards [positive_sample s] with ω hω
  exact fun hbad h ↦ hbad (global_competitive hb ht s n ω hω h)

private theorem cdf_uniform {a : ℝ} (ha : 0 < a) :
    ∃ B : ℝ, ∀ t ∈ Icc (0 : ℝ) 1, ∀ z ≤ B, cdfInv t z < a := by
  by_contra! h
  choose t ht z hz hbad using h
  have hm := cdf_atBot_moving (t := t) (Eventually.of_forall ht)
    (tendsto_atBot_mono hz tendsto_id)
  obtain ⟨B, hB⟩ := (hm.eventually (gt_mem_nhds ha)).exists
  exact (hbad B).not_gt hB

private theorem sel_zero {s t z : ℝ} (hs : s = 1 ∨ s = -1) (h : s * z < 0) :
    selection s t z = 0 := by
  rcases hs with rfl | rfl
  · simp [selection, show ¬ 0 ≤ z by linarith]
  · norm_num [selection, show ¬ z ≤ 0 by linarith]

private theorem sel_usc {X : Type*} [TopologicalSpace X] {S : Set X} {x : X}
    (hx : x ∈ S) {s t z : X → ℝ} (hs : ContinuousWithinAt s S x)
    (ht : ContinuousWithinAt t S x) (hz : ContinuousWithinAt z S x)
    (hS : MapsTo s S (Icc (-1 : ℝ) 1)) (hT : MapsTo t S (Icc (0 : ℝ) 1)) :
    UpperSemicontinuousWithinAt (fun y ↦ selection (s y) (t y) (z y)) S x := by
  let g (y : X) := sqrt ((1 + t y) / (1 + t y * (z y)^2))
  have hg : ContinuousWithinAt g S x :=
    ((ht.const_add 1).div ((ht.mul (hz.pow 2)).const_add 1)
      (show 1 + t x * (z x)^2 ≠ 0 by positivity [(hT hx).1])).sqrt
  have hgp : 0 < g x := by unfold g; positivity [(hT hx).1]
  by_cases he : s x = 1 ∨ s x = -1
  · intro b hb
    change selection (s x) (t x) (z x) < b at hb
    by_cases hneg : s x * z x < 0
    · rw [sel_zero he hneg] at hb
      obtain ⟨B, hB⟩ := cdf_uniform hb
      have h0 : 1 - |s x| = 0 := by rcases he with h | h <;> simp [h]
      have hlt : s x * z x * g x - B * (1 - |s x|) < 0 := by
        simpa [h0] using mul_neg_of_neg_of_pos hneg hgp
      have hc := ((hs.mul hz).mul hg).sub (continuousWithinAt_const.mul
        (continuousWithinAt_const.sub hs.abs) :
          ContinuousWithinAt (fun y ↦ B * (1 - |s y|)) S x)
      filter_upwards [hc.tendsto.eventually (gt_mem_nhds hlt),
        (hs.mul hz).tendsto.eventually (gt_mem_nhds hneg), self_mem_nhdsWithin]
        with y hy hn hyS
      change selection (s y) (t y) (z y) < b
      by_cases he' : s y = 1 ∨ s y = -1
      · rwa [sel_zero he' hn]
      have hsy := hS hyS
      have hi : s y ∈ Ioo (-1 : ℝ) 1 :=
        ⟨lt_of_le_of_ne hsy.1 (Ne.symm (not_or.mp he').2),
          lt_of_le_of_ne hsy.2 (not_or.mp he').1⟩
      rw [selection, ite_eq_right hi.2.ne, ite_eq_right hi.1.ne', alpha,
        div_mul_eq_mul_div, div_mul_eq_mul_div]
      exact hB _ (hT hyS) _ ((div_lt_iff₀ (sub_pos.mpr (abs_lt.mpr hi))).mpr (sub_neg.mp hy)).le
    · have hsx : selection (s x) (t x) (z x) = 1 := by
        rcases he with h | h
        · simp [selection, h, show 0 ≤ z x by rw [h] at hneg; linarith]
        · norm_num [selection, h, show z x ≤ 0 by rw [h] at hneg; linarith]
      rw [hsx] at hb
      filter_upwards [self_mem_nhdsWithin] with y hy
      exact lt_of_le_of_lt (sel_bounds (hT hy).1 _ _).2 hb
  · have hsy := hS hx
    have hi : s x ∈ Ioo (-1 : ℝ) 1 :=
      ⟨lt_of_le_of_ne hsy.1 (Ne.symm (not_or.mp he).2),
        lt_of_le_of_ne hsy.2 (not_or.mp he).1⟩
    have hd := sub_pos.mpr (abs_lt.mpr hi)
    have hf := ((hs.div (continuousWithinAt_const.sub hs.abs) hd.ne').mul hz).mul hg
    have hc := (cdfInv_continuousOn _ (show
      (t x, alpha (s x) * z x * g x) ∈ SkewStudentCDF.cdfDomain from (hT hx).1)).comp
      (f := fun y ↦ (t y, alpha (s y) * z y * g y))
      (ht.prodMk hf) (fun _ hy ↦ (hT hy).1)
    apply UpperSemicontinuousWithinAt.congr_of_eventuallyEq
      hc.upperSemicontinuousWithinAt hx
    filter_upwards [hs.tendsto.eventually (isOpen_Ioo.mem_nhds hi)] with y hy
    simp [Function.comp, selection, hy.2.ne, hy.1.ne', g]

/-- Joint upper semicontinuity on the closed slant and inverse-df chart. -/
theorem density_usc :
    UpperSemicontinuousOn (Function.uncurry density) (univ ×ˢ D) := by
  let S : Set (ℝ × V) := univ ×ˢ D
  let z := fun y : ℝ × V ↦ (y.1 - y.2 0) / y.2 1
  let p := fun y : ℝ × V ↦ 2 / y.2 1 * kernel (y.2 3) (z y)
  have hc (i : Fin 4) : Continuous (fun y : ℝ × V ↦ y.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have hz : ContinuousOn z S := (continuous_fst.sub (hc 0)).continuousOn.div
    (hc 1).continuousOn (fun _ hy ↦ hy.2.1.ne')
  have hk : ContinuousOn (fun y : ℝ × V ↦ kernel (y.2 3) (z y)) S := by
    have hmem : MapsTo (fun y : ℝ × V ↦ (y.2 3, z y)) S SkewStudentNormalCDF.kernelDomain :=
      fun y hy ↦ ⟨by linarith [hy.2.2.2.1],
        by nlinarith [mul_nonneg hy.2.2.2.1 (sq_nonneg (z y))]⟩
    apply (SkewStudentNormalCDF.kernel_continuousOn.comp
      ((hc 3).continuousOn.prodMk hz) hmem).congr
    intro y hy
    exact kernel_eq hy.2.2.2 _
  have hp : ContinuousOn p S :=
    ((continuousOn_const (s := S) (c := (2 : ℝ))).div (hc 1).continuousOn
      (fun _ hy ↦ hy.2.1.ne')).mul hk
  have hpos (y : ℝ × V) (hy : y ∈ S) : 0 < p y :=
    mul_pos (div_pos (by norm_num) hy.2.1) (kernel_pos _ _)
  intro x hx b hb
  change p x * selection (x.2 2) (x.2 3) (z x) < b at hb
  rw [mul_comm, ← lt_div_iff₀ (hpos x hx)] at hb
  obtain ⟨a, ha, hab⟩ := exists_between hb
  have hu := sel_usc hx (hc 2).continuousWithinAt (hc 3).continuousWithinAt (hz x hx)
    (fun _ h ↦ h.2.2.1) (fun _ h ↦ h.2.2.2)
  have hdiv : ContinuousWithinAt (fun y ↦ b / p y) S x :=
    continuousWithinAt_const.div (hp x hx) (hpos x hx).ne'
  filter_upwards [hu a ha, hdiv.tendsto.eventually (lt_mem_nhds hab), self_mem_nhdsWithin]
    with y hy hy' hyS
  change p y * selection (y.2 2) (y.2 3) (z y) < b
  rw [mul_comm, ← lt_div_iff₀ (hpos y hyS)]
  exact hy.trans hy'
/-- One rule for all samples, independent of the true location, scale and orientation. -/
theorem exists_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧ ∀ x, f x ∈ D ∧
      ((∃ q ∈ D, IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q) →
        IsMaxOn (fun p ↦ ∏ i, density (x i) p) D (f x)) := by
  have hc (i : Fin 4) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hD : IsLocallyClosed D :=
    (isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 1)).isLocallyClosed.inter
      ((isClosed_Icc.preimage (hc 2)).inter (isClosed_Icc.preimage (hc 3))).isLocallyClosed
  let := hD.locallyCompactSpace
  have hσ : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_measurable_product_argmax_when_attained hσ
    ⟨_, truth_mem one_pos (t := 1) (by norm_num)⟩
    (fun _ hp ↦ density_nonneg hp) density_usc n

private theorem product_measurable {n : ℕ} {f : (Fin n → ℝ) → V}
    (hf : Measurable f) (hd : ∀ x, f x ∈ D) :
    Measurable (fun x ↦ ((∏ i, density (x i) (f x) : ℝ) : EReal)) := by
  have hu := upperSemicontinuousOn_product (fun _ hp ↦ density_nonneg hp) density_usc n
  let g : (Fin n → ℝ) → (univ ×ˢ D : Set ((Fin n → ℝ) × V)) :=
    fun x ↦ ⟨(x, f x), mem_univ _, hd x⟩
  have hg : Measurable g := (measurable_id.prodMk hf).subtype_mk
  exact (upperSemicontinuousOn_iff_restrict.mpr hu).measurable.comp hg

/-- In a tie between a finite and a boundary maximum, select the finite one.
The rule on the finite chart may be arbitrary when its optimum is unattained.
Comparing the achieved values still detects exactly when a finite fit exists. -/
theorem prefer_finite_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧ ∀ x,
      let L := fun p ↦ ∏ i, density (x i) p
      (∃ q ∈ D, IsMaxOn L D q) →
        f x ∈ D ∧ IsMaxOn L D (f x) ∧ ((∃ q ∈ finiteChart, IsMaxOn L D q) ↔ f x ∈ finiteChart) := by
  classical
  have hc (i : Fin 4) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hi : IsLocallyClosed finiteChart :=
    ((isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 1)).isLocallyClosed.inter
      ((isOpen_Ioo.preimage (hc 2)).isLocallyClosed.inter
        (isClosed_Icc.preimage (hc 3)).isLocallyClosed)).inter
      (isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 3)).isLocallyClosed
  let := hi.locallyCompactSpace
  have hσ : IsSigmaCompact finiteChart := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hne : finiteChart.Nonempty :=
    ⟨WithLp.toLp 2 ![0, 1, 0, 1], by norm_num [finiteChart, I]⟩
  obtain ⟨g, hg, hg'⟩ := exists_measurable_product_argmax_when_attained hσ hne
    (fun _ hp ↦ density_nonneg (finite_subset hp))
    (density_usc.mono (fun _ h ↦ ⟨h.1, finite_subset h.2⟩)) n
  obtain ⟨f, hf, hf'⟩ := exists_rule n
  let L (x : Fin n → ℝ) (p : V) := ∏ i, density (x i) p
  let W := {x | (L x (f x) : EReal) ≤ (L x (g x) : EReal)}
  have hw : MeasurableSet W :=
    measurableSet_le (product_measurable hf (fun x ↦ (hf' x).1))
      (product_measurable hg (fun x ↦ finite_subset (hg' x).1))
  refine ⟨W.piecewise g f, Measurable.piecewise hw hg hf, ?_⟩
  intro x _ ha
  have hmax := (hf' x).2 ha
  by_cases hx : x ∈ W
  · rw [piecewise_eq_of_mem _ _ _ hx]
    have hle : L x (f x) ≤ L x (g x) := EReal.coe_le_coe_iff.mp hx
    have hm : IsMaxOn (L x) D (g x) :=
      isMaxOn_iff.mpr fun _ hp ↦ (hmax hp).trans hle
    exact ⟨finite_subset (hg' x).1, hm,
      fun _ ↦ (hg' x).1, fun h ↦ ⟨_, h, hm⟩⟩
  · rw [piecewise_eq_of_notMem _ _ _ hx]
    refine ⟨(hf' x).1, hmax, ?_, fun h ↦ ⟨_, h, hmax⟩⟩
    rintro ⟨q, hq, hm⟩
    have hgi := (hg' x).2
      ⟨q, hq, isMaxOn_iff.mpr fun _ ht ↦ hm (finite_subset ht)⟩
    exact (hx (EReal.coe_le_coe_iff.mpr ((hm (hf' x).1).trans (hgi hq)))).elim

theorem lift_rule {ν : Measure ℝ} (s : IIDSample P ν) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P,
      let L := fun p ↦ ∏ i ∈ Finset.range n, density (s.obs i ω) p
      (∃ q ∈ D, IsMaxOn L D q) → m.estimate n ω ∈ D ∧ IsMaxOn L D (m.estimate n ω) ∧
        ((∃ q ∈ finiteChart, IsMaxOn L D q) ↔ m.estimate n ω ∈ finiteChart) := by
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

private theorem interior_cont {q : V} (hq : q ∈ I) :
    Continuous (fun x ↦ density x q) := by
  have hk : Continuous (kernel (q 3)) := by
    have h := HalfStudentFiniteTruth.H_cont (b := 1) hq.2.2
    have he : kernel (q 3) = fun x ↦ (1/2 : ℝ) * H 1 (q 3) x := by funext x; simp [H]
    rw [he]
    exact h.const_mul _
  have hs : Continuous (selection (q 2) (q 3)) := by
    unfold selection
    simp only [ite_eq_right hq.2.1.2.ne, ite_eq_right hq.2.1.1.ne']
    apply continuousOn_univ.mp
    apply cdfInv_continuousOn.comp (f := fun z : ℝ ↦
      (q 3, alpha (q 2)*z*sqrt ((1+q 3)/(1+q 3*z^2))))
    · apply Continuous.continuousOn
      apply continuous_iff_continuousAt.mpr
      intro z
      fun_prop (disch := positivity [hq.2.2.1])
    · exact fun _ _ ↦ hq.2.2.1
  unfold density
  exact (continuous_const.mul (hk.comp ((continuous_id.sub continuous_const).div_const _))).mul
    (hs.comp ((continuous_id.sub continuous_const).div_const _))

/-- Borel graph of the positive-slant, positive-likelihood global optima.
Interior trials suffice for the comparison even at a contact point. -/
theorem win_measurable (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × V | z.2 ∈ D ∧ 0 < z.2 2 ∧
      0 < (∏ i, density (z.1 i) z.2) ∧
      ∀ v ∈ D, (∏ i, density (z.1 i) v) ≤ ∏ i, density (z.1 i) z.2} := by
  let S : Set ((Fin n → ℝ) × V) := univ ×ˢ D
  have hc (i : Fin 4) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hD : MeasurableSet D := (measurableSet_lt measurable_const (hc 1).measurable).inter
    ((measurableSet_Icc.preimage (hc 2).measurable).inter
      (measurableSet_Icc.preimage (hc 3).measurable))
  have hS : MeasurableSet S := MeasurableSet.univ.prod hD
  let L (z : S) (q : V) : ℝ := ∏ i, density (z.val.1 i) q
  let F (z : S) : EReal := L z z.val.2
  have hu : UpperSemicontinuous F := upperSemicontinuousOn_iff_restrict.mpr
    (upperSemicontinuousOn_product (fun _ hp ↦ density_nonneg hp) density_usc n)
  have hc' (q : V) (hq : q ∈ I) : Continuous (fun z : S ↦ L z q) :=
    continuous_finsetProd _ fun i _ ↦ (interior_cont hq).comp
      ((continuous_apply i).comp continuous_subtype_val.fst)
  have hclosed : IsClosed {z : S | ∀ q ∈ D, L z q ≤ L z z.val.2} := by
    rw [← isOpen_compl_iff, isOpen_iff_mem_nhds]
    intro z hz
    have hi : ∃ q ∈ I, L z z.val.2 < L z q := by
      by_contra! h
      apply hz
      intro q hq
      apply le_of_tendsto (tendsto_finsetProd Finset.univ fun i ↦
        fun _ ↦ density_approach hq (z.val.1 i))
      filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
        (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with e he he'
      exact h _ (approach_mem hq ⟨he, he'⟩)
    obtain ⟨q, hq, hlt⟩ := hi
    obtain ⟨a, ha, hb⟩ := exists_between hlt
    have hf : ∀ᶠ y in 𝓝 z, F y < (a : EReal) := hu z _ (EReal.coe_lt_coe_iff.mpr ha)
    filter_upwards [hf, ((hc' q hq).tendsto z).eventually (lt_mem_nhds hb)] with y hy hy'
    exact fun hm ↦ ((EReal.coe_lt_coe_iff.mp hy).trans hy').not_ge (hm q (interior_subset hq))
  let W := {z : S | 0 < z.val.2 2 ∧ 0 < F z ∧ ∀ q ∈ D, L z q ≤ L z z.val.2}
  have hw : MeasurableSet W :=
    (measurableSet_lt measurable_const
      ((hc 2).comp continuous_subtype_val.snd).measurable).inter
      ((measurableSet_lt measurable_const hu.measurable).inter hclosed.measurableSet)
  convert (MeasurableEmbedding.subtype_coe hS).measurableSet_image.mpr hw using 1
  ext z
  constructor
  · rintro ⟨hd, hs, hp, hm⟩
    refine ⟨⟨z, mem_univ _, hd⟩, ⟨hs, ?_, hm⟩, rfl⟩
    exact EReal.coe_pos.mpr hp
  · rintro ⟨w, ⟨hs, hp, hm⟩, rfl⟩
    exact ⟨w.2.2, hs, EReal.coe_pos.mp hp, hm⟩

private theorem density_bounds {C : ℝ} (hc : 0 < C)
    (hk : ∀ t ∈ Icc (0 : ℝ) 1, ∀ z, kernel t z ≤ C / (1 + z ^ 2 / 2))
    {q : V} (hq : q ∈ D) (x : ℝ) :
    density x q ≤ 2*C/q 1 ∧ density x q * (x-q 0)^2 ≤ 4*C*q 1 := by
  have h := density_upper hc hk hq x
  have ha := hq.1
  constructor
  · exact h.trans (div_le_self (by positivity) (by nlinarith [sq_nonneg ((x-q 0)/q 1)]))
  have hh := (le_div_iff₀ (by positivity : 0 < 1 + ((x-q 0)/q 1)^2/2)).mp h
  field_simp at hh
  nlinarith only [hh, mul_nonneg (density_nonneg hq x) (sq_nonneg (q 1))]

private theorem sample_separation {n : ℕ} {x : Fin n → ℝ} (hx : Function.Injective x) :
    ∃ δ > 0, ∀ i j, i ≠ j → 2 * δ < |x i - x j| := by
  have h : ∀ᶠ δ in 𝓝[>] (0 : ℝ), ∀ i j, i ≠ j → 2 * δ < |x i - x j| := by
    refine eventually_all.mpr fun i ↦ eventually_all.mpr fun j ↦ ?_
    by_cases hij : i = j
    · exact Eventually.of_forall fun _ h ↦ (h hij).elim
    have hp := abs_pos.mpr (sub_ne_zero.mpr (hx.ne hij))
    filter_upwards [nhdsWithin_le_nhds (gt_mem_nhds
      (show (0 : ℝ) < |x i - x j|/2 by positivity))] with d hd
    exact fun _ ↦ by linarith
  obtain ⟨δ, hd, hδ⟩ := (h.and self_mem_nhdsWithin).exists
  exact ⟨δ, hδ, hd⟩

/-- For small scale only one datum can be close to the join.
The remaining factors each contribute at most a constant times scale. -/
private theorem collapse {n : ℕ} (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) :
    ∃ B > 0, ∀ q ∈ D, q 1 ≤ 1 → (∏ i, density (x i) q) ≤ B * q 1 := by
  obtain ⟨δ, hd, hsep⟩ := sample_separation hx
  obtain ⟨C, hc, hk⟩ := kernel_bound
  let A := 4*C/δ^2
  have hA : 0 < A := by unfold A; positivity
  refine ⟨2*C*A^(n-1), by positivity, fun q hq hsmall ↦ ?_⟩
  have ha := hq.1
  obtain ⟨j, hj, hmin⟩ := Finset.exists_min_image (Finset.univ : Finset (Fin n))
    (fun i ↦ |x i-q 0|) ⟨⟨0, by omega⟩, Finset.mem_univ _⟩
  have hfar (i) (hi : i ∈ Finset.univ.erase j) : density (x i) q ≤ A * q 1 := by
    have hdist : δ ≤ |x i-q 0| := by
      have h := abs_sub_le (x i) (q 0) (x j)
      rw [abs_sub_comm (q 0)] at h
      linarith [hmin i (Finset.mem_univ i), hsep i j (Finset.mem_erase.mp hi).1]
    have hs := (sq_le_sq₀ hd.le (abs_nonneg _)).mpr hdist
    rw [sq_abs] at hs
    unfold A
    rw [div_mul_eq_mul_div, le_div_iff₀ (by positivity)]
    exact (mul_le_mul_of_nonneg_left hs (density_nonneg hq _)).trans
      (density_bounds hc hk hq _).2
  have hp := Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hq (x i)) hfar
  rw [Finset.prod_const, Finset.card_erase_of_mem hj, Finset.card_univ, Fintype.card_fin,
    mul_pow] at hp
  rw [← Finset.mul_prod_erase _ _ hj]
  calc
    _ ≤ 2*C/q 1 * (A^(n-1) * q 1^(n-1)) :=
      mul_le_mul (density_bounds hc hk hq _).1 hp
        (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq _) (by positivity)
    _ ≤ 2*C/q 1 * (A^(n-1) * q 1^2) := by
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      exact pow_le_pow_of_le_one ha.le hsmall (by omega)
    _ = _ := by field_simp

private theorem superlevel_box {n : ℕ} (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {L : ℝ} (hL : 0 < L) :
    ∃ M J : ℝ, ∀ q ∈ D, L ≤ (∏ i, density (x i) q) →
      |q 0| ≤ M ∧ |log (q 1)| ≤ J := by
  obtain ⟨B, hB, hb⟩ := collapse hn hx
  obtain ⟨C, hc, hk⟩ := kernel_bound
  let d := min 1 L
  have hd : 0 < d := lt_min one_pos hL
  let U := 2*C/d
  let R := sqrt (4*C*U/d)
  obtain ⟨k, _, hk'⟩ := Finset.exists_max_image (Finset.univ : Finset (Fin n))
    (fun i ↦ |x i|) ⟨⟨0, by omega⟩, Finset.mem_univ _⟩
  refine ⟨|x k| + R, max (-log (min 1 (L/B))) (log U), fun q hq hcomp ↦ ?_⟩
  have ha := hq.1
  have hlo : min 1 (L/B) ≤ q 1 := by
    rcases le_total (q 1) 1 with h | h
    · exact min_le_of_right_le ((div_le_iff₀' hB).mpr (hcomp.trans (hb q hq h)))
    · exact min_le_of_left_le h
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image (Finset.univ : Finset (Fin n))
    (fun i ↦ density (x i) q) ⟨k, Finset.mem_univ _⟩
  have hmax : d ≤ density (x j) q := by
    rcases le_total 1 (density (x j) q) with h | h
    · exact min_le_of_left_le h
    refine min_le_of_right_le (hcomp.trans ?_)
    have H := Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hq (x i)) hj
    rw [Finset.prod_const, Finset.card_univ, Fintype.card_fin] at H
    exact H.trans (pow_le_of_le_one (density_nonneg hq _) h (by omega))
  obtain ⟨hup, hdist⟩ := density_bounds hc hk hq (x j)
  have hhi : q 1 ≤ U := (le_div_iff₀' hd).mpr ((le_div_iff₀ ha).mp (hmax.trans hup))
  have hR : |x j-q 0| ≤ R := by
    apply Real.le_sqrt_of_sq_le
    rw [sq_abs, le_div_iff₀' hd]
    exact (mul_le_mul_of_nonneg_right hmax (sq_nonneg _)).trans
      (hdist.trans (mul_le_mul_of_nonneg_left hhi (by positivity)))
  constructor
  · linarith [abs_sub_abs_le_abs_sub (q 0) (x j), abs_sub_comm (x j) (q 0),
      hk' j (Finset.mem_univ j)]
  · exact abs_le.mpr ⟨neg_le.mp (le_max_of_le_left
      (neg_le_neg (log_le_log (by positivity) hlo))),
      le_max_of_le_right (log_le_log ha hhi)⟩
private theorem interior_bound {n : ℕ} (x : Fin n → ℝ) {B : ℝ}
    (hB : B ∈ upperBounds ((fun p ↦ ∏ i, density (x i) p) '' finiteChart))
    {q : V} (hq : q ∈ I) : ∏ i, density (x i) q ≤ B := by
  by_cases hp : 0 < q 3
  · exact hB ⟨_, ⟨hq, hp⟩, rfl⟩
  have hz := le_antisymm (not_lt.mp hp) hq.2.2.1
  let f (r : ℝ) : V := WithLp.toLp 2 ![q 0, q 1, q 2, r]
  have hc : Continuous f := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> first | exact continuous_const | exact continuous_id
  have he : f 0 = q := by ext i; fin_cases i <;> simp [f, hz]
  have hm : ∀ᶠ r in 𝓝[>] (0 : ℝ), f r ∈ finiteChart := by
    filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
      (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with r hr hr'
    exact ⟨⟨hq.1, hq.2.1, (show 0 < r from hr).le, hr'.le⟩, hr⟩
  have ht : Tendsto f (𝓝[>] 0) (𝓝[I] q) :=
    tendsto_nhdsWithin_iff.mpr ⟨by simpa [he] using
      (hc.continuousWithinAt (x := 0) (s := Ioi 0)).tendsto, hm.mono (fun _ h ↦ h.1)⟩
  apply le_of_tendsto (tendsto_finsetProd Finset.univ fun i _ ↦
    ((density_cont_interior (x i) q hq).tendsto.comp ht))
  filter_upwards [hm] with r hr
  exact hB ⟨_, hr, rfl⟩

/-- The maximum in the closure equals the supremum over finite slant
and finite degrees of freedom, including at an observed join. -/
theorem finite_supremum {n : ℕ} (x : Fin n → ℝ) {q : V} (hq : q ∈ D)
    (hm : IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q) :
    IsLUB ((fun p ↦ ∏ i, density (x i) p) '' finiteChart) (∏ i, density (x i) q) := by
  refine ⟨?_, ?_⟩
  · rintro _ ⟨p, hp, rfl⟩
    exact hm (finite_subset hp)
  · intro a ha
    have ht := tendsto_finsetProd (Finset.univ : Finset (Fin n))
      (fun i _ ↦ density_approach hq (x i))
    apply le_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
      (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with e he he'
    exact interior_bound x ha (approach_mem hq ⟨he, he'⟩)

/-- Every sample of at least three pairwise distinct observations has
a global optimum on the closed slant and inverse-df chart. -/
theorem attained_distinct {n : ℕ} (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) : ∃ q ∈ D, IsMaxOn (fun p ↦ ∏ i, density (x i) p) D q := by
  let L (q : V) := ∏ i, density (x i) q
  let q₀ : V := WithLp.toLp 2 ![0, 1, 0, 1]
  have hi : q₀ ∈ I := by norm_num [q₀, I]
  have hp : 0 < L q₀ := Finset.prod_pos fun i _ ↦
    mul_pos (mul_pos (div_pos (by norm_num) hi.1) (kernel_pos _ _))
      (sel_pos_interior hi.2.2.1 hi.2.1)
  obtain ⟨M, J, hB⟩ := superlevel_box hn hx hp
  let K := {q : V | |q 0| ≤ M ∧ exp (-J) ≤ q 1 ∧ q 1 ≤ exp J ∧
    q 2 ∈ Icc (-1 : ℝ) 1 ∧ q 3 ∈ Icc (0 : ℝ) 1}
  have hd : K ⊆ D := fun _ h ↦ ⟨(exp_pos _).trans_le h.2.1, h.2.2.2⟩
  have hbox (q) (hq : q ∈ D) (hc : L q₀ ≤ L q) : q ∈ K :=
    box_mem hq (hB q hq hc).1 (hB q hq hc).2
  have h₀ := hbox q₀ (interior_subset hi) le_rfl
  obtain ⟨_, _, hm⟩ := exists_measurable_product_argmax (compact_box M J) ⟨_, h₀⟩
    (fun _ hp ↦ density_nonneg (hd hp)) (density_usc.mono (fun _ hy ↦ ⟨hy.1, hd hy.2⟩)) n
  obtain ⟨hq, hmax⟩ := hm x
  refine ⟨_, hd hq, isMaxOn_iff.mpr fun p hp ↦ ?_⟩
  rcases le_total (L q₀) (L p) with h | h
  · exact hmax (hbox p hp h)
  · exact h.trans (hmax h₀)

variable [IsProbabilityMeasure P]

theorem attained_ae (s : IIDSample P (Q b t)) {n : ℕ} (hn : 3 ≤ n) :
    ∀ᵐ ω ∂P, ∃ q, globalFit s n ω q := by
  let _ : NullSingletonClass (Q b t) := by unfold HalfStudentFiniteTruth.Q; infer_instance
  filter_upwards [Threshold.ae_injective_obs s] with ω hω
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  have hx : Function.Injective x := fun _ _ h ↦ Fin.ext (hω h)
  obtain ⟨q, hq, hm⟩ := attained_distinct hn hx
  refine ⟨q, hq, fun p hp ↦ ?_⟩
  rw [← Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n,
    ← Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) q) n]
  exact hm hp
/-- Measurable global fits that detect finite-parameter attainment even in a tie. -/
theorem exists_prefer_finite (s : IIDSample P (Q b t)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P,
      globalFit s n ω (m.estimate n ω) ∧
      ((∃ q ∈ finiteChart, globalFit s n ω q) ↔ m.estimate n ω ∈ finiteChart) := by
  obtain ⟨m, hm⟩ := lift_rule s
  refine ⟨m, fun n hn ↦ ?_⟩
  filter_upwards [hm n, attained_ae s hn] with ω hω ha
  obtain ⟨q, hq, hmax⟩ := ha
  obtain ⟨hp, h, he⟩ := hω ⟨q, hq, isMaxOn_iff.mpr hmax⟩
  have hf : globalFit s n ω (m.estimate n ω) := ⟨hp, isMaxOn_iff.mp h⟩
  refine ⟨hf, ?_, fun hi ↦ ⟨_, hi, hf⟩⟩
  rintro ⟨p, hi, _, hm⟩
  exact he.mp ⟨p, hi, isMaxOn_iff.mpr hm⟩

theorem exists_global_ae (s : IIDSample P (Q b t)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, globalFit s n ω (m.estimate n ω) := by
  obtain ⟨m, hm⟩ := exists_prefer_finite s
  exact ⟨m, fun n hn ↦ (hm n hn).mono (fun _ h ↦ h.1)⟩

/-- Measurable global fit with probability tending to one in inward units. -/
theorem exists_global (_hb : 0 < b) (_ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t)) :
    ∃ m : EstimatorSequence Ω V,
      Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨m, hm⟩ := exists_global_ae s
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 3] with n hn
  exact (ae_iff.mp (hm n hn)).symm

#print axioms win_measurable
#print axioms global_consistent
#print axioms finite_supremum
#print axioms attained_distinct
#print axioms exists_prefer_finite

end Asymptotics.SkewTHalfAttainment
end
