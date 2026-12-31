module

public import Asymptotics.Families.FKMLMixedScore
public import Asymptotics.Families.FKMLJointPeaks
import all Asymptotics.Convex.RandomDomainPair
import all Asymptotics.Families.FKMLFractionalOptimal
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint mixed FKML endpoint, optimized gain and central score

## Deviations
Issue #114. The log gain is for the compensated power criterion. For a
reported shift other than its exact optimizer we require feasibility and
a vanishing canonical score in probability. This is a transfer result,
without a localization assumption on the reported shift.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Endpoint Asymptotics.Edge
open Asymptotics.Face Asymptotics.RandomDomain
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ}

private theorem tilted {D : ℕ → Set ℝ} {S : Set ℝ} {f : ℕ → ℝ → ℝ} {F : ℝ → ℝ}
    {a e : ℕ → ℝ} {b : ℝ} {p : ℕ → ℝ} (hp : Surrounds p)
    (hg : ∀ n, ConcaveOn ℝ (D n) (f n) ∧ a n ∈ D n ∧
      IsMaxOn (fun x ↦ f n x - e n * x) (D n) (a n))
    (hz : IsOpen S ∧ ContinuousOn F S ∧ b ∈ S ∧ ∀ x ∈ S, x ≠ b → F x < F b)
    (hv : ∀ i, Tendsto (fun n ↦ ratio (D n) (f n) (p i)) atTop (𝓝 (ratio S F (p i))))
    (he : Tendsto e atTop (𝓝 0)) :
    Tendsto (fun n ↦ (a n, f n (a n))) atTop (𝓝 (b, F b)) := by
  have h := maximize_ratios hp (D := D) (a := a) (f := fun n x ↦ f n x - e n * x)
    (fun n ↦ ⟨by
      refine ⟨(hg n).1.1, ?_⟩
      intro x hx y hy c d hc hd hcd
      have hi := (hg n).1.2 hx hy hc hd hcd
      simp only [smul_eq_mul] at hi ⊢
      linarith, (hg n).2⟩) hz (by
        intro i
        have h := (hv i).mul
          (Real.continuous_exp.continuousAt.tendsto.comp (he.mul_const (p i)).neg)
        simp only [zero_mul, neg_zero, Real.exp_zero, mul_one] at h
        refine h.congr' (Eventually.of_forall fun n ↦ ?_)
        unfold ratio
        by_cases hn : p i ∈ D n <;> simp [hn, sub_eq_add_neg, Real.exp_add])
  have h' := h.snd_nhds.add (he.mul h.fst_nhds)
  simp only [zero_mul, add_zero, sub_add_cancel] at h'
  exact h.fst_nhds.prodMk_nhds h'

def residualAt (g : IIDSample P (gapLaw t r)) (n : ℕ) (w : Ω) :=
  Edge.score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun i ↦ g.obs i w)

omit [IsProbabilityMeasure P] in
private theorem optimal (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (g : IIDSample P (gapLaw t r))
    {n : ℕ} {w : Ω} {z : ℝ} (hn : 0 < n) (hw : ∀ i < n, 0 < g.obs i w)
    (hz : z ∈ FKMLJoint.region t r g n w) :
    IsMaxOn (fun x ↦ FKMLJoint.objective t r g n w x - residualAt g n w z * x)
      (FKMLJoint.region t r g n w) z := by
  apply isMaxOn_iff.mpr
  intro v hv
  by_cases h : v = z
  · subst v; exact le_rfl
  have hr : 0 < scale 1 (1 / t) n :=
    Real.rpow_pos_of_pos (mul_pos one_pos (Nat.cast_pos.mpr hn)) _
  have hs := Finset.sum_lt_sum_of_nonempty
    (show (Finset.range n).Nonempty from ⟨0, Finset.mem_range.mpr hn⟩)
    (fun i hi ↦ mark_tangent (mul_pos hr (hw i (Finset.mem_range.mp hi)))
      (hv i (Finset.mem_range.mp hi)) (hz i (Finset.mem_range.mp hi)) h)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hs
  have hb := mul_lt_mul_of_pos_left hs (sub_pos.mpr (exponent ht).1)
  unfold FKMLJoint.objective Window.sampleLog Window.sampleDistance residualAt Edge.score
  linear_combination hb.le

omit [IsProbabilityMeasure P] in
private theorem sample_ratio (g : IIDSample P (gapLaw t r))
    {m : ℕ} (v : Fin m → ℝ) (n : ℕ) (w : Ω) (i : Fin m) :
    Window.ratio (Window.sampleRecord 1 (1 / t) g v n w i) =
      ratio (FKMLJoint.region t r g n w) (FKMLJoint.objective t r g n w) (v i) := by
  rw [Window.sample_eq]
  simp only [ratio, FKMLJoint.region, FKMLJoint.objective, mem_ofPred_eq, Window.ratio]
  split <;> simp_all

def PeakLaw (g : IIDSample P (gapLaw t r)) (Y : ℕ → Ω → ℝ) (Z : ℕ → Ω → V) : Prop :=
  TendstoInDistribution
    (fun n w ↦ ((Y n w, FKMLJoint.objective t r g n w (Y n w)), Z n w))
    atTop (fun z : PoissonSpace × V ↦ (FKMLJoint.peak (1 / t) z.1, z.2))
    (fun _ ↦ P) ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r)))

/-- Transfer with an accompanying statistic in a separable normed group. -/
theorem transfer_joint {G : Type*} [NormedAddCommGroup G] [CompleteSpace G] [MeasurableSpace G] [BorelSpace G]
    [SecondCountableTopology G] {T : Measure G} [IsProbabilityMeasure T]
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (g : IIDSample P (gapLaw t r)) (Z : ℕ → Ω → G)
    (hf : ∀ (m : ℕ) (v : Fin m → ℝ), TendstoInDistribution
      (fun n w ↦ (Window.sampleRecord 1 (1 / t) g v n w, Z n w))
      atTop (fun z : PoissonSpace × G ↦ (Window.limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod T))
    {Y : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P, Accurate g i.1 i.2 (Y i.1 i.2) ε) :
    TendstoInDistribution
    (fun n w ↦ ((Y n w, FKMLJoint.objective t r g n w (Y n w)), Z n w))
    atTop (fun z : PoissonSpace × G ↦ (FKMLJoint.peak (1 / t) z.1, z.2))
    (fun _ ↦ P) ((poissonLaw (1 / t)).prod T) := by
  let e := fun n w ↦ residualAt g n w (Y n w)
  have ho (i) := (g.law i).aemeasurable
  have hem (n : ℕ) : AEMeasurable (e n) P := by
    unfold e residualAt Edge.score
    fun_prop
  have he : TendstoInMeasure P e atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have H : ∀ᶠ i in highProbability P, |e i.1 i.2| < ε :=
      (hY ε hε).mono fun _ h ↦ h.2
    simpa only [sub_zero, Real.norm_eq_abs, not_lt] using highProbability_iff.mp H
  have hobs : ∀ᵐ w ∂P, ∀ i, 0 < g.obs i w := by
    apply ae_all_iff.mpr
    intro i
    exact ((g.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae (by linarith [ht.1]) hr)
  have hgood : ∀ᶠ i in highProbability P, 0 < i.1 ∧ (∀ j, 0 < g.obs j i.2) ∧
      Y i.1 i.2 ∈ FKMLJoint.region t r g i.1 i.2 := by
    have hpos : ∀ᶠ i in highProbability P, ∀ j, 0 < g.obs j i.2 :=
      highProbability_of_ae (Eventually.of_forall fun _ ↦ hobs)
    filter_upwards [highProbability_atTop P (eventually_gt_atTop 0), hpos, hY 1 one_pos]
      with i hn hi hy
    exact ⟨hn, hi, hy.1⟩
  have hq : QuasiMeasurePreserving (fun z : PoissonSpace × G ↦ z.1)
      ((poissonLaw (1 / t)).prod T)
      (poissonLaw (1 / t)) := Measure.quasiMeasurePreserving_fst
  obtain ⟨p, hp⟩ := exists_surrounds ℝ
  have h0 := hf 0 0
  refine limit_of_finite_tests
    (X := fun n w i ↦ (ratio (FKMLJoint.region t r g n w)
      (FKMLJoint.objective t r g n w) (p i), Z n w, e n w))
    (Z := fun z : PoissonSpace × G ↦ fun i ↦ (ratio (FKMLJoint.limitRegion t z.1)
      (poissonLogLimit (1 / t) z.1) (p i), z.2, (0 : ℝ)))
    (D := fun n w ↦ 0 < n ∧ (∀ j, 0 < g.obs j w) ∧ Y n w ∈ FKMLJoint.region t r g n w)
    ?_ ?_ ?_ (highProbability_iff.mp hgood) ?_
  · intro m
    have h := (hf m (fun i ↦ p i)).prodMk_of_tendstoInMeasure_const _ _ _ he hem
    have hc : Continuous (fun x : ((Fin m → ℝ × ℝ) × G) × ℝ ↦
        fun i ↦ (Window.ratio (x.1.1 i), x.1.2, x.2)) := by
      unfold Window.ratio
      fun_prop
    have hh := h.continuous_comp hc
    simp only [Function.comp_def, sample_ratio, Window.ratio_limit] at hh
    exact hh
  · intro n
    refine ((hm n).prodMk ?_).prodMk (h0.forall_aemeasurable n).snd
    unfold FKMLJoint.objective Window.sampleLog Window.logMark Window.sampleDistance
    fun_prop
  · exact ((peak_measurable (exponent ht).1 (exponent ht).2).comp_quasiMeasurePreserving
      hq).prodMk h0.aemeasurable_limit.snd
  filter_upwards [hq.ae (TwoEndpoint.fractional (exponent ht).1 (exponent ht).2)]
    with z hz u w _ hg hv
  refine Tendsto.prodMk_nhds ?_ (hv 0).snd_nhds.fst_nhds
  refine tilted hp (D := fun n ↦ FKMLJoint.region t r g (u n) (w n))
    (S := FKMLJoint.limitRegion t z.1)
    (f := fun n ↦ FKMLJoint.objective t r g (u n) (w n))
    (F := poissonLogLimit (1 / t) z.1) (a := fun n ↦ Y (u n) (w n))
    (b := poissonRoot (1 / t) z.1) (e := fun n ↦ e (u n) (w n))
    ?_ ⟨hz.isOpen, hz.cont, hz.mem, hz.strict⟩ (fun i ↦ (hv i).fst_nhds) (hv 0).snd_nhds.snd_nhds
  intro n
  obtain ⟨hn, hw, hy⟩ := hg n
  exact ⟨canonical_concave (exponent ht).1 g hn (fun j _ ↦ hw j), hy,
    optimal ht g hn (fun j _ ↦ hw j) hy⟩

/-- A vanishing score error suffices for joint convergence of the shift,
the canonical gain at that shift and the regular score. -/
theorem transfer (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (g : IIDSample P (gapLaw t r)) (Z : ℕ → Ω → V)
    (hf : ∀ (m : ℕ) (v : Fin m → ℝ), TendstoInDistribution
      (fun n w ↦ (Window.sampleRecord 1 (1 / t) g v n w, Z n w))
      atTop (fun z : PoissonSpace × V ↦ (Window.limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r))))
    {Y : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P, Accurate g i.1 i.2 (Y i.1 i.2) ε) :
    PeakLaw g Y Z :=
  transfer_joint ht hr g Z hf hm hY

variable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))

def oracle (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (g : IIDSample P (gapLaw t r)) :=
  poleFit ⟨by linarith [ht.1], ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩ g

include ht hr

omit [IsProbabilityMeasure P] in
theorem oracle_accurate (g : IIDSample P (gapLaw t r)) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate g i.1 i.2 (oracle ht hr g i.1 i.2) ε := by
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
  obtain ⟨hf, hs⟩ := poleFit_spec ⟨by linarith [ht.1], ht.2⟩
    ⟨hr.1, by linarith [hr.2]⟩ g hi i.2
  exact ⟨hf, by unfold oracle; rw [hs, abs_zero]; exact hε⟩

theorem left_transfer (s : IIDSample P unitLaw) {Y : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (leftGaps s t r) i.1 i.2 (Y i.1 i.2) ε) :
    PeakLaw (leftGaps s t r) Y (normalizedScore s (score t r)) :=
  transfer ht ⟨hr.1, by linarith [hr.2]⟩ _ _ (fun _ ↦ left_joint ht hr s) hm hY

theorem right_transfer (s : IIDSample P unitLaw) {Y : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s r t) i.1 i.2 (Y i.1 i.2) ε) :
    PeakLaw (rightGaps s r t) Y (normalizedScore s (fun u ↦ score t r (1 - u))) :=
  transfer ht ⟨hr.1, by linarith [hr.2]⟩ _ _ (fun _ ↦ right_joint ht hr s) hm hY

theorem left_peak (s : IIDSample P unitLaw) :
    PeakLaw (leftGaps s t r) (oracle ht hr (leftGaps s t r)) (normalizedScore s (score t r)) :=
  left_transfer ht hr s (ae_poleFit _ _ _) (oracle_accurate ht hr _)

theorem right_peak (s : IIDSample P unitLaw) :
    PeakLaw (rightGaps s r t) (oracle ht hr (rightGaps s r t))
      (normalizedScore s (fun u ↦ score t r (1 - u))) :=
  right_transfer ht hr s (ae_poleFit _ _ _) (oracle_accurate ht hr _)

end Asymptotics.FKMLMixed
