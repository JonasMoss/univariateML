module

public import Asymptotics.Families.EdgeMoment

set_option linter.style.header false

/-! # Measurable fitting on closed restrictions through truth

A single event of probability tending to one gives attainment for every closed
restriction through truth. In particular the graph equating the
positive broad scale to a continuous function of the join and narrow
width is closed, even if that function takes nonpositive values away
from truth. Joint upper semicontinuity yields a measurable selector.

## Deviations

The chart uses oriented data and allows exact zero narrow width.
The broad scale stays positive. The selector has no optimality guarantee
on the exceptional samples where no finite maximum exists.
-/

@[expose] public section

open Set MeasureTheory Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ} {b : ℕ → ℝ → ℝ → ℝ}

theorem Family.closed_attainment (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (s : IIDSample P (halfLaw (L v) c)) :
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ S : Set (ℝ × ℝ × ℝ), IsClosed S → (0, 0, 0) ∈ S →
      ∃ z ∈ S, IsMaxOn (exactGain (L v) φ c (fun i : Fin n ↦ s.obs i ω)) S z ∧
        0 ≤ exactGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) z}) atTop (𝓝 0) := by
  obtain ⟨γ, hγ, ht⟩ := hd.consistent s 1 one_pos
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx
  intro hno hbox
  apply hno
  intro S hS h0
  let x := fun i : Fin n ↦ s.obs i ω
  have hu : UpperSemicontinuous (exactGain (L v) φ c x) :=
    (h.exactGain_usc hd.cont n).comp (continuous_const (y := x) |>.prodMk continuous_id)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs : 0 < sqrt n := sqrt_pos.mpr hn'
  have hc : 0 < n * c := mul_pos hn' h.peak
  let K := Icc (-(n * c)) (n * c) ×ˢ Icc 0 (n : ℝ) ×ˢ Icc (-(sqrt n)) (sqrt n)
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hz : (0, 0, 0) ∈ K := ⟨⟨neg_nonpos.mpr hc.le, hc.le⟩, ⟨le_rfl, hn'.le⟩,
    neg_nonpos.mpr hs.le, hs.le⟩
  have hne : (K ∩ S).Nonempty := ⟨_, hz, h0⟩
  obtain ⟨z, hzS, hm⟩ := UpperSemicontinuousOn.exists_isMaxOn hne
    (hk.inter_right hS) (hu.upperSemicontinuousOn _)
  have had : Admissible (fun i ↦ c * n * x i) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le hn'.le) (hx i).le⟩
  have hzero : exactGain (L v) φ c x (0, 0, 0) = 0 := by
    rw [exactGain_eq (z := (0, 0, 0)) had]
    have hmax (i : Fin n) := max_eq_left (show 0 ≤ x i from (hx i).le)
    simp [heldGain, sampleGain, broadGain, hmax, h.zero _ h.shape]
  have hbound : 0 ≤ exactGain (L v) φ c x z := hzero.ge.trans (hm ⟨hz, h0⟩)
  refine ⟨z, hzS.2, isMaxOn_iff.mpr ?_, hbound⟩
  rintro ⟨D, A, r⟩ hmem
  by_cases ha : Admissible (fun i ↦ c * n * x i) D A
  · rcases le_total (heldGain (L v) φ c x D A r) 0 with hg | hg
    · rw [exactGain_eq (z := (D, A, r)) ha]
      exact le_trans (by simpa using EReal.coe_le_coe_iff.mpr hg) hbound
    obtain ⟨hD, hA, hr⟩ := hbox D A r ha
      ((mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hn'.le) hγ.le).trans hg)
    rw [abs_div, abs_of_pos hc, div_lt_one hc] at hD
    rw [abs_div, abs_of_pos hs, div_lt_one hs] at hr
    exact hm ⟨⟨abs_le.mp hD.le, ⟨ha.1, ((div_lt_one hn').mp hA).le⟩, abs_le.mp hr.le⟩, hmem⟩
  rw [exactGain_bot (z := (D, A, r)) ha]
  exact bot_le

/-- The constraint can include disconnected components and depend on n.
Coordinates are the scaled join, narrow width and log broad width. -/
def RestrictedExact (l φ : ℝ → ℝ) (c : ℝ) (S : Set (ℝ × ℝ × ℝ))
    {n : ℕ} (x : Fin n → ℝ) (D A r : ℝ) : Prop :=
  Admissible (fun i ↦ c * n * x i) D A ∧ (D, A, r) ∈ S ∧
  ∀ d a t, Admissible (fun i ↦ c * n * x i) d a → (d, a, t) ∈ S →
    heldGain l φ c x d a t ≤ heldGain l φ c x D A r

structure RestrictedFit {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ)
    (S : ℕ → Set (ℝ × ℝ × ℝ)) (D A r : ℕ → Ω → ℝ) : Prop where
  meas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P
  exact : Tendsto (fun n : ℕ ↦ P {ω | ¬ RestrictedExact l φ c (S n) (fun i : Fin n ↦ s.obs i ω)
    (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)

theorem Family.restricted_exists (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (s : IIDSample P (halfLaw (L v) c)) {S : ℕ → Set (ℝ × ℝ × ℝ)}
    (hS : ∀ n, IsClosed (S n)) (h0 : ∀ n, (0, 0, 0) ∈ S n) :
    ∃ D A r, RestrictedFit s (L v) φ c S D A r := by
  choose f hf hsel using fun n ↦ exists_measurable_argmax_when_attained
    (F := exactGain (L v) φ c (n := n))
    (isSigmaCompact_univ.of_isClosed_subset (hS n) (subset_univ _)) ⟨_, h0 n⟩
    (fun K _ _ _ ↦ (h.exactGain_usc hd.cont n).upperSemicontinuousOn (univ ×ˢ K))
  let z := fun n ω ↦ f n (fun i : Fin n ↦ s.obs i ω)
  refine ⟨fun n ω ↦ (z n ω).1, fun n ω ↦ (z n ω).2.1, fun n ω ↦ (z n ω).2.2, ?_, ?_⟩
  · intro n
    exact (hf n).comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (h.closed_attainment hd s) (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hno hex
  apply hno
  let x := fun i : Fin n ↦ s.obs i ω
  obtain ⟨q, hq, hm, hg⟩ := hex (S n) (hS n) (h0 n)
  have hmax := (hsel n x).2 ⟨q, hq, hm⟩
  have ha : Admissible (fun i ↦ c * n * x i) (f n x).1 (f n x).2.1 := by
    by_contra hbad
    have hn : 0 ≤ exactGain (L v) φ c x (f n x) := hg.trans (hmax hq)
    rw [exactGain_bot hbad] at hn
    simp at hn
  refine ⟨ha, (hsel n x).1, fun d a t had hb' ↦ EReal.coe_le_coe_iff.mp ?_⟩
  exact (exactGain_eq (z := (d, a, t)) had).ge.trans
    ((hmax (show (d, a, t) ∈ S n from hb')).trans (exactGain_eq ha).le)

theorem Family.moment_exists (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (s : IIDSample P (halfLaw (L v) c)) (hb : ∀ n, Continuous (Function.uncurry (b n)))
    (hz : ∀ n, b n 0 0 = 1) :
    ∃ D A r, MomentFit s (L v) φ c b D A r := by
  let S (n : ℕ) := {z : ℝ × ℝ × ℝ | exp (z.2.2 / sqrt n) = b n z.1 z.2.1}
  have hS (n : ℕ) : IsClosed (S n) :=
    isClosed_eq (by fun_prop) ((hb n).comp (continuous_fst.prodMk continuous_snd.fst))
  have h0 (n : ℕ) : (0, 0, 0) ∈ S n := by simp [S, hz]
  obtain ⟨D, A, r, hf⟩ := h.restricted_exists hd s hS h0
  exact ⟨D, A, r, hf.meas, hf.exact⟩

end Asymptotics.ThinEdge
