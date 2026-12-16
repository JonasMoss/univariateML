module

public import Asymptotics.Families.EdgeBox
public import Asymptotics.Families.EdgeTransfer
public import Asymptotics.Families.EdgeConsistency
public import Asymptotics.Families.EdgeRate
public import Asymptotics.Families.EdgeWald

set_option linter.style.header false

/-! # Capturing a global held-shape fit in compact windows

First obtain physical consistency for all sufficiently competitive trials.
A tight exact fit can then be represented in a window with large join and
scale bounds and small positive width cutoff. Hard contact remains a
separate part of every window.

## Deviations

The window capture lemma takes scaled tightness and global optimality
with probability tending to one as inputs. It does not require that
maximizers be unique on the sample.
-/

@[expose] public section

open Filter Topology Set MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

theorem RadialLoss.consistent [IsProbabilityMeasure P] {l : ℝ → ℝ} (h : RadialLoss l φ c)
    (s : IIDSample P (halfLaw l c)) : HeldConsistent s l φ c :=
  (h.compact s).consistent (fun _ ↦ h.compact_separation s)

def Exact (l φ : ℝ → ℝ) (c : ℝ) {n : ℕ} (x : Fin n → ℝ) (D A r : ℝ) : Prop :=
  Admissible (fun i ↦ c * n * x i) D A ∧
  ∀ d a t, Admissible (fun i ↦ c * n * x i) d a →
    heldGain l φ c x d a t ≤ heldGain l φ c x D A r

noncomputable def fitReport (D A r : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) : ℝ × ℝ × ℝ × ℝ :=
  (D n ω, A n ω, r n ω, if A n ω = 0 then 1 else 0)

structure HeldFit (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ) (D A r : ℕ → Ω → ℝ) : Prop where
  meas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P
  exact : Tendsto (fun n : ℕ ↦ P {ω | ¬ Exact l φ c (fun i : Fin n ↦ s.obs i ω)
    (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)

variable {D A r : ℕ → Ω → ℝ}

theorem HeldFit.report_meas {s : IIDSample P ν} {l : ℝ → ℝ} (fit : HeldFit s l φ c D A r)
    (n : ℕ) : AEMeasurable (fitReport D A r n) P := by
  have hm : Measurable (fun z : ℝ × ℝ × ℝ ↦
      (z.1, z.2.1, z.2.2, if z.2.1 = 0 then (1 : ℝ) else 0)) := by
    exact measurable_fst.prodMk (measurable_snd.fst.prodMk (measurable_snd.snd.prodMk
      (Measurable.ite (measurableSet_eq_fun measurable_snd.fst measurable_const)
        measurable_const measurable_const)))
  exact hm.comp_aemeasurable (fit.meas n)

theorem Exact.nonneg (h : Family L c v) {n : ℕ} {x : Fin n → ℝ} {d a t : ℝ}
    (hx : ∀ i, 0 < x i) (hf : Exact (L v) φ c x d a t) :
    0 ≤ heldGain (L v) φ c x d a t := by
  have had : Admissible (fun i ↦ c * n * x i) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg _)) (hx i).le⟩
  have hz (i : Fin n) : max (x i) 0 = x i := max_eq_left (hx i).le
  simpa [heldGain, sampleGain, broadGain, hz, h.zero _ h.shape] using hf.2 0 0 0 had

def FitTight (P : Measure Ω) (D A r : ℕ → Ω → ℝ) : Prop :=
  ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
    P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ |r n ω| ≤ B)} ≤ ENNReal.ofReal ε

private theorem scale_near {M δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ z : ℝ, |z| ≤ M →
      1 / 2 ≤ exp (z / sqrt n) ∧ exp (z / sqrt n) ≤ 1 + δ := by
  have ht : Tendsto (fun n : ℕ ↦ M / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hp := log_pos (show (1 : ℝ) < 2 by norm_num)
  have hq := log_pos (show 1 < 1 + δ by linarith)
  filter_upwards [ht.eventually (gt_mem_nhds (lt_min hp hq))] with n hn z hz
  have ha : |z / sqrt n| < min (log 2) (log (1 + δ)) := by
    rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact (div_le_div_of_nonneg_right hz (sqrt_nonneg _)).trans_lt hn
  obtain ⟨hl,hu⟩ := lt_min_iff.mp ha
  constructor
  · rw [one_div, ← exp_log (by norm_num : (0:ℝ) < 2), ← exp_neg, exp_le_exp]
    linarith [(abs_lt.mp hl).1]
  exact (le_log_iff_exp_le (by positivity)).mp ((le_abs_self _).trans hu.le)

variable [IsProbabilityMeasure P] {s : IIDSample P (halfLaw (L v) c)}

theorem HeldFit.tight {I : ℝ} {f : ℝ → ℝ} (fit : HeldFit s (L v) φ c D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I)) :
    FitTight P D A r := by
  refine h.held_rate s (hd.consistent s) hb hI hs fit.meas ?_
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds fit.exact
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [sample_pos s] with ω hx
  intro hno he
  exact hno ⟨he.1, Exact.nonneg h (fun i ↦ hx i) he⟩

omit [IsProbabilityMeasure P] in
theorem HeldFit.capture (fit : HeldFit s (L v) φ c D A r)
    (h : Family L c v) (hφ : Continuous φ) (hm : StrictMonoOn φ (Ici 0))
    (ht : FitTight P D A r) (hsel : HardSelection s (L v) φ c)
    {ε : ℝ} (he : 0 < ε) :
    ∃ B₀ > 0, ∃ δ₀ > 0, ∀ B : ℝ, B₀ ≤ B → ∀ δ : ℝ, ∀ hd : 0 < δ, δ ≤ δ₀ →
      ∀ hB : 0 < B, ∀ hdB : δ ≤ B,
      let q := boxTrials h.peak hB hd hdB
      ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∃ t, IsMaxOn (q.actual h s hφ n ω).2 univ t ∧
        q.report ((q.actual h s hφ n ω).1,t) = fitReport D A r n ω} ≤ ENNReal.ofReal ε := by
  let e := ε / 3
  have hp : 0 < e := by unfold e; positivity
  obtain ⟨M,hM,hbound⟩ := ht e hp
  obtain ⟨d,hd',hgap⟩ := hsel M e hp
  refine ⟨M,hM,d,hd',?_⟩
  intro B hMB δ hd hδ hB hdB q
  have he' := fit.exact.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hp))
  filter_upwards [hbound, hgap, he', scale_near (M := M) hd', eventually_gt_atTop 0]
    with n hn hg hf hs hn'
  have hall := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hn hg)) hf.le)
  rw [← ENNReal.ofReal_add hp.le hp.le, ← ENNReal.ofReal_add (by positivity) hp.le,
    show e + e + e = ε by unfold e; ring] at hall
  refine le_trans (measure_mono_ae ?_) hall
  filter_upwards [sample_pos s] with ω hx
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  intro hno
  by_contra! hgood
  obtain ⟨⟨⟨hD, hA, hr⟩, hmargin⟩, hex⟩ := hgood
  apply hno
  refine q.max_of_global h s hφ hm hn' hx hex.1 ?_ hex.2
  refine box_covers h.peak hB hd hdB (hD.trans hMB) ?_ (hA.trans hMB) (hr.trans hMB)
  by_cases ha : δ ≤ A n ω
  · exact Or.inr ha
  obtain ⟨Y,hY⟩ := (finite_range (depths s c n ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn'⟩⟩)
  have hy : 0 ≤ Y := by
    obtain ⟨i,hi⟩ := hY.1
    rw [← hi, depths]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  have had : Admissible (depths s c n ω) Y 0 :=
    ⟨le_rfl, fun _ i ↦ hY.2 (mem_range_self i)⟩
  obtain ⟨hb,hb'⟩ := hs _ hr
  have hj : D n ω - Y ≤ M := (sub_le_self _ hy).trans ((le_abs_self _).trans hD)
  exact Or.inl (hmargin.winner h.peak hm hY hex.1 hb hb' hj
    ((le_of_not_ge ha).trans hδ) (hex.2 Y 0 _ had)).1

end Asymptotics.ThinEdge
