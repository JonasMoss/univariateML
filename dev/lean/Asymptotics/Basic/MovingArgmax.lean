module

public import Mathlib.Topology.Sequences
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import Mathlib.Topology.Order.Basic
import Mathlib.Analysis.Real.Sqrt
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# Local comparison on changing feasible sets

Pathwise version of the comparison argument in `research/law-closure/held.md`.
Only subsequences of the chosen near maximizers need an upper bound. The
lower comparison may use a smaller class of trials reaching the optimal
value in the limit, even when the limiting maximizer is never feasible.
The value and optimizer converge jointly. Exact face identification
requires a further comparison against collapsing positive widths.

## Deviations

Criteria are real on their feasible sets, with arbitrary values elsewhere.
No extension by minus infinity, continuity of the objectives, or measurable
choice of recovery trials is required. Existence of the near maximizers,
localization and the probabilistic coupling are inputs. The open endpoint
example is a pathwise test of the theorem, conditional on endpoint convergence.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.MovingArgmax

variable {X : Type*} {D : ℕ → Set X} {f : ℕ → X → ℝ} {w : ℕ → X} {r : ℕ → ℝ}
  {S : Set X} {F : X → ℝ} {a : X}

/-- Feasibility and domination up to a vanishing total criterion error. -/
def Near (D : ℕ → Set X) (f : ℕ → X → ℝ) (w : ℕ → X) (r : ℕ → ℝ) : Prop :=
  Tendsto r atTop (𝓝 0) ∧ ∀ᶠ n in atTop, w n ∈ D n ∧
    ∀ y ∈ D n, f n y ≤ f n (w n) + r n

/-- For every level below the target, some feasible trial eventually
beats it. Different levels and sample sizes may use different trials. -/
def Reaches (D : ℕ → Set X) (f : ℕ → X → ℝ) (v : ℝ) : Prop :=
  ∀ b < v, ∀ᶠ n in atTop, ∃ y ∈ D n, b < f n y

/-- It suffices to recover a class of comparison points whose limiting
values approach the optimum. Recovery is expressed by strict lower levels
so that no boundedness of trial values is necessary. -/
theorem reaches_of_trials {T : Set X}
    (hd : ∀ b < F a, ∃ x ∈ T, b < F x)
    (ht : ∀ x ∈ T, ∃ y : ℕ → X, (∀ᶠ n in atTop, y n ∈ D n) ∧
      ∀ b < F x, ∀ᶠ n in atTop, b < f n (y n)) :
    Reaches D f (F a) := by
  intro b hb
  obtain ⟨x, hx, hb'⟩ := hd b hb
  obtain ⟨y, hy, ht'⟩ := ht x hx
  filter_upwards [hy, ht' b hb'] with n hn hn'
  exact ⟨y n, hn, hn'⟩

theorem Near.lower (h : Near D f w r) {v : ℝ} (hr : Reaches D f v) :
    ∀ b < v, ∀ᶠ n in atTop, b < f n (w n) := by
  intro b hb
  obtain ⟨c, hbc, hc⟩ := exists_between hb
  filter_upwards [h.2, hr c hc, h.1.eventually (gt_mem_nhds (sub_pos.mpr hbc))]
    with n hn hn' he
  obtain ⟨y, hy, hy'⟩ := hn'
  linarith only [hy', he, hn.2 y hy]

section Compact

variable [TopologicalSpace X] {K : Set X}

/-- The upper limit condition need only hold at cluster points of winners.
It includes feasibility of these limits in the proposed limiting domain. -/
def Upper (f : ℕ → X → ℝ) (w : ℕ → X) (S : Set X) (F : X → ℝ) : Prop :=
  ∀ (φ : ℕ → ℕ), StrictMono φ → ∀ x, Tendsto (w ∘ φ) atTop (𝓝 x) →
    x ∈ S ∧ ∀ b > F x, ∀ᶠ j in atTop, f (φ j) (w (φ j)) < b

/-- Every convergent subsequence has an optimal limit and recovers the
optimal value, including in the presence of multiple optimal parameters. -/
theorem cluster (hn : Near D f w r) (hr : Reaches D f (F a)) (hu : Upper f w S F)
    (ha : IsMaxOn F S a) {φ : ℕ → ℕ} (hφ : StrictMono φ)
    {x : X} (hx : Tendsto (w ∘ φ) atTop (𝓝 x)) :
    x ∈ S ∧ F x = F a ∧ Tendsto (fun j ↦ f (φ j) (w (φ j))) atTop (𝓝 (F a)) := by
  obtain ⟨hs, hub⟩ := hu φ hφ x hx
  have hl (b) (hb : b < F a) := hφ.tendsto_atTop.eventually (hn.lower hr b hb)
  have he : F x = F a := by
    refine le_antisymm (ha hs) (le_of_not_gt fun h ↦ ?_)
    obtain ⟨c, hc, hc'⟩ := exists_between h
    obtain ⟨j, hj, hj'⟩ := ((hl c hc').and (hub c hc)).exists
    exact hj.not_ge hj'.le
  rw [he] at hub
  exact ⟨hs, he, tendsto_order.mpr ⟨hl, hub⟩⟩

variable [FirstCountableTopology X]

/-- A continuous report common to all optimizing aliases converges jointly
with the value. A pathwise closed compact window suffices for localization. -/
theorem tendsto_report {Y : Type*} [TopologicalSpace Y] {g : X → Y}
    (hK : IsCompact K) (hw : ∀ᶠ n in atTop, w n ∈ K)
    (hn : Near D f w r) (hr : Reaches D f (F a)) (hu : Upper f w S F)
    (ha : IsMaxOn F S a) (hg : ContinuousOn g K)
    (hid : ∀ x ∈ K, x ∈ S → F x = F a → g x = g a) :
    Tendsto (fun n ↦ (g (w n), f n (w n))) atTop (𝓝 (g a, F a)) := by
  apply tendsto_of_subseq_tendsto
  intro u hu'
  obtain ⟨v, _, hv'⟩ := strictMono_subseq_of_tendsto_atTop hu'
  obtain ⟨x, hx, ψ, hψ, ht⟩ := hK.tendsto_subseq'
    (x := w ∘ (u ∘ v)) (hv'.tendsto_atTop.eventually hw).frequently
  obtain ⟨hs, he, hval⟩ := cluster hn hr hu ha (hv'.comp hψ) (x := x) ht
  refine ⟨v ∘ ψ, ?_⟩
  have hgt := (hg x hx).tendsto.comp
    (tendsto_nhdsWithin_iff.mpr ⟨ht, (hv'.comp hψ).tendsto_atTop.eventually hw⟩)
  rw [hid x hx hs he] at hgt
  exact hgt.prodMk_nhds hval

/-- Under uniqueness the chosen optimizer itself is identified. -/
theorem tendsto (hK : IsCompact K) (hw : ∀ᶠ n in atTop, w n ∈ K)
    (hn : Near D f w r) (hr : Reaches D f (F a)) (hu : Upper f w S F)
    (ha : IsMaxOn F S a) (uniq : ∀ x ∈ S, F x = F a → x = a) :
    Tendsto (fun n ↦ (w n, f n (w n))) atTop (𝓝 (a, F a)) :=
  tendsto_report hK hw hn hr hu ha continuousOn_id (fun x _ ↦ uniq x)

end Compact


section Selection

variable [TopologicalSpace X] {B : Set X}

/-- Any putative subsequence of off-face winners approaching a face
point must lose to a feasible trial by more than the permitted error
at arbitrarily large indices. For exact maximizers the loss can tend to zero. -/
def ExcludesCollapse (D : ℕ → Set X) (f : ℕ → X → ℝ) (w : ℕ → X)
    (r : ℕ → ℝ) (B : Set X) (a : X) : Prop :=
  a ∈ B → ∀ φ : ℕ → ℕ, StrictMono φ → (∀ j, w (φ j) ∉ B) →
    Tendsto (w ∘ φ) atTop (𝓝 a) →
    ∃ᶠ j in atTop, ∃ y ∈ D (φ j), f (φ j) (w (φ j)) + r (φ j) < f (φ j) y

/-- Closedness settles the non-face limit. The extra comparison is used
only at a face limit, where convergence of the optimizer alone is insufficient. -/
theorem eventually_face (hB : IsClosed B) (ht : Tendsto w atTop (𝓝 a))
    (hn : Near D f w r) (hc : ExcludesCollapse D f w r B a) :
    ∀ᶠ n in atTop, w n ∈ B ↔ a ∈ B := by
  by_cases ha : a ∈ B
  · have he : ∀ᶠ n in atTop, w n ∈ B := by
      by_contra he
      obtain ⟨φ, hφ, ho⟩ := extraction_of_frequently_atTop (not_eventually.mp he)
      obtain ⟨j, ⟨y, hy, hlt⟩, hj⟩ := ((hc ha φ hφ ho (ht.comp hφ.tendsto_atTop)).and_eventually
        (hφ.tendsto_atTop.eventually hn.2)).exists
      exact hlt.not_ge (hj.2 y hy)
    exact he.mono fun _ h ↦ iff_of_true h ha
  · exact (ht.eventually (hB.isOpen_compl.mem_nhds ha)).mono fun _ h ↦ iff_of_false h ha

/-- Joint control of the optimizer, value and exact face indicator. -/
theorem tendsto_face [DecidablePred (· ∈ B)] (hB : IsClosed B)
    (ht : Tendsto (fun n ↦ (w n, f n (w n))) atTop (𝓝 (a, F a)))
    (hn : Near D f w r) (hc : ExcludesCollapse D f w r B a) :
    Tendsto (fun n ↦ ((w n, f n (w n)), if w n ∈ B then (1 : ℝ) else 0))
      atTop (𝓝 ((a, F a), if a ∈ B then (1 : ℝ) else 0)) := by
  refine ht.prodMk_nhds (tendsto_const_nhds.congr' ?_)
  have hw : Tendsto w atTop (𝓝 a) := (continuous_fst.tendsto _).comp ht
  filter_upwards [eventually_face hB hw hn hc] with n hn'
  simp [hn']

end Selection

section Coupling

variable {Ω Ω' Ω'' Y : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  [MeasurableSpace Ω''] [TopologicalSpace Y] [MeasurableSpace Y] [OpensMeasurableSpace Y]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {Z : ℕ → Ω → Y} {L : Ω' → Y}

/-- A coupling may depend on the starting subsequence. In applications
apply the pathwise result on that coupling and use a product for any
jointly converging marks. The carrier type of the couplings is fixed,
but the measures and random variables may vary with the subsequence. -/
theorem inDistribution_of_subseq_couplings
    (hm : ∀ n, AEMeasurable (Z n) P) (hl : AEMeasurable L Q)
    (hc : ∀ φ : ℕ → ℕ, StrictMono φ →
      ∃ (ψ : ℕ → ℕ) (R : Measure Ω'') (z : ℕ → Ω'' → Y) (l : Ω'' → Y),
        StrictMono ψ ∧ IsProbabilityMeasure R ∧
        (∀ j, IdentDistrib (z j) (Z (φ (ψ j))) R P) ∧ IdentDistrib l L R Q ∧
        ∀ᵐ ω ∂R, Tendsto (fun j ↦ z j ω) atTop (𝓝 (l ω))) :
    TendstoInDistribution Z atTop L (fun _ ↦ P) Q := by
  refine ⟨hm, hl, tendsto_of_subseq_tendsto ?_⟩
  intro u hu
  obtain ⟨v, _, hφ⟩ := strictMono_subseq_of_tendsto_atTop hu
  obtain ⟨ψ, R, z, l, _, hR, hz, hL, h⟩ := hc _ hφ
  have hdist := tendstoInDistribution_of_ae_tendsto
    (fun j ↦ (hz j).aemeasurable_fst) hL.aemeasurable_fst h
  refine ⟨v ∘ ψ, ?_⟩
  convert! hdist.tendsto using 1
  · apply congrArg Tendsto
    funext j
    exact Subtype.ext (hz j).map_eq.symm
  · exact congrArg nhds (Subtype.ext hL.map_eq.symm)

end Coupling


section Endpoint

variable {e x : ℕ → ℝ} {b : ℝ} {L : ℕ → ℝ → ℝ}

/-- Open support with a moving upper endpoint. Fixed interior observations
of the objective tend to the identity and the objective is bounded above
by the identity. No convergence at or approaching the boundary is assumed.
The comparison itself supplies compact containment. -/
theorem open_endpoint (he : Tendsto e atTop (𝓝 b))
    (hle : ∀ᶠ n in atTop, ∀ y < e n, L n y ≤ y)
    (hlim : ∀ y < b, Tendsto (fun n ↦ L n y) atTop (𝓝 y))
    (hn : Near (fun n ↦ Iio (e n)) L x r) :
    Tendsto (fun n ↦ (x n, L n (x n))) atTop (𝓝 (b, b)) := by
  have hr : Reaches (fun n ↦ Iio (e n)) L b := by
    intro c hc
    obtain ⟨y, hcy, hy⟩ := exists_between hc
    filter_upwards [he.eventually (lt_mem_nhds hy),
      (hlim y hy).eventually (lt_mem_nhds hcy)] with n h1 h2
    exact ⟨y, h1, h2⟩
  have hdom : ∀ᶠ n in atTop, L n (x n) ≤ x n ∧ x n < e n := by
    filter_upwards [hn.2, hle] with n h1 h2
    exact ⟨h2 _ h1.1, h1.1⟩
  have hw : ∀ᶠ n in atTop, x n ∈ Icc (b - 1) (b + 1) := by
    filter_upwards [hdom, hn.lower hr (b - 1) (by linarith),
      he.eventually (gt_mem_nhds (show b < b + 1 by linarith))] with n h1 h2 h3
    exact ⟨h2.le.trans h1.1, h1.2.le.trans h3.le⟩
  have hu : Upper L x (Iic b) id := by
    intro φ hφ a ha
    have hd := hφ.tendsto_atTop.eventually hdom
    refine ⟨le_of_tendsto_of_tendsto ha (he.comp hφ.tendsto_atTop)
      (hd.mono fun _ h ↦ h.2.le), ?_⟩
    intro c hc
    filter_upwards [hd, ha.eventually (gt_mem_nhds hc)] with j hj hj'
    exact hj.1.trans_lt hj'
  exact tendsto isCompact_Icc hw hn hr hu (isMaxOn_iff.mpr fun _ h ↦ h) (fun _ _ h ↦ h)

/-- Test with a genuine singularity. For positive penalties the criterion
diverges to minus infinity as the trial increases to the moving endpoint.
The limiting maximum belongs to the closure even for a fixed open domain. -/
theorem singular_endpoint (he : Tendsto e atTop (𝓝 b))
    {c : ℕ → ℝ} (hc : Tendsto c atTop (𝓝 0)) (hp : ∀ n, 0 < c n)
    (hn : Near (fun n ↦ Iio (e n)) (fun n y ↦ y - c n / (e n - y)) x r) :
    Tendsto (fun n ↦ (x n, x n - c n / (e n - x n))) atTop (𝓝 (b, b)) := by
  refine open_endpoint he ?_ ?_ hn
  · exact Eventually.of_forall fun n y hy ↦
      sub_le_self _ (div_nonneg (hp n).le (sub_nonneg.mpr hy.le))
  intro y hy
  have h := hc.div (he.sub_const y) (sub_pos.mpr hy).ne'
  simpa only [zero_div, sub_zero, Pi.div_apply] using h.const_sub y

/-- The singular test admits actual finite-sample maximizers. The optimal
distance to the excluded endpoint is the square root of the penalty. -/
theorem singular_near (e : ℕ → ℝ) {c : ℕ → ℝ} (hp : ∀ n, 0 < c n) :
    Near (fun n ↦ Iio (e n)) (fun n y ↦ y - c n / (e n - y))
      (fun n ↦ e n - Real.sqrt (c n)) (fun _ ↦ 0) := by
  refine ⟨tendsto_const_nhds, Eventually.of_forall fun n ↦ ?_⟩
  have hs := Real.sqrt_pos.mpr (hp n)
  refine ⟨sub_lt_self _ hs, fun y hy ↦ ?_⟩
  have he : c n / Real.sqrt (c n) = Real.sqrt (c n) := by
    rw [div_eq_iff hs.ne', ← sq, Real.sq_sqrt (hp n).le]
  have hc : 0 < e n - y := sub_pos.mpr hy
  dsimp only
  rw [sub_sub_cancel, he, add_zero, sub_le_comm, le_div_iff₀ hc]
  linarith only [sq_nonneg (e n - y - Real.sqrt (c n)), Real.sq_sqrt (hp n).le]

end Endpoint

end Asymptotics.MovingArgmax
end
