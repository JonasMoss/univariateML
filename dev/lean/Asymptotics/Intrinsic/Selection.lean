module

public import Asymptotics.Intrinsic.Window
public import Asymptotics.Intrinsic.Peeling
public import Asymptotics.Intrinsic.Projection
import all Asymptotics.Intrinsic.Projection
public import Asymptotics.Basic.Limit
import all Asymptotics.Local.RootDensityRatio

set_option linter.style.header false

/-!
# Intrinsic limit of a near-maximizing law

## Deviations

The linear-space result uses a ball tail bound, a centered score approximation
and a comparison chord near the score with high probability. A score limit
is supplied to the distributional transfer. The fit must enter the specified
domain and compare to all feasible trials there. No cone selection is claimed.
-/

@[expose] public section

open MeasureTheory RealInnerProductSpace Filter Topology Asymptotics.LocalRootExtended
namespace Asymptotics.Intrinsic

variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X}
    [NormedAddCommGroup E] [InnerProductSpace ℝ E] [MeasurableSpace E]
    {p : X → ℝ} {Q : Set (X → ℝ)} {s : X → E} {a : (X → ℝ) → E}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]

noncomputable def scaled (μ : Measure X) (p : X → ℝ) (n : ℕ) (q : X → ℝ) : Lp ℝ 2 μ :=
  Real.sqrt (n : ℝ) • chord μ p q

noncomputable def gain (S : IIDSample P ν) (p : X → ℝ) (n : ℕ) (ω : Ω) (q : X → ℝ) : ℝ :=
  ∑ i ∈ Finset.range n, (Real.log (q (S.obs i ω)) - Real.log (p (S.obs i ω)))

/-- Comparison on the positive sample support, equivalent there to the
extended-real comparison since every excluded trial has likelihood zero. -/
def Compares (S : IIDSample P ν) (p : X → ℝ) (Q : Set (X → ℝ))
    (n : ℕ) (ω : Ω) (q : X → ℝ) (δ : ℝ) : Prop :=
  q ∈ Q ∧ (∀ i ∈ Finset.range n, 0 < p (S.obs i ω) ∧ 0 < q (S.obs i ω)) ∧
    ∀ u ∈ Q, (∀ i ∈ Finset.range n, 0 < u (S.obs i ω)) →
      gain S p n ω u ≤ gain S p n ω q + δ

/-- Empirical and geometric inputs, keeping sample localization separate
from approximation on fixed root-n windows. -/
structure RootControl (S : IIDSample P ν) (μ : Measure X) (p : X → ℝ)
    (Q : Set (X → ℝ)) (Z : ℕ → Ω → Lp ℝ 2 μ) : Prop where
  tail : ∃ C : ℝ, 0 ≤ C ∧ ∀ᶠ n : ℕ in atTop, ∀ R : ℝ, 2 ≤ R →
    P {ω | ∃ q : Q, n * hellingerSq μ p q.val ≤ 4 * R ^ 2 ∧
      R ^ 2 / 2 ≤ fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q.val} ≤
      ENNReal.ofReal (C / R)
  linear : ∀ R ε η : ℝ, 0 < R → 0 < ε → 0 < η → ∀ᶠ n : ℕ in atTop,
    P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ (R / Real.sqrt n) ^ 2 ∧
      ε ≤ |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q -
        ⟪Z n ω, scaled μ p n q⟫|} < η
  reach : ∀ ε η : ℝ, 0 < ε → 0 < η → ∃ R : ℝ, 0 < R ∧ ∀ᶠ n : ℕ in atTop,
    P.real {ω | ¬ ∃ q ∈ Q, n * hellingerSq μ p q ≤ R ^ 2 ∧
      ‖scaled μ p n q - Z n ω‖ ^ 2 ≤ ε} < η

variable {S : IIDSample P ν} {Z : ℕ → Ω → Lp ℝ 2 μ}

theorem FlatModel.scaled_sq (H : FlatModel μ ν p Q s a T)
    (n : ℕ) {q : X → ℝ} (hm : q ∈ Q) :
    ‖scaled μ p n q‖ ^ 2 = 4 * (n * hellingerSq μ p q) := by
  obtain ⟨_, hi, hn, _⟩ := H.truth
  obtain ⟨_, hqi, hqn, _⟩ := H.trials q hm
  rw [scaled, norm_smul, mul_pow, Real.norm_of_nonneg (Real.sqrt_nonneg _),
    Real.sq_sqrt (Nat.cast_nonneg _), chord_sq hi hn hqi hqn]
  ring

/-- A single event excluding every distant competitor that beats truth
up to one unit, on the original Hellinger scale. -/
def Distant (S : IIDSample P ν) (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (M : ℝ) (n : ℕ) : Set Ω :=
  {ω | (∀ i ∈ Finset.range n, 0 < p (S.obs i ω)) ∧ ∃ q ∈ Q,
    M ^ 2 ≤ n * hellingerSq μ p q ∧
    (((∑ i ∈ Finset.range n, Real.log (p (S.obs i ω))) - 1 : ℝ) : EReal) ≤
      ∑ i ∈ Finset.range n, densityLog (q (S.obs i ω))}

theorem RootControl.localize (h : RootControl S μ p Q Z) (H : FlatModel μ ν p Q s a T)
    {η : ℝ} (hη : 0 < η) :
    ∃ M : ℝ, 2 ≤ M ∧ ∀ᶠ n : ℕ in atTop, P.real (Distant S μ p Q M n) < η := by
  obtain ⟨C, hc, ht⟩ := h.tail
  obtain ⟨M, hm, hb⟩ := ((eventually_ge_atTop (2 : ℝ)).and
    ((tendsto_const_nhds.div_atTop tendsto_id :
      Tendsto (fun x : ℝ ↦ C / x) atTop (𝓝 0)).eventually (gt_mem_nhds (half_pos hη)))).exists
  refine ⟨M, hm, ?_⟩
  filter_upwards [ht] with n hn
  obtain ⟨hp, hi, hpn, hp1⟩ := H.truth
  have hq : ∀ q ∈ Q, Measurable q ∧ (∀ y, 0 ≤ q y) ∧ Integrable q μ ∧
      (∫ y, q y ∂μ) = 1 := by
    intro q hmem
    obtain ⟨h1, h2, h3, h4⟩ := H.trials q hmem
    exact ⟨h1, h3, h2, h4⟩
  have hl := sample_localization (P := P) Q (Finset.range n) (fun ω i ↦ S.obs i ω)
    hp hpn hi hp1 hq hc hm (by simpa only [Finset.card_range] using hn)
  simp only [Finset.card_range] at hl
  have hr := ENNReal.toReal_mono (by finiteness) hl
  rw [ENNReal.toReal_mul, ENNReal.toReal_ofReal (div_nonneg hc (by linarith))] at hr
  refine lt_of_le_of_lt hr ?_
  norm_num
  linarith

theorem Compares.close {n : ℕ} {ω : Ω} {q : X → ℝ} {M δ : ℝ}
    (hc : Compares S p Q n ω q δ) (hp : p ∈ Q) (hd : δ ≤ 1)
    (hfar : ω ∉ Distant S μ p Q M n) : n * hellingerSq μ p q ≤ M ^ 2 := by
  by_contra! h
  apply hfar
  refine ⟨fun i hi ↦ (hc.2.1 i hi).1, q, hc.1, h.le, ?_⟩
  have hgain := hc.2.2 p hp (fun i hi ↦ (hc.2.1 i hi).1)
  simp only [gain, sub_self, Finset.sum_const_zero, Finset.sum_sub_distrib] at hgain
  refine le_trans (b := ((∑ i ∈ Finset.range n, Real.log (q (S.obs i ω)) : ℝ) : EReal))
    (EReal.coe_le_coe_iff.mpr (by linarith only [hgain, hd])) ?_
  rw [coe_sum_ereal]
  exact Finset.sum_le_sum fun i hi ↦ by rw [densityLog, ite_eq_left (hc.2.1 i hi).2]

variable [IsProbabilityMeasure P] [FiniteDimensional ℝ E] [BorelSpace E]

/-- The Gaussian quadratic approximation, uniform in the scaled chord. -/
theorem RootControl.window (h : RootControl S μ p Q Z) (H : FlatModel μ ν p Q s a T)
    {R ε η : ℝ} (hR : 0 < R) (he : 0 < ε) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω | ∃ q ∈ Q, n * hellingerSq μ p q ≤ R ^ 2 ∧
      ¬ ((∀ i ∈ Finset.range n, 0 < q (S.obs i ω)) ∧
        |gain S p n ω q - quadratic (Z n ω) (scaled μ p n q)| ≤ ε)} < η := by
  let r := fun n : ℕ ↦ R / Real.sqrt n
  have hr : Tendsto r atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ R ^ 2 := by
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : 0 < (n : ℝ) := by positivity
    unfold r
    rw [div_pow, Real.sq_sqrt hn'.le, mul_div_cancel₀ _ hn'.ne']
    exact ⟨by positivity, le_rfl⟩
  have hexp := H.expansion S (sq_pos_of_pos hR) hr hw
    (L := fun n ω q ↦ ⟪Z n ω, scaled μ p n q⟫) (h.linear R · · hR)
  filter_upwards [hexp ε η he hη, eventually_gt_atTop 0] with n hn hn0
  have hn' : 0 < (n : ℝ) := by positivity
  refine lt_of_le_of_lt (measureReal_mono ?_) hn
  rintro ω ⟨q, hm, hd, hbad⟩
  refine ⟨q, hm, ?_, ?_⟩
  · unfold r
    rw [div_pow, Real.sq_sqrt hn'.le]
    exact (le_div_iff₀' hn').mpr hd
  · rintro ⟨hpos, herr⟩
    apply hbad
    refine ⟨fun i hi ↦ (hpos i hi).2, ?_⟩
    rw [quadratic, H.scaled_sq n hm, show ∀ x y z : ℝ,
      x - (y - 4 * z / 2) = x - y + 2 * z by intros; ring]
    exact herr

/-- Asymptotic linearity of the fitted law in the ambient Hilbert space.
The comparison slack may be any fixed positive number with failure
probability tending to zero, equivalently a vanishing error in probability. -/
theorem RootControl.asymptotic_linear (h : RootControl S μ p Q Z)
    (H : FlatModel μ ν p Q s a T) (hp : p ∈ Q)
    {fit : ℕ → Ω → X → ℝ}
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η) :
    TendstoInMeasure P (fun n ω ↦ scaled μ p n (fit n ω) - Z n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε he
  simp only [sub_zero]
  refine tendsto_order.mpr ⟨fun b hb ↦ Eventually.of_forall fun _ ↦
    hb.trans_le measureReal_nonneg, ?_⟩
  intro η hη
  let δ := min 1 (ε ^ 2 / 8)
  have hd : 0 < δ := by unfold δ; positivity
  have hη' : 0 < η / 4 := by positivity
  obtain ⟨M, hm, hfar⟩ := h.localize H hη'
  obtain ⟨R, hr, hreach⟩ := h.reach δ _ hd hη'
  let B := max M R
  have hb : 0 < B := hr.trans_le (le_max_right _ _)
  have hmB := pow_le_pow_left₀ (show 0 ≤ M by linarith) (show M ≤ B from le_max_left _ _) 2
  have hrB := pow_le_pow_left₀ hr.le (show R ≤ B from le_max_right _ _) 2
  filter_upwards [hfar, hreach, h.window H hb hd hη', hf δ _ hd hη'] with n hD hR hW hF
  let D := Distant S μ p Q M n
  let F := {ω | ¬ Compares S p Q n ω (fit n ω) δ}
  let A := {ω | ¬ ∃ q ∈ Q, n * hellingerSq μ p q ≤ R ^ 2 ∧ ‖scaled μ p n q - Z n ω‖ ^ 2 ≤ δ}
  let W := {ω | ∃ q ∈ Q, n * hellingerSq μ p q ≤ B ^ 2 ∧
      ¬ ((∀ i ∈ Finset.range n, 0 < q (S.obs i ω)) ∧
        |gain S p n ω q - quadratic (Z n ω) (scaled μ p n q)| ≤ δ)}
  refine lt_of_le_of_lt (b := P.real ((D ∪ F) ∪ (A ∪ W))) (measureReal_mono ?_) ?_
  · intro ω hω
    by_contra ho
    have hc : Compares S p Q n ω (fit n ω) δ :=
      by_contra fun hc ↦ ho (Or.inl (Or.inr hc))
    have hclose := hc.close hp (min_le_left _ _) (M := M) (μ := μ)
      (fun hmem ↦ ho (Or.inl (Or.inl hmem)))
    have ha : ω ∉ A := fun hmem ↦ ho (Or.inr (Or.inl hmem))
    obtain ⟨q, hq, hqR, hqZ⟩ := not_not.mp ha
    have hw (u : X → ℝ) (hu : u ∈ Q) (huB : n * hellingerSq μ p u ≤ B ^ 2) :
        (∀ i ∈ Finset.range n, 0 < u (S.obs i ω)) ∧
        |gain S p n ω u - quadratic (Z n ω) (scaled μ p n u)| ≤ δ :=
      by_contra fun hbad ↦ ho (Or.inr (Or.inr ⟨u, hu, huB, hbad⟩))
    obtain ⟨hpos, hv⟩ := hw q hq (hqR.trans hrB)
    have hx := (hw _ hc.1 (hclose.trans hmB)).2
    have he' : ε ≤ ‖scaled μ p n (fit n ω) - Z n ω‖ := hω
    have hbound := score_error (g := Z n ω) (w := scaled μ p n (fit n ω))
      (v := scaled μ p n q) (ε := δ) (by linarith only [(abs_le.mp hx).2])
      (by linarith only [(abs_le.mp hv).1]) (hc.2.2 q hq hpos)
    linarith only [hbound, hqZ, pow_le_pow_left₀ he.le he' 2,
      show δ ≤ ε ^ 2 / 8 from min_le_right _ _, sq_pos_of_pos he]
  · change P.real D < η / 4 at hD
    change P.real F < η / 4 at hF
    change P.real W < η / 4 at hW
    change P.real A < η / 4 at hR
    linarith only [hD, hF, hW, hR, measureReal_union_le (μ := P) D F,
      measureReal_union_le (μ := P) A W, measureReal_union_le (μ := P) (D ∪ F) (A ∪ W)]

/-- In particular a Gaussian limit of the score transfers to the fitted
doubled chord. No consistency or uniqueness of coordinates is needed. -/
theorem RootControl.law_limit [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] {Ω' : Type*} [MeasurableSpace Ω']
    {P' : Measure Ω'} [IsProbabilityMeasure P'] {G : Ω' → Lp ℝ 2 μ}
    (h : RootControl S μ p Q Z) (H : FlatModel μ ν p Q s a T) (hp : p ∈ Q)
    {fit : ℕ → Ω → X → ℝ}
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P)
    (hz : TendstoInDistribution Z atTop G (fun _ ↦ P) P') :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop G (fun _ ↦ P) P' :=
  limit_of_sub_tendstoInMeasure hz hm (h.asymptotic_linear H hp hf)

end Asymptotics.Intrinsic
end
