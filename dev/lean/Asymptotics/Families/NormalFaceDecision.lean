module

public import Asymptotics.Families.NormalFaceComparison
public import Asymptotics.Families.EMGNormalMoments
public import Asymptotics.Families.EMGNormalMomentsLaw
public import Asymptotics.Basic.SelectionPriority

set_option linter.style.header false

/-!
# Global sign decision for normal convolution fits

All positive-width trials that can beat the normal truth must eventually
enter each fixed box with high probability. Inside the box the error in
the shape comparison has an extra factor of the shape coordinate. This
lets the score decide the exact optimum, including very small widths.

## Deviations

The class of competitors is specified by the set of values of their
adjusted average log likelihood. The conclusion gives strict comparisons.
It does not assert uniqueness or attainment of an improving finite trial.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NormalFaceFit
open EMGNormalMoments

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {n : ℕ} {x : Fin n → ℝ} {a r b C δ z : ℝ} {k : ℕ}
  {gain : ℝ → ℝ → ℝ → ℝ} {V : Set ℝ}

noncomputable def best (x : Fin n → ℝ) (a : ℝ) := normal x a (scale x a)

/-- Strict win over every positive-width competitor. -/
def Wins (x : Fin n → ℝ) (a : ℝ) (V : Set ℝ) := ∀ y ∈ V, y < best x a

/-- The normal fit wins strictly, or one competitor improves strictly. -/
def Decision (x : Fin n → ℝ) (a : ℝ) (V : Set ℝ) (Z : ℝ) :=
  (Z ≤ 0 → Wins x a V) ∧ (0 < Z → ∃ y ∈ V, best x a < y)

theorem Decision.iff {Z : ℝ} (h : Decision x a V Z) : Wins x a V ↔ Z ≤ 0 := by
  refine ⟨fun hw => le_of_not_gt fun hz => ?_, h.1⟩
  obtain ⟨y, hy, hl⟩ := h.2 hz
  exact (hw y hy).not_gt hl

structure Chart (x : Fin n → ℝ) (a : ℝ) (V : Set ℝ)
    (gain : ℝ → ℝ → ℝ → ℝ) (δ : ℝ) : Prop where
  localize : ∀ y ∈ V, normal x 0 1 ≤ y →
    ∃ m s t : ℝ, (a = first x ∨ (a = 0 ∧ m = 0)) ∧ |m| ≤ δ ∧ |s - 1| ≤ δ ∧
      0 < t ∧ t ≤ δ ∧ y = normal x m s + gain m s t
  trial : ∀ s t : ℝ, 0 < s → 0 < t → t ≤ δ → normal x a s + gain a s t ∈ V

theorem decide (h : Comparison x a gain k b C r z δ) (hc : Chart x a V gain δ)
    (hk : 0 < k) (hd : 0 < δ) (he : 4 * C * δ ≤ 1 / 16) (hb : 2 * (4 * C * δ) < b)
    (hn : 0 < n) (hz : 4 * C * δ * (4 * r) < |z|) :
    Decision x a V (√n * z) := by
  have hp : 0 < √(n : ℝ) := by positivity
  obtain ⟨hv, hv₂, _⟩ := h.normal_fit
  constructor
  · intro hz' y hy
    have hz₀ : z ≤ 0 := nonpos_of_mul_nonpos_right hz' hp
    rw [abs_of_nonpos hz₀] at hz
    have hlo : normal x 0 1 ≤ best x a := by
      have h₀ := loss (m := 0) (h.center.imp_right fun ha => ⟨ha, rfl⟩) hv hv₂ one_pos
      unfold best
      nlinarith [sq_nonneg (0-a), sq_nonneg (1-scale x a)]
    by_contra! hge
    obtain ⟨m,s,t,ha,hm,hs,ht,ht',rfl⟩ := hc.localize y hy (hlo.trans hge)
    have hneg := h.negative he hb (by linarith) ha hm hs ht ht'
    unfold excess at hneg
    unfold best at hge
    linarith
  · intro hz'
    have hz₀ : 0 < z := pos_of_mul_pos_right hz' hp.le
    rw [abs_of_pos hz₀] at hz
    obtain ⟨t,ht,ht',hi⟩ := h.positive hd hk hz
    refine ⟨_,hc.trial _ _ hv ht ht',?_⟩
    unfold excess at hi
    unfold best
    linarith

local notation "N" => gaussianReal 0 1

abbrev Rows (E : Type) := {n : ℕ} → (Fin n → ℝ) → E

noncomputable def data (s : IIDSample P N) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i => s.obs i ω

/-- Arbitrarily small fixed boxes suffice. Their radius is chosen *after*
bounding the moment errors and separating the score from zero. -/
theorem agreement (s : IIDSample P N) (center score : Rows ℝ)
    (values : Rows (Set ℝ)) (gain : Rows (ℝ → ℝ → ℝ → ℝ))
    (hk : 0 < k) (_hC : 0 < C) (hb : 0 < b)
    (expand : ∀ {n : ℕ} (x : Fin n → ℝ) {r δ : ℝ}, 0 < n → Controls x 13 8 r →
      2 * r ≤ δ → δ ≤ 1 / 16 → Comparison x (center x) (gain x) k b C r (score x) δ)
    (chart : ∀ δ : ℝ, 0 < δ → δ ≤ 1 / 16 →
      ∃ G : ℕ → Set Ω, Tendsto (fun n => P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω, ω ∈ G n → 0 < n → let x := data s n ω;
                                  Chart x (center x) (values x) (gain x) δ)
    (strip : ∀ {η : ℝ≥0∞}, 0 < η → ∃ γ > (0:ℝ), ∀ᶠ n : ℕ in atTop,
      P {ω | |√(n : ℝ) * score (data s n ω)| ≤ γ} < η) :
    Tendsto (fun n => P {ω | let x := data s n ω;
                              ¬ Decision x (center x) (values x) (√(n : ℝ) * score x)})
      atTop (𝓝 0) := by
  refine tendsto_order.mpr ⟨fun _ h => .of_forall fun _ => h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  have hq := ENNReal.half_pos hd.ne'
  obtain ⟨R,hR,hM⟩ := controls s 13 8 hq
  obtain ⟨γ,hγ,hS⟩ := strip hq
  have tiny (A B : ℝ) (hB : 0 < B) : ∀ᶠ d : ℝ in 𝓝[>] 0, A * d < B := by
    have h : Tendsto (fun d : ℝ => A * d) (𝓝[>] 0) (𝓝 0) := by
      simpa using (tendsto_nhdsWithin_of_tendsto_nhds
        (s := Set.Ioi (0:ℝ)) ((continuous_const.mul continuous_id').tendsto (0:ℝ))
        (f := fun d : ℝ => A * d))
    exact h.eventually (gt_mem_nhds hB)
  have pos : ∀ᶠ d : ℝ in 𝓝[>] 0, 0 < d := self_mem_nhdsWithin
  obtain ⟨δ,hδ,h₁,h₂,h₃,h₄⟩ := (pos.and ((tiny 1 (1/16) (by norm_num)).and
    ((tiny (4*C) (1/16) (by norm_num)).and ((tiny (8*C) b hb).and
      (tiny (16*C*R) γ hγ))))).exists
  rw [one_mul] at h₁
  obtain ⟨G,hG,hg⟩ := chart δ hδ h₁.le
  have ht : Tendsto (fun n : ℕ => 2 * (R / √(n:ℝ))) atTop (𝓝 0) := by
    simpa using (tendsto_const_nhds (x := (2:ℝ))).mul
      ((tendsto_const_nhds (x := R)).div_atTop
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
  filter_upwards [hM,hS,hG.eventually (gt_mem_nhds hd),ht.eventually (gt_mem_nhds hδ),
    eventually_gt_atTop 0] with n hm hh hf hsmall hn
  have hu := ENNReal.add_lt_add (ENNReal.add_lt_add hm hh) hf
  rw [ENNReal.add_halves, ENNReal.add_halves] at hu
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt
    ((add_le_add_left (measure_union_le _ _) _).trans_lt hu))
  intro ω hw
  by_cases hgood : ω ∈ G n
  · left
    by_cases hc : Controls (data s n ω) 13 8 (R / √(n:ℝ))
    · right
      by_contra hbad
      apply hw
      have hsc : γ < |√(n:ℝ) * score (data s n ω)| := lt_of_not_ge hbad
      apply decide (expand _ hn hc hsmall.le h₁.le) (hg n ω hgood hn) hk hδ h₂.le
        (by linarith) hn
      have hp : 0 < √(n:ℝ) := by positivity
      rw [abs_mul,abs_of_pos hp] at hsc
      field_simp
      nlinarith only [hsc,h₄]
    · exact Or.inl hc
  · exact Or.inr hgood

end Asymptotics.NormalFaceFit
