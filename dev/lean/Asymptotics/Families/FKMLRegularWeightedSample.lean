module

public import Asymptotics.Families.FKMLRegularWeightedTail
public import Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform quadratic control around local FKML fits

The envelope is computed at the true probability. On the chosen
window it controls the error about a second, data-dependent center
with a possibly different probability for the same observation.

## Deviations
Only observations away from a nonregular endpoint are covered here.
When both endpoints are regular the bound covers the entire sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
namespace Asymptotics.FKMLRegular.Window

variable {q : Chart} {a b p u v E W : ℝ} {h : ScoreSpace}

variable {t R d : ℝ}

private theorem forward (hp : 0 < p) (hu : 0 < u) (hd : |log u - log p| ≤ 1 / 100) :
    p / 2 ≤ u := by
  have hf := log_le_sub_one_of_pos (div_pos hu hp)
  rw [log_div hu.ne' hp.ne'] at hf
  have hh : 1 / 2 ≤ u / p := by linarith [(abs_le.mp hd).1]
  linarith [(le_div_iff₀ hp).mp hh]

def Covered (a b p t d : ℝ) :=
  (a ≤ t ∧ d ≤ 1 - p) ∨ (b ≤ t ∧ d ≤ p)

/-- A center with the same observation in its support and a weight
valid for the next perturbation. -/
def Center (q : Chart) (p : ℝ) (z : Chart) (W : ℝ) :=
  ∃ u ∈ Ioo (0 : ℝ) 1, physical z u = physical q p ∧ Ready z.2.1 z.2.2 u W

private theorem recenter (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hd : 0 < d)
    (hy : ∀ u ∈ Ioo (0 : ℝ) 1, p / 2 ≤ u → (1 - p) / 2 ≤ 1 - u →
      ∀ a b : ℝ, -1 ≤ a → -1 ≤ b →
      (a ≤ t → d / 2 ≤ 1 - u → Ready a b u W) ∧ (b ≤ t → d / 2 ≤ u → Ready a b u W))
    {r : ℝ} (hc : Covered q.2.1 q.2.2 p r d) (hr : r < t) (hh : ‖h‖ ≤ t - r)
    (hz : move q h ∈ domain) (he : ‖h‖ * W ≤ 1 / 100) :
    Center q p (move q h) W := by
  have hy' := hy p hp (half_le_self hp.1.le) (half_le_self (sub_pos.mpr hp.2).le)
    _ _ hq.2.1.1 hq.2.2.1
  have h₁ : Ready q.2.1 q.2.2 p W := by
    rcases hc with ⟨ha, hh⟩ | ⟨hb, hh⟩
    · exact hy'.1 (ha.trans hr.le) ((half_le_self hd.le).trans hh)
    exact hy'.2 (hb.trans hr.le) ((half_le_self hd.le).trans hh)
  obtain ⟨u, hu, heq, hl, hr'⟩ := inverse hq hp h₁ he
  have hu₁ := forward hp.1 hu.1 (hl.trans he)
  have hu₂ := forward (sub_pos.mpr hp.2) (sub_pos.mpr hu.2) (hr'.trans he)
  have hy'' := hy u hu hu₁ hu₂ _ _ hz.2.1.1 hz.2.2.1
  refine ⟨u, hu, heq, ?_⟩
  have hs (i : Fin 4) : h i ≤ t - r := ((le_abs_self _).trans (PiLp.norm_apply_le h i)).trans hh
  rcases hc with ⟨ha, hh⟩ | ⟨hb, hh⟩
  · exact hy''.1 (show q.2.1 + h 2 ≤ t by linarith [hs 2]) (by linarith)
  exact hy''.2 (show q.2.2 + h 3 ≤ t by linarith [hs 3]) (by linarith)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

theorem sample (hq : q ∈ domain) (hd : d ∈ Ioc (0 : ℝ) 1) (ht : t < 1 / 2)
    (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∃ W : ℕ → ℝ,
      (∑ i ∈ Finset.range n, W i ^ 2) ≤ n * K ∧
      (∀ i < n, 1 ≤ W i ∧ R / √(n : ℝ) * W i ≤ 1 / 100) ∧
      ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) → move q h ∈ domain →
        ∀ i < n, Covered q.2.1 q.2.2 (s.obs i w) t d → Center q (s.obs i w) (move q h) (W i) := by
  obtain ⟨r, hr, hr'⟩ := exists_between ht
  obtain ⟨W, hm, hi, hw⟩ := envelope (d := d / 2)
    ⟨half_pos hd.1, (half_le_self hd.1.le).trans hd.2⟩ hr'
  let B := ∫ p, W p ^ 2 ∂unitLaw
  refine ⟨|B| + 1, by positivity, ?_⟩
  have hv := (tendsto_const_nhds (x := R)).div_atTop
    (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ)))
  filter_upwards [sample_interior s, maximum_small s hm hi (by positivity : 0 < 1 / 100 / R),
    s.empiricalMean_tendsto_ae (hm.pow_const 2) hi.integrable_sq] with w hp hmax havg
  filter_upwards [hmax, eventually_gt_atTop (0 : ℕ), hv.eventually_lt_const (sub_pos.mpr hr),
    havg.eventually_lt_const ((le_abs_self B).trans_lt (lt_add_one _))] with n hn hn' hsmall hmean
  have hn₀ : 0 < (n : ℝ) := by positivity
  have hs (i : ℕ) (i' : i < n) : R / √(n : ℝ) * W (s.obs i w) ≤ 1 / 100 := by
    have hh := (le_abs_self _).trans (hn i i').le
    rw [div_mul_eq_mul_div, le_div_iff₀ hR] at hh
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)]
    linarith
  refine ⟨fun i ↦ W (s.obs i w), ?_, fun i h ↦ ⟨(hw _ (hp i)).1, hs i h⟩, ?_⟩
  · rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn₀] at hmean
    exact hmean.le
  intro h hh hz i hi' hc
  obtain ⟨h₁, h₂⟩ := hw _ (hp i)
  exact recenter hq (hp i) hd.1 h₂ hc hr (hh.trans hsmall.le) hz
    ((mul_le_mul_of_nonneg_right hh (zero_le_one.trans h₁)).trans (hs i hi'))

end Asymptotics.FKMLRegular.Window
