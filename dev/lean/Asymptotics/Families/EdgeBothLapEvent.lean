module

public import Asymptotics.Families.EdgeBothLapSelect
public import Asymptotics.Families.EdgeBothLapLimit
public import Asymptotics.Families.EdgeBothFlatFamilies
public import Asymptotics.Families.EdgeBothExist

set_option linter.style.header false

/-! # High probability of contact at the first depth

Combine the slope bound, empirical mean and first-depth law on one
event. The exceptional probability covers all maximizers at once.

## Deviations

The localization hypothesis here is simultaneous for every exact fit.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "N" => (fun u ↦ log (powerScale u))
local notation "S" => bothSet powerHalf 0 1
local notation "L" => power 1

def LapAll (s : IIDSample P (powerHalf 1)) : Prop :=
  Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r,
    LineExact L N powPhi 1 1 1 S (fun i : Fin n ↦ s.obs i ω) D A r →
    LapSelected (fun i : Fin n ↦ s.obs i ω) D A r}) atTop (𝓝 0)

theorem lap_all_of_tight (s : IIDSample P (powerHalf 1))
    (ht : ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n : ℕ in atTop,
      P {ω | ¬ ∀ D A r, LineExact L N powPhi 1 1 1 S (fun i : Fin n ↦ s.obs i ω) D A r →
        |D| ≤ B ∧ A ≤ B ∧ ‖r‖ ≤ B} ≤ ENNReal.ofReal ε) :
    LapAll s := by
  obtain ⟨ε, hε, hs⟩ := lap_select
  obtain ⟨δ, hd, hf⟩ := power_both_flat le_rfl s ε hε
  have hm := tendstoInMeasure_iff_norm.mp (lapMean_limit s) (1 / 2) (by norm_num)
  refine tendsto_order.mpr ⟨fun _ h ↦ (not_lt_of_ge bot_le h).elim, ?_⟩
  intro b hb
  obtain ⟨p, _, hp, hp'⟩ := ENNReal.lt_iff_exists_real_btwn.mp hb
  have hp₀ := ENNReal.ofReal_pos.mp hp
  let e := p / 4
  have he : 0 < e := by unfold e; positivity
  have he' := ENNReal.ofReal_pos.mpr he
  obtain ⟨B, hB, hwin⟩ := ht e he
  obtain ⟨R, _, hr⟩ := exists_eventually_norm_tail (lap_depth_limit s) he'
  have hmax := hB.trans_le (le_max_left B R)
  filter_upwards [hwin, hr, hf.eventually (gt_mem_nhds he'), hm.eventually (gt_mem_nhds he'),
    hs δ hd (max B R) hmax] with n hw hy h₁ h₂ hsel
  have hall := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hw hy.le))
    ((measure_union_le _ _).trans (add_le_add h₁.le h₂.le)))
  rw [← ENNReal.ofReal_add he.le he.le, ← ENNReal.ofReal_add (by positivity) (by positivity),
    show e + e + (e + e) = p by unfold e; ring] at hall
  refine lt_of_le_of_lt ((measure_mono_ae ?_).trans hall) hp'
  filter_upwards [sample_pos s] with ω hx hbad
  simp only [mem_union, mem_ofPred_eq]
  by_contra! hgood
  obtain ⟨⟨htight, hdepth⟩, hflat, hmean⟩ := hgood
  apply hbad
  intro D A r hfit
  obtain ⟨hD, hA, hR⟩ := htight D A r hfit
  have hM : lapMean (fun i : Fin n ↦ s.obs i ω) ∈ Icc (1 / 2 : ℝ) (3 / 2) := by
    rw [Real.norm_eq_abs, abs_lt] at hmean
    constructor <;> linarith
  exact hsel _ (fun i ↦ hx i) hflat hM
    (((le_abs_self _).trans (by simpa only [Real.norm_eq_abs] using hdepth.le)).trans
      (le_max_right ..)) D A r hfit (hD.trans (le_max_left ..)) (hA.trans (le_max_left ..))
    (hR.trans (le_max_left ..))

end Asymptotics.ThinEdge
