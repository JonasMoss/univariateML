module

public import Asymptotics.Families.EdgeShapeMass
public import Asymptotics.Families.EdgeShapeUsc
public import Asymptotics.Families.EdgeStrict

set_option linter.style.header false

/-! # Softened likelihood on the closed reciprocal-shape chart

Taking a half mixture with truth leaves a finite log comparison even
where a trial assigns zero density. On a compact set of valid trials
the comparison is jointly upper semicontinuous and has a common
integrable upper bound.

## Deviations

The reference density is extended positively to the negative half-line
in the denominator. It is integrated only under the true half law.
-/

@[expose] public section

open MeasureTheory Set Real Filter Topology

namespace Asymptotics.ThinEdge

variable {K : ℝ → ℝ → ℝ} {m : ℝ} {L φ : ℝ → ℝ} {c : ℝ}
    {A : Set ShapeTrial} {z₀ : ShapeTrial}

noncomputable def shapeMix (K : ℝ → ℝ → ℝ) (L : ℝ → ℝ) (c : ℝ)
    (z₀ : ShapeTrial) (x : ℝ) (z : ShapeTrial) : ℝ :=
  if z = z₀ then 0 else mixLog (fun y ↦ shapeDensity K y z) L c x

theorem ShapeKernel.density_bounds (k : ShapeKernel K m) {z : ShapeTrial}
    (hz : ValidShape m z) (x : ℝ) :
    0 ≤ shapeDensity K x z ∧
      shapeDensity K x z ≤ shapePeak K z.2.2.2 / (z.2.1 + z.2.2.1) := by
  have ⟨ha, hb, hw, ht⟩ := hz
  have hq := (div_pos (k.peak_pos ht) hw).le
  have hy : 0 ≤ max (x-z.1) 0 / z.2.2.1 + max (z.1-x) 0 / z.2.1 :=
    add_nonneg (div_nonneg (le_max_right _ _) hb) (div_nonneg (le_max_right _ _) ha)
  unfold shapeDensity
  dsimp only
  split
  · exact ⟨le_rfl, hq⟩
  exact ⟨mul_nonneg hq (k.nonneg _ ht _ hy), mul_le_of_le_one_right hq
    ((k.decreasing _ ht le_rfl hy hy).trans_eq (k.zero _ ht))⟩

private theorem mix_lt (h : RadialLoss L φ c) {q : ℝ → ℝ} {x b : ℝ} (hq : 0 ≤ q x) :
    mixLog q L c x < b ↔ q x < (2 * exp b - 1) * halfDensity L c x := by
  have hp : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
  rw [mixLog, log_lt_iff_lt_exp (by positivity), ← div_lt_iff₀ hp]
  constructor <;> intro hlt <;> linarith

theorem ShapeKernel.mix_usc (k : ShapeKernel K m) (h : RadialLoss L φ c)
    (hv : ∀ z ∈ A, ValidShape m z) (hne : z₀ ∉ A) :
    UpperSemicontinuousOn (Function.uncurry (shapeMix K L c z₀)) (univ ×ˢ A) := by
  have hp : Continuous (halfDensity L c) := by
    rw [funext h.density]
    exact continuous_const.mul (Real.continuous_exp.comp h.cont.neg)
  have hu := (k.density_usc k.peak_cont (fun _ ht ↦ k.peak_pos ht)).mono
    (show univ ×ˢ A ⊆ univ ×ˢ {z | ValidShape m z} from fun p ht ↦
      ⟨ht.1, hv _ ht.2⟩)
  have he (p : ℝ × ShapeTrial) (ht : p ∈ univ ×ˢ A) (b : ℝ) :
      Function.uncurry (shapeMix K L c z₀) p < b ↔
      Function.uncurry (shapeDensity K) p < (2 * exp b - 1) * halfDensity L c p.1 := by
    have hn : p.2 ≠ z₀ := fun e ↦ hne (e ▸ ht.2)
    simp only [Function.uncurry, shapeMix, ite_eq_right hn]
    exact mix_lt h (k.density_bounds (hv _ ht.2) _).1
  intro p ht b hb
  obtain ⟨r, hr, hlt⟩ := exists_between ((he p ht b).mp hb)
  have hc : Continuous (fun y : ℝ × ShapeTrial ↦ (2 * exp b - 1) * halfDensity L c y.1) :=
    continuous_const.mul (hp.comp continuous_fst)
  filter_upwards [hu p ht r hr, self_mem_nhdsWithin,
    (hc.continuousAt.eventually (Ioi_mem_nhds hlt)).filter_mono nhdsWithin_le_nhds]
    with y hy hmem hgt
  exact (he y hmem b).mpr (hy.trans hgt)

theorem ShapeKernel.mix_envelope (k : ShapeKernel K m) (h : RadialLoss L φ c)
    (hA : IsCompact A) (hv : ∀ z ∈ A, ValidShape m z) (hne : z₀ ∉ A) :
    ∃ g : ℝ → ℝ, Integrable g (halfLaw L c) ∧
      (∀ᵐ x ∂halfLaw L c, ∀ z ∈ A, shapeMix K L c z₀ x z ≤ g x) ∧
      ∀ z ∈ A, Integrable (fun x ↦ shapeMix K L c z₀ x z) (halfLaw L c) := by
  have hp : ContinuousOn (fun z : ShapeTrial ↦ shapePeak K z.2.2.2 / (z.2.1 + z.2.2.1)) A :=
    (k.peak_cont.comp (by fun_prop) (fun z hz ↦ (hv z hz).2.2.2)).div (by fun_prop)
      (fun z hz ↦ (hv z hz).2.2.1.ne')
  obtain ⟨B, hB⟩ := hA.bddAbove_image hp
  let M := max B 0
  have hM (z) (hz : z ∈ A) (x) : shapeDensity K x z ≤ M :=
    (k.density_bounds (hv z hz) x).2.trans ((hB (mem_image_of_mem _ hz)).trans
      (le_max_left _ _))
  have := h.probability
  let g (x : ℝ) := log 2 + M / c + φ x
  have hg : Integrable g (halfLaw L c) := (integrable_const _).add h.integrable
  refine ⟨g, hg, ?_, ?_⟩
  · filter_upwards [h.mixLog_bound (q := fun _ ↦ M) (fun _ ↦ le_max_right _ _)
      (fun _ ↦ le_rfl)] with x hx z hz
    rw [shapeMix, ite_eq_right (show z ≠ z₀ from fun e ↦ hne (e ▸ hz))]
    refine le_trans ?_ ((le_abs_self _).trans hx)
    have hq := (k.density_bounds (hv z hz) x).1
    have hd : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
    unfold mixLog
    exact log_le_log (by positivity) (by gcongr; exact hM z hz x)
  · intro z hz
    have hm : Measurable (fun x ↦ shapeMix K L c z₀ x z) :=
      (upperSemicontinuousOn_univ_iff.mp ((k.mix_usc h hv hne).comp
        (g := fun x ↦ (x,z)) (by fun_prop) (fun _ _ ↦ ⟨mem_univ _, hz⟩))).measurable
    refine hg.mono' hm.aestronglyMeasurable ?_
    simp only [Real.norm_eq_abs, shapeMix, ite_eq_right (show z ≠ z₀ from fun e ↦ hne (e ▸ hz))]
    exact h.mixLog_bound (fun x ↦ (k.density_bounds (hv z hz) x).1) (hM z hz)

end Asymptotics.ThinEdge
