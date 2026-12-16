module

public import Asymptotics.Families.EdgeShapeGain
public import Asymptotics.Families.EdgeFreeRate

set_option linter.style.header false

/-! # Physical consistency in the free-shape chart

Near the true broad scale and reciprocal shape, the map back to log
scale and shape is continuous. An open neighborhood in the physical
coordinates therefore controls both the regular displacement and the
join and width. The likelihood ratio identity applies to every feasible
trial with finite positive shape, including the zero-width face.

## Deviations

Localization in physical coordinates is assumed here. The conclusion
is consistency for trials competitive with truth, before rescaling to
the limiting distribution.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def ShapeLocalized {L : ℝ → ℝ} {c : ℝ} (s : IIDSample P (halfLaw L c))
    (K : ℝ → ℝ → ℝ) (v m : ℝ) : Prop :=
  ∀ U : Set ShapeTrial, IsOpen U → (0, 0, 1, v⁻¹) ∈ U → ∃ γ > (0 : ℝ),
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ z, ValidShape m z →
      (∀ i : Fin n, 0 < shapeDensity K (s.obs i ω) z) →
      -(n : ℝ) * γ ≤ ∑ i : Fin n, log (shapeDensity K (s.obs i ω) z /
        halfDensity L c (s.obs i ω)) → z ∈ U}) atTop (𝓝 0)

private noncomputable def chart (z : ShapeTrial) : JointParam :=
  WithLp.toLp 2 ![log z.2.2.1, z.2.2.2⁻¹]

private theorem chart_shapeTrial (v c : ℝ) (n : ℕ) (D A : ℝ) (r : JointParam) :
    chart (shapeTrial v c n D A r) = jointTrial v n r := by
  ext i
  fin_cases i <;> simp [chart, shapeTrial]

private theorem chart_cont {v : ℝ} (hv : 0 < v) :
    ContinuousAt chart (0, 0, 1, v⁻¹) := by
  unfold chart
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact continuousAt_snd.snd.fst.log one_ne_zero
  · exact continuousAt_snd.snd.snd.inv₀ (inv_ne_zero hv.ne')

theorem ShapeLocalized.free_consistent {L φ K : ℝ → ℝ → ℝ} {C : ℝ → ℝ} {v c m : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} (hl : ShapeLocalized s K v m) (hm : 0 < m)
    (hv : 0 < v) (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ x, K u⁻¹ x = exp (-φ u x))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ x, L u (c * x) = φ u x) :
    FreeConsistent s L (fun u ↦ log (C u)) φ v c m := by
  intro ε hε
  let p : ShapeTrial := (0, 0, 1, v⁻¹)
  have he : chart p = (jointPoint v).truth := by simp [p, chart, jointPoint]
  have ht : ∀ᶠ z in 𝓝 p, |z.1| < ε ∧ z.2.1 < ε ∧
      ‖chart z - (jointPoint v).truth‖ < ε := by
    have hD : ContinuousAt (fun z : ShapeTrial ↦ |z.1|) p := by fun_prop
    have hA : ContinuousAt (fun z : ShapeTrial ↦ z.2.1) p := by fun_prop
    have hr := ((chart_cont hv).sub (continuousAt_const (y := (jointPoint v).truth))).norm
    exact (hD.eventually (gt_mem_nhds (by simpa [p] using hε))).and
      ((hA.eventually (gt_mem_nhds hε)).and
        (hr.eventually (gt_mem_nhds (by change ‖chart p - _‖ < ε; simpa [he] using hε))))
  obtain ⟨U, hU, ho, hmem⟩ := mem_nhds_iff.mp ht
  obtain ⟨γ, hγ, hlocal⟩ := hl U ho hmem
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlocal
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro D A r had hu hg
  obtain ⟨hden, hgain⟩ := shape_gain hv hc hcv hpos hp hk hz hL
    (x := fun i : Fin n ↦ s.obs i ω) hn had (hm.trans_le hu)
  have hb := (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (Nat.cast_nonneg n)) hγ.le).trans
    (hg.trans_eq hgain)
  obtain ⟨hd, ha, hr⟩ := hU (hgood _ (shapeTrial_valid hm had.1 hu) hden hb)
  rw [chart_shapeTrial] at hr
  exact ⟨hd, ha, hr⟩

end Asymptotics.ThinEdge

end
