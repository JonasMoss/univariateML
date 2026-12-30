module

public import Asymptotics.Families.ZipfMandelbrotInformation
public import Asymptotics.Basic.FiniteRecovery

set_option linter.style.header false

/-!
# Finite Zipf–Mandelbrot limits with free shift

Consistent selection and efficient limits apply with either a fixed endpoint
or a profiled endpoint. The exact maximizing criterion uses the rank product.

## Deviations

The two-dimensional result requires three available ranks and nonzero power.
The shift-only result requires two ranks and known nonzero power. These are
fixed-truth statements. No numerical search is presumed to attain a maximum.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real UnivariateML.ZipfMandelbrot
open Asymptotics.FiniteSmooth

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "W" => EuclideanSpace ℝ (Fin 2)
variable {d r : ℕ} {v : ℝ} {s : V}
local notation "E" => EuclideanSpace ℝ (Fin d)

private theorem tendsto_coords {q : ℕ → E} {p : E}
    (h : ∀ i, Tendsto (fun n ↦ q n i) atTop (𝓝 (p i))) :
    Tendsto q atTop (𝓝 p) :=
  ((PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).tendsto p.ofLp).comp
    (show Tendsto (fun n ↦ (q n).ofLp) atTop (𝓝 p.ofLp) from tendsto_pi_nhds.mpr h)

theorem joint_recoverable (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    Recoverable ((model r v).law s) (pairPoint s v hv) jointLog := by
  refine ⟨joint_regular hr hv hs, fun q hq ht ↦ ?_⟩
  have hlog (p : W) (x : Fin (r + 1)) :
      exp (jointLog x p) = mass (p 0) (p 1) (r + 1) (x.val + 1) :=
    exp_log (mass_pos _ _ x)
  simp only [hlog] at ht
  have h := joint_recovery (a := fun n ↦ q n 0) (b := fun n ↦ q n 1) hr hs hv hq (by
    rintro (_ | k) hk hj
    · omega
    · exact ht ⟨k,hj⟩)
  apply tendsto_coords
  intro i
  fin_cases i
  · exact h.1
  · exact h.2

theorem shift_recoverable (hr : 2 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    Recoverable ((model r v).law s) (shiftPoint v hv) (shiftLog s) := by
  refine ⟨shift_regular hr hv hs, fun q hq ht ↦ ?_⟩
  have hlog (p : V) (x : Fin (r + 1)) :
      exp (shiftLog s x p) = mass (s 0) (p 0) (r + 1) (x.val + 1) :=
    exp_log (mass_pos _ _ x)
  simp only [hlog] at ht
  apply tendsto_coords
  intro i
  fin_cases i
  apply held_power_recovery (b := fun n ↦ q n 0) hr hs hv hq
  rintro (_ | k) hk hj
  · omega
  · exact ht ⟨k,hj⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P ((model r v).law s))

omit [IsProbabilityMeasure P] in
theorem shape_log (a b : E → ℝ) (n : ℕ) (ω : Ω) (q : E) :
    sampleLogLikelihood sample (logMass a b) n ω q =
      log (likelihood (a q) (b q) (observations sample n ω) (r + 1)) := by
  rw [sampleLogLikelihood_eq_fin, finLogLikelihood, likelihood, log_prod]
  · rfl
  · intro i _
    exact (mass_pos _ _ (sample.obs i ω)).ne'

omit [IsProbabilityMeasure P] in
theorem shape_fit_iff (a b : E → ℝ) (D : Set E) (n : ℕ) (ω : Ω) (q : E) (hq : q ∈ D) :
    IsMaxOn (sampleLogLikelihood sample (logMass a b) n ω) D q ↔
      FixedEndpointFit ((fun z ↦ (a z,b z)) '' D) (observations sample n ω)
        (r + 1) (a q,b q) := by
  have hp (z : E) : 0 < likelihood (a z) (b z) (observations sample n ω) (r+1) :=
    Finset.prod_pos fun i _ ↦ mass_pos _ _ (sample.obs i ω)
  constructor
  · intro hm
    refine ⟨⟨q,hq,rfl⟩, ?_⟩
    rintro _ ⟨z,hz,rfl⟩
    apply (log_le_log_iff (hp z) (hp q)).mp
    rw [← shape_log, ← shape_log]
    exact hm hz
  · intro hm z hz
    change sampleLogLikelihood _ _ _ _ z ≤ sampleLogLikelihood _ _ _ _ q
    rw [shape_log, shape_log]
    exact log_le_log (hp z) (hm.2 _ ⟨z,hz,rfl⟩)

/-- A fixed-endpoint or joint maximizing sequence. The endpoint need not
itself be measurable for this statement about the shape coordinates. -/
def ShapeFits (D : Set (ℝ × ℝ)) (z : ℕ → Ω → ℝ × ℝ) :=
  Tendsto (fun n ↦ P {ω | ¬ (
    FixedEndpointFit D (observations sample n ω) (r + 1) (z n ω) ∨
    ∃ k, GlobalFit D (observations sample n ω) k (z n ω))}) atTop (𝓝 0)

theorem shape_limit {a b : E → ℝ} {p : InteriorPoint E}
    (h : Recoverable ((model r v).law s) p (logMass a b))
    {C : Set (ℝ × ℝ)} (hd : ∀ q, q ∈ p.domain ↔ (a q, b q) ∈ C)
    (m : EstimatorSequence Ω E)
    (hm : ShapeFits sample C (fun n ω ↦ (a (m.estimate n ω), b (m.estimate n ω)))) :
    Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth
      (information ((model r v).law s) (logMass a b) p.truth) := by
  let _ := (model r v).isProbabilityMeasure_law (mem_univ s)
  apply h.limit sample m
  let A (n : ℕ) := {x : Fin n → Fin (r + 1) | peak (ranks x) = r + 1}
  have hg := data_failure sample A (eventual_peak sample)
  unfold ShapeFits at hm
  have hub := hm.add hg
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra hh
  obtain ⟨hf, he⟩ := (not_or.mp hh).imp not_not.mp not_not.mp
  change peak (observations sample n ω) = r + 1 at he
  let q := m.estimate n ω
  have fix : FixedEndpointFit C (observations sample n ω) (r + 1) (a q, b q) := by
    rcases hf with hf | ⟨k,hf⟩
    · exact hf
    · rw [profile_iff hn C (observations sample n ω) (fun _ ↦ Nat.succ_pos _) _ _, he] at hf
      exact hf.2
  have hq := (hd q).mpr fix.1
  refine hbad ⟨hq, (shape_fit_iff sample a b p.domain n ω q hq).mpr ?_⟩
  refine ⟨⟨q,hq,rfl⟩, ?_⟩
  rintro _ ⟨z,hz,rfl⟩
  exact fix.2 _ ((hd z).mp hz)

theorem both_limit (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0)
    (m : EstimatorSequence Ω W)
    (hm : ShapeFits sample shapes (fun n ω ↦ (m.estimate n ω 0, m.estimate n ω 1))) :
    Consistent P m.estimate (!₂[s 0,v] : W) ∧ Efficient P m.estimate (!₂[s 0,v] : W)
      (information ((model r v).law s) jointLog (!₂[s 0,v] : W)) :=
  shape_limit sample (a := fun z : W ↦ z 0) (b := fun z ↦ z 1)
    (joint_recoverable hr hv hs) (C := shapes) (fun _ ↦ Iff.rfl) m hm

def fixedPower (u : ℝ) : Set (ℝ × ℝ) := {z | z.1 = u ∧ -1 < z.2}

theorem shift_limit (hr : 2 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0)
    (m : EstimatorSequence Ω V)
    (hm : ShapeFits sample (fixedPower (s 0)) (fun n ω ↦ (s 0, m.estimate n ω 0))) :
    Consistent P m.estimate (!₂[v] : V) ∧ Efficient P m.estimate (!₂[v] : V)
      (information ((model r v).law s) (shiftLog s) (!₂[v] : V)) :=
  shape_limit sample (a := fun _ : V ↦ s 0) (b := fun z ↦ z 0)
    (shift_recoverable hr hv hs) (C := fixedPower (s 0))
    (fun _ ↦ ⟨fun h ↦ ⟨rfl,h⟩, fun h ↦ h.2⟩) m hm

theorem shape_selection {a b : E → ℝ} {p : InteriorPoint E}
    (h : Recoverable ((model r v).law s) p (logMass a b))
    (C : Set (ℝ × ℝ)) (hc : (fun q ↦ (a q, b q)) '' p.domain = C) :
    ∃ m : EstimatorSequence Ω E,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop,
        let z := (a (m.estimate n ω), b (m.estimate n ω))
        FixedEndpointFit C (observations sample n ω) (r + 1) z ∧
          GlobalFit C (observations sample n ω) (r + 1) z) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p.truth)) ∧
      Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth
        (information ((model r v).law s) (logMass a b) p.truth) := by
  let _ := (model r v).isProbabilityMeasure_law (mem_univ s)
  obtain ⟨m, hm, hae, _, hl⟩ := h.exists_limit sample
  refine ⟨m, ?_, hae, hl⟩
  filter_upwards [hm, eventual_peak sample] with ω hw he
  filter_upwards [hw, he, eventually_gt_atTop 0] with n hn hp hn'
  have hf := (shape_fit_iff sample a b _ n ω _ hn.1).mp hn.2
  rw [hc] at hf
  refine ⟨hf, ?_⟩
  rw [profile_iff hn' C (observations sample n ω) (fun _ ↦ Nat.succ_pos _) _ _, hp]
  exact ⟨rfl,hf⟩

theorem both_selection (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    ∃ m : EstimatorSequence Ω W,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop,
        let z := (m.estimate n ω 0, m.estimate n ω 1)
        FixedEndpointFit shapes (observations sample n ω) (r + 1) z ∧
          GlobalFit shapes (observations sample n ω) (r + 1) z) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (!₂[s 0,v] : W))) ∧
      Consistent P m.estimate (!₂[s 0,v] : W) ∧ Efficient P m.estimate (!₂[s 0,v] : W)
        (information ((model r v).law s) jointLog (!₂[s 0,v] : W)) := by
  apply shape_selection sample (a := fun z : W ↦ z 0) (b := fun z ↦ z 1)
    (joint_recoverable hr hv hs) shapes
  ext z
  exact ⟨by rintro ⟨q,hq,rfl⟩; exact hq, fun hz ↦ ⟨!₂[z.1,z.2],hz,rfl⟩⟩

theorem shift_selection (hr : 2 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    ∃ m : EstimatorSequence Ω V,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop,
        let z := (s 0,m.estimate n ω 0)
        FixedEndpointFit (fixedPower (s 0)) (observations sample n ω) (r + 1) z ∧
          GlobalFit (fixedPower (s 0)) (observations sample n ω) (r + 1) z) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (!₂[v] : V))) ∧
      Consistent P m.estimate (!₂[v] : V) ∧ Efficient P m.estimate (!₂[v] : V)
        (information ((model r v).law s) (shiftLog s) (!₂[v] : V)) := by
  apply shape_selection sample (a := fun _ : V ↦ s 0) (b := fun z ↦ z 0)
    (shift_recoverable hr hv hs) (fixedPower (s 0))
  ext z
  constructor
  · rintro ⟨q,hq,rfl⟩
    exact ⟨rfl,hq⟩
  · intro hz
    exact ⟨!₂[z.2],hz.2,Prod.ext hz.1.symm rfl⟩

/-- The identifiable two-rank coordinate also transfers to joint fits
with the endpoint estimated. -/
theorem two_rank_profile_limit (hv : -1 < v) (data : IIDSample P ((model 1 v).law s))
    (a b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω V)
    (hcoord : ∀ n ω, m.estimate n ω 0 = a n ω * spacing (b n ω) / spacing v)
    (hfit : ShapeFits data shapes (fun n ω ↦ (a n ω, b n ω))) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s ((model 1 v).information s) := by
  apply two_rank_limit hv data a b m hcoord
  let A (n : ℕ) := {x : Fin n → Fin 2 | peak (ranks x) = 2}
  have hg := data_failure data A (eventual_peak data)
  unfold ShapeFits at hfit
  have hub := hfit.add hg
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra hh
  obtain ⟨hf, he⟩ := (not_or.mp hh).imp not_not.mp not_not.mp
  change peak (observations data n ω) = 2 at he
  rcases hf with hf | ⟨k,hf⟩
  · exact hbad hf
  · rw [profile_iff hn shapes (observations data n ω) (fun _ ↦ Nat.succ_pos _) _ _, he] at hf
    exact hbad hf.2

end
end Asymptotics.ZipfMandelbrot.Exponent
end
