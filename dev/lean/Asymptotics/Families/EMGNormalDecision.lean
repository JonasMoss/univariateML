module
public import Asymptotics.Families.EMGNormalChart
public import Asymptotics.Families.EMGNormalSample
public import Asymptotics.Families.NormalFaceDecision
public import Asymptotics.Families.EMGNormalMomentsSign
set_option linter.style.header false

/-! # Exact EMG boundary decision at normal truth

The cubic score decides between strict dominance of the fitted normal
over all finite EMG parameters and strict improvement by some finite
EMG parameter. The probability of the former converges to one half.

## Deviations

This uses standard normal observations and compares against all finite
EMG parameters. It does not assert existence or uniqueness of a finite
maximizer on the improving branch.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.EMGNormalDecision
open NormalFaceFit EMGNormalSample EMGNormalChart EMGRegular
open EMGNormalMoments (Controls cubic_strip cubic_half envelope_pos)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ}

noncomputable def values (x : Fin n → ℝ) := finite x '' domain

theorem comparison :
    ∃ C : ℝ, 0 < C ∧ ∀ {n : ℕ} (x : Fin n → ℝ) {r δ : ℝ},
      0 < n → Controls x 13 8 r → 2 * r ≤ δ → δ ≤ 1 / 16 →
        Comparison x (first x) (gain x) 3 (1 / 3) C r (score x) δ := by
  obtain ⟨C,hC,h⟩ := expansion (envelope_pos 13).le
  refine ⟨C,hC,?_⟩
  intro n x r δ hn h0 hr hδ
  have h6 : Controls x 13 6 r :=
    ⟨h0.1, fun i hi ↦ h0.2 i ⟨hi.1,hi.2.trans (by decide : 6 ≤ (8:ℕ))⟩⟩
  obtain ⟨h1,h2,h3,h4,h5,h6,hM⟩ := h6.emg
  refine ⟨h1,h2,Or.inl rfl,hr,by linarith,hC,?_⟩
  intro m s t hm hs ht ht1
  rw [show 1 / 3 * t^3 = t^3 / 3 by ring]
  exact h hn x h1 h2 h3 h4 h5 h6 hM (by linarith) (by linarith) ht (by linarith)

theorem chart (s : IIDSample P (gaussianReal 0 1)) (δ : ℝ) (hδ : 0 < δ)
    (hd : δ ≤ 1 / 16) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n → let x := data s n ω;
                                Chart x (first x) (values x) (gain x) δ := by
  obtain ⟨G,hG,h⟩ := confine s hδ
  refine ⟨G,hG,?_⟩
  intro n ω hω hn x
  constructor
  · rintro y ⟨p,hp,rfl⟩ hy
    obtain ⟨m,u,t,hm,hu,hu0,ht,htd,ht1,rfl⟩ := h n ω hω hn p hp hy
    exact ⟨m,u,t,Or.inl rfl,hm,hu,ht,htd,identity hn x m hu0 ht ht1⟩
  · intro u t hu ht htd
    have ht1 : t < 1 := by linarith
    exact ⟨_,par_mem (first x) hu ht ht1,identity hn x (first x) hu ht ht1⟩

theorem agreement (s : IIDSample P (gaussianReal 0 1)) :
    Tendsto (fun n ↦ P {ω | let x := data s n ω;
                              ¬ Decision x (first x) (values x) (√(n : ℝ) * score x)})
      atTop (𝓝 0) := by
  obtain ⟨C,hC,h⟩ := comparison
  exact NormalFaceFit.agreement s first score values gain
    (by decide : 0 < 3) hC (by norm_num : 0 < (1 / 3 : ℝ)) h (chart s) (cubic_strip s)

theorem probability (s : IIDSample P (gaussianReal 0 1)) :
    Tendsto (fun n ↦ P {ω | let x := data s n ω;
                              Wins x (first x) (values x)}) atTop (𝓝 (1/2)) := by
  let G (n : ℕ) := {ω | let x := data s n ω;
                         Decision x (first x) (values x) (√(n : ℝ) * score x)}
  exact SelectionPriority.transfer (G := G) (agreement s)
    (fun _ _ h ↦ Decision.iff h) (cubic_half s)


/-- The strict normal win agrees with negative sample skewness. -/
theorem skewness (s : IIDSample P (gaussianReal 0 1)) :
    Tendsto (fun n ↦ P {ω | let x := data s n ω;
      ¬ (Wins x (first x) (values x) ↔ EMGNormalMoments.third x < 0)}) atTop (𝓝 0) := by
  have H := (agreement s).add (EMGNormalMoments.cubic_sign s)
  rw [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
  · exact .of_forall fun _ ↦ bot_le
  apply Eventually.of_forall
  intro n
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hw
  by_contra hh
  have hd : Decision (data s n ω) (first (data s n ω)) (values (data s n ω))
      (√(n : ℝ) * score (data s n ω)) := by
    by_contra h
    exact hh (Or.inl h)
  have hsign : EMGNormalMoments.third (data s n ω) < 0 ↔
      √(n : ℝ) * score (data s n ω) ≤ 0 := by
    by_contra h
    exact hh (Or.inr h)
  exact hw (hd.iff.trans hsign.symm)

end Asymptotics.EMGNormalDecision
